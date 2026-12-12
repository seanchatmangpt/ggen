//! Independent upgrade courts — RED-BEFORE-GREEN (Wave 1, work order A05
//! "ggen Independent Court Author").
//!
//! Three Chicago-style courts over three real process boundaries. Each court
//! is *independent*: it drives the admitted binary through its documented
//! contract (no in-process imports of the crate under judgment, no shared
//! test fixtures, no helpers from the implementation), so an upgrade cannot
//! pass it by changing the code the court is compiled against.
//!
//! # Surfaces under judgment
//!
//! 1. **ggen sjira frontier** — `ggen sjira frontier --orders <file>` over
//!    `ggen-sjira`'s AC-04 eligibility law (crates/ggen-sjira/src/frontier.rs):
//!    a work order is frontier-eligible iff its chain-tip standing is
//!    UNKNOWN, its `origin_authority` resolves in the authority index, and
//!    every typed dependency edge is satisfied by evidence. Selection fails
//!    CLOSED: an unadmitted origin, an unsatisfied dependency, or a
//!    malformed orders file blocks/refuses with typed reasons
//!    (`origin_not_admitted`, `dependencies_unsatisfied`,
//!    `REFUSED:SEMANTIC_JIRA`) rather than silently selecting. Absent
//!    `--authority`, the embedded canonical semantic-jira-pack index is the
//!    hands-free default (receipts/L03-frontier-reconcile.md, EXIT=0).
//!    Selection never creates authority: every eligible candidate carries
//!    `authority: "NONE"`.
//!
//! 2. **ggen-mcp stdio introspection** — bare `ggen-mcp` speaks JSON-RPC
//!    over NDJSON stdio; stdout carries nothing but protocol frames (the
//!    "stdout is sacred" convention, crates/ggen-mcp/src/bin/ggen-mcp.rs).
//!    `initialize` pins protocolVersion 2024-11-05, serverInfo `ggen-mcp`,
//!    tools+resources capabilities (CP12). `tools/list` exposes the full
//!    introspection surface (documented floor: ten tools) where every tool
//!    carries name/description/inputSchema/annotations and the
//!    read-only-except-one law holds: `ggen_write_apply` is the only tool
//!    that is not read-only, and it is destructive. An unknown tool call is
//!    refused typed (`unknown tool`), never a silent success.
//!
//! 3. **Taffy AOT layout pre-flight** — `ggen-layout-court` computes
//!    taffy-backed layout ahead of runtime over its shipped fixture matrix
//!    and refuses fail-closed on overflow, sibling overlap, hard metrics, or
//!    WCAG 1.4.12 text spacing. Exit law: 0 = every viewport cleared, 1 =
//!    court refusal or bad args. The negative fixtures (`overflow`,
//!    `metrics-gap`, `text-clip`) MUST fail — that is the court's
//!    anti-vacuity half: a detector that stops detecting must trip this
//!    file. `layout_court` (JSON-subject adapter entry) refuses with exit 2
//!    + structured `subject_missing_or_unreadable` on an unreadable subject.
//!
//! # RED-BEFORE-GREEN contract (work order A05)
//!
//! Wave 1 (this file): author the courts. Gate = file exists and
//! compiles/parses. Do NOT require the courts to pass yet.
//! Wave 2: builds the fixes each failing court demands.
//! Wave 3 (A14): executes the courts and receipts the standings.
//!
//! Typed failure vocabulary used in panics: `BUILD_BROKEN` (binary absent —
//! build command named), `SPAWN_FAILED`, `VERIFIER_TIMEOUT`,
//! `STDOUT_NOT_FRAMES` (stdout purity violation), `MCP_TIMEOUT`, `MCP_EOF`,
//! `MCP_SHUTDOWN_TIMEOUT`, `COURT_REFUSED` (law assertion failed, raw
//! boundary output attached).

use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::{Duration, Instant};

use serde_json::{json, Value};
use tempfile::TempDir;

// ── shared harness ────────────────────────────────────────────────────────

/// Whole-process wall-clock ceiling for one CLI invocation. A court that
/// hangs is itself a defect; this bounds it for the Wave 3 executor.
const VERIFIER_DEADLINE: Duration = Duration::from_secs(120);

/// Per-response ceiling for one MCP stdio exchange.
const MCP_STEP_DEADLINE: Duration = Duration::from_secs(60);

/// Grace ceiling for ggen-mcp to exit after its stdin closes.
const MCP_SHUTDOWN_DEADLINE: Duration = Duration::from_secs(30);

struct RunOutcome {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

impl RunOutcome {
    fn combined(&self) -> String {
        format!("{}{}", self.stdout, self.stderr)
    }
}

/// Locate a workspace binary under the shared target dir. Typed
/// `BUILD_BROKEN` (not a skip): an upgrade court cannot certify a subject
/// that was never built, and the exact build command travels in the failure.
fn workspace_bin(name: &str, build_hint: &str) -> PathBuf {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    for profile in ["debug", "release"] {
        let candidate = root.join("target").join(profile).join(name);
        if candidate.exists() {
            return candidate;
        }
    }
    panic!(
        "BUILD_BROKEN: workspace binary {name:?} not found under target/{{debug,release}} \
         (root {}). Build it first: {build_hint}",
        root.display()
    );
}

/// Run one child process with piped capture and a hard wall-clock ceiling.
fn run_captured(bin: &Path, args: &[&str]) -> RunOutcome {
    let mut child = Command::new(bin)
        .args(args)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|e| panic!("SPAWN_FAILED: {bin:?} {args:?}: {e}"));
    let stdout_pipe = child.stdout.take().expect("stdout piped");
    let stderr_pipe = child.stderr.take().expect("stderr piped");
    let out_handle = std::thread::spawn(move || {
        let mut buf = String::new();
        let _ = BufReader::new(stdout_pipe).read_to_string(&mut buf);
        buf
    });
    let err_handle = std::thread::spawn(move || {
        let mut buf = String::new();
        let _ = BufReader::new(stderr_pipe).read_to_string(&mut buf);
        buf
    });
    match wait_or_kill(child, VERIFIER_DEADLINE) {
        Some(status) => RunOutcome {
            code: status.code(),
            stdout: out_handle.join().unwrap_or_default(),
            stderr: err_handle.join().unwrap_or_default(),
        },
        None => panic!("VERIFIER_TIMEOUT: {bin:?} {args:?} exceeded {VERIFIER_DEADLINE:?}"),
    }
}

/// Wait for child exit within `limit` by blocking on a channel fed by a waiter
/// thread (observable: process exit). On expiry the child is SIGKILLed by pid
/// and reaped; returns None. Blocks on the channel only.
fn wait_or_kill(mut child: Child, limit: Duration) -> Option<std::process::ExitStatus> {
    let pid = child.id();
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let _ = tx.send(child.wait());
    });
    match rx.recv_timeout(limit) {
        Ok(status) => Some(status.expect("wait on live child")),
        Err(_) => {
            let _ = Command::new("kill").args(["-9", &pid.to_string()]).status();
            let _ = rx.recv();
            None
        }
    }
}

fn ggen_bin() -> PathBuf {
    workspace_bin("ggen", "cargo build -p ggen-cli-lib --bin ggen")
}

fn write_json(dir: &TempDir, name: &str, value: &Value) -> PathBuf {
    let path = dir.path().join(name);
    std::fs::write(
        &path,
        serde_json::to_string_pretty(value).expect("fixture serializes"),
    )
    .expect("fixture write");
    path
}

// ── court 1: ggen sjira frontier ──────────────────────────────────────────

/// The one origin authority the embedded canonical semantic-jira-pack index
/// admits hands-free (golden fixtures + receipts/L03, EXIT=0).
const CANONICAL_ORIGIN_AUTHORITY: &str =
    "https://ggen-igniter.dev/ontology/semantic-jira#objective-code-work-authority";

/// An origin authority no authority index admits — the fail-closed probe.
const FOREIGN_ORIGIN_AUTHORITY: &str =
    "https://upgrade-court.invalid/ontology/unadmitted-authority";

/// A minimal admitted-shaped WorkOrder (Elixir SemanticJira SoT flat map,
/// modeled on crates/ggen-sjira/tests/fixtures/golden_frontier_orders.json
/// but self-contained: this court carries its own fixtures).
fn work_order(identity: &str, origin_authority: &str, dependencies: Value) -> Value {
    json!({
        "identity": identity,
        "title": format!("Upgrade court order {identity}"),
        "description": "Independent upgrade-court fixture (A05); law-derived, self-contained.",
        "subject": format!("urn:subject:{identity}"),
        "repository": "seanchatmangpt/ggen",
        "base_sha": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        "standing": "UNKNOWN",
        "evidence_ceiling": "repository-local",
        "promotion_rule": "exact subject and independent evidence",
        "replay_identity": format!("semantic-jira:upgrade-court:{identity}"),
        "dependencies": dependencies,
        "required_courts": ["court:test"],
        "required_evidence": ["source"],
        "acceptance": ["acceptance:test"],
        "falsifiers": ["falsifier:test"],
        "projections": ["jira"],
        "required_receipt_classes": ["verification"],
        "path_scope": ["lib/"],
        "authority_requirement": "NONE",
        "origin_authority": origin_authority,
    })
}

fn frontier_verdict(out: &RunOutcome, ctx: &str) -> Value {
    serde_json::from_str(out.stdout.trim()).unwrap_or_else(|e| {
        panic!(
            "COURT_REFUSED: {ctx}: `ggen sjira frontier` stdout is not JSON ({e}); \
             exit={:?} stdout={:?} stderr={:?}",
            out.code, out.stdout, out.stderr
        )
    })
}

fn run_frontier(dir: &TempDir, orders: &Value) -> (RunOutcome, Value) {
    let orders_path = write_json(dir, "orders.json", orders);
    let bin = ggen_bin();
    let out = run_captured(
        &bin,
        &[
            "sjira",
            "frontier",
            "--orders-path",
            orders_path.to_str().expect("utf8 path"),
        ],
    );
    let verdict = frontier_verdict(&out, "frontier run");
    (out, verdict)
}

/// AC-04 hands-free eligibility: an UNKNOWN order whose origin authority is
/// admitted by the embedded canonical index is selected, with `authority`
/// still NONE (selection never creates authority) and nothing blocked.
#[test]
fn sjira_frontier_hands_free_selects_canonical_authority_order() {
    let dir = TempDir::new().expect("tempdir");
    let orders = json!({
        "work_orders": [work_order("UPG-FRONT-A", CANONICAL_ORIGIN_AUTHORITY, json!([]))],
    });
    let (out, verdict) = run_frontier(&dir, &orders);

    assert_eq!(
        out.code,
        Some(0),
        "frontier must exit 0; stderr={:?}",
        out.stderr
    );
    assert_eq!(
        verdict["eligible_count"],
        json!(1),
        "COURT_REFUSED: canonical-authority order must be eligible; verdict={verdict}"
    );
    let eligible = verdict["eligible"]
        .as_array()
        .expect("eligible is an array");
    assert_eq!(eligible.len(), 1, "exactly one eligible; verdict={verdict}");
    let candidate = &eligible[0];
    assert_eq!(candidate["identity"], json!("UPG-FRONT-A"));
    assert_eq!(
        candidate["authority"],
        json!("NONE"),
        "selection never creates authority (kernel law)"
    );
    assert_eq!(
        candidate["origin_authority"],
        json!(CANONICAL_ORIGIN_AUTHORITY)
    );
    assert!(
        !candidate["path_scope"]
            .as_array()
            .expect("path_scope")
            .is_empty(),
        "candidate carries its bounded path scope"
    );
    assert!(
        !candidate["concurrency_key"]
            .as_str()
            .expect("concurrency_key")
            .is_empty(),
        "candidate carries its concurrency key"
    );
    assert!(
        verdict["blocked"]
            .as_array()
            .expect("blocked array")
            .is_empty(),
        "nothing blocked when every order is eligible; verdict={verdict}"
    );
}

/// Fail-closed on unadmitted origin: a foreign `origin_authority` blocks the
/// order with the typed reason `origin_not_admitted` — never a silent pass.
#[test]
fn sjira_frontier_blocks_unadmitted_origin_typed() {
    let dir = TempDir::new().expect("tempdir");
    let orders = json!({
        "work_orders": [work_order("UPG-FRONT-F", FOREIGN_ORIGIN_AUTHORITY, json!([]))],
    });
    let (out, verdict) = run_frontier(&dir, &orders);

    assert_eq!(
        out.code,
        Some(0),
        "selection itself still succeeds; stderr={:?}",
        out.stderr
    );
    assert_eq!(
        verdict["eligible_count"],
        json!(0),
        "COURT_REFUSED: unadmitted origin must not be selected; verdict={verdict}"
    );
    let blocked = verdict["blocked"].as_array().expect("blocked array");
    assert_eq!(
        blocked.len(),
        1,
        "the foreign-origin order is blocked; verdict={verdict}"
    );
    assert_eq!(blocked[0]["reason"], json!("origin_not_admitted"));
    assert_eq!(blocked[0]["identity"], json!("UPG-FRONT-F"));
}

/// Dependency gating: B requires upstream A at standing ALIVE via a typed
/// `requiresReceipt` edge; absent upstream evidence B is blocked with
/// `dependencies_unsatisfied` naming A, while A itself is eligible.
#[test]
fn sjira_frontier_gates_unsatisfied_dependencies() {
    let dir = TempDir::new().expect("tempdir");
    let orders = json!({
        "work_orders": [
            work_order("UPG-FRONT-A", CANONICAL_ORIGIN_AUTHORITY, json!([])),
            work_order(
                "UPG-FRONT-B",
                CANONICAL_ORIGIN_AUTHORITY,
                json!([
                    {
                        "upstream": "UPG-FRONT-A",
                        "type": "requiresReceipt",
                        "required_standing": "ALIVE"
                    }
                ]),
            ),
        ],
    });
    let (out, verdict) = run_frontier(&dir, &orders);

    assert_eq!(out.code, Some(0), "stderr={:?}", out.stderr);
    assert_eq!(
        verdict["eligible_count"],
        json!(1),
        "COURT_REFUSED: only the root order is eligible; verdict={verdict}"
    );
    let eligible = verdict["eligible"].as_array().expect("eligible array");
    assert_eq!(eligible[0]["identity"], json!("UPG-FRONT-A"));
    let blocked = verdict["blocked"].as_array().expect("blocked array");
    assert_eq!(blocked.len(), 1, "verdict={verdict}");
    assert_eq!(blocked[0]["identity"], json!("UPG-FRONT-B"));
    assert_eq!(
        blocked[0]["reason"],
        json!("dependencies_unsatisfied"),
        "typed dependency reason; verdict={verdict}"
    );
    let named = blocked[0]["dependencies"]
        .as_array()
        .expect("unsatisfied upstreams named");
    assert!(
        named.iter().any(|d| d == &json!("UPG-FRONT-A")),
        "blocked entry names the unsatisfied upstream; verdict={verdict}"
    );
}

/// Typed refusal law: kernel refusals exit 1 with the machine-greppable
/// `REFUSED:SEMANTIC_JIRA` marker; an unreadable orders file refuses with
/// `cannot read`. A malformed input never yields a selection verdict.
#[test]
fn sjira_frontier_refusals_are_typed_and_fail_closed() {
    let bin = ggen_bin();

    // (a) unreadable orders file — before the kernel is consulted.
    let out = run_captured(
        &bin,
        &[
            "sjira",
            "frontier",
            "--orders-path",
            "/definitely/not/here/orders.json",
        ],
    );
    assert_eq!(
        out.code,
        Some(1),
        "unreadable orders file must exit 1; stdout={:?} stderr={:?}",
        out.stdout,
        out.stderr
    );
    assert!(
        out.combined().contains("cannot read"),
        "refusal names the unreadable file; combined={:?}",
        out.combined()
    );

    // (b) valid JSON, invalid envelope — decode refusal carries the typed
    // `REFUSED:SEMANTIC_JIRA` prefix (cli boundary law).
    let dir = TempDir::new().expect("tempdir");
    let path = write_json(&dir, "not-orders.json", &json!("just-a-string"));
    let out = run_captured(
        &bin,
        &[
            "sjira",
            "frontier",
            "--orders-path",
            path.to_str().expect("utf8 path"),
        ],
    );
    assert_eq!(
        out.code,
        Some(1),
        "invalid envelope must exit 1; stdout={:?} stderr={:?}",
        out.stdout,
        out.stderr
    );
    assert!(
        out.combined().contains("REFUSED:SEMANTIC_JIRA"),
        "COURT_REFUSED: decode refusal must carry the typed marker; combined={:?}",
        out.combined()
    );
}

/// Determinism (μ law): the same orders file admits to byte-identical
/// frontier verdicts across runs — selection is a function of the input.
#[test]
fn sjira_frontier_selection_is_deterministic() {
    let dir = TempDir::new().expect("tempdir");
    let orders = json!({
        "work_orders": [
            work_order("UPG-FRONT-A", CANONICAL_ORIGIN_AUTHORITY, json!([])),
            work_order("UPG-FRONT-F", FOREIGN_ORIGIN_AUTHORITY, json!([])),
        ],
    });
    let orders_path = write_json(&dir, "orders.json", &orders);
    let bin = ggen_bin();
    let args = [
        "sjira",
        "frontier",
        "--orders-path",
        orders_path.to_str().expect("utf8 path"),
    ];
    let first = run_captured(&bin, &args);
    let second = run_captured(&bin, &args);

    assert_eq!(first.code, Some(0), "stderr={:?}", first.stderr);
    assert_eq!(second.code, Some(0), "stderr={:?}", second.stderr);
    assert_eq!(
        first.stdout, second.stdout,
        "COURT_REFUSED: frontier output drifted between identical runs"
    );
}

// ── court 2: ggen-mcp stdio introspection ─────────────────────────────────

struct McpClient {
    child: Child,
    stdin: ChildStdin,
    rx: Receiver<String>,
    stderr_rx: Receiver<String>,
}

fn spawn_mcp() -> McpClient {
    let bin = workspace_bin("ggen-mcp", "cargo build -p ggen-mcp --bin ggen-mcp");
    let mut child = Command::new(&bin)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|e| panic!("SPAWN_FAILED: ggen-mcp: {e}"));
    let stdin = child.stdin.take().expect("stdin piped");
    let stdout = child.stdout.take().expect("stdout piped");
    let stderr = child.stderr.take().expect("stderr piped");

    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let reader = BufReader::new(stdout);
        for line in reader.lines() {
            match line {
                Ok(l) => {
                    if tx.send(l).is_err() {
                        break;
                    }
                }
                Err(_) => break,
            }
        }
    });
    let (etx, erx) = mpsc::channel();
    std::thread::spawn(move || {
        let mut buf = String::new();
        let _ = BufReader::new(stderr).read_to_string(&mut buf);
        let _ = etx.send(buf);
    });

    McpClient {
        child,
        stdin,
        rx,
        stderr_rx: erx,
    }
}

impl McpClient {
    fn stderr_so_far(&self) -> String {
        let mut buf = String::new();
        while let Ok(chunk) = self.stderr_rx.try_recv() {
            buf.push_str(&chunk);
        }
        buf
    }

    /// Write one JSON-RPC frame as a single NDJSON line. stdout purity is
    /// asserted on every line received, in [`Self::wait_response`].
    fn send(&mut self, frame: Value) {
        let mut line = frame.to_string();
        line.push('\n');
        self.stdin.write_all(line.as_bytes()).unwrap_or_else(|e| {
            panic!(
                "MCP_EOF: stdin write failed ({e}); stderr={:?}",
                self.stderr_so_far()
            )
        });
        self.stdin.flush().expect("flush ggen-mcp stdin");
    }

    /// One stdout line must be exactly one JSON-RPC 2.0 frame — the
    /// "stdout is sacred" law. Returns the parsed frame.
    fn assert_frame(&self, line: &str, ctx: &str) -> Value {
        let frame: Value = serde_json::from_str(line.trim()).unwrap_or_else(|e| {
            panic!("STDOUT_NOT_FRAMES: {ctx}: ggen-mcp stdout line {line:?} is not JSON ({e})")
        });
        assert!(
            frame.get("jsonrpc").and_then(Value::as_str) == Some("2.0"),
            "STDOUT_NOT_FRAMES: {ctx}: stdout line is not a JSON-RPC 2.0 frame: {line:?}"
        );
        frame
    }

    /// Receive the response with the given id, purity-checking every line
    /// that arrives (notifications and unsolicited frames are tolerated on
    /// the wire but never exempted from the purity law).
    fn wait_response(&mut self, id: u64, ctx: &str) -> Value {
        let deadline = Instant::now() + MCP_STEP_DEADLINE;
        loop {
            if Instant::now() >= deadline {
                panic!(
                    "MCP_TIMEOUT: no response to id={id} ({ctx}) within {MCP_STEP_DEADLINE:?}; \
                     stderr={:?}",
                    self.stderr_so_far()
                );
            }
            match self.rx.recv_timeout(Duration::from_secs(1)) {
                Ok(line) => {
                    let frame = self.assert_frame(&line, ctx);
                    if frame.get("id").and_then(Value::as_i64) == Some(id as i64) {
                        return frame;
                    }
                }
                Err(RecvTimeoutError::Timeout) => continue,
                Err(RecvTimeoutError::Disconnected) => panic!(
                    "MCP_EOF: ggen-mcp stdout closed before {ctx} response id={id}; stderr={:?}",
                    self.stderr_so_far()
                ),
            }
        }
    }

    /// Close stdin (EOF) and require the server to exit within the grace
    /// ceiling — no hang, no crash-loop on clean client disconnect.
    fn shut_down(self) {
        drop(self.stdin);
        if wait_or_kill(self.child, MCP_SHUTDOWN_DEADLINE).is_none() {
            panic!(
                "MCP_SHUTDOWN_TIMEOUT: ggen-mcp did not exit within \
                 {MCP_SHUTDOWN_DEADLINE:?} of stdin EOF"
            );
        }
    }
}

fn mcp_initialize(client: &mut McpClient) -> Value {
    client.send(json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": "initialize",
        "params": {
            "protocolVersion": "2024-11-05",
            "capabilities": {},
            "clientInfo": {"name": "upgrade-court", "version": "0.0.0"}
        }
    }));
    let resp = client.wait_response(1, "initialize");
    let result = resp
        .get("result")
        .unwrap_or_else(|| panic!("COURT_REFUSED: initialize returned no result: {resp}"));

    let protocol = result["protocolVersion"].as_str().unwrap_or_default();
    assert!(
        !protocol.is_empty(),
        "COURT_REFUSED: initialize result carries empty protocolVersion: {resp}"
    );
    let server_info = &result["serverInfo"];
    assert_eq!(
        server_info["name"],
        json!("ggen-mcp"),
        "COURT_REFUSED: serverInfo.name must be ggen-mcp: {resp}"
    );
    assert!(
        !server_info["version"]
            .as_str()
            .unwrap_or_default()
            .is_empty(),
        "COURT_REFUSED: serverInfo.version must be non-empty: {resp}"
    );
    assert!(
        result["capabilities"]["tools"].is_object(),
        "COURT_REFUSED: capabilities.tools must be advertised: {resp}"
    );
    assert!(
        result["capabilities"]["resources"].is_object(),
        "COURT_REFUSED: capabilities.resources must be advertised (CP12): {resp}"
    );
    result.clone()
}

fn mcp_initialized_notification(client: &mut McpClient) {
    client.send(json!({
        "jsonrpc": "2.0",
        "method": "notifications/initialized"
    }));
}

fn mcp_tools_list(client: &mut McpClient) -> Vec<Value> {
    client.send(json!({
        "jsonrpc": "2.0",
        "id": 2,
        "method": "tools/list",
        "params": {}
    }));
    let resp = client.wait_response(2, "tools/list");
    let tools = resp["result"]["tools"]
        .as_array()
        .unwrap_or_else(|| panic!("COURT_REFUSED: tools/list returned no tools array: {resp}"));

    // Documented floor (crate doc: "ten tools, read-only except one").
    assert!(
        tools.len() >= 10,
        "COURT_REFUSED: tools/list exposes {} tools, below the documented floor of 10: {:?}",
        tools.len(),
        resp
    );

    let mut non_read_only: Vec<String> = Vec::new();
    for tool in tools {
        let name = tool["name"].as_str().unwrap_or_default();
        assert!(!name.is_empty(), "every tool carries a name: {tool}");
        assert!(
            !tool["description"].as_str().unwrap_or_default().is_empty(),
            "tool {name:?} carries a non-empty description: {tool}"
        );
        assert!(
            tool["inputSchema"].is_object(),
            "tool {name:?} carries a real inputSchema (no `{{}}` stub): {tool}"
        );
        let annotations = &tool["annotations"];
        assert!(
            annotations.is_object(),
            "tool {name:?} carries annotations (the read-only law surface): {tool}"
        );
        if annotations["readOnlyHint"].as_bool() != Some(true) {
            non_read_only.push(name.to_string());
        }
    }

    // Read-only-except-one law: `ggen_write_apply` is the only tool that is
    // not read-only, and it is destructive.
    assert_eq!(
        non_read_only,
        vec!["ggen_write_apply".to_string()],
        "COURT_REFUSED: read-only-except-one law violated; non-read-only tools: {non_read_only:?}"
    );
    let write_apply = tools
        .iter()
        .find(|t| t["name"] == json!("ggen_write_apply"))
        .expect("ggen_write_apply registered");
    assert_eq!(
        write_apply["annotations"]["destructiveHint"],
        json!(true),
        "ggen_write_apply must be annotated destructive: {write_apply}"
    );

    // The documented introspection workflow tools must all be present.
    let names: Vec<&str> = tools.iter().filter_map(|t| t["name"].as_str()).collect();
    for required in [
        "ggen_check_project",
        "ggen_query_preview",
        "ggen_frontmatter_lint",
        "ggen_sync_dry_run",
        "ggen_write_apply",
        "ggen_receipt_verify",
    ] {
        assert!(
            names.contains(&required),
            "COURT_REFUSED: required introspection tool {required:?} missing; tools={names:?}"
        );
    }
    tools.clone()
}

/// The full introspection contract over a real stdio session: initialize →
/// initialized → tools/list, with stdout purity enforced on every frame.
#[test]
fn mcp_stdio_introspection_contract() {
    let mut client = spawn_mcp();
    mcp_initialize(&mut client);
    mcp_initialized_notification(&mut client);
    let tools = mcp_tools_list(&mut client);
    let names: Vec<&str> = tools.iter().filter_map(|t| t["name"].as_str()).collect();
    assert!(!tools.is_empty(), "COURT_REFUSED: tools/list returned an empty list");
    for required in ["ggen_check_project", "ggen_write_apply", "ggen_receipt_verify"] {
        assert!(
            names.contains(&required),
            "COURT_REFUSED: tool {required:?} missing from tools/list: {names:?}"
        );
    }
    client.shut_down();
}

/// An unknown tool call is refused typed on the wire — an `error` object
/// naming the unknown tool — never a silent success result.
#[test]
fn mcp_stdio_unknown_tool_refused_typed() {
    let mut client = spawn_mcp();
    mcp_initialize(&mut client);
    mcp_initialized_notification(&mut client);

    client.send(json!({
        "jsonrpc": "2.0",
        "id": 3,
        "method": "tools/call",
        "params": {
            "name": "ggen_does_not_exist_upgrade_court_probe",
            "arguments": {}
        }
    }));
    let resp = client.wait_response(3, "unknown-tool tools/call");
    let error = resp
        .get("error")
        .unwrap_or_else(|| panic!("COURT_REFUSED: unknown tool call did not error: {resp}"));
    let message = error["message"].as_str().unwrap_or_default();
    assert!(
        message.to_lowercase().contains("unknown tool"),
        "COURT_REFUSED: typed unknown-tool refusal must name the cause: {resp}"
    );
    client.shut_down();
}

// ── court 3: taffy AOT layout pre-flight ──────────────────────────────────

fn layout_bin() -> PathBuf {
    workspace_bin(
        "ggen-layout-court",
        "cargo build -p ggen-layout-court --bin ggen-layout-court",
    )
}

fn assert_stdout_empty(out: &RunOutcome, ctx: &str) {
    assert!(
        out.stdout.trim().is_empty(),
        "COURT_REFUSED: {ctx}: layout-court stdout must stay empty (verdicts go to stderr); \
         stdout={:?}",
        out.stdout
    );
}

/// Pass fixtures clear every viewport: product (full court: bounds + overlap + metrics + WCAG spacing), pass (overflow path, empty meta), undersize (soft flag only). Exit 0, `ok: fixture=<name>` on stderr, stdout clean.
#[test]
fn layout_preflight_pass_fixtures_clear_every_viewport() {
    for fixture in ["product", "pass", "undersize"] {
        let out = run_captured(&layout_bin(), &[fixture]);
        assert_eq!(
            out.code,
            Some(0),
            "COURT_REFUSED: fixture {fixture:?} must clear the court; stderr={:?}",
            out.stderr
        );
        assert!(
            out.stderr.contains(&format!("ok: fixture={fixture}")),
            "COURT_REFUSED: fixture {fixture:?} must print the ok verdict line; stderr={:?}",
            out.stderr
        );
        assert_stdout_empty(&out, &format!("fixture {fixture:?}"));
    }
}

/// Anti-vacuity half: the negative fixtures MUST fail. If the taffy-backed
/// detector stops detecting overflow, sibling overlap, hard metric gaps, or
/// WCAG 1.4.12 text clipping, these trip. Exit 1, `fail: fixture=<name>`.
#[test]
fn layout_preflight_negative_fixtures_fail_closed() {
    for fixture in ["overflow", "metrics-gap", "text-clip"] {
        let out = run_captured(&layout_bin(), &[fixture]);
        assert_eq!(
            out.code,
            Some(1),
            "COURT_REFUSED: fixture {fixture:?} is a refusal fixture — it must NOT pass \
             (a passing negative fixture means the detector is vacuous); stderr={:?}",
            out.stderr
        );
        assert!(
            out.stderr.contains(&format!("fail: fixture={fixture}")),
            "COURT_REFUSED: fixture {fixture:?} must print the fail verdict line; stderr={:?}",
            out.stderr
        );
        assert_stdout_empty(&out, &format!("fixture {fixture:?}"));
    }
}

/// The undersize soft/hard law: a tiny interactive target is a SOFT flag by
/// default (exit 0) and a refusal only under `--hard-undersize` (exit 1).
#[test]
fn layout_preflight_undersize_is_soft_by_default_hard_on_demand() {
    let soft = run_captured(&layout_bin(), &["undersize"]);
    assert_eq!(
        soft.code,
        Some(0),
        "undersize is soft by default; stderr={:?}",
        soft.stderr
    );

    let hard = run_captured(&layout_bin(), &["--hard-undersize", "undersize"]);
    assert_eq!(
        hard.code,
        Some(1),
        "COURT_REFUSED: --hard-undersize must promote SoftFail::UndersizedTarget to a \
         refusal; stderr={:?}",
        hard.stderr
    );
    assert!(
        hard.stderr.contains("fail: fixture=undersize"),
        "hard-undersize refusal prints the fail verdict; stderr={:?}",
        hard.stderr
    );
}

/// Fail-closed on bad args: an unknown fixture is a typed refusal (exit 1,
/// `unknown fixture`), never a silent pass-through.
#[test]
fn layout_preflight_unknown_fixture_refused() {
    let out = run_captured(&layout_bin(), &["no-such-upgrade-court-fixture"]);
    assert_eq!(out.code, Some(1), "stderr={:?}", out.stderr);
    assert!(
        out.stderr.contains("unknown fixture"),
        "unknown fixture must be named in the refusal; stderr={:?}",
        out.stderr
    );
    assert_stdout_empty(&out, "unknown fixture");
}

/// Determinism (μ law): the same fixture computes byte-identical verdicts
/// across runs — AOT layout is a function of the subject, not the clock.
#[test]
fn layout_preflight_is_deterministic() {
    let first = run_captured(&layout_bin(), &["product"]);
    let second = run_captured(&layout_bin(), &["product"]);
    assert_eq!(first.code, Some(0), "stderr={:?}", first.stderr);
    assert_eq!(second.code, Some(0), "stderr={:?}", second.stderr);
    assert_eq!(
        first.stderr, second.stderr,
        "COURT_REFUSED: layout verdict drifted between identical runs"
    );
    assert_eq!(first.stdout, second.stdout);
}

/// The JSON-subject adapter entry (`layout_court`) refuses an unreadable
/// subject with exit 2 and the structured `subject_missing_or_unreadable`
/// verdict on stderr — the fail-closed contract zcode adapters rely on.
#[test]
fn layout_court_json_subject_missing_refused_typed() {
    let bin = workspace_bin(
        "layout_court",
        "cargo build -p ggen-layout-court --bin layout_court",
    );
    let out = run_captured(
        &bin,
        &[
            "--subject",
            "/definitely/not/here/upgrade-court-subject.json",
        ],
    );
    assert_eq!(
        out.code,
        Some(2),
        "missing subject exits 2; stdout={:?} stderr={:?}",
        out.stdout,
        out.stderr
    );
    let verdict: Value = serde_json::from_str(out.stderr.trim()).unwrap_or_else(|e| {
        panic!(
            "COURT_REFUSED: layout_court stderr is not structured JSON ({e}); stderr={:?}",
            out.stderr
        )
    });
    assert_eq!(verdict["ok"], json!(false), "verdict={verdict}");
    assert_eq!(verdict["exit"], json!(2), "verdict={verdict}");
    assert_eq!(
        verdict["error"],
        json!("subject_missing_or_unreadable"),
        "verdict={verdict}"
    );
    assert_stdout_empty(&out, "missing subject");
}

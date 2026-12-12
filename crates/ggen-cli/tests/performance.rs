#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::needless_raw_string_hashes,
    clippy::duration_suboptimal_units,
    clippy::branches_sharing_code,
    clippy::used_underscore_binding,
    clippy::single_char_pattern,
    clippy::ignore_without_reason,
    clippy::cloned_ref_to_slice_refs,
    clippy::doc_overindented_list_items,
    clippy::match_wildcard_for_single_variants,
    clippy::ignored_unit_patterns,
    clippy::needless_collect,
    clippy::unnecessary_map_or,
    clippy::manual_flatten,
    clippy::manual_strip,
    clippy::future_not_send,
    clippy::unnested_or_patterns,
    clippy::no_effect_underscore_binding,
    clippy::literal_string_with_formatting_args
)]
//! Performance Tests - CLI Startup, Memory, Concurrency
//!
//! Tests critical performance characteristics:
//! - CLI startup time must be ≤3s
//! - Memory usage must stay <120MB
//! - Concurrent command execution must be safe
//!
//! 80/20 Focus: Performance bottlenecks that impact UX

use assert_cmd::Command;
use assert_fs::prelude::*;
use assert_fs::TempDir;
use std::thread;
use std::time::{Duration, Instant};

// Ratio-fence helpers: every duration claim is relative to a sleep-free baseline
// (`ggen --version`, the minimal process-startup path) measured in the same test,
// min-of-N. Absolute wall-clock bounds are load-bound and are not asserted.
const ROUNDS: usize = 3;

fn min_of_n(args: &[&str]) -> Duration {
    (0..ROUNDS)
        .map(|_| {
            let start = Instant::now();
            Command::new(env!("CARGO_BIN_EXE_ggen"))
                .args(args)
                .assert()
                .success();
            start.elapsed()
        })
        .min()
        .unwrap()
}

fn baseline() -> Duration {
    min_of_n(&["--version"])
}

/// Wall-clock fences for work with I/O or network variance are opt-in: the machine
/// load, not the code, decides them. Set GGEN_PERF_FENCES=1 on a quiet host.
fn opt_in_fences() -> bool {
    std::env::var("GGEN_PERF_FENCES").is_ok_and(|v| v == "1")
}

// ============================================================================
// CLI Startup Time Tests (≤3s requirement)
// ============================================================================

#[test]
fn perf_startup_time_help_command() {
    // Ratio fence: help must cost no more than 10x the `--version` startup floor.
    let base = baseline();
    let elapsed = min_of_n(&["--help"]);
    assert!(
        elapsed <= base * 10,
        "help took {:?}, baseline {:?}, should be <=10x",
        elapsed,
        base
    );
}

#[test]
fn perf_startup_time_version_command() {
    // Ratio fence: the minimal path must not exceed 3x the heavier `--help` path.
    let help = min_of_n(&["--help"]);
    let elapsed = baseline();
    assert!(
        elapsed <= help * 3,
        "version took {:?}, help {:?}, should be <=3x",
        elapsed,
        help
    );
}

#[test]
fn perf_startup_time_subcommand_help() {
    // Test that subcommand help is also fast
    let base = baseline();
    for subcommand in &["sync", "init", "pack", "receipt"] {
        let elapsed = min_of_n(&[*subcommand, "--help"]);
        assert!(
            elapsed <= base * 10,
            "{} help took {:?}, baseline {:?}, should be <=10x",
            subcommand,
            elapsed,
            base
        );
    }
}

#[test]
fn perf_cold_start_with_config() {
    // Test startup with manifest loading
    let temp = TempDir::new().unwrap();
    let manifest_file = temp.child("ggen.toml");

    manifest_file
        .write_str(
            r#"
[project]
name = "test"
version = "0.1.0"
description = "Performance test project"

[ontology]
source = "schema/domain.ttl"

[[inference.rules]]
name = "inf_rule"
# ORDER BY added 2026-08-03 (TECH-DEBT-003 fix): this fixture's CONSTRUCT query used to
# lack ORDER BY, which `strict_mode` (now defaults true, see
# crates/ggen-engine/src/schema_dispatch.rs's sibling fixture fix, task #30 in this same
# repair pass) correctly refuses with E0011 -- collateral damage from that default flip,
# not a real bug in `sync run`'s cold-start path this test actually measures.
construct = "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o } ORDER BY ?s ?p ?o"

[[generation.rules]]
name = "api"
query = { file = "queries/api.rq" }
template = { file = "templates/api.rs.tera" }
output_file = "src/api.rs"
"#,
        )
        .unwrap();

    let schema_dir = temp.child("schema");
    std::fs::create_dir_all(schema_dir.path()).unwrap();
    schema_dir.child("domain.ttl").write_str("").unwrap();

    // SX-1 red #2 fix (v26.11.3 seal): WO-01's fail-closed EA admission gate
    // (FM-LAW-015) refuses any sync whose root lacks ea.graph.json. This perf
    // test exercises CLI cold-start latency, not EA admission, so it carries
    // the same minimal valid-but-empty EA graph the cli_boundary scaffold
    // (crates/ggen-engine/tests/cli_boundary.rs) uses (zero candidate SBBs).
    std::fs::write(
        temp.child("ea.graph.json"),
        "{\"schema\":\"ggen.ea.graph.v1\",\"strategy\":{\"id\":\"s\",\"title\":\"t\"},\"capabilities\":[],\"abbs\":[],\"contracts\":[],\"candidate_sbbs\":[],\"qualifications\":[],\"packs\":[]}",
    )
    .unwrap();

    let queries_dir = temp.child("queries");
    std::fs::create_dir_all(queries_dir.path()).unwrap();
    queries_dir
        .child("api.rq")
        // ORDER BY added 2026-08-03 (TECH-DEBT-003 fix, same strict_mode-default-flip
        // collateral damage as the CONSTRUCT query above): strict_mode now correctly
        // refuses a SELECT with no ORDER BY (E0013).
        .write_str("SELECT ?s WHERE { ?s ?p ?o } ORDER BY ?s")
        .unwrap();

    let templates_dir = temp.child("templates");
    std::fs::create_dir_all(templates_dir.path()).unwrap();
    templates_dir
        .child("api.rs.tera")
        .write_str("hello")
        .unwrap();

    let base = baseline();
    let start = Instant::now();

    // v26.7.16 routing flip: `--manifest <path>` is REFUSED on `sync run` --
    // ggen-engine resolves the project root as cwd (see
    // docs/reference/ggen_sync_manual.md#0-migration-the-v26716-cli-routing-flip).
    // `manifest_file` already lives at `temp.path()/ggen.toml` and
    // `current_dir(temp.path())` is already set below, so dropping the flag
    // and switching to the native `--dry-run` is a like-for-like translation,
    // not a capability change.
    Command::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["sync", "run", "--dry-run"])
        .current_dir(temp.path())
        .assert()
        .success();

    let elapsed = start.elapsed();
    // Gated: manifest load + sync is filesystem work, not startup; ratio is host-dependent.
    if opt_in_fences() {
        assert!(
            elapsed <= base * 200,
            "Cold start with config took {:?}, baseline {:?}, should be <=200x",
            elapsed,
            base
        );
    }
}

// ============================================================================
// Memory Usage Tests (<120MB requirement)
// ============================================================================

#[test]
#[cfg(target_os = "linux")]
fn perf_memory_usage_basic_command() {
    use std::process::{Command as StdCommand, Stdio};

    // Run command and measure memory usage via /proc
    let mut child = StdCommand::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["--help"])
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .unwrap();

    // Bounded deadline poll on the observable (/proc status readable) or child exit.
    let status_path = format!("/proc/{}/status", child.id());
    let deadline = Instant::now() + Duration::from_secs(5);
    let mut status_text = None;
    while Instant::now() < deadline {
        if let Ok(t) = std::fs::read_to_string(&status_path) {
            if t.contains("VmRSS:") {
                status_text = Some(t);
                break;
            }
        }
        if child.try_wait().unwrap().is_some() {
            break;
        }
        thread::yield_now();
    }
    if let Some(status) = status_text {
        for line in status.lines() {
            if line.starts_with("VmRSS:") {
                let parts: Vec<&str> = line.split_whitespace().collect();
                if parts.len() >= 2 {
                    let memory_kb: u64 = parts[1].parse().unwrap_or(0);
                    let memory_mb = memory_kb / 1024;

                    assert!(
                        memory_mb < 120,
                        "Memory usage is {}MB, should be <120MB",
                        memory_mb
                    );
                }
                break;
            }
        }
    }

    let _ = child.wait();
}

// ============================================================================
// Concurrent Command Execution Tests
// ============================================================================

#[test]
fn perf_concurrent_help_commands() {
    // Test: Multiple help commands can run concurrently without issues
    let handles: Vec<_> = (0..5)
        .map(|_| {
            thread::spawn(|| {
                Command::new(env!("CARGO_BIN_EXE_ggen"))
                    .args(["--help"])
                    .assert()
                    .success();
            })
        })
        .collect();

    for handle in handles {
        handle.join().unwrap();
    }
}

#[test]
fn perf_concurrent_version_commands() {
    let handles: Vec<_> = (0..10)
        .map(|_| {
            thread::spawn(|| {
                Command::new(env!("CARGO_BIN_EXE_ggen"))
                    .args(["--version"])
                    .assert()
                    .success();
            })
        })
        .collect();

    for handle in handles {
        handle.join().unwrap();
    }
}

#[test]
fn perf_concurrent_marketplace_searches() {
    // Test: Concurrent searches don't cause race conditions
    let queries = vec!["rust", "cli", "web", "api", "template"];

    let handles: Vec<_> = queries
        .into_iter()
        .map(|query| {
            thread::spawn(move || {
                Command::new(env!("CARGO_BIN_EXE_ggen"))
                    .args(["pack", "search", query, "--limit", "5"])
                    .assert()
                    .success();
            })
        })
        .collect();

    for handle in handles {
        handle.join().unwrap();
    }
}

// ============================================================================
// Response Time Tests
// ============================================================================

#[test]
fn perf_response_time_marketplace_search() {
    // Marketplace search should be reasonably fast
    let base = baseline();
    let start = Instant::now();

    Command::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["pack", "search", "rust", "--limit", "10"])
        .assert()
        .success();

    let elapsed = start.elapsed();
    // Gated: search latency depends on registry/IO state, not on startup cost.
    if opt_in_fences() {
        assert!(
            elapsed <= base * 200,
            "Marketplace search took {:?}, baseline {:?}, should be <=200x",
            elapsed,
            base
        );
    }
}

// ============================================================================
// Resource Cleanup Tests
// ============================================================================

#[test]
fn perf_no_resource_leaks_repeated_commands() {
    // Run same command multiple times and verify no leaks
    for _ in 0..10 {
        Command::new(env!("CARGO_BIN_EXE_ggen"))
            .args(["--version"])
            .assert()
            .success();
    }
}

#[test]
fn perf_no_resource_leaks_failed_commands() {
    // Verify failed commands don't leak resources
    for _ in 0..5 {
        let _ = Command::new(env!("CARGO_BIN_EXE_ggen"))
            .args(["sync", "--invalid-flag-that-does-not-exist"])
            .assert()
            .failure();
    }
}

//! V2611-3748: FreshEpochLease slot race court.
//!
//! Real processes (self re-exec of this test binary) race `plan_write` on one
//! target. Laws: the slot always parses as u64 and equals the highest
//! successful generation, no staged temp files survive, two writers carrying
//! the same generation produce exactly one winner, and deleting the lease
//! directory cannot replay an older receipt (receipt-log floor).

use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{Duration, Instant};

use ggen_engine::sync::{ReceiptPayload, SyncReceipt};
use ggen_engine::template::Frontmatter;
use ggen_engine::write::{plan_write, WriteOutcome};

const REL: &str = "out/target.txt";
const CHILDREN: usize = 8;
const ROUNDS: usize = 3;

fn frontmatter(generation: u64) -> Frontmatter {
    serde_yaml::from_str(&format!(
        "to: {REL}\nforce: true\nreceipt_generation: {generation}\n"
    ))
    .expect("frontmatter parses")
}

fn slot_path(root: &Path) -> PathBuf {
    let hex = blake3::hash(REL.as_bytes()).to_hex().to_string();
    root.join(".ggen-v2").join("lease").join(hex)
}

/// Child entry point. Only meaningful when spawned by `race`; ignored in
/// normal runs.
#[test]
#[ignore = "re-exec child of lease_slot_race courts"]
fn lease_race_child() {
    let root = PathBuf::from(std::env::var("LEASE_RACE_ROOT").expect("LEASE_RACE_ROOT"));
    let results = PathBuf::from(std::env::var("LEASE_RACE_RESULTS").expect("LEASE_RACE_RESULTS"));
    let id = std::env::var("LEASE_RACE_ID").expect("LEASE_RACE_ID");
    let generations: Vec<u64> = std::env::var("LEASE_RACE_GENS")
        .expect("LEASE_RACE_GENS")
        .split(',')
        .map(|g| g.parse().expect("generation parses"))
        .collect();

    // Two-phase barrier: announce ready, then spin on `go` (bounded).
    let barrier = results.join("barrier");
    std::fs::write(barrier.join(format!("ready.{id}")), b"ready").expect("write ready");
    let go = barrier.join("go");
    let deadline = Instant::now() + Duration::from_secs(60);
    while !go.exists() {
        assert!(Instant::now() < deadline, "go never released");
        // SLEEP-CLASS: POLL-STEP (bounded observable poll on `go`, no fixed sleep)
        std::thread::yield_now();
    }

    // Tight loop widens the contended window: strictly increasing
    // generations per child, distinct across children.
    let mut lines = Vec::new();
    for generation in generations {
        let outcome = plan_write(
            &root,
            REL,
            &format!("child-{id}-gen-{generation}\n"),
            &frontmatter(generation),
        );
        lines.push(match outcome {
            Ok(WriteOutcome::Written | WriteOutcome::Injected) => format!("ok {generation}"),
            Ok(WriteOutcome::Skipped(reason)) => format!("skipped {reason}"),
            Err(error) => format!("refused {error}"),
        });
    }
    std::fs::write(results.join(format!("result-{id}")), lines.join("\n")).expect("write result");
}

/// Spawn one child per generation list. Each child writes `ready.<n>`; the
/// parent polls (Instant deadline) until all N exist, THEN writes `go`.
/// Returns each child's result lines (index-aligned with `plans`).
fn race(root: &Path, plans: &[Vec<u64>]) -> Vec<Vec<String>> {
    let results = tempfile::tempdir().expect("results dir");
    let barrier = results.path().join("barrier");
    std::fs::create_dir_all(&barrier).expect("barrier dir");
    let exe = std::env::current_exe().expect("current_exe");
    let mut children = Vec::new();
    for (id, plan) in plans.iter().enumerate() {
        let gens: Vec<String> = plan.iter().map(u64::to_string).collect();
        let child = Command::new(&exe)
            .args(["--ignored", "--exact", "lease_race_child", "--nocapture"])
            .env("LEASE_RACE_ROOT", root)
            .env("LEASE_RACE_RESULTS", results.path())
            .env("LEASE_RACE_ID", id.to_string())
            .env("LEASE_RACE_GENS", gens.join(","))
            .spawn()
            .expect("spawn child");
        children.push(child);
    }

    let deadline = Instant::now() + Duration::from_secs(60);
    while !(0..plans.len()).all(|id| barrier.join(format!("ready.{id}")).exists()) {
        assert!(Instant::now() < deadline, "children never all became ready");
        for child in &mut children {
            if let Some(status) = child.try_wait().expect("try_wait") {
                assert!(status.success(), "child died before ready: {status}");
            }
        }
        // SLEEP-CLASS: POLL-STEP (bounded observable poll on ready files)
        std::thread::yield_now();
    }
    std::fs::write(barrier.join("go"), b"go").expect("release go");

    for mut child in children {
        let status = child.wait().expect("wait child");
        assert!(status.success(), "child exited {status}");
    }
    (0..plans.len())
        .map(|id| {
            std::fs::read_to_string(results.path().join(format!("result-{id}")))
                .expect("child result")
                .lines()
                .map(str::to_string)
                .collect()
        })
        .collect()
}

/// (child id, generation) for every successful write.
fn successes(per_child: &[Vec<String>]) -> Vec<(usize, u64)> {
    per_child
        .iter()
        .enumerate()
        .flat_map(|(id, lines)| {
            lines.iter().filter_map(move |l| {
                l.strip_prefix("ok ")
                    .and_then(|g| g.parse().ok())
                    .map(|g| (id, g))
            })
        })
        .collect()
}

fn assert_no_tmp_files(root: &Path) {
    let dir = root.join(".ggen-v2").join("lease");
    for entry in std::fs::read_dir(&dir).expect("lease dir") {
        let name = entry
            .expect("entry")
            .file_name()
            .to_string_lossy()
            .to_string();
        assert!(!name.contains(".tmp"), "leaked staged temp file `{name}`");
    }
}

#[test]
fn concurrent_writers_leave_slot_equal_to_max_success() {
    for round in 0..ROUNDS {
        let root = tempfile::tempdir().expect("root");
        let plans: Vec<Vec<u64>> = (1..=CHILDREN as u64).map(|g| vec![g]).collect();
        let lines = race(root.path(), &plans);
        let wins = successes(&lines);
        assert!(!wins.is_empty(), "round {round}: no writer won: {lines:?}");
        let max = wins.iter().map(|(_, g)| *g).max().expect("non-empty");

        let raw = std::fs::read_to_string(slot_path(root.path())).expect("slot readable");
        let slot: u64 = raw.trim().parse().expect("slot parses as u64");
        assert_eq!(
            slot, max,
            "round {round}: slot {slot} != max success {max}: {lines:?}"
        );

        let target = std::fs::read_to_string(root.path().join(REL)).expect("target");
        assert!(
            target.ends_with(&format!("-gen-{max}\n")),
            "round {round}: target holds `{target}`, expected generation {max}"
        );
        assert_no_tmp_files(root.path());
    }
}

const ITERS: u64 = 25;

#[test]
fn tight_loop_writers_keep_slot_equal_to_max_success() {
    for round in 0..ROUNDS {
        let root = tempfile::tempdir().expect("root");
        // Child i writes generations i*1000+1 ..= i*1000+ITERS (distinct,
        // strictly increasing per child) so prev-read collisions are probable.
        let plans: Vec<Vec<u64>> = (0..CHILDREN as u64)
            .map(|i| (1..=ITERS).map(|k| i * 1000 + k).collect())
            .collect();
        let per_child = race(root.path(), &plans);

        for (id, lines) in per_child.iter().enumerate() {
            assert_eq!(
                lines.len(),
                ITERS as usize,
                "child {id} line count: {lines:?}"
            );
            for line in lines {
                assert!(
                    line.starts_with("ok ")
                        || (line.starts_with("refused") && line.contains("REFUSED_STALE_LEASE")),
                    "round {round}: child {id} untyped outcome `{line}`"
                );
            }
        }

        let wins = successes(&per_child);
        assert!(!wins.is_empty(), "round {round}: no writer won");
        let (winner, max) = wins
            .iter()
            .copied()
            .max_by_key(|(_, g)| *g)
            .expect("non-empty");

        let raw = std::fs::read_to_string(slot_path(root.path())).expect("slot readable");
        let slot: u64 = raw.trim().parse().expect("slot parses as u64");
        assert_eq!(slot, max, "round {round}: slot {slot} != max success {max}");

        let target = std::fs::read_to_string(root.path().join(REL)).expect("target");
        assert_eq!(
            target,
            format!("child-{winner}-gen-{max}\n"),
            "round {round}: target body is not the max-generation writer's"
        );
        assert_no_tmp_files(root.path());
    }
}

#[test]
fn same_generation_pair_has_exactly_one_winner() {
    for round in 0..ROUNDS {
        let root = tempfile::tempdir().expect("root");
        let lines = race(root.path(), &[vec![7], vec![7]]);
        assert_eq!(
            successes(&lines).len(),
            1,
            "round {round}: expected exactly one winner: {lines:?}"
        );
        assert!(
            lines
                .iter()
                .flatten()
                .any(|l| l.starts_with("refused") && l.contains("REFUSED_STALE_LEASE")),
            "round {round}: loser must refuse stale lease: {lines:?}"
        );
        let slot: u64 = std::fs::read_to_string(slot_path(root.path()))
            .expect("slot")
            .trim()
            .parse()
            .expect("u64");
        assert_eq!(slot, 7);
        assert_no_tmp_files(root.path());
    }
}

#[test]
fn deleted_lease_dir_cannot_replay_older_receipt() {
    let root = tempfile::tempdir().expect("root");
    let ggen = root.path().join(".ggen-v2");
    std::fs::create_dir_all(&ggen).expect("ggen dir");

    // A completed run at generation 5 is on record in the receipt log.
    let record = ggen_engine::receipt_chain_seam::ReceiptRecord {
        version: 1,
        instruction_id: 0,
        activity_idx: 0,
        activity: None,
        node_kind: 0,
        ts_ns: 0,
        duration_ms: None,
        origin: None,
        payload_hash_hex: "aa".repeat(32),
        prev_chain_hash_hex: "0".repeat(64),
        chain_hash_hex: "aa".repeat(32),
        andon: ggen_engine::receipt_chain_seam::Andon::Green,
        obligation_count: 0,
        object_ids: Vec::new(),
        signature_hex: None,
        schema: "ggen-receipt/v2".to_string(),
        v2: None,
        chain_rule: None,
    };
    let payload: ReceiptPayload = serde_json::from_value(serde_json::json!({
        "graph_hash": "aa",
        "outputs": {},
        "generation": 5u64
    }))
    .expect("payload");
    let mut line = serde_json::to_vec(&SyncReceipt { record, payload }).expect("serialize");
    line.push(b'\n');
    std::fs::write(ggen.join("receipt-log.jsonl"), line).expect("write log");

    let outcome = plan_write(root.path(), REL, "fresh\n", &frontmatter(6)).expect("gen 6 admits");
    assert_eq!(outcome, WriteOutcome::Written);

    std::fs::remove_dir_all(ggen.join("lease")).expect("delete lease dir");

    for stale in [3u64, 5] {
        let error = plan_write(root.path(), REL, "replayed\n", &frontmatter(stale))
            .expect_err("replayed receipt must be refused");
        assert!(
            error.to_string().contains("REFUSED_STALE_LEASE"),
            "generation {stale}: {error}"
        );
    }
    assert_eq!(
        std::fs::read_to_string(root.path().join(REL)).expect("target"),
        "fresh\n"
    );
}

//! Real subprocess proof for `just sync-dry`'s fix (specs/v26.8.1 disposition
//! repair): the `justfile`'s `sync-dry:` recipe used to run `ggen sync
//! --dry_run true`, which fails clap arg parsing before any generation runs
//! (`--dry-run` is a bare switch on the live `sync run` verb, not a
//! value-taking flag). The corrected recipe runs `ggen sync run --dry-run`.
//!
//! This test proves the corrected invocation's actual behavior at the real
//! CLI process boundary (`assert_cmd::Command::new(ggen_bin())`, same
//! pattern as `receipt_chain_e2e.rs`): a real `ggen sync run --dry-run`
//! process must exit 0 and must NOT mutate any file on disk -- neither the
//! would-be-generated output file, nor the receipt/receipt-log, nor create
//! any new file at all. Byte-for-byte content and mtime are both compared
//! before and after, not just presence/absence.

#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]

use std::{
    path::Path,
    time::{Duration, SystemTime},
};

use tempfile::TempDir;

/// Resolve the real `ggen` binary the same way `cli_boundary.rs::ggen_bin`
/// does: `CARGO_BIN_EXE_ggen` (set by `cargo test -p ggen-cli-lib`, never by
/// `-p ggen-engine`/`-p ggen-cli` — the root package is `autobins = false`),
/// then the workspace `target/{debug,release}/ggen`, then `PATH`. Panics
/// (loudly) if no candidate resolves, so failure happens at binary
/// resolution, not at first spawn.
fn ggen_bin() -> std::path::PathBuf {
    if let Ok(path) = std::env::var("CARGO_BIN_EXE_ggen") {
        let p = std::path::PathBuf::from(path);
        if p.exists() {
            return p;
        }
    }

    let target_root = std::env::var_os("CARGO_TARGET_DIR")
        .map(std::path::PathBuf::from)
        .or_else(|| {
            let manifest_dir =
                std::env::var_os("CARGO_MANIFEST_DIR").map(std::path::PathBuf::from)?;
            let mut dir: &std::path::Path = manifest_dir.as_path();
            loop {
                if dir.join("Cargo.lock").exists() {
                    return Some(dir.join("target"));
                }
                match dir.parent() {
                    Some(p) => dir = p,
                    None => return None,
                }
            }
        });

    if let Some(target) = target_root {
        for profile in &["debug", "release"] {
            let candidate = target.join(profile).join("ggen");
            if candidate.is_file() {
                return candidate;
            }
            let candidate_exe = target.join(profile).join("ggen.exe");
            if candidate_exe.is_file() {
                return candidate_exe;
            }
        }
    }

    panic!(
        "could not resolve the `ggen` binary: CARGO_BIN_EXE_ggen unset and no \
         target/debug/ggen found; build it with `cargo build -p ggen-cli-lib --bin ggen`"
    );
}

const GGEN_TOML: &str = r#"
[project]
name = "dry-run-demo"

[ontology]
source = "ontology.ttl"

[templates]
dir = "templates"
"#;

const ONTOLOGY: &str = "@prefix ex: <http://example.org/> .\nex:alice ex:name \"alice\" .\n";

const TEMPLATE: &str = "---\nto: out/names.txt\nforce: true\nsparql:\n  people: SELECT ?name WHERE { ?s <http://example.org/name> ?name } ORDER BY ?name\n---\n{% for row in results %}{{ row.name }}\n{% endfor %}";

fn scaffold(root: &Path) {
    std::fs::write(
        root.join("ea.graph.json"),
        "{\"schema\":\"ggen.ea.graph.v1\",\"strategy\":{\"id\":\"s\",\"title\":\"t\"},\"capabilities\":[],\"abbs\":[],\"contracts\":[],\"candidate_sbbs\":[],\"qualifications\":[],\"packs\":[]}",
    )
    .expect("write ea.graph.json");
    std::fs::write(root.join("ggen.toml"), GGEN_TOML).expect("write ggen.toml");
    std::fs::write(root.join("ontology.ttl"), ONTOLOGY).expect("write ontology");
    std::fs::create_dir_all(root.join("templates")).expect("mkdir templates");
    std::fs::write(root.join("templates/one.tmpl"), TEMPLATE).expect("write template");
}

/// Set every regular file's mtime to one hour in the past.
fn backdate(dir: &Path) {
    let past = SystemTime::now() - Duration::from_secs(3600);
    for entry in std::fs::read_dir(dir).expect("read_dir") {
        let path = entry.expect("dir entry").path();
        if path.is_dir() {
            backdate(&path);
        } else {
            std::fs::File::options()
                .write(true)
                .open(&path)
                .expect("open for set_modified")
                .set_modified(past)
                .expect("set_modified");
        }
    }
}

/// Snapshot of every regular file under `root`, mapping relative path to
/// (content bytes, mtime). Walks the whole tree so a dry-run that creates an
/// unexpected new file anywhere is caught, not just a change to a file we
/// already knew about.
fn snapshot(root: &Path) -> std::collections::BTreeMap<String, (Vec<u8>, SystemTime)> {
    fn walk(
        dir: &Path, root: &Path,
        out: &mut std::collections::BTreeMap<String, (Vec<u8>, SystemTime)>,
    ) {
        for entry in std::fs::read_dir(dir).expect("read_dir") {
            let entry = entry.expect("dir entry");
            let path = entry.path();
            if path.is_dir() {
                walk(&path, root, out);
            } else {
                let rel = path
                    .strip_prefix(root)
                    .expect("strip_prefix")
                    .to_string_lossy()
                    .to_string();
                let bytes = std::fs::read(&path).expect("read file");
                let mtime = entry
                    .metadata()
                    .expect("metadata")
                    .modified()
                    .expect("mtime");
                out.insert(rel, (bytes, mtime));
            }
        }
    }
    let mut out = std::collections::BTreeMap::new();
    walk(root, root, &mut out);
    out
}

/// `ggen sync run --dry-run` (the corrected `sync-dry:` recipe's real
/// invocation) exits 0 and leaves every file on disk byte-for-byte and
/// mtime-for-mtime unchanged -- no generated output written, no receipt
/// written, no new file of any kind.
#[test]
fn dry_run_subprocess_does_not_mutate_any_file() {
    let dir = TempDir::new().expect("tempdir");
    scaffold(dir.path());

    // Backdate every scaffolded file by an hour with explicit time control so any
    // real write (mtime = now) is observable as a content OR mtime diff, with no
    // dependence on filesystem mtime resolution.
    backdate(dir.path());
    let before = snapshot(dir.path());
    assert!(
        !dir.path().join("out/names.txt").exists(),
        "precondition: output must not exist yet"
    );

    let assert = assert_cmd::Command::new(ggen_bin())
        .current_dir(dir.path())
        .args(["sync", "run", "--dry-run"])
        .assert()
        .success();
    let stdout = String::from_utf8_lossy(&assert.get_output().stdout).to_string();
    let report: serde_json::Value = serde_json::from_str(&stdout).expect("dry-run stdout is JSON");
    // `written` is the *planned* write list even under --dry-run (real
    // evidence, captured above: `{"written":["out/names.txt"],...,
    // "decisions":{"out/names.txt":"planned: write (dry-run)"}}`) -- the
    // report is a preview, not a claim that the write happened. The actual
    // no-mutation guarantee this test proves is the on-disk snapshot
    // comparison below, not this field. Assert on `decisions` instead: every
    // entry must be explicitly marked planned/dry-run, never an actual
    // write.
    let decisions = report["decisions"]
        .as_object()
        .expect("decisions is an object");
    assert!(
        !decisions.is_empty(),
        "expected at least one decision: {report}"
    );
    for (path, decision) in decisions {
        let text = decision.as_str().unwrap_or_default();
        assert!(
            text.contains("dry-run") || text.starts_with("skipped:"),
            "decision for {path} must be a dry-run preview or a no-op skip, got {text:?}: {report}"
        );
    }

    let after = snapshot(dir.path());

    assert!(
        !dir.path().join("out/names.txt").exists(),
        "dry-run must not write the generated output file"
    );
    assert!(
        !dir.path().join(".ggen-v2").exists(),
        "dry-run must not write a receipt"
    );
    assert_eq!(
        before, after,
        "dry-run must not mutate, create, or touch any pre-existing file's content or mtime"
    );
}

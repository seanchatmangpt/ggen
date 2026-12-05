//! Court for V2611-3747: `receipt verify` must refuse a head whose
//! `signature_hex` was stripped while a verifying key resolves, and must
//! refuse an absent log when the head generation is > 1.
//!
//! Chicago-TDD: real tempdir project, real syncs (which generate real keys),
//! real verifier. No mocks.

#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]

use std::path::Path;

use ggen_engine::sync::{sync, SyncOptions, RECEIPT_LOG_REL_PATH, RECEIPT_REL_PATH};
use ggen_engine::verbs::handlers::handle_receipt_verify_in;
use tempfile::TempDir;

const GGEN_TOML: &str = r#"
[project]
name = "strip-court"

[ontology]
source = "ontology.ttl"

[templates]
dir = "templates"
"#;

const TEMPLATE: &str = "---\nto: out/names.txt\nforce: true\nsparql:\n  people: SELECT ?name WHERE { ?s <http://example.org/name> ?name } ORDER BY ?name\n---\n{% for row in results %}{{ row.name }}\n{% endfor %}";

fn scaffold(root: &Path) {
    std::fs::write(root.join("ggen.toml"), GGEN_TOML).expect("write ggen.toml");
    std::fs::write(
        root.join("ontology.ttl"),
        "@prefix ex: <http://example.org/> .\nex:alice ex:name \"alice\" .\n",
    )
    .expect("write ontology");
    std::fs::create_dir_all(root.join("templates")).expect("mkdir templates");
    std::fs::write(root.join("templates/one.tmpl"), TEMPLATE).expect("write template");
}

fn run_sync(root: &Path) {
    sync(
        root,
        SyncOptions {
            skip_ea_admission: true,
            ..Default::default()
        },
    )
    .expect("sync must succeed");
}

/// Remove `signature_hex` from the head only; nothing is recomputed.
fn strip_signature(root: &Path) {
    // Raw text surgery: a serde_json Value round-trip re-orders/re-spaces the
    // payload, so `payload_hash_hex` (bound to raw payload bytes) would fail
    // FM-CHAIN-013 before the signature guard ever runs. Delete only the
    // `"signature_hex": "<hex>"` member and leave every other byte intact.
    let path = root.join(RECEIPT_REL_PATH);
    let raw = std::fs::read_to_string(&path).expect("read head");
    let key = "\"signature_hex\"";
    assert_eq!(
        raw.matches(key).count(),
        1,
        "head must carry exactly one signature_hex member"
    );
    let key_start = raw.find(key).expect("signature_hex key");
    let after_key = key_start + key.len();
    let colon = after_key + raw[after_key..].find(':').expect("colon");
    let rest = &raw[colon + 1..];
    let open_rel = rest
        .find('"')
        .expect("signature value must be a string (signed head)");
    assert!(
        rest[..open_rel].trim().is_empty(),
        "real sync must have signed the head (value is not null)"
    );
    let val_start = colon + 1 + open_rel + 1;
    let val_end = val_start + raw[val_start..].find('"').expect("closing quote") + 1;

    // Member span [key_start, val_end); absorb one adjacent comma + whitespace.
    let before = &raw[..key_start];
    let trimmed_before = before.trim_end();
    let (cut_start, cut_end) = if trimmed_before.ends_with(',') {
        (trimmed_before.len() - 1, val_end)
    } else {
        let tail = &raw[val_end..];
        let ws = tail.len() - tail.trim_start().len();
        let after_ws = &tail[ws..];
        let comma = usize::from(after_ws.starts_with(','));
        (key_start, val_end + ws + comma)
    };
    let mut out = String::with_capacity(raw.len());
    out.push_str(&raw[..cut_start]);
    out.push_str(&raw[cut_end..]);
    assert!(!out.contains(key), "signature_hex must be gone");
    std::fs::write(&path, out).expect("write head");
}

#[test]
fn stripped_signature_with_resolvable_key_is_refused() {
    let dir = TempDir::new().expect("tempdir");
    let root = dir.path();
    scaffold(root);
    run_sync(root);
    handle_receipt_verify_in(root).expect("untouched head verifies");

    strip_signature(root);

    let err = handle_receipt_verify_in(root).expect_err("stripped head must be refused");
    let msg = err.to_string();
    assert!(
        msg.contains("FM-CHAIN") && msg.contains("signature"),
        "refusal must be typed FM-CHAIN naming the signature, got: {msg}"
    );
}

/// Forge a base-rule head: `chain_rule` null, signature stripped, chain hash
/// recomputed under Base; written to both the log tail and the head so the
/// downgrade guard (no declared rule in the log) and head-vs-log binding hold.
fn forge_legacy_base_head(root: &Path) {
    use ggen_engine::receipt_chain_seam::{ChainRule, ReceiptRecord};

    let log_path = root.join(RECEIPT_LOG_REL_PATH);
    let raw = std::fs::read_to_string(&log_path).expect("read log");
    let mut lines: Vec<String> = raw
        .lines()
        .filter(|l| !l.trim().is_empty())
        .map(str::to_string)
        .collect();
    let mut tail: serde_json::Value =
        serde_json::from_str(lines.last().expect("tail")).expect("parse tail");
    // Value round-trip re-orders payload keys; rebind payload hash to the
    // bytes actually stored so FM-CHAIN-013 does not fire first.
    tail["record"]["payload_hash_hex"] = serde_json::Value::String(
        blake3::hash(
            serde_json::to_string(&tail["payload"])
                .expect("payload to string")
                .as_bytes(),
        )
        .to_hex()
        .to_string(),
    );
    let mut record: ReceiptRecord = serde_json::from_value(tail["record"].clone()).expect("record");
    record.chain_rule = None;
    record.signature_hex = None;
    let base = record
        .recompute_chain_hash_under(ChainRule::Base)
        .expect("base recompute");
    record.chain_hash_hex = hex::encode(base);
    tail["record"] = serde_json::to_value(&record).expect("record to value");
    let tail_line = serde_json::to_string(&tail).expect("ser tail");
    lines.last_mut().expect("tail").clone_from(&tail_line);
    std::fs::write(&log_path, lines.join("\n") + "\n").expect("write log");
    std::fs::write(root.join(RECEIPT_REL_PATH), tail_line).expect("write head");
}

#[test]
fn forged_legacy_base_head_with_resolvable_key_is_refused() {
    let dir = TempDir::new().expect("tempdir");
    let root = dir.path();
    scaffold(root);
    run_sync(root);
    handle_receipt_verify_in(root).expect("untouched head verifies");

    forge_legacy_base_head(root);

    let err = handle_receipt_verify_in(root)
        .expect_err("forged legacy-v2-unbound unsigned head must be refused while a key resolves");
    let msg = err.to_string();
    assert!(
        msg.contains("FM-CHAIN-015") && msg.contains("signature"),
        "refusal must be FM-CHAIN-015 naming the signature, got: {msg}"
    );
}

#[test]
fn absent_log_with_generation_above_one_is_refused() {
    let dir = TempDir::new().expect("tempdir");
    let root = dir.path();
    scaffold(root);
    run_sync(root);
    run_sync(root);
    std::fs::remove_file(root.join(RECEIPT_LOG_REL_PATH)).expect("remove log");

    let err = handle_receipt_verify_in(root).expect_err("generation > 1 without log refused");
    let msg = err.to_string();
    assert!(
        msg.contains("FM-CHAIN") && msg.contains("generation"),
        "refusal must be typed FM-CHAIN naming the generation, got: {msg}"
    );
}

//! Read-cap court: oversize inputs are refused by a typed error without being
//! materialised; at-cap inputs are accepted. Real files, no doubles.
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)] // Chicago TDD: real-IO tests

use ggen_mcp::error::ErrorCategory;
use ggen_mcp::tools::capped_read::{read_capped, ToolError};
use ggen_mcp::tools::config_classify::{config_classify, ConfigClassifyParams};
use ggen_mcp::tools::query_preview::{query_preview, QueryPreviewParams};

fn sparse(path: &std::path::Path, len: u64) {
    let f = std::fs::File::create(path).unwrap();
    f.set_len(len).unwrap();
}

#[test]
fn oversize_sparse_file_is_refused_with_typed_error() {
    let dir = tempfile::tempdir().unwrap();
    let p = dir.path().join("big.ttl");
    // 64 GiB logical, zero bytes on disk: a full read would be fatal.
    sparse(&p, 64 << 30);
    match read_capped(&p, 1 << 20) {
        Err(ToolError::FileTooLarge { len, max, .. }) => {
            assert_eq!(len, 64 << 30);
            assert_eq!(max, 1 << 20);
        }
        other => panic!("expected FileTooLarge, got {other:?}"),
    }
}

#[test]
fn at_cap_file_is_accepted_and_one_over_is_refused() {
    let dir = tempfile::tempdir().unwrap();
    let p = dir.path().join("cap.txt");
    std::fs::write(&p, "a".repeat(1024)).unwrap();
    assert_eq!(read_capped(&p, 1024).unwrap().len(), 1024);
    assert!(matches!(
        read_capped(&p, 1023),
        Err(ToolError::FileTooLarge { .. })
    ));
}

#[test]
fn config_classify_refuses_oversize_manifest_as_input_too_large() {
    let dir = tempfile::tempdir().unwrap();
    sparse(&dir.path().join("ggen.toml"), 64 << 20);
    let err = config_classify(&ConfigClassifyParams {
        root: dir.path().to_string_lossy().to_string(),
    })
    .unwrap_err();
    assert_eq!(err.category, ErrorCategory::InputTooLarge);
}

#[test]
fn directory_is_refused_as_non_regular_file() {
    let dir = tempfile::tempdir().unwrap();
    match read_capped(dir.path(), 1024) {
        Err(ToolError::Unreadable { message, .. }) => {
            assert!(message.contains("not a regular file"), "{message}");
        }
        other => panic!("expected Unreadable, got {other:?}"),
    }
}

// FIFO refusal test (mkfifo) skipped: neither `libc` nor `nix` is a ggen-mcp
// dev-dependency. The `is_file()` guard is exercised via the directory case.

fn nesting_err(sparql: String) -> Option<ErrorCategory> {
    let dir = tempfile::tempdir().unwrap();
    query_preview(&QueryPreviewParams {
        root: dir.path().to_string_lossy().to_string(),
        sparql,
        max_rows: None,
    })
    .err()
    .map(|e| e.category)
}

#[test]
fn brackets_inside_literals_and_comments_are_not_counted() {
    let br = "(".repeat(2000);
    for q in [
        format!("SELECT ?s WHERE {{ ?s ?p \"{br}\" }}"),
        format!("SELECT ?s WHERE {{ ?s ?p '{br}' }}"),
        format!("SELECT ?s WHERE {{ ?s ?p \"\"\"{br}\n{br}\"\"\" }}"),
        format!("SELECT ?s WHERE {{ ?s ?p ?o }} # {br}\n"),
    ] {
        assert_ne!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
    }
}

#[test]
fn real_nesting_after_a_literal_is_still_refused() {
    let q = format!(
        "SELECT ?s WHERE {{ ?s ?p \"x\" FILTER {}1{} }}",
        "(".repeat(2000),
        ")".repeat(2000)
    );
    assert_eq!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
}

#[test]
fn apostrophe_inside_iriref_does_not_hide_nesting() {
    let q = format!(
        "SELECT ?s WHERE {{ ?s <a'b> ?o {} <c'd> ?x {} }}",
        "{".repeat(600),
        "}".repeat(600)
    );
    assert_eq!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
}

#[test]
fn unterminated_quote_does_not_hide_nesting() {
    let q = format!("SELECT ?s WHERE {{ ?s ?p 'x\n{} }}", "{".repeat(600));
    assert_eq!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
}

#[test]
fn iri_fragment_hash_is_not_a_comment() {
    let q = format!(
        "SELECT ?s WHERE {{ ?s <http://x/y#z> ?o FILTER {}1{} }}",
        "(".repeat(600),
        ")".repeat(600)
    );
    assert_eq!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
}

#[test]
fn legit_apostrophe_in_double_quoted_literal_and_bracket_strings_accepted() {
    let q = "SELECT ?s WHERE { ?s ?p \"it's (a [test] {x}\" . ?s ?p2 \"((((\" }".to_string();
    assert_ne!(nesting_err(q), Some(ErrorCategory::InputTooLarge));
}

#[test]
fn deeply_nested_sparql_returns_typed_err_not_abort() {
    let dir = tempfile::tempdir().unwrap();
    let nested = format!(
        "SELECT ?s WHERE {{ ?s ?p ?o FILTER {}1{} }}",
        "(".repeat(200_000),
        ")".repeat(200_000)
    );
    let err = query_preview(&QueryPreviewParams {
        root: dir.path().to_string_lossy().to_string(),
        sparql: nested,
        max_rows: None,
    })
    .unwrap_err();
    assert_eq!(err.category, ErrorCategory::InputTooLarge);
}

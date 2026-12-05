//! W240: `is_identity_construct` must not panic when `}` precedes `{`.

use ggen_lsp::analyzers::SparqlAnalyzer;

#[test]
fn inverted_braces_do_not_panic() {
    for q in [
        "CONSTRUCT } {",
        "CONSTRUCT } { WHERE",
        "CONSTRUCT { ?s ?p ?o } WHERE } { ?s ?p ?o",
        "CONSTRUCT } WHERE { ?s ?p ?o }",
        "} {",
    ] {
        if let Ok(a) = SparqlAnalyzer::new_from_content(q) {
            let _ = a.diagnostics();
        }
    }
}

#[test]
fn well_formed_identity_construct_still_detected() {
    let q = "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }";
    let a = SparqlAnalyzer::new_from_content(q).expect("analyzer");
    assert!(a
        .diagnostics()
        .iter()
        .any(|d| d.lsp.code == Some(lsp_max::lsp_types::NumberOrString::String("E0015".into()))));
}

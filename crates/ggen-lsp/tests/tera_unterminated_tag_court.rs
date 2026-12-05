//! Court: unterminated / degenerate Tera tag boundary texts must never panic
//! the analyzer entry point (`consumed_vars` -> `local_vars`).

use ggen_lsp::analyzers::tera_analyzer::consumed_vars;

#[test]
fn degenerate_tag_boundaries_do_not_panic() {
    let texts = [
        "{%}",
        "{%",
        "{{",
        "{% %}",
        "{%%}",
        "x{%}y",
        "{% for x in y",
        "{%}{% for a in b %}{{ a }}",
        "é{%}é",
        "{% set €",
        "{{}}{%",
    ];
    for t in texts {
        let vars = consumed_vars(t);
        assert!(vars.is_empty(), "no variable is consumed in {t:?}: {vars:?}");
    }
}

#[test]
fn local_binding_after_degenerate_open_is_still_subtracted() {
    let vars = consumed_vars("{%}{% for a in b %}{{ a }}{{ c }}");
    assert!(!vars.contains("a"), "loop var must stay local: {vars:?}");
}

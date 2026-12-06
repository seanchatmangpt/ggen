//! Chicago e2e for `goat-capabilities-pack`: real pack copy, real ontology, real `sync()`
//! (SPARQL gate + Tera render), assertions on generated files on disk. No mocks.

#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]

mod support;

use std::path::{Path, PathBuf};

use support::{read, scaffold_pack_with_ontology};

const PACK: &str = "goat-capabilities-pack";

fn pack_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../packs")
        .join(PACK)
}

#[test]
fn goat_capabilities_pack_syncs_and_renders_reference_and_proof() {
    let ttl = std::fs::read_to_string(pack_dir().join("ontology.ttl")).expect("pack ontology");
    let (_dir, project) = scaffold_pack_with_ontology(&pack_dir(), &ttl);
    ggen_engine::sync::sync(&project, ggen_engine::sync::SyncOptions::default())
        .expect("goat-capabilities-pack must pass its gate and sync");
    let doc = read(&project, "docs/goat_capability_reference.md");
    let proof = read(&project, "tests/test_goat_capability_fidelity_proof.py");
    assert!(!doc.trim().is_empty(), "reference doc must render content");
    assert!(!proof.trim().is_empty(), "fidelity proof must render content");
    assert!(!proof.contains("{{"), "no unrendered Tera in proof: {proof}");
}

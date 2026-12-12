//! Proves cross-pack referencing against the REAL pack catalog, not synthetic
//! fixtures: reads the six real `packs/clap-noun-verb-*-pack/pack.toml` files
//! from disk, extracts their `[graph]` facts, and resolves a real sync order.
//!
//! Chicago: real file I/O against the real repo catalog, assertions on final
//! state (`SyncPlan.order`, `.transitive_deps`) — no mocks, no fixtures.

#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]
use ggen_abb_sbb::depgraph::{extract_pack_manifest, resolve_sync_order, PackManifest};
use std::path::PathBuf;

const DEPENDENTS: &[&str] = &[
    "clap-noun-verb-crate-pack",
    "clap-noun-verb-routing-pack",
    "clap-noun-verb-behavior-pack",
    "clap-noun-verb-boundary-pack",
    "clap-noun-verb-verification-pack",
];
const SCHEMA_PACK: &str = "clap-noun-verb-schema-pack";

fn repo_packs_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../packs")
}

fn read_real_pack_manifest(pack_dir_name: &str) -> PackManifest {
    let path = repo_packs_dir().join(pack_dir_name).join("pack.toml");
    let text = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("reading real pack.toml at {}: {e}", path.display()));
    extract_pack_manifest(&text)
        .unwrap_or_else(|e| panic!("extract_pack_manifest on real {}: {e}", path.display()))
}

#[test]
fn real_clap_noun_verb_family_declares_graph_facts() {
    let schema = read_real_pack_manifest(SCHEMA_PACK);
    assert_eq!(schema.name, SCHEMA_PACK);
    assert!(
        schema.provides.contains("cnv-schema"),
        "schema pack must provide the cnv-schema port: {schema:?}"
    );

    for dependent in DEPENDENTS {
        let m = read_real_pack_manifest(dependent);
        assert_eq!(m.name, *dependent);
        assert!(
            m.depends_on.contains(SCHEMA_PACK),
            "{dependent} must declare depends_on schema-pack: {m:?}"
        );
        assert!(
            m.requires.contains("cnv-schema"),
            "{dependent} must require the cnv-schema port: {m:?}"
        );
    }
}

#[test]
fn real_clap_noun_verb_family_resolves_with_schema_pack_first_and_zero_refusals() {
    let mut packs = vec![read_real_pack_manifest(SCHEMA_PACK)];
    for dependent in DEPENDENTS {
        packs.push(read_real_pack_manifest(dependent));
    }

    let plan = resolve_sync_order(&packs, None)
        .expect("real clap-noun-verb family must resolve without cycle/unbound-port refusal");

    let schema_pos = plan
        .order
        .iter()
        .position(|n| n == SCHEMA_PACK)
        .expect("schema pack must appear in the resolved order");

    for dependent in DEPENDENTS {
        let dep_pos = plan
            .order
            .iter()
            .position(|n| n == dependent)
            .unwrap_or_else(|| panic!("{dependent} missing from resolved order: {:?}", plan.order));
        assert!(
            schema_pos < dep_pos,
            "{SCHEMA_PACK} ({schema_pos}) must precede {dependent} ({dep_pos}) in {:?}",
            plan.order
        );

        let closure = plan
            .transitive_deps
            .get(*dependent)
            .unwrap_or_else(|| panic!("no transitive_deps entry for {dependent}"));
        assert!(
            closure.contains(SCHEMA_PACK),
            "{dependent}'s transitive closure must contain {SCHEMA_PACK}: {closure:?}"
        );
    }
}

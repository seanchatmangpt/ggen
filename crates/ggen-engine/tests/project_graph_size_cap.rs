//! `load_for_query` refuses oversized ontology files before reading them.

use ggen_engine::project_graph::{load_for_query, MAX_ONTOLOGY_FILE_BYTES};
use tempfile::TempDir;

const MANIFEST: &str = r#"
[project]
name = "x"
version = "1.0.0"

[ontology]
source = "o.ttl"

[[generation.rules]]
name = "r"
query = { inline = "SELECT * WHERE { ?s ?p ?o } ORDER BY ?s" }
template = { inline = "hi" }
output_file = "out.txt"
"#;

fn project(ttl_len: Option<u64>) -> std::io::Result<TempDir> {
    let dir = TempDir::new()?;
    std::fs::write(dir.path().join("ggen.toml"), MANIFEST)?;
    let f = std::fs::File::create(dir.path().join("o.ttl"))?;
    if let Some(len) = ttl_len {
        // Sparse: sets length without writing bytes.
        f.set_len(len)?;
    }
    Ok(dir)
}

#[test]
fn oversized_ontology_is_refused_with_typed_code() -> std::io::Result<()> {
    let dir = project(Some(MAX_ONTOLOGY_FILE_BYTES + 1))?;
    let Err(err) = load_for_query(dir.path()) else {
        panic!("oversized ontology must be refused");
    };
    assert!(err.to_string().contains("FM-GRAPH-014"), "{err}");
    Ok(())
}

#[test]
fn small_ontology_control_loads() -> std::io::Result<()> {
    let dir = project(None)?;
    assert!(load_for_query(dir.path()).is_ok());
    Ok(())
}

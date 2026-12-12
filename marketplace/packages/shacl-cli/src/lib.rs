//! SHACL CLI library for validation, constraint enforcement, and reporting
//!
//! This library provides functionality for:
//! - Shape management (create, list, show, compile)
//! - Constraint definition and enforcement
//! - Data validation against SHACL shapes
//! - Report generation and visualization

use anyhow::Context;
use std::path::Path;

pub use anyhow::{Error, Result};

#[path = "shape.rs"]
pub mod shapes;
#[path = "constraint.rs"]
pub mod constraints;
pub mod validation;
pub mod validator;
#[path = "report.rs"]
pub mod reports;

pub use constraints::{Constraint, ConstraintType, Severity};
pub use shapes::{Shape, ShapeType, Target};
pub use validator::{ValidationResult, Validator};

/// Initialize the SHACL engine
pub fn init() -> Result<()> {
    tracing::info!("Initializing SHACL CLI");
    Ok(())
}

/// Load RDF data from file
pub fn load_rdf_file(path: &Path) -> Result<String> {
    std::fs::read_to_string(path)
        .with_context(|| format!("Failed to read RDF file: {:?}", path))
}

/// Save RDF data to file
pub fn save_rdf_file(path: &Path, content: &str) -> Result<()> {
    std::fs::write(path, content)
        .with_context(|| format!("Failed to write RDF file: {:?}", path))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_init() {
        assert!(init().is_ok());
    }
}

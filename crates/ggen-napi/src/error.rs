//! Error handling for NAPI bindings
//!
//! Converts Rust errors to JavaScript exceptions with proper context.

use napi::bindgen_prelude::*;
use thiserror::Error;

#[derive(Error, Debug)]
pub enum GgenError {
    #[error("Template error: {0}")]
    Template(String),

    #[error("RDF graph error: {0}")]
    Graph(String),

    #[error("SPARQL query error: {0}")]
    Sparql(String),

    #[error("AI provider error: {0}")]
    Ai(String),

    #[error("IO error: {0}")]
    Io(#[from] std::io::Error),

    #[error("Serialization error: {0}")]
    Serialization(#[from] serde_json::Error),

    #[error("Internal error: {0}")]
    Internal(String),
}

impl From<GgenError> for napi::Error {
    fn from(err: GgenError) -> Self {
        napi::Error::from_reason(err.to_string())
    }
}

impl From<anyhow::Error> for GgenError {
    fn from(err: anyhow::Error) -> Self {
        GgenError::Internal(err.to_string())
    }
}

/// Convert ggen-core errors to GgenError
impl From<ggen_core::GgenError> for GgenError {
    fn from(err: ggen_core::GgenError) -> Self {
        match err {
            ggen_core::GgenError::TemplateError(e) => GgenError::Template(e),
            ggen_core::GgenError::GraphError(e) => GgenError::Graph(e),
            ggen_core::GgenError::SparqlError(e) => GgenError::Sparql(e),
            _ => GgenError::Internal(err.to_string()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_error_conversion() {
        let err = GgenError::Template("test error".to_string());
        let napi_err: napi::Error = err.into();
        assert!(napi_err.to_string().contains("test error"));
    }
}

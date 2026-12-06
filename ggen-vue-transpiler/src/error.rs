//! Error types for the transpiler

use thiserror::Error;

/// Result type alias for transpiler operations
pub type TranspilerResult<T> = Result<T, TranspilerError>;

/// Errors that can occur during transpilation
#[derive(Error, Debug)]
pub enum TranspilerError {
    #[error("Parse error: {0}")]
    ParseError(String),

    #[error("Transform error: {0}")]
    TransformError(String),

    #[error("Codegen error: {0}")]
    CodegenError(String),

    #[error("Invalid template: {0}")]
    InvalidTemplate(String),

    #[error("Unsupported feature: {0}")]
    UnsupportedFeature(String),

    #[error("Frontmatter error: {0}")]
    FrontmatterError(String),

    #[error("IO error: {0}")]
    IoError(#[from] std::io::Error),

    #[error("YAML error: {0}")]
    YamlError(#[from] serde_yaml::Error),

    #[error("JSON error: {0}")]
    JsonError(#[from] serde_json::Error),

    #[error("Tera error: {0}")]
    TeraError(String),
}

impl From<tera::Error> for TranspilerError {
    fn from(err: tera::Error) -> Self {
        TranspilerError::TeraError(err.to_string())
    }
}

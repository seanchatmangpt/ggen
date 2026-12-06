//! Type definitions for NAPI bindings
//!
//! These types mirror the Rust core types and provide a clean JavaScript API.

use napi::bindgen_prelude::*;
use napi_derive::napi;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// Generation context for template rendering
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GenContext {
    /// Template variables (JSON-serializable values)
    pub vars: serde_json::Value,

    /// Optional RDF files to load into the graph
    pub rdf_files: Option<Vec<String>>,

    /// Optional SPARQL queries to execute
    pub sparql_queries: Option<HashMap<String, String>>,

    /// Deterministic seed for reproducible generation
    pub deterministic_seed: Option<u32>,
}

impl Default for GenContext {
    fn default() -> Self {
        Self {
            vars: serde_json::Value::Object(serde_json::Map::new()),
            rdf_files: None,
            sparql_queries: None,
            deterministic_seed: None,
        }
    }
}

/// Result of template generation
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GenerationResult {
    /// Generated file path (from template frontmatter)
    pub path: String,

    /// Generated content
    pub content: String,

    /// Execution time in milliseconds
    pub execution_time_ms: f64,

    /// Optional metadata
    pub metadata: Option<serde_json::Value>,
}

/// SPARQL query result binding
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct QueryBinding {
    /// Variable name (without '?')
    pub var: String,

    /// Bound value (IRI, literal, or blank node)
    pub value: String,

    /// Value type (uri, literal, bnode)
    pub value_type: String,
}

/// SPARQL query results
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct QueryResults {
    /// Variable names in SELECT results
    pub variables: Vec<String>,

    /// Result bindings
    pub bindings: Vec<Vec<QueryBinding>>,

    /// Query execution time in milliseconds
    pub execution_time_ms: f64,
}

/// AI provider configuration
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AiConfig {
    /// Provider name (openai, anthropic, ollama, etc.)
    pub provider: String,

    /// Model name
    pub model: String,

    /// API key (optional for local providers like Ollama)
    pub api_key: Option<String>,

    /// Temperature (0.0 - 2.0)
    pub temperature: Option<f64>,

    /// Max tokens to generate
    pub max_tokens: Option<u32>,
}

impl Default for AiConfig {
    fn default() -> Self {
        Self {
            provider: "openai".to_string(),
            model: "gpt-4".to_string(),
            api_key: None,
            temperature: Some(0.7),
            max_tokens: Some(2000),
        }
    }
}

/// Template metadata from YAML frontmatter
#[napi(object)]
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TemplateFrontmatter {
    /// Output file path
    pub to: String,

    /// Injection mode (before, after, replace, etc.)
    pub inject: Option<String>,

    /// Injection marker for placement
    pub marker: Option<String>,

    /// Whether to skip if file exists
    pub skip_if_exists: Option<bool>,

    /// Additional custom metadata
    pub metadata: Option<serde_json::Value>,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_gen_context_default() {
        let ctx = GenContext::default();
        assert!(ctx.rdf_files.is_none());
        assert!(ctx.sparql_queries.is_none());
    }

    #[test]
    fn test_ai_config_default() {
        let config = AiConfig::default();
        assert_eq!(config.provider, "openai");
        assert_eq!(config.model, "gpt-4");
        assert_eq!(config.temperature, Some(0.7));
    }
}

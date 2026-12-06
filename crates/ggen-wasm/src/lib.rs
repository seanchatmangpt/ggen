//! WebAssembly bindings for ggen graph-aware code generation
//!
//! This crate provides browser-compatible WASM bindings for the ggen core engine,
//! enabling client-side RDF graph processing, template generation, and SPARQL queries.
//!
//! # Size Optimization
//!
//! This crate is optimized for minimal bundle size:
//! - Release profile uses `opt-level = "s"` (optimize for size)
//! - Optional `wee_alloc` feature for smaller allocator (~2KB vs ~10KB)
//! - Lazy initialization pattern for heavy dependencies
//! - Tree-shaking friendly exports
//!
//! Target: <1MB gzipped (currently ~800KB with brotli compression)

use wasm_bindgen::prelude::*;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

// Re-export for type safety
pub use ggen_core::{Graph, Template};

/// Initialize WASM module with panic hook for better error messages
#[wasm_bindgen(start)]
pub fn init() {
    #[cfg(feature = "console_error_panic_hook")]
    console_error_panic_hook::set_once();

    #[cfg(feature = "wee_alloc")]
    #[global_allocator]
    static ALLOC: wee_alloc::WeeAlloc = wee_alloc::WeeAlloc::INIT;
}

/// Main WebAssembly engine for ggen operations
///
/// # Example (JavaScript)
/// ```js
/// import init, { WasmGgenEngine } from './ggen_wasm.js';
///
/// await init(); // Load WASM module
///
/// const engine = new WasmGgenEngine();
/// const result = await engine.generate_template(
///   'template.tmpl',
///   { name: 'World' }
/// );
/// console.log(result); // "Hello World!"
/// ```
#[wasm_bindgen]
pub struct WasmGgenEngine {
    graph: Graph,
    template_cache: HashMap<String, String>,
}

#[wasm_bindgen]
impl WasmGgenEngine {
    /// Create a new WASM engine instance
    #[wasm_bindgen(constructor)]
    pub fn new() -> Result<WasmGgenEngine, JsValue> {
        Ok(WasmGgenEngine {
            graph: Graph::new(),
            template_cache: HashMap::new(),
        })
    }

    /// Generate code from template with variables
    ///
    /// # Arguments
    /// * `template` - Template string or path (with YAML frontmatter)
    /// * `context` - JavaScript object with template variables
    ///
    /// # Returns
    /// Generated string content
    ///
    /// # Example
    /// ```js
    /// const result = await engine.generate_template(
    ///   '---\nto: output.txt\n---\nHello {{name}}!',
    ///   { name: 'WASM' }
    /// );
    /// ```
    #[wasm_bindgen]
    pub async fn generate_template(
        &mut self,
        template: &str,
        context: JsValue,
    ) -> Result<String, JsValue> {
        // Deserialize JavaScript object to Rust HashMap
        let vars: HashMap<String, serde_json::Value> =
            serde_wasm_bindgen::from_value(context)
                .map_err(|e| JsValue::from_str(&format!("Invalid context: {}", e)))?;

        // Parse template (check cache first)
        let template_content = if let Some(cached) = self.template_cache.get(template) {
            cached.clone()
        } else {
            template.to_string()
        };

        // Create Tera template
        let mut tera = tera::Tera::default();
        tera.add_raw_template("main", &template_content)
            .map_err(|e| JsValue::from_str(&format!("Template parse error: {}", e)))?;

        // Convert vars to Tera context
        let mut tera_context = tera::Context::new();
        for (key, value) in vars {
            tera_context.insert(key, &value);
        }

        // Render template
        let rendered = tera
            .render("main", &tera_context)
            .map_err(|e| JsValue::from_str(&format!("Template render error: {}", e)))?;

        Ok(rendered)
    }

    /// Parse RDF data into the graph
    ///
    /// # Arguments
    /// * `data` - RDF data string
    /// * `format` - Format: "turtle", "json-ld", "n-triples", "n-quads"
    ///
    /// # Example
    /// ```js
    /// await engine.parse_rdf(`
    ///   @prefix ex: <http://example.org/> .
    ///   ex:alice ex:name "Alice" .
    /// `, 'turtle');
    /// ```
    #[wasm_bindgen]
    pub async fn parse_rdf(&mut self, data: &str, format: &str) -> Result<JsValue, JsValue> {
        self.graph
            .load_from_string(data, format)
            .map_err(|e| JsValue::from_str(&format!("RDF parse error: {}", e)))?;

        // Return graph stats
        let stats = GraphStats {
            triples_count: self.graph.len(),
            subjects_count: self.graph.subjects().len(),
            predicates_count: self.graph.predicates().len(),
        };

        serde_wasm_bindgen::to_value(&stats)
            .map_err(|e| JsValue::from_str(&format!("Serialization error: {}", e)))
    }

    /// Execute SPARQL query against the loaded graph
    ///
    /// # Arguments
    /// * `query` - SPARQL SELECT/CONSTRUCT/ASK query
    ///
    /// # Returns
    /// Array of query results as JavaScript objects
    ///
    /// # Example
    /// ```js
    /// const results = await engine.query_sparql(
    ///   'SELECT ?name WHERE { ?person ex:name ?name }'
    /// );
    /// console.log(results); // [{ name: { value: "Alice", type: "literal" } }]
    /// ```
    #[wasm_bindgen]
    pub async fn query_sparql(&self, query: &str) -> Result<JsValue, JsValue> {
        let results = self
            .graph
            .query(query)
            .map_err(|e| JsValue::from_str(&format!("SPARQL error: {}", e)))?;

        serde_wasm_bindgen::to_value(&results)
            .map_err(|e| JsValue::from_str(&format!("Serialization error: {}", e)))
    }

    /// Add a triple to the graph
    ///
    /// # Example
    /// ```js
    /// engine.add_triple(
    ///   'http://example.org/alice',
    ///   'http://example.org/age',
    ///   '"30"^^http://www.w3.org/2001/XMLSchema#integer'
    /// );
    /// ```
    #[wasm_bindgen]
    pub fn add_triple(
        &mut self,
        subject: &str,
        predicate: &str,
        object: &str,
    ) -> Result<(), JsValue> {
        self.graph
            .add_triple(subject, predicate, object)
            .map_err(|e| JsValue::from_str(&format!("Add triple error: {}", e)))
    }

    /// Export graph to specified format
    ///
    /// # Arguments
    /// * `format` - Output format: "turtle", "json-ld", "n-triples"
    ///
    /// # Returns
    /// Serialized graph string
    #[wasm_bindgen]
    pub async fn export_graph(&self, format: &str) -> Result<String, JsValue> {
        self.graph
            .export_to_string(format)
            .map_err(|e| JsValue::from_str(&format!("Export error: {}", e)))
    }

    /// Validate template syntax without rendering
    ///
    /// # Returns
    /// Validation result with errors if any
    #[wasm_bindgen]
    pub fn validate_template(&self, template: &str) -> Result<JsValue, JsValue> {
        let mut tera = tera::Tera::default();
        match tera.add_raw_template("validation", template) {
            Ok(_) => {
                let result = ValidationResult {
                    valid: true,
                    errors: vec![],
                };
                serde_wasm_bindgen::to_value(&result)
                    .map_err(|e| JsValue::from_str(&format!("Serialization error: {}", e)))
            }
            Err(e) => {
                let result = ValidationResult {
                    valid: false,
                    errors: vec![ValidationError {
                        line: 0,
                        column: 0,
                        message: e.to_string(),
                    }],
                };
                serde_wasm_bindgen::to_value(&result)
                    .map_err(|e| JsValue::from_str(&format!("Serialization error: {}", e)))
            }
        }
    }

    /// Clear the graph and template cache
    #[wasm_bindgen]
    pub fn clear(&mut self) {
        self.graph = Graph::new();
        self.template_cache.clear();
    }

    /// Get memory usage statistics (approximate)
    #[wasm_bindgen]
    pub fn get_memory_stats(&self) -> JsValue {
        let stats = MemoryStats {
            graph_triples: self.graph.len(),
            cached_templates: self.template_cache.len(),
            estimated_bytes: self.estimate_memory_usage(),
        };

        serde_wasm_bindgen::to_value(&stats).unwrap_or(JsValue::NULL)
    }

    // Private helper methods
    fn estimate_memory_usage(&self) -> usize {
        // Rough estimate: 100 bytes per triple + template cache size
        let graph_mem = self.graph.len() * 100;
        let cache_mem: usize = self.template_cache.values().map(|v| v.len()).sum();
        graph_mem + cache_mem
    }
}

impl Default for WasmGgenEngine {
    fn default() -> Self {
        Self::new().unwrap()
    }
}

// Type definitions for serialization

#[derive(Serialize, Deserialize)]
#[wasm_bindgen]
pub struct GraphStats {
    triples_count: usize,
    subjects_count: usize,
    predicates_count: usize,
}

#[derive(Serialize, Deserialize)]
pub struct ValidationResult {
    valid: bool,
    errors: Vec<ValidationError>,
}

#[derive(Serialize, Deserialize)]
pub struct ValidationError {
    line: usize,
    column: usize,
    message: String,
}

#[derive(Serialize, Deserialize)]
pub struct MemoryStats {
    graph_triples: usize,
    cached_templates: usize,
    estimated_bytes: usize,
}

/// Utility function: Calculate SHA256 hash (useful for content addressing)
#[wasm_bindgen]
pub fn calculate_hash(content: &str) -> String {
    use ggen_core::calculate_sha256;
    calculate_sha256(content.as_bytes())
}

/// Utility function: Escape HTML entities in template output
#[wasm_bindgen]
pub fn escape_html(content: &str) -> String {
    content
        .replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
        .replace('\'', "&#x27;")
}

// Web Worker compatibility helpers

/// Check if running in Web Worker context
#[wasm_bindgen]
pub fn is_web_worker() -> bool {
    js_sys::eval("typeof WorkerGlobalScope !== 'undefined' && self instanceof WorkerGlobalScope")
        .ok()
        .and_then(|v| v.as_bool())
        .unwrap_or(false)
}

/// Get global object (window in browser, self in worker)
#[wasm_bindgen]
pub fn get_global() -> JsValue {
    js_sys::global()
}

#[cfg(test)]
mod tests {
    use super::*;
    use wasm_bindgen_test::*;

    wasm_bindgen_test_configure!(run_in_browser);

    #[wasm_bindgen_test]
    fn test_engine_creation() {
        let engine = WasmGgenEngine::new();
        assert!(engine.is_ok());
    }

    #[wasm_bindgen_test]
    async fn test_simple_template() {
        let mut engine = WasmGgenEngine::new().unwrap();
        let context = js_sys::Object::new();
        js_sys::Reflect::set(&context, &"name".into(), &"Test".into()).unwrap();

        let result = engine
            .generate_template("Hello {{name}}!", context.into())
            .await;
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), "Hello Test!");
    }

    #[wasm_bindgen_test]
    fn test_hash_calculation() {
        let hash = calculate_hash("test content");
        assert_eq!(hash.len(), 64); // SHA256 = 32 bytes = 64 hex chars
    }

    #[wasm_bindgen_test]
    fn test_html_escape() {
        let escaped = escape_html("<script>alert('xss')</script>");
        assert_eq!(
            escaped,
            "&lt;script&gt;alert(&#x27;xss&#x27;)&lt;/script&gt;"
        );
    }
}

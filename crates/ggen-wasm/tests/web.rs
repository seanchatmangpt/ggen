//! Browser-based integration tests for ggen-wasm
//!
//! Run with: wasm-pack test --headless --chrome

use wasm_bindgen_test::*;
use ggen_wasm::*;

wasm_bindgen_test_configure!(run_in_browser);

#[wasm_bindgen_test]
fn test_initialization() {
    init();
    // If we reach here, initialization succeeded
    assert!(true);
}

#[wasm_bindgen_test]
fn test_engine_instantiation() {
    let engine = WasmGgenEngine::new();
    assert!(engine.is_ok(), "Engine should instantiate successfully");
}

#[wasm_bindgen_test]
async fn test_simple_template_generation() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    let context = js_sys::Object::new();
    js_sys::Reflect::set(&context, &"name".into(), &"Test".into())
        .expect("Failed to set property");

    let result = engine
        .generate_template("Hello {{name}}!", context.into())
        .await;

    assert!(result.is_ok(), "Template generation should succeed");
    assert_eq!(result.unwrap(), "Hello Test!");
}

#[wasm_bindgen_test]
async fn test_template_with_loops() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    let items = js_sys::Array::new();
    items.push(&"apple".into());
    items.push(&"banana".into());
    items.push(&"cherry".into());

    let context = js_sys::Object::new();
    js_sys::Reflect::set(&context, &"items".into(), &items.into())
        .expect("Failed to set property");

    let template = "{% for item in items %}{{ item }}{% endfor %}";
    let result = engine.generate_template(template, context.into()).await;

    assert!(result.is_ok());
    assert_eq!(result.unwrap(), "applebananacherry");
}

#[wasm_bindgen_test]
async fn test_rdf_parsing_turtle() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    let turtle = r#"
        @prefix ex: <http://example.org/> .
        ex:alice ex:name "Alice" .
        ex:alice ex:age 30 .
    "#;

    let result = engine.parse_rdf(turtle, "turtle").await;
    assert!(result.is_ok(), "RDF parsing should succeed");

    // Check stats
    let stats = result.unwrap();
    let triples_count = js_sys::Reflect::get(&stats, &"triples_count".into())
        .expect("Should have triples_count");
    assert!(triples_count.is_truthy());
}

#[wasm_bindgen_test]
async fn test_sparql_query() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    // Load sample data
    let turtle = r#"
        @prefix ex: <http://example.org/> .
        @prefix foaf: <http://xmlns.com/foaf/0.1/> .
        ex:alice foaf:name "Alice" .
        ex:bob foaf:name "Bob" .
    "#;

    engine.parse_rdf(turtle, "turtle").await.expect("Should parse RDF");

    // Query names
    let query = "SELECT ?name WHERE { ?person <http://xmlns.com/foaf/0.1/name> ?name }";
    let results = engine.query_sparql(query).await;

    assert!(results.is_ok(), "SPARQL query should succeed");

    // Check that we got results
    let results_array: js_sys::Array = results.unwrap().into();
    assert!(results_array.length() > 0, "Should return query results");
}

#[wasm_bindgen_test]
fn test_add_triple() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    let result = engine.add_triple(
        "http://example.org/alice",
        "http://example.org/likes",
        "http://example.org/rust",
    );

    assert!(result.is_ok(), "Adding triple should succeed");
}

#[wasm_bindgen_test]
async fn test_export_graph() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    // Add some triples
    engine
        .add_triple(
            "http://example.org/alice",
            "http://example.org/name",
            "\"Alice\"",
        )
        .expect("Should add triple");

    // Export to Turtle
    let result = engine.export_graph("turtle").await;
    assert!(result.is_ok(), "Graph export should succeed");

    let turtle = result.unwrap();
    assert!(turtle.contains("alice"), "Export should contain data");
}

#[wasm_bindgen_test]
fn test_template_validation_valid() {
    let engine = WasmGgenEngine::new().expect("Failed to create engine");

    let result = engine.validate_template("Hello {{name}}!");
    assert!(result.is_ok(), "Validation should succeed for valid template");

    let validation = result.unwrap();
    let valid = js_sys::Reflect::get(&validation, &"valid".into())
        .expect("Should have valid field");
    assert_eq!(valid, true);
}

#[wasm_bindgen_test]
fn test_template_validation_invalid() {
    let engine = WasmGgenEngine::new().expect("Failed to create engine");

    let result = engine.validate_template("Hello {{name}"); // Missing closing brace
    assert!(result.is_ok(), "Validation call should succeed");

    let validation = result.unwrap();
    let valid = js_sys::Reflect::get(&validation, &"valid".into())
        .expect("Should have valid field");
    assert_eq!(valid, false);
}

#[wasm_bindgen_test]
fn test_clear_engine() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    // Add data
    engine
        .add_triple(
            "http://example.org/test",
            "http://example.org/prop",
            "\"value\"",
        )
        .expect("Should add triple");

    // Clear
    engine.clear();

    // Memory stats should show empty graph
    let stats = engine.get_memory_stats();
    let triples = js_sys::Reflect::get(&stats, &"graph_triples".into())
        .expect("Should have graph_triples");
    assert_eq!(triples, 0);
}

#[wasm_bindgen_test]
fn test_memory_stats() {
    let engine = WasmGgenEngine::new().expect("Failed to create engine");

    let stats = engine.get_memory_stats();
    assert!(stats.is_truthy(), "Should return memory stats");

    let has_triples = js_sys::Reflect::has(&stats, &"graph_triples".into())
        .expect("Should check property");
    assert!(has_triples, "Stats should have graph_triples field");
}

#[wasm_bindgen_test]
fn test_hash_calculation() {
    let hash1 = calculate_hash("test");
    let hash2 = calculate_hash("test");
    let hash3 = calculate_hash("different");

    assert_eq!(hash1, hash2, "Same input should produce same hash");
    assert_ne!(hash1, hash3, "Different input should produce different hash");
    assert_eq!(hash1.len(), 64, "SHA256 hash should be 64 hex characters");
}

#[wasm_bindgen_test]
fn test_html_escape() {
    let escaped = escape_html("<script>alert('xss')</script>");
    assert_eq!(
        escaped,
        "&lt;script&gt;alert(&#x27;xss&#x27;)&lt;/script&gt;"
    );

    let escaped_quotes = escape_html("\"quotes\" and 'apostrophes'");
    assert!(escaped_quotes.contains("&quot;"));
    assert!(escaped_quotes.contains("&#x27;"));
}

#[wasm_bindgen_test]
fn test_worker_detection() {
    // This test runs in browser, not worker
    let is_worker = is_web_worker();
    assert!(!is_worker, "Should not detect worker context in browser test");
}

#[wasm_bindgen_test]
fn test_global_object() {
    let global = get_global();
    assert!(global.is_truthy(), "Should return global object");

    // In browser tests, should have 'window'
    let has_window = js_sys::Reflect::has(&global, &"window".into())
        .unwrap_or(false);
    assert!(has_window, "Browser global should have window property");
}

// Performance benchmarks (run with --release)
#[wasm_bindgen_test]
async fn bench_template_generation() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    let context = js_sys::Object::new();
    for i in 0..100 {
        js_sys::Reflect::set(&context, &format!("var{}", i).into(), &i.into())
            .expect("Failed to set property");
    }

    let template = "{% for i in range(end=100) %}{{i}}{% endfor %}";

    let start = js_sys::Date::now();
    let _ = engine.generate_template(template, context.into()).await;
    let duration = js_sys::Date::now() - start;

    web_sys::console::log_1(&format!("Template generation took: {}ms", duration).into());
    assert!(duration < 100.0, "Should complete in under 100ms");
}

#[wasm_bindgen_test]
async fn bench_rdf_parsing() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    // Generate large Turtle document (1000 triples)
    let mut turtle = String::from("@prefix ex: <http://example.org/> .\n");
    for i in 0..1000 {
        turtle.push_str(&format!("ex:entity{} ex:property \"value{}\" .\n", i, i));
    }

    let start = js_sys::Date::now();
    let _ = engine.parse_rdf(&turtle, "turtle").await;
    let duration = js_sys::Date::now() - start;

    web_sys::console::log_1(&format!("RDF parsing (1000 triples) took: {}ms", duration).into());
    assert!(duration < 200.0, "Should parse 1000 triples in under 200ms");
}

#[wasm_bindgen_test]
async fn bench_sparql_query() {
    let mut engine = WasmGgenEngine::new().expect("Failed to create engine");

    // Load test data
    let mut turtle = String::from("@prefix ex: <http://example.org/> .\n");
    for i in 0..1000 {
        turtle.push_str(&format!("ex:entity{} ex:name \"Entity {}\" .\n", i, i));
    }
    engine.parse_rdf(&turtle, "turtle").await.expect("Should parse");

    let query = "SELECT ?name WHERE { ?entity ex:name ?name } LIMIT 100";

    let start = js_sys::Date::now();
    let _ = engine.query_sparql(query).await;
    let duration = js_sys::Date::now() - start;

    web_sys::console::log_1(&format!("SPARQL query (1000 triples) took: {}ms", duration).into());
    assert!(duration < 50.0, "Should query in under 50ms");
}

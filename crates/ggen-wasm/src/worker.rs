//! Web Worker compatibility layer for ggen-wasm
//!
//! This module provides helpers for running ggen operations in Web Workers,
//! enabling offloading heavy RDF/template processing to background threads.

use wasm_bindgen::prelude::*;
use serde::{Deserialize, Serialize};

/// Message types for Worker communication
#[derive(Serialize, Deserialize, Debug)]
#[serde(tag = "type")]
pub enum WorkerMessage {
    /// Initialize engine
    Init,
    /// Generate template
    GenerateTemplate {
        template: String,
        context: serde_json::Value,
    },
    /// Parse RDF
    ParseRdf {
        data: String,
        format: String,
    },
    /// Execute SPARQL query
    QuerySparql {
        query: String,
    },
    /// Add triple
    AddTriple {
        subject: String,
        predicate: String,
        object: String,
    },
    /// Export graph
    ExportGraph {
        format: String,
    },
    /// Clear engine state
    Clear,
}

/// Response message from Worker
#[derive(Serialize, Deserialize, Debug)]
#[serde(tag = "type")]
pub enum WorkerResponse {
    /// Success response
    Success {
        data: serde_json::Value,
    },
    /// Error response
    Error {
        message: String,
    },
    /// Ready signal
    Ready,
}

/// Worker-compatible wrapper for WasmGgenEngine
///
/// This provides a message-passing interface for Web Workers.
/// Use with `postMessage()` and `addEventListener('message')`.
#[wasm_bindgen]
pub struct WorkerEngine {
    engine: crate::WasmGgenEngine,
}

#[wasm_bindgen]
impl WorkerEngine {
    /// Create new worker engine
    #[wasm_bindgen(constructor)]
    pub fn new() -> Result<WorkerEngine, JsValue> {
        Ok(WorkerEngine {
            engine: crate::WasmGgenEngine::new()?,
        })
    }

    /// Process message from main thread (Comlink-compatible)
    ///
    /// # Example (JavaScript)
    /// ```js
    /// // worker.js
    /// import { WorkerEngine } from '@ggen/web';
    ///
    /// const engine = new WorkerEngine();
    ///
    /// self.addEventListener('message', async (e) => {
    ///   const response = await engine.process_message(e.data);
    ///   self.postMessage(response);
    /// });
    /// ```
    #[wasm_bindgen]
    pub async fn process_message(&mut self, message: JsValue) -> Result<JsValue, JsValue> {
        let msg: WorkerMessage = serde_wasm_bindgen::from_value(message)
            .map_err(|e| JsValue::from_str(&format!("Invalid message: {}", e)))?;

        let response = match msg {
            WorkerMessage::Init => WorkerResponse::Ready,

            WorkerMessage::GenerateTemplate { template, context } => {
                match self.engine.generate_template(&template, serde_wasm_bindgen::to_value(&context)?).await {
                    Ok(result) => WorkerResponse::Success {
                        data: serde_json::Value::String(result),
                    },
                    Err(e) => WorkerResponse::Error {
                        message: format!("{:?}", e),
                    },
                }
            }

            WorkerMessage::ParseRdf { data, format } => {
                match self.engine.parse_rdf(&data, &format).await {
                    Ok(stats) => WorkerResponse::Success {
                        data: serde_wasm_bindgen::from_value(stats).unwrap_or_default(),
                    },
                    Err(e) => WorkerResponse::Error {
                        message: format!("{:?}", e),
                    },
                }
            }

            WorkerMessage::QuerySparql { query } => {
                match self.engine.query_sparql(&query).await {
                    Ok(results) => WorkerResponse::Success {
                        data: serde_wasm_bindgen::from_value(results).unwrap_or_default(),
                    },
                    Err(e) => WorkerResponse::Error {
                        message: format!("{:?}", e),
                    },
                }
            }

            WorkerMessage::AddTriple { subject, predicate, object } => {
                match self.engine.add_triple(&subject, &predicate, &object) {
                    Ok(_) => WorkerResponse::Success {
                        data: serde_json::Value::Null,
                    },
                    Err(e) => WorkerResponse::Error {
                        message: format!("{:?}", e),
                    },
                }
            }

            WorkerMessage::ExportGraph { format } => {
                match self.engine.export_graph(&format).await {
                    Ok(result) => WorkerResponse::Success {
                        data: serde_json::Value::String(result),
                    },
                    Err(e) => WorkerResponse::Error {
                        message: format!("{:?}", e),
                    },
                }
            }

            WorkerMessage::Clear => {
                self.engine.clear();
                WorkerResponse::Success {
                    data: serde_json::Value::Null,
                }
            }
        };

        serde_wasm_bindgen::to_value(&response)
            .map_err(|e| JsValue::from_str(&format!("Serialization error: {}", e)))
    }
}

impl Default for WorkerEngine {
    fn default() -> Self {
        Self::new().unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use wasm_bindgen_test::*;

    #[wasm_bindgen_test]
    fn test_worker_engine_creation() {
        let engine = WorkerEngine::new();
        assert!(engine.is_ok());
    }

    #[wasm_bindgen_test]
    async fn test_worker_message_processing() {
        let mut engine = WorkerEngine::new().unwrap();

        let msg = WorkerMessage::Init;
        let msg_js = serde_wasm_bindgen::to_value(&msg).unwrap();

        let response = engine.process_message(msg_js).await;
        assert!(response.is_ok());
    }
}

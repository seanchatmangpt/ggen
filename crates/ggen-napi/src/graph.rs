// RDF Graph FFI bindings with zero-copy optimization

use napi::bindgen_prelude::*;
use napi_derive::napi;
use std::sync::Arc;
use tokio::sync::RwLock;
use ggen_core::graph::Graph;
use crate::error::GgenError;
use crate::types::QueryResults;

/// RDF graph wrapper with async disposal support
#[napi]
pub struct RdfGraph {
    inner: Arc<RwLock<Graph>>,
}

#[napi]
impl RdfGraph {
    /// Create a new empty RDF graph
    #[napi(constructor)]
    pub fn new() -> Result<Self> {
        let graph = Graph::new()
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(Self {
            inner: Arc::new(RwLock::new(graph)),
        })
    }

    /// Load RDF data from a file
    #[napi]
    pub async fn load_file(&self, path: String) -> Result<()> {
        let mut graph = self.inner.write().await;

        graph.load_file(&path)
            .await
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(())
    }

    /// Load RDF data from a Turtle string
    #[napi]
    pub async fn load_turtle(&self, turtle: String) -> Result<()> {
        let mut graph = self.inner.write().await;

        graph.load_turtle(&turtle)
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(())
    }

    /// Add a single triple to the graph
    #[napi]
    pub async fn add_triple(
        &self,
        subject: String,
        predicate: String,
        object: String,
    ) -> Result<()> {
        let mut graph = self.inner.write().await;

        graph.add_triple(&subject, &predicate, &object)
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(())
    }

    /// Execute a SPARQL query and return results
    #[napi]
    pub async fn query(&self, sparql: String) -> Result<QueryResults> {
        let graph = self.inner.read().await;
        let start = std::time::Instant::now();

        let results = graph.query(&sparql)
            .await
            .map_err(|e| GgenError::Sparql(e.to_string()))?;

        let execution_time_ms = start.elapsed().as_secs_f64() * 1000.0;

        // Convert Rust query results to NAPI types
        Ok(QueryResults {
            variables: results.variables().to_vec(),
            bindings: results.bindings()
                .map(|binding| {
                    binding.iter().map(|(var, value)| {
                        crate::types::QueryBinding {
                            var: var.to_string(),
                            value: value.to_string(),
                            value_type: value.value_type(),
                        }
                    }).collect()
                })
                .collect(),
            execution_time_ms,
        })
    }

    /// Get the number of triples in the graph
    #[napi]
    pub async fn count_triples(&self) -> Result<u32> {
        let graph = self.inner.read().await;

        let count = graph.count_triples()
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(count as u32)
    }

    /// Export the graph to Turtle format
    #[napi]
    pub async fn to_turtle(&self) -> Result<String> {
        let graph = self.inner.read().await;

        graph.to_turtle()
            .map_err(|e| GgenError::Graph(e.to_string()))
    }

    /// Clear all triples from the graph
    #[napi]
    pub async fn clear(&self) -> Result<()> {
        let mut graph = self.inner.write().await;

        graph.clear()
            .map_err(|e| GgenError::Graph(e.to_string()))?;

        Ok(())
    }

    /// Dispose of the graph and free resources
    #[napi]
    pub async fn dispose(&self) -> Result<()> {
        // Clear the graph to free memory
        self.clear().await
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn test_graph_creation() {
        let graph = RdfGraph::new().unwrap();
        let count = graph.count_triples().await.unwrap();
        assert_eq!(count, 0);
    }

    #[tokio::test]
    async fn test_add_triple() {
        let graph = RdfGraph::new().unwrap();

        graph.add_triple(
            "http://example.org/subject".to_string(),
            "http://example.org/predicate".to_string(),
            "http://example.org/object".to_string(),
        ).await.unwrap();

        let count = graph.count_triples().await.unwrap();
        assert_eq!(count, 1);
    }

    #[tokio::test]
    async fn test_load_turtle() {
        let graph = RdfGraph::new().unwrap();

        let turtle = r#"
            @prefix ex: <http://example.org/> .
            ex:subject ex:predicate ex:object .
        "#;

        graph.load_turtle(turtle.to_string()).await.unwrap();

        let count = graph.count_triples().await.unwrap();
        assert_eq!(count, 1);
    }

    #[tokio::test]
    async fn test_sparql_query() {
        let graph = RdfGraph::new().unwrap();

        let turtle = r#"
            @prefix ex: <http://example.org/> .
            ex:Alice a ex:Person .
        "#;

        graph.load_turtle(turtle.to_string()).await.unwrap();

        let results = graph.query(
            "SELECT ?s WHERE { ?s a <http://example.org/Person> }".to_string()
        ).await.unwrap();

        assert_eq!(results.variables.len(), 1);
        assert_eq!(results.bindings.len(), 1);
    }
}

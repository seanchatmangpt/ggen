/// AI provider integration FFI bindings

use napi::bindgen_prelude::*;
use napi_derive::napi;
use std::sync::Arc;
use tokio::sync::RwLock;
use ggen_ai::client::GenAiClient;
use ggen_ai::config::LlmConfig;
use crate::error::GgenError;
use crate::types::AiConfig;

/// AI-powered code generator
#[napi]
pub struct AiGenerator {
    client: Arc<RwLock<GenAiClient>>,
}

#[napi]
impl AiGenerator {
    /// Create a new AI generator with configuration
    #[napi(constructor)]
    pub fn new(config: AiConfig) -> Result<Self> {
        let llm_config = LlmConfig {
            provider: config.provider,
            model: config.model,
            api_key: config.api_key,
            temperature: config.temperature,
            max_tokens: config.max_tokens,
        };

        let client = GenAiClient::new(llm_config)
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(Self {
            client: Arc::new(RwLock::new(client)),
        })
    }

    /// Generate code from a prompt
    #[napi]
    pub async fn generate(&self, prompt: String) -> Result<String> {
        let client = self.client.read().await;

        let response = client.complete(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(response.content)
    }

    /// Generate a template from a description
    #[napi]
    pub async fn generate_template(&self, description: String) -> Result<String> {
        let client = self.client.read().await;

        let prompt = format!(
            "Generate a ggen template with YAML frontmatter for: {}\n\
             Include appropriate frontmatter fields (to, inject, etc.) and Tera template syntax.",
            description
        );

        let response = client.complete(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(response.content)
    }

    /// Generate SPARQL queries from natural language
    #[napi]
    pub async fn generate_sparql(&self, description: String, schema: Option<String>) -> Result<String> {
        let client = self.client.read().await;

        let schema_context = schema
            .map(|s| format!("Schema:\n{}\n\n", s))
            .unwrap_or_default();

        let prompt = format!(
            "{}Generate a SPARQL query for: {}\n\
             Return only the SPARQL query, no explanations.",
            schema_context, description
        );

        let response = client.complete(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(response.content)
    }

    /// Generate RDF ontology from a description
    #[napi]
    pub async fn generate_ontology(&self, description: String) -> Result<String> {
        let client = self.client.read().await;

        let prompt = format!(
            "Generate an RDF ontology in Turtle format for: {}\n\
             Use appropriate RDF/RDFS/OWL vocabularies. Return only the Turtle syntax.",
            description
        );

        let response = client.complete(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(response.content)
    }

    /// Refactor code using AI
    #[napi]
    pub async fn refactor_code(
        &self,
        code: String,
        instructions: String,
    ) -> Result<String> {
        let client = self.client.read().await;

        let prompt = format!(
            "Refactor the following code according to these instructions: {}\n\n\
             Code:\n```\n{}\n```\n\n\
             Return only the refactored code, no explanations.",
            instructions, code
        );

        let response = client.complete(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        Ok(response.content)
    }

    /// Stream generation results (returns async iterator)
    #[napi]
    pub async fn stream_generate(&self, prompt: String) -> Result<Vec<String>> {
        let client = self.client.read().await;

        // Note: For true streaming, we'd return an AsyncIterator
        // For now, we collect chunks into a vec
        let mut chunks = Vec::new();

        let stream = client.stream(&prompt)
            .await
            .map_err(|e| GgenError::Ai(e.to_string()))?;

        use futures::StreamExt;

        let mut stream = Box::pin(stream);
        while let Some(chunk) = stream.next().await {
            let chunk = chunk.map_err(|e| GgenError::Ai(e.to_string()))?;
            chunks.push(chunk);
        }

        Ok(chunks)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Note: These tests require API keys and are integration tests
    // They should be run separately with proper credentials

    #[test]
    fn test_ai_generator_creation() {
        let config = AiConfig {
            provider: "ollama".to_string(),
            model: "llama3".to_string(),
            api_key: None,
            temperature: Some(0.7),
            max_tokens: Some(1000),
        };

        // This will fail without Ollama running, but tests compilation
        let _result = AiGenerator::new(config);
    }
}

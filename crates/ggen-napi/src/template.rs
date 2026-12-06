/// Template parsing and rendering FFI bindings

use napi::bindgen_prelude::*;
use napi_derive::napi;
use std::sync::Arc;
use tokio::sync::RwLock;
use ggen_core::template::{Template as CoreTemplate, TemplateEngine};
use ggen_core::generator::Generator;
use crate::error::GgenError;
use crate::types::{GenContext, GenerationResult, TemplateFrontmatter};

/// Parsed template with frontmatter
#[napi]
pub struct Template {
    inner: Arc<CoreTemplate>,
}

#[napi]
impl Template {
    /// Parse a template from a string
    #[napi(factory)]
    pub fn from_string(content: String) -> Result<Self> {
        let template = CoreTemplate::parse(&content)
            .map_err(|e| GgenError::Template(e.to_string()))?;

        Ok(Self {
            inner: Arc::new(template),
        })
    }

    /// Parse a template from a file
    #[napi(factory)]
    pub async fn from_file(path: String) -> Result<Self> {
        let content = tokio::fs::read_to_string(&path)
            .await
            .map_err(|e| GgenError::Io(e))?;

        Self::from_string(content)
    }

    /// Get the template frontmatter
    #[napi]
    pub fn frontmatter(&self) -> Result<TemplateFrontmatter> {
        let fm = self.inner.frontmatter();

        Ok(TemplateFrontmatter {
            to: fm.to.clone(),
            inject: fm.inject.clone(),
            marker: fm.marker.clone(),
            skip_if_exists: fm.skip_if_exists,
            metadata: fm.metadata.clone(),
        })
    }

    /// Get the template body (without frontmatter)
    #[napi]
    pub fn body(&self) -> String {
        self.inner.body().to_string()
    }
}

/// Template renderer with caching and optimization
#[napi]
pub struct TemplateRenderer {
    engine: Arc<RwLock<TemplateEngine>>,
}

#[napi]
impl TemplateRenderer {
    /// Create a new template renderer
    #[napi(constructor)]
    pub fn new() -> Result<Self> {
        let engine = TemplateEngine::new()
            .map_err(|e| GgenError::Template(e.to_string()))?;

        Ok(Self {
            engine: Arc::new(RwLock::new(engine)),
        })
    }

    /// Render a template with the given context
    #[napi]
    pub async fn render(
        &self,
        template: &Template,
        context: GenContext,
    ) -> Result<GenerationResult> {
        let engine = self.engine.read().await;
        let start = std::time::Instant::now();

        // Convert GenContext to ggen-core context
        let ctx = ggen_core::generator::GenContext {
            vars: context.vars.as_object()
                .ok_or_else(|| GgenError::Template("vars must be an object".to_string()))?
                .clone(),
            rdf_files: context.rdf_files.unwrap_or_default(),
            sparql_queries: context.sparql_queries.unwrap_or_default(),
            deterministic_seed: context.deterministic_seed.map(|s| s as u64),
        };

        let result = engine.render(&template.inner, &ctx)
            .await
            .map_err(|e| GgenError::Template(e.to_string()))?;

        let execution_time_ms = start.elapsed().as_secs_f64() * 1000.0;

        Ok(GenerationResult {
            path: result.path,
            content: result.content,
            execution_time_ms,
            metadata: result.metadata,
        })
    }

    /// Render a template from a string
    #[napi]
    pub async fn render_string(
        &self,
        template_str: String,
        context: GenContext,
    ) -> Result<GenerationResult> {
        let template = Template::from_string(template_str)?;
        self.render(&template, context).await
    }

    /// Render a template from a file
    #[napi]
    pub async fn render_file(
        &self,
        template_path: String,
        context: GenContext,
    ) -> Result<GenerationResult> {
        let template = Template::from_file(template_path).await?;
        self.render(&template, context).await
    }

    /// Clear the template cache
    #[napi]
    pub async fn clear_cache(&self) -> Result<()> {
        let mut engine = self.engine.write().await;
        engine.clear_cache();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SIMPLE_TEMPLATE: &str = r#"---
to: "test.txt"
---
Hello {{ name }}!"#;

    #[test]
    fn test_template_parsing() {
        let template = Template::from_string(SIMPLE_TEMPLATE.to_string()).unwrap();
        let fm = template.frontmatter().unwrap();
        assert_eq!(fm.to, "test.txt");
        assert!(template.body().contains("Hello"));
    }

    #[tokio::test]
    async fn test_template_rendering() {
        let renderer = TemplateRenderer::new().unwrap();

        let mut vars = serde_json::Map::new();
        vars.insert("name".to_string(), serde_json::Value::String("World".to_string()));

        let context = GenContext {
            vars: serde_json::Value::Object(vars),
            rdf_files: None,
            sparql_queries: None,
            deterministic_seed: None,
        };

        let result = renderer.render_string(
            SIMPLE_TEMPLATE.to_string(),
            context,
        ).await.unwrap();

        assert_eq!(result.path, "test.txt");
        assert!(result.content.contains("Hello World"));
        assert!(result.execution_time_ms > 0.0);
    }
}

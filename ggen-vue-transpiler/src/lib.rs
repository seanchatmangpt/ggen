//! # ggen-vue-transpiler
//!
//! Production-grade Tera template to Vue 3 SFC transpiler
//!
//! ## Features
//!
//! - Parse Tera templates (variables, loops, conditionals, filters)
//! - Transform to Vue 3 SFCs with TypeScript
//! - Generate reactive <script setup> code
//! - Support for frontmatter metadata
//! - Full source map generation
//! - Type-safe transformations

pub mod ast;
pub mod codegen;
pub mod error;
pub mod parser;
pub mod transformer;

pub use ast::{TeraAst, TeraNode};
pub use codegen::VueCodeGenerator;
pub use error::{TranspilerError, TranspilerResult};
pub use parser::TeraParser;
pub use transformer::VueTransformer;

/// Main transpiler interface
pub struct VueTranspiler {
    parser: TeraParser,
    transformer: VueTransformer,
    codegen: VueCodeGenerator,
}

impl VueTranspiler {
    /// Create a new transpiler instance
    pub fn new() -> Self {
        Self {
            parser: TeraParser::new(),
            transformer: VueTransformer::new(),
            codegen: VueCodeGenerator::new(),
        }
    }

    /// Transpile a Tera template to Vue 3 SFC
    ///
    /// # Arguments
    ///
    /// * `input` - Tera template source code
    ///
    /// # Returns
    ///
    /// Vue 3 Single File Component as a string
    ///
    /// # Errors
    ///
    /// Returns `TranspilerError` if parsing or transformation fails
    pub fn transpile(&self, input: &str) -> TranspilerResult<String> {
        // Parse Tera template to AST
        let ast = self.parser.parse(input)?;

        // Transform AST to Vue representation
        let vue_ast = self.transformer.transform(&ast)?;

        // Generate Vue SFC code
        let sfc = self.codegen.generate(&vue_ast)?;

        Ok(sfc)
    }

    /// Transpile with source maps
    pub fn transpile_with_sourcemap(
        &self,
        input: &str,
        filename: &str,
    ) -> TranspilerResult<(String, String)> {
        let ast = self.parser.parse(input)?;
        let vue_ast = self.transformer.transform(&ast)?;
        let (sfc, sourcemap) = self.codegen.generate_with_sourcemap(&vue_ast, filename)?;

        Ok((sfc, sourcemap))
    }
}

impl Default for VueTranspiler {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_transpiler_basic() {
        let transpiler = VueTranspiler::new();
        let input = r#"
---
name: HelloWorld
props:
  - name: message
    type: String
    required: true
---
<div class="hello">
  <h1>{{ message }}</h1>
</div>
"#;

        let result = transpiler.transpile(input);
        assert!(result.is_ok());
        let sfc = result.unwrap();
        assert!(sfc.contains("<template>"));
        assert!(sfc.contains("<script setup lang=\"ts\">"));
        assert!(sfc.contains("defineProps"));
    }

    #[test]
    fn test_transpiler_with_loop() {
        let transpiler = VueTranspiler::new();
        let input = r#"
<ul>
{% for item in items %}
  <li>{{ item }}</li>
{% endfor %}
</ul>
"#;

        let result = transpiler.transpile(input);
        assert!(result.is_ok());
        let sfc = result.unwrap();
        assert!(sfc.contains("v-for"));
    }

    #[test]
    fn test_transpiler_with_conditional() {
        let transpiler = VueTranspiler::new();
        let input = r#"
{% if isVisible %}
  <p>Visible content</p>
{% endif %}
"#;

        let result = transpiler.transpile(input);
        assert!(result.is_ok());
        let sfc = result.unwrap();
        assert!(sfc.contains("v-if"));
    }
}

//! Vue SFC code generation

use crate::error::{TranspilerError, TranspilerResult};
use crate::transformer::{VueAst, VueComputed, VueMethod, VueProp, VueScript, VueState};

/// Vue code generator
pub struct VueCodeGenerator;

impl VueCodeGenerator {
    /// Create a new code generator
    pub fn new() -> Self {
        Self
    }

    /// Generate Vue SFC from Vue AST
    pub fn generate(&self, vue_ast: &VueAst) -> TranspilerResult<String> {
        let mut sfc = String::new();

        // Generate <template>
        sfc.push_str("<template>\n");
        sfc.push_str(&self.indent_template(&vue_ast.template));
        sfc.push_str("\n</template>\n\n");

        // Generate <script setup>
        sfc.push_str(&self.generate_script(&vue_ast.script)?);

        // Generate <style> if present
        if let Some(style) = &vue_ast.style {
            sfc.push_str("\n<style scoped>\n");
            sfc.push_str(style);
            sfc.push_str("\n</style>\n");
        }

        Ok(sfc)
    }

    /// Generate with source map
    pub fn generate_with_sourcemap(
        &self,
        vue_ast: &VueAst,
        filename: &str,
    ) -> TranspilerResult<(String, String)> {
        let sfc = self.generate(vue_ast)?;
        let sourcemap = self.generate_sourcemap(filename, &sfc)?;
        Ok((sfc, sourcemap))
    }

    /// Indent template content
    fn indent_template(&self, template: &str) -> String {
        template
            .lines()
            .map(|line| {
                if line.trim().is_empty() {
                    String::new()
                } else {
                    format!("  {}", line)
                }
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Generate <script setup> section
    fn generate_script(&self, script: &VueScript) -> TranspilerResult<String> {
        let mut output = String::new();

        output.push_str("<script setup lang=\"ts\">\n");

        // Imports
        for import in &script.imports {
            output.push_str(&import);
            output.push('\n');
        }

        if !script.imports.is_empty() {
            output.push('\n');
        }

        // Props
        if !script.props.is_empty() {
            output.push_str(&self.generate_props(&script.props)?);
            output.push('\n');
        }

        // Emits
        if !script.emits.is_empty() {
            output.push_str(&self.generate_emits(&script.emits)?);
            output.push('\n');
        }

        // State
        if !script.state.is_empty() {
            output.push_str(&self.generate_state(&script.state)?);
            output.push('\n');
        }

        // Computed
        if !script.computed.is_empty() {
            output.push_str(&self.generate_computed(&script.computed)?);
            output.push('\n');
        }

        // Methods
        if !script.methods.is_empty() {
            output.push_str(&self.generate_methods(&script.methods)?);
            output.push('\n');
        }

        // Lifecycle hooks
        if !script.lifecycle.is_empty() {
            output.push_str(&self.generate_lifecycle(&script.lifecycle)?);
        }

        output.push_str("</script>\n");

        Ok(output)
    }

    /// Generate props definition
    fn generate_props(&self, props: &[VueProp]) -> TranspilerResult<String> {
        let mut output = String::new();

        // Generate TypeScript interface
        output.push_str("interface Props {\n");
        for prop in props {
            let optional = if prop.required { "" } else { "?" };
            output.push_str(&format!(
                "  {}{}: {}\n",
                prop.name, optional, prop.prop_type
            ));
        }
        output.push_str("}\n\n");

        // Generate defineProps
        output.push_str("const props = withDefaults(defineProps<Props>(), {\n");
        for prop in props {
            if let Some(default) = &prop.default {
                output.push_str(&format!("  {}: {},\n", prop.name, default));
            }
        }
        output.push_str("})\n");

        Ok(output)
    }

    /// Generate emits definition
    fn generate_emits(&self, emits: &[String]) -> TranspilerResult<String> {
        let mut output = String::new();

        output.push_str("const emit = defineEmits<{\n");
        for event in emits {
            // Parse event signature if present, otherwise use void
            if event.contains(':') {
                let parts: Vec<&str> = event.split(':').collect();
                let name = parts[0].trim();
                let payload = parts.get(1).map(|p| p.trim()).unwrap_or("void");
                output.push_str(&format!("  (event: '{}', payload: {}): void\n", name, payload));
            } else {
                output.push_str(&format!("  (event: '{}'): void\n", event));
            }
        }
        output.push_str("}>()\n");

        Ok(output)
    }

    /// Generate reactive state
    fn generate_state(&self, state: &[VueState]) -> TranspilerResult<String> {
        let mut output = String::new();

        for s in state {
            output.push_str(&format!(
                "const {} = ref<{}>({})\n",
                s.name, s.state_type, s.initial_value
            ));
        }

        Ok(output)
    }

    /// Generate computed properties
    fn generate_computed(&self, computed: &[VueComputed]) -> TranspilerResult<String> {
        let mut output = String::new();

        for c in computed {
            output.push_str(&format!(
                "const {} = computed<{}>(() => {{\n  {}\n}})\n\n",
                c.name, c.return_type, c.body
            ));
        }

        Ok(output)
    }

    /// Generate methods
    fn generate_methods(&self, methods: &[VueMethod]) -> TranspilerResult<String> {
        let mut output = String::new();

        for method in methods {
            // Generate parameters
            let params = if method.params.is_empty() {
                String::new()
            } else {
                method
                    .params
                    .iter()
                    .map(|(name, typ)| format!("{}: {}", name, typ))
                    .collect::<Vec<_>>()
                    .join(", ")
            };

            output.push_str(&format!(
                "const {} = ({}) => {{\n  {}\n}}\n\n",
                method.name, params, method.body
            ));
        }

        Ok(output)
    }

    /// Generate lifecycle hooks
    fn generate_lifecycle(&self, hooks: &[String]) -> TranspilerResult<String> {
        let mut output = String::new();

        for hook in hooks {
            output.push_str(hook);
            output.push('\n');
        }

        Ok(output)
    }

    /// Generate source map
    fn generate_sourcemap(&self, filename: &str, sfc: &str) -> TranspilerResult<String> {
        // Simple source map generation
        // In production, use proper source map library
        let map = serde_json::json!({
            "version": 3,
            "file": filename,
            "sources": [filename],
            "mappings": "",
            "names": []
        });

        Ok(map.to_string())
    }
}

impl Default for VueCodeGenerator {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::TeraParser;
    use crate::transformer::VueTransformer;

    #[test]
    fn test_generate_basic_component() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();
        let codegen = VueCodeGenerator::new();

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

        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();
        let sfc = codegen.generate(&vue_ast).unwrap();

        assert!(sfc.contains("<template>"));
        assert!(sfc.contains("<script setup lang=\"ts\">"));
        assert!(sfc.contains("interface Props"));
        assert!(sfc.contains("defineProps"));
        assert!(sfc.contains("{{ message }}"));
    }

    #[test]
    fn test_generate_with_emits() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();
        let codegen = VueCodeGenerator::new();

        let input = r#"
---
name: ClickButton
emits:
  - click
  - change: string
---
<button @click="emit('click')">
  Click me
</button>
"#;

        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();
        let sfc = codegen.generate(&vue_ast).unwrap();

        assert!(sfc.contains("defineEmits"));
        assert!(sfc.contains("click"));
        assert!(sfc.contains("change"));
    }

    #[test]
    fn test_generate_with_state() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();
        let codegen = VueCodeGenerator::new();

        let input = r#"
<div>
  <p>{{ count }}</p>
</div>
"#;

        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();
        let sfc = codegen.generate(&vue_ast).unwrap();

        assert!(sfc.contains("const count = ref"));
    }
}

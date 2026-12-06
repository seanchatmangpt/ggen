//! Transform Tera AST to Vue AST

use crate::ast::{Attribute, Filter, TeraAst, TeraNode};
use crate::error::{TranspilerError, TranspilerResult};
use heck::{ToKebabCase, ToPascalCase, ToSnakeCase};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};

/// Vue AST representation
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueAst {
    pub template: String,
    pub script: VueScript,
    pub style: Option<String>,
    pub metadata: HashMap<String, String>,
}

/// Vue script section
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueScript {
    pub imports: Vec<String>,
    pub props: Vec<VueProp>,
    pub emits: Vec<String>,
    pub state: Vec<VueState>,
    pub computed: Vec<VueComputed>,
    pub methods: Vec<VueMethod>,
    pub lifecycle: Vec<String>,
}

/// Vue prop definition
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueProp {
    pub name: String,
    pub prop_type: String,
    pub required: bool,
    pub default: Option<String>,
}

/// Vue reactive state
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueState {
    pub name: String,
    pub state_type: String,
    pub initial_value: String,
}

/// Vue computed property
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueComputed {
    pub name: String,
    pub return_type: String,
    pub body: String,
}

/// Vue method
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct VueMethod {
    pub name: String,
    pub params: Vec<(String, String)>, // (name, type)
    pub return_type: String,
    pub body: String,
}

/// Vue transformer
pub struct VueTransformer {
    /// Track used variables
    variables: HashSet<String>,
    /// Track loop variables
    loop_vars: HashSet<String>,
}

impl VueTransformer {
    /// Create a new transformer
    pub fn new() -> Self {
        Self {
            variables: HashSet::new(),
            loop_vars: HashSet::new(),
        }
    }

    /// Transform Tera AST to Vue AST
    pub fn transform(&self, tera_ast: &TeraAst) -> TranspilerResult<VueAst> {
        let mut transformer = Self::new();

        // Transform template
        let template = transformer.transform_template(&tera_ast.nodes)?;

        // Build script from frontmatter and detected variables
        let script = transformer.build_script(tera_ast)?;

        // Generate metadata
        let metadata = transformer.build_metadata(tera_ast);

        Ok(VueAst {
            template,
            script,
            style: None,
            metadata,
        })
    }

    /// Transform template nodes to Vue template
    fn transform_template(&mut self, nodes: &[TeraNode]) -> TranspilerResult<String> {
        let mut output = String::new();

        for node in nodes {
            match node {
                TeraNode::Text { content } => {
                    output.push_str(content);
                }

                TeraNode::Variable { name, filters } => {
                    self.variables.insert(name.clone());
                    let transformed = self.transform_variable(name, filters)?;
                    output.push_str(&transformed);
                }

                TeraNode::ForLoop { item, iterable, body } => {
                    self.variables.insert(iterable.clone());
                    self.loop_vars.insert(item.clone());
                    let transformed = self.transform_for_loop(item, iterable, body)?;
                    output.push_str(&transformed);
                }

                TeraNode::Conditional {
                    condition,
                    then_branch,
                    elif_branches,
                    else_branch,
                } => {
                    let transformed = self.transform_conditional(
                        condition,
                        then_branch,
                        elif_branches,
                        else_branch,
                    )?;
                    output.push_str(&transformed);
                }

                TeraNode::Element {
                    tag,
                    attributes,
                    children,
                    self_closing,
                } => {
                    let transformed = self.transform_element(tag, attributes, children, *self_closing)?;
                    output.push_str(&transformed);
                }

                TeraNode::Include { template, .. } => {
                    // Transform to component import
                    let component_name = template
                        .trim_end_matches(".html")
                        .trim_end_matches(".tera")
                        .to_pascal_case();
                    output.push_str(&format!("<{} />", component_name));
                }

                TeraNode::Comment { content } => {
                    output.push_str(&format!("<!-- {} -->", content));
                }

                TeraNode::Set { name, value } => {
                    // Sets become reactive refs
                    self.variables.insert(name.clone());
                    // Don't output in template, handled in script
                }

                TeraNode::Block { name: _, body } => {
                    // Blocks just output their body
                    let transformed = self.transform_template(body)?;
                    output.push_str(&transformed);
                }

                TeraNode::Macro { .. } => {
                    return Err(TranspilerError::UnsupportedFeature(
                        "Macros not yet supported".to_string(),
                    ));
                }
            }
        }

        Ok(output)
    }

    /// Transform variable interpolation
    fn transform_variable(&self, name: &str, filters: &[Filter]) -> TranspilerResult<String> {
        let mut result = name.to_string();

        // Apply filters as Vue filter/method calls
        for filter in filters {
            result = match filter.name.as_str() {
                "kebab_case" => format!("toKebabCase({})", result),
                "pascal_case" => format!("toPascalCase({})", result),
                "camel_case" => format!("toCamelCase({})", result),
                "snake_case" => format!("toSnakeCase({})", result),
                "upper" => format!("{}.toUpperCase()", result),
                "lower" => format!("{}.toLowerCase()", result),
                "title" => format!("toTitleCase({})", result),
                "length" => format!("{}.length", result),
                "default" => {
                    let default_val = filter.args.first()
                        .ok_or_else(|| TranspilerError::TransformError("default filter requires argument".to_string()))?;
                    format!("({} ?? {})", result, default_val)
                }
                _ => {
                    // Custom filter becomes method call
                    let args = if filter.args.is_empty() {
                        String::new()
                    } else {
                        format!(", {}", filter.args.join(", "))
                    };
                    format!("{}({}{})", filter.name, result, args)
                }
            };
        }

        Ok(format!("{{ {} }}", result))
    }

    /// Transform for loop to v-for
    fn transform_for_loop(
        &mut self,
        item: &str,
        iterable: &str,
        body: &[TeraNode],
    ) -> TranspilerResult<String> {
        // Extract the wrapper element from body
        if let Some(TeraNode::Element { tag, attributes, children, self_closing }) = body.first() {
            let mut attrs = attributes.clone();

            // Add v-for directive
            attrs.push(Attribute {
                name: "v-for".to_string(),
                value: Some(format!("{} in {}", item, iterable)),
                is_dynamic: true,
            });

            // Add :key if not present
            if !attrs.iter().any(|a| a.name == ":key" || a.name == "key") {
                attrs.push(Attribute {
                    name: ":key".to_string(),
                    value: Some(item.to_string()),
                    is_dynamic: true,
                });
            }

            self.transform_element(tag, &attrs, children, *self_closing)
        } else {
            // Wrap body in div with v-for
            let body_html = self.transform_template(body)?;
            Ok(format!(
                r#"<div v-for="{} in {}" :key="{}">{}</div>"#,
                item, iterable, item, body_html
            ))
        }
    }

    /// Transform conditional to v-if/v-else-if/v-else
    fn transform_conditional(
        &mut self,
        condition: &str,
        then_branch: &[TeraNode],
        elif_branches: &[(String, Vec<TeraNode>)],
        else_branch: &Option<Vec<TeraNode>>,
    ) -> TranspilerResult<String> {
        let mut output = String::new();

        // Transform condition to Vue expression
        let vue_condition = self.transform_condition(condition)?;

        // If branch
        if let Some(first_node) = then_branch.first() {
            if let TeraNode::Element { tag, attributes, children, self_closing } = first_node {
                let mut attrs = attributes.clone();
                attrs.push(Attribute {
                    name: "v-if".to_string(),
                    value: Some(vue_condition),
                    is_dynamic: true,
                });
                output.push_str(&self.transform_element(tag, &attrs, children, *self_closing)?);
            } else {
                let body = self.transform_template(then_branch)?;
                output.push_str(&format!(r#"<div v-if="{}">{}</div>"#, vue_condition, body));
            }
        }

        // Elif branches
        for (elif_cond, elif_body) in elif_branches {
            let vue_elif_cond = self.transform_condition(elif_cond)?;
            if let Some(first_node) = elif_body.first() {
                if let TeraNode::Element { tag, attributes, children, self_closing } = first_node {
                    let mut attrs = attributes.clone();
                    attrs.push(Attribute {
                        name: "v-else-if".to_string(),
                        value: Some(vue_elif_cond),
                        is_dynamic: true,
                    });
                    output.push_str(&self.transform_element(tag, &attrs, children, *self_closing)?);
                } else {
                    let body = self.transform_template(elif_body)?;
                    output.push_str(&format!(r#"<div v-else-if="{}">{}</div>"#, vue_elif_cond, body));
                }
            }
        }

        // Else branch
        if let Some(else_body) = else_branch {
            if let Some(first_node) = else_body.first() {
                if let TeraNode::Element { tag, attributes, children, self_closing } = first_node {
                    let mut attrs = attributes.clone();
                    attrs.push(Attribute {
                        name: "v-else".to_string(),
                        value: None,
                        is_dynamic: false,
                    });
                    output.push_str(&self.transform_element(tag, &attrs, children, *self_closing)?);
                } else {
                    let body = self.transform_template(else_body)?;
                    output.push_str(&format!(r#"<div v-else>{}</div>"#, body));
                }
            }
        }

        Ok(output)
    }

    /// Transform Tera condition to Vue condition
    fn transform_condition(&self, condition: &str) -> TranspilerResult<String> {
        // Simple transformations
        let vue_cond = condition
            .replace(" and ", " && ")
            .replace(" or ", " || ")
            .replace(" not ", " !")
            .replace("is defined", "!== undefined")
            .replace("is not defined", "=== undefined");

        Ok(vue_cond)
    }

    /// Transform HTML element
    fn transform_element(
        &mut self,
        tag: &str,
        attributes: &[Attribute],
        children: &[TeraNode],
        self_closing: bool,
    ) -> TranspilerResult<String> {
        let mut output = format!("<{}", tag);

        // Transform attributes
        for attr in attributes {
            if attr.is_dynamic {
                // Dynamic attribute
                if let Some(value) = &attr.value {
                    output.push_str(&format!(r#" {}="{}""#, attr.name, value));
                } else {
                    output.push_str(&format!(" {}", attr.name));
                }
            } else {
                // Static attribute
                if let Some(value) = &attr.value {
                    output.push_str(&format!(r#" {}="{}""#, attr.name, value));
                } else {
                    output.push_str(&format!(" {}", attr.name));
                }
            }
        }

        if self_closing {
            output.push_str(" />");
        } else {
            output.push('>');

            // Transform children
            let children_html = self.transform_template(children)?;
            output.push_str(&children_html);

            output.push_str(&format!("</{}>", tag));
        }

        Ok(output)
    }

    /// Build Vue script from AST
    fn build_script(&self, tera_ast: &TeraAst) -> TranspilerResult<VueScript> {
        let mut script = VueScript {
            imports: vec!["import { ref, computed } from 'vue'".to_string()],
            props: Vec::new(),
            emits: Vec::new(),
            state: Vec::new(),
            computed: Vec::new(),
            methods: Vec::new(),
            lifecycle: Vec::new(),
        };

        // Add props from frontmatter
        if let Some(frontmatter) = &tera_ast.frontmatter {
            if let Some(props_def) = &frontmatter.props {
                for prop in props_def {
                    script.props.push(VueProp {
                        name: prop.name.clone(),
                        prop_type: prop.prop_type.clone(),
                        required: prop.required.unwrap_or(false),
                        default: prop.default.as_ref().map(|v| v.to_string()),
                    });
                }
            }

            if let Some(emits_def) = &frontmatter.emits {
                script.emits = emits_def.clone();
            }
        }

        // Add reactive state for detected variables
        for var in &self.variables {
            if !self.is_prop_variable(&script.props, var) && !self.loop_vars.contains(var) {
                script.state.push(VueState {
                    name: var.clone(),
                    state_type: "any".to_string(),
                    initial_value: "null".to_string(),
                });
            }
        }

        // Add case conversion methods if needed
        if self.needs_case_conversion_methods() {
            script.imports.push("import { toKebabCase, toPascalCase, toCamelCase, toSnakeCase, toTitleCase } from '@/utils/string'".to_string());
        }

        Ok(script)
    }

    /// Check if variable is a prop
    fn is_prop_variable(&self, props: &[VueProp], var: &str) -> bool {
        props.iter().any(|p| p.name == var)
    }

    /// Check if case conversion methods are needed
    fn needs_case_conversion_methods(&self) -> bool {
        // This would be set during transformation if filters are used
        // For now, always include them
        true
    }

    /// Build metadata
    fn build_metadata(&self, tera_ast: &TeraAst) -> HashMap<String, String> {
        let mut metadata = HashMap::new();

        if let Some(frontmatter) = &tera_ast.frontmatter {
            if let Some(name) = &frontmatter.name {
                metadata.insert("component_name".to_string(), name.clone());
            }
        }

        metadata
    }
}

impl Default for VueTransformer {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::TeraParser;

    #[test]
    fn test_transform_variable() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();

        let input = "{{ message }}";
        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();

        assert!(vue_ast.template.contains("{{ message }}"));
    }

    #[test]
    fn test_transform_for_loop() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();

        let input = r#"
<ul>
{% for item in items %}
  <li>{{ item }}</li>
{% endfor %}
</ul>
"#;
        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();

        assert!(vue_ast.template.contains("v-for"));
        assert!(vue_ast.template.contains("item in items"));
    }

    #[test]
    fn test_transform_conditional() {
        let parser = TeraParser::new();
        let transformer = VueTransformer::new();

        let input = r#"
{% if isVisible %}
  <p>Visible</p>
{% endif %}
"#;
        let ast = parser.parse(input).unwrap();
        let vue_ast = transformer.transform(&ast).unwrap();

        assert!(vue_ast.template.contains("v-if"));
        assert!(vue_ast.template.contains("isVisible"));
    }
}

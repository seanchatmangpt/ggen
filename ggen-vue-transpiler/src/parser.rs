//! Tera template parser

use crate::ast::{Attribute, Filter, Frontmatter, TeraAst, TeraNode};
use crate::error::{TranspilerError, TranspilerResult};
use lazy_static::lazy_static;
use regex::Regex;

lazy_static! {
    // Frontmatter delimiter
    static ref FRONTMATTER_RE: Regex = Regex::new(r"^---\s*\n([\s\S]*?)\n---\s*\n").unwrap();

    // Variable interpolation: {{ variable }}
    static ref VARIABLE_RE: Regex = Regex::new(r"\{\{\s*([^}]+)\s*\}\}").unwrap();

    // For loop: {% for item in items %}
    static ref FOR_START_RE: Regex = Regex::new(r"\{%\s*for\s+(\w+)\s+in\s+(\w+)\s*%\}").unwrap();
    static ref FOR_END_RE: Regex = Regex::new(r"\{%\s*endfor\s*%\}").unwrap();

    // If conditional: {% if condition %}
    static ref IF_START_RE: Regex = Regex::new(r"\{%\s*if\s+([^%]+?)\s*%\}").unwrap();
    static ref ELIF_RE: Regex = Regex::new(r"\{%\s*elif\s+([^%]+?)\s*%\}").unwrap();
    static ref ELSE_RE: Regex = Regex::new(r"\{%\s*else\s*%\}").unwrap();
    static ref IF_END_RE: Regex = Regex::new(r"\{%\s*endif\s*%\}").unwrap();

    // Include: {% include "template.html" %}
    static ref INCLUDE_RE: Regex = Regex::new(r#"\{%\s*include\s+"([^"]+)"\s*%\}"#).unwrap();

    // Set: {% set variable = value %}
    static ref SET_RE: Regex = Regex::new(r"\{%\s*set\s+(\w+)\s*=\s*([^%]+?)\s*%\}").unwrap();

    // Block: {% block name %}
    static ref BLOCK_START_RE: Regex = Regex::new(r"\{%\s*block\s+(\w+)\s*%\}").unwrap();
    static ref BLOCK_END_RE: Regex = Regex::new(r"\{%\s*endblock\s*%\}").unwrap();

    // Comment: {# comment #}
    static ref COMMENT_RE: Regex = Regex::new(r"\{#\s*([^#]*?)\s*#\}").unwrap();

    // HTML tag: <tag attr="value">
    static ref HTML_TAG_RE: Regex = Regex::new(r"<(/?)(\w+)((?:\s+[\w-]+(?:=(?:\"[^\"]*\"|'[^']*'|[^\s>]+))?)*)\s*(/?)>").unwrap();

    // Attribute: name="value" or name='value' or name
    static ref ATTRIBUTE_RE: Regex = Regex::new(r#"([\w-]+)(?:=(?:"([^"]*)"|'([^']*)'|([^\s>]+)))?"#).unwrap();
}

/// Tera template parser
pub struct TeraParser;

impl TeraParser {
    /// Create a new parser
    pub fn new() -> Self {
        Self
    }

    /// Parse a Tera template into an AST
    pub fn parse(&self, input: &str) -> TranspilerResult<TeraAst> {
        // Extract frontmatter if present
        let (frontmatter, template_body) = self.extract_frontmatter(input)?;

        let mut ast = if let Some(fm) = frontmatter {
            TeraAst::with_frontmatter(fm)
        } else {
            TeraAst::new()
        };

        // Parse template body
        let nodes = self.parse_template(&template_body)?;
        ast.nodes = nodes;

        Ok(ast)
    }

    /// Extract frontmatter from template
    fn extract_frontmatter(&self, input: &str) -> TranspilerResult<(Option<Frontmatter>, String)> {
        if let Some(captures) = FRONTMATTER_RE.captures(input) {
            let yaml_content = captures.get(1).unwrap().as_str();
            let frontmatter: Frontmatter = serde_yaml::from_str(yaml_content)
                .map_err(|e| TranspilerError::FrontmatterError(e.to_string()))?;

            let template_body = FRONTMATTER_RE.replace(input, "").to_string();
            Ok((Some(frontmatter), template_body))
        } else {
            Ok((None, input.to_string()))
        }
    }

    /// Parse template body into nodes
    fn parse_template(&self, input: &str) -> TranspilerResult<Vec<TeraNode>> {
        let mut nodes = Vec::new();
        let mut remaining = input;
        let mut position = 0;

        while !remaining.is_empty() {
            // Try to match Tera constructs
            if let Some(node) = self.try_parse_for_loop(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_conditional(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_block(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_include(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_set(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_comment(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_variable(&mut remaining, &mut position)? {
                nodes.push(node);
            } else if let Some(node) = self.try_parse_html_tag(&mut remaining, &mut position)? {
                nodes.push(node);
            } else {
                // Plain text
                let next_special = self.find_next_special_char(remaining);
                let text_end = next_special.unwrap_or(remaining.len());

                if text_end > 0 {
                    let text = remaining[..text_end].to_string();
                    nodes.push(TeraNode::Text { content: text });
                    remaining = &remaining[text_end..];
                    position += text_end;
                } else {
                    // Skip single character to avoid infinite loop
                    if remaining.len() > 0 {
                        nodes.push(TeraNode::Text {
                            content: remaining.chars().next().unwrap().to_string(),
                        });
                        remaining = &remaining[1..];
                        position += 1;
                    }
                }
            }
        }

        Ok(nodes)
    }

    /// Find next special character (template syntax)
    fn find_next_special_char(&self, input: &str) -> Option<usize> {
        let patterns = ["{%", "{{", "{#", "<"];
        patterns
            .iter()
            .filter_map(|p| input.find(p))
            .min()
    }

    /// Try to parse a for loop
    fn try_parse_for_loop(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = FOR_START_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let item = captures.get(1).unwrap().as_str().to_string();
            let iterable = captures.get(2).unwrap().as_str().to_string();

            let start = full_match.end();
            *remaining = &remaining[start..];
            *position += start;

            // Find matching endfor
            let body_end = self.find_end_tag(remaining, "endfor")?;
            let body_str = &remaining[..body_end];
            let body = self.parse_template(body_str)?;

            // Skip past endfor
            let endfor_match = FOR_END_RE.find(&remaining[body_end..]).unwrap();
            let skip = body_end + endfor_match.end();
            *remaining = &remaining[skip..];
            *position += skip;

            Ok(Some(TeraNode::ForLoop {
                item,
                iterable,
                body,
            }))
        } else {
            Ok(None)
        }
    }

    /// Try to parse a conditional
    fn try_parse_conditional(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = IF_START_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let condition = captures.get(1).unwrap().as_str().trim().to_string();

            let start = full_match.end();
            *remaining = &remaining[start..];
            *position += start;

            // Parse branches
            let (then_branch, elif_branches, else_branch, consumed) =
                self.parse_conditional_branches(remaining)?;

            *remaining = &remaining[consumed..];
            *position += consumed;

            Ok(Some(TeraNode::Conditional {
                condition,
                then_branch,
                elif_branches,
                else_branch,
            }))
        } else {
            Ok(None)
        }
    }

    /// Parse conditional branches (elif, else)
    fn parse_conditional_branches(
        &self,
        input: &str,
    ) -> TranspilerResult<(Vec<TeraNode>, Vec<(String, Vec<TeraNode>)>, Option<Vec<TeraNode>>, usize)> {
        let mut then_branch = Vec::new();
        let mut elif_branches = Vec::new();
        let mut else_branch = None;
        let mut pos = 0;
        let mut current_branch = &mut then_branch;

        while pos < input.len() {
            // Check for elif
            if let Some(elif_match) = ELIF_RE.find(&input[pos..]) {
                if elif_match.start() == 0 {
                    // Parse elif condition
                    let captures = ELIF_RE.captures(&input[pos..]).unwrap();
                    let condition = captures.get(1).unwrap().as_str().trim().to_string();
                    pos += elif_match.end();

                    // Create new elif branch
                    let mut branch = Vec::new();
                    elif_branches.push((condition, branch.clone()));
                    continue;
                }
            }

            // Check for else
            if let Some(else_match) = ELSE_RE.find(&input[pos..]) {
                if else_match.start() == 0 {
                    pos += else_match.end();
                    else_branch = Some(Vec::new());
                    continue;
                }
            }

            // Check for endif
            if let Some(endif_match) = IF_END_RE.find(&input[pos..]) {
                if endif_match.start() == 0 {
                    pos += endif_match.end();
                    break;
                }
            }

            // Parse content until next branch marker
            let next_marker = self.find_next_branch_marker(&input[pos..]);
            let content_end = next_marker.unwrap_or(input.len() - pos);

            if content_end > 0 {
                let content = &input[pos..pos + content_end];
                let nodes = self.parse_template(content)?;

                if let Some(ref mut else_vec) = else_branch {
                    else_vec.extend(nodes);
                } else if let Some((_, ref mut last_elif)) = elif_branches.last_mut() {
                    last_elif.extend(nodes);
                } else {
                    then_branch.extend(nodes);
                }

                pos += content_end;
            } else {
                break;
            }
        }

        Ok((then_branch, elif_branches, else_branch, pos))
    }

    /// Find next branch marker (elif, else, endif)
    fn find_next_branch_marker(&self, input: &str) -> Option<usize> {
        [
            ELIF_RE.find(input),
            ELSE_RE.find(input),
            IF_END_RE.find(input),
        ]
        .iter()
        .filter_map(|m| m.as_ref().map(|m| m.start()))
        .min()
    }

    /// Try to parse a block
    fn try_parse_block(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = BLOCK_START_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let name = captures.get(1).unwrap().as_str().to_string();

            let start = full_match.end();
            *remaining = &remaining[start..];
            *position += start;

            let body_end = self.find_end_tag(remaining, "endblock")?;
            let body_str = &remaining[..body_end];
            let body = self.parse_template(body_str)?;

            let endblock_match = BLOCK_END_RE.find(&remaining[body_end..]).unwrap();
            let skip = body_end + endblock_match.end();
            *remaining = &remaining[skip..];
            *position += skip;

            Ok(Some(TeraNode::Block { name, body }))
        } else {
            Ok(None)
        }
    }

    /// Try to parse an include
    fn try_parse_include(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = INCLUDE_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let template = captures.get(1).unwrap().as_str().to_string();

            let end = full_match.end();
            *remaining = &remaining[end..];
            *position += end;

            Ok(Some(TeraNode::Include {
                template,
                context: None,
            }))
        } else {
            Ok(None)
        }
    }

    /// Try to parse a set statement
    fn try_parse_set(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = SET_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let name = captures.get(1).unwrap().as_str().to_string();
            let value = captures.get(2).unwrap().as_str().trim().to_string();

            let end = full_match.end();
            *remaining = &remaining[end..];
            *position += end;

            Ok(Some(TeraNode::Set { name, value }))
        } else {
            Ok(None)
        }
    }

    /// Try to parse a comment
    fn try_parse_comment(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = COMMENT_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let content = captures.get(1).unwrap().as_str().to_string();

            let end = full_match.end();
            *remaining = &remaining[end..];
            *position += end;

            Ok(Some(TeraNode::Comment { content }))
        } else {
            Ok(None)
        }
    }

    /// Try to parse a variable
    fn try_parse_variable(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = VARIABLE_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let var_expr = captures.get(1).unwrap().as_str().trim();

            // Parse filters
            let (name, filters) = self.parse_variable_filters(var_expr);

            let end = full_match.end();
            *remaining = &remaining[end..];
            *position += end;

            Ok(Some(TeraNode::Variable { name, filters }))
        } else {
            Ok(None)
        }
    }

    /// Parse variable filters
    fn parse_variable_filters(&self, expr: &str) -> (String, Vec<Filter>) {
        let parts: Vec<&str> = expr.split('|').map(|s| s.trim()).collect();
        let name = parts[0].to_string();
        let filters = parts[1..]
            .iter()
            .map(|f| {
                let filter_parts: Vec<&str> = f.split('(').collect();
                let filter_name = filter_parts[0].trim().to_string();
                let args = if filter_parts.len() > 1 {
                    filter_parts[1]
                        .trim_end_matches(')')
                        .split(',')
                        .map(|s| s.trim().to_string())
                        .collect()
                } else {
                    Vec::new()
                };
                Filter {
                    name: filter_name,
                    args,
                }
            })
            .collect();

        (name, filters)
    }

    /// Try to parse an HTML tag
    fn try_parse_html_tag(
        &self,
        remaining: &mut &str,
        position: &mut usize,
    ) -> TranspilerResult<Option<TeraNode>> {
        if let Some(captures) = HTML_TAG_RE.captures(remaining) {
            let full_match = captures.get(0).unwrap();
            let is_closing = !captures.get(1).unwrap().as_str().is_empty();
            let tag = captures.get(2).unwrap().as_str().to_string();
            let attrs_str = captures.get(3).unwrap().as_str();
            let is_self_closing = !captures.get(4).unwrap().as_str().is_empty();

            if is_closing {
                // Just consume the closing tag, actual structure handled elsewhere
                let end = full_match.end();
                *remaining = &remaining[end..];
                *position += end;
                return Ok(None);
            }

            let end = full_match.end();
            *remaining = &remaining[end..];
            *position += end;

            // Parse attributes
            let attributes = self.parse_attributes(attrs_str);

            let children = if !is_self_closing {
                // Find matching closing tag
                if let Some(close_pos) = self.find_closing_tag(remaining, &tag) {
                    let children_str = &remaining[..close_pos];
                    let children = self.parse_template(children_str)?;

                    // Skip past closing tag
                    let closing_tag = format!("</{}>", tag);
                    let close_end = close_pos + closing_tag.len();
                    *remaining = &remaining[close_end..];
                    *position += close_end;

                    children
                } else {
                    Vec::new()
                }
            } else {
                Vec::new()
            };

            Ok(Some(TeraNode::Element {
                tag,
                attributes,
                children,
                self_closing: is_self_closing,
            }))
        } else {
            Ok(None)
        }
    }

    /// Parse HTML attributes
    fn parse_attributes(&self, attrs_str: &str) -> Vec<Attribute> {
        ATTRIBUTE_RE
            .captures_iter(attrs_str)
            .map(|cap| {
                let name = cap.get(1).unwrap().as_str().to_string();
                let value = cap.get(2)
                    .or(cap.get(3))
                    .or(cap.get(4))
                    .map(|m| m.as_str().to_string());

                // Check if it's a dynamic attribute (contains Tera syntax)
                let is_dynamic = value
                    .as_ref()
                    .map(|v| v.contains("{{") || v.contains("{%"))
                    .unwrap_or(false);

                Attribute {
                    name,
                    value,
                    is_dynamic,
                }
            })
            .collect()
    }

    /// Find closing tag for an HTML element
    fn find_closing_tag(&self, input: &str, tag: &str) -> Option<usize> {
        let opening = format!("<{}", tag);
        let closing = format!("</{}>", tag);

        let mut depth = 1;
        let mut pos = 0;

        while pos < input.len() {
            if input[pos..].starts_with(&closing) {
                depth -= 1;
                if depth == 0 {
                    return Some(pos);
                }
                pos += closing.len();
            } else if input[pos..].starts_with(&opening) {
                depth += 1;
                pos += opening.len();
            } else {
                pos += 1;
            }
        }

        None
    }

    /// Find end tag (endfor, endif, endblock)
    fn find_end_tag(&self, input: &str, end_tag: &str) -> TranspilerResult<usize> {
        let pattern = format!(r"\{{\%\s*{}\s*\%\}}", end_tag);
        let re = Regex::new(&pattern).map_err(|e| {
            TranspilerError::ParseError(format!("Invalid regex for {}: {}", end_tag, e))
        })?;

        re.find(input)
            .map(|m| m.start())
            .ok_or_else(|| {
                TranspilerError::ParseError(format!("Missing end tag: {}", end_tag))
            })
    }
}

impl Default for TeraParser {
    fn default() -> Self {
        Self::new()
    }
}

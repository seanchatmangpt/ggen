//! Abstract Syntax Tree for Tera templates

use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// Root AST node representing a complete Tera template
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TeraAst {
    /// Optional frontmatter metadata
    pub frontmatter: Option<Frontmatter>,
    /// Template body nodes
    pub nodes: Vec<TeraNode>,
}

/// Frontmatter metadata
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Frontmatter {
    /// Component name
    pub name: Option<String>,
    /// Props definitions
    pub props: Option<Vec<PropDefinition>>,
    /// Emits definitions
    pub emits: Option<Vec<String>>,
    /// Additional metadata
    #[serde(flatten)]
    pub metadata: HashMap<String, serde_json::Value>,
}

/// Prop definition
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PropDefinition {
    pub name: String,
    #[serde(rename = "type")]
    pub prop_type: String,
    pub required: Option<bool>,
    pub default: Option<serde_json::Value>,
    pub description: Option<String>,
}

/// AST node types
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "type")]
pub enum TeraNode {
    /// Plain text node
    Text {
        content: String,
    },

    /// Variable interpolation: {{ variable }}
    Variable {
        name: String,
        filters: Vec<Filter>,
    },

    /// For loop: {% for item in items %}
    ForLoop {
        item: String,
        iterable: String,
        body: Vec<TeraNode>,
    },

    /// Conditional: {% if condition %}
    Conditional {
        condition: String,
        then_branch: Vec<TeraNode>,
        elif_branches: Vec<(String, Vec<TeraNode>)>,
        else_branch: Option<Vec<TeraNode>>,
    },

    /// Block: {% block name %}
    Block {
        name: String,
        body: Vec<TeraNode>,
    },

    /// Include: {% include "template.html" %}
    Include {
        template: String,
        context: Option<HashMap<String, String>>,
    },

    /// Macro: {% macro name(args) %}
    Macro {
        name: String,
        args: Vec<String>,
        body: Vec<TeraNode>,
    },

    /// Set: {% set variable = value %}
    Set {
        name: String,
        value: String,
    },

    /// HTML element
    Element {
        tag: String,
        attributes: Vec<Attribute>,
        children: Vec<TeraNode>,
        self_closing: bool,
    },

    /// Comment: {# comment #}
    Comment {
        content: String,
    },
}

/// Filter applied to a variable
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Filter {
    pub name: String,
    pub args: Vec<String>,
}

/// HTML attribute
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Attribute {
    pub name: String,
    pub value: Option<String>,
    pub is_dynamic: bool,
}

impl TeraAst {
    /// Create a new empty AST
    pub fn new() -> Self {
        Self {
            frontmatter: None,
            nodes: Vec::new(),
        }
    }

    /// Create an AST with frontmatter
    pub fn with_frontmatter(frontmatter: Frontmatter) -> Self {
        Self {
            frontmatter: Some(frontmatter),
            nodes: Vec::new(),
        }
    }

    /// Add a node to the AST
    pub fn add_node(&mut self, node: TeraNode) {
        self.nodes.push(node);
    }
}

impl Default for TeraAst {
    fn default() -> Self {
        Self::new()
    }
}

impl TeraNode {
    /// Check if node is a text node
    pub fn is_text(&self) -> bool {
        matches!(self, TeraNode::Text { .. })
    }

    /// Check if node is a variable
    pub fn is_variable(&self) -> bool {
        matches!(self, TeraNode::Variable { .. })
    }

    /// Check if node is a control flow node
    pub fn is_control_flow(&self) -> bool {
        matches!(self, TeraNode::ForLoop { .. } | TeraNode::Conditional { .. })
    }
}

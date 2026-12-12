//! In-memory shape validator

use crate::shapes::Shape;
use crate::Result;

/// Outcome of validating a set of shapes
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ValidationResult {
    pub conforms: bool,
    pub violations: Vec<String>,
}

/// Validates a collection of shapes for well-formedness
#[derive(Debug, Clone)]
pub struct Validator {
    shapes: Vec<Shape>,
}

impl Validator {
    pub fn new(shapes: Vec<Shape>) -> Self {
        Self { shapes }
    }

    /// Flags every shape whose name is empty (or whitespace only).
    pub fn validate(&self) -> Result<ValidationResult> {
        let violations: Vec<String> = self
            .shapes
            .iter()
            .enumerate()
            .filter(|(_, s)| s.name.trim().is_empty())
            .map(|(i, _)| format!("shape at index {i} has an empty name"))
            .collect();
        Ok(ValidationResult {
            conforms: violations.is_empty(),
            violations,
        })
    }
}

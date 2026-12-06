#![deny(clippy::all)]

//! # ggen NAPI Bindings
//!
//! Production-grade Node.js FFI bindings for ggen using napi-rs.
//!
//! ## Features
//! - Zero-copy data transfer where possible
//! - Async/await support for all I/O operations
//! - Proper error propagation from Rust to JavaScript
//! - Resource safety with explicit disposal
//! - Performance monitoring built-in

use napi::bindgen_prelude::*;
use napi_derive::napi;
use std::sync::Arc;
use tokio::sync::RwLock;

mod error;
mod graph;
mod template;
mod ai;
mod types;
mod metrics;

pub use error::GgenError;
pub use graph::RdfGraph;
pub use template::{Template, TemplateRenderer};
pub use ai::AiGenerator;
pub use types::*;
pub use metrics::PerformanceMetrics;

/// Initialize the ggen NAPI module
#[napi]
pub fn init() -> Result<()> {
    // Initialize tracing for debugging
    tracing_subscriber::fmt()
        .with_max_level(tracing::Level::INFO)
        .try_init()
        .ok();

    Ok(())
}

/// Get the ggen version
#[napi]
pub fn version() -> String {
    env!("CARGO_PKG_VERSION").to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_version() {
        let v = version();
        assert!(!v.is_empty());
        assert!(v.starts_with("1."));
    }
}

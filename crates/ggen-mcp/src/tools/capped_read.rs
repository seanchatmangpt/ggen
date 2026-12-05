//! Bounded file reads for tool inputs: stat first, then read at most `max + 1`
//! bytes, so an oversize file is refused without being fully materialised.

use std::io::Read;
use std::path::{Path, PathBuf};

use crate::error::{ErrorCategory, McpError};

/// Default cap for TTL ontology / facts files (16 MiB).
pub const MAX_TTL_BYTES: u64 = 16 << 20;
/// Default cap for gate (`.rq`) files (1 MiB).
pub const MAX_GATE_BYTES: u64 = 1 << 20;
/// Default cap for `ggen.toml` / `pack.toml` (1 MiB).
pub const MAX_CONFIG_BYTES: u64 = 1 << 20;
/// Default cap for signal facts (4 MiB).
pub const MAX_SIGNAL_BYTES: u64 = 4 << 20;

/// Typed failure of a capped read.
#[derive(Debug, thiserror::Error)]
pub enum ToolError {
    #[error("{} is {len} bytes, exceeding cap {max}", path.display())]
    FileTooLarge { path: PathBuf, len: u64, max: u64 },
    #[error("{} unreadable: {message}", path.display())]
    Unreadable { path: PathBuf, message: String },
}

impl ToolError {
    /// Map to an `McpError`: oversize is always `InputTooLarge`; an I/O or
    /// UTF-8 failure uses the call site's own category.
    #[must_use]
    pub fn into_mcp(self, unreadable: ErrorCategory) -> McpError {
        match self {
            Self::FileTooLarge { .. } => {
                McpError::new(ErrorCategory::InputTooLarge, self.to_string())
            }
            Self::Unreadable { .. } => McpError::new(unreadable, self.to_string()),
        }
    }
}

fn unreadable(path: &Path, e: impl std::fmt::Display) -> ToolError {
    ToolError::Unreadable {
        path: path.to_path_buf(),
        message: e.to_string(),
    }
}

/// Read `path` as UTF-8, refusing files larger than `max` bytes.
///
/// # Errors
/// `FileTooLarge` when the stat length or the bounded read exceeds `max`;
/// `Unreadable` on open/read failure or invalid UTF-8.
pub fn read_capped(path: &Path, max: u64) -> Result<String, ToolError> {
    let meta = std::fs::metadata(path).map_err(|e| unreadable(path, e))?;
    // FIFOs / char devices stat as length 0 and open() can block: refuse
    // anything that is not a regular file before opening.
    if !meta.is_file() {
        return Err(unreadable(path, "not a regular file"));
    }
    if meta.len() > max {
        return Err(ToolError::FileTooLarge {
            path: path.to_path_buf(),
            len: meta.len(),
            max,
        });
    }
    let file = std::fs::File::open(path).map_err(|e| unreadable(path, e))?;
    let mut buf = Vec::new();
    file.take(max.saturating_add(1))
        .read_to_end(&mut buf)
        .map_err(|e| unreadable(path, e))?;
    if buf.len() as u64 > max {
        return Err(ToolError::FileTooLarge {
            path: path.to_path_buf(),
            len: buf.len() as u64,
            max,
        });
    }
    String::from_utf8(buf).map_err(|e| unreadable(path, e))
}

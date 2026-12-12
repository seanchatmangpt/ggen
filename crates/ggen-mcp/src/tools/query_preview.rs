//! `ggen_query_preview` — the flagship tool. Direct fix for the verified
//! failure that motivated this crate: a SPARQL query with a mandatory
//! (non-OPTIONAL) triple on a predicate used zero times in the graph
//! silently returned 0 of 113 expected rows, with no tool able to ask
//! "does my query return rows, and how many" before it was committed to a
//! template. See crates/ggen-mcp/README.md.

use std::collections::BTreeSet;
use std::path::Path;

use ggen_engine::graph::{EngineQueryResults, EngineValue, GraphEngine};
use ggen_graph::sparql::{check_sparql_syntax, sparql_kind, SparqlKind};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::error::{ErrorCategory, McpError};
use crate::limits::{MAX_QUERY_RESULT_ROWS, MAX_QUERY_TEXT_BYTES};
use crate::project_root::resolve_root;

#[derive(Debug, Deserialize, JsonSchema)]
pub struct QueryPreviewParams {
    /// Project root directory (containing `ggen.toml`).
    pub root: String,
    /// SPARQL query text to execute against the project's loaded graph.
    pub sparql: String,
    /// Maximum rows to return in the response body (still subject to the
    /// server's hard `MAX_QUERY_RESULT_ROWS` ceiling). Defaults to that
    /// ceiling when omitted.
    #[serde(default)]
    pub max_rows: Option<usize>,
}

#[derive(Debug, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum QueryKind {
    Select,
    Ask,
    Construct,
    Describe,
    Unknown,
}

impl From<SparqlKind> for QueryKind {
    fn from(k: SparqlKind) -> Self {
        match k {
            SparqlKind::Select => Self::Select,
            SparqlKind::Ask => Self::Ask,
            SparqlKind::Construct => Self::Construct,
            SparqlKind::Describe => Self::Describe,
            SparqlKind::Unknown => Self::Unknown,
        }
    }
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct QueryPreviewResult {
    pub ok: bool,
    pub query_kind: QueryKind,
    /// The TRUE row count before any truncation is applied. Always present,
    /// always honest -- this is the field that would have caught the
    /// motivating incident (a mandatory triple pattern silently matching
    /// nothing).
    pub row_count: usize,
    /// `true` iff `row_count` exceeds what's actually returned in `rows`.
    pub truncated: bool,
    /// `rows.len()` -- may be less than `row_count` when `truncated`.
    pub returned_rows: usize,
    /// SELECT bindings, one JSON object per row. Empty for ASK/CONSTRUCT.
    pub rows: Vec<serde_json::Map<String, serde_json::Value>>,
    /// Present (`Some(true|false)`) only for ASK queries.
    pub boolean_result: Option<bool>,
    /// Present specifically so a zero-row SELECT still tells the caller
    /// something: an empty set here on a zero-row result means none of the
    /// query's own bound terms ever touched the graph, which is the direct
    /// signal the motivating incident needed. The two query kinds populate
    /// this with different precision, and callers should not assume
    /// predicate-position specificity for SELECT:
    /// - CONSTRUCT/DESCRIBE (graph results): strictly triple-predicate
    ///   IRIs (`t.predicate` only).
    /// - SELECT (solution bindings): any IRI-shaped bound value across ALL
    ///   projected variables, regardless of which triple-pattern position
    ///   that variable occupies -- `EngineRow` carries no positional
    ///   (subject/predicate/object) metadata, so a subject- or
    ///   object-bound IRI lands here too, not just predicate-bound ones.
    pub touched_predicates: BTreeSet<String>,
    pub elapsed_ms: u64,
}

/// Validate and execute `params.sparql` against `params.root`'s project
///
/// graph. Pure function: no MCP/rmcp types in the signature, so this is
/// independently testable and reusable by the wire-protocol adapter.
///
///
/// # Errors
/// - `ErrorCategory::InputTooLarge` if `sparql` exceeds
///   [`MAX_QUERY_TEXT_BYTES`], checked before anything else.
/// - `ErrorCategory::SyntaxError` if the query does not parse -- checked
///   before the project graph is loaded, so a malformed query never pays
///   graph-load cost.
/// - `ErrorCategory::PathTraversal` / `ErrorCategory::GraphLoadError` if
///   `root` or the project's ontology cannot be resolved/loaded.
///
/// A **zero-row SELECT is never an error** -- `Ok(QueryPreviewResult { ok:
/// true, row_count: 0, .. })`. Making that fact loud instead of silent is
/// this tool's entire reason to exist.
pub fn query_preview(params: &QueryPreviewParams) -> Result<QueryPreviewResult, McpError> {
    let started = std::time::Instant::now();

    if params.sparql.len() > MAX_QUERY_TEXT_BYTES {
        return Err(McpError::new(
            ErrorCategory::InputTooLarge,
            format!("sparql text exceeds {MAX_QUERY_TEXT_BYTES} bytes"),
        ));
    }

    // Syntax gate FIRST, always, before graph load -- a malformed query
    // must never be attempted against the graph.
    // The parser is recursive; run it on a dedicated 8 MiB stack so deeply
    // nested input yields a typed error, not a process abort.
    // Stack overflow aborts (it is not a catchable panic), so bound bracket
    // nesting before the recursive parser ever sees the text.
    if max_nesting_depth(&params.sparql) > MAX_SPARQL_NESTING {
        return Err(McpError::new(
            ErrorCategory::InputTooLarge,
            format!("sparql nesting depth exceeds {MAX_SPARQL_NESTING}"),
        ));
    }
    let sparql = params.sparql.clone();
    on_big_stack(move || check_sparql_syntax(&sparql))?
        .map_err(|parse_err| McpError::new(ErrorCategory::SyntaxError, parse_err))?;
    let kind = sparql_kind(&params.sparql);

    let root = resolve_root(&params.root)?;
    let graph = load_graph(&root)?;

    let sparql = params.sparql.clone();
    let results = on_big_stack(move || {
        graph
            .query(&sparql)
            .map_err(|e| McpError::new(ErrorCategory::GraphLoadError, e.to_string()))
    })??;

    let response = match results {
        EngineQueryResults::Boolean(b) => QueryPreviewResult {
            ok: true,
            query_kind: kind.into(),
            row_count: 0,
            truncated: false,
            returned_rows: 0,
            rows: Vec::new(),
            boolean_result: Some(b),
            touched_predicates: BTreeSet::new(),
            elapsed_ms: started.elapsed().as_millis() as u64,
        },
        EngineQueryResults::Solutions(all_rows) => {
            let row_count = all_rows.len();
            let cap = params
                .max_rows
                .unwrap_or(MAX_QUERY_RESULT_ROWS)
                .min(MAX_QUERY_RESULT_ROWS);
            let truncated = row_count > cap;
            let mut touched_predicates = BTreeSet::new();
            let rows: Vec<_> = all_rows
                .into_iter()
                .take(cap)
                .map(|row| {
                    let mut obj = serde_json::Map::new();
                    for (var, value) in &row {
                        if let EngineValue::String(s) = value {
                            if s.starts_with("http://") || s.starts_with("https://") {
                                touched_predicates.insert(s.clone());
                            }
                        }
                        obj.insert(var.clone(), engine_value_to_json(value));
                    }
                    obj
                })
                .collect();
            QueryPreviewResult {
                ok: true,
                query_kind: kind.into(),
                row_count,
                truncated,
                returned_rows: rows.len(),
                rows,
                boolean_result: None,
                touched_predicates,
                elapsed_ms: started.elapsed().as_millis() as u64,
            }
        }
        EngineQueryResults::Graph(triples) => {
            let row_count = triples.len();
            let cap = params
                .max_rows
                .unwrap_or(MAX_QUERY_RESULT_ROWS)
                .min(MAX_QUERY_RESULT_ROWS);
            let truncated = row_count > cap;
            let mut touched_predicates: BTreeSet<String> = BTreeSet::new();
            let rows = triples
                .iter()
                .take(cap)
                .map(|t| {
                    touched_predicates.insert(t.predicate.clone());
                    let mut obj = serde_json::Map::new();
                    obj.insert(
                        "subject".into(),
                        serde_json::Value::String(t.subject.clone()),
                    );
                    obj.insert(
                        "predicate".into(),
                        serde_json::Value::String(t.predicate.clone()),
                    );
                    obj.insert(
                        "object".into(),
                        serde_json::Value::String(t.object_value.clone()),
                    );
                    obj
                })
                .collect();
            QueryPreviewResult {
                ok: true,
                query_kind: kind.into(),
                row_count,
                truncated,
                returned_rows: cap.min(row_count),
                rows,
                boolean_result: None,
                touched_predicates,
                elapsed_ms: started.elapsed().as_millis() as u64,
            }
        }
    };
    Ok(response)
}

const PARSE_STACK_BYTES: usize = 8 << 20;

/// Maximum bracket (`(`, `[`, `{`) nesting accepted in SPARQL text.
pub const MAX_SPARQL_NESTING: usize = 512;

/// Peak open-bracket depth of `text`. Invariant: only constructs that are
/// provably closed are skipped, so the result can only OVER-count real
/// nesting. Skipped: a single-line terminated `"..."`/`'...'`, a terminated
/// `"""..."""`/`'''...'''`, an IRIREF `<...>` (no whitespace or `<"{}|^`\`
/// inside, and `<` not preceded by an alphanumeric/`)`/`]`/`?`/`$`), and a
/// `#` comment (only at line start or after whitespace) to end of line. An
/// unterminated quote, or a `<` that is not a well-formed IRIREF, is treated
/// as an ordinary byte and counting continues; after such a `<`, literal
/// skipping is disabled to the end of that line (over-count is fail-closed).
fn max_nesting_depth(text: &str) -> usize {
    let bytes = text.as_bytes();
    let (mut depth, mut peak) = (0usize, 0usize);
    let mut i = 0usize;
    let mut no_literal_skip = false;
    while i < bytes.len() {
        let b = bytes[i];
        match b {
            b'(' | b'[' | b'{' => {
                depth += 1;
                peak = peak.max(depth);
                i += 1;
            }
            b')' | b']' | b'}' => {
                depth = depth.saturating_sub(1);
                i += 1;
            }
            b'#' if i == 0 || bytes[i - 1].is_ascii_whitespace() => {
                while i < bytes.len() && bytes[i] != b'\n' {
                    i += 1;
                }
            }
            b'<' => match skip_iriref(bytes, i) {
                Some(next) => i = next,
                None => {
                    // Ambiguous `<`: quotes on the rest of this line may be
                    // inside an unrecognised token, so stop skipping literals.
                    no_literal_skip = true;
                    i += 1;
                }
            },
            b'"' | b'\'' => {
                i = if no_literal_skip {
                    i + 1
                } else {
                    skip_terminated_literal(bytes, i, b).unwrap_or(i + 1)
                };
            }
            b'\n' => {
                no_literal_skip = false;
                i += 1;
            }
            _ => i += 1,
        }
    }
    peak
}

/// If `bytes[start] == b'<'` begins an IRIREF, return the index just past its
/// closing `>`. Returns `None` when `<` is a comparison operator or the span
/// to the next `>` contains a character illegal in an IRIREF (caller then
/// treats `<` as ordinary and keeps counting).
fn skip_iriref(bytes: &[u8], start: usize) -> Option<usize> {
    let prev = bytes[..start]
        .iter()
        .rev()
        .find(|c| !c.is_ascii_whitespace());
    if let Some(&p) = prev {
        if p.is_ascii_alphanumeric() || matches!(p, b')' | b']' | b'?' | b'$') {
            return None;
        }
    }
    for (off, &c) in bytes[start + 1..].iter().enumerate() {
        match c {
            b'>' => return Some(start + 1 + off + 1),
            c if c.is_ascii_whitespace() => return None,
            b'<' | b'"' | b'{' | b'}' | b'|' | b'^' | b'`' | b'\\' => return None,
            _ => {}
        }
    }
    None
}

/// If a quote `q` at `start` opens a literal that is TERMINATED (short: on
/// the same line; long `"""`/`'''`: anywhere later), return the index just
/// past the terminator. `None` means "unsure": the caller treats the quote as
/// an ordinary byte and keeps counting.
fn skip_terminated_literal(bytes: &[u8], start: usize, q: u8) -> Option<usize> {
    let long = bytes.get(start + 1) == Some(&q) && bytes.get(start + 2) == Some(&q);
    let mut j = if long { start + 3 } else { start + 1 };
    while j < bytes.len() {
        let c = bytes[j];
        if c == b'\\' && bytes.get(j + 1).is_some_and(|&n| long || n != b'\n') {
            j += 2;
        } else if long {
            if c == q && bytes.get(j + 1) == Some(&q) && bytes.get(j + 2) == Some(&q) {
                return Some(j + 3);
            }
            j += 1;
        } else if c == b'\n' {
            return None;
        } else if c == q {
            return Some(j + 1);
        } else {
            j += 1;
        }
    }
    None
}

/// Run `f` on a thread with an 8 MiB stack and join. A panic in `f` (or a
/// failure to spawn) becomes a typed `Internal` error.
fn on_big_stack<T, F>(f: F) -> Result<T, McpError>
where
    T: Send + 'static,
    F: FnOnce() -> T + Send + 'static,
{
    let handle = std::thread::Builder::new()
        .stack_size(PARSE_STACK_BYTES)
        .spawn(f)
        .map_err(|e| McpError::new(ErrorCategory::Internal, format!("spawn failed: {e}")))?;
    handle.join().map_err(|_| {
        McpError::new(
            ErrorCategory::Internal,
            "query parse/evaluation panicked (input likely too deeply nested)",
        )
    })
}

fn engine_value_to_json(value: &EngineValue) -> serde_json::Value {
    match value {
        EngineValue::Bool(b) => serde_json::Value::Bool(*b),
        EngineValue::Int(i) => serde_json::Value::from(*i),
        EngineValue::Float(f) => serde_json::Number::from_f64(*f)
            .map(serde_json::Value::Number)
            .unwrap_or(serde_json::Value::Null),
        EngineValue::String(s) => serde_json::Value::String(s.clone()),
    }
}

fn load_graph(root: &Path) -> Result<std::sync::Arc<dyn GraphEngine>, McpError> {
    ggen_engine::project_graph::load_for_query(root)
        .map_err(|e| McpError::new(ErrorCategory::GraphLoadError, e.to_string()))
}

#[cfg(test)]
mod nesting_tests {
    use super::*;

    fn hostile() -> String {
        format!("SELECT * WHERE {{ ?s ?p <a'b>{}' }}", "{".repeat(600))
    }

    #[test]
    fn ambiguous_lt_then_quote_does_not_hide_braces() {
        assert!(max_nesting_depth(&hostile()) > MAX_SPARQL_NESTING);
    }

    #[test]
    fn query_preview_refuses_hostile_input() {
        let err = query_preview(&QueryPreviewParams {
            root: ".".into(),
            sparql: hostile(),
            max_rows: None,
        })
        .expect_err("hostile nesting must be refused");
        assert!(matches!(err.category, ErrorCategory::InputTooLarge));
    }

    #[test]
    fn well_formed_literal_still_skipped() {
        let q = format!("SELECT * WHERE {{ ?s ?p \"{}\" }}", "{".repeat(600));
        assert_eq!(max_nesting_depth(&q), 1);
    }
}

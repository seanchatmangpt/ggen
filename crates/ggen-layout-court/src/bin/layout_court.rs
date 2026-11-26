//! Production layout-court CLI subject for zcode `taffy_cmd`.
//!
//! Loads a JSON layout fixture (tree + optional viewports / metrics / text
//! metadata), computes boxes via [`ggen_layout_court::LayoutCourt`], and
//! refuses on overflow, sibling overlap, hard metrics, or WCAG 1.4.12 spacing.
//!
//! ## argv
//!
//! ```text
//! layout_court [--help|-h]
//! layout_court [--subject|-s] <path.json> [--viewports <csv>]
//! layout_court [--viewports <csv>] [--subject|-s] <path.json>
//! ```
//!
//! Viewport sweep precedence (fail closed on empty/invalid override):
//! 1. `--viewports 320,375,...` argv
//! 2. env `UI_LAYOUT_VIEWPORTS` (same CSV form)
//! 3. subject JSON `viewports` array
//! 4. crate [`VIEWPORTS`]
//!
//! ## exit codes
//!
//! - **0** — pass
//! - **1** — court refuse (structured JSON on stderr)
//! - **2** — subject missing, unreadable, or invalid
//!
//! zcode should invoke:
//! `cargo run -p ggen-layout-court --bin layout_court -- <subject.json> [--viewports <csv>]`
//!
//! Package `default-run` is `ggen-layout-court` (built-in fixtures). This bin
//! is the JSON-subject entry for adapters.

use std::collections::HashMap;
use std::env;
use std::fs;
use std::path::Path;
use std::process::ExitCode;

use ggen_layout_court::{
    length, percent, AlignContent, AlignItems, CourtError, CourtOptions, Display, FlexDirection,
    FlexWrap, JustifyContent, LayoutCourt, NodeId, NodeMeta, Size, Style, TextMetrics,
    TextNodeInput, VIEWPORTS,
};
use serde::Deserialize;

/// Env key set by zcode `ui-layout-court` adapter (`viewportEnv`).
const UI_LAYOUT_VIEWPORTS_ENV: &str = "UI_LAYOUT_VIEWPORTS";

fn main() -> ExitCode {
    match run(env::args().skip(1).collect()) {
        Ok(()) => ExitCode::SUCCESS,
        Err(CliError::Refuse(reason)) => {
            eprintln!(
                "{}",
                serde_json::json!({
                    "ok": false,
                    "exit": 1,
                    "refuse": reason,
                })
            );
            ExitCode::from(1)
        }
        Err(CliError::Subject(msg)) => {
            eprintln!(
                "{}",
                serde_json::json!({
                    "ok": false,
                    "exit": 2,
                    "error": "subject_missing_or_unreadable",
                    "detail": msg,
                })
            );
            ExitCode::from(2)
        }
    }
}

#[derive(Debug)]
enum CliError {
    Refuse(serde_json::Value),
    Subject(String),
}

#[derive(Debug, Default)]
struct CliArgs {
    subject: Option<String>,
    /// Raw CSV from `--viewports` when present (validated later).
    viewports_csv: Option<String>,
}

fn run(args: Vec<String>) -> Result<(), CliError> {
    if args.iter().any(|a| a == "--help" || a == "-h") {
        print_help();
        return Ok(());
    }

    let cli = parse_args(&args)?;
    let subject = cli.subject.ok_or_else(|| {
        CliError::Subject(
            "missing subject path; usage: layout_court [--subject|-s] <path.json> [--viewports <csv>]"
                .into(),
        )
    })?;
    let path = Path::new(&subject);
    if !path.is_file() {
        return Err(CliError::Subject(format!(
            "subject path not found or not a file: {subject}"
        )));
    }

    let raw = fs::read_to_string(path)
        .map_err(|e| CliError::Subject(format!("cannot read subject {subject}: {e}")))?;

    let fixture: SubjectFixture = serde_json::from_str(&raw)
        .map_err(|e| CliError::Subject(format!("invalid subject JSON ({subject}): {e}")))?;

    let built = build_court(&fixture)
        .map_err(|e| CliError::Subject(format!("cannot build layout tree from subject: {e}")))?;

    let viewports = resolve_viewports(cli.viewports_csv.as_deref(), fixture.viewports.as_deref())?;
    let viewport_source =
        viewports_source_label(cli.viewports_csv.as_deref(), fixture.viewports.as_deref());

    let opts = CourtOptions {
        meta: &built.meta,
        text_metrics: &built.text,
        hard_fail_undersize: fixture.hard_fail_undersize.unwrap_or(false),
    };

    let mut court = built.court;
    match court.compute_viewports_with(&viewports, opts) {
        Ok(results) => {
            let soft_flags: usize = results.iter().map(|r| r.metric_report.soft.len()).sum();
            let widths: Vec<f32> = results.iter().map(|r| r.viewport_width).collect();
            println!(
                "{}",
                serde_json::json!({
                    "ok": true,
                    "exit": 0,
                    "viewports": results.len(),
                    "viewport_widths": widths,
                    "viewport_source": viewport_source,
                    "soft_flags": soft_flags,
                    "subject": subject,
                })
            );
            Ok(())
        }
        Err(err) => Err(CliError::Refuse(refuse_payload(&err))),
    }
}

/// Parse positional subject + optional `--viewports <csv>` (order-independent).
fn parse_args(args: &[String]) -> Result<CliArgs, CliError> {
    let mut out = CliArgs::default();
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--subject" | "-s" => {
                let path = args.get(i + 1).ok_or_else(|| {
                    CliError::Subject("--subject requires a path argument".into())
                })?;
                if out.subject.is_some() {
                    return Err(CliError::Subject(
                        "duplicate subject path (use one [--subject|-s] <path>)".into(),
                    ));
                }
                out.subject = Some(path.clone());
                i += 2;
            }
            "--viewports" => {
                let csv = args.get(i + 1).ok_or_else(|| {
                    CliError::Subject(
                        "--viewports requires a CSV argument (e.g. 320,375,393)".into(),
                    )
                })?;
                if out.viewports_csv.is_some() {
                    return Err(CliError::Subject("duplicate --viewports flag".into()));
                }
                out.viewports_csv = Some(csv.clone());
                i += 2;
            }
            flag if flag.starts_with('-') => {
                return Err(CliError::Subject(format!("unknown flag: {flag}")));
            }
            path => {
                if out.subject.is_some() {
                    return Err(CliError::Subject(format!(
                        "unexpected positional argument: {path}"
                    )));
                }
                out.subject = Some(path.to_string());
                i += 1;
            }
        }
    }
    Ok(out)
}

/// argv `--viewports` → env `UI_LAYOUT_VIEWPORTS` → fixture → crate [`VIEWPORTS`].
fn resolve_viewports(
    argv_csv: Option<&str>, fixture: Option<&[f32]>,
) -> Result<Vec<f32>, CliError> {
    if let Some(csv) = argv_csv {
        return parse_viewport_csv(csv, "argv --viewports");
    }
    if let Ok(csv) = env::var(UI_LAYOUT_VIEWPORTS_ENV) {
        // Env key present (even empty) → fail closed; do not silently fall through.
        return parse_viewport_csv(&csv, &format!("env {UI_LAYOUT_VIEWPORTS_ENV}"));
    }
    if let Some(v) = fixture {
        if v.is_empty() {
            return Err(CliError::Subject("subject viewports array is empty".into()));
        }
        return Ok(v.to_vec());
    }
    Ok(VIEWPORTS.to_vec())
}

fn viewports_source_label(argv_csv: Option<&str>, fixture: Option<&[f32]>) -> &'static str {
    if argv_csv.is_some() {
        "argv"
    } else if env::var_os(UI_LAYOUT_VIEWPORTS_ENV).is_some() {
        "env"
    } else if fixture.is_some() {
        "fixture"
    } else {
        "crate"
    }
}

/// Fail closed: empty CSV, empty tokens, or non-finite / non-positive widths.
fn parse_viewport_csv(csv: &str, source: &str) -> Result<Vec<f32>, CliError> {
    let trimmed = csv.trim();
    if trimmed.is_empty() {
        return Err(CliError::Subject(format!(
            "{source}: empty viewport CSV (fail closed)"
        )));
    }
    let mut out = Vec::new();
    for (idx, tok) in trimmed.split(',').enumerate() {
        let t = tok.trim();
        if t.is_empty() {
            return Err(CliError::Subject(format!(
                "{source}: empty token at index {idx} (fail closed)"
            )));
        }
        let w: f32 = t.parse().map_err(|_| {
            CliError::Subject(format!(
                "{source}: invalid viewport width {t:?} at index {idx} (fail closed)"
            ))
        })?;
        if !w.is_finite() || w <= 0.0 {
            return Err(CliError::Subject(format!(
                "{source}: viewport width must be finite and > 0, got {w} at index {idx} (fail closed)"
            )));
        }
        out.push(w);
    }
    if out.is_empty() {
        return Err(CliError::Subject(format!(
            "{source}: no viewports parsed (fail closed)"
        )));
    }
    Ok(out)
}

fn print_help() {
    println!(
        "\
layout_court — AOT Flexbox/Grid bbox court (overflow / overlap / metrics / text_spacing)

USAGE:
    layout_court [--help|-h]
    layout_court [--subject|-s] <subject.json> [--viewports <csv>]
    layout_court [--viewports <csv>] [--subject|-s] <subject.json>

OPTIONS:
    --viewports <csv>   Override sweep widths (e.g. 320,375,393,600,840,1280).
                        Precedence: argv > env UI_LAYOUT_VIEWPORTS > subject JSON > crate VIEWPORTS.
                        Empty or invalid CSV fails closed (exit 2).

EXIT CODES:
    0  pass
    1  court refuse (structured JSON on stderr)
    2  subject missing, unreadable, or invalid

SUBJECT JSON:
    {{
      \"root\": \"row\",
      \"viewports\": [320, 375, ...],          // optional; defaults to canonical VIEWPORTS
      \"hard_fail_undersize\": false,         // optional; soft 44px floor stays soft by default
      \"nodes\": [
        {{
          \"id\": \"btn\",
          \"style\": {{
            \"display\": \"flex\",              // flex | grid | none | block (default flex for parents)
            \"flex_direction\": \"row\",        // row | column | row-reverse | column-reverse
            \"size\": {{ \"width\": {{ \"px\": 44 }}, \"height\": {{ \"px\": 44 }} }},
            \"flex_grow\": 0,
            \"flex_shrink\": 0
          }},
          \"children\": [],                   // omit for leaves
          \"interactive\": true,              // optional → metrics 44/8
          \"group\": 1,                       // optional → Gestalt ratio
          \"text\": {{                        // optional → WCAG 1.4.12
            \"font_size\": 16,
            \"line_count\": 1,
            \"paragraph_count\": 1,
            \"char_count\": 10,
            \"word_count\": 2
          }}
        }}
      ]
    }}

ZCODE taffy_cmd:
    [\"cargo\", \"run\", \"-p\", \"ggen-layout-court\", \"--bin\", \"layout_court\", \"--\", \"<subject.json>\", \"--viewports\", \"<csv>\"]

NOTE:
    Package default-run is ggen-layout-court (built-in fixtures). Use --bin layout_court for JSON.
"
    );
}

fn refuse_payload(err: &CourtError) -> serde_json::Value {
    let (kind, detail) = match err {
        CourtError::MissingRoot => ("missing_root", err.to_string()),
        CourtError::Taffy(_) => ("taffy", err.to_string()),
        CourtError::OutOfBounds { .. } => ("overflow", err.to_string()),
        CourtError::Overlap { .. } => ("overlap", err.to_string()),
        CourtError::MetricHardFail { .. } => ("metrics", err.to_string()),
        CourtError::UndersizeRefuse { .. } => ("undersize", err.to_string()),
        CourtError::MissingTextNode { .. } => ("missing_text_node", err.to_string()),
    };
    serde_json::json!({
        "kind": kind,
        "detail": detail,
    })
}

// ---------------------------------------------------------------------------
// Subject fixture schema
// ---------------------------------------------------------------------------

#[derive(Debug, Deserialize)]
struct SubjectFixture {
    root: String,
    #[serde(default)]
    viewports: Option<Vec<f32>>,
    #[serde(default)]
    hard_fail_undersize: Option<bool>,
    nodes: Vec<FixtureNode>,
}

#[derive(Debug, Deserialize)]
struct FixtureNode {
    id: String,
    #[serde(default)]
    style: FixtureStyle,
    #[serde(default)]
    children: Vec<String>,
    #[serde(default)]
    interactive: bool,
    #[serde(default)]
    group: Option<u32>,
    #[serde(default)]
    text: Option<FixtureText>,
}

#[derive(Debug, Deserialize, Default)]
struct FixtureStyle {
    #[serde(default)]
    display: Option<String>,
    #[serde(default)]
    flex_direction: Option<String>,
    #[serde(default)]
    flex_wrap: Option<String>,
    #[serde(default)]
    justify_content: Option<String>,
    #[serde(default)]
    align_items: Option<String>,
    #[serde(default)]
    align_content: Option<String>,
    #[serde(default)]
    size: Option<FixtureSize>,
    #[serde(default)]
    flex_grow: Option<f32>,
    #[serde(default)]
    flex_shrink: Option<f32>,
    #[serde(default)]
    gap: Option<FixtureGap>,
}

#[derive(Debug, Deserialize, Default)]
struct FixtureSize {
    #[serde(default)]
    width: Option<FixtureDim>,
    #[serde(default)]
    height: Option<FixtureDim>,
}

#[derive(Debug, Deserialize)]
#[serde(untagged)]
enum FixtureDim {
    Object {
        #[serde(default)]
        px: Option<f32>,
        #[serde(default)]
        percent: Option<f32>,
        #[serde(default)]
        auto: Option<bool>,
    },
    /// Shorthand: bare number ⇒ px length.
    Px(f32),
}

#[derive(Debug, Deserialize)]
#[serde(untagged)]
enum FixtureGap {
    Uniform(f32),
    Axes {
        #[serde(default)]
        row: Option<f32>,
        #[serde(default)]
        column: Option<f32>,
    },
}

#[derive(Debug, Deserialize)]
struct FixtureText {
    font_size: f32,
    #[serde(default = "one_u32")]
    line_count: u32,
    #[serde(default = "one_u32")]
    paragraph_count: u32,
    #[serde(default)]
    char_count: u32,
    #[serde(default)]
    word_count: u32,
}

fn one_u32() -> u32 {
    1
}

struct BuiltSubject {
    court: LayoutCourt,
    meta: Vec<NodeMeta>,
    text: Vec<TextNodeInput>,
}

fn build_court(fixture: &SubjectFixture) -> Result<BuiltSubject, String> {
    if fixture.nodes.is_empty() {
        return Err("nodes array is empty".into());
    }

    let by_id: HashMap<&str, &FixtureNode> =
        fixture.nodes.iter().map(|n| (n.id.as_str(), n)).collect();
    if by_id.len() != fixture.nodes.len() {
        return Err("duplicate node id in subject".into());
    }
    if !by_id.contains_key(fixture.root.as_str()) {
        return Err(format!("root {:?} not found in nodes", fixture.root));
    }

    // Validate children refs.
    for n in &fixture.nodes {
        for c in &n.children {
            if !by_id.contains_key(c.as_str()) {
                return Err(format!("node {:?}: unknown child {:?}", n.id, c));
            }
        }
    }

    let order = topo_order(&fixture.nodes)?;
    let mut court = LayoutCourt::new();
    let mut ids: HashMap<String, NodeId> = HashMap::new();
    let mut meta = Vec::new();
    let mut text = Vec::new();

    for key in order {
        let node = by_id[key.as_str()];
        let style = style_from_fixture(&node.style)?;
        let nid = if node.children.is_empty() {
            court
                .new_leaf(style)
                .map_err(|e| format!("new_leaf {:?}: {e}", node.id))?
        } else {
            let child_ids: Vec<NodeId> = node
                .children
                .iter()
                .map(|c| {
                    ids.get(c)
                        .copied()
                        .ok_or_else(|| format!("child {:?} of {:?} not built yet", c, node.id))
                })
                .collect::<Result<Vec<_>, _>>()?;
            court
                .new_with_children(style, &child_ids)
                .map_err(|e| format!("new_with_children {:?}: {e}", node.id))?
        };
        ids.insert(node.id.clone(), nid);

        if node.interactive || node.group.is_some() {
            meta.push(NodeMeta {
                id: nid,
                interactive: node.interactive,
                group: node.group,
            });
        }
        if let Some(t) = &node.text {
            text.push(TextNodeInput {
                id: nid,
                metrics: TextMetrics {
                    font_size: t.font_size,
                    line_count: t.line_count,
                    paragraph_count: t.paragraph_count,
                    char_count: t.char_count,
                    word_count: t.word_count,
                },
            });
        }
    }

    let root = *ids
        .get(&fixture.root)
        .ok_or_else(|| format!("root {:?} missing after build", fixture.root))?;
    court.set_root(root);

    Ok(BuiltSubject { court, meta, text })
}

/// Kahn-style topo: parents after all children.
fn topo_order(nodes: &[FixtureNode]) -> Result<Vec<String>, String> {
    let mut remaining: HashMap<String, usize> = nodes
        .iter()
        .map(|n| (n.id.clone(), n.children.len()))
        .collect();
    // child → parents that depend on it
    let mut dependents: HashMap<String, Vec<String>> = HashMap::new();
    for n in nodes {
        for c in &n.children {
            dependents.entry(c.clone()).or_default().push(n.id.clone());
        }
    }

    let mut ready: Vec<String> = remaining
        .iter()
        .filter(|(_, &deg)| deg == 0)
        .map(|(id, _)| id.clone())
        .collect();
    ready.sort(); // deterministic

    let mut out = Vec::with_capacity(nodes.len());
    while let Some(id) = ready.pop() {
        out.push(id.clone());
        if let Some(parents) = dependents.get(&id) {
            for p in parents {
                if let Some(deg) = remaining.get_mut(p) {
                    *deg = deg.saturating_sub(1);
                    if *deg == 0 {
                        ready.push(p.clone());
                    }
                }
            }
        }
    }

    if out.len() != nodes.len() {
        return Err("cycle detected in node children graph".into());
    }
    Ok(out)
}

fn style_from_fixture(s: &FixtureStyle) -> Result<Style, String> {
    let mut style = Style::default();

    if let Some(d) = &s.display {
        style.display = match d.to_ascii_lowercase().as_str() {
            "flex" => Display::Flex,
            "grid" => Display::Grid,
            "none" => Display::None,
            other => {
                return Err(format!(
                    "unknown display: {other} (supported: flex|grid|none)"
                ))
            }
        };
    } else if s.flex_direction.is_some() {
        style.display = Display::Flex;
    }

    if let Some(fd) = &s.flex_direction {
        style.flex_direction = match fd.to_ascii_lowercase().as_str() {
            "row" => FlexDirection::Row,
            "column" => FlexDirection::Column,
            "row-reverse" | "row_reverse" => FlexDirection::RowReverse,
            "column-reverse" | "column_reverse" => FlexDirection::ColumnReverse,
            other => return Err(format!("unknown flex_direction: {other}")),
        };
    }

    if let Some(fw) = &s.flex_wrap {
        style.flex_wrap = match fw.to_ascii_lowercase().as_str() {
            "nowrap" | "no_wrap" | "no-wrap" => FlexWrap::NoWrap,
            "wrap" => FlexWrap::Wrap,
            "wrap-reverse" | "wrap_reverse" => FlexWrap::WrapReverse,
            other => return Err(format!("unknown flex_wrap: {other}")),
        };
    }

    if let Some(j) = &s.justify_content {
        style.justify_content = parse_justify(j)?;
    }
    if let Some(a) = &s.align_items {
        style.align_items = parse_align_items(a)?;
    }
    if let Some(a) = &s.align_content {
        style.align_content = parse_align_content(a)?;
    }

    if let Some(sz) = &s.size {
        style.size = Size {
            width: dim_to_dimension(sz.width.as_ref())?,
            height: dim_to_dimension(sz.height.as_ref())?,
        };
    }

    if let Some(g) = s.flex_grow {
        style.flex_grow = g;
    }
    if let Some(g) = s.flex_shrink {
        style.flex_shrink = g;
    }

    if let Some(gap) = &s.gap {
        match gap {
            FixtureGap::Uniform(v) => {
                style.gap = Size {
                    width: length(*v),
                    height: length(*v),
                };
            }
            FixtureGap::Axes { row, column } => {
                style.gap = Size {
                    width: length(column.unwrap_or(0.0)),
                    height: length(row.unwrap_or(0.0)),
                };
            }
        }
    }

    Ok(style)
}

fn dim_to_dimension(d: Option<&FixtureDim>) -> Result<ggen_layout_court::Dimension, String> {
    use ggen_layout_court::Dimension;
    match d {
        None => Ok(Dimension::auto()),
        Some(FixtureDim::Px(v)) => Ok(length(*v)),
        Some(FixtureDim::Object {
            px,
            percent: p,
            auto,
        }) => {
            if auto.unwrap_or(false) {
                Ok(Dimension::auto())
            } else if let Some(v) = px {
                Ok(length(*v))
            } else if let Some(v) = p {
                Ok(percent(*v))
            } else {
                Ok(Dimension::auto())
            }
        }
    }
}

fn parse_justify(s: &str) -> Result<JustifyContent, String> {
    // taffy 0.15: JustifyContent ≡ AlignContent struct with associated consts.
    Ok(match s.to_ascii_lowercase().as_str() {
        "flex-start" | "flex_start" | "start" => JustifyContent::FLEX_START,
        "flex-end" | "flex_end" | "end" => JustifyContent::FLEX_END,
        "center" => JustifyContent::CENTER,
        "space-between" | "space_between" => JustifyContent::SPACE_BETWEEN,
        "space-around" | "space_around" => JustifyContent::SPACE_AROUND,
        "space-evenly" | "space_evenly" => JustifyContent::SPACE_EVENLY,
        "stretch" => JustifyContent::STRETCH,
        other => return Err(format!("unknown justify_content: {other}")),
    })
}

fn parse_align_items(s: &str) -> Result<AlignItems, String> {
    Ok(match s.to_ascii_lowercase().as_str() {
        "flex-start" | "flex_start" | "start" => AlignItems::FLEX_START,
        "flex-end" | "flex_end" | "end" => AlignItems::FLEX_END,
        "center" => AlignItems::CENTER,
        "baseline" => AlignItems::BASELINE,
        "stretch" => AlignItems::STRETCH,
        other => return Err(format!("unknown align_items: {other}")),
    })
}

fn parse_align_content(s: &str) -> Result<AlignContent, String> {
    Ok(match s.to_ascii_lowercase().as_str() {
        "flex-start" | "flex_start" | "start" => AlignContent::FLEX_START,
        "flex-end" | "flex_end" | "end" => AlignContent::FLEX_END,
        "center" => AlignContent::CENTER,
        "stretch" => AlignContent::STRETCH,
        "space-between" | "space_between" => AlignContent::SPACE_BETWEEN,
        "space-around" | "space_around" => AlignContent::SPACE_AROUND,
        "space-evenly" | "space_evenly" => AlignContent::SPACE_EVENLY,
        other => return Err(format!("unknown align_content: {other}")),
    })
}

//! # ggen-layout-court
//!
//! Ahead-of-time Flexbox/Grid bounding-box court over [`taffy`].
//!
//! Build a layout tree, compute absolute boxes for the fixed viewport widths
//! [`VIEWPORTS`], and refuse any run that overflows the viewport or produces
//! pairwise sibling overlap.
//!
//! ## `no_std`
//!
//! This crate is `#![no_std]` + `alloc`. Taffy is pulled with `default-features
//! = false` (`taffy_tree` / `flexbox` / `grid` only), so the court stays
//! alloc-only — no OS `std` required for layout compute.

#![no_std]
#![forbid(unsafe_code)]

extern crate alloc;

use alloc::vec::Vec;
use core::fmt;

/// Soft/hard metric courts over computed boxes (touch targets, gaps, Gestalt).
pub mod metrics;

pub use taffy::prelude::{
    length, percent, AlignContent, AlignItems, AlignSelf, Dimension, Display, FlexDirection,
    FlexWrap, JustifyContent, LengthPercentage, NodeId, Position, Size, Style,
};
pub use taffy::{style, style_helpers};

pub use metrics::{check_metrics, HardFail, MetricReport, NodeMeta, SoftFail};

use taffy::prelude::{AvailableSpace, TaffyTree};
use taffy::TaffyError;

/// Synthetic WCAG 1.4.12 text-spacing court (lane 9 additive module).
pub mod text_spacing;

pub use text_spacing::{
    apply_wcag_1412_spacing, check_text_spacing, check_text_spacing_alone, SpacedTextBox,
    TextBoxSpec, TextMetrics, LETTER_SPACING_EM, LINE_HEIGHT_MULT, PARAGRAPH_SPACING_MULT,
    WORD_SPACING_EM,
};

/// Text-node authoring metrics for the post-layout WCAG 1.4.12 court.
///
/// Absolute bbox is taken from the compute walk for `id` — callers do not
/// supply layout coordinates here.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct TextNodeInput {
    pub id: NodeId,
    pub metrics: TextMetrics,
}

/// Optional post-bbox courts invoked by [`LayoutCourt::compute_with`].
///
/// Defaults keep soft undersize soft and skip text spacing when `text_metrics`
/// is empty. Hard metric refusals always refuse.
#[derive(Debug, Clone, Copy)]
pub struct CourtOptions<'a> {
    /// Interactive / Gestalt annotations for [`check_metrics`].
    pub meta: &'a [NodeMeta],
    /// Text nodes to expand under WCAG 1.4.12 via [`check_text_spacing`].
    pub text_metrics: &'a [TextNodeInput],
    /// When true, [`SoftFail::UndersizedTarget`] is refused (hard path for
    /// touch &lt; 44). Default `false` preserves soft-flag semantics.
    pub hard_fail_undersize: bool,
}

impl Default for CourtOptions<'static> {
    fn default() -> Self {
        Self::empty()
    }
}

impl CourtOptions<'_> {
    /// No metadata, soft undersize stays soft.
    #[inline]
    pub const fn empty() -> Self {
        Self {
            meta: &[],
            text_metrics: &[],
            hard_fail_undersize: false,
        }
    }
}

/// Canonical AOT viewport widths (CSS px) the court evaluates.
pub const VIEWPORTS: [f32; 6] = [320.0, 375.0, 393.0, 600.0, 840.0, 1280.0];

/// Axis-aligned bounding box in absolute (root-relative) coordinates.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct BBox {
    pub x: f32,
    pub y: f32,
    pub width: f32,
    pub height: f32,
}

impl BBox {
    /// Right edge (`x + width`).
    #[inline]
    pub fn right(self) -> f32 {
        self.x + self.width
    }

    /// Bottom edge (`y + height`).
    #[inline]
    pub fn bottom(self) -> f32 {
        self.y + self.height
    }

    /// True when the open interiors intersect (touching edges is allowed).
    #[inline]
    pub fn overlaps(self, other: BBox) -> bool {
        self.x < other.right()
            && other.x < self.right()
            && self.y < other.bottom()
            && other.y < self.bottom()
    }

    /// True when this box stays inside `[0, viewport_w] × [0, +∞)`.
    #[inline]
    pub fn in_viewport_width(self, viewport_w: f32) -> bool {
        self.x >= 0.0 && self.y >= 0.0 && self.right() <= viewport_w + f32::EPSILON
    }
}

/// One node's absolute box after a compute pass.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct NodeBox {
    pub id: NodeId,
    pub bbox: BBox,
}

/// All absolute boxes for a single viewport width.
#[derive(Debug, Clone, PartialEq)]
pub struct ViewportResult {
    pub viewport_width: f32,
    pub boxes: Vec<NodeBox>,
    /// Soft (and any non-refusing) metric outcomes for this viewport.
    pub metric_report: MetricReport,
    /// Spaced text boxes when [`CourtOptions::text_metrics`] was non-empty.
    pub spaced_text: Vec<SpacedTextBox>,
}

/// Court failures: taffy errors, out-of-bounds, sibling overlap, or metrics.
#[derive(Debug)]
pub enum CourtError {
    /// No root was set before [`LayoutCourt::compute`].
    MissingRoot,
    Taffy(TaffyError),
    OutOfBounds {
        viewport: f32,
        node: NodeId,
        bbox: BBox,
    },
    Overlap {
        viewport: f32,
        a: NodeId,
        b: NodeId,
        a_bbox: BBox,
        b_bbox: BBox,
    },
    /// [`check_metrics`] hard refusal (adjacent gap / Gestalt).
    MetricHardFail {
        viewport: f32,
        fail: HardFail,
    },
    /// Soft undersize refused because [`CourtOptions::hard_fail_undersize`].
    UndersizeRefuse {
        viewport: f32,
        node: NodeId,
        bbox: BBox,
        min_required: f32,
    },
    /// [`CourtOptions::text_metrics`] referenced a node absent from the compute walk.
    MissingTextNode {
        node: NodeId,
    },
}

impl fmt::Display for CourtError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            CourtError::MissingRoot => write!(f, "layout court has no root node"),
            CourtError::Taffy(e) => write!(f, "taffy: {e}"),
            CourtError::OutOfBounds {
                viewport,
                node,
                bbox,
            } => write!(
                f,
                "node {node:?} bbox {bbox:?} overflows viewport width {viewport}"
            ),
            CourtError::Overlap {
                viewport,
                a,
                b,
                a_bbox,
                b_bbox,
            } => write!(
                f,
                "siblings {a:?} ({a_bbox:?}) and {b:?} ({b_bbox:?}) overlap at viewport {viewport}"
            ),
            CourtError::MetricHardFail { viewport, fail } => {
                write!(f, "metrics hard fail at viewport {viewport}: {fail}")
            }
            CourtError::UndersizeRefuse {
                viewport,
                node,
                bbox,
                min_required,
            } => write!(
                f,
                "interactive {node:?} bbox {bbox:?} below {min_required}px (hard undersize) at viewport {viewport}"
            ),
            CourtError::MissingTextNode { node } => {
                write!(f, "text-spacing court: node {node:?} missing from absolute boxes")
            }
        }
    }
}

impl From<TaffyError> for CourtError {
    fn from(value: TaffyError) -> Self {
        CourtError::Taffy(value)
    }
}

/// Layout tree builder + multi-viewport court.
///
/// Typical flow: `new_leaf` / `new_with_children` → set root via the last
/// parent you build → [`LayoutCourt::compute`].
pub struct LayoutCourt {
    tree: TaffyTree<()>,
    /// Insertion-order node list (for walking absolute boxes).
    nodes: Vec<NodeId>,
    root: Option<NodeId>,
}

impl Default for LayoutCourt {
    fn default() -> Self {
        Self::new()
    }
}

impl LayoutCourt {
    /// Empty court (no root yet).
    pub fn new() -> Self {
        Self {
            tree: TaffyTree::new(),
            nodes: Vec::new(),
            root: None,
        }
    }

    /// Create a leaf and track it.
    pub fn new_leaf(&mut self, style: Style) -> Result<NodeId, CourtError> {
        let id = self.tree.new_leaf(style)?;
        self.nodes.push(id);
        Ok(id)
    }

    /// Create a parent with `children` and track it. Marks this node as root
    /// (last parent wins — call the outermost container last).
    pub fn new_with_children(
        &mut self, style: Style, children: &[NodeId],
    ) -> Result<NodeId, CourtError> {
        let id = self.tree.new_with_children(style, children)?;
        self.nodes.push(id);
        self.root = Some(id);
        Ok(id)
    }

    /// Explicitly set the compute root (overrides the last `new_with_children`).
    pub fn set_root(&mut self, root: NodeId) {
        self.root = Some(root);
    }

    /// Current root, if any.
    pub fn root(&self) -> Option<NodeId> {
        self.root
    }

    /// Compute absolute boxes for every width in [`VIEWPORTS`].
    ///
    /// Fails if any box leaves the viewport width strip (`x < 0`, `y < 0`, or
    /// `x + width > viewport`) or if any sibling pair overlaps. Always runs
    /// [`check_metrics`] / [`check_text_spacing`] with empty options (no-op
    /// unless metadata is supplied via [`Self::compute_with`]).
    pub fn compute(&mut self) -> Result<Vec<ViewportResult>, CourtError> {
        self.compute_with(CourtOptions::empty())
    }

    /// Like [`Self::compute`], with interactive / text-spacing courts enabled.
    pub fn compute_with(
        &mut self, opts: CourtOptions<'_>,
    ) -> Result<Vec<ViewportResult>, CourtError> {
        self.compute_viewports_with(&VIEWPORTS, opts)
    }

    /// Compute for an arbitrary viewport-width list (tests / custom sweeps).
    pub fn compute_viewports(
        &mut self, viewports: &[f32],
    ) -> Result<Vec<ViewportResult>, CourtError> {
        self.compute_viewports_with(viewports, CourtOptions::empty())
    }

    /// Compute for `viewports` with post-bbox metric and text-spacing courts.
    ///
    /// After absolute boxes, overflow, and sibling-overlap checks:
    /// 1. [`check_metrics`] on `opts.meta` — any [`HardFail`] →
    ///    [`CourtError::MetricHardFail`]. Soft undersize stays soft unless
    ///    `opts.hard_fail_undersize`.
    /// 2. Always [`check_text_spacing`] (empty inputs → `Ok([])`); bbox taken
    ///    from the compute walk. Unknown text node ids →
    ///    [`CourtError::MissingTextNode`]. Spacing failures reuse
    ///    overflow/overlap errors.
    pub fn compute_viewports_with(
        &mut self, viewports: &[f32], opts: CourtOptions<'_>,
    ) -> Result<Vec<ViewportResult>, CourtError> {
        let root = self.root.ok_or(CourtError::MissingRoot)?;

        let mut out = Vec::with_capacity(viewports.len());
        for &vw in viewports {
            let available = Size {
                width: AvailableSpace::Definite(vw),
                height: AvailableSpace::MaxContent,
            };
            self.tree.compute_layout(root, available)?;

            let boxes = self.collect_absolute(root)?;
            Self::assert_in_bounds(vw, &boxes)?;
            Self::assert_sibling_non_overlap(vw, &self.tree, root, &boxes)?;

            // Always invoke — empty meta is a no-op pass; hard fails refuse.
            let metric_report = check_metrics(&boxes, opts.meta);
            if let Some(fail) = metric_report.hard.first() {
                return Err(CourtError::MetricHardFail {
                    viewport: vw,
                    fail: fail.clone(),
                });
            }
            if opts.hard_fail_undersize {
                if let Some(SoftFail::UndersizedTarget {
                    node,
                    bbox,
                    min_required,
                }) = metric_report.soft.first()
                {
                    return Err(CourtError::UndersizeRefuse {
                        viewport: vw,
                        node: *node,
                        bbox: *bbox,
                        min_required: *min_required,
                    });
                }
            }

            // Always invoke — empty texts → Ok([]); missing ids refuse.
            // Obstacles exclude text subjects and containing ancestors (a parent
            // that fully wraps the original text must not fake-overlap expansion).
            let texts = build_text_specs(&boxes, opts.text_metrics)?;
            let obstacles = spacing_obstacles(&boxes, &texts);
            let spaced_text = check_text_spacing(vw, &texts, &obstacles)?;

            out.push(ViewportResult {
                viewport_width: vw,
                boxes,
                metric_report,
                spaced_text,
            });
        }
        Ok(out)
    }

    fn collect_absolute(&self, root: NodeId) -> Result<Vec<NodeBox>, CourtError> {
        let mut boxes = Vec::with_capacity(self.nodes.len());
        self.walk_absolute(root, 0.0, 0.0, &mut boxes)?;
        Ok(boxes)
    }

    fn walk_absolute(
        &self, node: NodeId, origin_x: f32, origin_y: f32, out: &mut Vec<NodeBox>,
    ) -> Result<(), CourtError> {
        let layout = self.tree.layout(node)?;
        let x = origin_x + layout.location.x;
        let y = origin_y + layout.location.y;
        let bbox = BBox {
            x,
            y,
            width: layout.size.width,
            height: layout.size.height,
        };
        out.push(NodeBox { id: node, bbox });

        let children = self.tree.children(node)?;
        for child in children {
            self.walk_absolute(child, x, y, out)?;
        }
        Ok(())
    }

    fn assert_in_bounds(viewport: f32, boxes: &[NodeBox]) -> Result<(), CourtError> {
        for nb in boxes {
            if !nb.bbox.in_viewport_width(viewport) {
                return Err(CourtError::OutOfBounds {
                    viewport,
                    node: nb.id,
                    bbox: nb.bbox,
                });
            }
        }
        Ok(())
    }

    fn assert_sibling_non_overlap(
        viewport: f32, tree: &TaffyTree<()>, node: NodeId, boxes: &[NodeBox],
    ) -> Result<(), CourtError> {
        let children = tree.children(node)?;
        for i in 0..children.len() {
            for j in (i + 1)..children.len() {
                let a = children[i];
                let b = children[j];
                let a_bbox = lookup(boxes, a);
                let b_bbox = lookup(boxes, b);
                if a_bbox.overlaps(b_bbox) {
                    return Err(CourtError::Overlap {
                        viewport,
                        a,
                        b,
                        a_bbox,
                        b_bbox,
                    });
                }
            }
        }
        for child in &children {
            Self::assert_sibling_non_overlap(viewport, tree, *child, boxes)?;
        }
        Ok(())
    }
}

fn lookup(boxes: &[NodeBox], id: NodeId) -> BBox {
    boxes
        .iter()
        .find(|nb| nb.id == id)
        .map(|nb| nb.bbox)
        .expect("node present in absolute walk")
}

fn build_text_specs(
    boxes: &[NodeBox], inputs: &[TextNodeInput],
) -> Result<Vec<TextBoxSpec>, CourtError> {
    let mut out = Vec::with_capacity(inputs.len());
    for t in inputs {
        let Some(nb) = boxes.iter().find(|nb| nb.id == t.id) else {
            return Err(CourtError::MissingTextNode { node: t.id });
        };
        out.push(TextBoxSpec {
            id: t.id,
            bbox: nb.bbox,
            metrics: t.metrics,
        });
    }
    Ok(out)
}

/// True when `outer` fully contains `inner` (edges may touch).
#[inline]
fn bbox_contains(outer: BBox, inner: BBox) -> bool {
    outer.x <= inner.x + f32::EPSILON
        && outer.y <= inner.y + f32::EPSILON
        && outer.right() + f32::EPSILON >= inner.right()
        && outer.bottom() + f32::EPSILON >= inner.bottom()
}

/// Non-text peers that must stay clear after WCAG expansion.
///
/// Drops (1) the text subjects themselves and (2) any box that fully contains a
/// text subject's original bbox (ancestors / wrappers). Remaining leaves and
/// chrome still refuse collisions after spacing.
fn spacing_obstacles(boxes: &[NodeBox], texts: &[TextBoxSpec]) -> Vec<NodeBox> {
    boxes
        .iter()
        .filter(|nb| {
            if texts.iter().any(|t| t.id == nb.id) {
                return false;
            }
            !texts.iter().any(|t| bbox_contains(nb.bbox, t.bbox))
        })
        .copied()
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use taffy::prelude::{length, FlexDirection};

    fn fixture_row_two_children() -> LayoutCourt {
        let mut court = LayoutCourt::new();
        let a = court
            .new_leaf(Style {
                size: Size {
                    width: length(100.0),
                    height: length(40.0),
                },
                ..Default::default()
            })
            .unwrap();
        let b = court
            .new_leaf(Style {
                size: Size {
                    width: length(100.0),
                    height: length(40.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    flex_direction: FlexDirection::Row,
                    size: Size {
                        width: Dimension::percent(1.0),
                        height: length(40.0),
                    },
                    ..Default::default()
                },
                &[a, b],
            )
            .unwrap();
        court
    }

    #[test]
    fn fixture_passes_all_viewports() {
        let mut court = fixture_row_two_children();
        let results = court.compute().expect("fixture must pass court");
        assert_eq!(results.len(), VIEWPORTS.len());
        for (r, &vw) in results.iter().zip(VIEWPORTS.iter()) {
            assert_eq!(r.viewport_width, vw);
            assert_eq!(r.boxes.len(), 3); // root + 2 leaves
        }
    }

    #[test]
    fn overflow_width_fails_court() {
        let mut court = LayoutCourt::new();
        let fat = court
            .new_leaf(Style {
                size: Size {
                    width: length(400.0),
                    height: length(20.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    size: Size {
                        width: length(400.0),
                        height: length(20.0),
                    },
                    ..Default::default()
                },
                &[fat],
            )
            .unwrap();

        let err = court
            .compute_viewports(&[320.0])
            .expect_err("400px tree must overflow 320");
        assert!(matches!(
            err,
            CourtError::OutOfBounds {
                viewport: 320.0,
                ..
            }
        ));
    }

    #[test]
    fn soft_undersize_does_not_refuse_by_default() {
        let mut court = LayoutCourt::new();
        let btn = court
            .new_leaf(Style {
                size: Size {
                    width: length(18.0),
                    height: length(18.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    size: Size {
                        width: length(18.0),
                        height: length(18.0),
                    },
                    ..Default::default()
                },
                &[btn],
            )
            .unwrap();

        let meta = [NodeMeta::interactive(btn)];
        let results = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &meta,
                    text_metrics: &[],
                    hard_fail_undersize: false,
                },
            )
            .expect("soft undersize must not refuse");
        assert!(results[0].metric_report.has_soft_fail());
        assert!(!results[0].metric_report.has_hard_fail());
    }

    #[test]
    fn hard_fail_undersize_flag_refuses_touch_below_44() {
        let mut court = LayoutCourt::new();
        let btn = court
            .new_leaf(Style {
                size: Size {
                    width: length(18.0),
                    height: length(18.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    size: Size {
                        width: length(18.0),
                        height: length(18.0),
                    },
                    ..Default::default()
                },
                &[btn],
            )
            .unwrap();

        let meta = [NodeMeta::interactive(btn)];
        let err = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &meta,
                    text_metrics: &[],
                    hard_fail_undersize: true,
                },
            )
            .expect_err("hard_fail_undersize must refuse");
        assert!(matches!(
            err,
            CourtError::UndersizeRefuse {
                viewport: 320.0,
                min_required: metrics::MIN_TARGET_PX,
                ..
            }
        ));
    }

    #[test]
    fn adjacent_gap_hard_fail_refuses_via_compute_with() {
        let mut court = LayoutCourt::new();
        let a = court
            .new_leaf(Style {
                size: Size {
                    width: length(44.0),
                    height: length(44.0),
                },
                ..Default::default()
            })
            .unwrap();
        let b = court
            .new_leaf(Style {
                size: Size {
                    width: length(44.0),
                    height: length(44.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    flex_direction: FlexDirection::Row,
                    gap: Size {
                        width: length(4.0),
                        height: length(0.0),
                    },
                    size: Size {
                        width: length(92.0),
                        height: length(44.0),
                    },
                    ..Default::default()
                },
                &[a, b],
            )
            .unwrap();

        let meta = [NodeMeta::interactive(a), NodeMeta::interactive(b)];
        let err = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &meta,
                    text_metrics: &[],
                    hard_fail_undersize: false,
                },
            )
            .expect_err("4px gap must MetricHardFail");
        assert!(matches!(
            err,
            CourtError::MetricHardFail {
                viewport: 320.0,
                fail: HardFail::AdjacentGap { .. },
            }
        ));
    }

    #[test]
    fn text_spacing_invoked_when_metrics_provided() {
        // Leaf near the right edge: letter/word growth must clip viewport 320.
        let mut court = LayoutCourt::new();
        let text = court
            .new_leaf(Style {
                size: Size {
                    width: length(280.0),
                    height: length(20.0),
                },
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    size: Size {
                        width: length(280.0),
                        height: length(20.0),
                    },
                    ..Default::default()
                },
                &[text],
            )
            .unwrap();

        // 280 + letter/word deltas (~93px) exceeds viewport 320.
        let texts = [TextNodeInput {
            id: text,
            metrics: TextMetrics {
                font_size: 16.0,
                line_count: 1,
                paragraph_count: 1,
                char_count: 40,
                word_count: 8,
            },
        }];
        let err = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &[],
                    text_metrics: &texts,
                    hard_fail_undersize: false,
                },
            )
            .expect_err("spaced text must clip");
        assert!(matches!(
            err,
            CourtError::OutOfBounds {
                viewport: 320.0,
                ..
            }
        ));
    }

    #[test]
    fn missing_text_node_fails_closed_not_silent_skip() {
        let mut court = fixture_row_two_children();
        let ghost = NodeId::new(999_999);
        let texts = [TextNodeInput {
            id: ghost,
            metrics: TextMetrics {
                font_size: 16.0,
                line_count: 1,
                paragraph_count: 1,
                char_count: 4,
                word_count: 1,
            },
        }];
        let err = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &[],
                    text_metrics: &texts,
                    hard_fail_undersize: false,
                },
            )
            .expect_err("unknown text id must refuse");
        assert!(matches!(err, CourtError::MissingTextNode { node } if node == ghost));
    }

    #[test]
    fn compute_with_invokes_metrics_and_text_spacing() {
        // Column: interactive row (44×44, 8px gap, no shrink) + roomy text below.
        let mut court = LayoutCourt::new();
        let a = court
            .new_leaf(Style {
                size: Size {
                    width: length(44.0),
                    height: length(44.0),
                },
                flex_shrink: 0.0,
                ..Default::default()
            })
            .unwrap();
        let b = court
            .new_leaf(Style {
                size: Size {
                    width: length(44.0),
                    height: length(44.0),
                },
                flex_shrink: 0.0,
                ..Default::default()
            })
            .unwrap();
        let row = court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    flex_direction: FlexDirection::Row,
                    gap: Size {
                        width: length(8.0),
                        height: length(0.0),
                    },
                    size: Size {
                        width: length(96.0),
                        height: length(44.0),
                    },
                    flex_shrink: 0.0,
                    ..Default::default()
                },
                &[a, b],
            )
            .unwrap();
        let text = court
            .new_leaf(Style {
                size: Size {
                    width: length(80.0),
                    height: length(20.0),
                },
                flex_shrink: 0.0,
                ..Default::default()
            })
            .unwrap();
        court
            .new_with_children(
                Style {
                    display: Display::Flex,
                    flex_direction: FlexDirection::Column,
                    gap: Size {
                        width: length(0.0),
                        height: length(40.0),
                    },
                    size: Size {
                        width: length(200.0),
                        height: length(120.0),
                    },
                    ..Default::default()
                },
                &[row, text],
            )
            .unwrap();

        let meta = [NodeMeta::interactive(a), NodeMeta::interactive(b)];
        let texts = [TextNodeInput {
            id: text,
            metrics: TextMetrics {
                font_size: 16.0,
                line_count: 1,
                paragraph_count: 1,
                char_count: 10,
                word_count: 2,
            },
        }];
        let results = court
            .compute_viewports_with(
                &[320.0],
                CourtOptions {
                    meta: &meta,
                    text_metrics: &texts,
                    hard_fail_undersize: false,
                },
            )
            .expect("legal metrics + roomy text must pass both courts");
        assert!(
            results[0].metric_report.is_pass(),
            "check_metrics must run clean: {:?}",
            results[0].metric_report
        );
        assert_eq!(
            results[0].spaced_text.len(),
            1,
            "check_text_spacing must run"
        );
        assert!(results[0].spaced_text[0].spaced.width > results[0].spaced_text[0].original.width);
    }

    #[test]
    fn compute_empty_options_still_runs_check_path() {
        let mut court = fixture_row_two_children();
        let results = court.compute().expect("empty opts must still succeed");
        // Prove the post-bbox courts ran: default MetricReport + empty spaced_text.
        for r in &results {
            assert!(r.metric_report.is_pass());
            assert!(r.spaced_text.is_empty());
        }
    }
}

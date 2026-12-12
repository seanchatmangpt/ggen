//! Compile-time spacing / touch-target metrics over computed [`crate::BBox`]es.
//!
//! Severity follows the soft/hard court taxonomy:
//! - [`SoftFail`] — flagged (undersized interactive target may still ship with a flag)
//! - [`HardFail`] — refuse (adjacent gap floor, Gestalt proximity ratio)
//!
//! Checks (Apple HIG / Material 3 / Gestalt proximity from the Zero-HITL brief):
//! - interactive targets ≥ [`MIN_TARGET_PX`] (soft-flag when below)
//! - adjacent interactive edge gap ≥ [`MIN_ADJACENT_GAP_PX`] (hard)
//! - when group metadata is present: `s_inter ≥ 2 · s_intra` (hard)

use alloc::vec::Vec;
use core::fmt;

use crate::{BBox, NodeBox, NodeId};

/// Apple HIG / brief floor for interactive target size (CSS px).
pub const MIN_TARGET_PX: f32 = 44.0;

/// Minimum edge-to-edge clearance between adjacent interactive targets (CSS px).
pub const MIN_ADJACENT_GAP_PX: f32 = 8.0;

/// Gestalt proximity: inter-group gap must be at least this multiple of intra-group gap.
pub const GESTALT_RATIO: f32 = 2.0;

/// Soft (flagged) metric failures — do not hard-refuse by default.
#[derive(Debug, Clone, PartialEq)]
pub enum SoftFail {
    /// Interactive node smaller than [`MIN_TARGET_PX`] on width and/or height.
    UndersizedTarget {
        node: NodeId,
        bbox: BBox,
        min_required: f32,
    },
}

impl fmt::Display for SoftFail {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SoftFail::UndersizedTarget {
                node,
                bbox,
                min_required,
            } => write!(
                f,
                "soft: interactive {node:?} bbox {bbox:?} below {min_required}px target floor"
            ),
        }
    }
}

/// Hard metric refusals — fail closed.
#[derive(Debug, Clone, PartialEq)]
pub enum HardFail {
    /// Two adjacent interactive targets closer than [`MIN_ADJACENT_GAP_PX`].
    AdjacentGap {
        a: NodeId,
        b: NodeId,
        gap: f32,
        min_required: f32,
    },
    /// Group metadata present but `s_inter < GESTALT_RATIO * s_intra`.
    GestaltRatio {
        s_inter: f32,
        s_intra: f32,
        required_ratio: f32,
    },
}

impl fmt::Display for HardFail {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            HardFail::AdjacentGap {
                a,
                b,
                gap,
                min_required,
            } => write!(
                f,
                "hard: interactive neighbors {a:?}/{b:?} gap {gap} < {min_required}"
            ),
            HardFail::GestaltRatio {
                s_inter,
                s_intra,
                required_ratio,
            } => write!(
                f,
                "hard: Gestalt s_inter={s_inter} < {required_ratio} * s_intra={s_intra}"
            ),
        }
    }
}

/// Unified metric outcome: soft flags and/or hard refusals.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct MetricReport {
    pub soft: Vec<SoftFail>,
    pub hard: Vec<HardFail>,
}

impl MetricReport {
    #[inline]
    pub fn is_pass(&self) -> bool {
        self.soft.is_empty() && self.hard.is_empty()
    }

    #[inline]
    pub fn has_hard_fail(&self) -> bool {
        !self.hard.is_empty()
    }

    #[inline]
    pub fn has_soft_fail(&self) -> bool {
        !self.soft.is_empty()
    }

    /// Fail closed on any hard refusal; soft flags alone still `Ok` the report.
    pub fn insist_hard(&self) -> Result<&Self, &HardFail> {
        match self.hard.first() {
            Some(h) => Err(h),
            None => Ok(self),
        }
    }
}

/// Per-node annotations the metrics court needs beyond raw boxes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NodeMeta {
    pub id: NodeId,
    /// True when the node is an interactive target (button, link, control).
    pub interactive: bool,
    /// Optional Gestalt / `sh:PropertyGroup` identity. Present ⇒ ratio check runs.
    pub group: Option<u32>,
}

impl NodeMeta {
    #[inline]
    pub const fn interactive(id: NodeId) -> Self {
        Self {
            id,
            interactive: true,
            group: None,
        }
    }

    #[inline]
    pub const fn interactive_in_group(id: NodeId, group: u32) -> Self {
        Self {
            id,
            interactive: true,
            group: Some(group),
        }
    }

    #[inline]
    pub const fn grouped(id: NodeId, group: u32) -> Self {
        Self {
            id,
            interactive: false,
            group: Some(group),
        }
    }
}

/// Run all metric checks over absolute boxes + optional metadata.
///
/// Nodes without metadata are treated as non-interactive / ungrouped (skipped
/// for touch and Gestalt). Soft undersize flags require `interactive: true`.
pub fn check_metrics(boxes: &[NodeBox], meta: &[NodeMeta]) -> MetricReport {
    let mut report = MetricReport::default();
    check_target_floors(boxes, meta, &mut report);
    check_adjacent_gaps(boxes, meta, &mut report);
    check_gestalt(boxes, meta, &mut report);
    report
}

fn lookup_bbox(boxes: &[NodeBox], id: NodeId) -> Option<BBox> {
    boxes.iter().find(|nb| nb.id == id).map(|nb| nb.bbox)
}

fn check_target_floors(boxes: &[NodeBox], meta: &[NodeMeta], report: &mut MetricReport) {
    for m in meta.iter().filter(|m| m.interactive) {
        let Some(bbox) = lookup_bbox(boxes, m.id) else {
            continue;
        };
        if bbox.width + f32::EPSILON < MIN_TARGET_PX || bbox.height + f32::EPSILON < MIN_TARGET_PX {
            report.soft.push(SoftFail::UndersizedTarget {
                node: m.id,
                bbox,
                min_required: MIN_TARGET_PX,
            });
        }
    }
}

/// Exterior edge gap for axis-aligned neighbors.
///
/// Returns `Some(gap)` when boxes share a horizontal or vertical adjacency strip
/// (projections overlap on one axis, separate on the other). Overlap → `Some(0)`.
/// Pure diagonal separation (no shared strip) → `None` (not adjacent).
pub fn adjacent_gap(a: BBox, b: BBox) -> Option<f32> {
    if a.overlaps(b) {
        return Some(0.0);
    }

    let x_overlap = a.x < b.right() && b.x < a.right();
    let y_overlap = a.y < b.bottom() && b.y < a.bottom();

    let dx = if a.right() <= b.x {
        b.x - a.right()
    } else if b.right() <= a.x {
        a.x - b.right()
    } else {
        0.0
    };

    let dy = if a.bottom() <= b.y {
        b.y - a.bottom()
    } else if b.bottom() <= a.y {
        a.y - b.bottom()
    } else {
        0.0
    };

    if x_overlap && dy > 0.0 {
        Some(dy)
    } else if y_overlap && dx > 0.0 {
        Some(dx)
    } else {
        None
    }
}

fn check_adjacent_gaps(boxes: &[NodeBox], meta: &[NodeMeta], report: &mut MetricReport) {
    let interactive: Vec<(NodeId, BBox)> = meta
        .iter()
        .filter(|m| m.interactive)
        .filter_map(|m| lookup_bbox(boxes, m.id).map(|b| (m.id, b)))
        .collect();

    for i in 0..interactive.len() {
        for j in (i + 1)..interactive.len() {
            let (a_id, a_bb) = interactive[i];
            let (b_id, b_bb) = interactive[j];
            if let Some(gap) = adjacent_gap(a_bb, b_bb) {
                if gap + f32::EPSILON < MIN_ADJACENT_GAP_PX {
                    report.hard.push(HardFail::AdjacentGap {
                        a: a_id,
                        b: b_id,
                        gap,
                        min_required: MIN_ADJACENT_GAP_PX,
                    });
                }
            }
        }
    }
}

/// Minimum exterior gap among all pairs in `items` (diagonal pairs skipped).
fn min_pair_gap(items: &[(NodeId, BBox)]) -> Option<f32> {
    let mut best: Option<f32> = None;
    for i in 0..items.len() {
        for j in (i + 1)..items.len() {
            if let Some(gap) = adjacent_gap(items[i].1, items[j].1) {
                best = Some(match best {
                    Some(g) => g.min(gap),
                    None => gap,
                });
            }
        }
    }
    best
}

fn check_gestalt(boxes: &[NodeBox], meta: &[NodeMeta], report: &mut MetricReport) {
    // Only fire when at least one node carries group metadata.
    if !meta.iter().any(|m| m.group.is_some()) {
        return;
    }

    let grouped: Vec<(u32, NodeId, BBox)> = meta
        .iter()
        .filter_map(|m| {
            let g = m.group?;
            let bb = lookup_bbox(boxes, m.id)?;
            Some((g, m.id, bb))
        })
        .collect();

    if grouped.len() < 2 {
        return;
    }

    // Collect unique group ids.
    let mut group_ids: Vec<u32> = Vec::new();
    for &(g, _, _) in &grouped {
        if !group_ids.contains(&g) {
            group_ids.push(g);
        }
    }
    if group_ids.len() < 2 {
        // Single group only — no inter-group gap to compare; skip.
        return;
    }

    // s_intra: min adjacent gap within any group that has ≥2 members.
    let mut s_intra: Option<f32> = None;
    for &gid in &group_ids {
        let members: Vec<(NodeId, BBox)> = grouped
            .iter()
            .filter(|(g, _, _)| *g == gid)
            .map(|(_, id, bb)| (*id, *bb))
            .collect();
        if let Some(g) = min_pair_gap(&members) {
            s_intra = Some(match s_intra {
                Some(cur) => cur.min(g),
                None => g,
            });
        }
    }

    // s_inter: min adjacent gap across different groups.
    let mut s_inter: Option<f32> = None;
    for i in 0..grouped.len() {
        for j in (i + 1)..grouped.len() {
            if grouped[i].0 == grouped[j].0 {
                continue;
            }
            if let Some(gap) = adjacent_gap(grouped[i].2, grouped[j].2) {
                s_inter = Some(match s_inter {
                    Some(cur) => cur.min(gap),
                    None => gap,
                });
            }
        }
    }

    let (Some(s_inter), Some(s_intra)) = (s_inter, s_intra) else {
        return;
    };

    if s_inter + f32::EPSILON < GESTALT_RATIO * s_intra {
        report.hard.push(HardFail::GestaltRatio {
            s_inter,
            s_intra,
            required_ratio: GESTALT_RATIO,
        });
    }
}

#[cfg(test)]
mod unit {
    use super::*;
    use taffy::NodeId;

    /// Fabricate stable NodeIds from raw indices (taffy slotmap generation 1).
    fn nid(n: u64) -> NodeId {
        NodeId::new(n)
    }

    fn nb(id: NodeId, x: f32, y: f32, w: f32, h: f32) -> NodeBox {
        NodeBox {
            id,
            bbox: BBox {
                x,
                y,
                width: w,
                height: h,
            },
        }
    }

    #[test]
    fn undersized_target_is_soft_not_hard() {
        let a = nid(1);
        let boxes = [nb(a, 0.0, 0.0, 40.0, 40.0)];
        let meta = [NodeMeta::interactive(a)];
        let r = check_metrics(&boxes, &meta);
        assert!(r.has_soft_fail());
        assert!(!r.has_hard_fail());
        assert!(matches!(
            r.soft[0],
            SoftFail::UndersizedTarget {
                min_required: MIN_TARGET_PX,
                ..
            }
        ));
        assert!(r.insist_hard().is_ok());
    }

    #[test]
    fn tight_adjacent_gap_is_hard() {
        let a = nid(1);
        let b = nid(2);
        // 44×44 targets, 4px horizontal gap (below 8).
        let boxes = [nb(a, 0.0, 0.0, 44.0, 44.0), nb(b, 48.0, 0.0, 44.0, 44.0)];
        let meta = [NodeMeta::interactive(a), NodeMeta::interactive(b)];
        let r = check_metrics(&boxes, &meta);
        assert!(r.has_hard_fail());
        assert!(matches!(
            r.hard[0],
            HardFail::AdjacentGap {
                min_required: MIN_ADJACENT_GAP_PX,
                ..
            }
        ));
    }
}

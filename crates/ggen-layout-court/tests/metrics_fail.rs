//! Failing fixtures for touch-target / adjacent-gap / Gestalt metric courts.
//!
//! SoftFail = undersized interactive (flagged).
//! HardFail = adjacent gap < 8px, or Gestalt s_inter < 2 · s_intra.

use ggen_layout_court::metrics::{
    check_metrics, HardFail, NodeMeta, SoftFail, MIN_ADJACENT_GAP_PX, MIN_TARGET_PX,
};
use ggen_layout_court::{BBox, NodeBox, NodeId};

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
fn fixture_undersized_target_soft_fails() {
    let btn = nid(10);
    let boxes = [nb(btn, 8.0, 8.0, 18.0, 18.0)]; // anti-vacuity: 18px primary
    let meta = [NodeMeta::interactive(btn)];

    let report = check_metrics(&boxes, &meta);
    assert!(
        report.has_soft_fail() && !report.has_hard_fail(),
        "18px target must soft-flag only: {report:?}"
    );
    assert!(matches!(
        &report.soft[..],
        [SoftFail::UndersizedTarget {
            min_required: MIN_TARGET_PX,
            ..
        }]
    ));
    // Soft alone does not refuse hard gate.
    assert!(report.insist_hard().is_ok());
}

#[test]
fn fixture_adjacent_gap_hard_fails() {
    let a = nid(1);
    let b = nid(2);
    // Legal 44×44 targets, illegal 4px gap.
    let boxes = [
        nb(a, 0.0, 0.0, MIN_TARGET_PX, MIN_TARGET_PX),
        nb(b, MIN_TARGET_PX + 4.0, 0.0, MIN_TARGET_PX, MIN_TARGET_PX),
    ];
    let meta = [NodeMeta::interactive(a), NodeMeta::interactive(b)];

    let report = check_metrics(&boxes, &meta);
    assert!(report.has_hard_fail(), "4px adjacent gap must hard-fail");
    assert!(matches!(
        &report.hard[..],
        [HardFail::AdjacentGap {
            gap,
            min_required: MIN_ADJACENT_GAP_PX,
            ..
        }] if (*gap - 4.0).abs() < f32::EPSILON
    ));
    assert!(report.insist_hard().is_err());
}

#[test]
fn fixture_gestalt_ratio_hard_fails_when_groups_present() {
    let a1 = nid(1);
    let a2 = nid(2);
    let b1 = nid(3);
    // Group A: two 44×44 boxes with 8px intra gap.
    // Group B: one box 12px from A's right edge → s_inter=12 < 2*8=16.
    let boxes = [
        nb(a1, 0.0, 0.0, 44.0, 44.0),
        nb(a2, 52.0, 0.0, 44.0, 44.0),  // gap 8 within group A
        nb(b1, 108.0, 0.0, 44.0, 44.0), // gap 12 from a2 (52+44=96 → 108)
    ];
    let meta = [
        NodeMeta::interactive_in_group(a1, 1),
        NodeMeta::interactive_in_group(a2, 1),
        NodeMeta::interactive_in_group(b1, 2),
    ];

    let report = check_metrics(&boxes, &meta);
    assert!(
        report.has_hard_fail(),
        "s_inter=12 < 2*s_intra=16 must hard-fail: {report:?}"
    );
    assert!(
        report
            .hard
            .iter()
            .any(|h| matches!(h, HardFail::GestaltRatio { .. })),
        "expected GestaltRatio hard fail, got {report:?}"
    );
}

#[test]
fn fixture_legal_spacing_passes_hard_and_soft() {
    let a = nid(1);
    let b = nid(2);
    let c = nid(3);
    // Group 1: 8px intra; Group 2: 16px from group 1 → ratio exactly 2.
    let boxes = [
        nb(a, 0.0, 0.0, 44.0, 44.0),
        nb(b, 52.0, 0.0, 44.0, 44.0),  // +8
        nb(c, 112.0, 0.0, 44.0, 44.0), // 52+44=96 → 112 = +16 inter
    ];
    let meta = [
        NodeMeta::interactive_in_group(a, 1),
        NodeMeta::interactive_in_group(b, 1),
        NodeMeta::interactive_in_group(c, 2),
    ];

    let report = check_metrics(&boxes, &meta);
    assert!(
        report.is_pass(),
        "legal 44px + 8 intra + 16 inter must pass: {report:?}"
    );
}

#[test]
fn gestalt_skipped_without_group_metadata() {
    let a = nid(1);
    let b = nid(2);
    // Tight inter-ish gap would fail Gestalt if grouped, but no group meta → skip.
    let boxes = [
        nb(a, 0.0, 0.0, 44.0, 44.0),
        nb(b, 52.0, 0.0, 44.0, 44.0), // 8px gap, ok for adjacent floor
    ];
    let meta = [NodeMeta::interactive(a), NodeMeta::interactive(b)];
    let report = check_metrics(&boxes, &meta);
    assert!(report.is_pass(), "ungrouped legal neighbors: {report:?}");
}

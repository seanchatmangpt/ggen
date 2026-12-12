//! Anti-vacuity: `LayoutCourt::compute` must refuse sibling overlap via
//! `assert_sibling_non_overlap` (`CourtError::Overlap`). Distinct from the
//! text-spacing Overlap path in `text_spacing.rs`.

use ggen_layout_court::{
    length, CourtError, Dimension, Display, FlexDirection, LayoutCourt, Position, Size, Style,
};

/// Two fixed-size flex siblings; the second is `position: relative` with a
/// negative left inset so their interiors intersect (edge-touch is legal).
fn overlapping_sibling_row() -> LayoutCourt {
    let mut court = LayoutCourt::new();
    let left = court
        .new_leaf(Style {
            size: Size {
                width: length(80.0),
                height: length(32.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("left leaf");

    let mut right_style = Style {
        position: Position::Relative,
        size: Size {
            width: length(80.0),
            height: length(32.0),
        },
        flex_grow: 0.0,
        flex_shrink: 0.0,
        ..Default::default()
    };
    right_style.inset.left = length(-40.0);

    let right = court.new_leaf(right_style).expect("right leaf");
    court
        .new_with_children(
            Style {
                display: Display::Flex,
                flex_direction: FlexDirection::Row,
                size: Size {
                    width: Dimension::percent(1.0),
                    height: length(32.0),
                },
                ..Default::default()
            },
            &[left, right],
        )
        .expect("root row");
    court
}

#[test]
fn compute_refuses_sibling_overlap() {
    let mut court = overlapping_sibling_row();
    let err = court
        .compute_viewports(&[320.0])
        .expect_err("overlapping siblings must fail LayoutCourt::compute");
    assert!(
        matches!(
            err,
            CourtError::Overlap {
                viewport: 320.0,
                ..
            }
        ),
        "expected CourtError::Overlap from assert_sibling_non_overlap, got {err:?}"
    );
}

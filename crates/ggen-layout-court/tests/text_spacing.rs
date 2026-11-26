//! Integration fixtures for the synthetic WCAG 1.4.12 text-spacing pass.

use ggen_layout_court::text_spacing::{
    check_text_spacing, check_text_spacing_alone, TextBoxSpec, TextMetrics,
};
use ggen_layout_court::{BBox, CourtError, NodeBox, NodeId};

fn nid(n: usize) -> NodeId {
    NodeId::from(n)
}

#[test]
fn spacious_column_survives_1412() {
    let metrics = TextMetrics {
        font_size: 16.0,
        line_count: 2,
        paragraph_count: 1,
        char_count: 24,
        word_count: 5,
    };
    let texts = [
        TextBoxSpec {
            id: nid(1),
            bbox: BBox {
                x: 16.0,
                y: 16.0,
                width: 200.0,
                height: 40.0,
            },
            metrics,
        },
        TextBoxSpec {
            id: nid(2),
            bbox: BBox {
                x: 16.0,
                y: 160.0,
                width: 200.0,
                height: 40.0,
            },
            metrics,
        },
    ];
    let chrome = [NodeBox {
        id: nid(0),
        bbox: BBox {
            x: 0.0,
            y: 0.0,
            width: 320.0,
            height: 12.0,
        },
    }];
    let spaced = check_text_spacing(320.0, &texts, &chrome).expect("roomy column must pass");
    assert_eq!(spaced.len(), 2);
    assert!(spaced[0].spaced.height >= 48.0); // 2 * 16 * 1.5
}

#[test]
fn dense_stack_fails_closed_after_line_height() {
    let metrics = TextMetrics {
        font_size: 18.0,
        line_count: 2,
        paragraph_count: 1,
        char_count: 8,
        word_count: 2,
    };
    // Original boxes touch but do not overlap; 1.5× line-height forces collision.
    let texts = [
        TextBoxSpec {
            id: nid(3),
            bbox: BBox {
                x: 0.0,
                y: 0.0,
                width: 160.0,
                height: 28.0,
            },
            metrics,
        },
        TextBoxSpec {
            id: nid(4),
            bbox: BBox {
                x: 0.0,
                y: 28.0,
                width: 160.0,
                height: 28.0,
            },
            metrics,
        },
    ];
    let err = check_text_spacing_alone(375.0, &texts).expect_err("dense stack must fail");
    assert!(matches!(err, CourtError::Overlap { .. }));
}

#[test]
fn letter_spacing_pushes_past_narrow_viewport() {
    let metrics = TextMetrics {
        font_size: 20.0,
        line_count: 1,
        paragraph_count: 1,
        char_count: 30,
        word_count: 6,
    };
    let texts = [TextBoxSpec {
        id: nid(5),
        bbox: BBox {
            x: 250.0,
            y: 8.0,
            width: 60.0,
            height: 24.0,
        },
        metrics,
    }];
    let err = check_text_spacing_alone(320.0, &texts).expect_err("must clip 320");
    assert!(matches!(
        err,
        CourtError::OutOfBounds {
            viewport: 320.0,
            ..
        }
    ));
}

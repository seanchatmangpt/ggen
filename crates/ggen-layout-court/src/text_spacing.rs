//! Synthetic WCAG 1.4.12 (Text Spacing) pass for layout-court boxes.
//!
//! Applies the criterion's spacing minima as bbox expansions, then
//! fail-closed re-checks stay-in-bounds and pairwise non-overlap.
//!
//! Approximations (CSS-px; `em` ≡ `font_size`):
//! - line-height ≥ **1.5×** font size per line
//! - paragraph spacing ≥ **2.0×** font size between paragraphs
//! - letter-spacing ≥ **0.12** em between characters
//! - word-spacing ≥ **0.16** em between words

use alloc::vec::Vec;

use crate::{BBox, CourtError, NodeBox, NodeId};

/// WCAG 1.4.12 line-height minimum (unitless × font size).
pub const LINE_HEIGHT_MULT: f32 = 1.5;

/// WCAG 1.4.12 paragraph-spacing minimum (× font size, between paragraphs).
pub const PARAGRAPH_SPACING_MULT: f32 = 2.0;

/// WCAG 1.4.12 letter-spacing minimum (em).
pub const LETTER_SPACING_EM: f32 = 0.12;

/// WCAG 1.4.12 word-spacing minimum (em).
pub const WORD_SPACING_EM: f32 = 0.16;

/// Authoring metrics needed to approximate spacing expansion.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct TextMetrics {
    /// Computed / declared font size in CSS px.
    pub font_size: f32,
    /// Number of lines in the text box (≥ 1 for real text).
    pub line_count: u32,
    /// Number of paragraphs (≥ 1). Extra spacing applied between them.
    pub paragraph_count: u32,
    /// Total character count (drives letter-spacing width growth).
    pub char_count: u32,
    /// Total word count (drives word-spacing width growth).
    pub word_count: u32,
}

/// One text box before spacing expansion.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct TextBoxSpec {
    pub id: NodeId,
    pub bbox: BBox,
    pub metrics: TextMetrics,
}

/// Text box after WCAG 1.4.12 spacing has been applied.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct SpacedTextBox {
    pub id: NodeId,
    pub original: BBox,
    pub spaced: BBox,
    pub metrics: TextMetrics,
}

/// Horizontal growth from letter- + word-spacing (CSS px).
#[inline]
pub fn spacing_width_delta(metrics: &TextMetrics) -> f32 {
    let fs = metrics.font_size;
    let letter_gaps = metrics.char_count.saturating_sub(1) as f32;
    let word_gaps = metrics.word_count.saturating_sub(1) as f32;
    letter_gaps * fs * LETTER_SPACING_EM + word_gaps * fs * WORD_SPACING_EM
}

/// Required content height under WCAG line-height + paragraph spacing.
#[inline]
pub fn spacing_required_height(metrics: &TextMetrics) -> f32 {
    let fs = metrics.font_size;
    let lines = metrics.line_count.max(1) as f32;
    let para_gaps = metrics.paragraph_count.saturating_sub(1) as f32;
    lines * fs * LINE_HEIGHT_MULT + para_gaps * fs * PARAGRAPH_SPACING_MULT
}

/// Expand a text bbox with WCAG 1.4.12 spacing approximations.
///
/// Top-left is preserved; width grows by letter/word deltas; height becomes
/// at least the WCAG-required content height (also never shrinks below the
/// original box).
#[inline]
pub fn apply_wcag_1412_spacing(bbox: BBox, metrics: &TextMetrics) -> BBox {
    let width = bbox.width + spacing_width_delta(metrics);
    let height = bbox.height.max(spacing_required_height(metrics));
    BBox {
        x: bbox.x,
        y: bbox.y,
        width,
        height,
    }
}

/// Apply spacing to every text box, then fail closed on clip or overlap.
///
/// - **Clip**: any spaced box leaves the viewport width strip
///   (`BBox::in_viewport_width`).
/// - **Overlap**: any pair of spaced text boxes intersects interiors, or a
///   spaced text box intersects an obstacle box.
///
/// `obstacles` are non-text absolute boxes (chrome, images, siblings) that
/// must remain clear after text expansion.
pub fn check_text_spacing(
    viewport_width: f32, texts: &[TextBoxSpec], obstacles: &[NodeBox],
) -> Result<Vec<SpacedTextBox>, CourtError> {
    let spaced: Vec<SpacedTextBox> = texts
        .iter()
        .map(|t| SpacedTextBox {
            id: t.id,
            original: t.bbox,
            spaced: apply_wcag_1412_spacing(t.bbox, &t.metrics),
            metrics: t.metrics,
        })
        .collect();

    for s in &spaced {
        if !s.spaced.in_viewport_width(viewport_width) {
            return Err(CourtError::OutOfBounds {
                viewport: viewport_width,
                node: s.id,
                bbox: s.spaced,
            });
        }
    }

    for i in 0..spaced.len() {
        for j in (i + 1)..spaced.len() {
            let a = &spaced[i];
            let b = &spaced[j];
            if a.spaced.overlaps(b.spaced) {
                return Err(CourtError::Overlap {
                    viewport: viewport_width,
                    a: a.id,
                    b: b.id,
                    a_bbox: a.spaced,
                    b_bbox: b.spaced,
                });
            }
        }
    }

    for s in &spaced {
        for obs in obstacles {
            if s.id == obs.id {
                continue;
            }
            if s.spaced.overlaps(obs.bbox) {
                return Err(CourtError::Overlap {
                    viewport: viewport_width,
                    a: s.id,
                    b: obs.id,
                    a_bbox: s.spaced,
                    b_bbox: obs.bbox,
                });
            }
        }
    }

    Ok(spaced)
}

/// Convenience: spacing pass with no non-text obstacles.
#[inline]
pub fn check_text_spacing_alone(
    viewport_width: f32, texts: &[TextBoxSpec],
) -> Result<Vec<SpacedTextBox>, CourtError> {
    check_text_spacing(viewport_width, texts, &[])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn node(n: usize) -> NodeId {
        NodeId::from(n)
    }

    fn metrics_single_line() -> TextMetrics {
        TextMetrics {
            font_size: 16.0,
            line_count: 1,
            paragraph_count: 1,
            char_count: 10,
            word_count: 2,
        }
    }

    #[test]
    fn width_delta_matches_wcag_ems() {
        let m = TextMetrics {
            font_size: 10.0,
            line_count: 1,
            paragraph_count: 1,
            char_count: 5, // 4 letter gaps
            word_count: 3, // 2 word gaps
        };
        // 4 * 10 * 0.12 + 2 * 10 * 0.16 = 4.8 + 3.2 = 8.0 (exact in ℝ).
        // f32 yields ~7.9999995 (|Δ| ≈ 4.8e-7) because 0.12/0.16 are not
        // dyadic; f32::EPSILON (~1.2e-7) is too tight for that product.
        assert!((spacing_width_delta(&m) - 8.0).abs() < 1e-5);
    }

    #[test]
    fn required_height_line_and_paragraph() {
        let m = TextMetrics {
            font_size: 20.0,
            line_count: 3,
            paragraph_count: 2,
            char_count: 1,
            word_count: 1,
        };
        // 3 * 20 * 1.5 + 1 * 20 * 2.0 = 90 + 40 = 130
        assert!((spacing_required_height(&m) - 130.0).abs() < f32::EPSILON);
    }

    #[test]
    fn apply_preserves_origin_and_grows() {
        let bbox = BBox {
            x: 8.0,
            y: 12.0,
            width: 100.0,
            height: 20.0,
        };
        let m = metrics_single_line();
        let spaced = apply_wcag_1412_spacing(bbox, &m);
        assert_eq!(spaced.x, 8.0);
        assert_eq!(spaced.y, 12.0);
        assert!(spaced.width > bbox.width);
        assert!(spaced.height >= spacing_required_height(&m));
    }

    #[test]
    fn pass_when_roomy_single_text() {
        let m = metrics_single_line();
        let texts = [TextBoxSpec {
            id: node(1),
            bbox: BBox {
                x: 0.0,
                y: 0.0,
                width: 80.0,
                height: 20.0,
            },
            metrics: m,
        }];
        let out = check_text_spacing_alone(320.0, &texts).expect("must pass");
        assert_eq!(out.len(), 1);
        assert!(out[0].spaced.width > out[0].original.width);
    }

    #[test]
    fn fail_closed_on_viewport_clip() {
        let m = TextMetrics {
            font_size: 16.0,
            line_count: 1,
            paragraph_count: 1,
            char_count: 40,
            word_count: 8,
        };
        // Near the right edge: letter/word growth pushes past 320.
        let texts = [TextBoxSpec {
            id: node(2),
            bbox: BBox {
                x: 280.0,
                y: 0.0,
                width: 40.0,
                height: 20.0,
            },
            metrics: m,
        }];
        let err = check_text_spacing_alone(320.0, &texts).expect_err("must clip");
        assert!(matches!(
            err,
            CourtError::OutOfBounds {
                viewport: 320.0,
                ..
            }
        ));
    }

    #[test]
    fn fail_closed_on_text_overlap_after_spacing() {
        let m = TextMetrics {
            font_size: 16.0,
            line_count: 2,
            paragraph_count: 1,
            char_count: 20,
            word_count: 4,
        };
        // Stacked with 24px gap; spacing height (2*16*1.5=48) expands into the next.
        let texts = [
            TextBoxSpec {
                id: node(10),
                bbox: BBox {
                    x: 0.0,
                    y: 0.0,
                    width: 100.0,
                    height: 24.0,
                },
                metrics: m,
            },
            TextBoxSpec {
                id: node(11),
                bbox: BBox {
                    x: 0.0,
                    y: 24.0,
                    width: 100.0,
                    height: 24.0,
                },
                metrics: m,
            },
        ];
        let err = check_text_spacing_alone(375.0, &texts).expect_err("must overlap");
        assert!(matches!(err, CourtError::Overlap { .. }));
    }

    #[test]
    fn fail_closed_on_obstacle_collision() {
        let m = TextMetrics {
            font_size: 16.0,
            line_count: 3,
            paragraph_count: 1,
            char_count: 5,
            word_count: 1,
        };
        let texts = [TextBoxSpec {
            id: node(20),
            bbox: BBox {
                x: 0.0,
                y: 0.0,
                width: 50.0,
                height: 30.0,
            },
            metrics: m,
        }];
        // Obstacle sits just below original text; spaced height (3*16*1.5=72) hits it.
        let obstacles = [NodeBox {
            id: node(99),
            bbox: BBox {
                x: 0.0,
                y: 40.0,
                width: 50.0,
                height: 20.0,
            },
        }];
        let err = check_text_spacing(393.0, &texts, &obstacles).expect_err("must hit obstacle");
        assert!(matches!(err, CourtError::Overlap { .. }));
    }

    #[test]
    fn two_roomy_paragraphs_pass() {
        let m = TextMetrics {
            font_size: 14.0,
            line_count: 2,
            paragraph_count: 2,
            char_count: 12,
            word_count: 3,
        };
        let texts = [
            TextBoxSpec {
                id: node(30),
                bbox: BBox {
                    x: 0.0,
                    y: 0.0,
                    width: 120.0,
                    height: 40.0,
                },
                metrics: m,
            },
            TextBoxSpec {
                id: node(31),
                bbox: BBox {
                    x: 0.0,
                    y: 200.0,
                    width: 120.0,
                    height: 40.0,
                },
                metrics: m,
            },
        ];
        let out = check_text_spacing_alone(320.0, &texts).expect("ample vertical gap");
        assert_eq!(out.len(), 2);
        // Required height: 2*14*1.5 + 1*14*2.0 = 42 + 28 = 70
        assert!((out[0].spaced.height - 70.0).abs() < 0.01);
    }

    #[test]
    fn empty_input_ok() {
        let out = check_text_spacing_alone(320.0, &[]).unwrap();
        assert!(out.is_empty());
    }
}

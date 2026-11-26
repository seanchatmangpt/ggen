//! Integration fixture: a small Flex row that must clear every AOT viewport.

use ggen_layout_court::{
    length, Dimension, Display, FlexDirection, LayoutCourt, Size, Style, VIEWPORTS,
};

fn fixture_tree() -> LayoutCourt {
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
    let right = court
        .new_leaf(Style {
            size: Size {
                width: length(80.0),
                height: length(32.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("right leaf");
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
fn fixture_clears_all_canonical_viewports() {
    let mut court = fixture_tree();
    let results = court.compute().expect("fixture must pass the court");
    assert_eq!(results.len(), VIEWPORTS.len());
    for result in &results {
        assert!(VIEWPORTS.contains(&result.viewport_width));
        // root + two leaves
        assert_eq!(result.boxes.len(), 3);
        for nb in &result.boxes {
            assert!(nb.bbox.in_viewport_width(result.viewport_width));
        }
    }
}

//! OI-14 AOT viewport sweep CLI.
//!
//! Sweeps canonical [`ggen_layout_court::VIEWPORTS`] and exits non-zero when
//! any box overflows (or siblings overlap). Default fixture is the overflow
//! case so the open-item falsifier ("overflow viewport sweep exits 0") stays
//! closed only while this binary fails closed.

use ggen_layout_court::{
    length, Dimension, Display, FlexDirection, LayoutCourt, Size, Style, VIEWPORTS,
};
use std::env;
use std::process::ExitCode;

fn main() -> ExitCode {
    let fixture = env::args().nth(1).unwrap_or_else(|| "overflow".into());
    let mut court = match fixture.as_str() {
        "overflow" => overflow_fixture(),
        "pass" => pass_fixture(),
        other => {
            eprintln!("usage: overflow_viewport_sweep [overflow|pass] (got {other:?})");
            return ExitCode::FAILURE;
        }
    };

    match court.compute() {
        Ok(results) => {
            assert_eq!(results.len(), VIEWPORTS.len());
            eprintln!(
                "ok: {} viewport(s) cleared ({:?})",
                results.len(),
                VIEWPORTS
            );
            ExitCode::SUCCESS
        }
        Err(err) => {
            eprintln!("fail: {err}");
            ExitCode::FAILURE
        }
    }
}

/// Fixed 400px tree — overflows the 320px canonical viewport.
fn overflow_fixture() -> LayoutCourt {
    let mut court = LayoutCourt::new();
    let fat = court
        .new_leaf(Style {
            size: Size {
                width: length(400.0),
                height: length(20.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("overflow leaf");
    court
        .new_with_children(
            Style {
                display: Display::Flex,
                flex_direction: FlexDirection::Row,
                size: Size {
                    width: length(400.0),
                    height: length(20.0),
                },
                ..Default::default()
            },
            &[fat],
        )
        .expect("overflow root");
    court
}

/// Narrow flex row that clears every canonical viewport.
fn pass_fixture() -> LayoutCourt {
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
        .expect("pass root");
    court
}

//! Primary layout-court CLI — full AOT court on a subject fixture.
//!
//! Runs overflow + sibling non-overlap + [`check_metrics`] + WCAG text spacing
//! via [`LayoutCourt::compute_with`] (public API; no duplicated checks).
//! Fail-closed: any [`CourtError`] → non-zero exit.
//!
//! The overflow-only sweeper remains available as
//! `overflow_viewport_sweep` (also: subcommand of this binary).

use ggen_layout_court::{
    length, CourtOptions, Dimension, Display, FlexDirection, LayoutCourt, NodeMeta, Size, Style,
    TextMetrics, TextNodeInput, VIEWPORTS,
};
use std::env;
use std::process::ExitCode;

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();
    if args.iter().any(|a| a == "-h" || a == "--help") {
        print_help();
        return ExitCode::SUCCESS;
    }

    // Subcommand: keep overflow-only sweeper reachable from the primary bin.
    if args.first().map(String::as_str) == Some("overflow-viewport-sweep")
        || args.first().map(String::as_str) == Some("overflow_viewport_sweep")
    {
        return run_overflow_sweep(args.get(1).map(String::as_str));
    }

    let mut hard_fail_undersize = false;
    let mut fixture = "product";
    let mut saw_positional = false;
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--hard-undersize" => {
                hard_fail_undersize = true;
                i += 1;
            }
            "--fixture" => {
                let name = match args.get(i + 1) {
                    Some(n) => n.as_str(),
                    None => {
                        eprintln!("error: --fixture requires a name");
                        print_help();
                        return ExitCode::FAILURE;
                    }
                };
                fixture = name;
                saw_positional = true;
                i += 2;
            }
            other if other.starts_with('-') => {
                eprintln!("error: unknown flag {other:?}");
                print_help();
                return ExitCode::FAILURE;
            }
            other => {
                if saw_positional {
                    eprintln!("error: unexpected args {:?}", &args[i..]);
                    print_help();
                    return ExitCode::FAILURE;
                }
                fixture = other;
                saw_positional = true;
                i += 1;
            }
        }
    }

    let subject = match Subject::build(fixture) {
        Ok(s) => s,
        Err(msg) => {
            eprintln!("error: {msg}");
            print_help();
            return ExitCode::FAILURE;
        }
    };

    let opts = CourtOptions {
        meta: &subject.meta,
        text_metrics: &subject.text_metrics,
        hard_fail_undersize,
    };

    let mut court = subject.court;
    match court.compute_with(opts) {
        Ok(results) => {
            assert_eq!(results.len(), VIEWPORTS.len());
            let soft: usize = results.iter().map(|r| r.metric_report.soft.len()).sum();
            let hard: usize = results.iter().map(|r| r.metric_report.hard.len()).sum();
            let spaced: usize = results.iter().map(|r| r.spaced_text.len()).sum();
            eprintln!(
                "ok: fixture={fixture} viewports={} soft_flags={soft} hard_fails={hard} spaced_text_boxes={spaced} hard_undersize={hard_fail_undersize}",
                results.len()
            );
            for r in &results {
                eprintln!(
                    "  vw={}: boxes={} soft={} hard={} spaced={}",
                    r.viewport_width,
                    r.boxes.len(),
                    r.metric_report.soft.len(),
                    r.metric_report.hard.len(),
                    r.spaced_text.len()
                );
            }
            ExitCode::SUCCESS
        }
        Err(err) => {
            eprintln!("fail: fixture={fixture}: {err}");
            ExitCode::FAILURE
        }
    }
}

fn print_help() {
    eprintln!(
        "\
ggen-layout-court — full AOT layout court (overflow + metrics + text_spacing)

USAGE:
  ggen-layout-court [OPTIONS] [FIXTURE]
  ggen-layout-court overflow-viewport-sweep [overflow|pass]

FIXTURES:
  product       Product UI: interactive targets + text (default; full court)
  pass          Narrow flex row (overflow path only; empty meta/text)
  overflow      400px tree — overflows canonical 320 viewport
  metrics-gap   Interactive pair with <8px gap → MetricHardFail
  text-clip     Text near right edge — WCAG 1.4.12 spacing clips
  undersize     Tiny interactive target (soft unless --hard-undersize)

OPTIONS:
  --fixture <NAME>     Subject fixture (same names as above)
  --hard-undersize     Refuse SoftFail::UndersizedTarget (touch < 44px)
  -h, --help           Show this help

EXIT:
  0  court cleared every viewport
  1  court refused (overflow / overlap / metrics / text spacing) or bad args

Also:
  cargo run -p ggen-layout-court --bin overflow_viewport_sweep -- [overflow|pass]
  cargo run -p ggen-layout-court --bin layout_court -- <subject.json>
"
    );
}

struct Subject {
    court: LayoutCourt,
    meta: Vec<NodeMeta>,
    text_metrics: Vec<TextNodeInput>,
}

impl Subject {
    fn build(name: &str) -> Result<Self, String> {
        match name {
            "product" => Ok(product_fixture()),
            "pass" => Ok(pass_fixture()),
            "overflow" => Ok(overflow_fixture()),
            "metrics-gap" => Ok(metrics_gap_fixture()),
            "text-clip" => Ok(text_clip_fixture()),
            "undersize" => Ok(undersize_fixture()),
            other => Err(format!(
                "unknown fixture {other:?} (try product|pass|overflow|metrics-gap|text-clip|undersize)"
            )),
        }
    }
}

/// Product-ish column: two 44×44 controls (≥8px gap) + roomy text with WCAG metrics.
fn product_fixture() -> Subject {
    let mut court = LayoutCourt::new();
    let btn_a = court
        .new_leaf(Style {
            size: Size {
                width: length(44.0),
                height: length(44.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("btn_a");
    let btn_b = court
        .new_leaf(Style {
            size: Size {
                width: length(44.0),
                height: length(44.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("btn_b");
    let controls = court
        .new_with_children(
            Style {
                display: Display::Flex,
                flex_direction: FlexDirection::Row,
                gap: Size {
                    width: length(12.0),
                    height: length(0.0),
                },
                size: Size {
                    width: Dimension::percent(1.0),
                    height: length(44.0),
                },
                ..Default::default()
            },
            &[btn_a, btn_b],
        )
        .expect("controls row");
    let text = court
        .new_leaf(Style {
            size: Size {
                width: length(200.0),
                height: length(24.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("text");
    court
        .new_with_children(
            Style {
                display: Display::Flex,
                flex_direction: FlexDirection::Column,
                gap: Size {
                    width: length(0.0),
                    height: length(16.0),
                },
                size: Size {
                    width: Dimension::percent(1.0),
                    height: length(84.0),
                },
                ..Default::default()
            },
            &[controls, text],
        )
        .expect("product root");

    Subject {
        court,
        meta: vec![NodeMeta::interactive(btn_a), NodeMeta::interactive(btn_b)],
        text_metrics: vec![TextNodeInput {
            id: text,
            metrics: TextMetrics {
                font_size: 16.0,
                line_count: 1,
                paragraph_count: 1,
                char_count: 12,
                word_count: 3,
            },
        }],
    }
}

fn pass_fixture() -> Subject {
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
        .expect("left");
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
        .expect("right");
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
    Subject {
        court,
        meta: vec![],
        text_metrics: vec![],
    }
}

fn overflow_fixture() -> Subject {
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
        .expect("fat");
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
    Subject {
        court,
        meta: vec![],
        text_metrics: vec![],
    }
}

fn metrics_gap_fixture() -> Subject {
    let mut court = LayoutCourt::new();
    let a = court
        .new_leaf(Style {
            size: Size {
                width: length(44.0),
                height: length(44.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("a");
    let b = court
        .new_leaf(Style {
            size: Size {
                width: length(44.0),
                height: length(44.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("b");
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
        .expect("gap root");
    Subject {
        court,
        meta: vec![NodeMeta::interactive(a), NodeMeta::interactive(b)],
        text_metrics: vec![],
    }
}

fn text_clip_fixture() -> Subject {
    let mut court = LayoutCourt::new();
    let text = court
        .new_leaf(Style {
            size: Size {
                width: length(40.0),
                height: length(20.0),
            },
            margin: taffy::prelude::Rect {
                left: length(280.0),
                right: length(0.0),
                top: length(0.0),
                bottom: length(0.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("text");
    court
        .new_with_children(
            Style {
                display: Display::Flex,
                size: Size {
                    width: length(320.0),
                    height: length(20.0),
                },
                ..Default::default()
            },
            &[text],
        )
        .expect("text-clip root");
    Subject {
        court,
        meta: vec![],
        text_metrics: vec![TextNodeInput {
            id: text,
            metrics: TextMetrics {
                font_size: 16.0,
                line_count: 1,
                paragraph_count: 1,
                char_count: 40,
                word_count: 8,
            },
        }],
    }
}

fn undersize_fixture() -> Subject {
    let mut court = LayoutCourt::new();
    let btn = court
        .new_leaf(Style {
            size: Size {
                width: length(18.0),
                height: length(18.0),
            },
            flex_grow: 0.0,
            flex_shrink: 0.0,
            ..Default::default()
        })
        .expect("btn");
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
        .expect("undersize root");
    Subject {
        court,
        meta: vec![NodeMeta::interactive(btn)],
        text_metrics: vec![],
    }
}

fn run_overflow_sweep(fixture: Option<&str>) -> ExitCode {
    let name = fixture.unwrap_or("overflow");
    let subject = match name {
        "overflow" => overflow_fixture(),
        "pass" => pass_fixture(),
        other => {
            eprintln!(
                "usage: ggen-layout-court overflow-viewport-sweep [overflow|pass] (got {other:?})"
            );
            return ExitCode::FAILURE;
        }
    };
    // Overflow sweeper: empty CourtOptions (bbox/overflow/overlap only).
    let mut court = subject.court;
    match court.compute() {
        Ok(results) => {
            eprintln!(
                "ok: overflow_viewport_sweep fixture={name} {} viewport(s) cleared ({:?})",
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

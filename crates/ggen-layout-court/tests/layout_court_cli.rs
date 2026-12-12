//! Smoke / contract tests for the production `layout_court` CLI subject.

use std::path::PathBuf;
use std::process::Command;

fn bin() -> &'static str {
    env!("CARGO_BIN_EXE_layout_court")
}

fn fixture(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures")
        .join(name)
}

/// Spawn without inheriting a ambient `UI_LAYOUT_VIEWPORTS` from the parent.
fn cmd() -> Command {
    let mut c = Command::new(bin());
    c.env_remove("UI_LAYOUT_VIEWPORTS");
    c
}

#[test]
fn help_exits_zero() {
    let out = cmd()
        .arg("--help")
        .output()
        .expect("spawn layout_court --help");
    assert!(
        out.status.success(),
        "--help must exit 0; got {:?}\nstderr={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("layout_court")
            && stdout.contains("EXIT CODES")
            && stdout.contains("--viewports"),
        "help text missing: {stdout}"
    );
}

#[test]
fn missing_subject_exits_two() {
    let out = cmd().output().expect("spawn layout_court (no args)");
    assert_eq!(
        out.status.code(),
        Some(2),
        "missing subject → exit 2; stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("subject_missing_or_unreadable") || stderr.contains("\"exit\":2"),
        "structured exit-2 payload missing: {stderr}"
    );
}

#[test]
fn unreadable_subject_exits_two() {
    let out = cmd()
        .arg("/no/such/layout_court_subject.json")
        .output()
        .expect("spawn layout_court missing path");
    assert_eq!(out.status.code(), Some(2));
}

#[test]
fn pass_fixture_exits_zero() {
    let out = cmd()
        .arg(fixture("pass_row.json"))
        .output()
        .expect("spawn layout_court pass");
    assert!(
        out.status.success(),
        "pass fixture must exit 0; got {:?}\nstderr={}\nstdout={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr),
        String::from_utf8_lossy(&out.stdout)
    );
}

#[test]
fn overflow_fixture_exits_one_with_structured_refuse() {
    let out = cmd()
        .arg(fixture("overflow_fat.json"))
        .output()
        .expect("spawn layout_court overflow");
    assert_eq!(
        out.status.code(),
        Some(1),
        "overflow must refuse exit 1; stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("\"exit\":1") && stderr.contains("overflow"),
        "structured refuse missing: {stderr}"
    );
}

/// Adapter `withViewportArgv` appends `--viewports <csv>` after the subject path.
#[test]
fn argv_viewports_overrides_fixture_sweep() {
    let out = cmd()
        .arg(fixture("pass_row.json"))
        .args(["--viewports", "320,375"])
        .output()
        .expect("spawn layout_court --viewports");
    assert!(
        out.status.success(),
        "argv viewports must pass; got {:?}\nstderr={}\nstdout={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr),
        String::from_utf8_lossy(&out.stdout)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("\"viewport_source\":\"argv\"")
            && stdout.contains("\"viewports\":2")
            && stdout.contains("320")
            && stdout.contains("375"),
        "argv → sweep receipt missing: {stdout}"
    );
}

/// Adapter `viewportEnv` sets `UI_LAYOUT_VIEWPORTS` when argv is not observable.
#[test]
fn env_viewports_overrides_fixture_sweep() {
    let out = cmd()
        .env("UI_LAYOUT_VIEWPORTS", "393,600,840")
        .arg(fixture("pass_row.json"))
        .output()
        .expect("spawn layout_court with UI_LAYOUT_VIEWPORTS");
    assert!(
        out.status.success(),
        "env viewports must pass; got {:?}\nstderr={}\nstdout={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr),
        String::from_utf8_lossy(&out.stdout)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("\"viewport_source\":\"env\"") && stdout.contains("\"viewports\":3"),
        "env → sweep receipt missing: {stdout}"
    );
}

#[test]
fn argv_viewports_beats_env() {
    let out = cmd()
        .env("UI_LAYOUT_VIEWPORTS", "393,600,840")
        .arg(fixture("pass_row.json"))
        .args(["--viewports", "320"])
        .output()
        .expect("spawn layout_court argv vs env");
    assert!(
        out.status.success(),
        "stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("\"viewport_source\":\"argv\"") && stdout.contains("\"viewports\":1"),
        "argv must beat env: {stdout}"
    );
}

#[test]
fn empty_viewports_csv_fails_closed() {
    let out = cmd()
        .arg(fixture("pass_row.json"))
        .args(["--viewports", ""])
        .output()
        .expect("spawn layout_court empty --viewports");
    assert_eq!(
        out.status.code(),
        Some(2),
        "empty CSV must fail closed exit 2; stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("fail closed") || stderr.contains("empty"),
        "fail-closed detail missing: {stderr}"
    );
}

#[test]
fn invalid_viewports_csv_fails_closed() {
    let out = cmd()
        .arg(fixture("pass_row.json"))
        .args(["--viewports", "320,abc"])
        .output()
        .expect("spawn layout_court invalid --viewports");
    assert_eq!(out.status.code(), Some(2));
}

#[test]
fn empty_env_viewports_fails_closed() {
    let out = cmd()
        .env("UI_LAYOUT_VIEWPORTS", "")
        .arg(fixture("pass_row.json"))
        .output()
        .expect("spawn layout_court empty env");
    assert_eq!(
        out.status.code(),
        Some(2),
        "empty env must fail closed; stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
}

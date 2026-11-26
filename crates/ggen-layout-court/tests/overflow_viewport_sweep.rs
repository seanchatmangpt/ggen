//! OI-14 falsifier proof: overflow viewport sweep MUST exit non-zero;
//! the legal pass fixture MUST exit zero.

use std::process::Command;

fn bin() -> &'static str {
    env!("CARGO_BIN_EXE_overflow_viewport_sweep")
}

#[test]
fn overflow_fixture_exits_nonzero() {
    let out = Command::new(bin())
        .arg("overflow")
        .output()
        .expect("spawn overflow_viewport_sweep overflow");
    assert!(
        !out.status.success(),
        "OI-14 falsifier: overflow sweep must non-zero exit; got {:?}\nstderr={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_ne!(out.status.code(), Some(0));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("overflow") || stderr.contains("fail:"),
        "stderr should name the overflow failure: {stderr}"
    );
}

#[test]
fn pass_fixture_exits_zero() {
    let out = Command::new(bin())
        .arg("pass")
        .output()
        .expect("spawn overflow_viewport_sweep pass");
    assert!(
        out.status.success(),
        "pass fixture must exit 0; got {:?}\nstderr={}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(out.status.code(), Some(0));
}

#[test]
fn default_arg_is_overflow_and_fails_closed() {
    let out = Command::new(bin())
        .output()
        .expect("spawn overflow_viewport_sweep (default)");
    assert!(
        !out.status.success(),
        "default fixture is overflow → must non-zero exit; got {:?}",
        out.status.code()
    );
}

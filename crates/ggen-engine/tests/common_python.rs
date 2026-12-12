//! Shared python3 availability probe for e2e tests that spawn `python3`.
//!
//! Included by sibling tests via `#[path = "common_python.rs"] mod common_python;`.
//! Cargo also builds this file as a (test-less) integration target, hence the
//! `dead_code` allowance.

#![allow(dead_code, clippy::panic)]

use std::process::{Command, Stdio};

/// True when `python3 --version` spawns and exits 0.
pub(crate) fn python3_available() -> bool {
    Command::new("python3")
        .arg("--version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}

/// Probe `python3`. Returns true when present. When absent: panics with a
/// typed message if `GGEN_REQUIRE_PYTHON3=1`, otherwise prints
/// `LOUD_SKIP[3]: python3 not on PATH` to stderr and returns false.
pub(crate) fn require_python3() -> bool {
    if python3_available() {
        return true;
    }
    assert!(
        !std::env::var("GGEN_REQUIRE_PYTHON3").is_ok_and(|v| v == "1"),
        "BLOCKED:PYTHON3_ABSENT: python3 not on PATH and GGEN_REQUIRE_PYTHON3=1"
    );
    eprintln!("LOUD_SKIP[3]: python3 not on PATH");
    false
}

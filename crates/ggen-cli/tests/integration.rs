#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::needless_raw_string_hashes,
    clippy::duration_suboptimal_units,
    clippy::branches_sharing_code,
    clippy::used_underscore_binding,
    clippy::single_char_pattern,
    clippy::ignore_without_reason,
    clippy::cloned_ref_to_slice_refs,
    clippy::doc_overindented_list_items,
    clippy::match_wildcard_for_single_variants,
    clippy::ignored_unit_patterns,
    clippy::needless_collect,
    clippy::unnecessary_map_or,
    clippy::manual_flatten,
    clippy::manual_strip,
    clippy::future_not_send,
    clippy::unnested_or_patterns,
    clippy::no_effect_underscore_binding,
    clippy::literal_string_with_formatting_args
)]
#![allow(clippy::all)]

//! Integration Tests - CLI → Domain → Core Integration
//!
//! Tests the complete integration flow across architectural layers:
//! - CLI commands parsing and validation
//! - Domain layer business logic execution
//! - Core functionality integration
//! - Error propagation through layers
//! - JSON output formatting
//!
//! 80/20 Focus: Critical paths that validate the architecture

use assert_cmd::Command;
use chicago_tdd_tools::test;
use predicates::prelude::*;

/// Resolve the real `ggen` binary the same way `cli_boundary.rs::ggen_bin`
/// does: `CARGO_BIN_EXE_ggen` (set by `cargo test -p ggen-cli-lib`, never by
/// `-p ggen-engine`/`-p ggen-cli` — the root package is `autobins = false`),
/// then the workspace `target/{debug,release}/ggen`, then `PATH`. Panics
/// (loudly) if no candidate resolves, so failure happens at binary
/// resolution, not at first spawn.
fn ggen_bin() -> std::path::PathBuf {
    if let Ok(path) = std::env::var("CARGO_BIN_EXE_ggen") {
        let p = std::path::PathBuf::from(path);
        if p.exists() {
            return p;
        }
    }

    let target_root = std::env::var_os("CARGO_TARGET_DIR")
        .map(std::path::PathBuf::from)
        .or_else(|| {
            let manifest_dir =
                std::env::var_os("CARGO_MANIFEST_DIR").map(std::path::PathBuf::from)?;
            let mut dir: &std::path::Path = manifest_dir.as_path();
            loop {
                if dir.join("Cargo.lock").exists() {
                    return Some(dir.join("target"));
                }
                match dir.parent() {
                    Some(p) => dir = p,
                    None => return None,
                }
            }
        });

    if let Some(target) = target_root {
        for profile in &["debug", "release"] {
            let candidate = target.join(profile).join("ggen");
            if candidate.is_file() {
                return candidate;
            }
            let candidate_exe = target.join(profile).join("ggen.exe");
            if candidate_exe.is_file() {
                return candidate_exe;
            }
        }
    }

    panic!(
        "could not resolve the `ggen` binary: CARGO_BIN_EXE_ggen unset and no \
         target/debug/ggen found; build it with `cargo build -p ggen-cli-lib --bin ggen`"
    );
}

// ============================================================================
// Error Propagation Tests
// ============================================================================

test!(test_error_propagation_invalid_command, {
    // Arrange & Act & Assert
    let mut cmd = Command::new(ggen_bin());
    cmd.args(["invalid-command"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("error").or(predicate::str::contains("unrecognized")));
});

// ============================================================================
// Help and Documentation Tests
// ============================================================================

test!(test_help_command, {
    // Arrange & Act & Assert
    Command::new(ggen_bin())
        .args(["--help"])
        .assert()
        .success()
        .stdout(predicate::str::contains("sync"));
});

test!(test_version_command, {
    // Arrange & Act & Assert
    Command::new(ggen_bin())
        .args(["--version"])
        .assert()
        .success()
        .stdout(predicate::str::contains(env!("CARGO_PKG_VERSION")));
});

test!(test_subcommand_help, {
    // Arrange & Act & Assert
    for subcommand in &["sync", "init", "doctor", "graph", "policy"] {
        Command::new(ggen_bin())
            .args([*subcommand, "--help"])
            .assert()
            .success()
            .stdout(predicate::str::contains("Usage").or(predicate::str::contains("Commands")));
    }
});

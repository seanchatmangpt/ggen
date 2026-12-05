#![allow(
    dead_code,
    unused_imports,
    unused_variables,
    deprecated,
    clippy::all,
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    unused_mut
)]

//! Chicago TDD tests for improved pack installation UX and performance
//!
//! Tests focus on real system behavior with actual collaborators, not mocked behavior.

use std::fs;
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};
use tempfile::TempDir;

#[test]
fn test_packs_install_error_handling_improvements() {
    // Test: Error messages should be more helpful and actionable
    // This verifies that error handling provides better user guidance

    // Test with invalid pack ID
    let output = Command::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["pack", "add", ""])
        .output()
        .expect("Failed to execute pack install command");

    // Should fail with helpful error message
    assert!(!output.status.success(), "Should fail for empty pack ID");

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("Pack name must not be empty"),
        "Should show helpful error message"
    );
    assert!(!stderr.contains("thread panicked"), "Should not panic");

    println!("✅ Error handling test passed");
    println!("Error message: {}", stderr);
}

#[test]
fn test_packs_install_error_recovery_suggestions() {
    // Test: Errors should provide actionable recovery suggestions
    // This verifies that error messages help users understand what to do next

    // Test with invalid pack ID (should show helpful error)
    let output = Command::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["pack", "add", "invalid-pack-!!!"])
        .output()
        .expect("Failed to execute error recovery test command");

    assert!(!output.status.success(), "Should fail for invalid pack ID");

    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should provide actionable error messages
    assert!(
        stderr.contains("Pack name must not be empty")
            || stderr.contains("not found")
            || stderr.contains("invalid characters"),
        "Should show clear error message"
    );
    assert!(!stderr.contains("thread panicked"), "Should not panic");

    println!("✅ Error recovery suggestions test passed");
    println!("Error message: {}", stderr);
}

#[test]
fn test_packs_install_memory_efficiency() {
    // Test: Real `pack add` completes within a bounded time without excessive memory or crashes.
    let home_dir = TempDir::new().unwrap();
    let project_dir = TempDir::new().unwrap();
    let registry_dir = TempDir::new().unwrap();

    fs::create_dir_all(project_dir.path().join(".ggen")).unwrap();
    let cache_dir = home_dir.path().join(".ggen").join("packs");
    fs::create_dir_all(&cache_dir).unwrap();
    fs::write(
        registry_dir.path().join("startup-essentials.toml"),
        r#"[pack]
id = "startup-essentials"
name = "Startup Essentials"
version = "1.0.0"
description = "Essential packages for early-stage startups: CLI tools, web APIs, database migrations, authentication, and observability"
category = "startup"
author = "ggen-team"
repository = "https://github.com/seanchatmangpt/ggen"
license = "MIT"
production_ready = true

packages = [
    "agent-cli-copilot",
    "rest-api-template",
    "cli-application-template",
]
"#,
    )
    .unwrap();

    let start = Instant::now();
    let child = Command::new(env!("CARGO_BIN_EXE_ggen"))
        .args(["pack", "add", "startup-essentials"])
        .current_dir(project_dir.path())
        .env("HOME", home_dir.path())
        .env("GGEN_PACKS_DIR", registry_dir.path())
        .env("GGEN_PACK_CACHE_DIR", &cache_dir)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("Failed to spawn command");

    let output = child
        .wait_with_output()
        .expect("Failed to wait for command");
    let elapsed = start.elapsed();

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.code().unwrap_or(1) != 137,
        "Command should not be killed for excessive memory"
    );
    assert!(!stderr.contains("killed"), "Command should not be killed");
    assert!(
        !stderr.contains("thread panicked"),
        "Command should not panic: {stderr}"
    );
    assert!(
        elapsed < Duration::from_secs(30),
        "Real `pack add` should complete within 30s, took {elapsed:?}"
    );
    assert!(
        output.status.success(),
        "Real `pack add startup-essentials` should succeed hermetically; stderr: {stderr}"
    );
    assert!(
        cache_dir.join("startup-essentials").exists(),
        "Installed pack directory must exist in hermetic cache dir"
    );
    assert!(
        project_dir.path().join(".ggen").join("packs.lock").exists(),
        "Lockfile .ggen/packs.lock must be created in project dir"
    );
}

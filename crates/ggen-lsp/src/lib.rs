#![allow(
    clippy::expect_used,
    clippy::unwrap_used,
    clippy::panic,
    clippy::match_wildcard_for_single_variants,
    clippy::unused_async_trait_impl,
    clippy::for_kv_map,
    clippy::too_long_first_doc_paragraph
)]
// stdout is the LSP frame channel; a print!/println! here interleaves ahead of
// the Content-Length header and corrupts framing — the exact failure mode that
// shipped in this crate before. Make the second writer to stdout unconstructable:
// it cannot compile. Route output through tracing (stderr) or eprintln!.
#![deny(clippy::print_stdout)]
#![forbid(unsafe_code)]

pub mod analyzers;
#[path = "check_ext.rs"]
pub mod check;
pub mod diagnostics_rules;
pub mod error;
pub mod features;
pub mod generated_contract;
pub mod generated_diagnostic_codes;
pub mod handlers;
pub mod harness_index;
pub mod init;
pub mod intel;
pub mod moniker;
pub mod pack;
pub mod project_index;
pub mod route;
pub mod rule_index;
pub mod server;
pub mod source_contract;
pub mod state;
pub mod tokens;
pub mod utils;

// Absorbed during the 2026-07 crate-consolidation pass (4 crates -> 1, behind
// features): ggen-lsp-mcp -> mcp, ggen-a2a-mcp -> a2a_mcp, ggen-lsp-a2a -> a2a.
// See CRATE_CONSOLIDATION_ANALYSIS_2026-07-01.md.
#[cfg(feature = "a2a")]
pub mod a2a;
#[cfg(feature = "a2a")]
pub mod a2a_mcp;
#[cfg(feature = "mcp")]
pub mod mcp;

pub use check::{
    capture_request, check_content, check_files, check_files_in_root, check_files_with_routes,
    discover_law_surfaces, CheckReport, FileReport, RouteSummary,
};
pub use init::{init as init_project, InitReport};
pub use intel::{
    compute_metrics, field_status, mine, replay_case, verify_promotion, Attribution, CaseReplay,
    FieldReadiness, FieldStatus, ImproveMetrics, IntelLog, MineReport, PromotionReplay,
    RepairReceipt,
};
pub use pack::{
    default_pack_dir, emit as emit_pack, load_manifest, manifest_is_current, pack_hash_at,
    verify_pack, EmitReport, PackManifest, PackOptions, PackProvenance, PackReplay, PolicyEntry,
    RouteEntry, DEFAULT_AGENTS,
};
pub use route::{
    envelope_for_diagnostic, family_of_diagnostic, route_case_id, route_plan_for_diagnostic,
    RepairFamily, RepairRoute, RouteBindings, RouteEnvelope, RoutePlan, RoutePlanRef, RouteRefusal,
    RouteRegistry,
};
pub use server::GgenLanguageServer;
pub use state::ServerState;

use lsp_max::{LspService, Server};

/// Run the LSP server over stdio (the transport editors use).
pub async fn run_stdio() -> anyhow::Result<()> {
    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (service, socket) = LspService::new(GgenLanguageServer::new);
    Server::new(stdin, stdout, socket).serve(service).await?;
    Ok(())
}

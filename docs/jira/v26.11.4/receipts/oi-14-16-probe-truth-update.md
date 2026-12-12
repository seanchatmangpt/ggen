# Receipt: OI-14 + OI-16 probe truth-update

Standing: ALIVE
Date: 2026-11-22T00:00Z
Source: Zero-HITL re-verify (disk + green courts)
Register: `/Users/sac/ggen/docs/jira/v26.11.4/closure/open-items-register.md`

## Verdict

OI-14, OI-16 flipped OPEN→ALIVE (residual-repair CLOSED overwrite STALE).
OI-11..13 ALIVE restored to match probe-731140 receipt style.
OI-15, OI-17 left OPEN (not independently proven this lane). No commit.

## Probe → evidence

| id | was | now | disk proof |
|---|---|---|---|
| OI-14 | OPEN/CLOSED | ALIVE | `crates/ggen-layout-court` on disk (`metrics.rs`, `text_spacing.rs`); Cargo.toml `taffy = 0.15`; Cargo.lock `taffy 0.15.1`; `VIEWPORTS` 320/375/393/600/840/1280; `src/bin/overflow_viewport_sweep.rs` exit 1 on overflow / exit 0 on pass; `cargo test -p ggen-layout-court` → 26 passed |
| OI-16 | OPEN/CLOSED | ALIVE | `zcode-cli.toml` `[adapters.ui_layout]` enabled; `src/adapters/index.ts:126` `UiLayoutCourtAdapter` factory; `foundry-cli.ts` `--live` → `loadAdapterRegistryFromToml`; `ui-layout-court.ts` exit taxonomy 0/1/2/3; `bun test test/ui-layout-court-chicago.test.ts` → 14 pass / 0 fail |

## Not touched (status)

| id | status | note |
|---|---|---|
| OI-15 | OPEN | igniter SpatialCourt / brand_theme packs not re-proven here |
| OI-17 | OPEN | figex `llm-tsx-actuation-gate` not re-proven here |
| OI-11..13 | ALIVE | restored per `receipts/oi-11-13-probe-truth-update.md` (not re-probed) |

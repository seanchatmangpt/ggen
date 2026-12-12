# Receipt: OI-15 + OI-17 ALIVE

Standing: ALIVE (both)
Date: 2026-11-22T00:06Z
Register: `docs/jira/v26.11.4/closure/open-items-register.md`
No commit.

## OI-15 — igniter Spatial Court + brand→@theme

Falsifier: emit Playwright from pack `.ttl` / brand→`@theme`; mix task +
SpatialCourt module.

| proof | path / result |
|---|---|
| SpatialCourt + mix | `lib/ggen_igniter/spatial_court.ex`, `lib/mix/tasks/ggen_igniter.spatial_court.ex` |
| BrandTheme + mix | `lib/ggen_igniter/brand_theme.ex`, `lib/mix/tasks/ggen_igniter.brand_theme.ex` |
| packs | `priv/ggen/spatial-court-pack/`, `priv/ggen/brand-theme-pack/` |
| marketplace pack emit | court test emits `*.spatial-court.spec.ts` from `mobile-ui-layout-pack/ontology.ttl` (blank-node + `shui:selector`; empty disclosure root lawful) |
| brand→@theme | marketplace `fourth-watch.brand.toml` + fixture → `@theme` CSS |
| Chicago | `mix test test/ggen_igniter_spatial_court_test.exs test/ggen_igniter_brand_theme_test.exs` → **19 passed** |

Gap closed: empty-member PropertyGroups no longer refuse pack emit.

## OI-17 — figex LLM CSS/TSX DO quarantine (not call-site-only)

Falsifier: fail-closed quarantine on LLM DO `.tsx` path (court), not only
call-site asserts.

| proof | path / result |
|---|---|
| DO gate | `src/lib/llm-tsx-actuation-gate.mjs` → `quarantineLlmUiWrite` parks under quarantine, never writes dest; `FIGEX_LLM_TSX_REFUSED` |
| CLI writers | `ai-codegen.mjs`, `ai-genetic-codegen.mjs` use `quarantineLlmUiWrite` for `.tsx` |
| asserts | still wired (defense-in-depth) at kgc/genetic call-sites |
| Chicago | `vitest run tests/lib/llm-tsx-actuation-gate.test.mjs` → **12 passed** (quarantine court + inventory) |

# DIATAXIS_CANONICAL

Standing: UNVERIFIED

Plan only. No files are moved by this document.

## Current state (counts as observed 2026-12-11)

- `docs/{tutorials,how-to,reference,explanation}/` hold 15 / 30 / 26 / 17 files.
- `docs/diataxis/*` holds 3 / 4 / 4 / 4 files in parallel quadrant subdirectories.
- Singular/plural variants (`explanations`, `how-to-guides`) are UNVERIFIED: a glob found no such
  trees; step 1 census confirms or drops them. Known basename collisions between `docs/diataxis/how-to/`
  and `docs/how-to/`: `8-operator-governance`, `rdf-mapping`, `run-process-conformance`,
  `template-rendering-rdf`. The `scripts/validate-docs` path is UNVERIFIED.

## Decision

Canonical quadrants are the top-level `docs/tutorials/`, `docs/how-to/`, `docs/reference/`,
`docs/explanation/`. Variants and `docs/diataxis/*` are merged into them.

## Steps

1. Census: list every file under `docs/diataxis/*`, `docs/explanations/`, `docs/how-to-guides/` and
   detect basename collisions with the canonical quadrants; resolve each by reading both sides.
2. Move files with `git mv` into the canonical quadrant (`diataxis/tutorials` to `tutorials`,
   `diataxis/how-to` to `how-to`, `explanations` to `explanation`, `how-to-guides` to `how-to`).
3. Leave a redirect stub at each old path (one-line pointer to the new path) for one release, then
   delete the stubs in a later commit.
4. Rewrite inbound links (grep `docs/diataxis`, `explanations/`, `how-to-guides/` across `docs/`,
   READMEs, `crates/`, `.github/`).
5. Check `docs/docs.tree.json` and every `scripts/validate-docs/*.sh` for hard-coded quadrant
   paths; update the tree and validators in the same commit as the moves.
6. Gate: run the validate-docs scripts and the repo doc-link check before and after; counts of
   files per quadrant after = sum of before, minus stubs.

## Exclusions

No content edits during the move; no new quadrant names.

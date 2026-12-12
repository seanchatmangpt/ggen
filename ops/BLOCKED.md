# ops-blocked

Standing: BLOCKED

Human-only edges for ggen. Recorded once; as-of 2026-12-05, verified read-only on disk.

## B1 crates.io publish + marketplace/cgap tag mint (S-1 / S-8 / CARRY-19)

- Purpose: publish ggen 26.11.5 crates via `.github/workflows/publish.yml` (wave 1:
  ggen-abb-sbb, ggen-scip, ggen-config; wave 2: ggen-marketplace; wave 3: ggen-engine) and
  mint the ggen-marketplace and cgap tags so S-8 (MKT-04) can re-verify packs at-tag.
- Verified now: workspace `Cargo.toml` line 2 is `26.11.5`; engine pins
  `crates/ggen-engine/Cargo.toml:118,121` are `=26.11.5`; tag `v26.11.5` already exists
  locally and on origin (`git ls-remote --tags origin`), so no tag push is pending for ggen.
  Marketplace has only `v26.11.2`-era tags; cgap has `v26.11.2`; CARRY-19 marketplace/cgap
  tags are unminted.
- Not verified: whether the `v26.11.5` publish run executed and what crates.io serves
  (`gh run list --workflow publish.yml` returned nothing; the crates.io API needs a
  User-Agent). Treat published state as UNVERIFIED.
- Blocker: crates.io trusted-publisher registration per crate, `publish-ggen` environment
  reviewers, and any irreversible `cargo publish` are credential/approval actions.
- Command (operator, read-only first):
  `gh run list --workflow publish.yml -L 5; curl -s -A "ggen-ops" https://crates.io/api/v1/crates/ggen-engine | jq -r '.versions[0].num'`
- Expected: `versions[0].num` equals `26.11.5` if the publish ran; pre-fix gate green because
  pins equal the workspace version.
- Rollback: crates.io cannot delete versions; `cargo yank --version 26.11.5 <crate>`.
  Unpushed tags can be deleted.
- [ ] operator confirms publish state and registers trusted publishers / environment reviewers
- [ ] operator mints marketplace and cgap tags (CARRY-19), then S-8 replays from a clean archive

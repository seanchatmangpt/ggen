# Next-Wave Seeds — v26.11.4 pre-drain

as-of 2026-12-05 (disk re-align: S-2/S-3/S-4/S-6/S-7/S-9/S-11/S-12 below;
no gate re-run today). Prior as-of 2026-11-21T23:55Z (S-13..S-19 drained).
Prior mint 2026-11-21T23:43Z; INTEGRATION fill 2026-11-04T21:41Z
(S-1..S-12). Session-context rows carry reconstruct-or-demote markers.
Lines <=100 chars.

## A. Carried (3)

| id | seed | size | falsifier |
|---|---|---|---|
| S-1 | OI-1 follow-up: ggen tag-push publish rehearsal now that
  engine pins are =26.11.4 (see open-items-register OI-1 correction); the
  zp-16 receipt's BLOCKED claim is stale | M | pre-fix-gate still refuses on a
  rehearsal run |
| S-2 | OI-7: cgap workspace version bump 26.11.3 → 26.11.4 + tier-DAG
  consistency pass | S | version skew breaks a tier job's `version` guard |
  STATUS 2026-12-05: CLOSED (superseded) — retargeted to 26.11.5 (cgap cd1d8740);
  /Users/sac/cgap/Cargo.toml:51 now reads 26.11.17 (later bumps). Never 26.11.4. |
| S-3 | OI-6: ZP-21/ZP-14 dispute — coordinator decision + retire the
  loser's surface | S | two `cbmqs-audit` homes ship in one tree |
  STATUS 2026-12-05: CLOSED — OI-6 resolution names ZP-14 cbmqs-cli as the home;
  ZP-21 bin surface retired (open-items-register.md). |

## B. Hunt-surfaced (5)

| id | seed | size | falsifier |
|---|---|---|---|
| S-4 | ZP-15 foreign-subject projection still UNVERIFIED (no receipt in
  ggen/cgap/arcus trees, PLANS.md:15) | L | projection court renders P1-P8
  rows with `projection_class` on a real subject |
  STATUS 2026-12-05: PARTIAL — receipt exists:
  /Users/sac/cgap/docs/jira/v26.11.4/receipts/zp-15-foreign-subject-projection.md
  (Standing: PASS, line 2); projection court NOT re-run today; the 'no receipt'
  claim (PLANS.md:15) is stale. |
| S-5 | ZP-19 slab/TLS WindowBuffer integration UNVERIFIED (PLANS.md:22-23);
  G7-chain unfenced row stays open (PLANS.md:137) | L | 0 B/op CTQ-03-sidecar
  row flips on a real soak |
  STATUS (2026-11-05, L5): FALSIFIER DISCHARGED — arcus
  `receipts/zp-19-window-buffer-integration.md` (Standing: PASS); soak court
  10k trips flat 0 allocs/trip, budget=0 enforced, golden window parity green
  at arcus 0f384bd9. Remaining disclosed legs: -race de-skip variant,
  cgap-side census linkage, G7-chain unfenced row. |
| S-6 | ZB-65 ubuntu half: verify_v26.10.31.sh:80 BSD `sed -i ''` still
  open (PLANS.md:171-174) | S | verify script exits 0 on ubuntu runner |
  STATUS 2026-12-05: PARTIAL — does not reproduce:
  grep -c 'sed -i' /Users/sac/cgap/scripts/verify_v26.10.31.sh = 0; receipt
  receipts/s6-sed-portable.md:17. Ubuntu-runner exit-0 run NOT performed; falsifier UNVERIFIED. |
| S-7 | E-2 mechanicalize self-host observation re-pin gate bound to the
  observation commit, not literal HEAD (SEED.md:101-106) | M | gate flips on
  an observation-commit-shifted replay |
  STATUS 2026-12-05: PARTIAL — implemented; receipt
  receipts/s7-repin-gate.md (Standing: ALIVE, written at 3c2ee02e7). Remaining
  leg: wire the --check gate into CI. |
| S-8 | MKT-04 pack-side standing re-verify at the v26.11.3 tag, gated on
  CARRY-19 (SEED.md:93-94) | S | a qualified pack fails at-tag re-verify |

## Session-context rows (reconstruct-or-demote)

- S-1 carried text comes from the session coordination ledger, not disk:
  reconstruct in-writing at drain or demote.
- `_impl14` row (open-items OI-8): no on-disk referent found; reconstruct
  in-writing at drain or demote.
- **S-9 (NEW, gate-family harness boot path)** — `gates/common.py` spawn_substrate boots BEAM-only and times out on `wait_for_port(arm)` post-WO-32 cordon (posh owns 9443); none of the 7 invariant gates can write fresh receipts until the harness gains a BEAM+posh boot path. Witness: D33 BLOCKED-BOOT (4 attempts, warm-compile) + E-z3 corroboration. Size M. Falsifier: all 7 gates write fresh same-day receipts after the fix.
  STATUS 2026-12-05: PARTIAL — fix landed in smalt c94b0143
  'fix(gates): spawn_substrate BEAM+posh boot path (S-9)'; fresh same-day
  receipts from the 7 gates NOT yet produced (coordinator-owned gate run).
- **S-10 (NEW, receipt-lint vocabulary extension)** — accept Standing|Status|verdict|
  Exit-code synonyms (P-p root-cause: vocabulary drift, not missing status). Size S.
  STATUS update (post-fill): EXISTS in its backfill half — D108 ran the lint's
  --backfill mode across the ~60 flagged receipts and inserted canonical
  `Standing:` lines (see mechanical-gates-spec.md Gate 3 backfill note). Remaining
  leg: land `scripts/receipt_lint.py` + the census standing-map extension as a CI
  job (`just lint-receipts`) — carried as S-12 below.
- **S-11 (NEW, lane-registry gate)** — O3 mechanical-gates-spec Gate 1:
  `docs/jira/<milestone>/lane-registry.json` (coordinator-minted, single writer,
  disjoint owned_paths enforced at mint) + pre-commit hook
  `scripts/hooks/lane-lease-check` (GGEN_LANE_ID lookup; foreign staged path
  refuses with the owning lane's ID; stale lease refuses; GGEN_LANE_ID=COORD
  audits orphans) + slot-map projection `scripts/lane_slot_map.sh`
  (projection-not-copy, hand edits prohibited). Would have prevented D25/D32's
  staged-deletion sweep and C6/U4's a11f072b attribution split; mechanically
  enforces same-checkout-fanout law 3 (coordinator owns transitions). Size S-M.
  Falsifier: a commit staging a path outside the lane's owned globs lands
  without exit-1 or an explicit disclosed adopt.
  STATUS 2026-12-05: PARTIAL — scripts/lane_lease_hook.py and
  scripts/lane_slot_map.sh exist on disk; receipt receipts/s11-lane-registry.md.
  Remaining: closure/_slot-map.md not generated (absent); hook install into
  pre-commit is operator-only. Hook path is scripts/lane_lease_hook.py, not
  scripts/hooks/lane-lease-check.
- **S-12 (NEW, receipt-lint vocabulary extension)** — O3 mechanical-gates-spec
  Gate 3 (= S-10's remaining leg; O3's own table numbers this row S-13, this
  file's numbering governs): `scripts/receipt_lint.py` with the accepted
  synonym vocabulary (Standing | Status | verdict | Result | Exit-code |
  Exit code | Gate; line-start keys, backtick/parens stripped) and the ALIVE
  standing value set; `--backfill` emits diffs, never writes; the census
  consumes the lint's parsed standing-map (file -> standing, mtime+hash
  pinned) so once a file parses it never re-flags. Size S. Falsifier: a
  receipt whose standing line uses an accepted synonym still FAILs the
  census, or a no-standing-line receipt passes.
  STATUS 2026-12-05: PARTIAL — scripts/receipt_lint.py exists (receipt
  receipts/s12-receipt-lint.md); remaining: CI job 'just lint-receipts' not
  verified.
- **S-11/S-12 provenance + doctrine-conflict note (INTEGRATION lane)** — both
  rows are spec'd in `mechanical-gates-spec.md` with data shapes, hook
  scripts, and effort estimates; adopt them, do not re-spec. Runbook-vs-
  doctrine conflicts named, none resolved unilaterally: (a) runbook §1.7
  sizes the fleet to observed 429 behavior ("start smaller, never stacked
  retries") vs fanout-first's default 10-lane opening move — sizing principle
  differs; (b) runbook §2 GIT clause permits contract-granted scoped lane
  commit rights vs same-checkout-fanout's "coordinator owns transitions,
  commits per lane" — the registry gate (S-11) is written for the
  coordinator-commits reading; if scoped lane commits are ever granted, the
  hook must key on the committing lane's own lease.

## C. Zero-HITL Mobile UI Loop (7) — minted 2026-11-21 CONSTRUCT L6

STATUS 2026-11-21T23:55Z: all seven drained (paired OI-11..OI-17 CLOSED;
see open-items-register). Parent GAPs (registry unbound; pack 000 missing)
re-read STALE. No ALIVE standing claimed.

| id | seed | size | falsifier |
|---|---|---|---|
| S-13 | OI-11: Truex admit `shui:` on public whitelist /
  `gates/000_forbid_private_namespaces.rq` (private NS stay fail-closed) | S | DISCHARGED — whitelist.prefixes + pack 000 + private refuse tests |
| S-14 | OI-12: marketplace `mobile-ui-layout-pack` `.ttl` CCS stubs
  (`shui:`, `sh:group`/`sh:order`, Sight Glass / HCB) — ontology only | M | DISCHARGED — ontology.ttl CCS individuals on disk |
| S-15 | OI-13: DTCG 2025.10 `*.brand.toml` + fail-closed cognitive-budget /
  bottom-nav / progressive-disclosure SPARQL SELECT gates | M | DISCHARGED — fourth-watch.brand.toml + gates 010/020 |
| S-16 | OI-14: ggen Taffy AOT preflight — dep + bbox sweep
  320/375/393/600/840/1280; non-zero on overflow; no CSS emit | L | DISCHARGED — ggen-layout-court taffy + overflow≠0 |
| S-17 | OI-15: ggen_igniter TTL→Playwright Spatial Court + TW `@theme`
  fluid tokens from same `brand.toml` | L | DISCHARGED — SpatialCourt + BrandTheme packs/tasks |
| S-18 | OI-16: zcode-cli `src/adapters/ui-layout-court.ts` as
  `TransitionCourtAdapter`; registry/TOML bound; exits 0/1/2/3 | M | DISCHARGED — index.ts + zcode-cli.toml bound; ≠ALIVE |
| S-19 | OI-17: quarantine `dis/figex` LLM Tailwind/CSS `.tsx` DO path
  (SELECT≠CONSTRUCT≠DO) | S | DISCHARGED — llm-tsx-actuation-gate wired + test |

Wave note (2026-11-21): Zero-HITL Mobile UI was chat-only until mint;
landings closed the MISSING Steps 1–4 from finalize 1aa12d81. Registers
remain the dispatch surface; no new random docs.

## Gate-run update (2026-12-05, wf_85ac8741-75b follow-up)

Receipt: receipts/wf1-gate-census-2026-12-05.md. S-4 zp15 court re-run 5/5 exit 0 (cgap
5432c1a6): falsifier discharged. OI-2 tera census 3/3 exit 0: CLOSED. S-11 hook courts
refuse all five foreign/stale/unknown/orphan/no-id cases: still PARTIAL (no _slot-map.md,
hook not wired). S-12 lint PASS exit 0: still PARTIAL (census consumer outside repo).
S-9, S-1, S-7 replay: not run, UNVERIFIED.

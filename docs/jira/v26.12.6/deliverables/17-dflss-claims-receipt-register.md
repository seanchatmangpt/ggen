# DFLSS claims receipt register — essays 12–16 courted against real collaborators

Standing: PARTIAL

*Court exit 1 (`0xE56B DFLSS_CLAIM_REFUTED`), latest run (lith `ac9610a`): 23 claims pass · 14
refuted · 8 findings · 0 broken or blocked. The court is healthy (every positive control refused);
the artifacts as dispatched do not fully hold. Register for deliverables `12`–`16`. The claims
graph `fmam ops/claims-model/claims.ttl` decides; this page is its projection plus the court log.
One of the first run's 16 refutations was wrong and is withdrawn (addendum 2); lith has since
closed the one item that was open in its tree (addendum 3).*

## 1. Subjects and commands

| what | identity |
|---|---|
| essays (as dispatched) | `12`–`16` in this directory; ggen `cf624f3f8` (`preserve/sweep-2026-12-06`) |
| court, first run | `/usr/bin/python3 dflss_reticle_court.py --report dflss-court-report.json` → exit 1 (23 pass · 16 refuted · 6 findings; row S7.A2 wrong) |
| court, corrected run | `/usr/bin/python3 dflss_reticle_court.py --probe /tmp/dflss_probe.json --report dflss-court-report-corrected.json` → exit 1 (23 pass · 15 refuted · 8 findings) |
| court, at lith `ac9610a` | same command, `--report dflss-court-report-lith-ac9610a.json` → exit 1 (23 pass · 14 refuted · 8 findings) |
| court evidence | `dflss-court-output.txt`, `dflss-court-output-rerun-lith-7a4055e.txt`, `dflss-court-output-corrected.txt`, `dflss-court-output-lith-ac9610a.txt` and their reports, `dflss-census.tsv` (this directory) |
| kernel | fmam `dist/fmam.wasm`, 105,599,593 B, sha256 `fa3e5a87703eef1bc3337bfec3c3f2fa9a443098ecd1028e81efd00a54a12a43`, loaded through `hosts/js/fmam_host.mjs` |
| trees read | fmam `75c949f` · lith `ec82e4a` · tai `cf7d984` at court time (2026-12-07) |
| claims graph | fmam `6ef055d`, `claims.ttl` sha256 `40a5477387725240…` — 101 claims · 32 receipts · 1010 triples, conforms; `claims.nq` in sync |
| census | `python3 dflss_literal_census.py --out dflss-census.tsv` → exit 0 (86 rows: 79 literal lookups over 11 repos + 7 path checks) |
| tools | python 3.9.6 · pyshacl 0.30.1 · rdflib 7.1.4 · Elixir 1.19.5 / OTP 28 · node v26.13.1 |

The wafer receipts are deterministic in `(op, payload)`: the same `receipt_blake3` came back through
MCP on 2026-12-06 and through the court on 2026-12-07 (`0x0415` → `1f5908d5…`, `0x0432` →
`25e25263…`). Every kernel result was double-compiled: the Rust kernel on one side, an independent
python recompute in the court on the other.

## 2. What holds (23 claims)

- **The L16 design is real, five ways.** Kernel `0x0432` design == independent python recompute ==
  `doe_l16_adversarial.toml` matrix == the essay's `±1` table == the essay's Elixir generator
  extracted verbatim and executed. 16 runs, resolution IV, `I = ABCE = BCDF = ACDG = ADEF = BDEG =
  CEFG = ABFG`, balanced, 21 pairwise dot products zero.
- **lith's on-disk reticle already carries the kernel scores** (`dx:rawScore`
  280/202/368/308/324/310, `dx:truePct` 15.6/11.3/20.5/17.2/18.1/17.3), and its shape refuses a
  no-CTQ step and a positive fastener delta.
- **The reticle shape is not vacuous**: 2 conformant work items conform; 4 violating items are
  refused with the stated codes.
- The charter's stage budget sums to 57.2644 µs (0.46 % above its own 57 µs target - rounding);
  sixteen runs of 270 minutes are 72.0 hours; factor levels match the essay text; response
  thresholds equal the reticle bounds (y5 250 µs, y4 0.001, y7 2.0).
- Wafer `0x0415` absolute scores, relative weights and ranks all equal the independent recompute.

## 3. What is refuted (15 claims)

| court id | claim, as dispatched | measured | evidence |
|---|---|---|---|
| S2.K4 | QFD raw scores 280 / 192 / 368 / 298 / 304 / 310 | **280 / 202 / 368 / 308 / 324 / 310** (total 1792, not 1752) | wafer `0x0415`, receipt `1f5908d5…` |
| S2.K5 | relative weights 16.0 / 11.0 / 21.0 / 17.0 / 17.4 / 17.7 % | **15.63 / 11.27 / 20.54 / 17.19 / 18.08 / 17.30 %** | same |
| S2.K6 | "CTQ-6 is the #2 engineering priority" | **#2 is CTQ-5 (72 h soak); CTQ-6 is #3** | kernel ranks |
| S2.K10 | "3 aliased 2FI contrast columns" | **7 three-member chains**: AB=CE=FG; AC=BE=DG; AD=CG=EF; AE=BC=DF; AF=BG=DE; AG=BF=CD; BD=CF=EG | wafer `0x0432`, receipt `25e25263…` |
| S2.K11 | "a 2-run fold-over probe isolates the offending 2FI pair" | a full sign reversal (32 runs) **keeps the identical defining relation** — all 7 words are even-length | kernel foldover |
| S2.K12 | essay-14 header `I = ABCD = ABFG = CDEFG` (label `2^15-11`) | the body's design is `I = ABCE = … = ABFG` (`2^7-3`) | kernel + recompute |
| S3.K15 | lith reticle comment "ranking unchanged" | ranks CTQ-1..6 = 5, 6, 1, 4, **2, 3** — CTQ-5 and CTQ-6 swap | wafer `0x0415` |
| S4.C1 | reticle refusals `0xE538` (scope drift), `0xE539` (fastener delta) | lith `refusal.ttl`: **FrozenBuildBudgetMiss**, **VacuityCourtFailure** | `lith/ontology/refusal.ttl` |
| S6.G6 | ":DOWN monitors reclaim System-2 leases on supervised worker exit" | the reclaim branch is **unreachable** — `active_monitors` is only ever `%{}` or a `Map.pop` remainder | source read, predicate self-courted (S6.H10) |
| S6.G7 | "Factor F (+1): 128 bursty lanes + kill storm" | `Enum.map_reduce` with a blocking await per lane — **concurrency 1** at every level | source read |
| S6.G8 | (no-sleep law) | `receive … after 25` drains `:DOWN` on a clock | source read |
| S6.G9 | "ΔRSS ≤ 0.1 %" | `:erlang.memory(:total)` is the VM allocator total, **not resident set**; baseline is global across 16 cells | source read |
| S6.G10 | hardened config y7 (tail ratio), y8 (orphaned PGIDs) | **neither is computed** by the governor | source read |
| S6.G11 | "Chicago-school adversarial verification" | 1 test, **0 negative controls** — nothing drives `{:fail_closed, _}` | test block read |
| S6.G12 | "unmodified real collaborators" | **7 of 9 aliased modules exist in no source file** (StarToml, Ocel2ArrowSink, LaneSupervisor, SeamWorker, Aleph.ArrowSlab/SeamPipeline/PmuCounter); tai declares no TOML dependency | `rg` over `tai` + `fmam` |

A court that cannot flip is not a court. Positive controls, all refused: wafer `0xE508` on a
relationship value of 5 and on a malformed generator; pyshacl on 4 of 4 violating work items; the G6
predicate on an injected population site (`dispatched=False shim=True empty=False`); a computed
witness satisfies CTQ-E1's three limits (S7.H11).

## 4. Findings (8 — true, not refutations of a stated claim)

| court id | finding |
|---|---|
| S3.F1 | A work item that is not `rdf:type pplan:Step` is **never checked** — `sh:targetClass` scopes the gate to self-declared Steps. |
| S4.F2 | The reticle's CTQ codes resolve through lith's registry to `RefusedBadEnvelope` (0xE502), `FmamExecutionError` (0xE508), `ShaclAdmissionDenied` (0xE534), `ReplayNullifierCollision` (0xE536); 0xE511 and 0xE521 are unregistered. |
| S4.F3 | Free lith-local codes: `0xE537`, `0xE53B`, `0xE53C`, `0xE53D`, `0xE53E`. |
| S4.F4 | lith's own on-disk reticle carries the same two collisions (0xE538, 0xE539). |
| S6.F13 | `tai/mix.exs` declares no TOML dependency — `StarToml.decode_file/1` cannot resolve. |
| S7.F3 | The charter's six stage figures sum to 57.2644 µs — **0.26 µs (0.46 %) above its own `T_step ≤ 57 µs` target** (rounding in the essay). |
| S7.F4 | **CTQ-E1's three limits are consistent, and the `p99.9/p50 ≤ 2.0` limit is dead at the charter's own p50:** at p50 = 57.26 µs the 65 µs USL admits p99.9 up to 65 µs (ratio 1.135); the 2.0 limit can bind only while **p50 < 32.5 µs** (65 / 2). A computed witness satisfies all three: p50 = 57 µs, p99.9 = 65 µs, ratio 1.140 (S7.H11). |
| S7.F5 | For one-sided `Cpk ≥ 2.0` at USL 65 µs and p50 57.26 µs the process needs **σ ≤ 1.289 µs**. |

## 5. Census — where the essay's numbers are actually written

`dflss-census.tsv`, 86 rows (79 literal lookups over 11 repos + 7 path checks). FOUND = the literal
is written somewhere in the repo (a locator, not a standing); NO_LOCAL_RECEIPT = it is written
nowhere.

| essay number | census verdict | where |
|---|---|---|
| `blake3:b7f6b3c9…`, 199 files, 69 shim cases, 553+ tests (charter) | L01, L03, L04 NO_LOCAL_RECEIPT; L02 FOUND | no repo stores the digest or the counts; "553+" appears only in the essay itself (`lith docs/spec/v26.12.6-ard-prd-ctq.md:6`). Receipted nearby: 204 files byte-identical (fmam O21, 2026-12-06) |
| `res:pendingSlocCap <= 6,221` | L05 FOUND | `lith/ontology/residue.ttl:11` — **6125** at lith `ec82e4a`, **6119** at `7101f96` after the owner's ERRC wave 1 (cap met both times; target 0 not reached) |
| "align 0xE501..0xE507 verbatim with fmam-abi" | L24 FOUND | `lith/ops/BLOCKED.md:20` — RESOLVED, EXECUTED (ruling 2) |
| `S3*-03`, `116/117`, `1,779 SLOC`, `0.82 MiB`, `10/8/4/4` | L07, L10, L06, L12, L15 NO_LOCAL_RECEIPT | the `Channel.__struct__/0` defect itself is receipted open in `ash_surface docs/zod-port/receipts/lane-17.md:21` (S01) |
| `BENCH-L2-CYB-01..06`, `EEP 76` | L13, L17 FOUND only as NOT-IN-CODE | `lith/ontology/claims.ttl:130,139` |
| fmam_verify 5.33 µs / seal 31.96 µs / AoQ1 19.61 µs | F01, F03 NO_LOCAL_RECEIPT; F02 FOUND | 5.33: no receipt (nearby: 336 µs for 50 verifies, fmam O16); 31.96: `fmam scripts/burnin/b20_jtbd.py:148`, audit_class **CONFLICTED**; 19.61: nowhere |
| ML-DSA-65 signature 3,309 B | F07 FOUND | `fmam hosts/browser/browser_court.test.mjs:2114` (`assert.equal(sig.sig_bytes, 3309)`) |
| RLE decode 74.7–80.6 GiB/s | A02 FOUND; A03 FOUND | `avec docs/BENCH_FLOORS.json`: 74.798 / 77.391 / 80.701 |
| scan 64.8 · SIMD Mask 26.97 · ~320+ · PAYLOAD-SUM 64.8–65.6 | A01, A04, A06, A09 irrelevant hits, A05 NO_LOCAL_RECEIPT | none of them is in an avec receipt |
| cgap 6.00 ns, 4.35M receipts/s, C6 ≥ 800M facts/s | C01, C02 FOUND (with errata); C03 FOUND | **C6 is a typed FAIL in cgap's own rollup**: 248.06M / 323.84M facts/s (`docs/jira/v26.11.2/dflss/00-dmadv-rollup.md:37`) |
| wasm4pm 8.7 µs / 115M events/s · graphlaw 340 ns · planlaw 18.4 ns | W01, W02, G01, P01 NO_LOCAL_RECEIPT | written in no repo |
| `Tai.ViableCliGovernor`, `Tai.PortReaper` | T01, T02 FOUND | `tai/bin/viable_cli_governor.exs:16`, `tai/test/viable_cli_governor_test.exs:241` |
| `StarToml`, `Ocel2ArrowSink`, `SeamWorker`, `LaneSupervisor` | T03, T04, T05 NO_LOCAL_RECEIPT | exist nowhere |
| sac-f4 ERRC lock and gap census | E05, E07 ABSENT | **E05's path was wrong:** the lock is `lith/docs/errc-lock.toml` (written 2026-12-06 22:53, landed in lith `9546b57`), not the repo root. `docs/errc-gaps-census.md` never existed: the gap wave is a parked script and has not launched (confirmed by the owner) |

## 6. Reading the governor findings

The governor in essay 16 is a draft, not landed code. Its pure part works (the L16 generator is
correct and matches the kernel). Its supervised part does not do what its docstring says: monitors
are created and flushed inside the dispatch loop, so the `:DOWN` handler that "reclaims leases on
worker exit" can never fire; lanes are started and awaited one at a time, so the 128-lane burst
factor is never bursty; the soak test asserts only green outcomes. Each of those is a static read of
the dispatched text plus one executed function — none of it is a run of the governor.

## 7. Fixed in fmam because this court looked

- **Refusal-code collision in fmam's own claims gates** (found by S4's registry check turning on
  this directory's gates): they printed `0xE532/0xE533/0xE534`, which lith names
  `StaleOrExpiredLease` / `SingleWriterConflict` / `ShaclAdmissionDenied` and fmam's p999 court
  names `GATE_P999_EXCEEDED` / `GATE_NO_SAMPLES` / `GATE_MUTANT_SURVIVED`; two red paths printed no
  code. Re-minted to the claims-model gate range (`0xE560..=0xE56E`) and registered in
  `fmam docs/refusals.md` §5. The p999
  court's `0xE532` is the operator's assignment and is recorded as an open conflict, not changed.
- **A destroyed-snapshot bug**: `fibo_snapshot_freshness_gate.py --refresh` wrote the snapshot in
  place before refusing a non-spec body. Flip proof on the same upstream: HEAD's gate
  `snapshot_intact=False`, fixed gate `snapshot_intact=True`.
- **Courts**: `ops/claims-model/test_claims_gates.py` (15 cases when written, 20 by the end of the
  day), wired into the `claims-gate` recipe. `just claims-gate` rc=0 at fmam `c994667`, `f95a392`, `842051e` and every
  commit since.
- The claims-graph README census was hand-quoted and wrong (60/22/541 vs 63/13/592 at HEAD);
  counts are now projected (`claims_register_project.py`). `claims.nq` was 31 triples stale,
  regenerated.
- The court itself printed PASS four times over detail text that said REFUTED (S1.P4, S4, S6.G6,
  S6.G9) before those predicate bugs were fixed — recorded as fmam `ops/build-physics-lock.toml`
  O25-self.
- `claims.nq` was 31 triples stale and its first regeneration carried one triple twice (rdflib keeps
  one, rapper writes both). The projector now refuses a dump that is not line-for-line the graph
  (`0xE56E CLAIMS_DUMP_DRIFT`, 3 courts in `test_claims_gates.py`, 18 in total).

## 8. Claims graph projection (essays 12–16)

Projected from fmam `ops/claims-model/claims.ttl` by `claims_register_project.py`; standing is read
from the graph, not from this page. Tally: 35 claims — 7 RECEIPTED · 3 DERIVED · 11 REFUTED · 11
UNVERIFIED · 2 NOT-IN-CODE · 1 HUMAN-ONLY.

<!-- PROJECTED from fmam ops/claims-model/claims.ttl by claims_register_project.py - do not edit by hand. -->
<!-- subject: claims.ttl sha256 40a5477387725240 · 101 claims · 32 receipts · 1010 triples · standing: 37 UNVERIFIED · 22 REFUTED · 18 RECEIPTED · 11 NOT-IN-CODE · 7 HUMAN-ONLY · 5 DERIVED · 1 CONTRADICTED · 2026-12-07 -->
| essay | claim | standing | asserted value | measured / derived | receipt | note |
|---|---|---|---|---|---|---|
| Essay12 | `C-bench-suite` | UNVERIFIED | five conservation-first benchmarks are measured: eta_seam, verification overhead and false-admission, burn-in half-life, time-to-verified-proof, human-intervention ratio |  | `R-court` | only benchmark 2 has receipts (cl:R-fmam-verify, cl:R-witness-mint); 1, 3 and 5 have no measurement, and CTQ-E1's own three limits are jointly unsatisfiable (cl:C-ctqe1-limits) |
| Essay12 | `C-exposure-ratio` | UNVERIFIED | 18-to-1 discovery-to-closure ratio; exploitation windows shrinking to hours |  |  | external security-statistics claim; not fleet-verifiable |
| Essay12 | `C-verify-tax` | UNVERIFIED | $5,000-$10,000 human verification labor per $200 of raw AI compute |  |  | external figure; no document in the fleet cites a source (cl:C-5k10k is the separate metered-token claim) |
| Essay13 | `C-abi-aligned` | RECEIPTED | G1: align 0xE501..0xE507 verbatim with fmam-abi | already EXECUTED per lith ops/BLOCKED.md:20 (ruling 2) - the gate item is done, not pending | `R-lith-blocked` | None |
| Essay13 | `C-c6-800m` | REFUTED | G2: close cgap C6 DRed (>= 800M facts/s) | 248.06M (b05) / 323.84M (git-11) facts/s - typed FAIL in cgap's own DMADV rollup | `R-cgap-c6`, refuted by `R-cgap-c6` | None |
| Essay13 | `C-cpk2` | UNVERIFIED | Cpk >= 2.0 across all cross-product execution seams |  |  | no seam dataset exists; at USL 65 us and p50 57.26 us it needs sigma <= 1.289 us |
| Essay13 | `C-ctqe1-limits` | DERIVED | CTQ-E1: T_step <= 57 us, p99.9/p50 <= 2.0, USL 65 us sweep - three limits of one CTQ | derivation: consistent, not contradictory: with p50 = 57.00 us and p99.9 = 65.00 us, p50 <= 57 holds, p99.9 <= 65 holds and 65 / 57 = 1.140 <= 2.0 holds (court S7.H11, a computed witness) | `R-court-corrected` | This claim first stood REFUTED - 'jointly satisfiable only if p50 <= 32.5 us' - on the court's S7.A2. That was wrong, and the lith owner refuted it (sac-f4, 2026-12-07): p99.9/p50 <= 2.0 is an upper bound on a ratio, not a requirement to use it. Corrected in the court and here; cl:C-ctqe1-ratio-dead records what the arithmetic does show. |
| Essay13 | `C-ctqe1-ratio-dead` | REFUTED | CTQ-E1's p99.9/p50 <= 2.0 limit can bind at the charter's own operating point | at p50 = 57.26 us the 65 us USL admits p99.9 up to 65 us, a ratio of 1.135; the 2.0 limit is the tighter one only while p50 < 32.5 us (65 / 2). Redundancy, not contradiction | `R-court-corrected`, refuted by `R-court-corrected` | not an essay sentence - the reading the first court gave the essay's three limits, recorded so the correction is auditable (court S7.F4) |
| Essay13 | `C-estate-velocities` | UNVERIFIED | cgap 6.00 ns and 4.35M receipts/s ; wasm4pm 8.7 us at 115M events/s ; graphlaw 340 ns/node ; planlaw POWL hook 18.4 ns |  | `R-census` | 8.7 us / 115M / 340 ns / 18.4 ns appear in no repo (census W01, W02, G01, P01); 6.00 ns and 4.35M appear in cgap audit docs that carry an ERRATA about them |
| Essay13 | `C-fp-baseline` | UNVERIFIED | two-stage fixed point blake3:b7f6b3c9... ; 199 byte-identical files ; 69 shim_court non-vacuity cases ; 553+ workspace tests |  | `R-census` | no repo stores the digest or the 69 / 553 counts (census L01, L03, L04 - the only 553 hit is the essay itself). Receipted nearby: 204 files byte-identical (cl:R-fixedpoint, 2026-12-06). A file count is a live output: re-read before citing |
| Essay13 | `C-g3-submission` | HUMAN-ONLY | G3: DSIP / SBIR submission Jan 6 2027 ; proof briefs reach buyers, counsel and TPOCs |  |  | submission and every outreach to a buyer, TPOC, counsel or auditor are human-only. Sessions build and verify the artifacts; they do not submit, schedule or contact |
| Essay13 | `C-l16-executed` | UNVERIFIED | the L16 burn-in / 72 h soak passes with 0 leaked leases and 0 orphans |  | `R-court` | no soak receipt exists in any repo; the config's own precondition (every canonical checkout clean) was not met on 2026-12-06 |
| Essay13 | `C-sbir-topics` | UNVERIFIED | DoW FY27 Navy SBIR topics DON27BZ02-NV012 and NV014, due Jan 6 2027 |  | `R-census` | external; locally only self-citation (the quad chart). Verifying it is a web lookup; submitting to it is human-only |
| Essay13 | `C-seam-nums` | UNVERIFIED | fmam_verify 5.33 us / 4 KiB .aod seal 31.96 us / AoQ1 batch-64 frame 19.61 us |  | `R-census` | 5.33: no receipt (receipted nearby: 336 us for 50 verifies including host, cl:R-fmam-verify); 31.96: fmam burnin b20 cell carries audit_class CONFLICTED; 19.61: written nowhere in fmam (census F01-F03) |
| Essay13 | `C-simd-floors` | UNVERIFIED | scan 64.8 GiB/s with 0 NIF allocs ; 1-core SIMD Mask 26.97 GiB/s ; 12-P-core SIMD Mask ~320+ GiB/s ; PAYLOAD-SUM 64.8-65.6 GiB/s |  | `R-census` | none of 26.97 / 64.8 / 65.6 / 320+ / PAYLOAD-SUM appears in avec (census A01, A04-A06, A09); BENCH_FLOORS mask_min_gbps 75.2-77.9 is a different metric |
| Essay13 | `C-sloc-cap` | RECEIPTED | G1: res:pendingSlocCap <= 6,221 | 6125 at lith ec82e4a, 6119 at lith 7101f96 (cap satisfied both times; the burn-down target of 0 is not reached) | `R-lith-residue`, `R-lith-residue-2` | None |
| Essay13 | `C-stage-sum` | DERIVED | cross-product step budget <= 57 us (6 ns + 340 ns + 18.4 ns + 31.96 us + 19.61 us + 5.33 us) | derivation: 0.006 + 0.340 + 0.0184 + 31.96 + 19.61 + 5.33 us = 57.2644 us (wafer DuckDB 0x0201; the court's python recompute agrees) | `R-wafer-arith` | the SUM holds; the six inputs themselves are unreceipted (cl:C-seam-nums). The sum is 0.2644 us (0.46 %) above the charter's own T_step <= 57 us target - rounding in the essay (court S7.F3) |
| Essay14 | `C-dfma-pass` | UNVERIFIED | J-01..J-06 PASS (Zero-Fastener): 0 allocs, < 25 ns and < 60 ns binds |  | `R-court` | no seam measurement exists; wafer 0x0438 refuses an efficiency index without t_assembly (0xE502, court S2.H6); J-07's PASS_ZERO_FASTENER is declared by a spec for unbuilt code |
| Essay14 | `C-l16-chains` | REFUTED | 2FIs alias in 3 confounding chains / 3 aliased 2FI contrast columns | 7 three-member chains: AB=CE=FG; AC=BE=DG; AD=CG=EF; AE=BC=DF; AF=BG=DE; AG=BF=CD; BD=CF=EG | `R-kernel-doe`, refuted by `R-kernel-doe` | None |
| Essay14 | `C-l16-design` | RECEIPTED | L16 2^(7-3): E=ABC, F=BCD, G=ACD ; resolution IV ; I = ABCE = BCDF = ACDG = ADEF = BDEG = CEFG = ABFG |  | `R-kernel-doe` | kernel 0x0432 == independent python recompute == the TOML matrix == the essay's Elixir generator (court S2.K7-K9, S5.T2-T6, S6.G4-G5) |
| Essay14 | `C-l16-header` | REFUTED | essay-14 header: Taguchi L16 (2^15-11) with I = ABCD = ABFG = CDEFG | the body's 2^(7-3) design has I = ABCE = BCDF = ACDG = ADEF = BDEG = CEFG = ABFG; essay 15 corrected the label, the court confirms the body | `R-kernel-doe`, refuted by `R-kernel-doe` | None |
| Essay14 | `C-qfd-raw` | REFUTED | QFD raw technical scores 280 / 192 / 368 / 298 / 304 / 310 | 280 / 202 / 368 / 308 / 324 / 310 (total 1792): CTQ-2, CTQ-4 and CTQ-5 are each under-stated (by 10, 10 and 20) | `R-kernel-hoq`, refuted by `R-kernel-hoq` | lith's on-disk reticle already carries the kernel values (cl:R-lith-reticle) |
| Essay14 | `C-qfd-weights` | REFUTED | relative weights 16.0 / 11.0 / 21.0 / 17.0 / 17.4 / 17.7 % ; CTQ-6 is the #2 engineering priority ; 27.0 % combined Arrow weight | 15.63 / 11.27 / 20.54 / 17.19 / 18.08 / 17.30 % ; rank #2 is CTQ-5 (72 h soak), #3 CTQ-6 ; Arrow combined 26.9 % | `R-kernel-hoq`, refuted by `R-kernel-hoq` | the essay's weights are consistent with its own wrong raw scores (1752) - the error propagates, it does not cancel |
| Essay14 | `C-soak-72h` | DERIVED | 16 runs x 4.5 h = 72.0 h continuous soak | derivation: 16 x 270 min = 4320 min = 72.0 h (wafer DuckDB 0x0201) | `R-wafer-arith` | None |
| Essay15 | `C-foldover` | REFUTED | a 2-run fold-over probe isolates the offending 2FI pair | a full sign reversal (16 -> 32 runs) keeps the identical defining relation - all 7 words have even length; de-aliasing a chain needs a follow-up fraction with a different defining relation | `R-kernel-doe`, refuted by `R-kernel-doe` | None |
| Essay15 | `C-j07-pass` | NOT-IN-CODE | J-07 PASS (Zero-Fastener): AoQ1 -> SharedArrayBuffer -> DuckDB-Wasm / WebGPU typed views |  | `R-census` | spec only; j07_aoq1_surface.toml declares status = PASS_ZERO_FASTENER for unbuilt code. The underlying full-suite defect is receipted open in ash_surface docs/zod-port/receipts/lane-17.md (Channel.__struct__/0 undefined) |
| Essay15 | `C-mldsa-3309` | RECEIPTED | an ML-DSA-65 raw signature is 3,309 bytes; the 352B trailer binds it detached at lease settlement | assert.equal(sig.sig_bytes, 3309) in fmam's browser court - an assertion in the repo; the suite was not run this session | `R-sig-3309` | None |
| Essay15 | `C-reticle-codes` | REFUTED | the reticle's refusals 0xE538 (scope drift) and 0xE539 (fastener delta) identify their gates | lith refusal.ttl: 0xE538 = FrozenBuildBudgetMiss, 0xE539 = VacuityCourtFailure; the CTQ codes resolve to RefusedBadEnvelope (0xE502), FmamExecutionError (0xE508), ShaclAdmissionDenied (0xE534), ReplayNullifierCollision (0xE536) | `R-court-rerun`, `R-lith-registry`, refuted by `R-lith-registry` | lith's own on-disk reticle carried the same two collisions until lith 7a4055e, which minted 0xE537 ExploitScopeDrift and 0xE53B DfmaFastenerDetected canonical in refusal.ttl (court re-run 2026-12-07, S4.F4). The essay's reticle is unchanged and still collides. Free lith-local codes now: 0xE53C 0xE53D 0xE53E |
| Essay15 | `C-rle-floors` | RECEIPTED | repeated RLE decode hits 74.7-80.6 GiB/s (1 core) | 74.798 / 77.391 / 80.701 GiB/s (decode/repeated, decode_body/repeated, rle_decode/repeated/w4) | `R-avec-floors` | None |
| Essay15 | `C-shacl-nonvacuous` | RECEIPTED | SprintWorkItemShape refuses unbillable scope drift (0xE538) and a positive fastener delta (0xE539) | pyshacl: 2 conformant work items conform, 4 violating items are refused with the stated codes - and an item not typed pplan:Step is never checked (sh:targetClass scope) | `R-court` | None |
| Essay16 | `C-gov-burst` | REFUTED | Factor F (+1): 128 bursty lanes plus a kill storm | dispatch_wave is Enum.map_reduce with a blocking await per lane - concurrency 1 at every factor level (court S6.G7) | `R-court`, refuted by `R-court` | None |
| Essay16 | `C-gov-collabs` | NOT-IN-CODE | the governor executes against unmodified real collaborators (Aleph.ArrowSlab / SeamPipeline / PmuCounter, StarToml, Tai.Ocel2ArrowSink / LaneSupervisor / SeamWorker) |  | `R-court` | 7 of the 9 aliased modules exist in no source file; Tai.ViableCliGovernor (tai bin/viable_cli_governor.exs) and Tai.PortReaper do; tai declares no TOML dependency, so StarToml.decode_file/1 cannot resolve |
| Essay16 | `C-gov-gen` | RECEIPTED | build_l16_orthogonal_array emits the Resolution-IV L16 matrix | extracted verbatim and executed on Elixir 1.19.5 / OTP 28: 16 rows, balanced, equal to the DOE TOML matrix and to kernel 0x0432 | `R-court` | None |
| Essay16 | `C-gov-s2` | REFUTED | System-2 lease reclamation on supervised worker exit via :DOWN monitors | active_monitors is only ever %{} or a Map.pop remainder; dispatch_wave demonitors with [:flush] and deletes the lease inline, so the reclaim branch is unreachable (court S6.G6, predicate self-courted) | `R-court`, refuted by `R-court` | None |
| Essay16 | `C-gov-test` | REFUTED | Chicago-school adversarial verification of the governor | 1 test, 0 negative controls: nothing drives {:fail_closed, _}; the governor also drains :DOWN on a 25 ms receive timeout and reads :erlang.memory(:total) as RSS (court S6.G8-G11) | `R-court`, refuted by `R-court` | None |

Three further claims are recorded against no essay because the next gate depends on them:
`C-lith-ranking` (REFUTED), `C-gates-refresh-atomic` (RECEIPTED) and `C-code-conflict`
(CONTRADICTED: fmam's p999 court and lith's `refusal.ttl` both assign `0xE532..0xE534`).

## 9. Not run here

- The 72-hour soak, any lith build, any governor run: no soak receipt exists in any repo.
- `fmam_verify` timing, seam-latency measurements, the DFMA `J-01..J-07` verdicts: no data.
- Web verification of the SBIR topics and every external statistic ($5k–$10k per $200, 18-to-1,
  35.8 %–74.0 %): externally checkable, unchecked.
- `ash_surface` and `fmam hosts/browser` suites: cited as assertions in the repo, not executed.
- Anything in `~/lith`: the tree belongs to its owner; it was read, not written.

## 10. Reproduction

```
cd ~/ggen/docs/jira/v26.12.6/deliverables
node dflss_kernel_probe.mjs > probe.json                 # wafer ops 0x0415 0x0432 0x043A 0x0438
/usr/bin/python3 dflss_reticle_court.py --probe probe.json --report report.json   # exit 1
python3 dflss_literal_census.py --out census.tsv          # exit 0
cd ~/fmam/ops/claims-model && /usr/bin/python3 -m unittest test_claims_gates -v  # 15 OK
/usr/bin/python3 claims_register_project.py --essays Essay12 Essay13 Essay14 Essay15 Essay16
```

Exit 1 from the court is the honest result while any claim above stands refuted; exit 2 means the
court itself could not run and nothing it printed is evidence.

## 11. Addendum — re-run after lith 7a4055e

The lith owner acted on §4 within hours. `dflss-court-output-rerun-lith-7a4055e.txt` is the same
court re-run against lith `7a4055e` (the reticle file carried uncommitted edits at read time —
in-flight, discounted):

- **Closed:** S4.F4 — the reticle's two shape and ban codes are now `0xE537 ExploitScopeDrift` and
  `0xE53B DfmaFastenerDetected`, both canonical in lith's `refusal.ttl`; the essay's per-CTQ hex
  codes were dropped ("a QFD column is a priority weight, not a refusal"). Free lith-local codes
  are now `0xE53C`, `0xE53D`, `0xE53E`.
- **Open:** S3.K15 — the comment "ranking unchanged" is still in the reticle; the kernel ranks
  CTQ-5 #2 and CTQ-6 #3.
- Everything else is line-for-line identical: 23 pass, 16 refuted, 6 findings, 0 broken or blocked.

The essay's own reticle (`dflss-exploit-27-1.ttl` here) is unchanged and still carries both
collisions — it is the preserved dispatch, not lith's law.

## 12. Addendum 2 — one refutation withdrawn

The lith owner triaged the five findings
(`~/lith/docs/essays/2026-12-07-dflss-court-findings-claims.md`): four confirmed, one refuted as
stated. The refuted one was mine.

**What the first court printed (S7.A2, REFUTED):** CTQ-E1's three limits (`T_step ≤ 57 µs`,
`p99.9/p50 ≤ 2.0`, USL 65 µs) were "jointly satisfiable only if p50 ≤ 32.5 µs", from
2.0 × 57.26 = 114.5 µs > 65 µs.

**Why it is wrong:** `p99.9/p50 ≤ 2.0` is an upper bound on a ratio, not a requirement to use it.
With p50 = 57 µs and p99.9 = 65 µs all three limits hold (ratio 1.140). The three limits are
consistent. What the arithmetic does show is redundancy: the tail may use min(2 × p50, 65), so the
ratio limit is the tighter one only below p50 = 32.5 µs. The first run printed the mirror of that.

**Corrected:** the row is now a finding (S7.F4) with a computed witness (S7.H11), and the court's
count is 23 pass · 15 refuted · 8 findings. In the claims graph `C-ctqe1-limits` is DERIVED (the
witness is its derivation) and a new `C-ctqe1-ratio-dead` carries what the arithmetic shows.
The first run's log is kept unchanged as the record of that run.

The same triage found a second error of mine in §5: the census looked for lith's ERRC lock at the
repo root. It is `docs/errc-lock.toml` and was on disk all along.

**Still open in lith after the triage, one item:** the parenthetical in
`ontology/dflss-exploit-27-1.ttl:9-11` still reads "ranking unchanged" at lith `e2d021f`. The
corrected statement is in `dflss-exploit-2027.ttl:103-107`; the court's S3.K15 keeps firing until
that comment is fixed.

## 13. Addendum 3 — lith closed the last open item

At lith `ac9610a` (on its remote) the parenthetical in `ontology/dflss-exploit-27-1.ttl:9-12` reads
"...and the ranking changed: the essay had CTQ-5 and CTQ-6 swapped". The court's S3.K15 no longer
fires. Fourth run: 23 pass · 14 refuted · 8 findings · 0 broken or blocked
(`dflss-court-output-lith-ac9610a.txt`). Nothing from this court is open in lith.

The owner's follow-up: the first fix (`37de6a6`) had reached only the twin comment in
`dflss-exploit-2027.ttl`; `e7d5393` corrected the copy named above. Their pending-residue cap
ratcheted from 6125 to 6119 in the same wave. They asked where the stage figures behind S7.F3
live, since lith's reticle carries the essay's target but none of the components: they are the
charter's own tolerance-allocation line (deliverable `13`, §5, "Analyze & Design") - 6 ns, 340 ns,
18.4 ns, 31.96 µs, 19.61 µs, 5.33 µs. The sum is DERIVED from essay figures that are themselves
unreceipted (`C-seam-nums`): it is an internal-consistency finding about the essay, not a
measurement.

## See Also

- `13-dflss-exploit-charter.md`, `14-dflss-control-artifacts-qfd-dfma-l16.md`,
  `15-dflss-mechanical-lock-and-reticle.md`, `16-tai-vsm-governor-j07-exec-brief.md` (the subjects)
- `dflss-exploit-27-1.ttl`, `doe_l16_adversarial.toml` (executable copies, as dispatched)
- fmam `6ef055d`: `ops/claims-model/{claims.ttl,claims.shapes.ttl,FIBO-RECEIPT.md}`,
  `docs/refusals.md` §5, `ops/build-physics-lock.toml` O25 / O25-self

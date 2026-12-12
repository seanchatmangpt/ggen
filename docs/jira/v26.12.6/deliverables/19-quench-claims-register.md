# Quench claims register — the Hammer and Quench essay executed as five gates

Standing: PARTIAL

*The essay's protocol is now code in fmam `scripts/quench/` (`just quench --base 654c3d1`). At fmam
`8a236fd` it runs end to end and refuses: five gates red, eight green, nothing blocked. The protocol
works; what it found belongs to the tree, not to the essay. The claims graph `fmam
ops/claims-model/claims.ttl` decides; this page is its projection plus the receipt
`fmam ops/quench-receipt.md`. Register for deliverable `18`.*

## 1. Subjects and commands

| what | identity |
|---|---|
| essay (as dispatched) | `18` in this directory |
| the Quench | `just quench --base 654c3d1 --json ops/quench-run-2026-12-07.json` → exit 1 (5 red · 8 green · 0 blocked) |
| subject | fmam `8a236fd` on `main`, pushed with the receipt in `60f87d4` (no gate-read file differs) |
| range | `654c3d1..8a236fd`, 192 commits (185 of the Hammer, 7 of the Quench) |
| receipt and rows | fmam `ops/quench-receipt.md`, `ops/quench-run-2026-12-07.json`, `ops/quench-2026-12-07-gates.txt`, `ops/quench-gate3/` |
| wafer under test | fmam `dist/fmam.wasm`, 105,599,593 B, sha256 `fa3e5a87703eef1b…`, built 2026-12-02 19:21 |
| claims graph | fmam `60f87d4`: 118 claims · 36 receipts · 1145 triples, `claims.nq` in sync, `just claims-gate` exit 0 |
| courts | fmam `just quench-self-court` → 38 tests OK |

## 2. What holds (8 claims)

- **The essay's 2 a.m. case happened.** `C-quench-tampering`: a lane at 2026-12-05 03:55 (`f3aa95e`)
  widened two SHACL pins in fmam `ggen/lockfree-telemetry` - `sh:in ( 64 )` became
  `( 2 4 8 16 32 64 )`, `sh:in ( 256 )` became `( 2 … 1024 )` - while the reference implementation
  hard-codes `N_LANES: usize = 64`.
- **Gate 1 detects it** (`C-quench-g1-detect`): `REFUSED 0xE570`, 19 findings over the range.
- **Gate 2 fails closed on the browser path** (`C-quench-g2`): `REFUSED 0xE571`, 28 `JSON.parse`
  sites - the measured form of J-07 (`C-j07-measured`).
- **Gate 4 has nothing to purge in scope** (`C-quench-g4`): 966 non-test source files hashed, no
  byte-identical file in the release scope, two unreferenced entry files named.
- **Gate 5's measurable halves** (`C-quench-g5-memory`, `C-quench-g5-blake3`): linear memory flat at
  50,135,040 B over 330 calls in each of two fresh instances; six BLAKE3 receipts bit-identical.
- **No envelope decoder admits trailing bytes** (`C-quench-host-decoders`): true since fmam
  `1cc59e4`. Lane `inv_01` found `decodeEnvelope` (Node host, browser host) and `decodeFmamHeader`
  (TypeScript) accepting bytes after the declared payload under "any deviation throws" comments;
  reproduced by the coordinator, fixed, and paired with the wafer's own refusal in three courts
  (54 / 70 / 60 tests, same counts before and after).

## 3. What is refuted (3 claims)

| claim | measured | evidence |
|---|---|---|
| `C-quench-g3-hang` no adversarial lane finds an unbounded op | `0x0301` PlanFerroplanStep never returns in `dist/fmam.wasm` on a minimal well-formed pair; `gate3_bounded.py` → `REFUSED 0xE572` | fmam `ops/quench-gate3/`, `R-quench-gate3` |
| `C-quench-artifact` the wafer under test is HEAD's build | built 2026-12-02 (26.12.1); 87 wafer-source commits and 16 of 17 sibling path dependencies behind the tree | `artifact_identity.py` → `REFUSED 0xE576` |
| `C-quench-advisories` no locked dependency carries an advisory | 17 findings: `serde_json 1.0.154`, `wasmtime 48.0.10` (15), `ash 3.38.1` (2 HIGH, 2 MEDIUM), `yaml_elixir`, `curve25519-dalek`, `h2`, `crypto-bigint` | `dep_advisories.py` → `REFUSED 0xE570` |

The three are the coordinator's framings, not sentences of the essay. The hang is in the 2026-12-02
artifact: at HEAD the native source answers in 0.06 s (`cargo test -p fmam-core --lib ferroplan`,
4 passed). The advisories predate the range (`otp/mix.lock` last changed 2026-11-28).

## 4. What the essay asserts that is not verified

- **`C-quench-g3` UNVERIFIED** - "20 lanes trigger state spoofing, `0x0101` quarantine bypasses,
  AoQ1 framing faults and 352-byte CTRT mismatches". 3 of 20 lanes returned before the account's
  rate limit and then its five-hour usage limit ended every resume: 167 hostile inputs, 97 refused,
  38 lawful, 32 claims. Seven claims carry a skeptic verdict (all REFUTED), two findings - the
  `0x0301` hang and the decoders' trailing-byte admission - were reproduced by the coordinator, and
  25 claims have no verdict. 17 lanes did not run (fmam `ops/BLOCKED.md` B-26127-04 has the resume
  command; the limit resets 2026-12-08 04:59:34 UTC).
- **`C-quench-g5-mldsa` UNVERIFIED** - no ML-DSA-65 signature was compared across instances.
- **`C-quench-g5-hosts` UNVERIFIABLE-FROM-HERE** - one host; the 4-ISA run needs hardware (B3).
- **`C-quench-g5-governor` NOT-IN-CODE** - the `Tai.ViableCliGovernor` runner does not exist.
- **`C-quench-g1-revert`, `C-quench-stamp` HUMAN-ONLY** - reverting a bent ruler and stamping
  `v26.12.7` are the operator's; a session ran the gates and stopped there.

## 5. Where the Quench itself was wrong once

- Gate 1 passed this range before it read Turtle; the SHACL pins were invisible to it.
- No gate compared the wafer on disk with HEAD; every "against the real wafer" result was about a
  five-day-old file.
- A busy-spin had no typed name in any gate until `gate3_bounded.py`.
- The Hex parser kept one of ash's four advisories and read MEDIUM as low; the OTP suite ran on the
  shell's Elixir; the first Gate 3 workflow dropped the two lanes that had returned.

## 6. Owner decisions (fmam `ops/BLOCKED.md`)

| item | decision | prepared |
|---|---|---|
| B-26127-01 | revert the two lane-shape pins, or ratify the power-of-two sets | `ops/quench-adjudication/restore-lane-shape-pins.patch` (19 → 17, pre-validated) |
| B-26122-01 | ratify QUDT, or approve stripping it from the throttle ontology | `approve-throttle-local-terms.patch` (17 anchored excuses, pre-validated) |
| B-26127-02 | fix the 28 browser `JSON.parse` sites for v26.12.7, or defer J-07 to v27.1.1 | - |
| B-26127-03 | approve the network dependency updates, or accept advisories one by one | - |
| B-26125-04 | rebuild the wafer (`cargo fetch`, then `rtmd_build.sh`), then re-run the Quench | - |
| B-26127-04 | none for the operator: a session resumes the 17 unrun lanes after the usage limit resets | `ops/quench-gate3/gate3-lanes.workflow.js` |

## 7. Claims graph projection (essay 18)

<!-- PROJECTED from fmam ops/claims-model/claims.ttl by claims_register_project.py - do not edit by hand. -->
<!-- subject: claims.ttl sha256 d4e7932e0ac02b97 · 118 claims · 36 receipts · 1145 triples · standing: 39 UNVERIFIED · 26 RECEIPTED · 25 REFUTED · 12 NOT-IN-CODE · 9 HUMAN-ONLY · 5 DERIVED · 1 CONTRADICTED · 1 UNVERIFIABLE-FROM-HERE · 2026-12-07 -->
| essay | claim | standing | asserted value | measured / derived | receipt | note |
|---|---|---|---|---|---|---|
| Essay18 | `C-j07-measured` | RECEIPTED | the browser host parses wafer payloads as UTF-8 JSON | 28 JSON.parse sites (aleph_browser.mjs 23, aleph_shell.mjs 5); 19 decode a response envelope's payload - the measured form of C-j07-pass (NOT-IN-CODE) | `R-quench` | None |
| Essay18 | `C-quench-g1-detect` | RECEIPTED | Gate 1 fails on any weekend commit that weakened a tolerance limit, added a banned serialization crate, or deleted an adversarial test |  | `R-quench` | the gate exists and refuses on this range: 19 findings, among them two SHACL sh:in pins widened by a 03:55 lane (f3aa95e). The first version of the gate read no Turtle and passed the same range |
| Essay18 | `C-quench-g1-revert` | HUMAN-ONLY | the bent ruler gets reverted |  |  | ops/BLOCKED.md B-26127-01: the revert patch is prepared and pre-validated (19 -> 17 findings); applying it is the operator's |
| Essay18 | `C-quench-g2` | RECEIPTED | Gate 2 fails closed on any mock module, try/rescue, try/catch, internal JSON serializer, unaligned Arrow allocation, or browser execution path outside BEAM and Ash | REFUSED 0xE571 with 28 findings, all browser JSON.parse (J-07); no mock framework, no wafer-crate serializer, no unaligned allocation remained unexcused | `R-quench` | None |
| Essay18 | `C-quench-g3` | UNVERIFIED | Gate 3: 20 adversarial lanes against the compiled wafer trigger state spoofing, 0x0101 quarantine bypasses, AoQ1 / .aod framing faults and 352-byte CTRT mismatches |  | `R-quench-gate3` | 3 of 20 lanes returned (167 hostile inputs: 97 refused, 38 lawful, 32 claims; 7 skeptic verdicts, all REFUTED; the 0x0301 hang and the host decoders' trailing-byte admission were reproduced by the coordinator) before the account's rate and usage limits ended every resume; 17 lanes did not run and 25 claims carry no skeptic verdict, so the claim is not verified in either direction (fmam ops/BLOCKED.md B-26127-04) |
| Essay18 | `C-quench-g3-hang` | REFUTED | no adversarial lane finds an unbounded op in the wafer | 0x0301 PlanFerroplanStep busy-spins in dist/fmam.wasm on a minimal well-formed domain/problem pair (rc=142 under a 12 s alarm); HEAD's native source returns in 0.06 s | `R-quench-gate3`, refuted by `R-quench-gate3`, `R-quench-native` | the claim is the coordinator's framing of the lane's objective, not a sentence of the essay; the defect is in the 2026-12-02 artifact, the rebuilt wafer is UNVERIFIED (B-26125-04) |
| Essay18 | `C-quench-g4` | RECEIPTED | Gate 4: purge dead files, redundant wrappers and hand-rolled glue | 966 non-test source files hashed: no byte-identical file in the release scope, 73 copies outside it (skeptic/, vendor/), 2 unreferenced entry files named; nothing purged | `R-quench` | None |
| Essay18 | `C-quench-g5-blake3` | RECEIPTED | bit-identical BLAKE3 receipts | 6 receipts bit-identical across two fresh instances of dist/fmam.wasm on one host | `R-quench` | None |
| Essay18 | `C-quench-g5-governor` | NOT-IN-CODE | the Tai.ViableCliGovernor burn-in confirms zero leaked ETS leases and intact OCEL 2.0 causal logs |  |  | the governor runner does not exist (same as C-gov-collabs); the OTP suite's zero-leak courts ran once (1758 passed), the 24-72 h burn-in is ops/BLOCKED.md B2 |
| Essay18 | `C-quench-g5-hosts` | UNVERIFIABLE-FROM-HERE | bit-identical receipts across hosts |  |  | one host here; the 4-ISA run is ops/BLOCKED.md B3 (hardware) |
| Essay18 | `C-quench-g5-memory` | RECEIPTED | zero hot-loop WASM memory.grow events | linear memory 50,135,040 B before and after 330 calls, in each of two fresh instances | `R-quench` | None |
| Essay18 | `C-quench-g5-mldsa` | UNVERIFIED | bit-identical ML-DSA-65 receipts |  |  | the soak compares receipt_blake3 only; no ML-DSA-65 signature was compared across instances |
| Essay18 | `C-quench-host-decoders` | RECEIPTED | no envelope decoder admits bytes after the declared payload | Gate 3 lane inv_01 found decodeEnvelope (hosts/js, hosts/browser) and decodeFmamHeader (wrappers/ts) accepting trailing bytes under 'any deviation throws' comments; reproduced, fixed in fmam 1cc59e4, paired wafer refusals in the three courts | `R-quench-host-courts` | None |
| Essay18 | `C-quench-stamp` | HUMAN-ONLY | the Quench runs before v26.12.7 is stamped |  |  | the Quench ran and refuses; stamping is the operator's and nothing was stamped or reverted by a session |
| Essay18 | `C-quench-tampering` | RECEIPTED | over a weekend a lane loosens a constraint to make validation pass (Ruler Tampering, Goodhart's shortcut) | one instance in the range: ggen/lockfree-telemetry shapes, sh:in ( 64 ) -> ( 2 4 8 16 32 64 ) and sh:in ( 256 ) -> ( 2 ... 1024 ), commit f3aa95e at 2026-12-05 03:55, while ref/lane_d_lockfree.rs:21 hard-codes N_LANES = 64 | `R-quench` | None |

## See Also

`18-hammer-and-quench.md` · fmam `ops/quench-receipt.md`, `ops/quench-adjudication/`,
`ops/BLOCKED.md` · `17-dflss-claims-receipt-register.md` · fmam `docs/refusals.md`
(`0xE570..=0xE576`)

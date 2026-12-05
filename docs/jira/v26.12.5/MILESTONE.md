# v26.12.5 Milestone Register

Standing: PARTIAL

As-of 2026-12-05. Statuses quoted from sources re-read this lane; no gate was re-run by this
lane. Closure is not claimed for any row. Default standing is UNVERIFIED.

Sources: `docs/jira/v26.11.4/closure/next-wave-seeds.md`, `open-items-register.md`,
`docs/jira/v26.11.4/receipts/wf1-gate-census-2026-12-05.md`, `ops/BLOCKED.md`,
`/Users/sac/arcus/KNOWN_DIVERGENCES.md`, `/Users/sac/cgap/docs/jira/v26.11.4/KNOWN_DIVERGENCES.md`.

## Rows closed (waves 1-3)

Quoted from receipts read this lane; rows without a read receipt are marked UNVERIFIED.

| row | evidence | standing |
|---|---|---|
| S-4 zp15 re-run | census: cgap @ 5432c1a6, `cargo test -p cbmqs-cli --test zp15_foreign_subject_projection_court` rc 0, 5 passed | PASS |
| OI-2 tera census | census: ggen @ 107d44695, rc 0, 3 passed, COURT HELD 13 subjects | PASS |
| guard fix packCount | census: `just guard-pack-count` rc 0, ALIVE 101 == 101 (rf:packCount 102 -> 101) | PASS |
| guard fix schema-parity mirror rule | census: `just guard-ggen-toml-schema-parity` rc 0, 0 mismatches; mutation flips rc=1, restored rc=0 | PASS |
| arcus KD-GA6-3 | `/Users/sac/arcus/KNOWN_DIVERGENCES.md:34` table row: PASS, CLOSED, receipts/w3-emulator-courts-2026-12-05.md rc=0; the row's detail section (line 524) still reads Register-Standing PARTIAL, Disposition OPEN: reconcile | PARTIAL (table/detail disagree) |
| S-9 invariant gates (6/7 PASS, test-isolation-leak the remainder) | wave outcome from dispatch; no receipt read by this lane (census lists S-9 as not run) | UNVERIFIED |
| upgrade_court_test 13/13 | wave outcome from dispatch; no receipt read by this lane | UNVERIFIED |

## Open (waves 1-3 residue)

| id | gate / item | status |
|---|---|---|
| guard-cheat-scan | W3-05, W3-06, W3-07 | OPEN |
| generation-hash-pin | W3-08 | OPEN |
| publish-target | W3-09 | OPEN |
| sparql no-orphan-actions | W3-10 | OPEN |
| pack-proofs EA admission | W3-11 | OPEN |
| pack-e2e-coverage | 22 uncovered packs vs baseline 21 | OPEN |
| guard-publish-standing | timeout | OPEN |
| cargo fmt --all --check | rc 1: 0 diffs in ggen, 44 in uncommitted sibling `/Users/sac/wasm4pm-contracts` | BLOCKED (not ours) |
| human-only items | see `ops/BLOCKED.md` | HUMAN-ONLY |

## Open items

| id | owning files | acceptance gate command | falsifier court | blocker |
|---|---|---|---|---|
| S-1 / B1 publish | `.github/workflows/publish.yml`, `ops/BLOCKED.md` | `cargo publish --locked --dry-run --allow-dirty -p ggen-abb-sbb` (rc 0 in census; waves 2/3 need wave 1 on index) | pre-fix gate refuses on a rehearsal run | HUMAN-ONLY: crates.io trusted publishers, `publish-ggen` reviewers; published state UNVERIFIED |
| CARRY-19 / S-8 tags | marketplace, cgap tags | S-8 at-tag re-verify from clean archive | a qualified pack fails at-tag re-verify | HUMAN-ONLY: tag mint (marketplace, cgap) unminted |
| S-7 re-pin gate | `receipts/s7-repin-gate.md` | S-7 `--check` replay (about 15 min), not run | gate flips on observation-commit-shifted replay | PARTIAL: wire `--check` into CI |
| S-9 gate harness | smalt `gates/common.py` (c94b0143) | run the 7 invariant gates for fresh receipts | `wait_for_port(arm)` timeout | PARTIAL: fresh receipts not produced; UNVERIFIED |
| S-11 lane registry | `scripts/lane_lease_hook.py`, `scripts/lane_slot_map.sh` | lane-lease courts (5 refuse cases rc=1 in census) | commit outside owned globs lands | PARTIAL: `_slot-map.md` absent; HUMAN-ONLY hook install (operator) |
| S-12 receipt lint | `scripts/receipt_lint.py` | `python3 scripts/receipt_lint.py --no-map` (rc 0 in census) | synonym standing FAILs or no-standing passes | PARTIAL: `just lint-receipts` CI job not verified; census consumer outside repo |
| S-6 sed portability | cgap `scripts/verify_v26.10.31.sh` | verify script exit 0 on ubuntu runner | ubuntu run exits non-0 | PARTIAL: not reproducible by grep; ubuntu run not performed |
| S-5 leftover legs | arcus `receipts/zp-19-window-buffer-integration.md` | arcus soak court | 0 B/op row flips | disclosed legs: -race de-skip, cgap census linkage, G7-chain unfenced row |
| OI-3 ZP-22 ML-DSA-65 | `crates/ggen-dsa/` | `cargo test -p ggen-dsa` (rc 0 in census, phase 1 only) | sign-loop court on frozen Receipt shape | PARTIAL_ALIVE: phases 2-5 deferred (SampleInBall/SampleMask, FS-abort sign loop, 2420-B serializer, const-assert fence); no receipt consumer |
| OI-4 rung-7 stress/chaos (zd-79) | `docs/jira/v26.11.3/receipts/` | zd-79 receipt lands | zd-79 receipt file absent | BLOCKED, unassigned |
| smalt test-isolation leak (W2-02..12) | smalt `gates/test_isolation_leak_gate.py` (87 files) | `just leak-court` / `just isolation-court` | gate must refuse a shim leak | UNVERIFIED: 87-file count from dispatch, not re-derived by this lane |
| upgrade_court stale premises (W2-01) | `/Users/sac/ggen/tests/upgrade_court_test.rs` | `cargo test --test upgrade_court_test` | court flips under mutation | UNVERIFIED: owned by W2-01 |
| 57 gates without receipt at HEAD | census `wf1-gate-census-2026-12-05.md` | per-gate foreground run + receipt carrying sha, cmd, rc | gate with no receipt at HEAD | census ran only 11 gates, not all 57; rest UNVERIFIED |
| OI-2 tera census | `crates/ggen-engine/tests/tera_whitespace_census.rs` | `cargo test -p ggen-engine --test tera_whitespace_census` (rc 0, 3 passed) | dual-engine render-diff court | register row says PARTIAL; seeds update says CLOSED: reconcile |

## arcus KD rows OPEN / PARTIAL

Source: `/Users/sac/arcus/KNOWN_DIVERGENCES.md`. Gate for all rows is the court named in the
row; falsifier is the row close condition. Register-Standing quoted, Disposition in parens.

| id | owning files | acceptance gate | falsifier court | blocker |
|---|---|---|---|---|
| KD-1 | cgap `crates/cgap-arrow` | cgap import_arrow read half | Arrow IPC reader court | PARTIAL (PARTIAL): read half open, cgap follow-up |
| KD-G15 | arcus SPSC | optional pinned-core measurement | placement measurement | PARTIAL (CHARTER-OUT) |
| KD-G17 | arcus shm format, smalt | smalt-side seal row | p09 WIR0 court | PARTIAL_ALIVE (OPEN): smalt-side seal row pending |
| KD-GA6-1 | gcp emulator logging | `entries_write.json` court | exclusions/buckets gap court | PARTIAL (OPEN) |
| KD-GA6-2 | gcp emulator monitoring | alertPolicies court | out-of-order write court | UNVERIFIED (OPEN): not yet run |
| KD-GA6-3 | gcp emulator billing | budgets/billingAccounts court | none run | UNVERIFIED (OPEN): not yet run |
| KD-AW7 | `aws_emulator/s3.go` | S3 object-lock court | none | PARTIAL (OPEN): court PENDING |
| KD-AW8 | `aws_emulator/dynamodb*.go` | DynamoDB court | none | PARTIAL (OPEN): PASS receipt absent |
| KD-AW9 | `aws_emulator/mounts.go` | SigV4 combined handler court | none | PARTIAL (OPEN): SigV4 and PASS receipt absent |
| KD-AW12 | aws emulator SQS/SNS/CW | protocol breadth courts | CW alarms/log gap | PARTIAL (OPEN) |
| KD-AX1 | azure emulator | KQL/CSR/HSM courts | none | PARTIAL (OPEN): court PENDING |
| KD-L16-01 | gcp metadata twin | `server_metadata_token_test.go` (PASS 2026-11-16) | cockpit bearer guard | PARTIAL_ALIVE (OPEN): cockpit bearer half unmet |
| KD-L16-02 | gcp pubsub oidc push | `server_oidc_push_test.go` (PASS 2026-11-16) | `pushConfig.oidcToken` parse | PARTIAL_ALIVE (OPEN): oidcToken parsing unmet |

## cgap KD rows

Source: `/Users/sac/cgap/docs/jira/v26.11.4/KNOWN_DIVERGENCES.md`.

| id | owning files | acceptance gate | falsifier court | blocker |
|---|---|---|---|---|
| KD-3 | `crates/cgap-core/src/frame.rs` (ATTESTATION_LEN twin) | surface-gate regeneration removes hand twin | twin still present | Status: OPEN (re-read 2026-12-05 W1-20: still OPEN) |
| KD-4 | `oabi_lookup.rs:36-40` | A19 lands | oabi-lookup UNSUPPORTED(scope) | Status: OPEN (BLOCKED-on-A19) |
| KD-7 | `include/cgap.h` | internal-with-gate or header prototype | `_cgap_p28_invariant_check` question | register carries `CLOSED 2026-12-05 (W3-KD7)` entry (line 132); verify before counting |

## Human-only (not agent-actionable)

- crates.io trusted-publisher registration per crate; `publish-ggen` environment reviewers.
- Tag mint: marketplace and cgap (CARRY-19); any irreversible `cargo publish`.
- Pre-commit hook install for S-11.

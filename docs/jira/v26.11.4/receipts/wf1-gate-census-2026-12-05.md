# wf1 gate census 2026-12-05

Standing: PARTIAL

Gates actually run in the foreground this session; exit codes are un-piped. The scope is
the items below, not all 57 gates in the HEAD-receipt census.

| gate | repo @ sha | command | rc | result |
|---|---|---|---|---|
| S-4 zp15 court | cgap @ 5432c1a6 | cargo test -p cbmqs-cli --test zp15_foreign_subject_projection_court | 0 | 5 passed |
| OI-2 tera census | ggen @ 107d44695 | cargo test -p ggen-engine --test tera_whitespace_census | 0 | 3 passed, COURT HELD 13 subjects |
| ZP-22 ggen-dsa | ggen @ 107d44695 | cargo test -p ggen-dsa | 0 | all suites ok |
| S-12 receipt_lint | ggen @ 107d44695 | python3 scripts/receipt_lint.py --no-map | 0 | 192/192 parse, PASS |
| S-11 lane-lease courts | ggen @ 107d44695 | scripts/lane_lease_hook.py in scratch repo | 0/1x5 | own-path 0; foreign, stale, unknown, orphan, no-id each refuse rc=1 |
| cgap sleep-gate | cgap @ 8626828c | python3 scripts/sleep_gate.py | 0 | 577 files, 0 unclassified |
| arcus gate-sleep | arcus @ 4b3eb10 | python3 scripts/sleep_gate.py | 0 | 1332 go + 217 rig, 0 unclassified |
| cgap receipt lint | cgap working tree | python3 scripts/receipt_standing_lint.py | 0 | 175 files, 0 FAIL |
| arcus gate-receipts | arcus working tree | python3 scripts/receipt_standing_lint.py --check | 0 | 435 files, 0 FAIL, map in sync |
| e2e_pack_workflow_test | ggen @ 25e44465d | cargo test -p ggen-cli-lib --features integration --test e2e_pack_workflow_test | 0 | 28 passed, 0 ignored (ignores already removed by c83a59e21) |
| S-1 publish dry-run | ggen @ 25e44465d | cargo publish --locked --dry-run --allow-dirty -p ggen-abb-sbb / ggen-scip / ggen-config | 0,0,0 | upload aborted by dry run; pins =26.11.5 equal workspace 26.11.5 |
| guard-pack-count | ggen @ e20b70b5c | just guard-pack-count (after rf:packCount 102 -> 101) | 0 | ALIVE 101 == 101 |
| guard-ggen-toml-schema-parity | ggen @ e20b70b5c | just guard-ggen-toml-schema-parity (mirror rule added) | 0 | 0 mismatches; mutation of OntologyAggregate.auto_regen to String flips rc=1; restored rc=0 |
| timeout-check | ggen @ e20b70b5c | just timeout-check | 0 | verified |
| cargo fmt --check | ggen @ e20b70b5c | cargo fmt --all --check | 1 | 0 diffs in ggen; 44 in sibling /Users/sac/wasm4pm-contracts (uncommitted new repo, not ours) |

Before the fixes, arcus failed 22 of 435 (19 duplicate standing lines, 3 audit docs) and cgap 1
of 175 (af-34-perf-audit.md); both repaired by renaming duplicate keys or inserting a standing
quoted from the file's own value, then regenerating the standing map.

Not run: S-9 invariant gates, S-7 --check replay (about 15 min), full-repo just gates;
wave 2/3 publish dry-runs (need wave 1 on the index). Their standing is UNVERIFIED.

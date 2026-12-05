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

Before the fixes, arcus failed 22 of 435 (19 duplicate standing lines, 3 audit docs) and cgap 1
of 175 (af-34-perf-audit.md); both repaired by renaming duplicate keys or inserting a standing
quoted from the file's own value, then regenerating the standing map.

Not run: S-9 invariant gates, S-1 publish rehearsal, S-7 --check replay (about 15 min),
e2e_pack_workflow_test --ignored, full-repo just gates. Their standing is UNVERIFIED.

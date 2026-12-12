#!/usr/bin/env bash
# Controls for validate_benchmark_targets.sh, run under /bin/bash (macOS 3.2 portability):
#   1. empty results dir          -> exit 2, SUBJECT_MISSING, no success line
#   2. empty/garbage result files -> exit 1, no success line (no vacuous pass)
#   3. real criterion sample      -> exit 0, success line
#   4. one sample over target     -> exit 1, "over target", no success line
#   5. good pattern, empty memory -> exit 1 (absence of failure strings is not evidence)
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SCRIPT="$HERE/../validate_benchmark_targets.sh"
RUNNER=/bin/bash

ROOT="$(mktemp -d)"
trap 'rm -rf "$ROOT"' EXIT

fail=0
SUCCESS='All performance targets validated'

# gen_pattern <file> [override_name override_value override_unit]
gen_pattern() {
    local f="$1" on="${2:-}" ov="${3:-}" ou="${4:-}"
    : >"$f"
    local entry name val unit
    for entry in \
        "E0277_simple_fix|12.3|µs" "E0308_simple_fix|12.3|µs" \
        "E0283_simple_fix|12.3|µs" "E0599_simple_fix|12.3|µs" \
        "type_safe_builder_construction|500|ns" "phantom_type_validation|12.3|ns" \
        "trait_bound_resolution|500|ns" "zero_copy_overhead|12.3|ns" \
        "test_fixture_builder_creation|1.2|ms" "setup_teardown|1.2|ms" \
        "test_execution_100ms_target|1.2|ms" "score_calculation|100|µs" \
        "quality_report_generation_100_tests|1.2|ms" "rpn_calculation|500|ns" \
        "distribution_analysis_252_errors|10|µs" "priority_ranking_all_errors|100|µs"; do
        name="${entry%%|*}"; entry="${entry#*|}"
        val="${entry%%|*}"; unit="${entry#*|}"
        if [ "$name" = "$on" ]; then val="$ov"; unit="$ou"; fi
        # Criterion layout: name line, then `time:   [lo estimate hi]`
        # (estimate is the middle value; lo/hi are fixed offsets around it).
        printf '%s\n                        time:   [%s %s %s %s %s %s]\n\n' \
            "$name" "$val" "$unit" "$val" "$unit" "$val" "$unit" >>"$f"
    done
    # The spec form `[12.3 ns 12.5 ns 12.6 ns]` for phantom_type (distinct lo/est/hi).
    if [ "$on" != "phantom_type_validation" ]; then
        sed -i.bak 's/\[12.3 ns 12.3 ns 12.3 ns\]/[12.3 ns 12.5 ns 12.6 ns]/' "$f"
        rm -f "$f.bak"
    fi
}

gen_good_memory() {
    printf 'Zero-copy: 0 bytes allocated\nNo memory leaks detected\n' >"$1"
}
gen_good_regression() {
    printf 'running 3 tests\ntest result: ok. 3 passed; 0 failed\n' >"$1"
}

# run_case <name> <dir> -> sets rc, OUT, ERR
run_case() {
    OUT="$ROOT/$1.out"; ERR="$ROOT/$1.err"
    set +e
    "$RUNNER" "$SCRIPT" "$2" >"$OUT" 2>"$ERR"
    rc=$?
    set -e
}

expect() {
    # expect <case> <condition-description> <command...>
    local case_name="$1" desc="$2"; shift 2
    if ! "$@"; then
        echo "FAIL [$case_name]: $desc" >&2
        fail=1
    fi
}

# Case 1: empty directory
D1="$ROOT/c1"; mkdir -p "$D1"
run_case c1 "$D1"
expect c1 "expected exit 2, got $rc" test "$rc" -eq 2
expect c1 "stderr lacks SUBJECT_MISSING" grep -q '^SUBJECT_MISSING:' "$ERR"
expect c1 "success line printed" sh -c "! grep -q '$SUCCESS' '$OUT'"

# Case 2: garbage/empty files
D2="$ROOT/c2"; mkdir -p "$D2"
touch "$D2/pattern_performance_x.txt" "$D2/memory_profiling_x.txt" "$D2/regression_detection_x.txt"
run_case c2 "$D2"
expect c2 "empty files: expected exit 1, got $rc" test "$rc" -eq 1
expect c2 "success line printed for empty files" sh -c "! grep -q '$SUCCESS' '$OUT'"
D2b="$ROOT/c2b"; mkdir -p "$D2b"
for n in pattern_performance memory_profiling regression_detection; do
    printf 'lorem ipsum time: [garbage]\n\xff\xfe not a benchmark\n' >"$D2b/${n}_x.txt"
done
run_case c2b "$D2b"
expect c2b "garbage files: expected exit 1, got $rc" test "$rc" -eq 1
expect c2b "success line printed for garbage" sh -c "! grep -q '$SUCCESS' '$OUT'"

# Case 3: real criterion sample, everything under target
D3="$ROOT/c3"; mkdir -p "$D3"
gen_pattern "$D3/pattern_performance_x.txt"
gen_good_memory "$D3/memory_profiling_x.txt"
gen_good_regression "$D3/regression_detection_x.txt"
run_case c3 "$D3"
expect c3 "good sample: expected exit 0, got $rc" test "$rc" -eq 0
expect c3 "success line missing" grep -q "$SUCCESS" "$OUT"
expect c3 "bracket residue parsed as value" sh -c "! grep -q 'No data' '$OUT'"

# Case 4: builder construction 5 us vs 1 us target
D4="$ROOT/c4"; mkdir -p "$D4"
gen_pattern "$D4/pattern_performance_x.txt" type_safe_builder_construction 5 µs
gen_good_memory "$D4/memory_profiling_x.txt"
gen_good_regression "$D4/regression_detection_x.txt"
run_case c4 "$D4"
expect c4 "over target: expected exit 1, got $rc" test "$rc" -eq 1
expect c4 "no 'over target' line" grep -q 'over target' "$OUT"
expect c4 "success line printed" sh -c "! grep -q '$SUCCESS' '$OUT'"

# Case 5: good pattern data, empty memory file -> no positive evidence
D5="$ROOT/c5"; mkdir -p "$D5"
gen_pattern "$D5/pattern_performance_x.txt"
: >"$D5/memory_profiling_x.txt"
gen_good_regression "$D5/regression_detection_x.txt"
run_case c5 "$D5"
expect c5 "empty memory: expected exit 1, got $rc" test "$rc" -eq 1
expect c5 "success line printed" sh -c "! grep -q '$SUCCESS' '$OUT'"

if [ "$fail" -ne 0 ]; then
    exit 1
fi
echo "PASS: empty dir->2; empty/garbage->1; real sample->0; over target->1; empty memory->1 (/bin/bash)"

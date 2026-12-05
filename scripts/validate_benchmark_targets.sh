#!/bin/bash
# Validate Benchmark Performance Targets
# Parses Criterion output and verifies all performance targets are met.
# Portable to macOS /bin/bash 3.2 (no associative arrays).
#
# Exit codes: 0 all targets met with positive evidence in every section;
#             1 a target missed, or a section carries no usable data;
#             2 SUBJECT_MISSING (result files absent / tool missing).

set -euo pipefail

# Performance targets in nanoseconds (case lookup: bash 3.2 has no `declare -A`)
target_for() {
    case "$1" in
        # Error fix patterns (<50ms)
        E0277_fix|E0308_fix|E0283_fix|E0599_fix) echo 50000000 ;;
        # Poka-yoke patterns
        builder_construction) echo 1000 ;;   # <1us
        phantom_type) echo 100 ;;            # near-zero
        trait_bound) echo 1000 ;;            # <1us
        zero_copy) echo 100 ;;               # minimal overhead
        # Lean test patterns
        fixture_creation) echo 5000000 ;;    # <5ms
        setup_teardown) echo 10000000 ;;     # <10ms
        test_execution) echo 100000000 ;;    # <100ms
        # Gemba walk patterns
        score_calculation) echo 1000000 ;;   # <1ms
        quality_report) echo 100000000 ;;    # <100ms for 100 tests
        # FMEA patterns
        rpn_calculation) echo 1000 ;;        # <1us
        distribution_analysis) echo 100000 ;; # <100us for 252 errors
        priority_ranking) echo 1000000 ;;    # <1ms
        *) echo "SUBJECT_MISSING: no target for '$1'" >&2; exit 2 ;;
    esac
}

# Colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m'

echo -e "${BLUE}========================================${NC}"
echo -e "${BLUE}Benchmark Target Validation${NC}"
echo -e "${BLUE}========================================${NC}"
echo ""

RESULTS_DIR="${1:-docs/benchmark-results}"
for tool in ls head grep awk sed bc; do
    command -v "$tool" >/dev/null 2>&1 || {
        echo "SUBJECT_MISSING: required tool '$tool' not found; refusing to fake-pass" >&2
        exit 2
    }
done

# `|| true`: under pipefail an empty glob must yield "" (handled below), not abort.
LATEST_PATTERN=$(ls -t "$RESULTS_DIR"/pattern_performance_*.txt 2>/dev/null | head -1 || true)
LATEST_MEMORY=$(ls -t "$RESULTS_DIR"/memory_profiling_*.txt 2>/dev/null | head -1 || true)
LATEST_REGRESSION=$(ls -t "$RESULTS_DIR"/regression_detection_*.txt 2>/dev/null | head -1 || true)

if [ -z "${LATEST_PATTERN:-}" ]; then
    echo "SUBJECT_MISSING: pattern_performance_*.txt benchmark results in $RESULTS_DIR" >&2
    exit 2
fi
if [ -z "${LATEST_MEMORY:-}" ]; then
    echo "SUBJECT_MISSING: memory_profiling_*.txt benchmark results in $RESULTS_DIR" >&2
    exit 2
fi
if [ -z "${LATEST_REGRESSION:-}" ]; then
    echo "SUBJECT_MISSING: regression_detection_*.txt benchmark results in $RESULTS_DIR" >&2
    exit 2
fi

# SECTIONS_RUN counts only sections that parsed at least one real datum.
SECTIONS_RUN=0
EXPECTED_SECTIONS=3

echo -e "${GREEN}Validating benchmark results:${NC}"
echo -e "  Pattern: $LATEST_PATTERN"
echo -e "  Memory: $LATEST_MEMORY"
echo -e "  Regression: $LATEST_REGRESSION"
echo ""

PASS_COUNT=0
FAIL_COUNT=0
WARN_COUNT=0
PATTERN_DATA=0

# Parse the Criterion estimate (middle value of `time: [lo est hi]`) to nanoseconds.
# Prints "0" when nothing parseable is found.
parse_time() {
    local file="$1"
    local pattern="$2"
    local line est value unit

    # -a: Criterion prints "µs" (non-ASCII); BSD grep outside a UTF-8 locale reports
    # such files as "Binary file matches" and drops the line, yielding a false "No data".
    line=$(grep -a -A5 -- "$pattern" "$file" | grep -a -E "time:" | head -1 || true)
    if [ -z "$line" ]; then
        echo "0"
        return
    fi

    # Sample: `time:   [12.3 ns 12.5 ns 12.6 ns]` -> after sed "12.3 ns 12.5 ns 12.6 ns"
    # (6 fields); collect number+unit pairs, take pair 2 of 3 (estimate "12.5 ns"), or the
    # sole pair if exactly 1; any other pair count yields nothing (-> "0", no data).
    est=$(echo "$line" | sed -e 's/.*time:[[:space:]]*//' -e 's/[][]//g' \
        | awk '{ n = 0
                 for (i = 1; i < NF; i++)
                     if ($i ~ /^[0-9]+(\.[0-9]+)?$/ && $(i+1) ~ /^(ns|µs|μs|us|ms|s)$/) {
                         n++; v[n] = $i; u[n] = $(i+1); i++ }
                 if (n == 3) print v[2], u[2]; else if (n == 1) print v[1], u[1] }')
    value=$(echo "$est" | awk '{print $1}')
    unit=$(echo "$est" | awk '{print $2}')

    case "$value" in
        ''|*[!0-9.]*|.|*.*.*) echo "0"; return ;;
    esac

    case "$unit" in
        ns) echo "$value" ;;
        µs|μs|us) echo "$(echo "$value * 1000" | bc)" ;;
        ms) echo "$(echo "$value * 1000000" | bc)" ;;
        s) echo "$(echo "$value * 1000000000" | bc)" ;;
        *) echo "0" ;;
    esac
}

# Format nanoseconds for display
format_time() {
    local ns=$1

    if [ "$(echo "$ns < 1000" | bc)" -eq 1 ]; then
        echo "${ns}ns"
    elif [ "$(echo "$ns < 1000000" | bc)" -eq 1 ]; then
        echo "$(echo "scale=2; $ns / 1000" | bc)us"
    elif [ "$(echo "$ns < 1000000000" | bc)" -eq 1 ]; then
        echo "$(echo "scale=2; $ns / 1000000" | bc)ms"
    else
        echo "$(echo "scale=2; $ns / 1000000000" | bc)s"
    fi
}

# Validate one pattern benchmark; no data is a FAIL.
validate_target() {
    local name="$1"
    local actual_ns="$2"
    local target_ns="$3"
    local actual_fmt target_fmt margin excess

    target_fmt=$(format_time "$target_ns")

    if [ "$(echo "$actual_ns == 0" | bc)" -eq 1 ]; then
        echo -e "${RED}✗ $name: No data${NC}"
        FAIL_COUNT=$((FAIL_COUNT + 1))
        return
    fi

    PATTERN_DATA=$((PATTERN_DATA + 1))
    actual_fmt=$(format_time "$actual_ns")
    if [ "$(echo "$actual_ns <= $target_ns" | bc)" -eq 1 ]; then
        margin=$(echo "scale=1; (($target_ns - $actual_ns) / $target_ns) * 100" | bc)
        echo -e "${GREEN}✓ $name: $actual_fmt (${margin}% under target of $target_fmt)${NC}"
        PASS_COUNT=$((PASS_COUNT + 1))
    else
        excess=$(echo "scale=1; (($actual_ns - $target_ns) / $target_ns) * 100" | bc)
        echo -e "${RED}✗ $name: $actual_fmt (${excess}% over target of $target_fmt)${NC}"
        FAIL_COUNT=$((FAIL_COUNT + 1))
    fi
}

check() {
    # check <display name> <grep pattern> <target key>
    local actual target
    actual=$(parse_time "$LATEST_PATTERN" "$2")
    # exit inside $(...) only ends the subshell; fail fatally at the call site.
    target=$(target_for "$3") || exit 2
    [ -n "$target" ] || { echo "SUBJECT_MISSING: empty target for '$3'" >&2; exit 2; }
    validate_target "$1" "$actual" "$target"
}

echo -e "${BLUE}Performance Target Validation:${NC}"
echo ""

echo -e "${YELLOW}Error Fix Patterns:${NC}"
for pattern in E0277 E0308 E0283 E0599; do
    check "$pattern Fix" "${pattern}_.*_fix" "${pattern}_fix"
done
echo ""

echo -e "${YELLOW}Poka-Yoke Patterns:${NC}"
check "Builder Construction" "type_safe_builder_construction" builder_construction
check "Phantom Type Validation" "phantom_type_validation" phantom_type
check "Trait Bound Resolution" "trait_bound_resolution" trait_bound
check "Zero-Copy Overhead" "zero_copy_overhead" zero_copy
echo ""

echo -e "${YELLOW}Lean Test Patterns:${NC}"
check "Fixture Creation" "test_fixture_builder_creation" fixture_creation
check "Setup/Teardown" "setup_teardown" setup_teardown
check "Test Execution (10 tests)" "test_execution_100ms_target" test_execution
echo ""

echo -e "${YELLOW}Gemba Walk Patterns:${NC}"
check "Score Calculation" "score_calculation" score_calculation
check "Quality Report (100 tests)" "quality_report_generation_100_tests" quality_report
echo ""

echo -e "${YELLOW}FMEA Patterns:${NC}"
check "RPN Calculation" "rpn_calculation" rpn_calculation
check "Distribution Analysis (252 errors)" "distribution_analysis_252_errors" distribution_analysis
check "Priority Ranking" "priority_ranking_all_errors" priority_ranking
echo ""

if [ "$PATTERN_DATA" -ge 1 ]; then
    SECTIONS_RUN=$((SECTIONS_RUN + 1))
else
    echo -e "${RED}✗ Pattern performance: no parseable Criterion data${NC}"
fi

# Memory profiling: positive evidence required.
echo -e "${YELLOW}Memory Profiling:${NC}"
MEMORY_DATA=0

zc_line=$(grep -E "Zero-copy: [0-9]+ bytes allocated" "$LATEST_MEMORY" 2>/dev/null | head -1 || true)
if [ -n "$zc_line" ]; then
    MEMORY_DATA=$((MEMORY_DATA + 1))
    zc_bytes=$(echo "$zc_line" | sed -e 's/.*Zero-copy: \([0-9][0-9]*\) bytes allocated.*/\1/')
    if [ "$zc_bytes" -eq 0 ]; then
        echo -e "${GREEN}✓ Zero-copy pattern: No allocations detected${NC}"
        PASS_COUNT=$((PASS_COUNT + 1))
    else
        echo -e "${YELLOW}⚠ Zero-copy pattern: $zc_bytes bytes allocated, review${NC}"
        WARN_COUNT=$((WARN_COUNT + 1))
    fi
else
    echo -e "${RED}✗ Zero-copy pattern: no 'Zero-copy: N bytes allocated' result${NC}"
    FAIL_COUNT=$((FAIL_COUNT + 1))
fi

if grep -q "Memory leak detected!" "$LATEST_MEMORY" 2>/dev/null; then
    MEMORY_DATA=$((MEMORY_DATA + 1))
    echo -e "${RED}✗ Memory leak detection: FAILED${NC}"
    FAIL_COUNT=$((FAIL_COUNT + 1))
elif grep -Eiq "no memory leaks?|0 leaks?|leaks?: (none|0)" "$LATEST_MEMORY" 2>/dev/null; then
    MEMORY_DATA=$((MEMORY_DATA + 1))
    echo -e "${GREEN}✓ Memory leak detection: No leaks found${NC}"
    PASS_COUNT=$((PASS_COUNT + 1))
else
    echo -e "${RED}✗ Memory leak detection: no positive leak-check marker${NC}"
    FAIL_COUNT=$((FAIL_COUNT + 1))
fi
echo ""
if [ "$MEMORY_DATA" -ge 1 ]; then
    SECTIONS_RUN=$((SECTIONS_RUN + 1))
fi

# Regression detection: positive evidence required.
echo -e "${YELLOW}Regression Detection:${NC}"
if grep -Eiq "assertion.*failed|test result: FAILED" "$LATEST_REGRESSION" 2>/dev/null; then
    SECTIONS_RUN=$((SECTIONS_RUN + 1))
    echo -e "${RED}✗ Regression detected: Performance targets exceeded${NC}"
    FAIL_COUNT=$((FAIL_COUNT + 1))
elif grep -Eiq "test result: ok\.|[1-9][0-9]* passed|no regressions? detected|all targets met" \
        "$LATEST_REGRESSION" 2>/dev/null; then
    SECTIONS_RUN=$((SECTIONS_RUN + 1))
    echo -e "${GREEN}✓ No regressions detected: All targets met${NC}"
    PASS_COUNT=$((PASS_COUNT + 1))
else
    echo -e "${RED}✗ Regression detection: no recognizable success marker or result${NC}"
    FAIL_COUNT=$((FAIL_COUNT + 1))
fi
echo ""

# Summary
echo -e "${BLUE}========================================${NC}"
echo -e "${BLUE}Validation Summary${NC}"
echo -e "${BLUE}========================================${NC}"
echo ""
echo -e "${GREEN}Passed: $PASS_COUNT${NC}"
echo -e "${YELLOW}Warnings: $WARN_COUNT${NC}"
echo -e "${RED}Failed: $FAIL_COUNT${NC}"
echo "Sections with data: $SECTIONS_RUN of $EXPECTED_SECTIONS"
echo ""

if [ "$SECTIONS_RUN" -ne "$EXPECTED_SECTIONS" ]; then
    echo -e "${RED}✗ No data: only $SECTIONS_RUN of $EXPECTED_SECTIONS sections parsed${NC}" >&2
    exit 1
fi

if [ "$FAIL_COUNT" -eq 0 ]; then
    echo -e "${GREEN}✓ All performance targets validated successfully!${NC}"
    exit 0
else
    echo -e "${RED}✗ Some performance targets were not met${NC}"
    exit 1
fi

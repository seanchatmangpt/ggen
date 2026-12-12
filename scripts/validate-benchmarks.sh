#!/usr/bin/env bash
set -euo pipefail

# scripts/validate-benchmarks.sh
# Verify benchmarks compile and run

echo "### Validating Benchmarks"
echo ""

# Check if Criterion is installed
echo "#### Checking Criterion installation..."
if ! cargo search criterion --limit 1 | grep -q "criterion"; then
    echo "⚠️  WARNING: Criterion not in search (may need features)"
fi

# List all benchmark files
BENCH_FILES=(
    "benches/a2a_bench.rs"
    "benches/async_runtime_benchmarks.rs"
    "benches/backpressure_bench.rs"
    "benches/canonical_bench.rs"
    "benches/cli_startup_performance.rs"
    "benches/comprehensive_slo_benchmarks.rs"
    "benches/ggen_benchmarks.rs"
    "benches/jidoka_bench.rs"
    "benches/mcp_a2a_benchmarks.rs"
    "benches/packet_bench.rs"
)

echo "Found ${#BENCH_FILES[@]} benchmark files"
echo ""

# Try to compile and run each benchmark
PASSED=0
FAILED=0

for bench in "${BENCH_FILES[@]}"; do
    bench_name=$(basename "$bench" .rs)
    echo -n "Testing $bench_name... "

    # Extract bench name from Cargo.toml or try generic build
    # Capture first: `cmd | grep -q` under pipefail can return 141 (SIGPIPE)
    bench_out=$(timeout 60s cargo bench --bench "$bench_name" -- --nocapture 2>&1 || true)
    if grep -q "running" <<<"$bench_out"; then
        echo "✅"
        PASSED=$((PASSED + 1))
    else
        echo "❌ (may need specific feature flags or runtime deps)"
        FAILED=$((FAILED + 1))
    fi
done

echo ""
echo "**Results:**"
echo "- Passed: $PASSED"
echo "- Failed: $FAILED"

# Exit taxonomy: 0 pass, 1 failed/vacuous
if [ $((PASSED + FAILED)) -eq 0 ]; then
    echo "❌ No benchmarks were run (vacuous)"
    exit 1
fi
[ "$FAILED" -eq 0 ] || exit 1
exit 0

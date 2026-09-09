#!/usr/bin/env bash
#
# Two-pass test suite measurement.
#
# `mix test --slowest N` silently enables --trace, which forces max_cases: 1 and
# runs the whole suite serially. The run that tells you *which* tests are slow is
# therefore useless for measuring wall time, so timings and rankings have to come
# from separate passes:
#
#   pass 1  plain `mix test`  -> the real wall time and the async/sync split
#   pass 2  `--slowest N`     -> per-test rankings (serial; ignore its wall time)
#
# Both are appended to tmp/test_measurements.log so a change can be compared
# against the runs before it.
#
# Usage: scripts/measure_test_suite.sh [label] [slowest_n]

set -euo pipefail

cd "$(dirname "$0")/.."

label="${1:-$(git rev-parse --short HEAD 2>/dev/null || echo working-tree)}"
slowest_n="${2:-25}"
log="tmp/test_measurements.log"
mkdir -p tmp

# Compile first so neither pass charges compilation to its wall time.
MIX_ENV="test" mix compile >/dev/null

{
  echo "=============================================================="
  echo "label:   $label"
  echo "date:    $(date -Is)"
  echo "machine: $(nproc) schedulers"
} | tee -a "$log"

start=$(date +%s.%N)
plain=$(mix test --color 2>&1)
end=$(date +%s.%N)

{
  echo "--- pass 1: plain run (authoritative wall time) ---"
  awk -v s="$start" -v e="$end" 'BEGIN { printf "wall:    %.1fs\n", e - s }'
  echo "$plain" | grep -E '^(Finished in|Running ExUnit|Result:|[0-9]+ (test|doctest))' || true
} | tee -a "$log"

{
  echo "--- pass 2: --slowest $slowest_n (SERIAL, wall time not comparable) ---"
  mix test --slowest "$slowest_n" --color 2>&1 | sed -n "/slowest/,\$p" | grep -vE '^\s*$' || true
  echo
} | tee -a "$log"

echo "appended to $log"

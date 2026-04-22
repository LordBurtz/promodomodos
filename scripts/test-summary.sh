#!/usr/bin/env bash
# Runs every sheet's test suite and prints a per-sheet pass/total summary
# Usage: scripts/test-summary.sh

set -u

sheets=(u02 u03 u04 u05 u06 u07 u08 u09 u10 u11 u12 u13)

echo
echo "===== Summary ====="

for s in "${sheets[@]}"; do
  out=$(cabal test "$s" --test-show-details=streaming 2>&1 || true)
  line=$(echo "$out" | grep -E '^[0-9]+ examples?,' | tail -n 1)
  if [ -z "$line" ]; then
    printf '%s\n' "$s: build/compile error"
    continue
  fi
  total=$(echo "$line" | awk '{print $1}')
  fails=$(echo "$line" | awk '{print $3}')
  pending=$(echo "$line" | grep -oE '[0-9]+ pending' | awk '{print $1}')
  pending=${pending:-0}
  passed=$((total - fails - pending))
  printf '%s\n' "$s: passed $passed / $total"
done

#!/usr/bin/env bash



set -u

cd "$(dirname "$0")/.."
YACK=${1:-./yack}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

fail() { echo "FAIL profile: $1"; exit 1; }

"$YACK" build --profile --release test/profile_work.yack "$TMP/work" \
    >"$TMP/build.log" 2>&1 || { cat "$TMP/build.log"; fail "build"; }

"$TMP/work" >"$TMP/out.txt" 2>"$TMP/profile.txt" || fail "run"
[ "$(cat "$TMP/out.txt")" = "6000006" ] || fail "program output"

grep -q '^function  *calls' "$TMP/profile.txt" || fail "missing header"
grep -q 'busy' "$TMP/profile.txt" || fail "busy missing"
grep -q 'helper' "$TMP/profile.txt" || fail "helper missing"


helper_calls=$(awk '$1 == "helper" { print $2 }' "$TMP/profile.txt")
[ "$helper_calls" = "3" ] || fail "helper calls: $helper_calls"


busy_ms=$(awk '$1 == "busy" { print $3 }' "$TMP/profile.txt")
helper_ms=$(awk '$1 == "helper" { print $3 }' "$TMP/profile.txt")
awk -v busy="$busy_ms" -v helper="$helper_ms" \
    'BEGIN { exit !(busy + 0 > helper + 0) }' ||
    fail "busy ($busy_ms ms) should exceed helper ($helper_ms ms)"


grep -q '100.00%' "$TMP/profile.txt" || fail "total is not 100%"


"$YACK" llvm --release test/profile_work.yack >"$TMP/plain.ll" 2>/dev/null ||
    fail "llvm"
grep -q 'yack_prof' "$TMP/plain.ll" && fail "profiler leaked into a plain build"

echo "profile ok"

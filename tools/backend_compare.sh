#!/usr/bin/env bash
set -euo pipefail

NORMALIZE=0
if [ "${1:-}" = "--normalize" ]; then NORMALIZE=1; shift; fi
if [ $# -ne 2 ]; then
  echo "usage: $0 [--normalize] <base-dir> <new-dir>" >&2
  exit 2
fi
BASE=$1
NEW=$2
HERE=$(cd "$(dirname "$0")" && pwd)

list_files() {
  (cd "$1" && find . -type f ! -name VERSION | LC_ALL=C sort)
}

view() {
  if [ "$NORMALIZE" -eq 1 ] && [[ $1 == *.llvm.out ]]; then
    node "$HERE/llvm_normalize.mjs" <"$1"
  else
    cat "$1"
  fi
}

TOTAL=0
SHOWN=0

BASE_LIST=$(list_files "$BASE")
NEW_LIST=$(list_files "$NEW")
ONLY_BASE=$(comm -23 <(printf '%s\n' "$BASE_LIST") <(printf '%s\n' "$NEW_LIST") | sed '/^$/d' || true)
ONLY_NEW=$(comm -13 <(printf '%s\n' "$BASE_LIST") <(printf '%s\n' "$NEW_LIST") | sed '/^$/d' || true)
if [ -n "$ONLY_BASE" ] || [ -n "$ONLY_NEW" ]; then
  n1=$(printf '%s' "$ONLY_BASE" | grep -c . || true)
  n2=$(printf '%s' "$ONLY_NEW" | grep -c . || true)
  echo "file sets differ: $n1 only in base, $n2 only in new"
  TOTAL=$((TOTAL + n1 + n2))
fi

COMMON=$(comm -12 <(printf '%s\n' "$BASE_LIST") <(printf '%s\n' "$NEW_LIST") | sed '/^$/d' || true)
while IFS= read -r rel; do
  [ -n "$rel" ] || continue
  a="$BASE/$rel"
  b="$NEW/$rel"
  if cmp -s "$a" "$b"; then continue; fi
  if [ "$NORMALIZE" -eq 1 ] && [[ $rel == *.llvm.out ]]; then
    if cmp -s <(view "$a") <(view "$b"); then continue; fi
    d=$(diff -u --label "base:$rel" --label "new:$rel" <(view "$a") <(view "$b") || true)
  else
    d=$(diff -u --label "base:$rel" --label "new:$rel" "$a" "$b" || true)
  fi
  TOTAL=$((TOTAL + 1))
  if [ "$SHOWN" -lt 3 ]; then
    SHOWN=$((SHOWN + 1))
    echo "--- differing file $SHOWN: $rel"
    printf '%s\n' "$d" | sed -n '1,12p'
  fi
done <<<"$COMMON"

if [ "$TOTAL" -eq 0 ]; then
  mode=strict
  [ "$NORMALIZE" -eq 1 ] && mode=normalized
  echo "no difference ($mode mode: $BASE vs $NEW)"
  exit 0
fi
echo "$TOTAL difference(s) in total"
exit 1

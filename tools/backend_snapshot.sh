#!/usr/bin/env bash
set -euo pipefail

if [ $# -ne 2 ]; then
  echo "usage: $0 <yack-binary> <out-dir>" >&2
  exit 2
fi

BIN=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
OUT=$(mkdir -p "$2" && cd "$2" && pwd)
ROOT=$(cd "$(dirname "$0")/.." && pwd)
export BIN OUT ROOT

NAMES=(memory_heap memory_stack stack_poison stack_inline_off stack_trace_alloc
       heap_arena_off heap_no_reuse heap_debug_alloc)
FLAGS=("--memory=heap" "--memory=stack" "--memory=stack --arena-debug=poison"
       "--memory=stack --inline-data=off" "--memory=stack --trace-alloc"
       "--memory=heap --arena=off" "--memory=heap --no-reuse"
       "--memory=heap --debug-alloc")
CMDS=(llvm ir)

run_one() {
  local name=$1 flags=$2 cmd=$3 file=$4
  local dest="$OUT/$name/$file.$cmd"
  mkdir -p "$(dirname "$dest")"
  local rc=0
  cd "$ROOT"
  (ulimit -v 4000000; timeout 30 "$BIN" $flags "$cmd" "$file") \
    >"$dest.out" 2>"$dest.err" || rc=$?
  sed -i "s#$ROOT#<root>#g" "$dest.err"
  echo "$rc" >"$dest.code"
}
export -f run_one

DIRS=()
for d in lib test examples bench zoo; do
  [ -d "$ROOT/$d" ] && DIRS+=("$d")
done

for name in "${NAMES[@]}"; do rm -rf "${OUT:?}/$name"; done
rm -f "$OUT/VERSION"
"$BIN" version >"$OUT/VERSION" 2>&1 || true

[ ${#DIRS[@]} -gt 0 ] || { echo "no corpus directories under $ROOT" >&2; exit 1; }
mapfile -d '' -t FILES < <(cd "$ROOT" && find "${DIRS[@]}" -name '*.yack' -print0 | LC_ALL=C sort -z)

XARGS=/usr/bin/xargs
[ -x "$XARGS" ] || XARGS=xargs
start=$(date +%s)
{
  for i in "${!NAMES[@]}"; do
    for cmd in "${CMDS[@]}"; do
      for file in "${FILES[@]}"; do
        printf '%s\0%s\0%s\0%s\0' "${NAMES[$i]}" "${FLAGS[$i]}" "$cmd" "$file"
      done
    done
  done
} | "$XARGS" -0 -n 4 -P 8 bash -c 'run_one "$@"' _

echo "snapshot: $(find "$OUT" -name '*.code' | wc -l) calls in $(( $(date +%s) - start )) s -> $OUT"

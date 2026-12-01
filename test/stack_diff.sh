#!/usr/bin/env bash













set -u

ulimit -c 0 2>/dev/null || true
cd "$(dirname "$0")/.."

YACK=${YACK:-./yack}
JOBS=${JOBS:-6}


MAX_SKIPS=${STACK_DIFF_MAX_SKIPS:-0}
OUT=${1:-$(mktemp -d "${TMPDIR:-/tmp}/stack-diff.XXXXXX")}
shift || true
EXTRA="$*"
mkdir -p "$OUT/bin"

OUT=$(realpath "$OUT")
RESULTS="$OUT/results.tsv"
: >"$RESULTS"













KNOWN_FAIL="
"










STACK_REJECT_ALLOW="
test/callback_convention_lambda_ok.yack
test/thread_spawn_closure.yack
test/thread_spawn_loop.yack
test/alloc/thread_leak.yack
"



















































EXCLUDE_RE='^(test/reject/|test/borrow/reject_)|server|http|alpage|socket|net_|/net/|listen|examples/webapp/src/smoke\.yack|test/alloc/stdlib_ffi_time_random\.yack|^test/nll/reject/|^test/sql/(close_twice|close_with_open_stmt|forgot_close|forgot_finalize|use_after_close)\.yack$|^test/ssa/trap/|^test/borrow_literal_hint\.yack$|^test/stack_array_inline_store\.yack$|^bench/string_char_at/builtin\.yack$|^examples/webapp/src/main\.yack$|^test/stack/grow_threads\.yack$'










POISON_KNOWN_FAIL="
examples/pattern_string.yack POISON heap=0 stack=1
test/stack/deep_recursion.yack POISON heap=0 stack=1
test/stack/root_bound_map_key.yack POISON heap=0 stack=1
"
case " $EXTRA " in
  *--arena-debug=poison*) KNOWN_FAIL="$KNOWN_FAIL
$POISON_KNOWN_FAIL" ;;
esac

one() {
  f=$1
  n=$(printf '%s' "$f" | tr '/' '_' | sed 's/\.yack$//')
  b="$OUT/bin/$n"
  if ! timeout 60 "$YACK" build "$f" "$b.heap" >"$b.heap.log" 2>&1; then
    printf 'skip_heapbuild\t%s\n' "$f"
    return
  fi
  ( cd "$(dirname "$f")" && timeout 10 "$b.heap" </dev/null \
      >"$b.heap.out" 2>"$b.heap.err" )
  hs=$?
  if [ "$hs" -eq 124 ]; then
    printf 'skip_heaptimeout\t%s\n' "$f"
    return
  fi
  if ! timeout 60 "$YACK" build --memory=stack $EXTRA "$f" "$b.stack" \
       >"$b.stack.log" 2>&1; then
    if grep -q 'E07' "$b.stack.log" || grep -q 'E0525' "$b.stack.log"; then
      printf 'stack_reject\t%s\n' "$f"
    else
      codes=$(grep -oE 'E0[0-9][0-9][0-9]' "$b.stack.log" | sort -u |
              tr '\n' ',' | sed 's/,$//')
      printf 'STACK_BUILD_FAIL\t%s\tbuild=%s\n' \
        "$f" "${codes:-none}"
    fi
    return
  fi
  ( cd "$(dirname "$f")" && timeout 20 "$b.stack" </dev/null \
      >"$b.stack.out" 2>"$b.stack.err" )
  ss=$?
  if [ "$hs" -ne "$ss" ]; then
    printf 'STATUS\t%s\theap=%s stack=%s\n' "$f" "$hs" "$ss"
    return
  fi
  if ! cmp -s "$b.heap.out" "$b.stack.out"; then
    h=$(sha256sum <"$b.heap.out" | cut -c1-16)
    s=$(sha256sum <"$b.stack.out" | cut -c1-16)
    printf 'OUTPUT\t%s\tout=%s/%s\n' "$f" "$h" "$s"
    return
  fi
  printf 'ok\t%s\n' "$f"
}
export -f one
export YACK OUT EXTRA




all=$(find examples bench letsgo zoo tutorial test -name '*.yack' -print |
      xargs -d '\n' -r grep -l '^ *fun main' 2>/dev/null | sort)
mapfile -t files < <(printf '%s\n' "$all" | grep -Ev "$EXCLUDE_RE" | grep -v '^$')
excluded=$(awk -v all="$(printf '%s\n' "$all" | grep -c .)" \
                 -v run="${#files[@]}" 'BEGIN { print all - run }')
printf 'stack_diff: %s program(s) with main, %s excluded by EXCLUDE_RE, %s run\n' \
  "$(printf '%s\n' "$all" | grep -c .)" "$excluded" "${#files[@]}"
if [ "${#files[@]}" -eq 0 ]; then
  echo "stack_diff: no program found (wrong directory?)" >&2
  exit 1
fi
printf '%s\n' "${files[@]}" |
  xargs -d '\n' -P "$JOBS" -I{} bash -c 'one "$@"' _ {} >>"$RESULTS"

class_of() {
  awk -F'\t' -v p="$1" 'p != "" && $2 == p { print $1 }' "$RESULTS"
}

signature_of() {
  awk -F'\t' -v p="$1" 'p != "" && $2 == p { print $3; exit }' "$RESULTS"
}

failed=0
while read -r path step observed; do

  [ -n "$path" ] || continue
  observed=${observed:-SEED}
  cls=$(class_of "$path")
  case "$cls" in
    STATUS|STACK_BUILD_FAIL|OUTPUT)
      actual=$(signature_of "$path")
      if [ "$observed" = "SEED" ]; then
        printf 'SEED %-56s %s: set signature to %s\n' "$path" "$step" "$actual"
        failed=1
      elif [ "$actual" = "$observed" ]; then
        printf 'xfail %-56s %s (%s)\n' "$path" "$step" "$observed"
      else
        printf 'CHANGED %-54s %s: expected [%s], observed [%s]\n' \
          "$path" "$step" "$observed" "$actual"
        failed=1
      fi
      ;;
    '')
      printf 'MISSING %-54s (not run: check the exclusion list)\n' "$path"
      failed=1 ;;
    ok)
      printf 'FIXED %-56s passed: remove it from KNOWN_FAIL\n' "$path"
      failed=1 ;;
    *)
      printf 'CHANGED %-54s %s: reclassify it in KNOWN_FAIL\n' "$path" "$cls"
      failed=1 ;;
  esac
done <<<"$KNOWN_FAIL"

unexpected=$(awk -F'\t' '$1 == "STATUS" || $1 == "OUTPUT" ||
    $1 == "STACK_BUILD_FAIL" { print }' "$RESULTS" |
  while IFS=$'\t' read -r cls path rest; do
    known=$(printf '%s\n' "$KNOWN_FAIL" |
            awk -v p="$path" 'p != "" && NF && $1 == p' | wc -l)
    [ "$known" -eq 0 ] && printf '%s\t%s\t%s\n' "$cls" "$path" "$rest"
  done)
if [ -n "$unexpected" ]; then
  printf '%s\n' "$unexpected" | sed 's/^/FAIL /'
  failed=1
fi


rejects=$(awk -F'\t' '$1 == "stack_reject" { print $2 }' "$RESULTS")
reject_count=0
allowed_count=0
while IFS= read -r path; do
  [ -n "$path" ] || continue
  reject_count=$((reject_count + 1))


  if [ -n "$path" ] &&
     printf '%s\n' "$STACK_REJECT_ALLOW" |
       grep -v '^[[:space:]]*$' | grep -qxF -- "$path"; then
    printf 'E07 reject (allowed) %-36s\n' "$path"
    allowed_count=$((allowed_count + 1))
  else
    printf 'FAIL unexpected E07 reject: %s\n' "$path"
    failed=1
  fi
done <<<"$rejects"
printf '  stack_reject: %s total, %s allowlisted\n' \
  "$reject_count" "$allowed_count"



hb=$(awk -F'\t' '$1 == "skip_heapbuild" { n++ } END { print n+0 }' "$RESULTS")
ht=$(awk -F'\t' '$1 == "skip_heaptimeout" { n++ } END { print n+0 }' "$RESULTS")
skips=$((hb + ht))
printf '  skips: %s heapbuild + %s heaptimeout = %s (max %s)\n' \
  "$hb" "$ht" "$skips" "$MAX_SKIPS"
if [ "$skips" -gt "$MAX_SKIPS" ]; then
  printf 'stack differential FAILED: %s skips > STACK_DIFF_MAX_SKIPS=%s\n' \
    "$skips" "$MAX_SKIPS" >&2
  failed=1
fi

printf '\n%s\n' "----------------------------------------------------------------"
cut -f1 "$RESULTS" | sort | uniq -c | sed 's/^/  /'
printf '  results: %s\n' "$RESULTS"
if [ "$failed" -ne 0 ]; then
  printf '\nstack differential FAILED\n'
  exit 1
fi
printf '\nstack differential passed\n'

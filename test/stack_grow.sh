#!/usr/bin/env bash











set -u

cd "$(dirname "$0")/.."

YACK=${YACK:-./yack}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
failed=0





NO_CORE_SO=
if cc -shared -fPIC -O2 -o "$TMP/no-core.so" test/no_core.c \
     >"$TMP/no-core.log" 2>&1; then
  NO_CORE_SO=$TMP/no-core.so
fi

fail() {
  printf 'FAIL %s\n' "$1"
  shift
  [ "$#" -eq 0 ] || printf '     %s\n' "$@"
  failed=1
}

pass() {
  printf 'ok   %s\n' "$1"
}


build() {
  local name=$1
  shift
  local source=$1
  shift
  if ! timeout 180 "$YACK" build --memory=stack "$@" \
       "$source" "$TMP/$name" >"$TMP/$name.build" 2>&1; then
    fail "$name" "build: $(tail -n 3 "$TMP/$name.build")"
    return 1
  fi
  return 0
}

capped() {
  bash -c 'ulimit -v 4000000; exec "$1"' _ "$1" 2>"$2"
}



run_no_core() {
  if [ -n "$NO_CORE_SO" ]; then
    LD_PRELOAD="$NO_CORE_SO" "$@"
  else
    ( ulimit -c 0 2>/dev/null; exec "$@" )
  fi
}

expect_run() {
  local name=$1 source=$2 expected=$3
  shift 3
  build "$name" "$source" "$@" || return
  local output status
  output=$(capped "$TMP/$name" "$TMP/$name.err")
  status=$?
  if [ "$status" -eq 0 ] && [ "$output" = "$expected" ]; then
    pass "$name"
  else
    fail "$name" "exit $status, got [$output], want [$expected]" \
      "$(tail -n 3 "$TMP/$name.err")"
  fi
}

expect_abort() {
  local name=$1 source=$2 reserve=$3 message=$4
  build "$name" "$source" --arena-reserve="$reserve" || return
  local output status
  output=$(run_no_core bash -c 'ulimit -v 4000000; exec "$1"' _ "$TMP/$name" 2>&1)
  status=$?
  if [ "$status" -ne 0 ] && printf '%s' "$output" | grep -qF "$message"; then
    pass "$name"
  else
    fail "$name" "exit $status, output [$output], want [$message]"
  fi
}



expect_run grow_list_big test/stack/grow_list_big.yack 4500001500000
expect_run grow_two_lists test/stack/grow_two_lists.yack 9000003000000



expect_run grow_nested test/stack/grow_nested.yack 9375003750000
expect_run grow_churn test/stack/grow_churn.yack 25000010000000
expect_run grow_reuse_big test/stack/grow_reuse_big.yack 4500004500000




if command -v strace >/dev/null 2>&1; then
  if ! timeout 300 strace -f -e trace=mmap -o "$TMP/churn.mmaps" \
       bash -c 'ulimit -v 4000000; exec "$1"' _ "$TMP/grow_churn" >/dev/null 2>&1
  then
    fail grow_churn_mmaps "strace run failed"
  else
    maps=$(grep -c 'mmap' "$TMP/churn.mmaps")
    if [ "$maps" -le 64 ]; then
      pass "grow_churn_mmaps ($maps mmap)"
    else
      fail grow_churn_mmaps "$maps mmap for 8 rounds: spare not reused"
    fi
  fi
fi



expect_abort grow_cap test/stack/grow_list_big.yack 8M \
  "activation stack exhausted"
expect_abort grow_deep test/stack/grow_deep.yack 8M \
  "activation stack exhausted"



build grow_threads test/stack/grow_threads.yack || true
if [ -x "$TMP/grow_threads" ]; then
  output=$(capped "$TMP/grow_threads" "$TMP/grow_threads.err" | grep . | sort -n)
  status=$?
  expected=$(for i in 0 1 2 3 4 5 6 7 8 9; do
               printf '%s:20000100000\n' "$i"
             done | sort -n)
  if [ "$status" -eq 0 ] && [ "$output" = "$expected" ]; then
    pass grow_threads
  else
    fail grow_threads "exit $status" \
      "$(tail -n 3 "$TMP/grow_threads.err")"
  fi
fi



if build grow_list_poison test/stack/grow_list_big.yack --arena-debug=poison; then
  output=$(ASAN_OPTIONS=detect_leaks=0 timeout 300 "$TMP/grow_list_poison" 2>"$TMP/grow_list_poison.err")
  status=$?
  if [ "$status" -eq 0 ] && [ "$output" = "4500001500000" ]; then
    pass grow_list_poison
  else
    fail grow_list_poison "exit $status, got [$output]" \
      "$(head -n 3 "$TMP/grow_list_poison.err")"
  fi
fi

if build grow_nested_poison test/stack/grow_nested.yack --arena-debug=poison; then
  output=$(ASAN_OPTIONS=detect_leaks=0 timeout 300 "$TMP/grow_nested_poison" 2>"$TMP/grow_nested_poison.err")
  status=$?
  if [ "$status" -eq 0 ] && [ "$output" = "9375003750000" ]; then
    pass grow_nested_poison
  else
    fail grow_nested_poison "exit $status, got [$output]" \
      "$(head -n 3 "$TMP/grow_nested_poison.err")"
  fi
fi

if [ "$failed" -ne 0 ]; then
  printf '\nsegmented stack checks failed\n'
  exit 1
fi
printf '\nsegmented stack checks passed\n'

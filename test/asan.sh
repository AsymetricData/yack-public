#!/usr/bin/env bash




set -u
cd "$(dirname "$0")/.."

YACK=./yack
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
failed=0

check() {
  local name=$1
  local example=$2
  shift 2
  if ! "$YACK" llvm --memory=heap --arena=noop "$example" \
       > "$TMP/$name.ll" 2>/dev/null; then
    echo "FAIL llvm $name"
    failed=1
    return
  fi
  if ! clang -O1 -g -fsanitize=address -Wno-override-module \
       -o "$TMP/$name" "$TMP/$name.ll" "$@" >/dev/null 2>&1; then
    echo "FAIL clang $name"
    failed=1
    return
  fi
  if ! ASAN_OPTIONS=detect_leaks=1 "$TMP/$name" >/dev/null 2>"$TMP/$name.err"; then
    echo "FAIL asan $name"
    head -20 "$TMP/$name.err"
    failed=1
  else
    echo "ok   asan_$name"
  fi
}

for example in examples/*.yack test/asan/*.yack test/nll/accept/*.yack test/ssa/opt/*.yack test/guard/*.yack test/try/*.yack; do
  name=$(basename "$example" .yack)
  check "$name" "$example"
done





check slice_view test/ssa/opt/slice_view.yack



check sql_smoke bench/sql/smoke.yack -lsqlite3
check sql_open_failure test/sql/open_failure.yack -lsqlite3
check sql_open_temp_path test/sql/open_temp_path.yack -lsqlite3
check sql_pool_readers test/sql/pool_readers.yack -lsqlite3
check sql_prepare_finalize test/sql/prepare_finalize_close.yack -lsqlite3
check sql_alloc_leak test/alloc/sqlite_leak.yack -lsqlite3




check json_fast test/json_fast.yack \
  -I lib/yack/vendor/yyjson \
  lib/yack/vendor/yyjson/yyjson.c \
  lib/yack/vendor/yyjson/yack_json_ffi.c



check crypto test/crypto_vectors.yack
check ssa_partial_join test/ssa/trap/partial_join.yack
check ssa_map_temp_key test/ssa/trap/map_temp_key.yack
check alpage_tutorial examples/alpage_tutorial/src/test.yack



check webapp_smoke examples/webapp/src/smoke.yack



check process_run test/process.yack
check process_fds test/process_fds.yack
check process_high_fd test/process_high_fd.yack
check net_resolve_test test/net/resolve.yack
check net_timeout test/net/timeout.yack
check file_seek test/file_seek.yack






check_stack() {
  local name=$1
  local source=$2
  shift 2
  if ! "$YACK" llvm --memory=stack "$source" > "$TMP/$name.ll" 2>/dev/null; then
    echo "FAIL llvm stack $name"
    failed=1
    return
  fi
  if ! clang -O1 -g -fsanitize=address -Wno-override-module \
       -o "$TMP/$name" "$TMP/$name.ll" "$@" >/dev/null 2>&1; then
    echo "FAIL clang stack $name"
    failed=1
    return
  fi
  if ! ASAN_OPTIONS=detect_leaks=1 "$TMP/$name" >/dev/null 2>"$TMP/$name.err"; then
    echo "FAIL asan stack $name"
    head -20 "$TMP/$name.err"
    failed=1
  else
    echo "ok   asan_stack_$name"
  fi
}

check_stack reuse_cross_not_outliving test/stack/reuse_cross_not_outliving.yack


check_stack opaque_borrow_arg_loop test/stack/opaque_borrow_arg_loop.yack
check_stack opaque_owned_arg_keep test/stack/opaque_owned_arg_keep.yack
check_stack opaque_borrow_result test/stack/opaque_borrow_result.yack






check closure_record_drop test/closure_record_drop.yack
check closure_record_once test/closure_record_once.yack
check closure_return_once test/closure_return_once.yack
check closure_return_at_most test/closure_return_at_most.yack
check closure_tuple_once test/closure_tuple_once.yack
check closure_capture_call test/closure_capture_call.yack
check_stack closure_capture_call_stack test/closure_capture_call.yack






check closure_datatype_at_most test/closure_datatype_at_most.yack
check closure_datatype_once test/closure_datatype_once.yack
check closure_list_at_most test/closure_list_at_most.yack
check closure_list_lambda test/closure_list_lambda.yack
check closure_dynamic_escape test/closure_dynamic_escape.yack
check_stack closure_list_at_most_stack test/closure_list_at_most.yack
check_stack closure_list_lambda_stack test/closure_list_lambda.yack
check_stack closure_dynamic_escape_stack test/closure_dynamic_escape.yack
check closure_dynamic_capture test/closure_dynamic_capture.yack
check_stack closure_dynamic_capture_stack test/closure_dynamic_capture.yack




check thread_spawn_closure test/thread_spawn_closure.yack
check thread_spawn_loop test/thread_spawn_loop.yack


check thread_result_int test/thread_result_int.yack
check thread_result_string test/thread_result_string.yack
check thread_result_list test/thread_result_list.yack
check thread_result_record test/thread_result_record.yack




check channel_basic test/channel_basic.yack
check channel_strings test/channel_strings.yack
check channel_multi_producer test/channel_multi_producer.yack
check channel_receiver_closed test/channel_receiver_closed.yack
check channel_close_pending test/channel_close_pending.yack
check channel_try_recv test/channel_try_recv.yack
check channel_drain test/channel_drain.yack
check channel_drain_wait test/channel_drain_wait.yack
check qualified_type_app test/qualified_type_app.yack
check channel_capacity test/channel_capacity.yack
check channel_big_message test/channel_big_message.yack

check channel_wake test/channel_wake.yack
check channel_wake_errors test/channel_wake_errors.yack
check channel_wake_leak test/alloc/channel_wake_leak.yack
check channel_leak test/alloc/channel_leak.yack

check pool_basic test/pool_basic.yack
check pool_wake test/pool_wake.yack
check pool_leak test/alloc/pool_leak.yack
check closure_datatype_constant test/closure_datatype_constant.yack
check closure_capture_once test/closure_capture_once.yack

if [ "$failed" -ne 0 ]; then
  echo "asan checks failed"
  exit 1
fi
echo "all asan checks passed"

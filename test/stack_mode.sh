#!/usr/bin/env bash

set -u

cd "$(dirname "$0")/.."

YACK=${YACK:-./yack}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

failed=0

fail() {
  printf 'FAIL %s\n' "$1"
  shift
  [ "$#" -eq 0 ] || printf '     %s\n' "$@"
  failed=1
}

pass() {
  printf 'ok   %s\n' "$1"
}




if ! cc -O2 -o "$TMP/peakrss" test/peak_rss.c >"$TMP/peakrss.log" 2>&1; then
  fail "peakrss_build" "$(tail -n 3 "$TMP/peakrss.log")"
  printf '\nstack mode checks failed\n'
  exit 1
fi


flat_rss() {
  name=$1
  source=$2
  ceiling=$3
  if ! timeout 20 "$YACK" build --memory=stack "$source" "$TMP/$name" \
       >"$TMP/$name.build.log" 2>&1; then
    fail "stack_$name" "$(tail -n 3 "$TMP/$name.build.log")"
    return
  fi
  peak=$(timeout 60 "$TMP/peakrss" "$TMP/$name" 2>"$TMP/$name.err")
  status=$?
  if [ "$status" -eq 0 ] && [ -n "$peak" ] && [ "$peak" -lt "$ceiling" ]; then
    pass "stack_$name"
  else
    fail "stack_$name" "exit $status, peak ${peak}KB (ceiling ${ceiling}KB)" \
      "$(tail -n 3 "$TMP/$name.err")"
  fi
}

for example in examples/*.yack; do
  name=$(basename "$example" .yack)

  if ! timeout 20 "$YACK" build "$example" "$TMP/heap-$name" \
       >"$TMP/heap-build.log" 2>&1; then
    fail "heap_build_$name" "$(tail -n 3 "$TMP/heap-build.log")"
    continue
  fi

  if ! timeout 20 "$YACK" build --memory=stack "$example" "$TMP/stack-$name" \
       >"$TMP/stack-build.log" 2>&1; then
    fail "stack_build_$name" "$(tail -n 3 "$TMP/stack-build.log")"
    continue
  fi

  heap_output=$(timeout 10 "$TMP/heap-$name" </dev/null 2>&1)
  heap_status=$?
  stack_output=$(timeout 10 "$TMP/stack-$name" </dev/null 2>&1)
  stack_status=$?

  if [ "$heap_status" -ne "$stack_status" ] || [ "$heap_status" -ne 0 ]; then
    fail "status_$name" "heap exit $heap_status, stack exit $stack_status"
  elif [ "$heap_output" != "$stack_output" ]; then
    fail "output_$name" "heap [$heap_output], stack [$stack_output]"
  else
    pass "run_$name"
  fi

  if ! "$YACK" llvm --memory=stack "$example" >"$TMP/$name.ll" 2>&1; then
    fail "stack_llvm_$name" "llvm failed"
  elif grep -Eq '@(malloc|calloc|realloc|free)\b' "$TMP/$name.ll"; then
    fail "stack_heap_symbols_$name" "libc heap symbol remains in stack IR"
  else
    pass "stack_ir_$name"
  fi
done


"$YACK" llvm --memory=stack examples/stack_mode.yack >"$TMP/stack_mode.ll" 2>&1
if grep -q '@yack_alloc' "$TMP/stack_mode.ll"; then
  pass "stack_mode_uses_arena"
else
  fail "stack_mode_uses_arena" "no yack_alloc call"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/capture_map.yack "$TMP/capture-map" \
     >"$TMP/capture-map.log" 2>&1; then
  output=$(timeout 10 "$TMP/capture-map" 2>&1)
  if [ "$output" = "30" ]; then
    pass "stack_capture_map"
  else
    fail "stack_capture_map" "output [$output]"
  fi
else
  fail "stack_capture_map" "$(tail -n 3 "$TMP/capture-map.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack_array_inline_store.yack "$TMP/inline-store" \
     >"$TMP/inline-store.log" 2>&1; then
  output=$(timeout 10 "$TMP/inline-store" 2>&1)
  if [ "$output" = "42" ]; then
    pass "stack_array_inline_store"
  else
    fail "stack_array_inline_store" "output [$output]"
  fi
else
  fail "stack_array_inline_store" "$(tail -n 3 "$TMP/inline-store.log")"
fi


if timeout 20 "$YACK" build --memory=stack \
     test/reject/stack_array_unproven_store.yack "$TMP/unproven-store" \
     >"$TMP/unproven-store.log" 2>&1; then
  fail "stack_array_unproven_store" "build unexpectedly succeeded"
elif grep -q 'E0702' "$TMP/unproven-store.log"; then
  pass "stack_array_unproven_store"
else
  fail "stack_array_unproven_store" "$(tail -n 3 "$TMP/unproven-store.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/map_inline_store.yack "$TMP/map-inline-store" \
     >"$TMP/map-inline-store.log" 2>&1; then
  output=$(timeout 10 "$TMP/map-inline-store" 2>&1)
  if [ "$output" = "42" ]; then
    pass "stack_map_inline_store"
  else
    fail "stack_map_inline_store" "output [$output]"
  fi
else
  fail "stack_map_inline_store" "$(tail -n 3 "$TMP/map-inline-store.log")"
fi







for spec in "m3_array_regions 110" "m3_map_regions 108" \
            "m3_arena_array 2" "m3_arena_map 1" "m3_map_keys 1" \
            "inter_region_deferred_write hello" \
            "inter_region_array_push_outer pushed" \
            "inter_region_map_outer mapped" \
            "inter_region_borrow_outer_ok 5" \
            "arena_map_grow_recycle grown/0123456789abcdef" \
            "bytes_from_string_region 55" \
            "array_reserve_top 1/41/81/161/321/391/40" \
            "freelist_mark 1000000ZZZZZZ" \
            "opaque_owned_arg_keep 9" \
            "opaque_borrow_result 12"; do
  set -- $spec
  name=$1
  expected=$2
  if timeout 20 "$YACK" build --memory=stack \
       "test/stack/$name.yack" "$TMP/$name" >"$TMP/$name.log" 2>&1; then
    output=$(timeout 10 "$TMP/$name" 2>&1)
    if [ "$output" = "$expected" ]; then
      pass "stack_$name"
    else
      fail "stack_$name" "output [$output]"
    fi
  else
    fail "stack_$name" "$(tail -n 3 "$TMP/$name.log")"
  fi
done



array_map=$("$YACK" alloc-map --memory=stack test/stack/m3_array_regions.yack 2>&1)
if printf '%s' "$array_map" | grep -q $'\tdestination\tyes\tarray_make' &&
   ! printf '%s' "$array_map" | grep -q $'\troot\tyes\tarray_make'; then
  pass "stack_m3_array_destination"
else
  fail "stack_m3_array_destination" "$(printf '%s' "$array_map" | tail -n 8)"
fi

arena_map=$("$YACK" alloc-map --memory=stack test/stack/m3_arena_array.yack 2>&1)
if printf '%s' "$arena_map" | grep -q 'arena.*array_new'; then
  pass "stack_m3_array_arena"
else
  fail "stack_m3_array_arena" "$(printf '%s' "$arena_map" | tail -n 8)"
fi

keys_map=$("$YACK" alloc-map --memory=stack test/stack/m3_map_keys.yack 2>&1)
if printf '%s' "$keys_map" | grep -q $'\tactivation\tyes\tmap map_keys' &&
   ! printf '%s' "$keys_map" | grep -q $'\troot\tyes\tmap map_keys'; then
  pass "stack_m3_map_keys_region"
else
  fail "stack_m3_map_keys_region" "$(printf '%s' "$keys_map" | tail -n 8)"
fi



borrow_result_map=$("$YACK" alloc-map --memory=stack \
  test/stack/opaque_borrow_result.yack 2>&1)
if printf '%s' "$borrow_result_map" |
     grep -q $'\tdestination\tyes\tstring concat'; then
  pass "stack_opaque_borrow_result_destination"
else
  fail "stack_opaque_borrow_result_destination" \
    "$(printf '%s' "$borrow_result_map" | tail -n 8)"
fi


if timeout 20 "$YACK" build --memory=stack \
     test/reject/stack_map_unproven_store.yack "$TMP/map-unproven-store" \
     >"$TMP/map-unproven-store.log" 2>&1; then
  fail "stack_map_unproven_store" "build unexpectedly succeeded"
elif grep -q 'E0702' "$TMP/map-unproven-store.log"; then
  pass "stack_map_unproven_store"
else
  fail "stack_map_unproven_store" "$(tail -n 3 "$TMP/map-unproven-store.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/scratch_container_string.yack "$TMP/scratch-container-string" \
     >"$TMP/scratch-container-string.log" 2>&1; then
  output=$(timeout 10 "$TMP/scratch-container-string" 2>&1)
  if [ "$output" = "hello world" ]; then
    pass "stack_scratch_container_string"
  else
    fail "stack_scratch_container_string" "output [$output]"
  fi
else
  fail "stack_scratch_container_string" \
    "$(tail -n 3 "$TMP/scratch-container-string.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/array_put_escape.yack "$TMP/array-put-escape" \
     >"$TMP/array-put-escape.log" 2>&1; then
  output=$(timeout 10 "$TMP/array-put-escape" 2>&1)
  if [ "$output" = "ab" ]; then
    pass "stack_array_put_escape"
  else
    fail "stack_array_put_escape" "output [$output]"
  fi
else
  fail "stack_array_put_escape" "$(tail -n 3 "$TMP/array-put-escape.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/array_put_arena_rooted.yack "$TMP/array-put-arena-rooted" \
     >"$TMP/array-put-arena-rooted.log" 2>&1; then
  output=$(timeout 10 "$TMP/array-put-arena-rooted" 2>&1)
  if [ "$output" = "ab" ]; then
    pass "stack_array_put_arena_rooted"
  else
    fail "stack_array_put_arena_rooted" "output [$output]"
  fi
else
  fail "stack_array_put_arena_rooted" \
    "$(tail -n 3 "$TMP/array-put-arena-rooted.log")"
fi

if timeout 20 "$YACK" build --memory=stack \
     test/stack/scratch_map_string.yack "$TMP/scratch-map-string" \
     >"$TMP/scratch-map-string.log" 2>&1; then
  output=$(timeout 10 "$TMP/scratch-map-string" 2>&1)
  if [ "$output" = "value1" ]; then
    pass "stack_scratch_map_string"
  else
    fail "stack_scratch_map_string" "output [$output]"
  fi
else
  fail "stack_scratch_map_string" "$(tail -n 3 "$TMP/scratch-map-string.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/scratch_call_string.yack "$TMP/scratch-call-string" \
     >"$TMP/scratch-call-string.log" 2>&1; then
  output=$(timeout 10 "$TMP/scratch-call-string" 2>&1)
  if [ "$output" = "hello" ]; then
    pass "stack_scratch_call_string"
  else
    fail "stack_scratch_call_string" "output [$output]"
  fi
else
  fail "stack_scratch_call_string" \
    "$(tail -n 3 "$TMP/scratch-call-string.log")"
fi


if timeout 20 "$YACK" build --memory=stack \
     test/stack/scratch_tuple_store.yack "$TMP/scratch-tuple-store" \
     >"$TMP/scratch-tuple-store.log" 2>&1; then
  output=$(timeout 10 "$TMP/scratch-tuple-store" 2>&1)
  if [ "$output" = "1" ] &&
     "$YACK" llvm --memory=stack test/stack/scratch_tuple_store.yack 2>/dev/null |
       grep -q 'yack_string_root'; then
    pass "stack_scratch_tuple_store"
  else
    fail "stack_scratch_tuple_store" "output [$output] or no root normalisation"
  fi
else
  fail "stack_scratch_tuple_store" \
    "$(tail -n 3 "$TMP/scratch-tuple-store.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/scratch_nested_tuple_store.yack "$TMP/scratch-nested-tuple" \
     >"$TMP/scratch-nested-tuple.log" 2>&1; then
  output=$(timeout 10 "$TMP/scratch-nested-tuple" 2>&1)
  if [ "$output" = "1" ] &&
     "$YACK" llvm --memory=stack test/stack/scratch_nested_tuple_store.yack 2>/dev/null |
       grep -q 'yack_string_root'; then
    pass "stack_scratch_nested_tuple_store"
  else
    fail "stack_scratch_nested_tuple_store" \
      "output [$output] or no root normalisation"
  fi
else
  fail "stack_scratch_nested_tuple_store" \
    "$(tail -n 3 "$TMP/scratch-nested-tuple.log")"
fi




if timeout 20 "$YACK" build --memory=stack \
     test/stack/root_datatype_store.yack "$TMP/root-datatype-store" \
     >"$TMP/root-datatype-store.log" 2>&1 &&
   timeout 20 "$YACK" build test/stack/root_datatype_store.yack \
     "$TMP/root-datatype-store-heap" >"$TMP/root-datatype-store-heap.log" 2>&1
then
  output=$(timeout 10 "$TMP/root-datatype-store" 2>&1)
  status=$?
  heap_output=$(timeout 10 "$TMP/root-datatype-store-heap" 2>&1)
  heap_status=$?
  if [ "$status" -eq 0 ] && [ "$status" -eq "$heap_status" ] &&
     [ "$output" = "10/11/12/13/14/15" ] && [ "$output" = "$heap_output" ]; then
    pass "stack_root_datatype_store"
  else
    fail "stack_root_datatype_store" "stack [$output], heap [$heap_output]"
  fi
else
  fail "stack_root_datatype_store" \
    "$(tail -n 3 "$TMP/root-datatype-store.log")"
fi




if timeout 20 "$YACK" build --memory=stack \
     test/stack/root_bound_string_store.yack "$TMP/bound-string-store" \
     >"$TMP/bound-string-store.log" 2>&1 &&
   timeout 20 "$YACK" build test/stack/root_bound_string_store.yack \
     "$TMP/bound-string-store-heap" >"$TMP/bound-string-store-heap.log" 2>&1
then
  output=$(timeout 10 "$TMP/bound-string-store" 2>&1)
  status=$?
  heap_output=$(timeout 10 "$TMP/bound-string-store-heap" 2>&1)
  heap_status=$?
  if [ "$status" -eq 0 ] && [ "$status" -eq "$heap_status" ] &&
     [ "$output" = "$heap_output" ]; then
    pass "stack_bound_string_store"
  else
    fail "stack_bound_string_store" "stack [$output], heap [$heap_output]"
  fi
else
  fail "stack_bound_string_store" \
    "$(tail -n 3 "$TMP/bound-string-store.log")"
fi

if timeout 20 "$YACK" build --memory=stack \
     test/stack/root_user_datatype_store.yack "$TMP/root-user-datatype-store" \
     >"$TMP/root-user-datatype-store.log" 2>&1 &&
   timeout 20 "$YACK" build test/stack/root_user_datatype_store.yack \
     "$TMP/root-user-datatype-store-heap" \
     >"$TMP/root-user-datatype-store-heap.log" 2>&1
then
  output=$(timeout 10 "$TMP/root-user-datatype-store" 2>&1)
  status=$?
  heap_output=$(timeout 10 "$TMP/root-user-datatype-store-heap" 2>&1)
  heap_status=$?
  if [ "$status" -eq 0 ] && [ "$status" -eq "$heap_status" ] &&
     [ "$output" = "$heap_output" ]; then
    pass "stack_root_user_datatype_store"
  else
    fail "stack_root_user_datatype_store" "stack [$output], heap [$heap_output]"
  fi
else
  fail "stack_root_user_datatype_store" \
    "$(tail -n 3 "$TMP/root-user-datatype-store.log")"
fi






if "$YACK" llvm --memory=stack test/stack/root_user_datatype_store.yack \
     >"$TMP/drop-recycle.ll" 2>&1 &&
   grep -q 'yack_owner_recycle_block(ptr @yack_root_region' \
     "$TMP/drop-recycle.ll" &&
   awk '/define .*@yack_drop_string\(/,/^}/' "$TMP/drop-recycle.ll" |
     grep -q 'yack_root_recycle_string'
then
  pass "stack_drop_recycles_root"
else
  fail "stack_drop_recycles_root" "drop functions do not recycle root blocks"
fi




if timeout 20 "$YACK" build --memory=stack \
     test/stack/root_bound_map_key.yack "$TMP/bound-map-key" \
     >"$TMP/bound-map-key.log" 2>&1 &&
   timeout 20 "$YACK" build test/stack/root_bound_map_key.yack \
     "$TMP/bound-map-key-heap" >"$TMP/bound-map-key-heap.log" 2>&1
then
  output=$(timeout 10 "$TMP/bound-map-key" 2>&1)
  status=$?
  heap_output=$(timeout 10 "$TMP/bound-map-key-heap" 2>&1)
  heap_status=$?
  if [ "$status" -eq 0 ] && [ "$status" -eq "$heap_status" ] &&
     [ "$output" = "1/1/1" ] && [ "$output" = "$heap_output" ]; then
    pass "stack_bound_map_key"
  else
    fail "stack_bound_map_key" "stack [$output], heap [$heap_output]"
  fi
else
  fail "stack_bound_map_key" "$(tail -n 3 "$TMP/bound-map-key.log")"
fi


for arena_case in arena_result_data:ab arena_result_list:2; do
  arena_file=${arena_case%%:*}
  arena_expected=${arena_case##*:}
  if timeout 20 "$YACK" build --memory=stack \
       "test/stack/$arena_file.yack" "$TMP/$arena_file" \
       >"$TMP/$arena_file.log" 2>&1; then
    output=$(timeout 10 "$TMP/$arena_file" 2>&1)
    if [ "$output" = "$arena_expected" ]; then
      pass "stack_$arena_file"
    else
      fail "stack_$arena_file" "output [$output]"
    fi
  else
    fail "stack_$arena_file" "$(tail -n 3 "$TMP/$arena_file.log")"
  fi
done



arena_record_expected=$(printf '7\nlabel\nalpha\nbeta\ngamma')
for memory_mode in heap stack; do
  for arena_mode in on noop; do
    if [ "$memory_mode" = "stack" ] && [ "$arena_mode" = "noop" ]; then
      continue
    fi
    arena_record_bin="$TMP/arena-return-record-$memory_mode-$arena_mode"
    if timeout 20 "$YACK" build --memory=$memory_mode --arena=$arena_mode \
         test/stack/arena_return_record_tuple.yack "$arena_record_bin" \
         >"$TMP/arena-return-record.log" 2>&1; then
      output=$(timeout 10 "$arena_record_bin" 2>&1)
      if [ "$output" = "$arena_record_expected" ]; then
        pass "stack_arena_return_record_tuple_${memory_mode}_${arena_mode}"
      else
        fail "stack_arena_return_record_tuple_${memory_mode}_${arena_mode}" \
          "output [$output]"
      fi
    else
      fail "stack_arena_return_record_tuple_${memory_mode}_${arena_mode}" \
        "$(tail -n 3 "$TMP/arena-return-record.log")"
    fi
  done
done




if timeout 20 "$YACK" build --memory=stack \
     test/stack/arena_map_escapes.yack "$TMP/arena-map-escapes" \
     >"$TMP/arena-map-escapes.log" 2>&1; then
  output=$(timeout 10 "$TMP/arena-map-escapes" </dev/null 2>&1)
  status=$?
  if [ "$status" -eq 0 ] && [ "$output" = "66" ]; then
    pass "stack_arena_map_escapes"
  else
    fail "stack_arena_map_escapes" "exit $status, output [$output]"
  fi
else
  fail "stack_arena_map_escapes" "$(tail -n 3 "$TMP/arena-map-escapes.log")"
fi








arena_state_expected=$(printf '16\n/\n16\n/\n8')
if timeout 20 "$YACK" build --memory=stack \
      test/stack/arena_state_map.yack "$TMP/arena-state-map" \
      >"$TMP/arena-state-map.log" 2>&1; then
  output=$(timeout 10 "$TMP/arena-state-map" 2>&1)
  if [ "$output" = "$arena_state_expected" ]; then
    pass "stack_arena_state_map"
  else
    fail "stack_arena_state_map" "output [$output]"
  fi
else
  fail "stack_arena_state_map" "$(tail -n 3 "$TMP/arena-state-map.log")"
fi





arena_same_fn_expected=$(printf '16\n/\n16\n/\n8')
if timeout 20 "$YACK" build --memory=stack \
      test/stack/arena_state_map_same_fn.yack "$TMP/arena-state-map-same-fn" \
      >"$TMP/arena-state-map-same-fn.log" 2>&1; then
  output=$(timeout 10 "$TMP/arena-state-map-same-fn" 2>&1)
  if [ "$output" = "$arena_same_fn_expected" ]; then
    pass "stack_arena_state_map_same_fn"
  else
    fail "stack_arena_state_map_same_fn" "output [$output]"
  fi
else
  fail "stack_arena_state_map_same_fn" \
    "$(tail -n 3 "$TMP/arena-state-map-same-fn.log")"
fi




for memory_mode in heap stack; do
  recycle_bin="$TMP/arena-born-recycle-$memory_mode"
  if timeout 20 "$YACK" build --memory=$memory_mode \
       test/stack/arena_born_recycle.yack "$recycle_bin" \
       >"$TMP/arena-born-recycle.log" 2>&1; then
    output=$(timeout 10 "$recycle_bin" 2>&1)
    recycle_expected=$(printf '80\n/\n77')
    if [ "$output" = "$recycle_expected" ]; then
      pass "stack_arena_born_recycle_${memory_mode}"
    else
      fail "stack_arena_born_recycle_${memory_mode}" "output [$output]"
    fi
  else
    fail "stack_arena_born_recycle_${memory_mode}" \
      "$(tail -n 3 "$TMP/arena-born-recycle.log")"
  fi
done





arena_node_expected='0123456789abcdef0123456789abcdef0123'
if timeout 20 "$YACK" build --memory=stack \
      test/stack/arena_node_root_freelist.yack \
      "$TMP/arena-node-root-freelist" \
      >"$TMP/arena-node-root-freelist.log" 2>&1; then
  output=$(timeout 10 "$TMP/arena-node-root-freelist" 2>&1)
  if [ "$output" = "$arena_node_expected" ]; then
    pass "stack_arena_node_root_freelist"
  else
    fail "stack_arena_node_root_freelist" "output [$output]"
  fi
else
  fail "stack_arena_node_root_freelist" \
    "$(tail -n 3 "$TMP/arena-node-root-freelist.log")"
fi




for memory_mode in heap stack; do
  for arena_mode in on noop; do
    if [ "$memory_mode" = "stack" ] && [ "$arena_mode" = "noop" ]; then
      continue
    fi
    generic_arena_bin="$TMP/generic-arena-move-$memory_mode-$arena_mode"
    if timeout 20 "$YACK" build --memory=$memory_mode --arena=$arena_mode \
         test/asan/generic_field_arena_move.yack "$generic_arena_bin" \
         >"$TMP/generic-arena-move.log" 2>&1; then



      output=$(timeout 10 "$generic_arena_bin" 2>&1)
      status=$?
      if [ "$status" -eq 0 ] && [ "$output" = "label" ]; then
        pass "stack_generic_field_arena_move_${memory_mode}_${arena_mode}"
      else
        fail "stack_generic_field_arena_move_${memory_mode}_${arena_mode}" \
          "exit $status, output [$output]"
      fi
    else
      fail "stack_generic_field_arena_move_${memory_mode}_${arena_mode}" \
        "$(tail -n 3 "$TMP/generic-arena-move.log")"
    fi
  done
done




if timeout 20 "$YACK" build --memory=stack \
     examples/benchserver/src/main.yack "$TMP/benchserver-stack" \
     >"$TMP/benchserver-build.log" 2>&1; then
  if "$YACK" llvm --memory=stack examples/benchserver/src/main.yack \
       >"$TMP/benchserver.ll" 2>&1 &&
     ! grep -Eq '@(malloc|calloc|realloc|free)\b' "$TMP/benchserver.ll" &&
     grep -q '@yack_string_alloc' "$TMP/benchserver.ll"; then
    pass "stack_build_http_server"
  else
    fail "stack_build_http_server" "stack IR still uses a libc heap symbol"
  fi
else
  fail "stack_build_http_server" "$(tail -n 3 "$TMP/benchserver-build.log")"
fi



if timeout 20 "$YACK" build --memory=stack \
     test/stack/apply_consume.yack "$TMP/apply-consume" \
     >"$TMP/apply-consume.log" 2>&1; then
  output=$(timeout 10 "$TMP/apply-consume" 2>&1)
  if [ "$output" = "42" ]; then
    pass "stack_apply_consume"
  else
    fail "stack_apply_consume" "output [$output]"
  fi
else
  fail "stack_apply_consume" "$(tail -n 3 "$TMP/apply-consume.log")"
fi





if timeout 20 "$YACK" build --memory=stack \
     test/stack/tail_map.yack "$TMP/tail-map" >"$TMP/tail-map.log" 2>&1; then
  output=$(timeout 10 "$TMP/tail-map" 2>&1)
  "$YACK" llvm --memory=stack test/stack/tail_map.yack 2>/dev/null |
    awk '/^define .*@yack_loop\(/,/^}/' > "$TMP/tail-map.ll"
  if [ "$output" = "1" ] &&
     grep -q 'br label %loop' "$TMP/tail-map.ll" &&
     ! grep -q 'call .*@yack_loop(' "$TMP/tail-map.ll"; then
    pass "stack_tail_map"
  else
    fail "stack_tail_map" "output [$output] or yack_loop is not a loop"
  fi
else
  fail "stack_tail_map" "$(tail -n 3 "$TMP/tail-map.log")"
fi





flat_rss box_loop test/stack/box_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss string_loop test/stack/string_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss deep_recursion test/stack/deep_recursion.yack 32768  # 32 MiB: the deep recursion chain needs a large native stack, but a retained 64 KiB block per frame still shows
flat_rss tail_concat_arena test/stack/tail_concat_arena.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak


if timeout 20 "$YACK" build --memory=stack \
     test/alloc/interp_owned_parts_loop.yack "$TMP/interp-owned-parts" \
     >"$TMP/interp-owned-parts.log" 2>&1; then
  output=$(timeout 10 "$TMP/interp-owned-parts" 2>&1)
  if [ "$output" = "33679" ]; then
    pass "stack_interp_owned_parts"
  else
    fail "stack_interp_owned_parts" "output [$output]"
  fi
else
  fail "stack_interp_owned_parts" "$(tail -n 3 "$TMP/interp-owned-parts.log")"
fi
flat_rss interp_owned_parts_loop test/alloc/interp_owned_parts_loop.yack 8192


if timeout 20 "$YACK" build --memory=stack \
     test/stack/let_scope.yack "$TMP/let-scope" >"$TMP/let-scope.log" 2>&1; then
  output=$(timeout 10 "$TMP/let-scope" 2>&1)
  "$YACK" llvm --memory=stack test/stack/let_scope.yack 2>/dev/null     >"$TMP/let-scope.ll"
  if [ "$output" = "1088895" ] &&
     grep -q 'call i64 @yack_region_mark' "$TMP/let-scope.ll" &&
     grep -q 'call void @yack_region_release' "$TMP/let-scope.ll"; then
    pass "stack_let_scope"
  else
    fail "stack_let_scope" "output [$output] or no mark/release pair"
  fi
else
  fail "stack_let_scope" "$(tail -n 3 "$TMP/let-scope.log")"
fi


flat_rss slot_loop test/stack/slot_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss req_loop test/stack/req_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss map_slot_loop test/stack/map_slot_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak


flat_rss yack_array_string test/stack/yack_array_string.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
for api in test/stack/array_api_string.yack test/stack/array_builtins_string.yack \
           test/yack_array.yack; do
  api_name=$(basename "$api" .yack)
  if timeout 20 "$YACK" build "$api" "$TMP/api-heap-$api_name" \
       >"$TMP/api-heap.log" 2>&1 &&
     timeout 20 "$YACK" build --memory=stack "$api" "$TMP/api-stack-$api_name" \
       >"$TMP/api-stack.log" 2>&1; then
    api_heap=$(timeout 10 "$TMP/api-heap-$api_name" 2>&1)
    api_heap_status=$?
    api_stack=$(timeout 10 "$TMP/api-stack-$api_name" 2>&1)
    api_stack_status=$?
    if [ "$api_stack_status" -eq 0 ] &&
       [ "$api_heap_status" -eq "$api_stack_status" ] &&
       [ "$api_heap" = "$api_stack" ]; then
      pass "stack_api_$api_name"
    else
      fail "stack_api_$api_name" "heap [$api_heap], stack [$api_stack]"
    fi
  else
    fail "stack_api_$api_name" "$(tail -n 3 "$TMP/api-stack.log")"
  fi
done


flat_rss freelist_growth test/stack/freelist_growth.yack 16384  # 16 MiB: above the flat free-list footprint, still catches unbounded growth
flat_rss arena_loop test/stack/arena_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak




flat_rss arena_return_two_strings test/stack/arena_return_two_strings.yack 8192


flat_rss bytes_from_string_loop test/stack/bytes_from_string_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss datatype_slot_loop test/stack/datatype_slot_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss nonreturned_arg_loop test/stack/nonreturned_arg_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_rss closure_arg_loop test/stack/closure_arg_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak





flat_rss closure_loop test/stack/closure_loop.yack 8192




flat_rss opaque_borrow_arg_loop test/stack/opaque_borrow_arg_loop.yack 8192




flat_rss opaque_borrow_tuple_loop test/stack/opaque_borrow_tuple_loop.yack 8192


flat_rss root_static_store test/stack/root_static_store.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak


flat_rss string_store_loop test/stack/string_store_loop.yack 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak






check_stack_run() {
  name=$1
  source=$2
  expected=$3
  ceiling=$4
  if ! timeout 20 "$YACK" build --memory=stack "$source" "$TMP/$name" \
       >"$TMP/$name.build.log" 2>&1; then
    printf 'build failed: %s\n' "$(tail -n 2 "$TMP/$name.build.log")"
    return 1
  fi

  output=$(bash -c "ulimit -c 0; exec '$TMP/$name'" 2>"$TMP/$name.err")
  status=$?
  peak=$(timeout 60 "$TMP/peakrss" "$TMP/$name" 2>/dev/null)
  if [ "$status" -eq 0 ] && [ "$output" = "$expected" ] &&
     [ -n "$peak" ] && [ "$peak" -lt "$ceiling" ]; then
    return 0
  fi
  printf 'exit %s, peak %sKB (ceiling %sKB), output [%s]\n' \
    "$status" "$peak" "$ceiling" "$output"
  return 1
}


flat_run() {
  name=$1
  if report=$(check_stack_run "$@"); then
    pass "stack_$name"
  else
    fail "stack_$name" "$report"
  fi
}



flat_run arena_map_loop test/stack/arena_map_loop.yack 200000 3072  # ~2x the 1592 KiB heap baseline of the S1 arena loops
flat_run arena_array_grow_loop test/stack/arena_array_grow_loop.yack 800000 3072  # ~2x the 1592 KiB heap baseline of the S1 arena loops



flat_run concat_acc_loop test/stack/concat_acc_loop.yack 64000000 96270  # 1.5x the 64180 KiB heap peak of the 64 MB string
flat_run array_push_big test/stack/array_push_big.yack 12499997500000 31566  # 1.5x the 21044 KiB heap peak of 5 M ints

flat_run concat_arena_trap test/stack/concat_arena_trap.yack $'head-out-in\nhead-out' 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak


flat_run array_make_big test/stack/array_make_big.yack 100000000 470698  # ~1.2x the 392248 KiB heap peak of the 400 MB array


flat_run clone_loop test/stack/clone_loop.yack 400000 4096






flat_run dest_pass_drop_loop test/stack/dest_pass_drop_loop.yack 688890 8192  # 8 MiB flat ceiling: a mis-recycled or never-rewound string shows here
flat_run dest_pass_nested_write test/stack/dest_pass_nested_write.yack 688890 8192  # 8 MiB flat ceiling: the inner writer's region must still be ensured and rewound
flat_run dest_pass_recycling_callee test/stack/dest_pass_recycling_callee.yack 100000 8192  # 8 MiB flat ceiling: a recycled cell or unrewound region shows here





if "$YACK" llvm --memory=stack test/stack/dest_pass_recycling_callee.yack \
     >"$TMP/dest_pass_recycle.ll" 2>&1 &&
   grep -qE 'call i32 @yack_consume\(ptr %[^,]+, ptr %region,' \
     "$TMP/dest_pass_recycle.ll"; then
  pass "dest_pass_recycling_callee_region"
else
  fail "dest_pass_recycling_callee_region" \
    "the recycling callee does not receive %region"
fi











flat_run loop_lazy_region_error_path test/stack/loop_lazy_region_error_path.yack 22 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
flat_run loop_lazy_region_every_turn test/stack/loop_lazy_region_every_turn.yack 1288890 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak



for lazy_loop in error_path every_turn; do
  if "$YACK" llvm --memory=stack \
       "test/stack/loop_lazy_region_$lazy_loop.yack" \
       >"$TMP/loop-lazy-$lazy_loop.ll" 2>&1; then
    awk '/^define .*@yack_spin\(/,/^}/' \
      "$TMP/loop-lazy-$lazy_loop.ll" >"$TMP/loop-lazy-$lazy_loop.spin.ll"
    if grep -q 'br label %loop' "$TMP/loop-lazy-$lazy_loop.spin.ll" &&
       ! grep -q 'call void @yack_region_init' "$TMP/loop-lazy-$lazy_loop.spin.ll" &&
       grep -q 'call void @yack_region_ensure(ptr %region' \
         "$TMP/loop-lazy-$lazy_loop.spin.ll"; then
      pass "stack_loop_lazy_region_${lazy_loop}_ir"
    else
      fail "stack_loop_lazy_region_${lazy_loop}_ir" \
        "loop header still calls yack_region_init, or no ensure on the write path"
    fi
  else
    fail "stack_loop_lazy_region_${lazy_loop}_ir" \
      "$(tail -n 3 "$TMP/loop-lazy-$lazy_loop.ll")"
  fi
done







if timeout 20 "$YACK" build test/stack/let_mark_no_region.yack \
     "$TMP/let_mark_heap" >"$TMP/let_mark.heap.log" 2>&1 &&
   timeout 20 "$YACK" build --memory=stack test/stack/let_mark_no_region.yack \
     "$TMP/let_mark_stack" >"$TMP/let_mark.stack.log" 2>&1; then
  heap_output=$(bash -c "ulimit -c 0; exec '$TMP/let_mark_heap'" 2>&1)
  heap_status=$?
  stack_output=$(bash -c "ulimit -c 0; exec '$TMP/let_mark_stack'" 2>&1)
  stack_status=$?

  if [ "$heap_status" -eq 0 ] && [ "$stack_status" -eq 0 ] &&
     [ "$heap_output" = "7" ] && [ "$stack_output" = "7" ]; then
    pass "let_mark_no_region"
  else
    fail "let_mark_no_region" \
      "heap exit $heap_status [$heap_output], stack exit $stack_status [$stack_output]"
  fi
else
  fail "let_mark_no_region" "$(tail -n 3 "$TMP/let_mark.stack.log")"
fi



if YACK="$YACK" ./test/check_region_init.sh >"$TMP/region_init.log" 2>&1; then
  pass "region_init"
else
  fail "region_init" "$(head -n 5 "$TMP/region_init.log")"
fi




flat_run reuse_dest_younger test/stack/reuse_dest_younger.yack 100020000 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
if "$YACK" llvm --memory=stack test/stack/reuse_dest_younger.yack \
     >"$TMP/reuse_dest.ll" 2>&1 &&
   grep -q 'call i1 @yack_reuse_ok(ptr %dest, ptr %' "$TMP/reuse_dest.ll"; then
  pass "reuse_dest_guard"
else
  fail "reuse_dest_guard" "no yack_reuse_ok(%dest, ...) in the stack IR"
fi



flat_run reuse_tree_loop test/stack/reuse_tree_loop.yack 100000 6996  # 1.5x the 4664 KiB heap peak of reuse_tree_loop


if ! timeout 60 "$YACK" build --memory=stack --trace-alloc \
       test/stack/reuse_tree_loop.yack "$TMP/reuse.tr" \
       >"$TMP/reuse.tr.build.log" 2>&1; then
  fail "reuse_alloc_count" "$(tail -n 3 "$TMP/reuse.tr.build.log")"
else
  allocs=$(bash -c "ulimit -c 0; exec '$TMP/reuse.tr'" 2>&1 >/dev/null |
           grep -c '^\[yack\] alloc ')
  if [ -n "$allocs" ] && [ "$allocs" -le 110000 ]; then
    pass "reuse_alloc_count ($allocs)"
  else
    fail "reuse_alloc_count" "$allocs allocations (ceiling 110000)"
  fi
fi




flat_run sort_ops_rss bench/stdlib/sort_ops.yack $'20688\n-4973040' 4560  # 2x the 2280 KiB heap baseline of sort_ops
flat_run list_ops_rss bench/stdlib/list_ops.yack 750024944 15472  # 2x the 7736 KiB heap baseline of list_ops
flat_run sort_list_loop test/stack/sort_list_loop.yack 2000000 22128  # 2x the 11064 KiB heap baseline of sort_list_loop
flat_run drop_in_let_scope test/stack/drop_in_let_scope.yack 502500 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak


flat_run reuse_param_in_dest test/stack/reuse_param_in_dest.yack 100020000 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
if "$YACK" llvm --memory=stack test/stack/reuse_param_in_dest.yack \
     >"$TMP/reuse_param.ll" 2>&1 &&
   grep -qF 'call ptr @yack_region_alloc(ptr %dest' "$TMP/reuse_param.ll"; then
  pass "reuse_param_dest_site"
else
  fail "reuse_param_dest_site" "the consumed parameter is not built in %dest"
fi













cross_stack() {
  name=$1
  source=$2
  expected=$3
  ceiling=$4
  if ! timeout 20 "$YACK" build --memory=stack "$source" "$TMP/$name" \
       >"$TMP/$name.build.log" 2>&1; then
    fail "$name" "$(tail -n 3 "$TMP/$name.build.log")"
    return
  fi
  output=$(bash -c "ulimit -c 0; ulimit -s 65536; exec '$TMP/$name'" \
             2>"$TMP/$name.err")
  status=$?
  peak=$(bash -c "ulimit -s 65536; exec '$TMP/peakrss' '$TMP/$name'" \
            2>/dev/null)
  if [ "$status" -eq 0 ] && [ "$output" = "$expected" ] &&
     [ -n "$peak" ] && [ "$peak" -lt "$ceiling" ]; then
    pass "stack_$name"
  else
    fail "stack_$name" \
      "exit $status, peak ${peak}KB (ceiling ${ceiling}KB), output [$output]" \
      "$(tail -n 3 "$TMP/$name.err")"
  fi
}

cross_function_ir() {

  "$YACK" llvm --memory=stack "$1" 2>/dev/null |
    awk -v needle="@yack_$2(" \
      'index($0, "define internal") == 1 && index($0, needle) > 0 { inside = 1 }
       inside { print }
       inside && /^}/ { exit }'
}

cross_stack reuse_cross_same_size test/stack/reuse_cross_same_size.yack \
  78396016 55296  # 43 MiB native stack + one turn of cells; a per-turn token leak adds 25 MiB
cross_stack reuse_cross_resize test/stack/reuse_cross_resize.yack \
  155192032 55296  # 43 MiB native stack + one turn of cells; a per-turn token leak adds 25 MiB

if cross_function_ir test/stack/reuse_cross_same_size.yack convert |
     grep -q '^reuse\.'; then
  pass "reuse_cross_same_size_ir"
else
  fail "reuse_cross_same_size_ir" "no reuse block in the stack-mode convert"
fi

if cross_function_ir test/stack/reuse_cross_resize.yack convert |
     grep -q '^reuse\.resize'; then
  if cross_function_ir test/stack/reuse_cross_resize.yack convert |
       grep -q '@yack_cell_recycle'; then
    pass "reuse_cross_resize_ir"
  else
    fail "reuse_cross_resize_ir" "the resize edge does not release the token"
  fi
else
  fail "reuse_cross_resize_ir" "no resize edge in the stack-mode convert"
fi





flat_run reuse_cross_not_outliving test/stack/reuse_cross_not_outliving.yack \
  489613002 8192  # 8 MiB flat ceiling: far above the steady footprint, crossed by any per-turn leak
if cross_function_ir test/stack/reuse_cross_not_outliving.yack put |
     grep -q '@yack_reuse_ok'; then
  if cross_function_ir test/stack/reuse_cross_not_outliving.yack put |
       grep -A1 '^reuse\.stale' | grep -q '@yack_cell_recycle'; then
    pass "reuse_cross_not_outliving_ir"
  else
    fail "reuse_cross_not_outliving_ir" \
      "the refused token is not recycled on the stale edge"
  fi
else
  fail "reuse_cross_not_outliving_ir" "no yack_reuse_ok in the stack-mode put"
fi





if "$YACK" llvm --memory=stack test/stack/region_unused.yack \
     >"$TMP/region-unused.ll" 2>&1; then
  awk '/^define .*@yack_fib\(/,/^}/' "$TMP/region-unused.ll" >"$TMP/region-unused.fib.ll"
  awk '/^define .*@yack_count\(/,/^}/' "$TMP/region-unused.ll" >"$TMP/region-unused.count.ll"
  if grep -q 'call i32 @yack_fib(ptr poison' "$TMP/region-unused.fib.ll" &&
     ! grep -q 'callregion' "$TMP/region-unused.fib.ll" &&
     ! grep -q 'region.clear' "$TMP/region-unused.fib.ll" &&
     grep -q 'callregion' "$TMP/region-unused.count.ll" &&
     grep -q 'region.clear' "$TMP/region-unused.count.ll"; then
    pass "region_unused_ir"
  else
    fail "region_unused_ir" \
      "fib still allocates or clears a region, or count lost its own"
  fi
else
  fail "region_unused_ir" "$(tail -n 3 "$TMP/region-unused.ll")"
fi
flat_run region_unused test/stack/region_unused.yack 8812 8192  # 8 MiB flat ceiling: output check for fib + count

if [ "$failed" -ne 0 ]; then
  printf '\nstack mode checks failed\n'
  exit 1
fi

printf '\nall stack mode checks passed\n'

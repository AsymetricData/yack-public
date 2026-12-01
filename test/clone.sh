#!/usr/bin/env bash




set -euo pipefail
cd "$(dirname "$0")/.."

YACK="${YACK:-./yack}"
OUT="${TMPDIR:-/tmp}/yack-clone-test"
rm -rf "$OUT"
mkdir -p "$OUT"

failed=0

pass() {
    printf 'ok   %s\n' "$1"
}

fail() {
    printf 'FAIL %s\n' "$1"
    shift
    [ "$#" -eq 0 ] || printf '     %s\n' "$@"
    failed=1
}

run_positive() {
    local name=$1 expected=$2
    local file="test/clone/$name.yack"
    local heap="$OUT/$name-heap"
    local stack="$OUT/$name-stack"

    if ! timeout 30 "$YACK" build "$file" "$heap" >"$OUT/$name-heap.log" 2>&1; then
        fail "clone_${name}_heap_build" "$(tail -n 3 "$OUT/$name-heap.log")"
        return
    fi
    local output
    output=$(timeout 10 "$heap" 2>&1) || {
        fail "clone_${name}_heap_run" "$output"
        return
    }
    if [ "$output" != "$expected" ]; then
        fail "clone_${name}_heap_output" "expected [$expected] got [$output]"
        return
    fi

    if [ "$name" = channel ]; then


        pass "clone_$name"
        return
    fi

    if ! timeout 30 "$YACK" build --memory=stack "$file" "$stack" \
         >"$OUT/$name-stack.log" 2>&1; then
        fail "clone_${name}_stack_build" "$(tail -n 3 "$OUT/$name-stack.log")"
        return
    fi
    output=$(timeout 10 "$stack" 2>&1) || {
        fail "clone_${name}_stack_run" "$output"
        return
    }
    if [ "$output" != "$expected" ]; then
        fail "clone_${name}_stack_output" "expected [$expected] got [$output]"
        return
    fi

    pass "clone_$name"
}

run_negative() {
    local name=$1 code=$2 hint=$3
    local file="test/clone/$name.yack"
    local output
    if output=$("$YACK" check "$file" 2>&1); then
        fail "clone_$name" "expected rejection"
        return
    fi
    if ! printf '%s' "$output" | grep -q "\[$code\]"; then
        fail "clone_$name" "missing $code" "$(printf '%s' "$output" | tail -n 3)"
        return
    fi
    if ! printf '%s' "$output" | grep -q "$hint"; then
        fail "clone_$name" "missing hint [$hint]" \
          "$(printf '%s' "$output" | tail -n 3)"
        return
    fi
    pass "clone_$name"
}


run_big() {
    local name=$1 expected=$2
    local file="test/clone/$name.yack"
    local heap="$OUT/$name-heap"
    local stack="$OUT/$name-stack"
    local output

    if ! timeout 30 "$YACK" build "$file" "$heap" >"$OUT/$name-heap.log" 2>&1; then
        fail "clone_${name}_heap_build" "$(tail -n 3 "$OUT/$name-heap.log")"
        return
    fi
    output=$( (ulimit -s 8192; timeout 120 "$heap") 2>&1 ) || {
        fail "clone_${name}_heap_run" "$output"
        return
    }
    if [ "$output" != "$expected" ]; then
        fail "clone_${name}_heap_output" "expected [$expected] got [$output]"
        return
    fi

    if ! timeout 30 "$YACK" build --memory=stack "$file" "$stack" \
         >"$OUT/$name-stack.log" 2>&1; then
        fail "clone_${name}_stack_build" "$(tail -n 3 "$OUT/$name-stack.log")"
        return
    fi
    output=$( (ulimit -s 8192; timeout 120 "$stack") 2>&1 ) || {
        fail "clone_${name}_stack_run" "$output"
        return
    }
    if [ "$output" != "$expected" ]; then
        fail "clone_${name}_stack_output" "expected [$expected] got [$output]"
        return
    fi
    pass "clone_$name"
}

run_positive int 82
run_positive string abab
run_positive tuple 84
run_positive record 84
run_positive option 8
run_positive int_list 6
run_positive string_list 10
run_positive tuple_list 12
run_positive tree 12
run_positive mask 101
run_positive mask_token ""
run_positive channel 3

run_negative reject_owned E3004 'pass a shared borrow'

run_reject() {
    local name=$1 type=$2
    local file="test/clone/reject/$name.yack"
    local output
    if output=$("$YACK" check "$file" 2>&1); then
        fail "clone_reject_$name" "expected rejection"
        return
    fi
    if ! printf '%s' "$output" | grep -q "\[E3057\]"; then
        fail "clone_reject_$name" "missing E3057" \
          "$(printf '%s' "$output" | tail -n 3)"
        return
    fi
    if ! printf '%s' "$output" | grep -q "cannot copy a value of type .*$type"; then
        fail "clone_reject_$name" "does not name [$type]" \
          "$(printf '%s' "$output" | tail -n 3)"
        return
    fi
    pass "clone_reject_$name"
}

run_big big_int_list $'2000000\n2000000'
run_big big_string_list $'2000000\n2000000'
run_big big_tree 200000

run_reject token 'token'
run_reject token_list 'token'
run_reject int_array 'int array'
run_reject map 'string map'
run_reject linear_datatype 'handle'
run_reject generic_array 'int array'
run_reject once_closure 'unit -> int'
run_reject at_most_closure 'unit -> int'

if [ "$failed" -ne 0 ]; then
    echo "clone checks failed" >&2
    exit 1
fi
echo "all clone checks passed"

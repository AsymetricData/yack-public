#!/usr/bin/env bash




set -u
cd "$(dirname "$0")/.."

YACK=./yack
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"' EXIT
DB=/tmp/yack-sqlite-pool-threads.db
failed=0

fail() {
    echo "FAIL $1" >&2
    shift
    printf '%s\n' "$@" >&2
    failed=1
}

compile() {
    local name=$1 source=$2 memory=$3 sanitizer=$4 link=$5
    shift 5
    if ! "$YACK" llvm --memory="$memory" --arena-reserve=64M \
         "$@" "$source" > "$OUT/$name.ll" 2> "$OUT/$name.build"; then
        fail "$name llvm" "$(head -5 "$OUT/$name.build")"
        return 1
    fi
    if ! clang -O1 -g -fsanitize="$sanitizer" -Wno-override-module \
         $link -o "$OUT/$name" "$OUT/$name.ll" > "$OUT/$name.cc" 2>&1; then
        fail "$name clang" "$(head -5 "$OUT/$name.cc")"
        return 1
    fi
}

sanitizer_hit() {
    grep -Eq 'WARNING: ThreadSanitizer|ERROR: AddressSanitizer|ThreadSanitizer:DEADLYSIGNAL' "$1"
}

run_pool() {
    local name=$1 log="$OUT/$1.log"
    rm -f "$DB" "$DB-shm" "$DB-wal"
    timeout 60 "$OUT/$name" > "$log" 2>&1
    local status=$?
    local readers
    readers=$(grep -c '^reader 1000$' "$log" || true)
    if [ "$status" -ne 0 ] || [ "$readers" -ne 10 ] || ! grep -qx 'done' "$log"; then
        fail "$name run" "status $status, $readers readers"
        tail -5 "$log"
        return
    fi
    if sanitizer_hit "$log"; then
        fail "$name sanitizer" "$(head -10 "$log")"
    else
        echo "ok   $name"
    fi
}




run_closure() {
    local name=$1 log="$OUT/$1.log"
    timeout 30 "$OUT/$name" > "$log" 2>&1
    local status=$?
    if [ "$status" -ne 0 ] || ! grep -qx 'closure 7' "$log"; then
        fail "$name run" "status $status"
        tail -5 "$log"
        return
    fi
    if sanitizer_hit "$log"; then
        fail "$name sanitizer" "$(head -10 "$log")"
    else
        echo "ok   $name"
    fi
}




run_result() {
    local name=$1 expected=$2 log="$OUT/$1.log"
    timeout 30 "$OUT/$name" > "$log" 2>&1
    local status=$?
    if [ "$status" -ne 0 ] || ! grep -qxF "$expected" "$log"; then
        fail "$name run" "status $status"
        tail -5 "$log"
        return
    fi
    if sanitizer_hit "$log"; then
        fail "$name sanitizer" "$(head -10 "$log")"
    else
        echo "ok   $name"
    fi
}



run_short_lived() {
    local name=$1 log="$OUT/$1.log"
    timeout 120 "$OUT/$name" > "$log" 2>&1
    local status=$?
    if [ "$status" -ne 0 ] || ! grep -qx '10000' "$log"; then
        fail "$name run" "status $status"
        tail -5 "$log"
        return
    fi
    if sanitizer_hit "$log"; then
        fail "$name sanitizer" "$(head -10 "$log")"
    else
        echo "ok   $name"
    fi
}





run_channel() {
    local name=$1 expected=$2 log="$OUT/$1.log"
    timeout 120 "$OUT/$name" > "$log" 2>&1
    local status=$?
    if [ "$status" -ne 0 ] || ! grep -qxF "$expected" "$log"; then
        fail "$name run" "status $status"
        tail -5 "$log"
        return
    fi
    if sanitizer_hit "$log"; then
        fail "$name sanitizer" "$(head -10 "$log")"
    else
        echo "ok   $name"
    fi
}

for sanitizer in thread address; do
    quarantine=""
    [ "$sanitizer" = address ] && quarantine="--arena-quarantine=strict"

    compile "pool-$sanitizer" bench/sqlite_pool/main.yack heap \
        "$sanitizer" "-lsqlite3" $quarantine && run_pool "pool-$sanitizer"
    compile "closure-$sanitizer" test/thread_spawn_closure.yack heap \
        "$sanitizer" "" && run_closure "closure-$sanitizer"
    compile "result-int-$sanitizer" test/thread_result_int.yack heap \
        "$sanitizer" "" && run_result "result-int-$sanitizer" "42"
    compile "result-string-$sanitizer" test/thread_result_string.yack heap \
        "$sanitizer" "" && run_result "result-string-$sanitizer" "closure result"
    compile "result-list-$sanitizer" test/thread_result_list.yack heap \
        "$sanitizer" "" && run_result "result-list-$sanitizer" "6"
    compile "result-record-$sanitizer" test/thread_result_record.yack heap \
        "$sanitizer" "" && run_result "result-record-$sanitizer" "record:7"
    compile "short-$sanitizer" test/thread_short_lived.yack heap \
        "$sanitizer" "" && run_short_lived "short-$sanitizer"
    compile "channel-multi-$sanitizer" test/channel_multi_producer.yack heap \
        "$sanitizer" "" && run_channel "channel-multi-$sanitizer" "200020000"
    compile "channel-durable-$sanitizer" test/channel_durable_consumer.yack heap \
        "$sanitizer" "" && run_channel "channel-durable-$sanitizer" "1000000"
    compile "channel-close-$sanitizer" test/channel_close_pending.yack heap \
        "$sanitizer" "" && run_channel "channel-close-$sanitizer" "0"
    compile "channel-receiver-$sanitizer" test/channel_receiver_closed.yack heap \
        "$sanitizer" "" && run_channel "channel-receiver-$sanitizer" "kept value"
    compile "channel-strings-$sanitizer" test/channel_strings.yack heap \
        "$sanitizer" "" && run_channel "channel-strings-$sanitizer" "item3item2item1 15"
    compile "channel-drain-wait-$sanitizer" test/channel_drain_wait.yack heap \
        "$sanitizer" "" && run_channel "channel-drain-wait-$sanitizer" "1000 500500"
    compile "channel-wake-$sanitizer" test/channel_wake.yack heap \
        "$sanitizer" "" && run_channel "channel-wake-$sanitizer" "5 15 0"
    compile "pool-basic-$sanitizer" test/pool_basic.yack heap \
        "$sanitizer" "" && run_channel "pool-basic-$sanitizer" "8 36 | pool.create: size must be >= 1 (got 0) | pool.create: size must be <= 1024 (got 1025)"
    compile "pool-wake-$sanitizer" test/pool_wake.yack heap \
        "$sanitizer" "" && run_channel "pool-wake-$sanitizer" "42 1 0"
done

if [ "$failed" -ne 0 ]; then
    echo "thread sanitizer checks failed"
    exit 1
fi
echo "threads: no data race, no memory error"

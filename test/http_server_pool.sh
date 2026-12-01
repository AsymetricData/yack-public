#!/usr/bin/env bash



set -u
cd "$(dirname "$0")/.."

YACK=./yack
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"; [ -n "${PID:-}" ] && kill "$PID" 2>/dev/null' EXIT
failed=0
PORT="${YACK_HTTP_POOL_PORT:-18130}"

fail() {
    echo "FAIL $1" >&2
    shift
    printf '%s\n' "$@" >&2
    failed=1
}

stop_server() {
    if [ -n "${PID:-}" ]; then
        kill -INT "$PID" 2>/dev/null
        wait "$PID" 2>/dev/null
        STATUS=$?
        PID=""
        [ "$STATUS" -eq 0 ] || fail "server exit $STATUS"
    fi
}

start_server() {
    local loops=$1
    YACK_HTTP_POOL_PORT="$PORT" YACK_HTTP_POOL_LOOPS="$loops" \
        taskset -c 0-3 "$OUT/server" >"$OUT/server-$loops.log" 2>&1 &
    PID=$!
    for _ in $(seq 1 100); do
        if curl -s -m 0.2 -o /dev/null "http://127.0.0.1:$PORT/fast"; then
            return 0
        fi
        sleep 0.02
    done
    fail "server $loops did not start"
    cat "$OUT/server-$loops.log" >&2
    return 1
}

echo "== build =="
if ! "$YACK" build --memory=heap test/http_server_pool_app/src/main.yack \
     "$OUT/server" >"$OUT/build.log" 2>&1; then
    fail "build"
    tail -5 "$OUT/build.log" >&2
    exit 1
fi

for loops in 1 4; do
    start_server "$loops" || continue
    if [ "$loops" = 4 ]; then
        TASKS=$(find "/proc/$PID/task" -mindepth 1 -maxdepth 1 | wc -l)
        [ "$TASKS" -ge 5 ] || fail "loop threads ($TASKS)"
    fi
    for path in /fast /fast /fast /slow; do
        body=$(curl -s -m 3 "http://127.0.0.1:$PORT$path")
        [ "$body" = "$path" ] || fail "body $path" "got: $body"
    done
    stop_server
done



start_server 1 || true
curl -s -m 3 "http://127.0.0.1:$PORT/slow" >"$OUT/slow.out" &
SLOW=$!
sleep 0.1
START=$(date +%s%N)
FAST=$(curl -s -m 3 "http://127.0.0.1:$PORT/fast")
END=$(date +%s%N)
ELAPSED_MS=$(( (END - START) / 1000000 ))
[ "$FAST" = "/fast" ] || fail "fast body" "got: $FAST"
[ "$ELAPSED_MS" -lt 200 ] || fail "fast blocked ${ELAPSED_MS}ms"
wait "$SLOW" 2>/dev/null
[ "$(cat "$OUT/slow.out")" = "/slow" ] || fail "slow body"
stop_server

if [ "$failed" -ne 0 ]; then
    echo "http_server_pool: failed" >&2
    exit 1
fi
echo "ok http_server_pool"

#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-alpage-test"
rm -rf "$OUT"
mkdir -p "$OUT"

PORT=18092
YACK="${YACK:-./yack}"

if curl -s -m 0.2 "http://127.0.0.1:$PORT/" >/dev/null 2>&1; then
    echo "alpage: port $PORT already in use" >&2
    exit 1
fi

"$YACK" build examples/alpage/src/test.yack "$OUT/test" >/dev/null
TEST_OUTPUT=$("$OUT/test")
printf '%s\n' "$TEST_OUTPUT"
if printf '%s\n' "$TEST_OUTPUT" | grep -q 'FAIL'; then
    echo "alpage: in-memory tests failed" >&2
    exit 1
fi


"$YACK" build examples/alpage/src/dispatch_test.yack "$OUT/dispatch" >/dev/null
DISPATCH_OUTPUT=$("$OUT/dispatch")
printf '%s\n' "$DISPATCH_OUTPUT"
if printf '%s\n' "$DISPATCH_OUTPUT" | grep -q 'FAIL'; then
    echo "alpage: dispatch tests failed" >&2
    exit 1
fi


for mode in heap stack; do
    "$YACK" build --memory=$mode examples/alpage_tutorial/src/test.yack \
        "$OUT/tutorial-$mode" >/dev/null
    TUTORIAL_OUTPUT=$("$OUT/tutorial-$mode" | grep -E '^(ok|FAIL)')
    printf '%s\n' "$TUTORIAL_OUTPUT" | sed "s/^/tutorial $mode: /"
    if printf '%s\n' "$TUTORIAL_OUTPUT" | grep -q 'FAIL'; then
        echo "alpage: tutorial tests failed ($mode)" >&2
        exit 1
    fi
done
"$YACK" build examples/alpage_tutorial/src/main.yack "$OUT/tutorial" >/dev/null

if [ -d site ]; then node test/site_snippets.mjs; fi

"$YACK" build examples/alpage/src/main.yack "$OUT/server" >/dev/null
"$OUT/server" >"$OUT/server.log" 2>&1 &
pid=$!
trap 'kill "$pid" 2>/dev/null || true; wait "$pid" 2>/dev/null || true' EXIT

ready=""
for _ in $(seq 1 100); do
    if curl -s -m 0.2 "http://127.0.0.1:$PORT/" >/dev/null 2>&1; then
        ready=1
        break
    fi
    sleep 0.02
done

if [ -z "$ready" ]; then
    echo "alpage: server did not answer" >&2
    cat "$OUT/server.log" >&2
    exit 1
fi

node test/alpage_socket.mjs "$PORT"

body=$(curl -s -m 2 "http://127.0.0.1:$PORT/")
[ "$body" = "hello" ] || { echo "alpage: GET body '$body'" >&2; exit 1; }

status=$(curl -s -m 2 -o /dev/null -w '%{http_code}' "http://127.0.0.1:$PORT/missing")
[ "$status" = "404" ] || { echo "alpage: 404 status '$status'" >&2; exit 1; }

if ! kill -0 "$pid" 2>/dev/null; then
    echo "alpage: server died" >&2
    cat "$OUT/server.log" >&2
    exit 1
fi

kill "$pid" 2>/dev/null || true
wait "$pid" 2>/dev/null || true



WORKERS_PORT="${YACK_ALPAGE_WORKERS_PORT:-18095}"
"$YACK" build --memory=heap test/alpage_workers_app/src/main.yack \
    "$OUT/workers" >/dev/null
for workers in 1 2; do
    YACK_ALPAGE_WORKERS_PORT=$WORKERS_PORT YACK_ALPAGE_WORKERS=$workers \
        "$OUT/workers" >"$OUT/workers-$workers.log" 2>&1 &
    pid=$!
    ready=""
    for _ in $(seq 1 100); do
        if curl -s -m 0.2 "http://127.0.0.1:$WORKERS_PORT/" >/dev/null 2>&1; then
            ready=1
            break
        fi
        sleep 0.02
    done
    if [ -z "$ready" ]; then
        echo "alpage: workers=$workers server did not answer" >&2
        cat "$OUT/workers-$workers.log" >&2
        exit 1
    fi
    tasks=$(find "/proc/$pid/task" -mindepth 1 -maxdepth 1 | wc -l)
    expected=$((workers + 1))
    if [ "$tasks" -lt "$expected" ]; then
        echo "alpage: workers=$workers only $tasks threads" >&2
        exit 1
    fi
    for _ in 1 2 3; do
        body=$(curl -s -m 2 "http://127.0.0.1:$WORKERS_PORT/")
        [ "$body" = "hello" ] || {
            echo "alpage: workers=$workers body '$body'" >&2
            exit 1
        }
    done
    kill -INT "$pid" 2>/dev/null || true
    if ! wait "$pid"; then
        echo "alpage: workers=$workers did not stop cleanly" >&2
        cat "$OUT/workers-$workers.log" >&2
        exit 1
    fi
    pid=""
done



ASYNC_PORT="${YACK_ALPAGE_ASYNC_PORT:-18096}"
"$YACK" build --memory=heap test/alpage_async_app/src/main.yack \
    "$OUT/async" >/dev/null
for loops in 1 2; do
    YACK_ALPAGE_ASYNC_PORT=$ASYNC_PORT YACK_ALPAGE_ASYNC_WORKERS=$loops \
        YACK_ALPAGE_ASYNC_POOL=4 "$OUT/async" \
        >"$OUT/async-$loops.log" 2>&1 &
    pid=$!
    ready=""
    for _ in $(seq 1 100); do
        if curl -s -m 0.2 "http://127.0.0.1:$ASYNC_PORT/fast" >/dev/null 2>&1; then
            ready=1
            break
        fi
        sleep 0.02
    done
    if [ -z "$ready" ]; then
        echo "alpage: async loops=$loops server did not answer" >&2
        cat "$OUT/async-$loops.log" >&2
        exit 1
    fi
    tasks=$(find "/proc/$pid/task" -mindepth 1 -maxdepth 1 | wc -l)
    expected=$((loops + 4 + 1))
    if [ "$tasks" -lt "$expected" ]; then
        echo "alpage: async loops=$loops only $tasks threads" >&2
        exit 1
    fi
    for path in /fast /fast /slow; do
        body=$(curl -s -m 2 "http://127.0.0.1:$ASYNC_PORT$path")
        [ "$body" = "${path#/}" ] || {
            echo "alpage: async loops=$loops $path '$body'" >&2
            exit 1
        }
    done


    slow_head=$(curl -si -m 2 "http://127.0.0.1:$ASYNC_PORT/slow")
    case "$slow_head" in
        *"X-Frame-Options: DENY"*) ;;
        *)
            echo "alpage: async loops=$loops /slow missing X-Frame-Options" >&2
            exit 1
            ;;
    esac
    fast_head=$(curl -si -m 2 "http://127.0.0.1:$ASYNC_PORT/fast")
    case "$fast_head" in
        *"X-Frame-Options: DENY"*) ;;
        *)
            echo "alpage: async loops=$loops /fast missing X-Frame-Options" >&2
            exit 1
            ;;
    esac

    guard_status=$(curl -s -m 2 -o "$OUT/async-guard.out" \
        -w '%{http_code}' "http://127.0.0.1:$ASYNC_PORT/guard")
    [ "$guard_status" = "401" ] || {
        echo "alpage: async loops=$loops /guard status '$guard_status'" >&2
        exit 1
    }
    [ "$(cat "$OUT/async-guard.out")" = "login required" ] || {
        echo "alpage: async loops=$loops /guard body" >&2
        exit 1
    }
    guard_ok=$(curl -s -m 2 -H 'x-user: alice' \
        "http://127.0.0.1:$ASYNC_PORT/guard")
    [ "$guard_ok" = "alice" ] || {
        echo "alpage: async loops=$loops /guard with header '$guard_ok'" >&2
        exit 1
    }
    lookup_status=$(curl -s -m 2 -o /dev/null \
        -w '%{http_code}' "http://127.0.0.1:$ASYNC_PORT/lookup")
    [ "$lookup_status" = "404" ] || {
        echo "alpage: async loops=$loops /lookup status '$lookup_status'" >&2
        exit 1
    }
    lookup_ok=$(curl -s -m 2 "http://127.0.0.1:$ASYNC_PORT/lookup?q=42")
    [ "$lookup_ok" = "42" ] || {
        echo "alpage: async loops=$loops /lookup?q=42 '$lookup_ok'" >&2
        exit 1
    }
    if [ "$loops" = 1 ]; then
        curl -s -m 3 "http://127.0.0.1:$ASYNC_PORT/slow" >"$OUT/async-slow.out" &
        SLOW=$!
        sleep 0.05
        START=$(date +%s%N)
        FAST=$(curl -s -m 3 "http://127.0.0.1:$ASYNC_PORT/fast")
        END=$(date +%s%N)
        ELAPSED_MS=$(( (END - START) / 1000000 ))
        [ "$FAST" = "fast" ] || {
            echo "alpage: async fast body '$FAST'" >&2
            exit 1
        }
        [ "$ELAPSED_MS" -lt 200 ] || {
            echo "alpage: async fast blocked ${ELAPSED_MS}ms" >&2
            exit 1
        }
        wait "$SLOW" 2>/dev/null
        [ "$(cat "$OUT/async-slow.out")" = "slow" ] || {
            echo "alpage: async slow body" >&2
            exit 1
        }
    fi
    kill -INT "$pid" 2>/dev/null || true
    if ! wait "$pid"; then
        echo "alpage: async loops=$loops did not stop cleanly" >&2
        cat "$OUT/async-$loops.log" >&2
        exit 1
    fi
    pid=""
done



"$YACK" build --memory=stack --arena-reserve=64M \
    examples/alpage/src/main.yack "$OUT/server-stack" >/dev/null
"$OUT/server-stack" >"$OUT/server-stack.log" 2>&1 &
pid=$!

ready=""
for _ in $(seq 1 100); do
    if curl -s -m 0.2 "http://127.0.0.1:$PORT/" >/dev/null 2>&1; then
        ready=1
        break
    fi
    sleep 0.02
done

if [ -z "$ready" ]; then
    echo "alpage: stack server did not answer" >&2
    cat "$OUT/server-stack.log" >&2
    exit 1
fi

if command -v wrk >/dev/null 2>&1; then
    if ! wrk -t2 -c10 -d2s "http://127.0.0.1:$PORT/" \
         >"$OUT/stack.wrk" 2>&1; then
        echo "alpage: stack wrk failed" >&2
        cat "$OUT/stack.wrk" >&2
        exit 1
    fi
    count=$(awk '/requests in/ { print $1 }' "$OUT/stack.wrk")
    if [ "${count:-0}" -lt 10000 ]; then
        echo "alpage: stack only ${count:-0} requests" >&2
        cat "$OUT/stack.wrk" >&2
        exit 1
    fi
fi

if ! kill -0 "$pid" 2>/dev/null; then
    echo "alpage: stack server died" >&2
    cat "$OUT/server-stack.log" >&2
    exit 1
fi

echo "ok alpage stack"
echo "ok alpage"

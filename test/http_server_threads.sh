#!/usr/bin/env bash




set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-http-server-threads"
rm -rf "$OUT"
mkdir -p "$OUT"
PORT="${YACK_HTTP_THREADS_PORT:-18094}"
YACK="${YACK:-./yack}"
APP=test/http_server_threads_app

if curl -s -m 0.2 "http://127.0.0.1:$PORT/" >/dev/null 2>&1; then
    echo "http_server_threads: port $PORT already in use" >&2
    exit 1
fi

pid=""
cleanup() {
    if [ -n "$pid" ]; then
        kill -INT "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
}
trap cleanup EXIT

"$YACK" build "$APP/src/main.yack" "$OUT/server" >/dev/null
YACK_HTTP_THREADS_PORT="$PORT" "$OUT/server" >"$OUT/server.log" 2>&1 &
pid=$!

for _ in $(seq 1 200); do
    if curl -s -m 0.5 -o /dev/null "http://127.0.0.1:$PORT/"; then
        break
    fi
    sleep 0.02
done
if ! curl -s -m 0.5 "http://127.0.0.1:$PORT/" >/dev/null; then
    echo "http_server_threads: server did not answer" >&2
    cat "$OUT/server.log" >&2
    exit 1
fi

threads=$(find "/proc/$pid/task" -mindepth 1 -maxdepth 1 -type d 2>/dev/null | wc -l)
if [ "$threads" -lt 4 ]; then
    echo "http_server_threads: only $threads kernel thread(s), expected 4" >&2
    exit 1
fi

ok=0
for _ in $(seq 1 50); do
    body=$(curl -s -m 2 "http://127.0.0.1:$PORT/")
    if [ "$body" = "threaded" ]; then
        ok=$((ok + 1))
    fi
done
if [ "$ok" -ne 50 ]; then
    echo "http_server_threads: $ok/50 responses" >&2
    cat "$OUT/server.log" >&2
    exit 1
fi

kill -INT "$pid"
set +e
wait "$pid"
status=$?
set -e
pid=""
if [ "$status" -ne 0 ]; then
    echo "http_server_threads: exit $status after SIGINT" >&2
    cat "$OUT/server.log" >&2
    exit 1
fi

echo "http_server_threads: 4 loops, 50/50 responses, clean stop"

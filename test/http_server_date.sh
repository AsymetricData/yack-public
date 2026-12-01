#!/usr/bin/env bash





set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-http-date-test"
rm -rf "$OUT"
mkdir -p "$OUT"

YACK="${YACK:-./yack}"
PORT="${PORT:-18670}"
pid=""

cleanup() {
    if [ -n "$pid" ]; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
        pid=""
    fi
}
trap cleanup EXIT

if curl -s -m 0.2 -o /dev/null "http://127.0.0.1:$PORT/" 2>/dev/null; then
    echo "http_server_date: port $PORT already in use" >&2
    exit 1
fi

"$YACK" build test/http_server_app/src/main.yack "$OUT/app" >/dev/null

YACK_HTTP_PORT="$PORT" YACK_HTTP_REQUEST_TIMEOUT_MS=500 \
    "$OUT/app" >"$OUT/app.log" 2>&1 &
pid=$!

ready=""
for _ in $(seq 1 200); do
    if (exec 3<>"/dev/tcp/127.0.0.1/$PORT") 2>/dev/null; then
        ready=1
        break
    fi
    sleep 0.02
done
if [ -z "$ready" ]; then
    cat "$OUT/app.log" >&2
    echo "http_server_date: server did not listen" >&2
    exit 1
fi

node test/http_server_date.mjs "$PORT"

#!/usr/bin/env bash












set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-http-corpus"
REFERENCE=test/http_response_corpus.expected
RECORD=0
if [ "${1:-}" = "--record" ]; then RECORD=1; fi

rm -rf "$OUT"
mkdir -p "$OUT"

YACK="${YACK:-./yack}"
BASE_PORT="${PORT:-18640}"
WEBAPP_PORT="${WEBAPP_PORT:-18087}"
pid=""

cleanup() {
    if [ -n "$pid" ]; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
        pid=""
    fi
}
trap cleanup EXIT

fail() {
    echo "FAIL corpus $1: $2" >&2
    exit 1
}

pick_port() {
    local candidate=$BASE_PORT attempt
    for attempt in $(seq 1 40); do
        if ! (exec 3<>"/dev/tcp/127.0.0.1/$candidate") 2>/dev/null; then
            echo "$candidate"
            return 0
        fi
        candidate=$((candidate + 1))
    done
    return 1
}

wait_port() {
    local port=$1 i
    for i in $(seq 1 400); do
        if (exec 3<>"/dev/tcp/127.0.0.1/$port") 2>/dev/null; then
            return 0
        fi
        sleep 0.02
    done
    return 1
}

start_server() {
    local name=$1 port=$2
    shift 2
    env YACK_HTTP_PORT="$port" "$@" >"$OUT/$name.log" 2>&1 &
    pid=$!
    if ! wait_port "$port"; then
        cat "$OUT/$name.log" >&2
        fail "$name" "server did not listen on port $port"
    fi
}

stop_server() {
    kill -TERM "$pid" 2>/dev/null || true
    wait "$pid" 2>/dev/null || true
    pid=""
    sleep 0.05
}

capture() {
    local name=$1 port=$2 group=$3
    node test/http_response_corpus.mjs "$port" "$group" >"$OUT/$name.http" \
        || fail "$name" "request corpus failed"
}

if curl -s -m 0.2 -o /dev/null "http://127.0.0.1:$WEBAPP_PORT/" 2>/dev/null; then
    fail webapp "port $WEBAPP_PORT already in use"
fi

"$YACK" build test/http_server_app/src/main.yack "$OUT/app" >/dev/null
"$YACK" build bench/http_json/server.yack "$OUT/json" >/dev/null

"$YACK" build examples/webapp/src/main.yack "$OUT/webapp" >/dev/null
"$YACK" build test/http_response_corpus_app/src/main.yack "$OUT/ranges" >/dev/null

PORT_APP="$(pick_port)" || fail port "no free port near $BASE_PORT"
PORT_JSON="$(pick_port)" || fail port "no free port near $BASE_PORT"
if [ "$PORT_JSON" = "$PORT_APP" ]; then PORT_JSON=$((PORT_JSON + 1)); fi
PORT_SMALL=$((PORT_JSON + 1))
PORT_RANGES=$((PORT_JSON + 2))

start_server app "$PORT_APP" "$OUT/app"
capture app "$PORT_APP" app
stop_server



start_server small "$PORT_SMALL" YACK_HTTP_MAX_RESPONSE_BYTES=4096 "$OUT/app"
capture app-small "$PORT_SMALL" app-small-response
stop_server

start_server ranges "$PORT_RANGES" "$OUT/ranges"
capture ranges "$PORT_RANGES" ranges
stop_server

start_server json "$PORT_JSON" "$OUT/json"
capture json "$PORT_JSON" json
stop_server

"$OUT/webapp" >"$OUT/webapp.log" 2>&1 &
pid=$!
if ! wait_port "$WEBAPP_PORT"; then
    cat "$OUT/webapp.log" >&2
    fail webapp "server did not listen on port $WEBAPP_PORT"
fi
capture webapp "$WEBAPP_PORT" webapp
stop_server

{
    cat "$OUT/app.http"
    cat "$OUT/app-small.http"
    cat "$OUT/json.http"
    cat "$OUT/ranges.http"
    cat "$OUT/webapp.http"
} >"$OUT/combined.http"
mv "$OUT/combined.http" "$OUT/responses.http"

if [ "$RECORD" = "1" ]; then
    cp "$OUT/responses.http" "$REFERENCE"
    echo "ok corpus recorded $(wc -l <"$REFERENCE") lines"
    exit 0
fi

if [ ! -f "$REFERENCE" ]; then
    fail reference "missing $REFERENCE (run with --record)"
fi

if ! diff -u "$REFERENCE" "$OUT/responses.http" >"$OUT/diff.txt"; then
    head -n 80 "$OUT/diff.txt" >&2
    fail responses "raw responses differ from $REFERENCE (full diff: $OUT/diff.txt)"
fi

echo "ok http response corpus"

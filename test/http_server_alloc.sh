#!/usr/bin/env bash









set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-http-alloc-test"
rm -rf "$OUT"
mkdir -p "$OUT"

YACK="${YACK:-./yack}"







EXPECTED_ALLOCS="${EXPECTED_ALLOCS:-167}"
REQUESTS=200
BASE_PORT="${PORT:-18672}"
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
    echo "FAIL http_server alloc: $1" >&2
    exit 1
}

pick_port() {
    local candidate=$1 attempt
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
    for i in $(seq 1 200); do
        if (exec 3<>"/dev/tcp/127.0.0.1/$port") 2>/dev/null; then
            return 0
        fi
        sleep 0.02
    done
    return 1
}

"$YACK" build --trace-alloc bench/http_json/server.yack "$OUT/srv" >/dev/null

run_case() {
    local tag=$1 port=$2 count=$3
    YACK_HTTP_PORT="$port" "$OUT/srv" >/dev/null 2>"$OUT/$tag.trace" &
    pid=$!
    if ! wait_port "$port"; then
        cat "$OUT/$tag.log" >&2 2>/dev/null || true
        fail "$tag server did not listen"
    fi
    if [ "$count" -gt 0 ]; then
        local urls="" i
        for i in $(seq 1 "$count"); do
            urls="$urls http://127.0.0.1:$port/sum"
        done

        curl -s -o /dev/null \
            -d @bench/http_json/body.json $urls >/dev/null
    fi
    kill -TERM "$pid" 2>/dev/null || true
    wait "$pid" 2>/dev/null || true
    pid=""
    local allocs frees
    allocs=$(grep -c '^\[yack\] alloc ' "$OUT/$tag.trace" || true)
    frees=$(grep -c '^\[yack\] free ' "$OUT/$tag.trace" || true)
    printf '%s %s %s\n' "$tag" "$allocs" "$frees"
}

PORT_IDLE="$(pick_port "$BASE_PORT")" || fail port
PORT_LOAD="$(pick_port "$((BASE_PORT + 1))")" || fail port

read -r _ idle_allocs idle_frees < <(run_case idle "$PORT_IDLE" 0)
read -r _ load_allocs load_frees < <(run_case load "$PORT_LOAD" "$REQUESTS")

per_request=$(( (load_allocs - idle_allocs) / REQUESTS ))
if [ "$per_request" -ne "$EXPECTED_ALLOCS" ]; then
    fail "expected $EXPECTED_ALLOCS allocations/request, got $per_request (idle=$idle_allocs load=$load_allocs)"
fi
echo "ok http_server alloc count $per_request/request"

idle_net=$(( idle_frees - idle_allocs ))
load_net=$(( load_frees - load_allocs ))
if [ "$idle_net" -ne "$load_net" ]; then
    fail "request allocations leak: idle net=$idle_net load net=$load_net"
fi
echo "ok http_server alloc no leak"

echo "ok http_server allocations"

#!/usr/bin/env bash



set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-web-render-test"
rm -rf "$OUT"
mkdir -p "$OUT"

YACK="${YACK:-./yack}"
ulimit -v 4000000

check() {
    local name=$1 source=$2 expected=$3
    "$YACK" build "$source" "$OUT/$name" >/dev/null
    local output count
    output=$("$OUT/$name")
    printf '%s\n' "$output"
    count=$(printf '%s\n' "$output" | grep -c '^ok ')
    if printf '%s\n' "$output" | grep -q '^FAIL' || [ "$count" -ne "$expected" ]; then
        echo "web_render: $name failed ($count/$expected checks passed)" >&2
        exit 1
    fi
}

check response test/web_render_app/src/response.yack 5
check html test/web_render_app/src/html.yack 6

echo "ok web render"

#!/usr/bin/env bash







set -u

cd "$(dirname "$0")/.."

YACK=${YACK:-./yack}
GOLDEN=test/golden/link.txt
CHECK=0
case "${1:-}" in
    --check) CHECK=1 ;;
    "") ;;
    *) printf 'usage: %s [--check]\n' "$0" >&2; exit 2 ;;
esac

TMP=$(mktemp -d "${TMPDIR:-/tmp}/yacklinkXXXXXX")
trap 'rm -rf "$TMP"' EXIT
export YACK_CACHE="$TMP/cache"
export YACK_PRINT_LINK=1





if ! printf 'int main(void) { return 0; }\n' |
       clang -x c - -lcrypto -o /dev/null >/dev/null 2>&1; then
    mkdir -p "$TMP/lib"
    for candidate in /usr/lib/*/libcrypto.so.* /usr/lib/libcrypto.so.* \
                     /lib/*/libcrypto.so.*; do
        if [ -f "$candidate" ]; then
            ln -s "$candidate" "$TMP/lib/libcrypto.so"
            export LIBRARY_PATH="$TMP/lib${LIBRARY_PATH:+:$LIBRARY_PATH}"
            break
        fi
    done
fi



escaped=${TMP//./\\.}
actual="$TMP/links.txt"
: > "$actual"

cases=(plain openssl_import openssl_call sqlite json_fast_import json_fast_call)

for name in "${cases[@]}"; do
    output="$TMP/$name"
    log="$TMP/$name.build.log"
    if ! "$YACK" build "test/link/$name.yack" "$output" > "$log" 2>&1; then
        printf 'FAIL build %s\n' "$name" >&2
        tail -n 20 "$log" >&2
        exit 1
    fi
    count=$(grep -c '^yack-link: ' "$log" || true)
    if [ "$count" != 1 ]; then
        printf 'FAIL %s: expected one yack-link line, got %s\n' "$name" "$count" >&2
        tail -n 20 "$log" >&2
        exit 1
    fi
    grep '^yack-link: ' "$log" |
        sed -e "s|$escaped/cache|<TMP>|g" \
            -e "s|$escaped|<TMP>|g" \
            -e "s|<TMP>/\([^' ]*\)-[0-9][0-9]*\.o|<TMP>/\1-<KEY>.o|g" >> "$actual"
done

if [ "$CHECK" = 1 ]; then
    if diff -u "$GOLDEN" "$actual"; then
        printf 'link snapshot: ok (%s cases)\n' "${#cases[@]}"
        exit 0
    fi
    printf 'link snapshot: FAIL (diff above)\n' >&2
    exit 1
fi

mkdir -p "$(dirname "$GOLDEN")"
cp "$actual" "$GOLDEN"
printf 'link snapshot: wrote %s (%s cases)\n' "$GOLDEN" "${#cases[@]}"

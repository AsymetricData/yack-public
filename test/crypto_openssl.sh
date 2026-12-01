#!/usr/bin/env bash




set -u

cd "$(dirname "$0")/.."
YACK=${1:-./yack}



if ! printf 'int main(void) { return 0; }\n' |
     clang -x c - -lcrypto -o /dev/null >/dev/null 2>&1; then
    echo "skip: libcrypto.so is not installed (libssl-dev)"
    exit 0
fi

TIMEOUT=120
output=$(LC_ALL=C timeout "$TIMEOUT" "$YACK" run test/crypto_openssl_parity.yack 2>&1)
status=$?

if [ "$status" -ne 0 ]; then
    echo "$output" | tail -n 20
    echo "crypto/openssl parity: run failed with $status"
    exit 1
fi

case "$output" in
    parity\ *)
        passed=$(printf '%s' "$output" | sed -n 's/^parity \([0-9]*\)\/\([0-9]*\).*$/\1/p')
        total=$(printf '%s' "$output" | sed -n 's/^parity \([0-9]*\)\/\([0-9]*\).*$/\2/p')
        if [ -n "$passed" ] && [ "$passed" = "$total" ] && [ "$total" != "0" ]; then
            echo "$output"
            exit 0
        fi
        ;;
esac

echo "$output" | tail -n 20
echo "crypto/openssl parity: unexpected output"
exit 1

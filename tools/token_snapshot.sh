#!/bin/sh
set -eu

YACK=${YACK:-./yack}

if [ ! -x "$YACK" ]; then
  echo "token_snapshot: no executable at $YACK (run make yack first)" >&2
  exit 1
fi

git ls-files '*.yack' | while IFS= read -r file; do
  "$YACK" tokens "$file" |
    sed -e 's/^[0-9][0-9]*:[0-9][0-9]*  //' |
    awk -v file="$file" '{ print file "\t" $0 }'
done

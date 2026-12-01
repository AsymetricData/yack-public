#!/usr/bin/env bash

















set -u
cd "$(dirname "$0")/.."
YACK=${YACK:-./yack}


MIN_FILES=${CHECK_REGION_MIN_FILES:-100}
if [ ! -x "$YACK" ]; then
  printf 'check_region_init: YACK is not an executable file: %s\n' "$YACK" >&2
  exit 1
fi
export YACK

one() {
  file=$1



  out=$("$YACK" llvm --memory=stack "$file" 2>&1)
  if [ $? -ne 0 ]; then



    if printf '%s\n' "$out" | grep -qE 'error\[(E07|E052[5-7])'; then
      printf 'STACK_REJECT\t%s\n' "$file"
    elif ! "$YACK" llvm "$file" >/dev/null 2>&1; then
      printf 'SKIP\t%s\n' "$file"
    else
      printf 'COMPILE_FAIL\t%s\n' "$file"
    fi
    return
  fi
  printf 'ANALYSED\t%s\n' "$file"
  printf '%s\n' "$out" |
  awk -v file="$file" '
    function isLabel(line) {
      return line ~ /^[A-Za-z_.][A-Za-z0-9_.]*:/
    }
    /^define / {
      fn=$0; hasInit=0; hasLazy=0; marks=0; inEntry=1; clearReg=""
      next
    }
    /^}$/ && fn != "" {





      if (marks && !hasInit && !hasLazy)
        printf "OFFENDER\t%s: %s\n", file, fn
      fn=""
      next
    }
    fn != "" {
      if (isLabel($0))
        inEntry = ($0 ~ /^entry:/)
      if ($0 ~ /call void @yack_region_init/)
        hasInit=1
      if ($0 ~ /call i64 @yack_region_mark|call void @yack_region_release/)
        marks=1


      if (inEntry && index($0, "%yack.region, ptr %region, i32 0, i32 0") > 0) {
        split($0, parts, " = ")
        clearReg = parts[1]
      }
      if (inEntry && clearReg != "" &&
          index($0, "store ptr null, ptr " clearReg) > 0)
        hasLazy=1
    }'
}
export -f one




raw=$(find test -name '*.yack' -print |
      xargs -d '\n' -r -P 4 -I{} bash -c 'one "$@"' _ {})

count() {
  printf '%s\n' "$raw" | awk -F'\t' -v kind="$1" '$1 == kind { n++ } END { print n+0 }'
}
analysed=$(count ANALYSED)
skipped=$(count SKIP)
rejects=$(count STACK_REJECT)
failed=$(count COMPILE_FAIL)
offenders=$(printf '%s\n' "$raw" |
            awk -F'\t' '$1 == "OFFENDER" { print $2 }')

printf 'check_region_init: analysed %s file(s), skipped %s (rejected in heap too), stack rejects %s (E07*/E052*, checked by stack_diff.sh), %s compilation failure(s)\n' \
  "$analysed" "$skipped" "$rejects" "$failed"

if [ "$analysed" -lt "$MIN_FILES" ]; then
  printf 'check_region_init: only %s file(s) analysed (minimum %s; wrong directory or broken file list?)\n' \
    "$analysed" "$MIN_FILES" >&2
  exit 1
fi
if [ "$failed" -ne 0 ]; then
  printf '%s\n' "$raw" |
    awk -F'\t' '$1 == "COMPILE_FAIL" { print "  " $2 }' >&2
  printf 'check_region_init: %s stack-only compile failure(s)\n' "$failed" >&2
  exit 1
fi
if [ -n "$offenders" ]; then
  printf '%s\n' "$offenders"
  exit 1
fi

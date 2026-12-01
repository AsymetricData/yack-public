#!/usr/bin/env bash
set -u

cd "$(dirname "$0")/.."

YACK=./yack
YACK_ABS=$PWD/yack







TMP_ROOT=$(mktemp -d)
TMP=$TMP_ROOT
trap 'rm -rf "$TMP_ROOT"' EXIT
mkdir -p "$TMP_ROOT/out"



SHARED=$TMP_ROOT/shared
mkdir -p "$SHARED"






NO_CORE_SO=
if cc -shared -fPIC -O2 -o "$TMP_ROOT/no-core.so" test/no_core.c \
     >"$TMP_ROOT/no-core.log" 2>&1; then
  NO_CORE_SO=$TMP_ROOT/no-core.so
fi


if [ -z "${JOBS:-}" ]; then
  JOBS=$(nproc 2>/dev/null || printf '4')
  [ "$JOBS" -gt 8 ] && JOBS=8
fi






SEQ=0
SEQ5=
OUT_DIR=$TMP_ROOT/out

take_seq() {
  SEQ=$((SEQ + 1))
  SEQ5=$(printf '%05d' "$SEQ")
}


barrier() {
  wait
}









SEQUENTIAL_HELPERS=' expect_ext_bounded '
SEQUENTIAL_NAMES='^(extern_|file_module$|fs_module$|codegen_io_roundtrip$|stdlib_ffi_)'

is_sequential() {
  local helper=${1#_} name=${2:-}
  case $SEQUENTIAL_HELPERS in
    *" $helper "*) return 0 ;;
  esac
  [ -n "$name" ] && [[ $name =~ $SEQUENTIAL_NAMES ]]
}









run_job() {
  local helper=$1
  shift
  local name=${1:-}
  if [ "${IN_JOB:-0}" = 1 ]; then
    "$helper" "$@"
    return
  fi
  take_seq
  local seq=$SEQ5 out=$OUT_DIR/$SEQ5 start end
  if is_sequential "$helper" "$name"; then
    if [ -n "${SHOW_TIMES:-}" ]; then start=$(date +%s%N); fi
    barrier
    JOB_OUT=1 FAILED_FILE=$out.failed "$helper" "$@" >"$out" 2>&1
    if [ -n "${SHOW_TIMES:-}" ]; then
      end=$(date +%s%N)
      printf '%s %s\n' $(( (end - start) / 1000000 )) "$name" > "$out.time"
    fi
    return
  fi
  while [ "$(jobs -rp | wc -l)" -ge "$JOBS" ]; do
    wait -n
  done
  (
    IN_JOB=1 JOB_OUT=1 FAILED_FILE=$out.failed
    TMP=$TMP_ROOT/job.$seq
    mkdir -p "$TMP"
    trap - EXIT
    if [ -n "${SHOW_TIMES:-}" ]; then local_start=$(date +%s%N); fi
    "$helper" "$@"
    if [ -n "${SHOW_TIMES:-}" ]; then
      printf '%s %s\n' $(( ($(date +%s%N) - local_start) / 1000000 )) "$name" \
        > "$out.time"
    fi
  ) >"$out" 2>&1 &
}

failed=0

pass() {
  if [ -n "${JOB_OUT:-}" ]; then
    printf 'ok   %s\n' "$1"
    return
  fi
  take_seq
  printf 'ok   %s\n' "$1" >> "$OUT_DIR/$SEQ5"
}




pass_script() {
  take_seq
  if [ -n "${2:-}" ]; then
    printf '%s\n' "$2" >> "$OUT_DIR/$SEQ5"
  fi
  printf 'ok   %s\n' "$1" >> "$OUT_DIR/$SEQ5"
}





skip_stack() {
  if [ -n "${JOB_OUT:-}" ]; then
    printf 'skip %s (stack mode paused, ADR 0005)\n' "$1"
    return
  fi
  take_seq
  printf 'skip %s (stack mode paused, ADR 0005)\n' "$1" >> "$OUT_DIR/$SEQ5"
}

fail() {
  if [ -n "${JOB_OUT:-}" ]; then
    printf 'FAIL %s\n' "$1"
    failed=1
    if [ -n "${FAILED_FILE:-}" ]; then
      : > "$FAILED_FILE"
    fi
    if [ "$#" -gt 1 ]; then
      shift
      printf '     %s\n' "$@"
    fi
    return
  fi
  take_seq
  {
    printf 'FAIL %s\n' "$1"
    if [ "$#" -gt 1 ]; then
      shift
      printf '     %s\n' "$@"
    fi
  } >> "$OUT_DIR/$SEQ5"
  : > "$OUT_DIR/$SEQ5.failed"
  failed=1
}

expect_check() {
  local name=$1
  local file=$2
  local output status
  output=$("$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "expected success, got exit $status"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_warning() {
  local name=$1
  local code=$2
  local file=$3
  local expected=${4:-}
  local output status
  output=$("$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "warning should not fail the check, got exit $status"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing warning $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if [ -n "$expected" ] && ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing message [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_no_warning() {
  local name=$1
  local code=$2
  local file=$3
  local output status
  output=$("$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "check failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "unexpected warning $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_alloc_warning() {
  skip_stack "$1"; return  # paused, ADR 0005
  local name=$1
  local code=$2
  local file=$3
  local output status
  output=$("$YACK" alloc-map --memory=stack "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "alloc-map should succeed, got exit $status"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing warning $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}


expect_ssa() {
  local name=$1
  local file=$2
  local output
  output=$("$YACK" ssa "$file" 2>&1)
  if [ $? -ne 0 ]; then
    fail "$name" "ssa failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! diff -u "${file%.yack}.ssa" <(printf '%s\n' "$output") > "$TMP/$name.diff"; then
    fail "$name" "ssa dump differs"
    sed 's/^/     /' "$TMP/$name.diff" | head -40
    return
  fi
  pass "$name"
}





expect_ssa_loans() {
  local name=$1
  local file=$2
  local golden=$3
  if ! "$YACK" ssa --loans "$file" > "$TMP/$name.loans" 2>&1; then
    fail "$name" "ssa --loans failed"
    sed 's/^/     /' "$TMP/$name.loans" | head -20
    return
  fi
  if ! diff -u "$golden" "$TMP/$name.loans" > "$TMP/$name.diff"; then
    fail "$name" "loan dump differs"
    sed 's/^/     /' "$TMP/$name.diff" | head -40
    return
  fi
  "$YACK" ssa "$file" > "$TMP/$name.plain" 2>&1
  if ! "$YACK" ssa-fmt "$TMP/$name.loans" > "$TMP/$name.round" 2>&1 \
     || ! diff -q "$TMP/$name.plain" "$TMP/$name.round" > /dev/null; then
    fail "$name" "ssa-fmt does not read the loan dump back to the plain dump"
    return
  fi
  pass "$name"
}




expect_ssa_roundtrip() {
  local name=$1
  local file=$2
  local status
  "$YACK" ssa "$file" > "$TMP/$name.dump" 2>&1
  status=$?
  if [ $status -ne 0 ]; then
    fail "$name" "ssa failed"
    sed 's/^/     /' "$TMP/$name.dump"
    return
  fi
  if ! "$YACK" ssa-fmt "$TMP/$name.dump" > "$TMP/$name.round" 2>&1; then
    fail "$name" "ssa-fmt rejected a dump it wrote"
    sed 's/^/     /' "$TMP/$name.round" | head -20
    return
  fi
  if ! diff -u "$TMP/$name.dump" "$TMP/$name.round" > "$TMP/$name.rt.diff"; then
    fail "$name" "round-trip differs"
    sed 's/^/     /' "$TMP/$name.rt.diff" | head -40
    return
  fi


  if ! "$YACK" ssa-check "$TMP/$name.dump" > "$TMP/$name.check" 2>&1; then
    fail "$name" "ssa-check rejected a dump yack accepted"
    sed 's/^/     /' "$TMP/$name.check" | head -20
    return
  fi
  pass "$name"
}





expect_ssa_reject() {
  local file=$1
  local name
  name=ssa_reject_$(basename "$file" .ssa)
  local expected output
  expected=$(sed -n '1s/^# expect: //p' "$file")
  if [ -z "$expected" ]; then
    fail "$name" "first line is not '# expect: <substring>'"
    return
  fi
  output=$("$YACK" ssa-check "$file" 2>&1)
  if [ $? -eq 0 ]; then
    fail "$name" "expected rejection"
    return
  fi
  if ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing finding [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  local control=${file%.ssa}.ok.ssa
  if [ -f "$control" ]; then
    if ! "$YACK" ssa-check "$control" > "$TMP/$name.ok" 2>&1; then
      fail "$name" "control ${control##*/} was rejected"
      sed 's/^/     /' "$TMP/$name.ok"
      return
    fi
  fi
  pass "$name"
}



expect_arena() {
  local name=$1
  local file=$2
  local memory=$3
  local output
  if [ "$memory" = stack ]; then skip_stack "$name"; return; fi  # paused, ADR 0005
  output=$("$YACK" arena --memory="$memory" "$file" 2>/dev/null)
  if [ $? -ne 0 ]; then
    fail "$name" "arena report failed"
    return
  fi
  if ! diff -u "${file%.yack}.$memory.out" <(printf '%s\n' "$output") > "$TMP/$name.diff"; then
    fail "$name" "arena report differs"
    sed 's/^/     /' "$TMP/$name.diff" | head -40
    return
  fi
  pass "$name"
}

expect_error() {
  local name=$1
  local code=$2
  local file=$3
  local expected=${4:-}
  local output status
  output=$("$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "expected rejection"
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if [ -n "$expected" ] && ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing message [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}



expect_error_stack() {
  skip_stack "$1"; return  # paused, ADR 0005
  local name=$1
  local code=$2
  local file=$3
  local expected=${4:-}
  local output status
  output=$("$YACK" check --memory=stack "$file" 2>&1)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "expected rejection"
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if [ -n "$expected" ] && ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing message [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}


expect_check_terminates() {
  local name=$1
  local file=$2
  timeout 20 "$YACK" check "$file" >/dev/null 2>&1
  if [ "$?" -eq 124 ]; then
    fail "$name" "check did not finish in 20 s"
    return
  fi
  pass "$name"
}








expect_multi() {
  local file=$1
  local name=multi_$(basename "$file" .yack)
  local expect refute output status code
  expect=$(sed -n 's/^(\*[[:space:]]*expect:[[:space:]]*\(.*\)[[:space:]]*\*)[[:space:]]*$/\1/p' "$file")
  refute=$(sed -n 's/^(\*[[:space:]]*refute:[[:space:]]*\(.*\)[[:space:]]*\*)[[:space:]]*$/\1/p' "$file")
  if [ -z "$expect" ]; then
    fail "$name" "missing expect marker"
    return
  fi
  output=$("$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "expected rejection"
    return
  fi
  for code in $expect; do
    if ! printf '%s' "$output" | grep -q "\[$code\]"; then
      fail "$name" "missing $code"
      printf '%s\n' "$output" | sed 's/^/     /'
      return
    fi
  done
  for code in $refute; do
    if printf '%s' "$output" | grep -q "\[$code\]"; then
      fail "$name" "unexpected cascade $code"
      printf '%s\n' "$output" | sed 's/^/     /'
      return
    fi
  done
  pass "$name"
}




expect_internal_error() {
  local name=$1
  local phase=$2
  local context=$3
  local file=$4
  local output status
  output=$(YACK_INTERNAL_ERROR_TEST="$phase" "$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -ne 70 ]; then
    fail "$name" "expected exit 70, got $status"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" |
       grep -Fq "internal error[E0902]: Fail: internal error test"; then
    fail "$name" "missing the E0902 message"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -Fq "while $context"; then
    fail "$name" "missing context [while $context]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" |
       grep -Fq "https://github.com/AsymetricData/yack-public/issues"; then
    fail "$name" "missing the report URL"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -q "unhandled exception"; then
    fail "$name" "raw unhandled exception leaked"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_resolve() {
  local name=$1
  local file=$2
  local expected=$3
  local output status
  output=$("$YACK" resolve "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "resolve failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -q "$expected"; then
    fail "$name" "missing [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_types() {
  local name=$1
  local file=$2
  local expected=$3
  local output status
  output=$("$YACK" types "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "types failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}


expect_build_error() {
  local name=$1
  local code=$2
  local file=$3
  local output
  if output=$("$YACK" build "$file" "$TMP/$name" 2>&1); then
    fail "$name" "expected build rejection"
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_build() {
  local name=$1
  local file=$2
  local output
  if output=$("$YACK" build "$file" "$TMP/$name" 2>&1); then
    pass "$name"
  else
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
  fi
}



expect_link_without() {
  local name=$1
  local file=$2
  local forbidden=$3
  local output status
  output=$(YACK_PRINT_LINK=1 "$YACK" build "$file" "$TMP/$name" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s\n' "$output" | grep -Fq -- "$forbidden"; then
    fail "$name" "unexpected [$forbidden] in the link line"
    printf '%s\n' "$output" | grep '^yack-link: ' | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_run() {
  local name=$1
  local file=$2
  local expected=$3
  local output status actual
  output=$("$YACK" build ${YACK_BUILD_FLAGS:-} "$file" "$TMP/$name" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  actual=$("$TMP/$name" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "program exited with $status"
    printf '%s\n' "$actual" | sed 's/^/     /'
    return
  fi
  if [ "$actual" != "$expected" ]; then
    fail "$name" "unexpected output" "expected [$expected]" "got [$actual]"
    return
  fi
  pass "$name"
}


expect_run_stack() {
  skip_stack "$1"; return  # paused, ADR 0005
  local name=$1
  local file=$2
  local expected=$3
  local output actual
  if ! output=$("$YACK" build --memory=stack ${YACK_BUILD_FLAGS:-} "$file" "$TMP/$name" 2>&1); then
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! actual=$("$TMP/$name" 2>&1); then
    fail "$name" "program failed"
    return
  fi
  if [ "$actual" != "$expected" ]; then
    fail "$name" "unexpected output" "expected [$expected]" "got [$actual]"
    return
  fi
  pass "$name"
}





run_no_core() {
  if [ -n "$NO_CORE_SO" ]; then
    LD_PRELOAD="$NO_CORE_SO" "$@"
  else
    ( ulimit -c 0 2>/dev/null; exec "$@" )
  fi
}



expect_abort() {
  local name=$1
  local file=$2
  local message=$3
  local memory output status

  for memory in heap; do
    if ! output=$("$YACK" build --memory=$memory ${YACK_BUILD_FLAGS:-} "$file" "$TMP/$name" 2>&1); then
      fail "$name ($memory)" "compile failed"
      printf '%s\n' "$output" | sed 's/^/     /'
      return
    fi
    output=$(run_no_core "$TMP/$name" 2>&1 >/dev/null)
    status=$?
    if [ "$status" -eq 0 ]; then
      fail "$name ($memory)" "program exited with 0, expected an abort"
      return
    fi
    case "$output" in
      *"$message"*) ;;
      *)
        fail "$name ($memory)" "missing message" "expected [$message]" "got [$output]"
        return
        ;;
    esac
  done
  pass "$name"
}





expect_run_inline() {
  local name=$1
  local file=$2
  local expected=$3
  expect_run "$name" "$file" "$expected"
  YACK_BUILD_FLAGS=--inline-data=on expect_run "${name}_inline" "$file" "$expected"
}

expect_no_leak_inline() {
  local name=$1
  local file=$2
  YACK_BUILD_FLAGS=--inline-data=on expect_no_leak "${name}_inline" "$file"
}

expect_abort_inline() {
  local name=$1
  local file=$2
  local message=$3
  YACK_BUILD_FLAGS=--inline-data=on expect_abort "${name}_inline" "$file" "$message"
}

expect_abort_under_vmem() {
  local name=$1
  local file=$2
  local limit=$3
  local message=$4
  local flags=${5:-}
  local output status
  if ! output=$("$YACK" build $flags "$file" "$TMP/$name" 2>&1); then
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  output=$(run_no_core bash -c "ulimit -v $limit; exec '$TMP/$name'" 2>&1 >/dev/null)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "program exited with 0, expected an abort"
    return
  fi
  case "$output" in
    *"$message"*) ;;
    *)
      fail "$name" "missing message" "expected [$message]" "got [$output]"
      return
      ;;
  esac
  pass "$name"
}



expect_run_under_vmem() {
  local name=$1
  local file=$2
  local limit=$3
  local expected=$4
  local output status actual
  if ! output=$("$YACK" build "$file" "$TMP/$name" 2>&1); then
    fail "$name" "compile failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  actual=$(bash -c "ulimit -v $limit; exec taskset -c 0-7 '$TMP/$name'" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "program exited with $status"
    printf '%s\n' "$actual" | sed 's/^/     /'
    return
  fi
  if [ "$actual" != "$expected" ]; then
    fail "$name" "unexpected output" "expected [$expected]" "got [$actual]"
    return
  fi
  pass "$name"
}



expect_llvm_function_absent() {
  local name=$1
  local file=$2
  local function=$3
  local pattern=$4
  local output body
  if ! output=$("$YACK" llvm ${YACK_BUILD_FLAGS:-} "$file" 2>&1); then
    fail "$name" "llvm failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  body=$(printf '%s\n' "$output" | awk -v f="@$function(" \
    'index($0, "define ") && index($0, f) { on = 1 } on { print } on && /^}/ { exit }')
  if [ -z "$body" ]; then
    fail "$name" "function @$function not found"
    return
  fi
  if printf '%s\n' "$body" | grep -Eq -- "$pattern"; then
    fail "$name" "LLVM shape" "must not match [$pattern] in @$function"
  else
    pass "$name"
  fi
}



expect_alloc_map_inline() {
  local name=$1
  local file=$2
  local output
  if ! output=$("$YACK" alloc-map --json --inline-data=on "$file" 2>&1); then
    fail "$name" "alloc-map failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s\n' "$output" | grep -Eq '"kind":"constructor Some"[^}]*"allocates":false[^}]*"destination":"inline"'; then
    pass "$name"
  else
    fail "$name" "alloc-map: constructor Some not inline"
  fi
}


expect_ir_line() {
  local name=$1
  local file=$2
  local function=$3
  local pattern=$4
  local line
  line=$("$YACK" ir "$file" 2>&1 | grep "^fun yack_$function ")
  if printf '%s' "$line" | grep -Eq -- "$pattern"; then
    pass "$name"
  else
    fail "$name" "IR shape" "pattern [$pattern]" "got [$line]"
  fi
}




expect_diag_count() {
  local name=$1
  local code=$2
  local expected=$3
  local file=$4
  local output actual
  output=$("$YACK" check "$file" 2>&1)
  actual=$(printf '%s\n' "$output" | grep -cE "(error|warning)\\[$code\\]")
  if [ "$actual" -eq "$expected" ]; then
    pass "$name"
  else
    fail "$name" "expected $expected [$code] diagnostics, got $actual"
    printf '%s\n' "$output" | sed 's/^/     /' | head -20
  fi
}




expect_spec_count() {
  local name=$1
  local file=$2
  local expected=$3
  local actual
  actual=$("$YACK" ir "$file" 2>/dev/null | grep -c '(\* \$spec\.')
  if [ "$actual" -eq "$expected" ]; then
    pass "$name"
  else
    fail "$name" "expected $expected specializations, got $actual"
  fi
}


expect_llvm_absent() {
  local name=$1
  local file=$2
  local pattern=$3
  local output
  if ! output=$("$YACK" llvm ${YACK_BUILD_FLAGS:-} "$file" 2>&1); then
    fail "$name" "llvm failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -Eq -- "$pattern"; then
    fail "$name" "LLVM shape" "must not match [$pattern]"
  else
    pass "$name"
  fi
}



expect_llvm_present() {
  local name=$1
  local file=$2
  local pattern=$3
  local output
  if ! output=$("$YACK" llvm ${YACK_BUILD_FLAGS:-} "$file" 2>&1); then
    fail "$name" "llvm failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -Eq -- "$pattern"; then
    pass "$name"
  else
    fail "$name" "LLVM shape" "must match [$pattern]"
  fi
}

expect_no_leak() {
  local name=$1
  local file=$2
  local map=$TMP/$name.map
  local trace=$TMP/$name.trace
  local report=$TMP/$name.report
  local output status
  if ! "$YACK" alloc-map --json ${YACK_BUILD_FLAGS:-} "$file" >"$map" 2>"$TMP/$name.maperr"; then
    fail "$name" "alloc-map failed"
    return
  fi
  if ! "$YACK" build --trace-alloc ${YACK_BUILD_FLAGS:-} "$file" "$TMP/$name" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "trace build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  "$TMP/$name" >"$TMP/$name.out" 2>"$trace"
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "program exited with $status"
    return
  fi
  if ./tools/alloc-report.py --map "$map" "$trace" >"$report" 2>&1; then
    pass "$name"
  else
    fail "$name" "live allocations remain"
    sed -n '1,12p' "$report" | sed 's/^/     /'
  fi
}






expect_no_leak_debug() {
  local name=$1 file=$2 out=$3
  local bin=$TMP/$name trace=$TMP/$name.trace
  local got report
  if ! "$YACK" build --debug-alloc ${YACK_BUILD_FLAGS:-} "$file" "$bin" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "debug-alloc build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  got=$("$bin" 2>"$trace") || { fail "$name" "program failed"; return; }
  [ "$got" = "$out" ] || { fail "$name" "output '$got' != '$out'"; return; }
  report=$(grep -o 'allocs=[0-9]* frees=[0-9]* net=[0-9-]*' "$trace" | tail -n 1)
  case "$report" in
    *" net=0") pass "$name" ;;
    *) fail "$name" "debug-alloc leak: ${report:-no counter line}" ;;
  esac
}




expect_alloc_bytes() {
  local name=$1
  local file=$2
  local bytes=$3
  local map=$TMP/$name.map
  local trace=$TMP/$name.trace
  local status
  if ! "$YACK" alloc-map --json "$file" >"$map" 2>"$TMP/$name.maperr"; then
    fail "$name" "alloc-map failed"
    return
  fi
  if ! "$YACK" build --trace-alloc "$file" "$TMP/$name" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "trace build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  "$TMP/$name" >"$TMP/$name.out" 2>"$trace"
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "program exited with $status"
    return
  fi
  if grep -qE "alloc site=.* size=$bytes( src=|$)" "$trace"; then
    if grep -qE "alloc site=.* size=$((bytes * 4))( src=|$)" "$trace"; then
      fail "$name" "allocated $((bytes * 4)) bytes instead of $bytes"
      return
    fi
    pass "$name"
  else
    fail "$name" "no $bytes-byte allocation"
    sed -n '1,8p' "$trace" | sed 's/^/     /'
  fi
}




expect_site_allocs() {
  local name=$1
  local file=$2
  local kind=$3
  local count=$4
  local map=$TMP/$name.map
  local trace=$TMP/$name.trace
  local got
  if ! "$YACK" alloc-map --json "$file" >"$map" 2>"$TMP/$name.maperr"; then
    fail "$name" "alloc-map failed"
    return
  fi
  if ! "$YACK" build --trace-alloc "$file" "$TMP/$name" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "trace build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  if ! "$TMP/$name" >"$TMP/$name.out" 2>"$trace"; then
    fail "$name" "program exited with $?"
    return
  fi
  got=$(python3 -c '
import json, re, sys
sites = {s["id"]: s for s in json.load(open(sys.argv[1]))["sites"]}
hits = 0
for line in open(sys.argv[2], errors="replace"):
    m = re.search(r"alloc site=(\d+) ", line)
    if m and sites.get(int(m.group(1)), {}).get("kind") == sys.argv[3]:
        hits += 1
print(hits)
' "$map" "$trace" "$kind")
  if [ "$got" = "$count" ]; then
    pass "$name"
  else
    fail "$name" "$got allocation(s) at [$kind] sites, expected $count"
  fi
}





expect_alloc_count() {
  local name=$1 file=$2 out=$3 allocs=$4 noreuse=${5:-}
  local bin=$TMP/$name trace=$TMP/$name.trace got a f


  if ! env -u YACK_NO_REUSE "$YACK" build --trace-alloc \
       ${YACK_BUILD_FLAGS:-} "$file" "$bin" >"$TMP/$name.build" 2>&1; then
    fail "$name" "build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  got=$("$bin" 2>"$trace") || { fail "$name" "program failed"; return; }
  a=$(grep -c 'alloc site' "$trace")
  f=$(grep -c ' free ' "$trace")
  [ "$got" = "$out" ] || { fail "$name" "output '$got' != '$out'"; return; }
  [ "$a" = "$f" ] || { fail "$name" "allocs $a != frees $f"; return; }
  [ "$a" = "$allocs" ] || { fail "$name" "allocs $a, expected $allocs"; return; }
  if [ -n "$noreuse" ]; then
    if ! YACK_NO_REUSE=1 "$YACK" build --trace-alloc ${YACK_BUILD_FLAGS:-} \
         "$file" "$bin.nr" >"$TMP/$name.nrbuild" 2>&1; then
      fail "$name" "no-reuse build failed"
      return
    fi
    "$bin.nr" >/dev/null 2>"$trace.nr" || { fail "$name" "no-reuse run failed"; return; }
    a=$(grep -c 'alloc site' "$trace.nr")
    [ "$a" = "$noreuse" ] ||
      { fail "$name" "no-reuse allocs $a, expected $noreuse"; return; }
  fi
  pass "$name"
}





expect_debug_alloc_count() {
  local name=$1 file=$2 out=$3 allocs=$4
  local bin=$TMP/$name log=$TMP/$name.debug got
  if ! "$YACK" build --debug-alloc ${YACK_BUILD_FLAGS:-} "$file" "$bin" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  got=$("$bin" 2>"$log") || { fail "$name" "program failed"; return; }
  [ "$got" = "$out" ] || { fail "$name" "output '$got' != '$out'"; return; }
  if grep -q "allocs=$allocs frees=$allocs net=0" "$log"; then
    pass "$name"
  else
    fail "$name" "allocation count" "expected allocs=$allocs frees=$allocs net=0" \
      "$(grep 'allocs=' "$log" | tail -n 1)"
  fi
}

expect_ir() {
  local name=$1
  local file=$2
  local pattern=$3
  local output
  if ! output=$("$YACK" llvm "$file" 2>&1); then
    fail "$name" "llvm failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -Fq "$pattern"; then
    pass "$name"
  else
    fail "$name" "missing IR pattern [$pattern]"
  fi
}





expect_debug_trace_reuse() {
  local name=$1 file=$2 out=$3
  local bin=$TMP/$name log=$TMP/$name.log got
  if ! "$YACK" build --debug-alloc --trace-alloc ${YACK_BUILD_FLAGS:-} \
       "$file" "$bin" >"$TMP/$name.build" 2>&1; then
    fail "$name" "build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  got=$("$bin" 2>"$log") || { fail "$name" "program failed"; return; }
  [ "$got" = "$out" ] || { fail "$name" "output '$got' != '$out'"; return; }
  if ! grep -q 'allocs=[0-9]* frees=[0-9]* net=0' "$log"; then
    fail "$name" "debug counters unbalanced" "$(grep 'allocs=' "$log" | tail -n 1)"
    return
  fi
  if ! grep -q '\[yack\] reuse ptr=' "$log"; then
    fail "$name" "no reuse line in the trace"
    return
  fi
  pass "$name"
}





expect_alloc_sources() {
  local name=$1 file=$2 out=$3 allocs=$4 sys=$5 pool=$6
  local bin=$TMP/$name trace=$TMP/$name.trace report=$TMP/$name.report got
  if ! "$YACK" build --trace-alloc ${YACK_BUILD_FLAGS:-} "$file" "$bin" \
       >"$TMP/$name.build" 2>&1; then
    fail "$name" "build failed"
    printf '%s\n' "$(tail -n 3 "$TMP/$name.build")" | sed 's/^/     /'
    return
  fi
  got=$("$bin" 2>"$trace") || { fail "$name" "program failed"; return; }
  [ "$got" = "$out" ] || { fail "$name" "output '$got' != '$out'"; return; }
  if ! ./tools/alloc-report.py "$trace" >"$report" 2>&1; then
    fail "$name" "live allocations remain"
    sed -n '1,12p' "$report" | sed 's/^/     /'
    return
  fi
  local got_allocs got_sys got_pool
  got_allocs=$(sed -n 's/^allocations:   //p' "$report")
  got_sys=$(sed -n 's/^system allocs: //p' "$report")
  got_pool=$(sed -n 's/^pool allocs:   //p' "$report")
  if [ "$got_allocs" = "$allocs" ] && [ "$got_sys" = "$sys" ] &&
     [ "$got_pool" = "$pool" ]; then
    pass "$name"
  else
    fail "$name" "sources" \
      "expected allocs=$allocs sys=$sys pool=$pool" \
      "got allocs=${got_allocs:-?} sys=${got_sys:-?} pool=${got_pool:-?}"
  fi
}

expect_stack() {
  local name=$1
  local file=$2
  local output
  if ! output=$("$YACK" llvm "$file" 2>&1); then
    fail "$name" "llvm failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s' "$output" | grep -q 'alloca %yack_data'; then
    pass "$name"
  else
    fail "$name" "expected stack allocation"
  fi
}

expect_parse() {
  local name=$1
  local file=$2
  local expected=$3
  local output status
  output=$("$YACK" parse "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "parse failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -q "$expected"; then
    fail "$name" "missing [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_tokens() {
  local name=$1
  local file=$2
  local expected=$3
  local output status
  output=$("$YACK" tokens "$file" 2>&1)
  status=$?
  if [ "$status" -ne 0 ]; then
    fail "$name" "tokenization failed"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s' "$output" | grep -q "$expected"; then
    fail "$name" "missing [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  pass "$name"
}

expect_fmt() {
  local name=$1
  local file=$2
  local first="$TMP/fmt_$name.1"
  local second="$TMP/fmt_$name.2"
  if ! "$YACK" fmt "$file" > "$first" 2> "$TMP/fmt_$name.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_$name.err"
    return
  fi
  if ! "$YACK" fmt "$first" > "$second" 2> "$TMP/fmt_$name.err"; then
    fail "$name" "second fmt failed"
    sed 's/^/     /' "$TMP/fmt_$name.err"
    return
  fi
  if ! cmp -s "$first" "$second"; then
    fail "$name" "not idempotent"
    diff -u "$first" "$second" | head -20 | sed 's/^/     /'
    return
  fi
  if ! "$YACK" check "$first" >/dev/null 2>&1; then
    fail "$name" "formatted output does not type-check"
    return
  fi
  if ! "$YACK" fmt - < "$file" 2>/dev/null | cmp -s - "$first"; then
    fail "$name" "stdin and file outputs differ"
    return
  fi
  if ! "$YACK" fmt --check "$first" >/dev/null 2>&1; then
    fail "$name" "--check rejects formatted output"
    return
  fi
  pass "$name"
}


expect_fmt_golden() {
  local name=$1
  local file=$2
  local golden=$3
  local output="$TMP/fmt_golden_$name.out"
  if ! "$YACK" fmt "$file" > "$output" 2> "$TMP/fmt_golden_$name.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_golden_$name.err"
    return
  fi
  if ! cmp -s "$golden" "$output"; then
    fail "$name" "unexpected layout"
    diff -u "$golden" "$output" | head -20 | sed 's/^/     /'
    return
  fi
  pass "$name"
}



expect_fmt_source() {
  local name=$1
  local file=$2
  shift 2
  local markers=("$@")
  if [ ${#markers[@]} -eq 0 ]; then
    markers=('f (x)?' '(a |> pipeline)?' '-a?' 'r.field?')
  fi
  local first="$TMP/fmt_$name.1"
  local second="$TMP/fmt_$name.2"
  if ! "$YACK" fmt "$file" > "$first" 2> "$TMP/fmt_$name.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_$name.err"
    return
  fi
  if ! "$YACK" fmt "$first" > "$second" 2> "$TMP/fmt_$name.err"; then
    fail "$name" "second fmt failed"
    sed 's/^/     /' "$TMP/fmt_$name.err"
    return
  fi
  if ! cmp -s "$first" "$second"; then
    fail "$name" "not idempotent"
    diff -u "$first" "$second" | head -20 | sed 's/^/     /'
    return
  fi
  if ! "$YACK" fmt - < "$file" 2>/dev/null | cmp -s - "$first"; then
    fail "$name" "stdin and file outputs differ"
    return
  fi
  if ! "$YACK" fmt --check "$first" >/dev/null 2>&1; then
    fail "$name" "--check rejects formatted output"
    return
  fi


  for marker in "${markers[@]}"; do
    if ! grep -Fq -- "$marker" "$first"; then
      fail "$name" "lost [$marker]"
      sed 's/^/     /' "$first"
      return
    fi
  done
  pass "$name"
}

expect_fmt_check_unformatted() {
  local name=$1
  local file=$2
  if "$YACK" fmt --check "$file" >/dev/null 2>&1; then
    fail "$name" "expected unformatted input"
  else
    pass "$name"
  fi
}

expect_fmt_comments() {
  local name=$1
  local file="$TMP/fmt_comments.yack"
  local output="$TMP/fmt_comments.out"
  cat > "$file" <<'EOF'
(* top *)
fun f (x : int) : int = (* body *)
    x + 1

(* between *)
fun main () =
    let val a = 1 in
        print_int (f (a) (* call *))
    end
EOF
  if ! "$YACK" fmt "$file" > "$output" 2> "$TMP/fmt_comments.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_comments.err"
    return
  fi
  for marker in '(* top *)' '(* body *)' '(* between *)' '(* call *)'; do
    if ! grep -Fq "$marker" "$output"; then
      fail "$name" "lost comment $marker"
      return
    fi
  done
  if ! "$YACK" check "$output" >/dev/null 2>&1; then
    fail "$name" "commented output does not type-check"
    return
  fi
  pass "$name"
}

expect_fmt_write() {
  local name=$1
  local file="$TMP/fmt_write.yack"
  cp examples/fact.yack "$file"
  if ! "$YACK" fmt --write "$file" >/dev/null 2>&1; then
    fail "$name" "fmt --write failed"
    return
  fi
  if ! "$YACK" fmt --check "$file" >/dev/null 2>&1; then
    fail "$name" "written file is not formatted"
    return
  fi
  pass "$name"
}

expect_fmt_imports() {
  local name=$1
  local file="$TMP/fmt_imports.yack"
  local output="$TMP/fmt_imports.out"
  cat > "$file" <<'EOF'
import yack/os

import yack/option

fun main () =
    print_string (os.cwd)
EOF
  if ! "$YACK" fmt "$file" > "$output" 2> "$TMP/fmt_imports.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_imports.err"
    return
  fi
  cat > "$TMP/fmt_imports.expected" <<'EOF'
import yack/os
import yack/option

fun main () = print_string (os.cwd)
EOF
  if ! cmp -s "$output" "$TMP/fmt_imports.expected"; then
    fail "$name" "imports are not grouped"
    diff -u "$TMP/fmt_imports.expected" "$output" | sed 's/^/     /'
    return
  fi
  if ! "$YACK" fmt --check "$output" >/dev/null 2>&1; then
    fail "$name" "--check rejects formatted output"
    return
  fi
  pass "$name"
}

expect_fmt_clauses() {
  local name=$1
  local file="$TMP/fmt_clauses.yack"
  local output="$TMP/fmt_clauses.out"
  cat > "$file" <<'EOF'
fun classify (0) = "zero"

fun classify (1) = "one"

fun classify (n) = "many"

fun main () =
    print_string (classify (1))
EOF
  if ! "$YACK" fmt "$file" > "$output" 2> "$TMP/fmt_clauses.err"; then
    fail "$name" "fmt failed"
    sed 's/^/     /' "$TMP/fmt_clauses.err"
    return
  fi
  cat > "$TMP/fmt_clauses.expected" <<'EOF'
fun classify (0) = "zero"
fun classify (1) = "one"
fun classify (n) = "many"

fun main () = print_string (classify (1))
EOF
  if ! cmp -s "$output" "$TMP/fmt_clauses.expected"; then
    fail "$name" "equations of one function are not glued"
    diff -u "$TMP/fmt_clauses.expected" "$output" | sed 's/^/     /'
    return
  fi
  if ! "$YACK" fmt --check "$output" >/dev/null 2>&1; then
    fail "$name" "--check rejects formatted output"
    return
  fi
  pass "$name"
}

expect_fmt_best_effort() {
  local name=$1
  local file="$TMP/fmt_best_effort.yack"
  local output="$TMP/fmt_best_effort.out"
  printf 'fun say_hello name = "Hello " ^ name\n' > "$file"
  if ! "$YACK" fmt --best-effort - < "$file" > "$output" 2> "$TMP/fmt_best_effort.err"; then
    fail "$name" "best-effort rejected invalid input"
    return
  fi
  if [ -s "$TMP/fmt_best_effort.err" ]; then
    fail "$name" "best-effort wrote to stderr"
    return
  fi
  if ! cmp -s "$file" "$output"; then
    fail "$name" "best-effort changed invalid input"
    return
  fi
  pass "$name"
}

expect_fmt_pipe_lines() {
  local name=$1
  local file=$2
  local expected=$3
  local output actual
  if ! output=$("$YACK" fmt "$file" 2>&1); then
    fail "$name" "fmt failed"
    return
  fi
  actual=$(printf '%s\n' "$output" | grep -cE '^[[:space:]]*\|>')
  if [ "$actual" -eq "$expected" ]; then
    pass "$name"
  else
    fail "$name" "expected $expected pipe lines, got $actual"
    printf '%s\n' "$output" | sed 's/^/     /'
  fi
}



expect_graph_note() {
  local name=$1
  local code=$2
  local file=$3
  local line=$4
  local note=$5
  local output
  output=$(YACK_BORROW_BYPASS=1 "$YACK" check "$file" 2>&1)
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing $code"
    return
  fi
  if ! printf '%s' "$output" | grep -Fq -- "--> $file:$line"; then
    fail "$name" "finding does not point to $file:$line"
    printf '%s\n' "$output" | sed 's/^/     /' | head -20
    return
  fi
  if [ -n "$note" ] && ! printf '%s' "$output" | grep -Fq -- "the other side is at $note"; then
    fail "$name" "missing note at $note"
    return
  fi
  pass "$name"
}


expect_ffi_build_error() {
  local name=$1 file=$2 code=$3 message=$4
  local output status
  output=$(YACK_PRINT_LINK=1 "$YACK" build "$file" "$TMP/$name" 2>&1)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "expected build rejection"
    return
  fi
  if ! printf '%s\n' "$output" | grep -Fq "[$code]"; then
    fail "$name" "missing [$code]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if ! printf '%s\n' "$output" | grep -Fq "$message"; then
    fail "$name" "missing message [$message]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if printf '%s\n' "$output" | grep -q '^yack-link: '; then
    fail "$name" "clang was launched"
    printf '%s\n' "$output" | grep '^yack-link: ' | sed 's/^/     /'
    return
  fi
  pass "$name"
}


expect_ffi_check_error() {
  local name=$1 file=$2 code=$3
  local output status
  output=$(YACK_LIB=test/ffi "$YACK" check "$file" 2>&1)
  status=$?
  if [ "$status" -eq 0 ]; then
    fail "$name" "expected check rejection"
  elif printf '%s\n' "$output" | grep -Fq "[$code]"; then
    pass "$name"
  else
    fail "$name" "missing [$code]"
    printf '%s\n' "$output" | sed 's/^/     /'
  fi
}



expect_ext_bounded() {
  local name=$1 code=$2 file=$3 expected=$4
  local output status peak_file="$TMP/$name.peak" count peak sampler
  printf '0\n' > "$peak_file"
  (
    while :; do
      count=$(ps -e -o comm= | grep -c yack || true)
      if [ "$count" -gt "$(cat "$peak_file")" ]; then
        printf '%s\n' "$count" > "$peak_file"
      fi
      sleep 0.02
    done
  ) &
  sampler=$!
  output=$(timeout 120 "$YACK" check "$file" 2>&1)
  status=$?
  kill "$sampler" 2>/dev/null
  wait "$sampler" 2>/dev/null
  if [ "$status" -eq 124 ]; then
    fail "$name" "check timed out"
    return
  fi
  if ! printf '%s' "$output" | grep -q "\[$code\]"; then
    fail "$name" "missing $code"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  if [ -n "$expected" ] && ! printf '%s' "$output" | grep -Fq "$expected"; then
    fail "$name" "missing message [$expected]"
    printf '%s\n' "$output" | sed 's/^/     /'
    return
  fi
  peak=$(cat "$peak_file")
  if [ "$peak" -ge 10 ]; then
    fail "$name" "process cascade: $peak yack processes"
    return
  fi
  pass "$name"
}





for helper in \
  expect_check expect_warning expect_no_warning expect_alloc_warning \
  expect_ssa expect_ssa_loans expect_ssa_roundtrip expect_ssa_reject \
  expect_arena expect_error expect_error_stack expect_check_terminates \
  expect_multi expect_internal_error expect_resolve expect_types \
  expect_build_error expect_build expect_link_without expect_run \
  expect_run_stack expect_abort expect_run_inline expect_no_leak_inline \
  expect_abort_inline expect_abort_under_vmem expect_run_under_vmem \
  expect_llvm_function_absent expect_alloc_map_inline expect_ir_line \
  expect_diag_count expect_spec_count expect_llvm_absent expect_llvm_present \
  expect_no_leak expect_no_leak_debug expect_alloc_bytes expect_site_allocs \
  expect_alloc_count expect_debug_alloc_count expect_ir \
  expect_debug_trace_reuse expect_alloc_sources expect_stack expect_parse \
  expect_tokens expect_fmt expect_fmt_source expect_fmt_check_unformatted \
  expect_fmt_comments expect_fmt_write expect_fmt_imports expect_fmt_clauses \
  expect_fmt_best_effort expect_fmt_pipe_lines expect_graph_note \
  expect_ffi_build_error expect_ffi_check_error expect_ext_bounded; do
  eval "_$helper() $(declare -f "$helper" | tail -n +2)"
  eval "$helper() { run_job _$helper \"\$@\"; }"
done

expect_internal_error internal_error_parse parse \
  "parsing test/borrow_field.yack" test/borrow_field.yack
expect_internal_error internal_error_typing typing \
  "typing test/borrow_field.yack" test/borrow_field.yack
expect_internal_error internal_error_ownership ownership \
  "checking ownership in test/borrow_field.yack" test/borrow_field.yack


missing_output=$("$YACK" check /nonexistent/file.yack 2>&1)
missing_status=$?
if [ "$missing_status" -eq 1 ] &&
   printf '%s' "$missing_output" | grep -q "^error:" &&
   ! printf '%s' "$missing_output" | grep -q "E0902"; then
  pass internal_error_missing_file
else
  fail internal_error_missing_file "expected exit 1 with an error: line" \
    "status=$missing_status" "output=[$missing_output]"
fi


type_output=$("$YACK" check test/reject/mut_borrow_read_field.yack 2>&1)
type_status=$?
if [ "$type_status" -eq 1 ] &&
   printf '%s' "$type_output" | grep -q "\[E0502\]" &&
   ! printf '%s' "$type_output" | grep -q "E0902"; then
  pass internal_error_type_error
else
  fail internal_error_type_error "expected exit 1 with E0502 only" \
    "status=$type_status"
  printf '%s\n' "$type_output" | sed 's/^/     /'
fi

expect_check hello examples/hello.yack
expect_check add examples/add.yack
expect_check fact examples/fact.yack
expect_check mutual examples/mutual.yack
expect_check let examples/let.yack
expect_check let_destructure examples/let_destructure.yack
expect_run let_optional_end test/let_optional_end.yack 129
expect_run let_implicit test/let_implicit.yack 52
expect_check local_fun examples/local_fun.yack
expect_run local_fun_run examples/local_fun.yack 89
expect_check local_fun_value examples/local_fun_value.yack
expect_run local_fun_value_run examples/local_fun_value.yack 2
expect_run array_shrink test/array_shrink.yack "1024
1000
1000
2048
1000
500500"
expect_run_stack array_shrink_stack test/array_shrink.yack "1024
1000
1000
2048
1000
500500"
expect_run string_builder test/string_builder.yack "hello 42
64000
ok"
expect_run_stack string_builder_stack test/string_builder.yack "hello 42
64000
ok"
expect_run mem_budget test/mem_budget.yack "1
0
1
0
1
1
0
1"
expect_run_stack mem_budget_stack test/mem_budget.yack "1
0
1
0
1
1
0
1"
expect_check case_guard examples/case_guard.yack
expect_check guard examples/guard.yack
expect_run guard examples/guard.yack $'41\n0\n7\n0\n30\n0\n7\nbad!'
expect_check pipe examples/pipe.yack
expect_check arith examples/arith.yack
expect_check token_consume examples/token_consume.yack
expect_check token_move examples/token_move.yack
expect_check token_branch examples/token_branch.yack
expect_check token_identity examples/token_identity.yack
expect_check resource_drop examples/resource_drop.yack
expect_check resource_move examples/resource_move.yack
expect_check type_user examples/type_user.yack
expect_check type_properties examples/type_properties.yack
expect_check type_alias examples/type_alias.yack
expect_run type_alias examples/type_alias.yack 8
expect_check type_alias_property test/type_alias_property.yack
expect_check int_widths examples/int_widths.yack
expect_check record_user examples/record_user.yack
expect_check record_structural examples/record_structural.yack
expect_check record_copy examples/record_copy.yack
expect_run record_update test/record_update.yack $'2\np!\n90\n2613\n40\n56\n708\n70\n7\n8\n15'
expect_run_stack record_update_stack test/record_update.yack $'2\np!\n90\n2613\n40\n56\n708\n70\n7\n8\n15'
expect_no_leak record_update_no_leak test/alloc/record_update_no_leak.yack
expect_check tuple examples/tuple.yack
expect_check tuple_annot examples/tuple_annot.yack
expect_check datatype_option examples/datatype_option.yack
expect_check datatype_list examples/datatype_list.yack
expect_check list_literal examples/list_literal.yack
expect_run list_literal examples/list_literal.yack 6
expect_check list_borrow_map examples/list_borrow_map.yack
expect_run codegen_list_borrow_map examples/list_borrow_map.yack "20"
expect_check datatype_bool examples/datatype_bool.yack
expect_check borrow_shared examples/borrow_shared.yack
expect_check borrow_mut examples/borrow_mut.yack
expect_check borrow_param examples/borrow_param.yack
expect_check borrow_amp test/borrow_amp.yack
expect_run borrow_literal test/borrow_literal.yack 50
expect_check generic_id examples/generic_id.yack
expect_check generic_id_annot examples/generic_id_annot.yack
expect_check generic_same examples/generic_same.yack
expect_check generic_same_annot examples/generic_same_annot.yack
expect_check generic_add_numeric examples/generic_add_numeric.yack
expect_check float_mixed examples/float_mixed.yack
expect_check record_pattern examples/record_pattern.yack
expect_check recursive_record examples/recursive_record.yack
expect_check float_annot examples/float_annot.yack
expect_check float_widths examples/float_widths.yack
expect_check generic_option examples/generic_option.yack
expect_check generic_list examples/generic_list.yack
expect_check generic_identity examples/generic_identity.yack
expect_check generic_pair examples/generic_pair.yack
expect_types generic_option_types examples/generic_option.yack "datatype 'a option"
expect_check nested_bool_option examples/nested_bool_option.yack
expect_check nested_tuple examples/nested_tuple.yack
expect_check nested_option examples/nested_option.yack
expect_check borrow_return examples/borrow_return.yack
expect_check borrow_return_inferred examples/borrow_return_inferred.yack
expect_check borrow_field examples/borrow_field.yack
expect_check borrow_mut_field examples/borrow_mut_field.yack
expect_check borrow_map_field examples/borrow_map_field.yack
expect_check conversions examples/conversions.yack
expect_check conversions_widths examples/conversions_widths.yack
expect_check map_keys examples/map_keys.yack
expect_check map_keys_edges examples/map_keys_edges.yack
expect_run map_borrowed_key test/map_borrowed_key.yack 'true/false/2/none'
expect_check prelude_helpers examples/prelude_helpers.yack
expect_check module_qualified examples/module_qualified.yack
expect_check module_selective examples/module_selective.yack
expect_check module_alias examples/module_alias.yack
expect_check module_import_prelude examples/module_import_prelude.yack
expect_check module_quad examples/module_quad.yack
expect_check module_quad_selective examples/module_quad_selective.yack
expect_check module_rename examples/module_rename.yack
expect_check module_type_alias examples/module_type_alias.yack
expect_check module_alias_selective examples/module_alias_selective.yack
expect_check module_discard_qualifier examples/module_discard_qualifier.yack
expect_check nested_field_move examples/nested_field_move.yack
expect_check branch_partial_move examples/branch_partial_move.yack
expect_check lambda_consume_drop examples/lambda_consume_drop.yack
expect_check lambda_local_drop examples/lambda_local_drop.yack
expect_warning unused_function W3001 test/unused_function.yack "never used"
expect_error borrow_literal_hint E3004 test/borrow_literal_hint.yack 'a literal works too: `borrow "text"`'
expect_error thread_spawn_string E3004 test/reject/thread_spawn_string.yack 'expected: int64'
expect_error thread_spawn_record E3004 test/reject/thread_spawn_record.yack 'expected: int64'
expect_error thread_spawn_borrow E3004 test/reject/thread_spawn_borrow.yack 'expected: int64'
expect_error thread_spawn_worker_type E3004 test/reject/thread_spawn_worker_type.yack 'expected: (int64) -> unit'


expect_run thread_spawn_closure test/thread_spawn_closure.yack 'closure 7'
expect_run thread_spawn_fn test/thread_spawn_fn.yack 'worker'
expect_run_stack thread_spawn_fn_stack test/thread_spawn_fn.yack 'worker'


expect_run thread_result_int test/thread_result_int.yack '42'
expect_run thread_result_string test/thread_result_string.yack 'closure result'
expect_run thread_result_list test/thread_result_list.yack '6'
expect_run thread_result_record test/thread_result_record.yack 'record:7'



expect_no_leak_debug thread_result_loop test/thread_result_loop.yack 600000
expect_error thread_result_linear_drop E0403 test/reject/thread_result_linear_drop.yack 'linear value `b` is never consumed'
expect_error_stack thread_result_stack E0526 test/reject/thread_result_stack.yack 'thread result needs --memory=heap'


expect_run channel_basic test/channel_basic.yack '55'
expect_run channel_strings test/channel_strings.yack 'item3item2item1 15'
expect_run channel_multi_producer test/channel_multi_producer.yack '200020000'
expect_run channel_durable_consumer test/channel_durable_consumer.yack '1000000'
expect_run channel_receiver_closed test/channel_receiver_closed.yack 'kept value'
expect_run channel_try_recv test/channel_try_recv.yack 'Empty Message 7 Ended'
expect_run channel_drain test/channel_drain.yack '12345'

expect_run channel_drain_wait test/channel_drain_wait.yack '1000 500500'

expect_run qualified_type_app test/qualified_type_app.yack '42'
expect_run channel_capacity test/channel_capacity.yack 'channel.create: capacity must be >= 1 (got 0) | channel.create: capacity must be >= 1 (got -1) | 6'
expect_run channel_big_message test/channel_big_message.yack '2000000'


expect_run channel_wake test/channel_wake.yack '5 15 0'
expect_run channel_wake_errors test/channel_wake_errors.yack 'channel.create_pollable: capacity must be >= 1 (got 0) | 0'

expect_run channel_wake_fd test/alloc/channel_wake_leak.yack 0
expect_no_leak channel_wake_leak test/alloc/channel_wake_leak.yack

expect_no_leak_debug channel_close_pending test/channel_close_pending.yack 0
expect_no_leak channel_leak_alloc test/alloc/channel_leak.yack
expect_error channel_sender_unclosed E0403 test/reject/channel_sender_unclosed.yack 'linear value `tx` is never consumed'
expect_error_stack channel_stack E0527 test/reject/channel_stack.yack 'channels need --memory=heap'



expect_run pool_basic test/pool_basic.yack '8 36 | pool.create: size must be >= 1 (got 0) | pool.create: size must be <= 1024 (got 1025)'
expect_run pool_wake test/pool_wake.yack '42 1 0'
expect_run pool_leak_fd test/alloc/pool_leak.yack 0
expect_no_leak pool_leak test/alloc/pool_leak.yack
expect_error pool_not_shutdown E0403 test/reject/pool_not_shutdown.yack 'linear value `workers` is never consumed'

expect_no_leak_debug thread_spawn_loop test/thread_spawn_loop.yack 100

expect_run thread_leak_fd test/alloc/thread_leak.yack 0
expect_no_leak thread_leak_alloc test/alloc/thread_leak.yack
expect_error thread_not_joined E0403 test/reject/thread_not_joined.yack 'linear value `t` is never consumed'
expect_error thread_capture_borrow E0511 test/reject/thread_capture_borrow.yack 'cannot capture the borrow'
expect_error_stack thread_stack_capture E0525 test/reject/thread_stack_capture.yack 'capturing closure cannot be sent to a thread in stack mode'
expect_error mut_borrow_read_field E0502 test/reject/mut_borrow_read_field.yack 'cannot read `c.value` while a mutable borrow is active'
expect_error callback_borrowed_binding E0514 test/reject/callback_borrowed_binding.yack 'borrows its parameter, but this callback consumes it'
expect_error callback_borrowed_call E0517 test/reject/callback_borrowed_call.yack 'its parameter is borrowed'
expect_run callback_owned test/callback_owned.yack "ab"
expect_no_leak callback_owned_leak test/callback_owned.yack
expect_run callback_borrowed_unused test/callback_borrowed_unused.yack ""
expect_check mut_borrow_after_use test/mut_borrow_after_use.yack
expect_check mut_borrow_copy_owner test/mut_borrow_copy_owner.yack
expect_graph_note arm_move_graph_line E0901 test/reject/arm_move_used_after.yack 10:33 9:24
expect_error alpage_tutorial_request_twice E3004 examples/alpage_tutorial/traps/request_twice.yack 'expected: borrow Request.t'
expect_warning container_readonly W3102 test/container_warnings/readonly_param.yack "only read"
expect_warning container_copy_hot W3101 test/container_warnings/copy_hot.yack "copies an owned list"
expect_warning container_copy_walk W3101 test/container_warnings/copy_walk.yack "copies an owned list"
expect_warning arena_concat W3104 test/container_warnings/arena_concat.yack "string_builder"
expect_no_warning container_accumulator_w3101 W3101 test/container_warnings/accumulator_ok.yack
expect_no_warning container_borrow_ok_w3102 W3102 test/container_warnings/borrow_ok.yack
expect_no_warning container_borrow_ok_w3101 W3101 test/container_warnings/borrow_ok.yack
expect_no_warning container_copy_startup W3101 test/container_warnings/copy_startup.yack
expect_alloc_warning container_root_site W3103 test/container_warnings/root_site.yack
expect_no_warning stdlib_functions W3001 examples/stdlib/src/main.yack
expect_run unused_function_runs test/unused_function.yack 1

expect_parse parse-hello examples/hello.yack "fun main/0"
expect_resolve resolve-hello examples/hello.yack "function main"
expect_types type_user examples/type_user.yack "type user : Affine -> Affine"
expect_types type_point examples/type_properties.yack "type point : Copy -> Copy"
expect_types type_linear examples/type_properties.yack "type handle : Linear -> Linear"
expect_types type_default examples/type_properties.yack "type default_affine : Affine -> Affine"
expect_types datatype_list examples/datatype_list.yack "datatype 'a list : Affine -> Affine"
expect_tokens tokens-hello examples/hello.yack "\`fun\`"
expect_tokens tokens-guard examples/guard.yack "\`<-\`"


expect_run infix-decl test/infix_decl.yack "5"


expect_run infix-ops test/infix_ops.yack "5|33|14|7|4|42|3|42|607"
expect_error infix_consume E0402 test/infix_consume.yack "used after being moved"
expect_error infix_unknown E3002 test/infix_unknown.yack 'unknown function `(<+>)`'
expect_error infix_builtin E2012 test/infix_builtin.yack "built-in operator"
expect_error infix_arity E2012 test/infix_arity.yack "exactly two parameters"

expect_run infix-star test/infix_star.yack "6|20|42"
expect_fmt infix-star-fmt test/infix_star.yack
expect_error infix_star_comment E2001 test/infix_star_comment.yack 'write `( *> )`'

expect_run infix-mangle test/infix_mangle.yack "14|6"
expect_llvm_present infix-mangle-plus test/infix_mangle.yack 'define internal i32 @yackop_lt_plus_gt\('
expect_llvm_present infix-mangle-minus test/infix_mangle.yack 'define internal i32 @yackop_lt_minus_gt\('


expect_run bool-ops test/bool_ops.yack $'A\nO\nP\nfalse/false/false/true/true/true/false/true/true/true/false/true/false/true'
expect_fmt bool-ops-fmt test/bool_ops.yack
expect_tokens tokens-andalso test/bool_ops.yack "\`andalso\`"
expect_tokens tokens-orelse test/bool_ops.yack "\`orelse\`"
expect_error bool_ops_left_nonbool E3004 test/reject/bool_ops_left.yack 'the condition of `if` must be bool'
expect_error bool_ops_right_nonbool E3004 test/reject/bool_ops_right.yack 'both branches of `if` must have the same type'


expect_run bitwise-ops test/bitwise_ops.yack "8/14/6|16/16/-4|16/3|12/24/10|255/255|7"
expect_fmt bitwise-ops-fmt test/bitwise_ops.yack
expect_tokens tokens-land test/bitwise_ops.yack "\`land\`"
expect_error bitwise_float E3004 test/reject/bitwise_float.yack 'type mismatch in the left operand'


expect_run string-constant-time test/string_constant_time.yack $'same=1\nfirst=0\nlast=0\nprefix=0\nlonger=0\nempty=1\nempty-one=0'
expect_fmt string-constant-time-fmt test/string_constant_time.yack


expect_run interp-basic test/interp_basic.yack $'n=7\nbig=12345678901\nratio=1.5\nflag=true\ntext=world\nexpr=8\ncall=7\nfield=3\nhalf=7 50%\ncash=$7\nplain 100%\nsolo'
expect_run_stack interp-basic-stack test/interp_basic.yack $'n=7\nbig=12345678901\nratio=1.5\nflag=true\ntext=world\nexpr=8\ncall=7\nfield=3\nhalf=7 50%\ncash=$7\nplain 100%\nsolo'

expect_run interp-reuse test/interp_reuse.yack $'hi bob\nbob'
expect_run_stack interp-reuse-stack test/interp_reuse.yack $'hi bob\nbob'

expect_run interp-reuse-multi test/interp_reuse_multi.yack $'bob has 3\nbob'
expect_run_stack interp-reuse-multi-stack test/interp_reuse_multi.yack $'bob has 3\nbob'
expect_run interp-reuse-field test/interp_reuse_field.yack $'bob 3\nagain bob 3'
expect_run_stack interp-reuse-field-stack test/interp_reuse_field.yack $'bob 3\nagain bob 3'

expect_run interp-owned-parts test/interp_owned_parts.yack $'hi bob!, 7\nbob has 2\nxy 7'
expect_run_stack interp-owned-parts-stack test/interp_owned_parts.yack $'hi bob!, 7\nbob has 2\nxy 7'
expect_no_leak interp_owned_parts_loop test/alloc/interp_owned_parts_loop.yack
expect_error interp_nested E2013 test/reject/interp_nested.yack 'nested interpolation'
expect_error interp_unclosed E2001 test/reject/interp_unclosed.yack 'unterminated interpolation'
expect_error interp_type E0610 test/reject/interp_type.yack 'cannot format a value of type'

expect_fmt fmt-interp test/interp_basic.yack

expect_fmt fmt-fact examples/fact.yack
expect_fmt fmt-arith examples/arith.yack
expect_fmt fmt-case examples/case_literals.yack
expect_fmt fmt-let-destructure examples/let_destructure.yack
expect_fmt fmt-case-guard examples/case_guard.yack
expect_fmt fmt-guard examples/guard.yack
expect_fmt fmt-pipe examples/pipe.yack
expect_fmt_pipe_lines fmt-pipe-lines examples/pipe.yack 2
expect_fmt fmt-list examples/list_prelude.yack
expect_fmt fmt-record-update test/record_update.yack
if "$YACK" fmt test/record_update.yack | grep -Fq '{ p3 with x = 30, y = 60 }'; then
  pass fmt-record-update-shape
else
  fail fmt-record-update-shape "expected the printed `{ base with ... }` form"
fi
expect_fmt fmt-datatype-common-field examples/datatype_common_field.yack
expect_fmt fmt-datatype test/fmt_datatype.yack
expect_fmt_golden fmt-datatype-layout test/fmt_datatype.yack test/fmt_datatype.golden
if "$YACK" fmt --check test/let_implicit.yack >/dev/null 2>&1; then
  pass fmt_preserves_implicit_let
else
  fail fmt_preserves_implicit_let "yack fmt rewrites the implicit block"
fi
if "$YACK" fmt --check test/let_optional_end.yack >/dev/null 2>&1; then
  pass fmt_preserves_omitted_end
else
  fail fmt_preserves_omitted_end "yack fmt adds the explicit end"
fi
expect_fmt fmt-list-literal examples/list_literal.yack
expect_fmt fmt-pattern-string examples/pattern_string.yack
expect_fmt fmt-pattern-bytes examples/pattern_bytes.yack
expect_fmt fmt-pattern-list-cons examples/pattern_list_cons.yack
expect_fmt fmt-types examples/generic_pair.yack
expect_fmt fmt-type-alias examples/type_alias.yack
expect_fmt fmt-consume-bang test/consume_bang.yack
expect_fmt fmt-once-parse test/once_parse.yack
expect_fmt fmt-at-most-parse test/at_most_parse.yack
expect_fmt_source fmt-try test/fmt_try.yack
expect_fmt_source fmt-try-else test/fmt_try_else.yack \
  'get () ?: 0' 'err => string_length (borrow err)' '_ => 9' 'n |> get_result ?: 0'
expect_fmt_check_unformatted fmt-check examples/map_int.yack



expect_fmt_golden fmt-annotated-lambda-layout test/fmt_annotated_lambda.yack test/fmt_annotated_lambda.golden
expect_fmt fmt-annotated-lambda test/fmt_annotated_lambda.yack
expect_fmt_comments fmt-comments
expect_fmt_imports fmt-imports
expect_fmt_clauses fmt-clauses
expect_fmt_write fmt-write
expect_fmt_best_effort fmt-best-effort



expect_run once_parse test/once_parse.yack 46

expect_run once_ok test/once_ok.yack 51
expect_error once_twice E0402 test/reject/once_twice.yack 'called more than once'
expect_error once_never E0403 test/reject/once_never.yack 'never called'
expect_error once_one_branch E0403 test/reject/once_one_branch.yack 'never called'
expect_error once_andalso E0402 test/reject/once_andalso.yack 'called more than once'

expect_run at_most_parse test/at_most_parse.yack 1
expect_error at_most_not_fn E2002 test/reject/at_most_not_fn.yack 'only applies to a function type'

expect_run at_most_ok test/at_most_ok.yack 17
expect_diag_count at_most_ok_no_e0403 E0403 0 test/at_most_ok.yack
expect_error at_most_twice E0402 test/reject/at_most_twice.yack 'called more than once'
expect_error at_most_store_val E0520 test/reject/at_most_store_val.yack 'at-most-once function'
expect_error at_most_store_plain E0520 test/reject/at_most_store_plain.yack 'at-most-once function'
expect_error once_to_at_most E0521 test/reject/once_to_at_most.yack 'cannot be passed to `@(...)`'
expect_error at_most_after_branch E0402 test/reject/at_most_after_branch.yack 'called more than once'
expect_error at_most_after_case E0402 test/reject/at_most_after_case.yack 'called more than once'

expect_run at_most_capture_string test/at_most_capture_string.yack 'hi!|none'
expect_run_stack at_most_capture_string_stack test/at_most_capture_string.yack 'hi!|none'
expect_error at_most_capture_token E0522 test/reject/at_most_capture_token.yack 'captures Linear value `t`'






expect_run closure_static test/closure_static.yack 14
expect_run_stack closure_static_stack test/closure_static.yack 14
expect_no_leak alloc_closure_static test/closure_static.yack
expect_llvm_present closure_static_block test/closure_static.yack '^@\$fnclo\.yack_one = private constant \{ ptr, ptr \} \{ ptr @\$fnadapt\.yack_one, ptr null \}'
expect_llvm_present closure_static_adapter test/closure_static.yack '^define internal i32 @\$fnadapt\.yack_one\(ptr %block, i8 %arg0\)'
closure_one_blocks=$("$YACK" llvm test/closure_static.yack 2>&1 |
                       grep -c '^@\$fnclo\.yack_one = private constant')
if [ "$closure_one_blocks" = "1" ]; then
  pass closure_static_one_block
else
  fail closure_static_one_block \
    "expected one block for yack_one, got $closure_one_blocks"
fi

expect_llvm_present closure_static_dynblock test/closure_static.yack '^%dynblock[0-9]+ = alloca \{ ptr, ptr, ptr \}$'
expect_llvm_present closure_static_dynadapt test/closure_static.yack '^define internal i32 @\$dynadapt\.0\(ptr %block, i8 %arg0\)'
expect_llvm_present closure_static_dyncode test/closure_static.yack 'getelementptr inbounds \{ ptr, ptr, ptr \}, ptr %block, i32 0, i32 2'
closure_dyn_blocks=$("$YACK" llvm test/closure_static.yack 2>&1 |
                       grep -c '^%dynblock[0-9]* = alloca')
closure_dyn_adapters=$("$YACK" llvm test/closure_static.yack 2>&1 |
                         grep -c '^define internal .*@\$dynadapt\.')
if [ "$closure_dyn_blocks" = "2" ] && [ "$closure_dyn_adapters" = "1" ]; then
  pass closure_static_dynamic_counts
else
  fail closure_static_dynamic_counts \
    "expected 2 dynamic blocks and 1 adapter, got $closure_dyn_blocks and $closure_dyn_adapters"
fi



expect_run closure_once_val test/closure_once_val.yack $'job\n7'


expect_run closure_capture_once test/closure_capture_once.yack 7
expect_run closure_at_most_val test/closure_at_most_val.yack $'done\nmoved\n8'
expect_no_leak alloc_closure_once test/alloc/closure_once_no_leak.yack


expect_llvm_present closure_once_block test/closure_once_val.yack '^%clo[0-9]+ = call ptr @yack_alloc\('
expect_llvm_present closure_once_call test/closure_once_val.yack '^define internal void @\$clo\.0\(ptr %block, i8 %arg0\)'
expect_llvm_present closure_once_drop test/closure_once_val.yack '^define internal void @\$clodrop\.0\(ptr %block\)'
closure_blocks=$("$YACK" llvm test/closure_once_val.yack 2>&1 |
                   grep -c '^define internal .*@\$clo\.')
if [ "$closure_blocks" = "2" ]; then
  pass closure_once_two_blocks
else
  fail closure_once_two_blocks \
    "expected 2 capturing blocks (run, report), got $closure_blocks"
fi
expect_error closure_val_twice E0402 test/reject/closure_val_twice.yack 'called more than once'
expect_error closure_val_never E0403 test/reject/closure_val_never.yack 'never called'
expect_error closure_plain_val E0511 test/reject/closure_plain_val.yack 'closure cannot capture'
expect_error closure_borrow_capture E0511 test/reject/closure_borrow_capture.yack 'cannot capture the borrow'



expect_no_leak alloc_closure_at_most_drop test/alloc/closure_at_most_drop.yack
expect_no_leak alloc_closure_at_most_branch test/alloc/closure_at_most_branch.yack
expect_run closure_param_val test/closure_param_val.yack $'called\nonce'
expect_no_leak alloc_closure_param_val test/closure_param_val.yack
expect_llvm_present closure_at_most_drop_hook test/alloc/closure_at_most_drop.yack '^%clo\.drophas[0-9]+ = icmp ne ptr %clo\.drop'
expect_llvm_present closure_at_most_drop_call test/alloc/closure_at_most_drop.yack '^call void %clo\.drop[0-9]+\(ptr %clo'


expect_llvm_absent closure_once_no_drop test/closure_once_val.yack '%clo\.drophas'
expect_error closure_at_most_token E0523 test/reject/closure_at_most_token.yack 'may never be called'




expect_run_stack closure_once_val_stack test/closure_once_val.yack $'job\n7'
expect_run_stack closure_capture_once_stack test/closure_capture_once.yack 7
expect_run_stack closure_at_most_val_stack test/closure_at_most_val.yack $'done\nmoved\n8'
expect_run_stack closure_param_val_stack test/closure_param_val.yack $'called\nonce'
expect_run_stack closure_static_stack2 test/closure_static.yack 14
expect_error closure_in_arena E0524 test/reject/closure_in_arena.yack 'capturing closure created inside an `arena` block'

expect_error once_store_val E0520 test/reject/once_store_val.yack 'can only be called or passed to a `!(...)` parameter'
expect_diag_count once_store_val_no_e0403 E0403 0 test/reject/once_store_val.yack
expect_error once_store_plain_param E0520 test/reject/once_store_plain_param.yack 'can only be called or passed to a `!(...)` parameter'
expect_diag_count once_store_plain_param_no_e0403 E0403 0 test/reject/once_store_plain_param.yack




expect_run closure_store_record test/closure_store_record.yack 1
expect_run_stack closure_store_record_stack test/closure_store_record.yack 1
expect_run closure_store_tuple test/closure_store_tuple.yack 2
expect_run_stack closure_store_tuple_stack test/closure_store_tuple.yack 2
expect_run closure_store_return test/closure_store_return.yack 7
expect_run_stack closure_store_return_stack test/closure_store_return.yack 7
expect_run closure_record_once test/closure_record_once.yack 'called'
expect_run_stack closure_record_once_stack test/closure_record_once.yack 'called'
expect_run closure_tuple_once test/closure_tuple_once.yack $'tuple\n7'
expect_run_stack closure_tuple_once_stack test/closure_tuple_once.yack $'tuple\n7'
expect_run closure_return_once test/closure_return_once.yack 'returned'
expect_run_stack closure_return_once_stack test/closure_return_once.yack 'returned'
expect_run closure_return_at_most test/closure_return_at_most.yack 0
expect_run_stack closure_return_at_most_stack test/closure_return_at_most.yack 0


expect_no_leak alloc_closure_record_drop test/closure_record_drop.yack
expect_no_leak alloc_closure_return_at_most test/closure_return_at_most.yack
expect_no_leak alloc_closure_record_once test/closure_record_once.yack
expect_no_leak alloc_closure_tuple_once test/closure_tuple_once.yack
expect_no_leak alloc_closure_return_once test/closure_return_once.yack




expect_run closure_capture_call test/closure_capture_call.yack $'XXXXXXXXXXXXX\n1\ncaptured-call'
expect_run_stack closure_capture_call_stack test/closure_capture_call.yack $'XXXXXXXXXXXXX\n1\ncaptured-call'
expect_no_leak alloc_closure_capture_call test/closure_capture_call.yack


expect_run closure_docs test/closure_docs.yack $'hi\nbye\nonce\nclosed\na\n5'
expect_run_stack closure_docs_stack test/closure_docs.yack $'hi\nbye\nonce\nclosed\na\n5'
expect_no_leak alloc_closure_docs test/closure_docs.yack



expect_run closure_generic_capture test/closure_generic_capture.yack 3
expect_no_leak alloc_closure_generic_capture test/closure_generic_capture.yack
expect_run closure_generic_capture_atmost test/closure_generic_capture_atmost.yack 0
expect_no_leak alloc_closure_generic_capture_atmost test/closure_generic_capture_atmost.yack

expect_run closure_generic_capture_twice test/closure_generic_capture_twice.yack 5
expect_no_leak alloc_closure_generic_capture_twice test/closure_generic_capture_twice.yack
expect_run thread_spawn_generic test/thread_spawn_generic.yack 0


expect_error closure_record_once_drop E0403 test/reject/closure_record_once_drop.yack 'linear value `h` is never consumed'
expect_error closure_array_once E0520 test/reject/closure_array_once.yack 'can only be called or passed to a `!(...)` parameter'
expect_error closure_at_most_capture_linear E0523 test/reject/closure_at_most_capture_linear.yack 'may never be called'






expect_run closure_datatype_at_most test/closure_datatype_at_most.yack 0
expect_run_stack closure_datatype_at_most_stack test/closure_datatype_at_most.yack 0
expect_run closure_datatype_once test/closure_datatype_once.yack 42

expect_run closure_datatype_constant test/closure_datatype_constant.yack 7
expect_run_stack closure_datatype_once_stack test/closure_datatype_once.yack 42
expect_run closure_list_at_most test/closure_list_at_most.yack $'a\nb\n0'
expect_run_stack closure_list_at_most_stack test/closure_list_at_most.yack $'a\nb\n0'
expect_run closure_list_lambda test/closure_list_lambda.yack 7
expect_run_stack closure_list_lambda_stack test/closure_list_lambda.yack 7
expect_run closure_dynamic_escape test/closure_dynamic_escape.yack $'100\n2'
expect_run_stack closure_dynamic_escape_stack test/closure_dynamic_escape.yack $'100\n2'
expect_run closure_dynamic_capture test/closure_dynamic_capture.yack $'100\n2'
expect_run_stack closure_dynamic_capture_stack test/closure_dynamic_capture.yack $'100\n2'
expect_no_leak alloc_closure_datatype_at_most test/closure_datatype_at_most.yack
expect_no_leak alloc_closure_datatype_once test/closure_datatype_once.yack
expect_no_leak alloc_closure_list_at_most test/closure_list_at_most.yack
expect_no_leak alloc_closure_list_lambda test/closure_list_lambda.yack
expect_no_leak alloc_closure_dynamic_escape test/closure_dynamic_escape.yack
expect_no_leak alloc_closure_dynamic_capture test/closure_dynamic_capture.yack
expect_error closure_list_once_drop E0403 test/reject/closure_list_once_drop.yack 'linear value `xs` is never consumed'
expect_run closure_list_grades test/alloc/closure_list_grades.yack '1'
expect_run_stack closure_list_grades_stack test/alloc/closure_list_grades.yack '1'
expect_no_leak alloc_closure_list_grades test/alloc/closure_list_grades.yack



expect_error closure_list_once_generic E0403 test/reject/closure_list_once_generic.yack ''
expect_error token_list_generic E0403 test/reject/token_list_generic.yack ''
expect_check closure_list_borrow_view test/closure_list_borrow_view.yack


expect_run phantom_basic test/phantom_basic.yack '3.5'
expect_run typestate_file test/typestate_file.yack ''


expect_llvm_present phantom_erased test/typestate_file.yack 'yack_data_door = type'
expect_llvm_absent phantom_erased_state test/typestate_file.yack 'yack_data_door__'
expect_run phantom_recursive test/phantom_recursive.yack 'ok'
expect_llvm_absent phantom_recursive_erased test/phantom_recursive.yack 'yack_data_t__'


expect_run nat_vec_basic test/nat_vec_basic.yack '0'
expect_run nat_length test/nat_length.yack '7'
expect_llvm_present nat_length_3 test/nat_length.yack 'yack_len__int32_nat3'
expect_llvm_present nat_length_4 test/nat_length.yack 'yack_len__int32_nat4'
expect_run nat_from_array test/nat_from_array.yack '30'
expect_no_leak nat_from_array_leak test/alloc/nat_from_array_leak.yack
expect_fmt nat_vec_fmt test/nat_vec_basic.yack
expect_error nat_vec_mismatch E3004 test/reject/nat_vec_mismatch.yack 'expected: (float, 4) vec'
expect_error nat_as_int E3004 test/reject/nat_as_int.yack 'is not a natural'
expect_error nat_type_as_natural E3004 test/reject/nat_type_as_natural.yack 'is not an ordinary type argument'
expect_error nat_unbound E0101 test/reject/nat_unbound.yack 'is not a natural parameter in scope'

expect_run nat_push_pop test/nat_push_pop.yack '0'
expect_run nat_concat test/nat_concat.yack '0'
expect_run nat_double test/nat_double.yack '0'
expect_fmt nat_arith_fmt test/nat_push_pop.yack
expect_error nat_concat_wrong E3004 test/reject/nat_concat_wrong.yack 'found: (int, 5) vec'
expect_error nat_negative E3004 test/reject/nat_negative.yack 'found: (int, 0) vec'
expect_error nat_unsolved E0102 test/reject/nat_unsolved.yack 'cannot solve natural constraint'


expect_run vec_basic test/vec_basic.yack $'0\n1\n2\n23'
expect_run vec_float test/vec_float.yack $'6\n1'
expect_run vec_fin test/vec_fin.yack '2'
expect_no_leak vec_leak test/alloc/vec_leak.yack
expect_run nat_short_vec test/nat_short_vec.yack '3'
expect_fmt nat_short_fmt test/nat_short_vec.yack
expect_error phantom_mismatch E3004 test/reject/phantom_mismatch.yack 'expected: meters length'
expect_error typestate_wrong_state E3004 test/reject/typestate_wrong_state.yack 'expected: closed door'
expect_error typestate_leak E0403 test/reject/typestate_leak.yack 'linear value `door` is never consumed'
expect_error closure_datatype_once_drop E0403 test/reject/closure_datatype_once_drop.yack 'linear value `boxed` is never consumed'
expect_error closure_array_at_most E0520 test/reject/closure_array_at_most.yack 'at-most-once function `g` can only be called'

expect_error once_two_params E0402 test/reject/once_two_params.yack 'used after being moved'

expect_run once_capture_forward test/once_capture_forward.yack 7

expect_run once_capture_string test/once_capture_string.yack 'hi!'
expect_run_stack once_capture_string_stack test/once_capture_string.yack 'hi!'
expect_run once_capture_token test/once_capture_token.yack 7
expect_run once_capture_chain test/once_capture_chain.yack 'hi!'
expect_error once_capture_token_dropped E0522 test/reject/once_capture_token_dropped.yack 'captures Linear value `t`'


expect_diag_count once_capture_token_dropped_no_w3001 W3001 0 test/reject/once_capture_token_dropped.yack
expect_error closure_capture E0511 test/reject/closure.yack
expect_error local_fun_escape E0518 test/reject/local_fun.yack
expect_error local_fun_shadow E0519 test/reject/local_fun_shadow.yack

expect_run capture_map test/capture_map.yack 30
expect_run capture_filter test/capture_filter.yack 2
expect_run capture_two test/capture_two.yack 51
expect_run capture_recurse test/capture_recurse.yack 30
expect_run capture_foldl test/capture_foldl.yack 24
expect_run capture_two_lambdas test/capture_two_lambdas.yack 1836
expect_run capture_same test/capture_same.yack 13
expect_spec_count capture_same_one_spec test/capture_same.yack 1
expect_run_stack capture_map_stack test/capture_map.yack 30
expect_run_stack capture_filter_stack test/capture_filter.yack 2
expect_run_stack capture_foldl_stack test/capture_foldl.yack 24
expect_run_stack capture_two_lambdas_stack test/capture_two_lambdas.yack 1836
expect_run_stack capture_same_stack test/capture_same.yack 13
expect_error capture_string_moved E0402 test/reject/capture_string_moved.yack 'used after being moved'
expect_error capture_stored E0511 test/reject/capture_stored.yack 'is stored or returned'
expect_no_leak alloc_capture_leak test/alloc/capture_leak.yack
expect_no_leak alloc_once_capture_leak test/alloc/once_capture_leak.yack
expect_no_leak alloc_at_most_capture_leak test/alloc/at_most_capture_leak.yack
expect_diag_count capture_dedup_diag E3004 1 test/reject/capture_dup_diag.yack
expect_error partial E1003 test/reject/partial.yack
expect_error type_mismatch E3004 test/reject/type_mismatch.yack
expect_error guard_no_else E2002 test/reject/guard_no_else.yack

expect_error try_nested E2010 test/reject/try_nested.yack '`?` must be the whole right-hand side of a `val`'
expect_error try_in_body E2010 test/reject/try_in_body.yack 'the block value is already a result/option; remove `?`'
expect_error try_pipe E2010 test/reject/try_pipe.yack '(a |> f)?'
expect_error try_not_tail E2010 test/reject/try_not_tail.yack 'would only leave the inner block'
expect_error try_not_tail_arg E2010 test/reject/try_not_tail_arg.yack 'would only leave the inner block'
expect_error try_no_annot E2011 test/reject/try_no_annot.yack '`?` needs the enclosing function to declare a `result` or `option` return type'
expect_error try_int_return E2011 test/reject/try_int_return.yack '`?` needs the enclosing function to declare a `result` or `option` return type'
expect_error try_local_type_missing E2011 test/reject/try_local_type_missing.yack '`?` needs the enclosing function to declare a `result` or `option` return type'
expect_error try_lambda_no_annot E2011 test/reject/try_lambda_no_annot.yack '`?` needs the enclosing function to declare a `result` or `option` return type'

expect_error try_option_in_result E3048 test/reject/try_option_in_result.yack '`?` on a value that is not a `result`'
expect_error try_result_in_option E3048 test/reject/try_result_in_option.yack '`?` on a value that is not an `option`'
expect_error try_lambda_outer_shape E2011 test/reject/try_lambda_outer_shape.yack '`?` needs the enclosing function to declare a `result` or `option` return type'

expect_error try_linear_unclosed E0403 test/reject/try_linear_unclosed.yack '`?` at 5:17 may return early before the value is consumed'

expect_error try_borrowed E3004 test/reject/try_borrowed.yack 'type mismatch in constructor `Error`'

expect_check try_accept test/try/try_accept.yack

expect_error try_module_missing E2011 test/reject/try_module_missing.yack '`?` needs the enclosing function to declare a `result` or `option` return type'
expect_error try_oracle_unknown E2020 test/reject/try_oracle_unknown.yack 'cannot tell whether this is an `option` or a `result`'
expect_error try_else_shadow E2020 test/reject/try_else_shadow.yack 'cannot tell whether this is an `option` or a `result`'
expect_error try_else_option_binding E3048 test/reject/try_else_option_binding.yack '`None` has no message'
expect_error try_else_nested E2010 test/reject/try_else_nested.yack 'whole right-hand side of a `val`'
expect_error guard_fallback_type E3004 test/reject/guard_fallback_type.yack
expect_error arity E3003 test/reject/arity.yack
expect_error unknown_var E3001 test/reject/unknown_var.yack
expect_error type_alias_arity E3029 test/reject/type_alias_arity.yack
expect_error type_alias_unknown E3012 test/reject/type_alias_unknown.yack
expect_error type_alias_duplicate E3013 test/reject/type_alias_duplicate.yack
expect_error type_alias_property E2002 test/reject/type_alias_property.yack
expect_error duplicate_param E3008 test/reject/duplicate_param.yack
expect_error duplicate_function E3009 test/reject/duplicate_function.yack
expect_error builtin_redefine E3011 test/reject/builtin_redefine.yack
expect_error no_main E3010 test/reject/no_main.yack
expect_error main_params E3010 test/reject/main_params.yack
expect_error main_returns_int E3010 test/reject/main_returns_int.yack
expect_error lexical_error E2001 test/reject/lexical_error.yack
expect_error integer_literal_range E2002 test/reject/integer_literal_range.yack
expect_error literal_int32_overflow E2002 test/reject/literal_int32_overflow.yack
expect_error syntax_error E2002 test/reject/syntax_error.yack
for multi in test/reject/multi_*.yack; do
  expect_multi "$multi"
done
expect_error use_after_move E0402 test/reject/use_after_move.yack
expect_error unconsumed_token E0403 test/reject/unconsumed_token.yack
expect_error token_branch_mismatch E0403 test/reject/token_branch_mismatch.yack
expect_error token_param_forgot E0403 test/reject/token_param_forgot.yack
expect_error resource_use_after_move E0402 test/reject/resource_use_after_move.yack
expect_error resource_equality E3004 test/reject/resource_equality.yack
expect_error type_copy_affine_field E3015 test/reject/type_copy_affine_field.yack
expect_error type_affine_linear_field E3016 test/reject/type_affine_linear_field.yack
expect_error type_unknown_field E3012 test/reject/type_unknown_field.yack
expect_error type_duplicate E3013 test/reject/type_duplicate.yack
expect_error record_missing_field E3004 test/reject/record_missing_field.yack
expect_error record_unknown_field E3014 test/reject/record_unknown_field.yack
expect_error datatype_common_field_partial E3014 test/reject/datatype_common_field_partial.yack "common to every constructor"
expect_error record_duplicate_field E3018 test/reject/record_duplicate_field.yack
expect_error record_use_after_move E0402 test/reject/record_use_after_move.yack
expect_error record_update_unknown_field E3050 test/reject/record_update_unknown_field.yack 'record has no field `z`'
expect_error record_update_unknown_type E3049 test/reject/record_update_unknown_type.yack 'must have a known record type'
expect_error record_update_use_after_move E0402 test/reject/record_update_use_after_move.yack
expect_error record_linear_not_consumed E0403 test/reject/record_linear_not_consumed.yack
expect_error int_bool_mismatch E3004 test/reject/int_bool_mismatch.yack
expect_error tuple_index_out_of_bounds E3019 test/reject/tuple_index_out_of_bounds.yack
expect_error tuple_index_non_tuple E3019 test/reject/tuple_index_non_tuple.yack
expect_error tuple_use_after_move E0402 test/reject/tuple_use_after_move.yack
expect_error tuple_argument_mismatch E3004 test/reject/tuple_argument_mismatch.yack
expect_error case_non_exhaustive E3021 test/reject/case_non_exhaustive.yack
expect_error let_refutable E3021 test/reject/let_refutable.yack
expect_error case_guard_type E3004 test/reject/case_guard_type.yack
expect_error case_guard_exhaustive E3021 test/reject/case_guard_exhaustive.yack
expect_error pipe_rhs E2002 test/reject/pipe_rhs.yack
expect_error lambda_borrowed_move E0512 test/reject/lambda_borrowed_move.yack

expect_error trap_affine_borrow_after_move E0402 test/reject/trap_affine_borrow_after_move.yack
expect_error trap_concat_borrow_operand E3004 test/reject/trap_concat_borrow_operand.yack
expect_error trap_concat_twice E0402 test/reject/trap_concat_twice.yack
expect_error trap_copy_generic_param E3015 test/reject/trap_copy_generic_param.yack
expect_error trap_lin_arena E0403 test/reject/trap_lin_arena.yack
expect_error http_armed_forgot_closing E0403 test/reject/http_armed_forgot_closing.yack
expect_error trap_lin_discard_val E0403 test/reject/trap_lin_discard_val.yack
expect_error trap_lin_guard_branch E0403 test/reject/trap_lin_guard_branch.yack
expect_error trap_guard_lin_fallback E0403 test/reject/trap_guard_lin_fallback.yack
expect_error trap_guard_lin_guarded E0403 test/reject/trap_guard_lin_guarded.yack
GUARD_OUT=$'hi!\nnone\n1\n0\npqr\nno-b\nno-a'
expect_run guard_owned_heap test/guard/guard_owned.yack "$GUARD_OUT"
expect_run_stack guard_owned_stack test/guard/guard_owned.yack "$GUARD_OUT"



TRY_RESULT_OUT=$'21\nstep2-bad\n12\nok\n42\n6\nno-flag\nzero\n2\n42\nzero\n106\nstep2-bad'
expect_run try_result_heap test/try/try_result.yack "$TRY_RESULT_OUT"
expect_run_stack try_result_stack test/try/try_result.yack "$TRY_RESULT_OUT"
TRY_OPTION_OUT=$'42\nnone\nsecond-ok\n4\n6\nnone\nnone\n2'
expect_run try_option_heap test/try/try_option.yack "$TRY_OPTION_OUT"
expect_run_stack try_option_stack test/try/try_option.yack "$TRY_OPTION_OUT"
TRY_NESTED_OUT=$'12\n7\nouter-step\nlocal-none\n4'
expect_run try_nested_fun_heap test/try/try_nested_fun.yack "$TRY_NESTED_OUT"
expect_run_stack try_nested_fun_stack test/try/try_nested_fun.yack "$TRY_NESTED_OUT"
TRY_ARENA_OUT=$'xm\n5\n1\nzpadding\nym'
expect_run try_arena_heap test/try/try_arena.yack "$TRY_ARENA_OUT"
expect_run_stack try_arena_stack test/try/try_arena.yack "$TRY_ARENA_OUT"
expect_no_leak alloc_try_no_leak test/alloc/try_no_leak.yack

TRY_MODULE_OUT=$'7\n0\n8\n1'
expect_run try_module test/try/try_module.yack "$TRY_MODULE_OUT"
expect_run try_local_protocol test/try/try_local_protocol.yack $'3\n0'
TRY_ELSE_OPTION_OUT=$'7\n0'
expect_run try_else_option test/try/try_else_option.yack "$TRY_ELSE_OPTION_OUT"
TRY_ELSE_RESULT_OUT=$'7\n3\n99'
expect_run try_else_result test/try/try_else_result.yack "$TRY_ELSE_RESULT_OUT"
TRY_ELSE_PIPE_OUT=$'13\n10'
expect_run try_else_pipe test/try/try_else_pipe.yack "$TRY_ELSE_PIPE_OUT"
TRY_ELSE_LAZY_OUT=$'7\nfallback ran\n0'
expect_run try_else_lazy test/try/try_else_lazy.yack "$TRY_ELSE_LAZY_OUT"
expect_run try_else_annot test/try/try_else_annot.yack '0'
expect_no_leak alloc_try_else_no_leak test/alloc/try_else_no_leak.yack
expect_error trap_lin_in_option E0403 test/reject/trap_lin_in_option.yack
expect_error trap_lin_in_tuple_field_read E0403 test/reject/trap_lin_in_tuple_field_read.yack
expect_error trap_lin_poly_drop E0403 test/reject/trap_lin_poly_drop.yack
expect_error trap_lin_poly_dup E0402 test/reject/trap_lin_poly_dup.yack
expect_error trap_lin_return_dropped_call E0403 test/reject/trap_lin_return_dropped_call.yack
expect_error trap_lin_seq_discard E0403 test/reject/trap_lin_seq_discard.yack
expect_error trap_lin_shadow E0403 test/reject/trap_lin_shadow.yack
expect_error trap_lin_twice E0402 test/reject/trap_lin_twice.yack
expect_error trap_lin_literal_twice E0402 test/reject/trap_lin_literal_twice.yack


expect_run borrow_arm_move test/borrow/arm_move.yack "31"


expect_run borrow_map_keys_read test/borrow/map_keys_read.yack $'3\n3\n3'
expect_run_stack borrow_arm_move_stack test/borrow/arm_move.yack "31"
expect_no_leak borrow_arm_move_leak test/borrow/arm_move.yack



expect_run_inline borrow_elem_array_data test/borrow_elem_array_data.yack "42"
expect_run_stack borrow_elem_array_data_stack test/borrow_elem_array_data.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_array_data_stack_inline test/borrow_elem_array_data.yack "42"
expect_llvm_absent borrow_elem_array_data_slot test/borrow_elem_array_data.yack 'call i32 @yack_value_of\(ptr %slot'
expect_run_inline borrow_elem_map_data test/borrow_elem_map_data.yack "42"
expect_run_stack borrow_elem_map_data_stack test/borrow_elem_map_data.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_map_data_stack_inline test/borrow_elem_map_data.yack "42"
expect_llvm_absent borrow_elem_map_data_slot test/borrow_elem_map_data.yack 'call i32 @yack_value_of\(ptr %slot'
expect_run_inline borrow_elem_array_list test/borrow_elem_array_list.yack "42"
expect_run_stack borrow_elem_array_list_stack test/borrow_elem_array_list.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_array_list_stack_inline test/borrow_elem_array_list.yack "42"
expect_run_inline borrow_elem_kernel_data test/borrow_elem_kernel_data.yack "42"
expect_run_stack borrow_elem_kernel_data_stack test/borrow_elem_kernel_data.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_kernel_data_stack_inline test/borrow_elem_kernel_data.yack "42"
expect_run_inline borrow_elem_array_nested test/borrow_elem_array_nested.yack "2"
expect_run_stack borrow_elem_array_nested_stack test/borrow_elem_array_nested.yack "2"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_array_nested_stack_inline test/borrow_elem_array_nested.yack "2"
expect_run_inline borrow_elem_map_nested test/borrow_elem_map_nested.yack "1"
expect_run_stack borrow_elem_map_nested_stack test/borrow_elem_map_nested.yack "1"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_map_nested_stack_inline test/borrow_elem_map_nested.yack "1"
expect_run_inline borrow_elem_array_record test/borrow_elem_array_record.yack "42"
expect_run_stack borrow_elem_array_record_stack test/borrow_elem_array_record.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_array_record_stack_inline test/borrow_elem_array_record.yack "42"
expect_run_inline borrow_elem_map_record test/borrow_elem_map_record.yack "42"
expect_run_stack borrow_elem_map_record_stack test/borrow_elem_map_record.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_map_record_stack_inline test/borrow_elem_map_record.yack "42"
expect_run_inline borrow_elem_array_nonview test/borrow_elem_array_nonview.yack "42"
expect_run_stack borrow_elem_array_nonview_stack test/borrow_elem_array_nonview.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_array_nonview_stack_inline test/borrow_elem_array_nonview.yack "42"
expect_run_inline borrow_elem_map_nonview test/borrow_elem_map_nonview.yack "42"
expect_run_stack borrow_elem_map_nonview_stack test/borrow_elem_map_nonview.yack "42"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_elem_map_nonview_stack_inline test/borrow_elem_map_nonview.yack "42"


expect_run_inline borrow_tuple_record_match test/borrow_tuple_record_match.yack $'1\n8\n1\n6'
expect_run_stack borrow_tuple_record_match_stack test/borrow_tuple_record_match.yack $'1\n8\n1\n6'
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_tuple_record_match_stack_inline test/borrow_tuple_record_match.yack $'1\n8\n1\n6'
expect_llvm_absent borrow_tuple_record_match_extract_ptr test/borrow_tuple_record_match.yack 'extractvalue ptr %'



expect_run suffix_borrow_tail test/suffix_borrow_tail.yack "55"
expect_run_stack suffix_borrow_tail_stack test/suffix_borrow_tail.yack "55"
expect_error arm_move_used_after E0501 test/reject/arm_move_used_after.yack
expect_error arm_move_same_arm E0501 test/reject/arm_move_same_arm.yack
expect_error arm_move_after_case E0501 test/reject/arm_move_after_case.yack
expect_error trap_lin_wildcard E0403 test/reject/trap_lin_wildcard.yack
expect_error trap_lin_ctor_wildcard E0403 test/reject/trap_lin_ctor_wildcard.yack
expect_error trap_lin_record_omitted E0403 test/reject/trap_lin_record_omitted.yack
expect_error trap_lin_nested_wildcard E0403 test/reject/trap_lin_nested_wildcard.yack
expect_error borrow_builtin_escape E0507 test/reject/borrow_builtin_escape.yack
expect_error borrow_arena_escape E0703 test/reject/borrow_arena_escape.yack
expect_error borrow_arena_escape_composite E0703 test/reject/borrow_arena_escape_composite.yack
expect_error nested_field_use_after_move E0402 test/reject/nested_field_use_after_move.yack
expect_error generic_tuple_field_reuse E0402 test/reject/generic_tuple_field_reuse.yack
expect_error callback_named_owns E0513 test/reject/callback_named_owns.yack
expect_error case_unknown_constructor E3027 test/reject/case_unknown_constructor.yack
expect_error case_branch_type E3004 test/reject/case_branch_type.yack
expect_error pattern_string_type E3004 test/reject/pattern_string_type.yack "string pattern"
expect_error pattern_bytes_type E3004 test/reject/pattern_bytes_type.yack "bit array pattern"
expect_error constructor_arity E3026 test/reject/constructor_arity.yack
expect_error datatype_duplicate_constructor E3024 test/reject/datatype_duplicate_constructor.yack
expect_error datatype_copy_linear E3015 test/reject/datatype_copy_linear.yack
expect_error datatype_affine_linear E3016 test/reject/datatype_affine_linear.yack
expect_error borrow_non_variable E0500 test/reject/borrow_non_variable.yack
expect_error borrow_mut_literal E0500 test/reject/borrow_mut_literal.yack "immutable"
expect_error borrow_mut_int_array E0516 test/reject/borrow_mut_int_array.yack "mutable borrow of a container"
expect_error borrow_return E0503 test/reject/borrow_return.yack
expect_error equality_token E3004 test/reject/equality_token.yack
expect_error generic_add_bool E3004 test/reject/generic_add_bool.yack
expect_error float_modulo E3004 test/reject/float_modulo.yack
expect_error float_equality E3004 test/reject/float_equality.yack
expect_error record_pattern_unknown_field E3014 test/reject/record_pattern_unknown_field.yack
expect_error record_pattern_non_record E3014 test/reject/record_pattern_non_record.yack
expect_error generic_missing_constructor E3021 test/reject/generic_missing_constructor.yack
expect_error generic_type_arity E3029 test/reject/generic_type_arity.yack
expect_error generic_argument_mismatch E3004 test/reject/generic_argument_mismatch.yack
expect_error nested_bool_option_missing E3021 test/reject/nested_bool_option_missing.yack
expect_error nested_tuple_missing E3021 test/reject/nested_tuple_missing.yack
expect_error nested_option_missing E3021 test/reject/nested_option_missing.yack
expect_check_terminates case_tuple_lists_terminates test/case_tuple_lists.yack
expect_check_terminates case_tuple_lists_missing_terminates test/reject/case_tuple_lists_missing.yack
expect_error case_tuple_lists_missing E3021 test/reject/case_tuple_lists_missing.yack
expect_error borrow_return_ambiguous E0503 test/reject/borrow_return_ambiguous.yack
expect_error borrow_return_wrong_source E0506 test/reject/borrow_return_wrong_source.yack
expect_error borrow_return_range E0504 test/reject/borrow_return_range.yack
expect_error borrow_return_non_borrow_param E0505 test/reject/borrow_return_non_borrow_param.yack
expect_error borrow_local_escape E0507 test/reject/borrow_local_escape.yack
expect_error borrow_from_unknown_name E0505 test/reject/borrow_from_unknown_name.yack
expect_error borrow_let_escape E0501 test/reject/borrow_let_escape.yack
expect_error borrow_aggregate_return E0503 test/reject/borrow_aggregate_return.yack
expect_error lambda_borrow_return E0503 test/reject/lambda_borrow_return.yack
expect_error named_function_alias E0402 test/reject/named_function_alias.yack
expect_error token_field_double_move E0402 test/reject/token_field_double_move.yack
expect_error callback_convention_annotated E3004 test/reject/callback_convention_annotated.yack
expect_error array_affine_element E3040 test/reject/array_affine_element.yack
expect_error list_prelude_redeclare E3013 test/reject/list_prelude_redeclare.yack
expect_error module_use_after_move E0402 test/reject/module_use_after_move.yack
expect_error module_import_prelude_collision E3030 test/reject/module_import_prelude_collision.yack
expect_error module_import_ambiguous E3030 test/reject/module_import_ambiguous.yack
expect_error module_import_alias_collision E3030 test/reject/module_import_alias_collision.yack
expect_error module_import_local_collision E3030 test/reject/module_import_local_collision.yack
expect_error module_import_prelude_alias E3030 test/reject/module_import_prelude_alias.yack
expect_error module_import_unknown E3031 test/reject/module_import_unknown.yack
expect_error module_import_type_as_value E3031 test/reject/module_import_type_as_value.yack
expect_error module_unqualified_import E3002 test/reject/module_unqualified_import.yack
expect_error module_unknown_member E3002 test/reject/module_unknown_member.yack 'unknown function `os.nope`'
expect_error map_get_affine E3044 test/reject/map_get_affine.yack
expect_error map_key_moved E0402 test/reject/map_key_moved.yack
expect_error array_get_affine E3041 test/reject/array_get_affine.yack
expect_error array_kernel_user E3042 test/reject/array_kernel_user.yack
expect_error bytes_write_user E3042 test/reject/bytes_write_user.yack


expect_error sys_socket_user E3042 test/reject/sys_socket_user.yack '`sys.socket_tcp` is an internal system primitive'
expect_error sys_epoll_user E3042 test/reject/sys_epoll_user.yack '`sys.epoll_create` is an internal system primitive'
expect_error sys_close_user E3042 test/reject/sys_close_user.yack '`sys.close` is an internal system primitive'
expect_error sys_loopback_user E3042 test/reject/sys_loopback_user.yack '`sys.socket_tcp` is an internal system primitive'
expect_error sys_reuseport_user E3042 test/reject/sys_reuseport_user.yack '`sys.reuseport` is an internal system primitive'

expect_check sys_public_scalars test/sys_public_scalars.yack




mkdir -p "$TMP/kc/src" "$TMP/kc/mylib/src"
cat > "$TMP/kc/yack.toml" <<'EOF'
[package]
name = "kc"
[dependencies]
mylib = "mylib"
EOF
cat > "$TMP/kc/mylib/src/k.yack" <<'EOF'
fun peek (values : borrow int array) : int = array_kernel_load (values, 1000000)
EOF
cat > "$TMP/kc/src/main.yack" <<'EOF'
import mylib/k
fun main () =
    let val values = array_new ()
    in print_int (k.peek (borrow values))
    end
EOF
expect_error kernel_dependency E3042 "$TMP/kc/src/main.yack" '`array_kernel_load` is an internal array primitive'
mkdir -p "$TMP/kb/src"
cat > "$TMP/kb/yack.toml" <<'EOF'
[package]
name = "kb"
[dependencies]
self = "."
EOF
cat > "$TMP/kb/src/main.yack" <<'EOF'
fun main () =
    let val values : int array = array_new ()
    in print_int (array_kernel_load (borrow values, 100000))
    end
EOF
expect_error kernel_self_dependency E3042 "$TMP/kb/src/main.yack"
stdlib_array_output=$("$YACK" check lib/yack/src/array.yack 2>&1)
stdlib_array_status=$?
if [ "$stdlib_array_status" -ne 0 ] ||
   printf '%s' "$stdlib_array_output" | grep -q '\[E3042\]\|\[W3001\]'; then
  fail stdlib_array_relative "expected a clean check, got exit $stdlib_array_status"
  printf '%s\n' "$stdlib_array_output" | head -20 | sed 's/^/     /'
else
  pass stdlib_array_relative
fi



mkdir -p "$TMP/kn/src"
cat > "$TMP/kn/yack.toml" <<EOF
[package]
name = "kn"
[dependencies]
yack = { path = "$PWD/lib/yack" }
net = { path = "$PWD/lib/net" }
EOF
cat > "$TMP/kn/src/main.yack" <<'EOF'
import net/Net

fun main () =
    case Net.listen (0) of
        Error (message) => print_string (message)
      | Ok (listener) =>
            let val port = Net.local_port (borrow listener)
                val _ = print_int (port)
            in Net.close_listener (listener) end
EOF
expect_check trusted_net_package "$TMP/kn/src/main.yack"


mkdir -p "$TMP/kf/src" "$TMP/kf/fake/src"
cat > "$TMP/kf/yack.toml" <<EOF
[package]
name = "kf"
[dependencies]
yack = { path = "$PWD/lib/yack" }
net = { path = "fake" }
EOF
cat > "$TMP/kf/fake/yack.toml" <<'EOF'
[package]
name = "net"
EOF
cat > "$TMP/kf/fake/src/Net.yack" <<'EOF'
fun accept_raw (fd : int) : int = sys.accept (fd)
EOF
cat > "$TMP/kf/src/main.yack" <<'EOF'
import net/Net
fun main () = print_int (Net.accept_raw (3))
EOF
expect_error untrusted_net_package E3042 "$TMP/kf/src/main.yack" '`sys.accept` is an internal system primitive'
expect_error array_free_then_use E0402 test/reject/array_free_then_use.yack
expect_error array_borrow_mutation E0502 test/reject/array_borrow_mutation.yack
expect_error array_push_moved E0402 test/reject/array_push_moved.yack
expect_error array_borrow_return E0503 test/reject/array_borrow_return.yack
expect_build_error borrow_temp_array E0500 test/reject/borrow_temp_array.yack
expect_build_error borrow_temp_map E0500 test/reject/borrow_temp_map.yack
expect_error borrow_field_affine E0508 test/reject/borrow_field_affine.yack
expect_error borrow_field_double_close E0402 test/reject/borrow_field_double_close.yack
expect_error borrow_field_use_after_close E0402 test/reject/borrow_field_use_after_close.yack
expect_error borrow_field_forgotten E0403 test/reject/borrow_field_forgotten.yack
expect_error unreachable_clause E3022 test/reject/unreachable_clause.yack




expect_error extern_user E3042 test/reject/extern_user.yack 'add `unsafe-extern = true` under [package] in'
expect_error extern_type_user E3042 test/reject/extern_type_user.yack 'add `unsafe-extern = true` under [package] in'
expect_error extern_from_bad E2002 test/reject/extern_from_bad.yack 'is not a library name'
expect_link_without hmac_like_no_crypto test/ffi_hmac_like.yack -- '-lcrypto'



mkdir -p "$TMP/extern_conflict/std/src" "$TMP/extern_conflict/app/src"
cat > "$TMP/extern_conflict/std/yack.toml" <<'EOF'
[package]
name = "std"
EOF
cat > "$TMP/extern_conflict/std/src/dup_a.yack" <<'EOF'
extern fun atoi_a (text : borrow string) : int = "atoi" from "one"
fun parse_a (text : borrow string) : int = atoi_a (text)
EOF
cat > "$TMP/extern_conflict/std/src/dup_b.yack" <<'EOF'
extern fun atoi_b (text : borrow string) : int = "atoi" from "two"
fun parse_b (text : borrow string) : int = atoi_b (text)
EOF
cat > "$TMP/extern_conflict/app/yack.toml" <<'EOF'
[package]
name = "app"
[dependencies]
yack = { path = "../std" }
EOF
cat > "$TMP/extern_conflict/app/src/main.yack" <<'EOF'
import yack/dup_a
import yack/dup_b
fun main () =
    print_int (dup_a.parse_a (borrow "1") + dup_b.parse_b (borrow "2"))
EOF
expect_error extern_from_conflict E3051 "$TMP/extern_conflict/app/src/main.yack" 'is declared from both'



if output=$(YACK_CACHE="$SHARED/ffi-cache" \
            "$YACK" build test/ffi/app/src/main.yack "$TMP/ffi_native" 2>&1) &&
   actual=$("$TMP/ffi_native" 2>&1) &&
   [ "$actual" = "43" ]; then
  pass ffi_native_c_source
else
  fail ffi_native_c_source "compile, link or run failed"
  printf '%s\n' "$output" | sed 's/^/     /'
fi

if output=$(YACK_CACHE="$SHARED/ffi-cache" \
            "$YACK" build test/ffi/app/src/main_types.yack "$TMP/ffi_types" 2>&1) &&
   actual=$("$TMP/ffi_types" 2>&1) &&
   [ "$actual" = "$(printf -- '-3e-300\n3.5\n-128\n127\n-127\n-32768\n32767\n32767\nABCDE\n1')" ]; then
  pass ffi_phase4_types
else
  fail ffi_phase4_types "compile, link or run failed"
  printf '%s\n' "$output" | sed 's/^/     /'
  printf 'actual: %s\n' "$actual" | sed 's/^/     /'
fi


if output=$("$YACK" build test/nul_argument.yack "$TMP/nul_argument" 2>&1) &&
   actual=$("$TMP/nul_argument" 2>&1) &&
   [ "$actual" = "$(printf -- 'file.open: argument contains a NUL byte\nfs.stat: argument contains a NUL byte\nnet.resolve: argument contains a NUL byte\nnet.connect: argument contains a NUL byte')" ]; then
  pass nul_argument_rejected
else
  fail nul_argument_rejected "compile, link or run failed"
  printf '%s\n' "$output" | sed 's/^/     /'
  printf 'actual: %s\n' "$actual" | sed 's/^/     /'
fi


expect_ffi_check_error extern_type_two_handles \
  test/ffi/reject_extern_type_mismatch.yack E3004
expect_ffi_check_error extern_type_vs_c_ptr \
  test/ffi/reject_extern_type_cptr.yack E3004

expect_ffi_build_error ffi_native_badkey test/ffi/app/src/main_badkey.yack E3052 \
  'unknown key `sorces`'
expect_ffi_build_error ffi_native_pkgconfig test/ffi/app/src/main_pkgconfig.yack E3053 \
  'pkg-config package `nexistepas` (required by Yack package `ffitest`) failed'


if output=$(YACK_PRINT_LINK=1 "$YACK" build --trim test/json_fast.yack \
            "$TMP/json_fast_trim" 2>&1) &&
   actual=$("$TMP/json_fast_trim" 2>&1) &&
   [ "${actual%%$'\n'*}" = "id=7" ] &&
   printf '%s\n' "$output" | grep -Fq -- '--gc-sections'; then
  pass json_fast_trim
else
  fail json_fast_trim "trim build or run failed"
  printf '%s\n' "$output" | sed 's/^/     /'
fi

mkdir -p "$TMP/extern/std/src" "$TMP/extern/app/src" "$TMP/extern/cross/src"
cat > "$TMP/extern/std/yack.toml" <<'EOF'
[package]
name = "std"
EOF
cat > "$TMP/extern/std/src/time.yack" <<'EOF'
extern fun atoi_raw (text : borrow string) : int = "atoi"
extern fun strlen_raw (text : borrow string) : int64 = "strlen"
extern fun memcmp_raw (left : borrow int8 array, right : borrow int8 array, count : int64) : int = "memcmp"

fun parse (text : borrow string) : int = atoi_raw (text)

fun length (text : borrow string) : int64 = strlen_raw (text)

fun compare_empty (left : borrow int8 array, right : borrow int8 array) : int =
    memcmp_raw (left, right, 0)
EOF
cat > "$TMP/extern/std/src/other.yack" <<'EOF'
import yack/time
fun leak () : int = time.atoi_raw (borrow "1")
EOF
cat > "$TMP/extern/std/src/rawrec.yack" <<'EOF'
extern record pair (size = 16) {
  first : int64 @ 0,
  second : int64 @ 8
}

extern record boxed (size = 24) {
  tag : int32 @ 0,
  inner : pair @ 8
}

fun first_of (buffer : borrow int8 array) : int64 =
    let val view : borrow pair = extern_view (buffer)
    in view.first
    end

fun second_of (buffer : borrow int8 array) : int64 =
    let val view : borrow pair = extern_view (buffer)
    in view.second
    end

fun inner_second (buffer : borrow int8 array) : int64 =
    let val view : borrow boxed = extern_view (buffer)
    in view.inner.second
    end
EOF
cat > "$TMP/extern/cross/yack.toml" <<'EOF'
[package]
name = "cross"
[dependencies]
yack = { path = "../std" }
EOF
cat > "$TMP/extern/cross/src/main.yack" <<'EOF'
import yack/other
fun main () = print_int (other.leak ())
EOF
expect_error extern_cross_module E3043 "$TMP/extern/cross/src/main.yack" '`time.atoi_raw` is an extern private to its module'
cat > "$TMP/extern/cross/src/main.yack" <<'EOF'
import yack/time.{atoi_raw}
fun main () = print_int (atoi_raw (borrow "1"))
EOF
expect_error extern_import E3043 "$TMP/extern/cross/src/main.yack" 'is an extern private to module `yack/time`'
mkdir -p "$TMP/extern/app/src"
cat > "$TMP/extern/app/yack.toml" <<'EOF'
[package]
name = "app"
[dependencies]
yack = { path = "../std" }
EOF
cat > "$TMP/extern/app/src/main.yack" <<'EOF'
import yack/time
fun main () =
    let val left : int8 array = array_make_uninit (1)
        val right : int8 array = array_make_uninit (1)
        val number = time.parse (borrow "42")
        val count = time.length (borrow "abc")
        val same = time.compare_empty (borrow left, borrow right)
        val _ = print_int (number)
        val _ = print_int64 (count)
    in print_int (same)
    end
EOF
expect_run extern_stdlib "$TMP/extern/app/src/main.yack" $'42\n3\n0'
cat > "$TMP/extern/app/src/main.yack" <<'EOF'
import yack/rawrec
fun main () =
    let val buffer : int8 array = array_make_uninit (24)
        val _ = array_set (buffer, 0, 1)
        val _ = array_set (buffer, 8, 2)
        val _ = array_set (buffer, 16, 3)
        val _ = print_int64 (rawrec.first_of (borrow buffer))
        val _ = print_int64 (rawrec.second_of (borrow buffer))
    in print_int64 (rawrec.inner_second (borrow buffer))
    end
EOF
expect_run extern_record_view "$TMP/extern/app/src/main.yack" $'1\n2\n3'
cat > "$TMP/extern/cross/src/main.yack" <<'EOF'
fun main () =
    let val buffer : int8 array = array_make_uninit (16)
        val view : borrow int8 array = extern_view (borrow buffer)
    in ()
    end
EOF
expect_error extern_view_user E3042 "$TMP/extern/cross/src/main.yack" 'extern record primitive'
mkdir -p "$TMP/extern/badrec/src"
cat > "$TMP/extern/std/src/badlayout.yack" <<'EOF'
extern record broken (size = 8) {
  value : int64 @ 4
}

fun use () : unit = ()
EOF
cat > "$TMP/extern/cross/src/main.yack" <<'EOF'
import yack/badlayout
fun main () = badlayout.use ()
EOF
expect_error extern_record_layout E3047 "$TMP/extern/cross/src/main.yack" 'does not fit'



mkdir -p "$TMP/extern/unsafe/src" "$TMP/extern/gateapp/src" \
         "$TMP/extern/badgate/src" "$TMP/extern/gaterec/src"
cat > "$TMP/extern/unsafe/yack.toml" <<'EOF'
[package]
name = "unsafe"
unsafe-extern = true
EOF
cat > "$TMP/extern/unsafe/src/native.yack" <<'EOF'
extern fun atoi_raw (text : &string) : int = "atoi"
extern type opaque
fun parse (text : &string) : int = atoi_raw (text)
EOF
cat > "$TMP/extern/unsafe/src/record.yack" <<'EOF'
extern record pair (size = 16) {
  first : int64 @ 0,
  second : int64 @ 8
}
fun main () : unit = ()
EOF
cat > "$TMP/extern/gateapp/yack.toml" <<'EOF'
[package]
name = "gateapp"
[dependencies]
unsafe = { path = "../unsafe" }
EOF
cat > "$TMP/extern/gateapp/src/main.yack" <<'EOF'
import unsafe/native
fun main () : unit = print_int (native.parse (borrow "7"))
EOF
cat > "$TMP/extern/gateapp/src/leak.yack" <<'EOF'
import unsafe/native
fun main () : unit = print_int (native.atoi_raw (borrow "7"))
EOF
expect_error extern_gate_record_still_stdlib E3042 \
  "$TMP/extern/unsafe/src/record.yack" 'extern record declared outside the standard library'
expect_error extern_gate_cross_module E3043 \
  "$TMP/extern/gateapp/src/leak.yack" 'is an extern private to its module'
expect_run extern_gate_user_package "$TMP/extern/gateapp/src/main.yack" "7"
cat > "$TMP/extern/badgate/yack.toml" <<'EOF'
[package]
name = "badgate"
unsafe-extern = "yes"
EOF
cat > "$TMP/extern/badgate/src/main.yack" <<'EOF'
extern fun atoi_raw (text : &string) : int = "atoi"
fun main () : unit = print_int (atoi_raw (borrow "7"))
EOF
expect_error extern_gate_bad_value E3056 \
  "$TMP/extern/badgate/src/main.yack" 'invalid `unsafe-extern` value'
cat > "$TMP/extern/cross/src/main.yack" <<'EOF'
extern fun atoi_user (text : &string) : int = "atoi"
fun main () : unit = print_int (atoi_user (borrow "7"))
EOF
expect_error extern_gate_no_gate E3042 \
  "$TMP/extern/cross/src/main.yack" 'add `unsafe-extern = true` under [package] in'





mkdir -p "$TMP/native/localmod/c" "$TMP/native/localmod/src" \
         "$TMP/native/mainfile/c" "$TMP/native/mainfile/src" \
         "$TMP/native/alias/lib/src" "$TMP/native/alias/app/src"
cat > "$TMP/native/localmod/c/local.c" <<'EOF'
int local_module_value (void) { return 4242; }
EOF
cat > "$TMP/native/localmod/yack.toml" <<'EOF'
[package]
name = "localmod"
version = "0.1.0"
unsafe-extern = true

[native.localc]
sources = ["c/local.c"]
EOF
cat > "$TMP/native/localmod/src/cbind.yack" <<'EOF'
extern fun local_module_value_raw () : int = "local_module_value" from "localc"

fun value () : int = local_module_value_raw ()
EOF
cat > "$TMP/native/localmod/src/main.yack" <<'EOF'
import cbind

fun main () : unit = print_int (cbind.value ())
EOF
expect_run ffi_entry_local_module "$TMP/native/localmod/src/main.yack" "4242"

cat > "$TMP/native/mainfile/c/local.c" <<'EOF'
int main_file_value (void) { return 4242; }
EOF
cat > "$TMP/native/mainfile/yack.toml" <<'EOF'
[package]
name = "mainfile"
version = "0.1.0"
unsafe-extern = true

[native.localc]
sources = ["c/local.c"]
EOF
cat > "$TMP/native/mainfile/src/main.yack" <<'EOF'
extern fun main_file_value_raw () : int = "main_file_value" from "localc"

fun main () : unit = print_int (main_file_value_raw ())
EOF
expect_run ffi_entry_main_file "$TMP/native/mainfile/src/main.yack" "4242"



cat > "$TMP/native/alias/lib/x.c" <<'EOF'
int alias_value (void) { return 4242; }
EOF
cat > "$TMP/native/alias/lib/yack.toml" <<'EOF'
[package]
name = "clib"
version = "0.1.0"
unsafe-extern = true

[native.x]
sources = ["x.c"]
EOF
cat > "$TMP/native/alias/lib/src/ext.yack" <<'EOF'
extern fun alias_value_raw () : int = "alias_value" from "x"

fun value () : int = alias_value_raw ()
EOF
cat > "$TMP/native/alias/app/yack.toml" <<'EOF'
[package]
name = "aliasapp"
version = "0.1.0"

[dependencies]
cb = { path = "../lib" }
EOF
cat > "$TMP/native/alias/app/src/main.yack" <<'EOF'
import cb/ext

fun main () : unit = print_int (ext.value ())
EOF
expect_run ffi_dependency_alias "$TMP/native/alias/app/src/main.yack" "4242"

expect_run time_module examples/time.yack $'1970-01-01T00:00:00.000Z\n2023-11-14T22:13:20.000Z\n1\n1'
expect_run time_precision test/time_precision.yack "ok"
expect_run time_http_date test/time_http_date.yack $'ok\nok\nok'
expect_run time_negative_year test/time_negative_year.yack "-0001-01-01T00:00:00.000Z"
expect_run random_module examples/random.yack $'1\n1\n1'
expect_run random_bytes test/random_bytes.yack "1000"
expect_run fs_module examples/fs.yack $'1\n1\n1\n1\n1\n1\n1\n1'
expect_run fs_mkdir_file test/fs_mkdir_file.yack "ok"
expect_run file_module examples/file.yack $'5\nhello'
expect_run file_write_all test/file_write_all.yack "30"
expect_run file_seek test/file_seek.yack "worldworldworld"
if "$YACK" build test/file_write_all_big.yack "$TMP/file_write_all_big" >/dev/null 2>&1; then
  big_write=$(head -c 200000 /dev/zero | tr '\0' b | "$TMP/file_write_all_big" 2>&1)
  if [ "$big_write" = $'200000\n1' ]; then
    pass file_write_all_big
  else
    fail file_write_all_big "unexpected output" "got [$big_write]"
  fi
else
  fail file_write_all_big "compile failed"
fi

if "$YACK" build test/io_eprint_append.yack "$TMP/io_eprint_append" >/dev/null 2>&1; then
  echo "before" > "$TMP/io_eprint_append.err"
  "$TMP/io_eprint_append" 2>> "$TMP/io_eprint_append.err" >/dev/null
  eprint_got=$(cat "$TMP/io_eprint_append.err")
  eprint_want=$(printf 'before\nfirst\nsecond line\nthird')
  if [ "$eprint_got" = "$eprint_want" ]; then
    pass io_eprint_append
  else
    fail io_eprint_append "stderr lines lost" "got [$eprint_got]"
  fi
  "$TMP/io_eprint_append" 2> "$TMP/io_eprint_trunc.err" >/dev/null
  eprint_got=$(cat "$TMP/io_eprint_trunc.err")
  if [ "$eprint_got" = "$(printf 'first\nsecond line\nthird')" ]; then
    pass io_eprint_redirect
  else
    fail io_eprint_redirect "stderr lines lost" "got [$eprint_got]"
  fi
else
  fail io_eprint_append "compile failed"
fi

if "$YACK" build test/file_stdio.yack "$TMP/file_stdio" >/dev/null 2>&1; then
  stdio=$(printf 'stdio-ok' | "$TMP/file_stdio" 2>&1)
  if [ "$stdio" = "stdio-ok" ]; then
    pass file_stdio
  else
    fail file_stdio "unexpected output" "got [$stdio]"
  fi
else
  fail file_stdio "compile failed"
fi
expect_error file_forgot_close E0403 test/reject/file_forgot_close.yack

expect_run json_combinators examples/json_combinators.yack "4"
expect_run json_decode examples/json_decode.yack "8"
json_to_string_expected=$'{"a":1,"b":[2,3,{"c":null}],"d":"x"}\n{}\n[]\n{"only":42}\n[{"a":1},{"b":2}]\n{"s":"a\\\"b\\\\c\\n\\t\\b\\f\\r"}'
expect_run json_to_string test/json_to_string.yack "$json_to_string_expected"
json_fields_expected=$'fields 36 3 true\nmissing field `age`\nuser: missing field `age`\nuser.zip: expected string, found null\nitems[1]: expected int, found string\nitems[0].name: expected string, found number\noptions 0 0 7\nempty 0\nfloats 3\nn: expected int, found number `4000000000`\n{"xs":[1,2],"n":null,"big":1234567890123,"f":1.5}'
expect_run json_fields test/json_fields.yack "$json_fields_expected"
json_fast_expected=$'id=7\nname=ada\n1\n4\ntag=x\ntag=y\nkey=id\nnumber\nkey=name\nstring\nkey=active\nbool\nkey=tags\narray\nuser: id: missing\nuser: id: expected int\nid=7\nname=ada\n0\n4\ntag: not a string\nkey=id\nnumber\nkey=name\nstring\nkey=active\nbool\nkey=tags\narray\nid=7\nname=ada\n0\n4\nkey=id\nnumber\nkey=name\nstring\nkey=active\nbool\nkey=tags\narray\nuser: id: missing\nerror: unexpected end of data at byte 6\nuser: id: missing\nint: out of range\nint64=4000000000\n1.500000\nnumber=1000.0\nobject\nint=7\nint64=7\nreal: missing\nnumber=-0.25\nobject\n1\n2\njson: length exceeds buffer\njson: empty input'
expect_run json_fast test/json_fast.yack "$json_fast_expected"
expect_abort json_fast_owner test/reject_run/json_fast_owner.yack "node used after close or with another document"



expect_run crypto_vectors test/crypto_vectors.yack "ok 20/20"
expect_fmt crypto_vectors-fmt test/crypto_vectors.yack
expect_run_stack crypto_vectors_stack test/crypto_vectors.yack "ok 20/20"
if bash test/crypto_openssl.sh "$YACK" >"$TMP/crypto_openssl.log" 2>&1; then
  pass crypto_openssl_parity
else
  fail crypto_openssl_parity "$(tail -n 3 "$TMP/crypto_openssl.log")"
fi



if bash test/profile.sh "$YACK" >"$TMP/profile.log" 2>&1; then
  pass profile
else
  fail profile "$(tail -n 3 "$TMP/profile.log")"
fi
float_repr_expected=$'0.30000000000000004\n0.1\n4\n1e-10\n1.7976931348623157e+308\n2.2250738585072014e-308\n4.94065645841247e-324\n123456789.12345679\n0.1\n0.1\nnone\nnone\nnone\nnone\nnone\nnone\n0\nnull\nnull\nnull\n1'
expect_run float_repr test/float_repr.yack "$float_repr_expected"



json_big="$SHARED/json_big.json"
python3 - "$json_big" <<'PY'
import json
import sys

items = [
    {"id": i, "name": "user%d" % i, "active": i % 2 == 0,
     "score": i * 1.5, "tags": ["alpha", "beta"]}
    for i in range(80000)
]
with open(sys.argv[1], "w") as handle:
    json.dump({"items": items}, handle, separators=(",", ":"))
PY
if "$YACK" build test/json_roundtrip.yack "$TMP/json_roundtrip" >"$TMP/json_roundtrip.build" 2>&1; then
  json_big_size=$(wc -c < "$json_big")
  json_roundtrip_output=$("$TMP/json_roundtrip" "$json_big" 2>&1)
  if [ "$json_roundtrip_output" = "ok" ] && [ "$json_big_size" -gt 2000000 ]; then
    pass json_roundtrip
  else
    fail json_roundtrip "unexpected output" "size=$json_big_size" "got [$json_roundtrip_output]"
  fi
else
  fail json_roundtrip "compile failed"
  sed 's/^/     /' "$TMP/json_roundtrip.build" | head -20
fi
expect_run codegen_int examples/codegen_int.yack "42"
expect_run codegen_add examples/codegen_add.yack $'42\n4.000000'
expect_run codegen_if examples/codegen_if.yack "5"
expect_run codegen_id examples/codegen_id.yack $'42\n1'
expect_run codegen_tuple examples/tuple.yack "42"
expect_run codegen_record examples/record_user.yack "42"
expect_run codegen_record_pattern examples/record_pattern.yack "42"
expect_run codegen_datatype_option examples/datatype_option.yack "42"
expect_run codegen_datatype_list examples/datatype_list.yack "42"
expect_run codegen_generic_list examples/generic_list.yack "2"
expect_run codegen_nested_tuple examples/nested_tuple.yack "2"
expect_run codegen_float_mixed examples/float_mixed.yack "3.500000"
expect_run codegen_stack_local examples/stack_local.yack "42"
expect_run codegen_generic_recursive examples/generic_recursive_list.yack "3"
expect_run codegen_bytes examples/bytes.yack "hello"
expect_run codegen_bytes_recv test/bytes_recv.yack "buffer out of bounds"
expect_run codegen_bytes_send test/bytes_send.yack "buffer out of bounds"
expect_run codegen_buffer examples/buffer.yack "hello"
expect_run codegen_borrow_field test/borrow_field.yack "42"
expect_run codegen_tail_rec test/tail_rec.yack "1000000"
expect_run codegen_tail_auto_rec test/tail_auto_rec.yack "1000000"
expect_run codegen_tail_aggregate test/tail_aggregate.yack "10"
expect_run codegen_borrow_return_tuple_ok test/borrow_return_tuple_ok.yack ""
expect_run codegen_callback_convention_lambda_ok test/callback_convention_lambda_ok.yack ""
expect_run codegen_netapp examples/netapp/src/main.yack $'1\nhello'
expect_run codegen_httpapp examples/httpapp/src/main.yack "GET /hello HTTP/1.1"
expect_build_error array_copy_datatype E0702 test/reject/array_copy_datatype.yack
expect_build_error array_uninit_string E3040 test/reject/array_uninit_string.yack
expect_check webapp examples/webapp/src/main.yack
expect_check webapp_smoke examples/webapp/src/smoke.yack
expect_run_stack webapp_body_twice examples/webapp/src/request_body_twice.yack '{"items":[1,2,3]}|{"items":[1,2,3]}'
expect_run if_branch_drop test/asan/if_branch_drop.yack ""
expect_run codegen_generic_option_types examples/generic_option_types.yack $'42\n1'
expect_run codegen_record_return examples/record_return.yack "81"
expect_run codegen_tuple_return examples/tuple_return.yack "81"
expect_run codegen_case_literals examples/case_literals.yack $'33\n0'
expect_run codegen_pattern_string examples/pattern_string.yack "hello alice|typo world|api users|exact hello|empty|other"
expect_run codegen_pattern_list_cons examples/pattern_list_cons.yack "three 6 rest 2|two 30|one 7|none"
expect_run codegen_pattern_bytes examples/pattern_bytes.yack "get 6|post 6|bare get 0|numeric put 2|empty|other"
expect_run codegen_case_guard examples/case_guard.yack "100"
expect_run linear_ok test/linear/linear_ok.yack "8"



expect_ir_line instantiation_annotated_array test/instantiation/literal_annotated_array.yack main 'array_make__int64'
expect_ir_line instantiation_annotated_id test/instantiation/literal_annotated_id.yack main 'yack_id__int64'
expect_ir_line instantiation_annotated_int8 test/instantiation/literal_annotated_int8.yack main 'array_make__int8'

expect_llvm_absent instantiation_annotated_array_llvm test/instantiation/literal_annotated_array.yack 'call [a-z0-9]+ @yack__yack_array_make__int32\(i64'
expect_run instantiation_annotated_id_run test/instantiation/literal_annotated_id.yack "7000000000"

expect_ir_line instantiation_pair_ok test/instantiation/literal_pair_ok.yack main 'pair__int64'
expect_ir_line instantiation_function_value_ok test/instantiation/literal_function_value_ok.yack main 'array_make__int64'

expect_ir_line instantiation_default_int32 test/instantiation/literal_default_int32.yack main 'array_make__int32'
expect_ssa ssa_passthrough test/ssa/passthrough.yack
for arena_file in test/arena_report/*.yack; do
  arena_name=$(basename "$arena_file" .yack)
  expect_arena "arena_report_${arena_name}_heap" "$arena_file" heap
  expect_arena "arena_report_${arena_name}_stack" "$arena_file" stack
done
expect_ssa ssa_branches test/ssa/branches.yack
expect_ssa ssa_types test/ssa/types.yack
expect_ssa_roundtrip ssa_roundtrip_passthrough test/ssa/passthrough.yack
expect_ssa_roundtrip ssa_roundtrip_branches test/ssa/branches.yack
expect_ssa_roundtrip ssa_roundtrip_types test/ssa/types.yack
expect_ssa_roundtrip ssa_roundtrip_borrowed_lambda test/callback_borrowed_unused.yack
expect_ssa_loans ssa_loans test/ssa/loans.yack test/ssa/loans.ssa
expect_run ssa_loans_run test/ssa/loans.yack "10"


for reject_file in test/ssa/reject/*.ssa; do
  case $reject_file in
    *.ok.ssa) ;;
    *) expect_ssa_reject "$reject_file" ;;
  esac
done

"$YACK" ssa-check test/ssa/reject/copy_sibling.ok.ssa > "$TMP/copy_sibling.ok" 2>&1 \
  && pass ssa_reject_copy_sibling \
  || { fail ssa_reject_copy_sibling "control was rejected"; sed 's/^/     /' "$TMP/copy_sibling.ok"; }

expect_run ssa_trap_partial_join test/ssa/trap/partial_join.yack $'3\n1'
expect_run_stack ssa_trap_partial_join_stack test/ssa/trap/partial_join.yack $'3\n1'
expect_error ssa_trap_field_order E0402 test/ssa/trap/field_order.yack
expect_run ssa_trap_map_temp_key test/ssa/trap/map_temp_key.yack "15"
expect_run ssa_trap_borrowed_alias_view test/ssa/trap/borrowed_alias_view.yack $'7\n7'
expect_run_stack ssa_trap_borrowed_alias_view_stack test/ssa/trap/borrowed_alias_view.yack $'7\n7'
expect_run ssa_trap_linear_field_move test/ssa/trap/linear_field_move.yack "7"
expect_run_stack ssa_trap_linear_field_move_stack test/ssa/trap/linear_field_move.yack "7"
expect_run ssa_opt_concat_heap test/ssa/opt/concat_chain.yack $'a-xy\n;\nb!?\n;\nc123\n;\n[d]\n;\nbefore;\ngef\n;\nhbT\nF\n;\n7\n;\nr...'
expect_run_stack ssa_opt_concat_stack test/ssa/opt/concat_chain.yack $'a-xy\n;\nb!?\n;\nc123\n;\n[d]\n;\nbefore;\ngef\n;\nhbT\nF\n;\n7\n;\nr...'
APPEND_OUT=$(printf 'sxyxyxyxyxy\n3\nqqq<\nlit:mm\n81\nuuvv\n%s|' "$(printf 'z%.0s' $(seq 300))")
expect_run ssa_opt_append_heap test/ssa/opt/append_last_use.yack "$APPEND_OUT"
expect_run_stack ssa_opt_append_stack test/ssa/opt/append_last_use.yack "$APPEND_OUT"

expect_ir_line ssa_opt_chain_fused test/ssa/opt/concat_chain.yack chain 'let val c : string = \(\(\(s \^ "-"\) \^ "x"\) \^ "y"\) in c end'
expect_ir_line ssa_opt_shadow_fused test/ssa/opt/concat_chain.yack shadow '\(\(\(s \^ "1"\) \^ "2"\) \^ "3"\)'
expect_ir_line ssa_opt_arena_fused test/ssa/opt/concat_chain.yack boxed '\(\(s \^ "abc"\) \^ "def"\)'

expect_ir_line ssa_opt_twice_kept test/ssa/opt/concat_chain.yack twice 'val a : string = \(s \^ "!"\)'
expect_ir_line ssa_opt_tail_kept test/ssa/opt/concat_chain.yack tail_use 'val a : string = \(s \^ "\]"\) in \("\[" \^ a\)'
expect_ir_line ssa_opt_effect_kept test/ssa/opt/concat_chain.yack effect 'val a : string = \(s \^ "e"\) in case print_string'
expect_ir_line ssa_opt_branch_kept test/ssa/opt/concat_chain.yack branch 'val a : string = \(s \^ "b"\) in if k'

CONCAT_COPY_OUT=$'hellolit\n;\nhelloa\n;\nheadhellotail\n;\nhello!\n;\nhello!\n;\nhellolit>\n;\nssx\n;\nmxm\n;\nllx'
expect_run ssa_opt_concat_copy_heap test/ssa/opt/concat_copy.yack "$CONCAT_COPY_OUT"
expect_run_stack ssa_opt_concat_copy_stack test/ssa/opt/concat_copy.yack "$CONCAT_COPY_OUT"
expect_no_leak ssa_opt_concat_copy_leak test/ssa/opt/concat_copy.yack


expect_debug_alloc_count ssa_opt_concat_copy_allocs test/ssa/opt/concat_copy.yack "$CONCAT_COPY_OUT" 14
expect_ir_line ssa_opt_concat_copy_lit test/ssa/opt/concat_copy.yack lit '\(x \^ "lit"\)'
expect_ir_line ssa_opt_concat_copy_mid test/ssa/opt/concat_copy.yack mid '\(\("head" \^ x\) \^ "tail"\)'
expect_ir_line ssa_opt_concat_copy_bound test/ssa/opt/concat_copy.yack bound '\(x \^ "!"\)'
expect_ir_line ssa_opt_concat_copy_owned test/ssa/opt/concat_copy.yack owned '\(&x \^ "!"\)'
expect_ir_line ssa_opt_concat_copy_forwarded test/ssa/opt/concat_copy.yack forwarded '\(x \^ ">"\)'


expect_ir_line ssa_opt_concat_copy_kept test/ssa/opt/concat_copy.yack kept 'val c : string = string_copy\(x\)'
expect_ir_line ssa_opt_concat_copy_sibling test/ssa/opt/concat_copy.yack sibling 'string_copy\(&s\) \^ s'
expect_ir_line ssa_opt_concat_copy_moved test/ssa/opt/concat_copy.yack moved 'val c : string = string_copy\(&s\)'
expect_ir_line ssa_opt_concat_copy_localborrow test/ssa/opt/concat_copy.yack localborrow 'string_copy\(b\) \^ s'
expect_llvm_function_absent ssa_opt_concat_copy_lit_llvm test/ssa/opt/concat_copy.yack yack_lit 'str\.copy\.size'
expect_llvm_function_absent ssa_opt_concat_copy_mid_llvm test/ssa/opt/concat_copy.yack yack_mid 'str\.copy\.size'
expect_llvm_function_absent ssa_opt_concat_copy_bound_llvm test/ssa/opt/concat_copy.yack yack_bound 'str\.copy\.size'
expect_llvm_function_absent ssa_opt_concat_copy_owned_llvm test/ssa/opt/concat_copy.yack yack_owned 'str\.copy\.size'
expect_llvm_function_absent ssa_opt_concat_copy_forwarded_llvm test/ssa/opt/concat_copy.yack yack_forwarded 'str\.copy\.size'

SLICE_VIEW_OUT=$'2\n-1\n1\n103\n2\n2\nhe\n1\n2\n7\n7\nel\nel'
expect_run ssa_opt_slice_view_heap test/ssa/opt/slice_view.yack "$SLICE_VIEW_OUT"
expect_run_stack ssa_opt_slice_view_stack test/ssa/opt/slice_view.yack "$SLICE_VIEW_OUT"
expect_no_leak ssa_opt_slice_view_leak test/ssa/opt/slice_view.yack


expect_debug_alloc_count ssa_opt_slice_view_allocs test/ssa/opt/slice_view.yack "$SLICE_VIEW_OUT" 15

expect_ir_line ssa_opt_slice_view_length test/ssa/opt/slice_view.yack by_length 'val t : &string = string_slice_view\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_int test/ssa/opt/slice_view.yack as_int 'val t : &string = string_slice_view\(s, 0!, 3!\)'
expect_ir_line ssa_opt_slice_view_compare test/ssa/opt/slice_view.yack compared 'val t : &string = string_slice_view\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_twice test/ssa/opt/slice_view.yack twice 'val t : &string = string_slice_view\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_forwarded test/ssa/opt/slice_view.yack forwarded 'val t : &string = string_slice_view\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_owned test/ssa/opt/slice_view.yack owned_source 'val t : &string = string_slice_view\(&s, 0!, 2!\)'

expect_ir_line ssa_opt_slice_view_returned test/ssa/opt/slice_view.yack returned 'string_slice\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_stored test/ssa/opt/slice_view.yack stored 'string_slice\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_consumed test/ssa/opt/slice_view.yack consumed 'val t : string = string_slice\(s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_moved test/ssa/opt/slice_view.yack moved_source 'val t : string = string_slice\(&s, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_local_borrow test/ssa/opt/slice_view.yack local_borrow 'val t : string = string_slice\(b, 0!, 2!\)'
expect_ir_line ssa_opt_slice_view_resliced test/ssa/opt/slice_view.yack resliced 'val copy : string = string_slice\(&line, 0!, 4!\)'
expect_ir_line ssa_opt_slice_view_wrapper test/ssa/opt/slice_view.yack through_wrapper 'val t : string = string_slice\(s, 0!, 4!\)'

expect_llvm_function_absent ssa_opt_slice_view_length_llvm test/ssa/opt/slice_view.yack yack_by_length 'str\.slice\.copy'
expect_llvm_function_absent ssa_opt_slice_view_int_llvm test/ssa/opt/slice_view.yack yack_as_int 'str\.slice\.copy'
expect_llvm_function_absent ssa_opt_slice_view_compare_llvm test/ssa/opt/slice_view.yack yack_compared 'str\.slice\.copy'
expect_llvm_function_absent ssa_opt_slice_view_twice_llvm test/ssa/opt/slice_view.yack yack_twice 'str\.slice\.copy'
expect_llvm_function_absent ssa_opt_slice_view_forwarded_llvm test/ssa/opt/slice_view.yack yack_forwarded 'str\.slice\.copy'
expect_llvm_function_absent ssa_opt_slice_view_owned_llvm test/ssa/opt/slice_view.yack yack_owned_source 'str\.slice\.copy'
expect_run codegen_let_destructure examples/let_destructure.yack "42"
expect_run codegen_pipe examples/pipe.yack "16"
expect_run codegen_if_aggregate examples/if_aggregate.yack "42"
expect_run codegen_data_in_record examples/data_in_record.yack "42"
expect_run codegen_case_option_return examples/case_option_return.yack "42"
expect_run codegen_clause_reorder test/clause_reorder.yack "49"
expect_run codegen_case_data_field examples/case_data_field.yack "42"
expect_run codegen_datatype_common_field examples/datatype_common_field.yack $'yack\nocaml\nalpaca'
expect_run codegen_data_wildcard examples/data_wildcard.yack ""
expect_run codegen_data_record_wildcard examples/data_record_wildcard.yack ""
expect_run codegen_int64_arithmetic examples/int64_arithmetic.yack ""
expect_run codegen_empty_record examples/empty_record.yack ""
expect_run codegen_generic_id_data examples/generic_id_data.yack "42"
expect_run codegen_if_data examples/if_data.yack "42"
expect_run codegen_record_data_return examples/record_data_return.yack "42"
expect_run codegen_generic_pair_fns examples/generic_pair_fns.yack "40"
expect_run codegen_unit_param examples/unit_param.yack ""
expect_run codegen_shadow examples/shadow.yack "42"
expect_run codegen_drop_data examples/drop_data.yack ""
expect_run codegen_many_constructors examples/many_constructors.yack "42"
expect_run codegen_record_field_order examples/record_field_order.yack "42"
expect_run codegen_record_field_move examples/record_field_move.yack "abcd"
expect_run codegen_nested_result examples/nested_result.yack "42"
expect_run codegen_http_header examples/http_header.yack "Content-Type -> text/html; charset=utf-8"
expect_run codegen_http_request examples/http_request.yack "Content-Type -> text/html; charset=utf-8"
expect_run codegen_module_main examples/module_main.yack "42"
expect_run codegen_module_import examples/module_import.yack "42"
expect_run codegen_module_qualified examples/module_qualified.yack "6"
expect_run codegen_module_selective examples/module_selective.yack "16"
expect_run codegen_module_alias examples/module_alias.yack "42"
expect_run codegen_module_import_prelude examples/module_import_prelude.yack "42"
expect_run codegen_module_quad examples/module_quad.yack "20"
expect_run codegen_module_quad_selective examples/module_quad_selective.yack "20"
expect_run codegen_module_rename examples/module_rename.yack "42"
expect_run codegen_module_type_alias examples/module_type_alias.yack "16"
expect_run codegen_module_alias_selective examples/module_alias_selective.yack "42"
expect_run codegen_module_discard_qualifier examples/module_discard_qualifier.yack "20"
expect_run package_layout examples/pkg/src/main.yack "42"
expect_run package_dependency examples/pkgdep/app/src/main.yack "49"


expect_run implicit_stdlib test/implicit_stdlib.yack "ok"
expect_run stdlib_string_index_of test/string_index_of.yack "2 5 -1 -1"
expect_run stdlib_string_repeat_join test/string_repeat_join.yack $'[][][ab][]\n[][x][ab][a,b,c]\n[prexyxy] [pre,a,b] [a,b]'


expect_run_under_vmem stdlib_string_arena_linear test/string_arena_linear.yack 200000 $'4000000\n1099999\nok'
expect_no_leak alloc_string_repeat_join test/alloc/string_repeat_join.yack



if (cd examples/stdlib/src && "$YACK_ABS" check main.yack >/dev/null 2>&1); then
  pass check_bare_name_package
else
  fail check_bare_name_package "yack.toml not found from the source directory"
fi
if (cd examples/pkgdep/app/src && "$YACK_ABS" check main.yack >/dev/null 2>&1); then
  pass check_bare_name_dependency
else
  fail check_bare_name_dependency "dependency not found from the source directory"
fi
if (cd test && "$YACK_ABS" check implicit_stdlib.yack >/dev/null 2>&1); then
  pass check_bare_name_implicit_stdlib
else
  fail check_bare_name_implicit_stdlib "implicit stdlib not found from the file directory"
fi
expect_run codegen_io_roundtrip examples/io_roundtrip.yack "hello from io"
expect_run codegen_io_error examples/io_error.yack "cannot read file"
expect_run codegen_array examples/array.yack "44"
expect_run codegen_array_uninit examples/array_uninit.yack "44"
expect_run codegen_array_bounds examples/array_bounds.yack "13"
expect_run unchecked_in_bounds test/unchecked_in_bounds.yack "109"
expect_run_stack unchecked_in_bounds_stack test/unchecked_in_bounds.yack "109"
expect_no_leak unchecked_in_bounds_leak test/unchecked_in_bounds.yack
expect_abort trap_unchecked_get_oob test/reject_run/unchecked_get_oob.yack "index 10 out of bounds (length 3)"
expect_abort trap_unchecked_get_negative test/reject_run/unchecked_get_negative.yack "index -1 out of bounds (length 3)"
expect_abort trap_unchecked_set_oob test/reject_run/unchecked_set_oob.yack "index 3 out of bounds (length 3)"
expect_abort trap_unchecked_push_full test/reject_run/unchecked_push_full.yack "out of bounds"
expect_abort trap_char_at_unchecked_oob test/reject_run/char_at_unchecked_oob.yack "index 5 out of bounds (length 3)"
expect_abort trap_array_get_oob test/reject_run/array_get_oob.yack "index 3 out of bounds (length 3)"
expect_abort trap_array_set_oob test/reject_run/array_set_oob.yack "index -1 out of bounds (length 1)"
expect_abort trap_array_take_oob test/reject_run/array_take_oob.yack "index 1 out of bounds (length 1)"
expect_abort trap_array_put_oob test/reject_run/array_put_oob.yack "index 1 out of bounds (length 1)"
expect_abort trap_array_get_borrow_oob test/reject_run/array_get_borrow_oob.yack "index 2 out of bounds (length 1)"
expect_abort trap_array_take_twice test/reject_run/array_take_twice.yack "array element 0 was already taken"
expect_abort trap_array_take_twice_record test/reject_run/array_take_twice_record.yack "array element 0 was already taken"
expect_run yack_array test/yack_array.yack $'3\n4\n19\n9\n3\n2\n0'
expect_run_stack yack_array_stack test/yack_array.yack $'3\n4\n19\n9\n3\n2\n0'
expect_no_leak alloc_yack_array_set test/alloc/yack_array_set.yack
expect_no_leak stdlib_ffi_time_random test/alloc/stdlib_ffi_time_random.yack
expect_no_leak stdlib_ffi_fs test/alloc/stdlib_ffi_fs.yack
expect_no_leak alloc_json_fast test/alloc/json_fast_leak.yack
expect_no_leak alloc_crypto test/alloc/crypto_leak.yack
expect_no_leak stdlib_ffi_file test/alloc/stdlib_ffi_file.yack
expect_no_leak stdlib_ffi_net test/net/leak.yack
expect_no_leak net_poller_alloc test/net/poller_alloc.yack
expect_run net_poller_alloc_fd test/net/poller_alloc.yack "0"
expect_run net_poller test/net/poller.yack $'1\n0'
expect_run net_primitives test/net/primitives.yack "ok ok ok 0"
expect_run net_writev test/net/writev.yack "helloworld"
expect_run net_poller_errors test/net/poller_errors.yack "ok"
expect_run net_poller_unwatch test/net/poller_unwatch.yack "ok"
expect_error net_poller_forgot_close E0403 test/net/reject/net_poller_forgot_close.yack
expect_error net_poller_use_after_close E0402 test/net/reject/net_poller_use_after_close.yack
expect_check codegen_httpserver examples/httpserver/src/main.yack
expect_no_leak stdlib_ffi_process test/alloc/stdlib_ffi_process.yack
expect_no_leak alloc_sqlite test/alloc/sqlite_leak.yack
expect_run alloc_sqlite_fd_delta test/alloc/sqlite_leak.yack $'0\n0'
expect_run stdlib_ffi_fs_fd test/alloc/stdlib_ffi_fs.yack $'2\n0'
expect_run stdlib_ffi_file_fd test/alloc/stdlib_ffi_file.yack "0"
expect_run stdlib_ffi_net_fd test/net/leak.yack "0"
expect_run net_resolve test/net/resolve.yack "ok"
expect_no_leak http_chunk_advance test/net/http_chunk_advance.yack
expect_run http_chunk_advance_body test/net/http_chunk_advance.yack $'11:hello world\n400'
expect_run net_timeout test/net/timeout.yack "ok"
expect_run stdlib_ffi_process_fd test/alloc/stdlib_ffi_process.yack $'0\n0'
expect_run process test/process.yack $'ok streams\nok quoting\nok empty\nok missing\nok signal\nok stdin_text\nok stdin_fd\nok big_stdout\nok nul_argument\nok output_fds'
expect_run process_fds test/process_fds.yack $'child-stdout\nmerged-stderr\nchild-out2\nchild-stderr'
expect_run process_high_fd test/process_high_fd.yack $'1\n1'



if "$YACK" build test/process_long_arg.yack "$TMP/process_long_arg" >/dev/null 2>&1; then
  long_output=$(head -c 400000 /dev/zero | tr '\0' a | "$TMP/process_long_arg" 2>&1)
  if [ "$long_output" = $'400002\nok\n0\nok' ]; then
    pass process_long_arg
  else
    fail process_long_arg "unexpected output" "got [$long_output]"
  fi
else
  fail process_long_arg "compile failed"
fi

process_tmpdir="$TMP/process tmp';touch $TMP/process-pwned;'"
mkdir -p "$process_tmpdir"
if ! "$YACK" build test/process_tmpdir.yack "$TMP/process_tmpdir" >/dev/null 2>&1; then
  fail process_tmpdir_quoting "compile failed"
elif ! tmpdir_output=$(TMPDIR="$process_tmpdir" "$TMP/process_tmpdir" 2>&1); then
  fail process_tmpdir_quoting "program failed"
elif [ "$tmpdir_output" != "0" ]; then
  fail process_tmpdir_quoting "unexpected output" "got [$tmpdir_output]"
elif [ -e "$TMP/process-pwned" ]; then
  fail process_tmpdir_quoting "TMPDIR executed shell code"
elif [ -n "$(ls -A "$process_tmpdir")" ]; then
  fail process_tmpdir_quoting "temporary files left"
else
  pass process_tmpdir_quoting
fi
expect_run process_example examples/process.yack $'3\n4\n4'
expect_no_leak alloc_yack_array_new test/alloc/yack_array_new.yack
expect_no_leak alloc_yack_array_make_get test/alloc/yack_array_make_get.yack
expect_run_stack alloc_yack_array_make_get_stack test/alloc/yack_array_make_get.yack "16"
expect_no_leak array_free_linear test/alloc/array_free_linear.yack
expect_run array_free_linear_out test/alloc/array_free_linear.yack "ok"
expect_run_stack array_free_linear_stack test/alloc/array_free_linear.yack "ok"
expect_run_stack alloc_yack_array_new_stack test/alloc/yack_array_new.yack "0"
expect_no_leak alloc_yack_array_get test/alloc/yack_array_get.yack
expect_run_stack alloc_yack_array_get_stack test/alloc/yack_array_get.yack "9"
expect_no_leak alloc_yack_array_datatype test/alloc/yack_array_datatype.yack
expect_run_stack alloc_yack_array_datatype_stack test/alloc/yack_array_datatype.yack "6"



expect_run cell_free_list_wrap test/cell_free_list_wrap.yack 1799434
expect_no_leak alloc_cell_free_list_small test/alloc/cell_free_list_small.yack


expect_alloc_bytes alloc_yack_bytes_copy_size test/alloc/yack_bytes_copy.yack 1000000




expect_alloc_count reuse_list_reverse test/reuse/list_reverse.yack 20000 20000 30000
expect_alloc_count reuse_list_map_same test/reuse/list_map_same.yack 20000 20000 40000
expect_alloc_count reuse_list_append test/reuse/list_append.yack 20000 20000 40000
expect_alloc_count reuse_list_filter test/reuse/list_filter.yack 15000 20000 30000




expect_alloc_count reuse_list_map_other test/reuse/list_map_other.yack 20000 40000 50000
expect_alloc_count reuse_tree_insert test/reuse/tree_insert.yack 1000 1000 11451
expect_alloc_count reuse_shape_scale test/reuse/shape_scale.yack 20000 26667 63334
expect_alloc_count reuse_option_map test/reuse/option_map.yack 50025000 10000 20000
expect_alloc_count reuse_record_rebuild test/reuse/record_rebuild.yack 10000 0 0
expect_alloc_count reuse_layout_same test/reuse/layout_same.yack 7 1 200001
expect_alloc_count reuse_layout_other test/reuse/layout_other.yack 20000 40000 50000



expect_alloc_count reuse_cross_type_sizes \
  test/reuse/reuse_cross_type_sizes.yack 150045000 20000 20000
expect_no_leak reuse_cross_type_sizes_alloc test/reuse/reuse_cross_type_sizes.yack
expect_no_leak_debug reuse_cross_type_sizes_debug \
  test/reuse/reuse_cross_type_sizes.yack 150045000



expect_alloc_count reuse_cross_type_same_size \
  test/reuse/reuse_cross_type_same_size.yack 50015000 10000 20000
expect_no_leak reuse_cross_type_same_size_alloc \
  test/reuse/reuse_cross_type_same_size.yack
expect_no_leak_debug reuse_cross_type_same_size_debug \
  test/reuse/reuse_cross_type_same_size.yack 50015000



expect_alloc_count reuse_cross_type_candidate_order \
  test/reuse/cross_type_candidate_order.yack 200150000 20000 30000
expect_no_leak reuse_cross_type_candidate_order_alloc \
  test/reuse/cross_type_candidate_order.yack




expect_alloc_count reuse_json_array_decode \
  test/reuse/json_array_decode.yack 528 68 134
expect_no_leak reuse_json_array_decode_alloc test/reuse/json_array_decode.yack
expect_no_leak_debug reuse_json_array_decode_debug \
  test/reuse/json_array_decode.yack 528
expect_no_leak reuse_field_move test/reuse/field_move.yack
expect_no_leak reuse_branch_release test/reuse/branch_release.yack
expect_no_leak reuse_nested_swap test/reuse/nested_swap.yack
expect_no_leak reuse_arena_map test/reuse/arena_map.yack


expect_debug_trace_reuse reuse_debug_trace test/reuse/list_reverse.yack 20000

expect_alloc_sources alloc_sources test/alloc/alloc_sources.yack 1 4 1 3
expect_run reuse_effect_order test/reuse/effect_order.yack $'1\n3'
YACK_BUILD_FLAGS=--no-reuse expect_run reuse_effect_order_no_reuse test/reuse/effect_order.yack $'1\n3'


skip_stack reuse_stack_joins  # paused, ADR 0005
skip_stack reuse_stack_guard  # paused, ADR 0005
skip_stack reuse_stack_no_resize  # paused, ADR 0005
expect_no_leak alloc_yack_array_set_int test/alloc/yack_array_set_int.yack
expect_run_stack alloc_yack_array_set_int_stack test/alloc/yack_array_set_int.yack "4"
expect_no_leak alloc_yack_array_take test/alloc/yack_array_take.yack
expect_run_stack alloc_yack_array_take_stack test/alloc/yack_array_take.yack "3"
expect_no_leak alloc_yack_array_put test/alloc/yack_array_put.yack
expect_run_stack alloc_yack_array_put_stack test/alloc/yack_array_put.yack "2"
expect_no_leak alloc_yack_array_push test/alloc/yack_array_push.yack
expect_run_stack alloc_yack_array_push_stack test/alloc/yack_array_push.yack "2"
expect_no_leak alloc_yack_array_reverse_int test/alloc/yack_array_reverse_int.yack
expect_run_stack alloc_yack_array_reverse_int_stack test/alloc/yack_array_reverse_int.yack "3"
expect_no_leak alloc_yack_array_copy_int test/alloc/yack_array_copy_int.yack
expect_run_stack alloc_yack_array_copy_int_stack test/alloc/yack_array_copy_int.yack "5"
expect_no_leak alloc_yack_array_sum_int test/alloc/yack_array_sum_int.yack
expect_run_stack alloc_yack_array_sum_int_stack test/alloc/yack_array_sum_int.yack "3"
expect_no_leak alloc_yack_array_max_min_int test/alloc/yack_array_max_min_int.yack
expect_run_stack alloc_yack_array_max_min_int_stack test/alloc/yack_array_max_min_int.yack "4"
expect_no_leak alloc_yack_array_index_of_int test/alloc/yack_array_index_of_int.yack
expect_run_stack alloc_yack_array_index_of_int_stack test/alloc/yack_array_index_of_int.yack "1"
expect_abort trap_yack_array_get_oob test/reject_run/yack_array_get_oob.yack "index 5 out of bounds (length 2)"
expect_abort trap_yack_array_set_oob test/reject_run/yack_array_set_oob.yack "index 3 out of bounds (length 1)"
expect_abort trap_yack_array_push_full test/reject_run/yack_array_push_full.yack "out of bounds"
expect_abort_under_vmem trap_oom_array test/reject_run/oom_array.yack 100000 "out of memory"



skip_stack trap_oom_array_stack  # paused, ADR 0005
expect_abort trap_div_zero test/reject_run/div_zero.yack "division by zero"
expect_abort trap_div_zero_const test/reject_run/div_zero_const.yack "division by zero"
expect_abort trap_mod_zero test/reject_run/mod_zero.yack "division by zero"
expect_abort trap_div_zero_int64 test/reject_run/div_zero_int64.yack "division by zero"
expect_abort trap_div_zero_int8 test/reject_run/div_zero_int8.yack "division by zero"
expect_abort trap_div_min_neg1 test/reject_run/div_min_neg1.yack "division overflow"
expect_run div_min_mod test/div_min_mod.yack "0"
expect_run div_signs test/div_signs.yack $'-3\n-3\n-1\n1'
expect_run case_tuple_lists test/case_tuple_lists.yack $'0\n1\n2\n10\n11\n12\n14'
OR_PATTERN_OUT=$'1\n1\n0\n6\n8\n10\n20\n30\n0\n1\n1\n0\n100\n100\n0\n6\nstep\nother\n1\n1\n2'
expect_run or_pattern test/or_pattern.yack "$OR_PATTERN_OUT"
expect_no_warning or_pattern_exhaustive E3021 test/or_pattern.yack
expect_error or_pattern_names E2014 test/reject/or_pattern_names.yack 'every alternative of an or-pattern must bind the same names'
expect_error or_pattern_nested E2014 test/reject/or_pattern_nested.yack 'an or-pattern is only allowed at the top of a case branch'
expect_error or_pattern_unreachable E3022 test/reject/or_pattern_unreachable.yack
expect_fmt fmt_or_pattern test/or_pattern.yack
expect_llvm_absent div_const_no_guard test/div_const.yack 'div\.zero\.abort'
expect_abort trap_overflow_add test/reject_run/overflow_add.yack "integer overflow"
expect_abort trap_overflow_sub test/reject_run/overflow_sub.yack "integer overflow"
expect_abort trap_overflow_mul test/reject_run/overflow_mul.yack "integer overflow"
expect_abort trap_overflow_neg test/reject_run/overflow_neg.yack "integer overflow"
expect_abort trap_overflow_add64 test/reject_run/overflow_add64.yack "integer overflow"
expect_abort trap_overflow_sub64 test/reject_run/overflow_sub64.yack "integer overflow"
expect_abort trap_overflow_mul64 test/reject_run/overflow_mul64.yack "integer overflow"
expect_abort trap_overflow_neg64 test/reject_run/overflow_neg64.yack "integer overflow"
expect_abort trap_overflow_add8 test/reject_run/overflow_add8.yack "integer overflow"
expect_abort trap_overflow_int64_to_int test/reject_run/overflow_int64_to_int.yack "integer overflow"
expect_abort trap_overflow_sub8 test/reject_run/overflow_sub8.yack "integer overflow"
expect_abort trap_overflow_mul8 test/reject_run/overflow_mul8.yack "integer overflow"
expect_abort trap_overflow_neg8 test/reject_run/overflow_neg8.yack "integer overflow"
expect_run wrapping_int test/wrapping_int.yack $'-2147483648\n2147483647\n1410065408'
expect_run wrapping_int64 test/wrapping_int64.yack $'-9223372036854775808\n9223372036854775807\n-2\n-2147483648\n-42'
expect_run codegen_array_string examples/array_string.yack "9"
expect_run bytes_range test/bytes_range.yack $'cde\nfgh\nabcdefgh'
expect_run codegen_array_record examples/array_record.yack "2"
expect_run codegen_array_nested examples/array_nested.yack "11"
expect_run arena_heap_strings test/stack/scratch_container_string.yack "hello world"
expect_run arena_heap_map test/stack/scratch_map_string.yack "value1"
expect_run arena_heap_call test/stack/scratch_call_string.yack "hello"
expect_run arena_heap_tuple test/stack/scratch_tuple_store.yack "1"
expect_run arena_heap_nested_tuple test/stack/scratch_nested_tuple_store.yack "1"
expect_run arena_array_put test/stack/array_put_escape.yack "ab"
expect_run arena_array_put_arena test/stack/array_put_arena_rooted.yack "ab"
expect_run arena_result_data test/stack/arena_result_data.yack "ab"
expect_run arena_result_list test/stack/arena_result_list.yack "2"
expect_no_leak alloc_temp_array test/alloc/temp_array.yack
expect_no_leak tail_loop_string test/alloc/tail_loop_string.yack
expect_no_leak tail_param_string test/alloc/tail_param_string.yack
expect_no_leak tail_param_record test/alloc/tail_param_record.yack
expect_no_leak tail_param_branch test/alloc/tail_param_branch.yack
expect_no_leak drop_deep_option test/alloc/drop_deep_option.yack
expect_no_leak_inline drop_deep_option test/alloc/drop_deep_option.yack
expect_site_allocs trace_nested_site test/alloc/trace_nested_site.yack "constructor Hold" 1
expect_no_leak trace_deep_nesting test/alloc/trace_deep_nesting.yack



expect_run_inline ret_match test/inline/ret_match.yack "$(printf '10\nnone\n8\nsmall 2')"
expect_run_inline payloads test/inline/payloads.yack "$(printf 'alice\nnone\nsome none\nsome some 7\nbob!\nno user')"
expect_run_inline borrow test/inline/borrow.yack "$(printf '6\n-4\n4\n5\nhello!')"
expect_run_inline containers test/inline/containers.yack "$(printf 'x1\nnone\n5\nb none\n3')"
expect_run_inline loop test/inline/loop.yack "99984"
expect_run_inline linear test/inline/linear.yack "$(printf '42\nnone')"
expect_no_leak ret_match test/inline/ret_match.yack
expect_no_leak payloads test/inline/payloads.yack
expect_no_leak borrow test/inline/borrow.yack
expect_no_leak containers test/inline/containers.yack
expect_no_leak loop test/inline/loop.yack
expect_no_leak linear test/inline/linear.yack
expect_abort trap_array_take_twice_option test/inline/reject/array_take_twice_option.yack "array element 0 was already taken"
YACK_BUILD_FLAGS=--inline-data=on expect_llvm_function_absent inline_find_no_alloc test/inline/ret_match.yack yack_find 'yack_alloc'
YACK_BUILD_FLAGS=--inline-data=on expect_llvm_function_absent inline_check_no_alloc test/inline/ret_match.yack yack_check 'yack_alloc'
expect_no_leak_inline ret_match test/inline/ret_match.yack
expect_no_leak_inline payloads test/inline/payloads.yack
expect_no_leak_inline borrow test/inline/borrow.yack
expect_no_leak_inline containers test/inline/containers.yack
expect_no_leak_inline loop test/inline/loop.yack
expect_no_leak_inline linear test/inline/linear.yack
expect_abort_inline trap_array_take_twice_option test/inline/reject/array_take_twice_option.yack "array element 0 was already taken"
expect_alloc_map_inline alloc_map_inline_ret_match test/inline/ret_match.yack

YACK_BUILD_FLAGS=--inline-data=on expect_run_stack ret_match_stack_inline test/inline/ret_match.yack "$(printf '10\nnone\n8\nsmall 2')"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack payloads_stack_inline test/inline/payloads.yack "$(printf 'alice\nnone\nsome none\nsome some 7\nbob!\nno user')"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack borrow_stack_inline test/inline/borrow.yack "$(printf '6\n-4\n4\n5\nhello!')"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack containers_stack_inline test/inline/containers.yack "$(printf 'x1\nnone\n5\nb none\n3')"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack loop_stack_inline test/inline/loop.yack "99984"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack linear_stack_inline test/inline/linear.yack "$(printf '42\nnone')"
YACK_BUILD_FLAGS=--inline-data=on expect_run_stack root_datatype_store_stack_inline test/stack/root_datatype_store.yack "10/11/12/13/14/15"
expect_no_leak drop_deep_option_option test/alloc/drop_deep_option_option.yack
expect_no_leak_inline drop_deep_option_option test/alloc/drop_deep_option_option.yack
expect_no_leak drop_deep_record test/alloc/drop_deep_record.yack
expect_no_leak option_name_prefix test/alloc/option_name_prefix.yack
expect_no_leak nested_types test/alloc/nested_types.yack
expect_no_leak alloc_list_api test/alloc/list_api.yack
expect_no_leak alloc_json_take test/alloc/json_take.yack
expect_no_leak tail_param_array test/alloc/tail_param_array.yack
expect_no_leak alloc_temp_map test/alloc/temp_map.yack
expect_no_leak alloc_temp_array_arena test/alloc/temp_array_arena.yack
expect_no_leak alloc_temp_array_get test/alloc/temp_array_get.yack
expect_no_leak alloc_temp_array_get_arena test/alloc/temp_array_get_arena.yack
expect_no_leak alloc_temp_map_get test/alloc/temp_map_get.yack
expect_no_leak alloc_temp_bytes test/alloc/temp_bytes.yack
expect_no_leak alloc_copy_list test/alloc/copy_list.yack
expect_no_leak alloc_copy_box test/alloc/copy_box.yack
expect_no_leak alloc_copy_map_temp test/alloc/copy_map_temp.yack
expect_no_leak alloc_map_keys_leak test/alloc/map_keys_leak.yack
expect_no_leak alloc_copy_use_twice test/alloc/copy_use_twice.yack
expect_no_leak alloc_clone_leak test/alloc/clone_leak.yack
expect_run codegen_list_prelude examples/list_prelude.yack "11"
expect_run list_sum_order test/list_sum_order.yack "2147483647"
expect_run codegen_module_string examples/module_string.yack "13"
expect_run codegen_map_int examples/map_int.yack "133"
expect_run codegen_map_string examples/map_string.yack "71"
expect_run codegen_borrow_amp test/borrow_amp.yack "46"
expect_run codegen_consume_bang test/consume_bang.yack "5"
expect_run codegen_borrow_field examples/borrow_field.yack "209"
expect_run codegen_borrow_mut_field examples/borrow_mut_field.yack ""
expect_run codegen_borrow_map_field examples/borrow_map_field.yack "0"
expect_run codegen_conversions examples/conversions.yack "33784561"
expect_run codegen_conversions_widths examples/conversions_widths.yack "342701004"





STRING_TO_INT_TABLE='empty -> None
minus -> None
plus -> None
plus5 -> Some 5
minus0 -> Some 0
space5 -> Some 5
5space -> None
tab7 -> Some 7
imax -> Some 2147483647
imax1 -> None
imin -> Some -2147483648
imin1 -> None
zeros -> Some 12
exp -> None
hex -> None
suffix -> None
nul -> None
i64max -> Some 9223372036854775807
i64max1 -> None
i64min -> Some -9223372036854775808
i64min1 -> None
i64huge -> None
fempty -> None
fspace -> None
fshort -> Some 1.5
fexp -> Some 1000
finf -> None
fnan -> None
foverflow -> None
flong -> Some 1
done'
expect_run string_to_int_table test/string_to_int_table.yack "$STRING_TO_INT_TABLE"
expect_run_stack string_to_int_table_stack test/string_to_int_table.yack "$STRING_TO_INT_TABLE"
expect_run string_to_float_lengths test/string_to_float_lengths.yack \
  $'short -> 1.5\nlong -> 1\nexact -> 0.1\nlongExact -> 0'
expect_run_stack string_to_float_lengths_stack \
  test/string_to_float_lengths.yack \
  $'short -> 1.5\nlong -> 1\nexact -> 0.1\nlongExact -> 0'



expect_debug_alloc_count alloc_string_to_int \
  test/alloc/string_to_int.yack 12340000 0
expect_no_leak alloc_string_to_int_leak test/alloc/string_to_int.yack
expect_run codegen_format_builtins examples/format_builtins.yack $'ada has 42 apples (100%)\n7\n42\n1.5\ncopy'
expect_run codegen_map_keys examples/map_keys.yack "2305"
expect_run codegen_map_keys_edges examples/map_keys_edges.yack "112"
expect_run codegen_prelude_helpers examples/prelude_helpers.yack "1111"


if output=$("$YACK" check "$PWD/examples/module_string.yack" 2>&1); then
  pass absolute_module_path
else
  fail absolute_module_path "absolute entry path failed" "$output"
fi
expect_stack stack_local_allocation test/stack_local_user.yack


expect_ir prelude_list_drop examples/list_prelude.yack "yack_drop_yack_data_list__string"
expect_ir module_param_drop examples/module_string.yack "yack_drop_string({ ptr, i64, i1 } %arg0)"

expect_ir borrow_field_place examples/borrow_field.yack "place.fieldp"
expect_ir borrow_field_load examples/borrow_field.yack "place.load"





barrier

new_project="$SHARED/projects/hello"
if output=$("$YACK" new "$new_project" </dev/null 2>&1); then
  pass new_project
else
  fail new_project "scaffold failed" "$output"
fi

if [ -f "$new_project/yack.toml" ] &&
   grep -q 'name = "hello"' "$new_project/yack.toml"; then
  pass new_project_manifest
else
  fail new_project_manifest "missing or invalid yack.toml"
fi

if [ -f "$new_project/src/main.yack" ] &&
   grep -q 'Hello from Yack !' "$new_project/src/main.yack"; then
  pass new_project_source
else
  fail new_project_source "missing Hello from Yack ! source"
fi

if [ -f "$new_project/README.md" ] && [ -f "$new_project/.gitignore" ]; then
  pass new_project_files
else
  fail new_project_files "missing README.md or .gitignore"
fi

new_output=$(cd "$new_project" && "$YACK_ABS" run 2>/dev/null)
new_status=$?
if [ "$new_status" -eq 0 ] && [ "$new_output" = "Hello from Yack !" ]; then
  pass new_project_run
else
  fail new_project_run "unexpected output" \
    "status=$new_status" "output=[$new_output]"
fi

new_output=$(cd "$new_project" && "$YACK_ABS" run src/main.yack 2>/dev/null)
new_status=$?
if [ "$new_status" -eq 0 ] && [ "$new_output" = "Hello from Yack !" ]; then
  pass new_project_run_file
else
  fail new_project_run_file "unexpected output" \
    "status=$new_status" "output=[$new_output]"
fi

if "$YACK" new "$new_project" --template hello >/dev/null 2>&1; then
  fail new_refuses_existing "expected rejection"
else
  pass new_refuses_existing
fi

if "$YACK" new "hello world" --template hello >/dev/null 2>&1; then
  fail new_invalid_name "expected rejection"
else
  pass new_invalid_name
fi

if "$YACK" new --help >/dev/null 2>&1; then
  pass new_help
else
  fail new_help "help failed"
fi

cli_project="$SHARED/projects/tool"
if "$YACK" new "$cli_project" --template cli >/dev/null 2>&1 &&
   grep -q 'import yack/args' "$cli_project/src/main.yack" &&
   grep -q '^yack = { path = ' "$cli_project/yack.toml"; then
  pass new_template_cli
else
  fail new_template_cli "CLI template is missing its source or dependency"
fi

cli_output=$(cd "$cli_project" && "$YACK_ABS" run 2>/dev/null)
cli_status=$?
if [ "$cli_status" -eq 0 ] && [ "$cli_output" = "Hello from Yack !" ]; then
  pass new_template_cli_run
else
  fail new_template_cli_run "unexpected output" \
    "status=$cli_status" "output=[$cli_output]"
fi



if "$YACK" fmt --check "$cli_project/src/main.yack" >/dev/null 2>&1 &&
   grep -q 'option.unwrap_or' "$cli_project/src/main.yack" &&
   grep -q 'args.take_option (' "$cli_project/src/main.yack" &&
   ! grep -q 'take_option_or' "$cli_project/src/main.yack"; then
  pass new_template_cli_style
else
  fail new_template_cli_style "template is not formatted, or bypasses yack/option"
fi

web_project="$SHARED/projects/site"
if "$YACK" new "$web_project" --template web >/dev/null 2>&1 &&
   grep -q 'import alpage/Alpage' "$web_project/src/main.yack" &&
   grep -q '^alpage = { path = ' "$web_project/yack.toml" &&
   "$YACK" check "$web_project/src/main.yack" >/dev/null 2>&1; then
  pass new_template_web
else
  fail new_template_web "web template does not type-check"
fi

tui_project="$SHARED/projects/screen"
if "$YACK" new "$tui_project" -t tui >/dev/null 2>&1 &&
   "$YACK" check "$tui_project/src/main.yack" >/dev/null 2>&1; then
  pass new_template_tui
else
  fail new_template_tui "tui template does not type-check"
fi

if "$YACK" new "$SHARED/projects/bad" --template nope >/dev/null 2>&1; then
  fail new_template_unknown "expected rejection"
else
  pass new_template_unknown
fi


if "$YACK" build examples/fact.yack "$TMP/trim-default" >/dev/null 2>&1 &&
   "$YACK" build --trim examples/fact.yack "$TMP/trim-trimmed" >/dev/null 2>&1; then
  default_size=$(wc -c < "$TMP/trim-default")
  trimmed_size=$(wc -c < "$TMP/trim-trimmed")
  if [ "$trimmed_size" -lt "$default_size" ] &&
     timeout 10 "$TMP/trim-trimmed" >/dev/null 2>&1; then
    pass trim_build
  else
    fail trim_build "expected a smaller, working binary"
  fi
else
  fail trim_build "build failed"
fi





barrier
for example in examples/*.yack; do
  name=$(basename "$example" .yack)
  if ! timeout 20 "$YACK" build "$example" "$TMP/all_$name" >/dev/null 2>&1; then
    fail "build_$name" "compile failed"
    continue
  fi
  if ! timeout 10 "$TMP/all_$name" >/dev/null 2>&1; then
    fail "run_$name" "program failed"
    continue
  fi
  pass "build_$name"
done


if error_codes_output=$(bash test/error_codes.sh 2>&1); then
  pass_script error_codes_documented "$error_codes_output"
else
  fail error_codes_documented "docs/errors.md and src/*.sml disagree" \
    "$error_codes_output"
fi



if extern_layout_output=$(bash test/extern_layout.sh 2>&1); then
  pass_script extern_layout "$extern_layout_output"
else
  fail extern_layout "lib/**/*.yack disagrees with the C headers" \
    "$extern_layout_output"
fi



expect_run stdlib_string_edges test/stdlib/string_edges.yack $'ABC-XYZ_09 ~\nabc def\n\n\na\ncba\nAé\na|b||c\nx\n1\na||b\na|b|\n1000001\nend'
expect_alloc_count stdlib_string_case_allocs test/stdlib/string_case_allocs.yack 1000 16
expect_no_leak alloc_string_lines_leak test/alloc/string_lines_leak.yack


expect_run stdlib_string_quote test/stdlib/string_quote.yack $'"a\\\"b\\\\c\\nd\\te\\rf\\0g$h\\${i}"\n"bob"\n""\n4\n4000002'
expect_no_leak alloc_string_quote_leak test/alloc/string_quote_leak.yack


expect_run stdlib_string_repeat_pad test/stdlib/string_repeat_pad.yack $'\n\n\nab\nababab\n1000000\nabc\n...abc\nabc...\n...\n1000000\nXYXY\n\naBaB\nbb\nabc\n\nabc\nZZZ\nx1234512345y\n500000\nPXX\nabcX\nend'
expect_alloc_count stdlib_string_repeat_allocs test/stdlib/string_repeat_allocs.yack 2000003 74
expect_no_leak alloc_string_repeat_leak test/alloc/string_repeat_leak.yack


expect_run stdlib_string_search test/stdlib/string_index_of.yack $'0\n6\n-1\n2\n6\n-1\n-1\n2\n-1\n3\n2\n-1\n2\n3\n4\n-1\n1\n0\n999998\n3\n-1\n-1\n6\n0\n-1\n2\naa!\n1\n0'
expect_no_leak alloc_string_index_of_leak test/stdlib/string_index_of.yack


expect_run stdlib_int_to_string test/stdlib/int_to_string.yack $'0\n7\n-7\n10\n-10\n99\n-99\n1000\n2147483647\n-2147483647\n-2147483648\n42\n-42\n-5\n-300\n-2147483647\n0\n1234567890123\n-9223372036854775808\n-21474836480123456\n3\n999\n-2\nend'
expect_alloc_count stdlib_int_to_string_allocs test/stdlib/int_to_string_allocs.yack 2890 1000
expect_no_leak alloc_int_to_string_leak test/alloc/int_to_string_leak.yack




expect_run string_compare test/string_compare.yack $'true/true/true/true/true/true/true/true/true/true/true/true\nbob'
expect_run_stack string_compare_stack test/string_compare.yack $'true/true/true/true/true/true/true/true/true/true/true/true\nbob'
expect_no_leak alloc_string_compare_leak test/alloc/string_compare_leak.yack





expect_run stdlib_sort_edges test/stdlib/sort_edges.yack $'empty []\none [7]\ntwo [1 2]\ntwo-desc [-9 9]\ntwo-equal [2 2]\ndups [1 1 2 2 2 3]\nalready [1 2 3 4 5]\nreversed [1 2 3 4 5]\nnegatives [-9 -3 -1 0 4]\nextremes [-2147483648 -1 0 2147483647]\nlist-empty []\nlist-one [7]\nlist-two [1 2]\nlist-dups [1 1 2 2 2 3]\nlist-already [1 2 3 4 5]\nlist-reversed [1 2 3 4 5]\nlist-negatives [-9 -3 -1 0 4]\nlist-extremes [-2147483648 -1 0 2147483647]\nstrings ["" "A" "a" "a" "aa" "aa" "ab" "b" "b"]\nstrings-prefix ["p" "pre" "pre" "pref" "prefix" "prefixes"]\n100000\n1\n-28809608\n100000\n1\n-28809608'
expect_no_leak alloc_sort_leak test/alloc/sort_leak.yack
expect_run stdlib_sort_by test/stdlib/sort_by.yack $'empty []\none [7]\nasc [-1 0 2 2 3 9]\ndesc [9 3 2 2 0 -1]\nextremes [-2147483648 -1 0 2147483647]\ncapture [5 4 6 1 9]\nbytes ["" "B" "a" "aa" "b"]\nlength ["a" "d" "bb" "ee" "ccc"]\nstable [0:4 1:1 1:3 2:0 2:2 2:5]\n100000\n1\n-1797385722'
expect_no_leak alloc_sort_by_leak test/alloc/sort_by_leak.yack
expect_run stdlib_list_count test/stdlib/list_count.yack $'empty 0\nabsent 0\nseveral 3\nnegatives 3\nextremes 2\nbig-min 14286\nbig-max 14285\nbig-absent 0\nreuse-count 3\nsum-order 2147483647\nreuse-sum 8'
expect_run stdlib_list_dedup test/stdlib/list_dedup.yack $'empty []\none [7]\ndistinct [1 2 3]\nruns [1 2 3]\nrepeat [1 2 1]\nextremes [-2147483648 0 2147483647]\n50000\n1249975000'


expect_run stdlib_option_result_borrow test/stdlib/option_result_borrow.yack $'some-is_some true\nsome-is_none false\nnone-is_none true\nnone-is_some false\nnone-some -1\nsome-none 1\nsome-some 0\ntext-is_some true\ntext-is_none false\nok-is_ok true\nok-is_error false\nerr-is_ok false\nerr-is_error true\nsome-value 42\ntext-value hi\nok-value 7\nerr-value boom'





expect_run stdlib_dedup test/stdlib/stdlib_dedup.yack $'empty []\none [7]\nthree [3 2 1]\ninto [3 2 1 9]\ninto-list [3 2 1 9] = [3 2 1 9]\nsmall [5 4 3 2 1] = [5 4 3 2 1]\nroundtrip [1 2 3 4 5] = [1 2 3 4 5]\nbig 50000 1250025000 same\nalpha,beta,gamma\nalpha,beta,gamma\nempty [] one [solo]\njoin same'


expect_run stdlib_args_order test/args_order.yack $'ok all=1 list=1 done=- msg=-\n\nok all=1 list=1 done=- msg=-\n\nok all=1 list=1 done=- msg=-\n\nok all=- list=1 done=7 msg=-\n\nok all=1 list=- done=- msg=x'



expect_run stdlib_args_borrow test/stdlib/args_borrow.yack $'all=true\nall-again=true\nlist=true\nlist-again=true\nverbose=false\nabsent=false\ndone=7\ndone-again=7\nmessage=-\nfallback=none\npositionals=file1,file2\npositionals-again=file1,file2\npositionals-take=file1,file2\nend'
expect_no_leak alloc_args_borrow_leak test/alloc/args_borrow_leak.yack



expect_run stdlib_json_encode_edges test/stdlib/json_encode_edges.yack $'null\ntrue\n0\n-5\n"q\\"b\\\\\\n\\t\\u0001"\n[]\n{}\n[{"k":1}]\n{"a":1,"b":false,"c":"x"}'
expect_run stdlib_json_encode_big test/stdlib/json_encode_big.yack 6888891
expect_no_leak alloc_json_encode_leak test/alloc/json_encode_leak.yack




expect_run stdlib_json_get test/stdlib/json_get.yack $'id=7\nid again=7\nname=ada\nadmin=true\nabsent=none\nbool of number=none\nstring of number=none\nint of 1.5=none\nint of 1e3=none\nfloat of 1.5=1.5\nfloat of 1e3=1000\ndup=1\nas_int of 1.5 error: expected int, found number `1.5`\nas_int of 1e3 error: expected int, found number `1e3`\nid after reads=7'
expect_no_leak alloc_json_get_leak test/alloc/json_get_leak.yack






expect_run derive_manual test/derive_manual.yack $'Circle 2\nRect (2, 3)\nEmpty\neq true/false/false/false\n{ id = 1, name = "bob", admin = true }\n{"id":1,"name":"bob","admin":true}\nroundtrip true'
expect_fmt derive_manual_fmt test/derive_manual.yack



expect_run derive_eq_show test/derive_eq_show.yack $'Rect (2, 3)\nEmpty\n{ x = 7, y = 1.5 }\n{ id = 1, name = "bob", admin = true, point = { x = 7, y = 1.5 } }\neq true/false/true/false'
expect_run derive_string_escape test/derive_string_escape.yack $'{ name = "a\\\"b\\\\c\\nd\\te\\rf\\0g$h\\${i}" }\nName "a\\\"b\\\\c\\nd\\te\\rf\\0g$h\\${i}"'
expect_run derive_json test/derive_json.yack $'{"id":7,"name":"alice","admin":false}\n{"id":7,"name":"alice","admin":false}\nroundtrip true/true'
expect_run derive_json_nested test/derive_json_nested.yack 'ok {"id":1,"name":"bob","tags":["a","b"],"score":7,"friends":[{"x":1,"y":2},{"x":3,"y":4}],"home":{"x":3,"y":4},"maybe":{"x":5,"y":6}}'
expect_error derive_reject_list E2017 test/reject/derive_list.yack 'write the function by hand'
expect_error derive_reject_json_nested E2017 test/reject/derive_json_nested_list.yack 'write the function by hand'
expect_error derive_reject_import E2017 test/reject/derive_no_import.yack 'add `import yack/json`'
expect_error derive_reject_string_import E2017 test/reject/derive_no_string_import.yack 'add `import yack/string`'
expect_error derive_reject_name E2017 test/reject/derive_name.yack 'generated name `user_eq`'
expect_error derive_reject_unknown E2017 test/reject/derive_unknown.yack 'unknown derivation `foo`'
expect_error derive_reject_datatype E2017 test/reject/derive_json_datatype.yack 'json is not supported for datatype'
expect_no_leak derive_alloc test/alloc/derive_no_leak.yack


if "$YACK" build test/derive_tree.yack "$TMP/derive-tree" >/dev/null 2>&1 \
   && [ "$(bash -c "ulimit -v 4000000; exec nice -n 19 taskset -c 8-11 '$TMP/derive-tree'")" = "true" ]; then
  pass derive_tree_deep
else
  fail derive_tree_deep "recursive eq failed at depth 10000"
fi



derive_cache="$TMP/derivecache"
mkdir -p "$derive_cache"
XDG_CACHE_HOME="$derive_cache" "$YACK" build test/derive_json.yack \
  "$TMP/derive-json" >/dev/null 2>&1
derive_binary=$(find "$derive_cache/yack/ext" -maxdepth 1 -type f -name 'deriving-*' | head -1)
if [ -z "$derive_binary" ]; then
  fail derive_generated_fmt "no cached deriving binary"
else
  node test/derive_fmt.mjs "$derive_binary" > "$TMP/derive-generated.yack"
  if "$YACK" fmt --check "$TMP/derive-generated.yack" >/dev/null 2>&1; then
    pass derive_generated_fmt
  else
    fail derive_generated_fmt "generated source is not canonical"
    "$YACK" fmt "$TMP/derive-generated.yack" > "$TMP/derive-generated.canon" 2>/dev/null
    diff -u "$TMP/derive-generated.yack" "$TMP/derive-generated.canon" | head -30 | sed 's/^/     /'
  fi


  sed -n '/^fun shape_eq /,/^fun main ()/p' test/derive_manual.yack \
    | sed '$d' | "$YACK" fmt - > "$TMP/derive-expected.yack" 2>/dev/null
  sed '/^fun point_float_eq /,$d' "$TMP/derive-generated.yack" \
    | "$YACK" fmt - > "$TMP/derive-actual.yack" 2>/dev/null
  if diff -u "$TMP/derive-expected.yack" "$TMP/derive-actual.yack" > "$TMP/derive.diff"; then
    pass derive_matches_reference
  else
    fail derive_matches_reference
    head -30 "$TMP/derive.diff" | sed 's/^/     /'
  fi
fi





expect_run ext_embed test/ext_embed.yack "$(cat test/ext/hello.txt)"



expect_run ext_json test/ext_json.yack $'{"n": 7, "ok": true}\n{"s": "a}b"}\n{"static": [1, 2]}'


export YACK_EXT_TEST_VALUE=present
expect_run ext_env test/ext_env.yack 'present|fallback'
unset YACK_EXT_TEST_VALUE


expect_run ext_project test/ext_project/main.yack 'ABC'


ext_cache="$TMP/extcache"
mkdir -p "$ext_cache"
XDG_CACHE_HOME="$ext_cache" "$YACK" build test/ext_project/main.yack \
  "$TMP/ext-cache-1" >/dev/null 2>&1
ext_binary=$(find "$ext_cache/yack/ext" -maxdepth 1 -type f -name 'upper-*' | head -1)
if [ -z "$ext_binary" ]; then
  fail ext_cache "no cached extension binary"
else
  ext_before=$(stat -c %Y "$ext_binary")
  XDG_CACHE_HOME="$ext_cache" "$YACK" build test/ext_project/main.yack \
    "$TMP/ext-cache-2" >/dev/null 2>&1
  ext_after=$(stat -c %Y "$ext_binary")
  if [ "$ext_before" = "$ext_after" ]; then
    pass ext_cache
  else
    fail ext_cache "extension was rebuilt (mtime changed)"
  fi
fi

expect_error ext_unknown E2016 test/reject/ext_unknown.yack 'unknown extension'
expect_error ext_error E2017 test/reject/ext_error.yack 'env.expand:'
expect_error ext_bad_code E2018 test/reject/ext_bad_code/main.yack 'does not parse'
YACK_EXT_TIMEOUT_MS=400 expect_error ext_timeout E2017 \
  test/reject/ext_timeout/main.yack 'timed out'



expect_ext_bounded ext_uses_ext E2017 \
  test/reject/ext_uses_ext/main.yack 'extensions cannot use extensions'


extfmt_cache="$TMP/extfmt"
mkdir -p "$extfmt_cache"
XDG_CACHE_HOME="$extfmt_cache" "$YACK" build \
  test/ext_project/canonical_main.yack "$TMP/ext-canon" >/dev/null 2>&1
canon_binary=$(find "$extfmt_cache/yack/ext" -maxdepth 1 -type f -name 'canonical-*' | head -1)
canon_response=$(printf '%s' \
  '{"version":1,"kind":"expr","name":"canonical","payload":"","file":"x","dir":".","line":1,"column":1,"decl":null}' |
  "$canon_binary")
canon_source=$(printf '%s' "$canon_response" | sed -n 's/^.*"ok":"\(.*\)".*$/\1/p')
printf 'fun answer () : int = %s\n' "$canon_source" > "$TMP/ext-canon-source.yack"
if "$YACK" fmt --check "$TMP/ext-canon-source.yack" >/dev/null 2>&1; then
  pass ext_generated_source_fmt
else
  fail ext_generated_source_fmt "generated source is not canonical"
  sed 's/^/     /' "$TMP/ext-canon-source.yack"
fi


ext_complete_cache="$SHARED/extcomplete"
mkdir -p "$ext_complete_cache"
for ext_name in deriving embed env; do
  if ! XDG_CACHE_HOME="$ext_complete_cache" "$YACK" build \
      "lib/yack/ext/$ext_name.yack" \
      "$ext_complete_cache/$ext_name-bin" >/dev/null 2>&1; then
    fail ext_complete_build "$ext_name"
  fi
done

complete_response=$(printf '%s' \
  '{"version":1,"kind":"complete","name":"deriving","payload":" eq, ","prefix":" eq, ","cursor":5,"file":"x","dir":".","line":1,"column":1,"decl":null}' |
  "$ext_complete_cache/deriving-bin")
if printf '%s' "$complete_response" | grep -q '"label":"show"' &&
   printf '%s' "$complete_response" | grep -q '"label":"json"' &&
   ! printf '%s' "$complete_response" | grep -q '"label":"eq"'; then
  pass ext_complete_deriving
else
  fail ext_complete_deriving "$complete_response"
fi

complete_response=$(printf '%s' \
  "{\"version\":1,\"kind\":\"complete\",\"name\":\"embed\",\"payload\":\" \\\"ext/\",\"prefix\":\" \\\"ext/\",\"cursor\":6,\"file\":\"x\",\"dir\":\"$PWD/test\",\"line\":1,\"column\":1,\"decl\":null}" |
  "$ext_complete_cache/embed-bin")
if printf '%s' "$complete_response" | grep -q '"label":"ext/hello.txt"' &&
   printf '%s' "$complete_response" | grep -q '"insert":"ext/hello.txt\\""'; then
  pass ext_complete_embed
else
  fail ext_complete_embed "$complete_response"
fi

YACK_EXT_LEAK_CHECK=never_expose_this_value
export YACK_EXT_LEAK_CHECK
complete_response=$(printf '%s' \
  '{"version":1,"kind":"complete","name":"env","payload":" \"YACK_EXT_LEAK","prefix":" \"YACK_EXT_LEAK","cursor":14,"file":"x","dir":".","line":1,"column":1,"decl":null}' |
  "$ext_complete_cache/env-bin")
if printf '%s' "$complete_response" | grep -q '"label":"YACK_EXT_LEAK_CHECK"' &&
   ! printf '%s' "$complete_response" | grep -q 'never_expose_this_value'; then
  pass ext_complete_env_names_only
else
  fail ext_complete_env_names_only "$complete_response"
fi
unset YACK_EXT_LEAK_CHECK


if ! XDG_CACHE_HOME="$ext_complete_cache" "$YACK" build \
    test/ext_project/upper.yack \
    "$ext_complete_cache/upper-bin" >/dev/null 2>&1; then
  fail ext_complete_legacy_build
else
  complete_response=$(printf '%s' \
    '{"version":1,"kind":"complete","name":"upper","payload":"","prefix":"","cursor":0,"file":"x","dir":".","line":1,"column":1,"decl":null}' |
    "$ext_complete_cache/upper-bin")
  if [ "$complete_response" = '{"items":[]}' ]; then
    pass ext_complete_legacy
  else
    fail ext_complete_legacy "$complete_response"
  fi
fi



barrier
failed=0
for f in $(printf '%s\n' "$OUT_DIR"/* | sort); do
  [ -e "$f" ] || continue
  case $f in
    *.failed) failed=1 ;;
    *.time) ;;
    *) cat "$f" ;;
  esac
done


if [ -n "${SHOW_TIMES:-}" ]; then
  for f in "$OUT_DIR"/*.time; do
    [ -e "$f" ] && cat "$f"
  done | sort -rn > "$OUT_DIR/../times.txt"
  printf '\nslowest jobs (ms name):\n'
  head -10 "$OUT_DIR/../times.txt"
  awk '{ s += $1 } END { printf "total job time: %.1f s\n", s / 1000 }' \
    "$OUT_DIR/../times.txt"
fi

if [ "$failed" -ne 0 ]; then
  printf '\ntests failed\n'
  exit 1
fi

printf '\nall tests passed\n'

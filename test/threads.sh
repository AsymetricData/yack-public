#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

OUT="${TMPDIR:-/tmp}/yack-threads-test"
rm -rf "$OUT"
mkdir -p "$OUT"

for mode in heap stack; do
    ./yack build --memory="$mode" test/thread_spawn.yack "$OUT/thread-$mode" >/dev/null
    output=$("$OUT/thread-$mode" 2>&1)
    if [ "$output" = "thread 7" ]; then
        echo "ok threads_$mode"
    else
        echo "FAIL threads_$mode: output [$output]" >&2
        exit 1
    fi
done



./yack build test/thread_spawn_closure.yack "$OUT/closure" >/dev/null
output=$("$OUT/closure" 2>&1)
if [ "$output" = "closure 7" ]; then
    echo "ok thread_closure"
else
    echo "FAIL thread_closure: output [$output]" >&2
    exit 1
fi


./yack build --memory=stack test/thread_spawn_fn.yack "$OUT/fn-stack" >/dev/null
output=$("$OUT/fn-stack" 2>&1)
if [ "$output" = "worker" ]; then
    echo "ok thread_fn_stack"
else
    echo "FAIL thread_fn_stack: output [$output]" >&2
    exit 1
fi




./yack build --debug-alloc test/thread_spawn_loop.yack "$OUT/loop" >/dev/null
output=$("$OUT/loop" 2>"$OUT/loop.trace")
report=$(grep -o 'allocs=[0-9]* frees=[0-9]* net=[0-9-]*' "$OUT/loop.trace" | tail -n 1 || true)
case "$output:$report" in
    "100:"*" net=0") echo "ok thread_loop" ;;
    *)
        echo "FAIL thread_loop: output [$output], ${report:-no counter line}" >&2
        exit 1
        ;;
esac




./yack build --debug-alloc test/thread_spawn_generic.yack "$OUT/generic" >/dev/null
output=$("$OUT/generic" 2>"$OUT/generic.trace")
report=$(grep -o 'allocs=[0-9]* frees=[0-9]* net=[0-9-]*' "$OUT/generic.trace" | tail -n 1 || true)
case "$output:$report" in
    "0:"*" net=0") echo "ok thread_generic_capture" ;;
    *)
        echo "FAIL thread_generic_capture: output [$output], ${report:-no counter line}" >&2
        exit 1
        ;;
esac







if ! cc -O2 -o "$OUT/peakrss" test/peak_rss.c >"$OUT/peakrss.log" 2>&1; then
    echo "FAIL thread_cross_free: peakrss build failed" >&2
    cat "$OUT/peakrss.log" >&2
    exit 1
fi
./yack build --memory=heap test/thread_cross_free.yack "$OUT/cross-free" >/dev/null
cross_status=0
cross_peak=$(timeout 120 "$OUT/peakrss" "$OUT/cross-free" 2>"$OUT/cross-free.err") || cross_status=$?
case "$cross_peak" in
    ''|*[!0-9]*)
        echo "FAIL thread_cross_free: exit $cross_status, peak [${cross_peak}]" >&2
        cat "$OUT/cross-free.err" >&2
        exit 1
        ;;
esac
if [ "$cross_status" -ne 0 ]; then
    echo "FAIL thread_cross_free: exit $cross_status" >&2
    cat "$OUT/cross-free.err" >&2
    exit 1
fi
if [ "$cross_peak" -lt 8192 ]; then
    echo "ok thread_cross_free (peak ${cross_peak}KB)"
else
    echo "FAIL thread_cross_free: peak ${cross_peak}KB, ceiling 8192KB" >&2
    exit 1
fi





./yack build --memory=heap test/thread_short_lived.yack "$OUT/short-lived" >/dev/null
short_status=0
short_peak=$(timeout 120 "$OUT/peakrss" "$OUT/short-lived" 2>"$OUT/short-lived.err") || short_status=$?
case "$short_peak" in
    ''|*[!0-9]*)
        echo "FAIL thread_short_lived_rss: exit $short_status, peak [${short_peak}]" >&2
        cat "$OUT/short-lived.err" >&2
        exit 1
        ;;
esac
if [ "$short_status" -ne 0 ]; then
    echo "FAIL thread_short_lived_rss: exit $short_status" >&2
    cat "$OUT/short-lived.err" >&2
    exit 1
fi
if [ "$short_peak" -lt 8192 ]; then
    echo "ok thread_short_lived_rss (peak ${short_peak}KB)"
else
    echo "FAIL thread_short_lived_rss: peak ${short_peak}KB, ceiling 8192KB" >&2
    exit 1
fi




./yack build --memory=heap test/thread_result_loop.yack "$OUT/result-loop" >/dev/null
result_status=0
result_peak=$(timeout 120 "$OUT/peakrss" "$OUT/result-loop" 2>"$OUT/result-loop.err") || result_status=$?
case "$result_peak" in
    ''|*[!0-9]*)
        echo "FAIL thread_result_loop_rss: exit $result_status, peak [${result_peak}]" >&2
        cat "$OUT/result-loop.err" >&2
        exit 1
        ;;
esac
if [ "$result_status" -ne 0 ]; then
    echo "FAIL thread_result_loop_rss: exit $result_status" >&2
    cat "$OUT/result-loop.err" >&2
    exit 1
fi
if [ "$result_peak" -lt 8192 ]; then
    echo "ok thread_result_loop_rss (peak ${result_peak}KB)"
else
    echo "FAIL thread_result_loop_rss: peak ${result_peak}KB, ceiling 8192KB" >&2
    exit 1
fi




./yack build --memory=heap test/channel_durable_consumer.yack "$OUT/channel-durable" >/dev/null
channel_status=0
channel_peak=$(timeout 120 "$OUT/peakrss" "$OUT/channel-durable" 2>"$OUT/channel-durable.err") || channel_status=$?
case "$channel_peak" in
    ''|*[!0-9]*)
        echo "FAIL channel_durable_consumer_rss: exit $channel_status, peak [${channel_peak}]" >&2
        cat "$OUT/channel-durable.err" >&2
        exit 1
        ;;
esac
if [ "$channel_status" -ne 0 ]; then
    echo "FAIL channel_durable_consumer_rss: exit $channel_status" >&2
    cat "$OUT/channel-durable.err" >&2
    exit 1
fi
if [ "$channel_peak" -lt 8192 ]; then
    echo "ok channel_durable_consumer_rss (peak ${channel_peak}KB)"
else
    echo "FAIL channel_durable_consumer_rss: peak ${channel_peak}KB, ceiling 8192KB" >&2
    exit 1
fi



if ./yack check --memory=stack test/reject/channel_stack.yack \
      >"$OUT/channel-stack.log" 2>&1; then
    echo "FAIL channel_stack: build succeeded" >&2
    exit 1
fi
if grep -q 'E0527' "$OUT/channel-stack.log"; then
    echo "ok channel_stack"
else
    echo "FAIL channel_stack: missing E0527" >&2
    cat "$OUT/channel-stack.log" >&2
    exit 1
fi



if ./yack build --memory=stack test/thread_spawn_closure.yack "$OUT/reject" \
     >"$OUT/reject.log" 2>&1; then
    echo "FAIL thread_stack_capture: build succeeded" >&2
    exit 1
fi
if grep -q 'E0525' "$OUT/reject.log"; then
    echo "ok thread_stack_capture"
else
    echo "FAIL thread_stack_capture: missing E0525" >&2
    cat "$OUT/reject.log" >&2
    exit 1
fi



./yack build test/thread_limit.yack "$OUT/thread-limit" >/dev/null
if output=$(bash -c "ulimit -u 1; exec '$OUT/thread-limit'" 2>&1); then
    echo "FAIL thread_create_limit: exited 0" >&2
    exit 1
fi
case "$output" in
    *"cannot create thread"*) echo "ok thread_create_limit" ;;
    *)
        echo "FAIL thread_create_limit: [$output]" >&2
        exit 1
        ;;
esac

echo "all thread checks passed"

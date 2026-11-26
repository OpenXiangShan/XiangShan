#!/usr/bin/env bash
set -euo pipefail
if [[ "$1" == compile ]]; then
    exec "$(dirname "$0")/fake_remote_entry.sh" "$@"
fi
shift
declare -A arg=()
for item in "$@"; do arg["${item%%=*}"]="${item#*=}"; done
seed="${arg[seed]}"; mode="${arg[mode]}"
log="$FAKE_SIM_DIR/$mode/log/tc=${arg[tc]}_ts=${arg[ts]}_cfg=${arg[cfg]}_seed=${seed}_rtl_${arg[note]}.log"
mkdir -p "$(dirname "$log")" "$FAKE_EDA_STATE_DIR"
printf '%s\t%s\t%s\t%s\t%s\n' "$seed" "${arg[tc]}" "${arg[ts]}" "${arg[cfg]}" "${arg[plus_arg]:-}" >>"$FAKE_EDA_STATE_DIR/pool.trace"
case "${POOL_TEST_CASE:-pass}" in
    fill)
        if [[ "$seed" == 1001 ]]; then sleep 12; else sleep 1; fi
        ;;
    barrier)
        : >"$FAKE_EDA_STATE_DIR/$seed.ready"
        deadline=$((SECONDS+100))
        while (( $(find "$FAKE_EDA_STATE_DIR" -name '*.ready' | wc -l) < POOL_LIMIT )); do
            (( SECONDS < deadline )) || exit 9
            sleep .1
        done
        sleep 1
        ;;
    disk_drain) sleep 12 ;;
    two_errors)
        sleep 4
        printf 'UVM_ERROR @ 1: simultaneous pool error\n' >"$log"
        while :; do sleep 1; done
        ;;
    stop)
        if [[ "$seed" == 1001 ]]; then
            sleep 4
            printf 'UVM_ERROR @ 1: pool global stop\n' >"$log"
        else
            printf 'running\n' >"$log"
        fi
        while :; do sleep 1; done
        ;;
    final|commit_publish)
        # Summary-only error is caught after watcher stops.
        printf 'UVM_ERROR : 1\nUVM_FATAL : 0\nUVM Report Summary\n' >"$log"
        exit 0
        ;;
esac
printf 'TEST CASE PASSED\nUVM Report Summary\nUVM_ERROR : 0\nUVM_FATAL : 0\n$finish at simulation time 100\n' >"$log"

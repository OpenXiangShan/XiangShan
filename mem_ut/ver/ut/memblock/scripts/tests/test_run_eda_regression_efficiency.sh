#!/usr/bin/env bash
# 回归不得开启波形；验证默认精简打印、远端拒绝及旧编译能力的复用门禁。
set -euo pipefail
TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SCRIPT_DIR="$(cd "$TEST_DIR/.." && pwd)"
SIM_DIR="$(cd "$SCRIPT_DIR/../sim" && pwd)"
RUNNER="$SCRIPT_DIR/run_eda_regression.sh"
ROOT="$(mktemp -d "$SIM_DIR/.efficiency_runner_test.XXXXXX")"
MODE="fake_efficiency_$$"
trap 'rm -rf "$ROOT" "$SIM_DIR/$MODE"' EXIT
mkdir -p "$ROOT/bin"
ln -s "$TEST_DIR/fixtures/fake_ssh.sh" "$ROOT/bin/ssh"
fail() { printf 'FAIL: %s\n' "$*" >&2; exit 1; }
expect() {
    local name="$1" expected="$2" rc
    shift 2
    set +e
    "$RUNNER" --tc basicTest --seed 11 --dry-run --output-dir "$ROOT/$name/out" "$@" >"$ROOT/$name.log" 2>&1
    rc=$?
    set -e
    [[ "$rc" == "$expected" ]] || { cat "$ROOT/$name.log"; fail "$name rc=$rc expected=$expected"; }
}
expect defaults 0
grep -qx 'wave=0' "$ROOT/defaults/out/config.txt" || fail default_wave
grep -qx 'verbosity=UVM_NONE' "$ROOT/defaults/out/config.txt" || fail default_verbosity
expect debug 0 --debug
grep -qx 'wave=0' "$ROOT/debug/out/config.txt" || fail debug_wave
grep -qx 'verbosity=UVM_DEBUG' "$ROOT/debug/out/config.txt" || fail debug_verbosity
expect explicit_wave 2 --wave
expect wave_after_no_wave 2 --no-wave --wave
expect wave_before_no_wave 2 --wave --no-wave
expect plusarg_wave 2 --plusarg +gen_wave=rtl
expect plusarg_type 2 --plusarg +wave_type=fsdb
mkdir -p "$ROOT/cfg"
printf '+wave_type=fsdb\n' >"$ROOT/cfg/forbidden.cfg"
expect cfg_wave 2 --plus-file "$ROOT/cfg" --cfg forbidden
set +e
EDA_REGRESSION_RUN_TOKEN=policy_token "$RUNNER" --remote-worker \
    --ack "$ROOT/remote.ack" --rc "$ROOT/remote.rc" --token policy_token --job-id seed:11 \
    --operation compile --seed 11 --tc basicTest --ts virtual_base_sequence --cfg default \
    --cfg-hash 0000000000000000000000000000000000000000000000000000000000000000 \
    --mode "$MODE" --wave on >"$ROOT/remote.log" 2>&1
rc=$?
set -e
[[ "$rc" == 2 && ! -e "$ROOT/remote.ack" ]] || fail remote_wave
run_fake() {
    local name="$1" expected="$2" rc
    shift 2
    mkdir -p "$ROOT/$name/state"
    set +e
    PATH="$ROOT/bin:$PATH" EDA_REGRESSION_REMOTE_ENTRY="$TEST_DIR/fixtures/fake_remote_entry.sh" \
    EDA_REGRESSION_REMOTE_BOOTSTRAP=: FAKE_EDA_SCENARIO=delayed_pass \
    FAKE_EDA_OUTPUT_DIR="$ROOT/$name/out" FAKE_EDA_STATE_DIR="$ROOT/$name/state" FAKE_SIM_DIR="$SIM_DIR" \
        "$RUNNER" --tc basicTest --mode "$MODE" --seed 11 --jobs 1 --remote-host fakehost \
        --output-dir "$ROOT/$name/out" --probe-interval 1 "$@" >"$ROOT/$name.log" 2>&1
    rc=$?
    set -e
    [[ "$rc" == "$expected" ]] || { cat "$ROOT/$name.log"; fail "$name rc=$rc expected=$expected"; }
    if [[ "$expected" == 5 && -e "$ROOT/$name/state/entry.trace" ]]; then fail "$name launched worker"; fi
}
FP="$SIM_DIR/$MODE/exec/.eda_compile_fingerprint"
run_fake fresh 0 --compile
grep -qx 'wave=off' "$FP" || fail fingerprint_wave
grep -qx 'debug_access=r' "$FP" || fail fingerprint_debug
cp "$FP" "$ROOT/good_fp"
run_fake reuse 0 --no-compile
sed -i 's/^wave=off$/wave=on/' "$FP"
run_fake wave_capable_binary 5 --no-compile
cp "$ROOT/good_fp" "$FP"
sed -i 's/^debug_access=r$/debug_access=all/' "$FP"
run_fake full_access_binary 5 --no-compile
cp "$ROOT/good_fp" "$FP"
sed -i '/^debug_access=/d' "$FP"
run_fake unknown_access_binary 5 --no-compile
rm "$FP"
run_fake unverified_binary 5 --no-compile
printf 'PASS: no-wave controller/worker/cfg guards; quiet defaults; read-only fingerprint and reuse rejection\n'

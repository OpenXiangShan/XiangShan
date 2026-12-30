#!/usr/bin/env bash
set -euo pipefail
# Run from XiangShan root after SimTop elaboration (difftest-state.h).
: "${DRAMSIM3_HOME:?set to RLP DRAMsim3 worktree}"
base=${1:-$PWD/build/rlp-dpi}
mkdir -p "$base"
base=$(realpath "$base")
d=$(realpath "$DRAMSIM3_HOME")
g++ -std=c++17 -O2 -ffunction-sections -fdata-sections -DWITH_DRAMSIM3 \
  -DDRAMSIM3_CONFIG='""' -DDRAMSIM3_OUTDIR='""' -I"$d/src" -Idifftest/config \
  -Ibuild/generated-src -Idifftest/src/test/csrc/common -c difftest/src/test/csrc/common/ram.cpp -o "$base/ram.o"
for mode in 0 tag 1; do
  dir=$base/$mode
  mkdir -p "$dir"
  XS_RLP_QOS=$mode mill -i 'xiangshan[].test.runMain' top.EmitRlpDpiSmoke --target-dir "$dir" --split-verilog
  verilator --cc --exe --build -j 4 --top-module RlpDpiSmoke --Mdir "$dir/obj" \
    "$dir/RlpDpiSmoke.sv" "$dir/MemoryRequestHelper.v" "$PWD/scripts/rlp/dpi.cpp" \
    -LDFLAGS "-Wl,--gc-sections $base/ram.o $d/build/libdramsim3.a"
  "$dir/obj/VRlpDpiSmoke" "$d/configs/rlp-ddr4-2400-1ch.ini" "$dir" >"$dir/result.log"
  grep '^PASS DPI' "$dir/result.log"
done
diff <(grep '^PASS DPI' "$base/0/result.log") <(grep '^PASS DPI' "$base/tag/result.log")
python3 - "$base/1" <<'PY'
from pathlib import Path
import json,sys
p=Path(sys.argv[1]); stats=json.loads((p/'dramsim3qos_ch0.json').read_text())
assert [stats[str(i)]['accepted'] for i in range(4)] == [320,128,256,384], stats
r=json.loads((p/'dramsim3rlp_ch0.json').read_text())
assert r['rd_override'] > 0, r
print('PASS QoS counts and RD override', r)
PY

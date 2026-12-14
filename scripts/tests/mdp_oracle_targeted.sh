#!/usr/bin/env bash
set -euo pipefail

repo_root=$(git rev-parse --show-toplevel)
tmp_dir=$(mktemp -d "$HOME/.tmp/mdp-oracle-targeted.XXXXXX")
ref_so="$repo_root/ready-to-run/riscv64-nemu-interpreter-so"
emu="$repo_root/build/gsim-compile/emu"

clang++ -std=c++17 -O1 -DNUM_CORES=1 \
  -I"$repo_root/build/generated-src" -I"$repo_root/difftest/config" \
  -I"$repo_root/difftest/src/test/csrc/common" -I"$repo_root/difftest/src/test/csrc/difftest" \
  -I"$repo_root/src/main/resources/mdp_oracle" "$repo_root/scripts/tests/mdp_oracle_test.cpp" \
  -ldl -o "$tmp_dir/mdp-oracle-model-test"

for source in interrupt_vectored_timer.S atomic_amo.s partial_overlap_wait.S; do
  name=${source%.*}
  riscv64-linux-gnu-gcc -march=rv64ima_zicsr -mabi=lp64 -nostdlib -static \
    -Wl,-Ttext=0x80000000 -Wl,-e,_start -Wl,--build-id=none \
    -o "$tmp_dir/$name.elf" "$repo_root/scripts/tests/$source"
  riscv64-linux-gnu-objcopy -O binary "$tmp_dir/$name.elf" "$tmp_dir/$name.bin"
done

"$tmp_dir/mdp-oracle-model-test" "$ref_so"

for mode in 0 3; do
  cst_file="$tmp_dir/mode-$mode.cst"
  printf 'MdpOracleMode %s\n' "$mode" > "$cst_file"
  for workload in interrupt_vectored_timer atomic_amo partial_overlap_wait; do
    log="$tmp_dir/$workload-mode-$mode.log"
    "$emu" -i "$tmp_dir/$workload.bin" --diff="$ref_so" --cst-file="$cst_file" > "$log" 2>&1
    rg -q 'HIT GOOD TRAP' "$log"
    pass_pc=$(riscv64-linux-gnu-nm "$tmp_dir/$workload.elf" | awk '$3 == "pass_trap" {sub(/^0+/, "", $1); print $1}')
    rg -q "HIT GOOD TRAP at pc = 0x$pass_pc\\b" "$log"
    if rg -q 'HIT BAD TRAP|MDP_ORACLE ERROR:' "$log"; then
      exit 1
    fi
    rg -q "MDP_ORACLE mode=$mode " "$log"
    if [[ "$mode" == 0 ]]; then
      rg -q 'MDP_ORACLE mode=0 queries=0 known=0 dependencies=0 removed=0 added=0 checked_ref=0 checked_dut=0 resyncs=0 pc_unknown=0' "$log"
    else
      rg -q 'queries=[1-9][0-9]*' "$log"
    fi
    if [[ "$mode" == 3 && "$workload" == atomic_amo ]]; then
      rg -q 'resyncs=[1-9][0-9]*' "$log"
    fi
    rg 'HIT GOOD TRAP|MDP_ORACLE mode=' "$log"
  done
done

printf 'Targeted MDP oracle cases passed; logs: %s\n' "$tmp_dir"

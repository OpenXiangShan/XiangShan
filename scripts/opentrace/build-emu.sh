#!/usr/bin/env bash
set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
export NOOP_HOME=$(cd "$script_dir/../.." && pwd)
cd "$NOOP_HOME"
firtool_path=${FIRTOOL:-$(command -v firtool)}

make emu -j "${BUILD_JOBS:?Set BUILD_JOBS to the available physical core budget}" \
  IN_XSDEV_DOCKER=y CONFIG=DefaultConfig NUM_CORES=1 EMU_THREADS=1 \
  SIM_ARGS=--open-trace-demo \
  FIRTOOL="$firtool_path" \
  PGO_WORKLOAD="$NOOP_HOME/ready-to-run/coremark-2-iteration.bin" \
  PGO_MAX_CYCLE="${PGO_MAX_CYCLE:-30000}" PGO_BOLT=0 \
  LLVM_PROFDATA="${LLVM_PROFDATA:-llvm-profdata-19}"

test -x build/emu
test -s build/verilator-compile/pgo/default.profdata
sha256sum build/emu build/verilator-compile/pgo/default.profdata

#!/usr/bin/env bash
set -euo pipefail

if (( $# != 1 )); then
    printf 'Usage: %s NEW_OUTPUT_DIR\n' "$0" >&2
    exit 2
fi

source=$(cd "$(dirname "$0")" && pwd)
cross=${CROSS_COMPILE:-riscv64-linux-gnu-}
flags=(-mabi=lp64 -nostdlib -nostartfiles -static -Wl,-Ttext=0x80000000 -Wl,--build-id=none -Wl,-e,_start)
mkdir "$1"
cd "$1"

assemble() {
    local image=$1 program=$2 arch=$3
    shift 3
    "${cross}gcc" "-march=$arch" "${flags[@]}" "$@" "$source/$program.S" -o "$image.elf"
    "${cross}objcopy" -O binary "$image.elf" "$image.bin"
}

assemble stream data-prefetch rv64im_zicsr -DSTEP=64
assemble stride data-prefetch rv64im_zicsr -DSTEP=256
assemble l1-prefetch l1-prefetch rv64im_zicsr -fno-pie -Wl,--no-relax
for mode in DIRECT SUPPORTED TWO_STEPS LONG_CHAIN TWO_SOURCES TWO_SOURCES_RIGHT TWO_SOURCES_BOTH INDEPENDENT_REUSE; do
    assemble "$mode" lldp-dependency rv64im_zicsr "-D$mode"
done
assemble FP_PRODUCER lldp-dependency rv64imafd_zicsr -DFP_PRODUCER
assemble lldp-spatial lldp-spatial rv64im_zicsr_zicbom
assemble lldp-spatial-address lldp-spatial-address rv64im_zicsr_zicbom
assemble lldp-cold-chain lldp-cold-chain rv64im_zicsr_zicbom
assemble tp-replay tp-replay rv64im_zicsr
assemble tp-replay-cold tp-replay rv64im_zicsr_zicbom -DTP_COLD_TARGETS
assemble tp-full tp-replay rv64im_zicsr_zicbom -DTP_COLD_TARGETS -DTP_FULL_POOL
for mode in ACCESS_MEMORY ACCESS_MMIO; do
    assemble "$mode" tp-mmio rv64im_zicsr "-D$mode"
done
for permission in 0 1; do
    assemble "pmp-$permission" tp-pmp rv64im_zicsr_zicbom "-DPMP_DENY=$permission"
done
sha256sum -- ./*.bin > SHA256SUMS

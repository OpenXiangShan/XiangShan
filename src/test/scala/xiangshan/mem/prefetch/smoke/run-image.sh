#!/usr/bin/env bash
set -euo pipefail

if (( $# < 4 || $# > 5 )) || [[ $# == 5 && $5 != --prefetch-trace ]]; then
    printf 'Usage: %s EMULATOR NEMU TEST_BINARY NEW_RUN_DIR [--prefetch-trace]\n' "$0" >&2
    exit 2
fi
emu=$(realpath -e "$1")
ref=$(realpath -e "$2")
image=$(realpath -e "$3")
elf=$(realpath -e "${image%.bin}.elf")
cross=${CROSS_COMPILE:-riscv64-linux-gnu-}
mkdir -p "$(dirname "$4")"
mkdir "$4"
cd "$4"
trap 'status=$?; printf "%s\n" "$status" > exit.txt' EXIT
sha256sum "$emu" "$ref" "$image" "$elf" > inputs.sha256
"${cross}objdump" -d "$elf" > disassembly.txt

command=(timeout "${SMOKE_TIMEOUT:-120s}" stdbuf -oL -eL "$emu" -i "$image" --diff "$ref" -C 500000 --force-dump-result)
if timeout 5s "$emu" --help 2>&1 | grep -F -- --dramsim3-outdir >/dev/null; then
    command+=(--dramsim3-outdir "$PWD")
fi
if [[ ${5:-} == --prefetch-trace ]]; then
    command+=(--dump-select-db L1DataPrefetch --db-path prefetch.sqlite)
fi
printf '%q ' "${command[@]}" > command.txt
printf '\n' >> command.txt
status=0
"${command[@]}" > emu.log 2>&1 || status=$?
printf '%s\n' "$status" > emulator-exit.txt
(( status == 0 )) || exit "$status"

check_status=0
python3 - "$image" "${5:-}" > check.log 2>&1 <<'PY' || check_status=$?
import re
import sqlite3
import sys
from pathlib import Path

log = Path('emu.log').read_text(errors='replace')
if re.search(r'HIT BAD TRAP|Assertion failed|difftest mismatch', log, re.IGNORECASE):
    sys.exit('Emulator reported a bad trap, assertion failure or difftest mismatch')
match = re.search(r'HIT GOOD TRAP at pc = (0x[0-9a-fA-F]+)', log)
if not match or 'Difftest enabled.' not in log:
    sys.exit('Expected a success trap with difftest enabled')
pc = int(match[1], 16)
offset = pc - 0x80000000
code = Path(sys.argv[1]).read_bytes()
if offset < 4 or code[offset - 4:offset + 4] != bytes.fromhex('130500006b000000'):
    sys.exit(f'Trap {pc:#x} does not follow the success instruction')
if sys.argv[2] == '--prefetch-trace':
    path = Path('prefetch.sqlite')
    if not path.is_file():
        sys.exit('Missing prefetch.sqlite. Build the emulator with WITH_CHISELDB=1.')
    with sqlite3.connect('file:prefetch.sqlite?mode=ro', uri=True) as db:
        request = db.execute("SELECT 1 FROM sqlite_master WHERE name = 'L1DataPrefetchRequest0'").fetchone()
    if request is None:
        sys.exit('Prefetch request table is unavailable for this build')
print(f'Difftest passed at {pc:#x}')
PY
cat check.log
exit "$check_status"

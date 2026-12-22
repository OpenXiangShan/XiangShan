# Kunminghu V3 OpenTrace demo

This demo connects the core's instruction-trace interface to an OpenTrace
encoder, funnel and ATB bridge. OpenOCD configures the trace components over
the simulated JTAG DTM, DMI, Debug Module System Bus Access (SBA) and TileLink.
The simulator records accepted ATB transfers and the independent ROB
retirement stream. The decoder reconstructs and checks the ordered stream
of (PC, instruction bits, instruction size) tuples.

## Prepare the dependencies

Use a single-hart `DefaultConfig` build. From the XiangShan repository root,
initialize the pinned submodules and prepare the adjacent OpenTrace checkout.

```bash
export NOOP_HOME="$PWD"
proxychains -q git -c url.git@github.com:.insteadOf=https://github.com/ \
  submodule update --init --recursive
bash scripts/opentrace/prepare.sh
```

The preparation script uses OpenTrace revision
`6b6acd3a46359d0f9f603db28494f79ad3d1015a` from `wissygh/OpenTrace` and the
XiangShan-pinned difftest revision `ffc83021e3b3ea18139b93717468c96689ff1ff2`.
Mill expects the OpenTrace checkout at `../traceext-source/OpenTrace`, even
when building with the OpenTrace demo disabled. The two patches in `patches/`
adapt these revisions to the Kunminghu V3 integration and its JTAG transport.
The script checks the revisions and patch applicability before applying
changes. It can also be run again on already patched dependencies.

The tested environment uses Verilator 5.052, LLVM/Clang 19, firtool 1.149.0,
the XiangShan Mill/Chisel toolchain and Python 3. OpenOCD was built at revision
`6cd330fa2511e527387f65adea4225a0137b209d` with remote_bitbang and internal
Jim Tcl. For a fresh OpenOCD source checkout, initialize its submodules and run
`./bootstrap nosubmodule`, then configure with `--enable-remote-bitbang
--enable-internal-jimtcl --without-capstone`. Build and install OpenOCD in a
writable directory and provide its executable through `--openocd` below.

## Build and run

Set the appropriate Mill, Java and dependency-cache environment for the host.
Check physical CPU availability and memory before starting. Choose the build
job count and Verilator generation parallelism accordingly. The demo runs a
single-threaded Verilator emu with LLVM PGO, since the GSIM SimJTAG transport
does not implement the remote JTAG interface used here.

```bash
mill --no-server xiangshan.checkFormat
BUILD_JOBS=40 VERILATOR='verilator --verilate-jobs 8' \
  FIRTOOL=/path/to/firtool PGO_MAX_CYCLE=30000 \
  scripts/opentrace/build-emu.sh

python scripts/opentrace/run-demo.py ../traceext-source/logs/coremark-run \
  --openocd /path/to/openocd
```

Use a fresh output directory for each capture. `run-demo.py` creates a flash
hold loop, starts the emu, halts the hart and configures the trace CSR bank
through actual SBA transactions. It enables the encoder before resuming at
`0x80000000`, then stops at the CoreMark success breakpoint `0x80001ca0`.
After checking the exit argument, it disables and drains the encoder,
funnel and bridge in that order, checks loss counters, and resumes the
emulator to the good trap. It extracts actual ATB transfers and checks the
decoder against the ordered independent ROB retirement records, including
the ROB entry and encoder ingress group metadata.

| Component | Physical base address |
| --- | --- |
| Encoder | `0x20000000` |
| Funnel | `0x20010000` |
| ATB bridge | `0x20020000` |
| PIB control | `0x20030000` |
| SRAM sink control | `0x20040000` |

Use the 32-bit CSR accesses in `capture.json` and `sba-transactions.jsonl`
to inspect activation, enable and drain. The raw packet data is in
`trace.bin`, reconstructed instructions in `decoded-instructions.tsv`, and
reference instructions in `retired-instructions.tsv`. `core-groups.jsonl`
and `rob-entries.jsonl` retain the intermediate trace metadata. A successful
run has `capture.json` status `captured`, `comparison.json` status `passed`,
zero loss counters and no architectural trap packets during CoreMark.

Use `run-demo.py --check-only <output-directory>` to decode and compare an
existing capture. Use `--probe-only` to exercise JTAG, SBA, and the first
ATB transfer without running the full workload. The `--nemu-reference`
option accepts an independently captured compressed NEMU execution stream
for an additional comparison.

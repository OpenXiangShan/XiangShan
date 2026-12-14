# MDP oracle simulation

`MdpOracleConfig` adds a simulation oracle to `DefaultConfig`. It retains the
native caches, instruction fusion, ROB compression, SQ forwarding, address/data
readiness, and RAW recovery. It requires single-core GSIM or Verilator with normal
DiffTest and the pinned NEMU reference. PerfCCT, TraceRTL and LightSSS snapshots
are not supported together with this oracle.

Build with `CONFIG=MdpOracleConfig WITH_CONSTANTIN=1` and select one runtime mode
in a Constantin file passed as `--cst-file=<path>`:

| `MdpOracleMode` | Behavior |
| --- | --- |
| 0 | Native predictor; no functional lookahead |
| 1 | Suppress MDP address waiting; retain store-data waiting and RAW recovery |
| 2 | Remove native waiting only when every older live store has a known address and none overlaps the load |
| 3 | Replace native waiting with the youngest older live store that overlaps any load byte |

Mode 3 is the default for this configuration. `oracle_smb` is not implemented.
Modes 2 and 3 preserve native metadata when an address or binding is unknown.
Mode 3 supplies one producer, so partially overlapping stores can still require
normal RAW recovery.

The truth source is a private NEMU subprocess forked from the initialized,
committed DiffTest reference. Copy-on-write isolates its registers and RAM; it
executes a functional future in batches without supplying values to the DUT.
Scalar integer/floating loads and stores, including compressed instructions, use
pre-execution registers and Bare/Sv39/Sv48 translation. Misaligned accesses,
virtualized translation, unsupported memory instructions, CSR/device boundaries
and unavailable fetches stop annotation until a committed reference resync.

IBuffer acceptance assigns instruction IDs before fusion. Dispatch binds complete
ROB halves and logical SQ pointers. Redirects discard speculative bindings and
reuse the cached functional future. The load S0 query overrides both the SQ
request and downstream wait metadata; the existing SQ address-replay path applies
the answer. The oracle does not gate first issue in the instruction queue.

Retirement checks functional addresses against the normal reference and observed
DUT addresses. A mismatch terminates the run. The final `MDP_ORACLE` line reports
queries, known answers, dependencies, waits removed/added, checked addresses,
resyncs and PC-binding misses. Check these counters when interpreting a score;
unknown or boundary regions run with native prediction.

After elaboration, the focused host test uses the generated DiffTest ABI and the
pinned NEMU:

```sh
clang++ -std=c++17 -O1 -DNUM_CORES=1 \
  -Ibuild/generated-src -Idifftest/config \
  -Idifftest/src/test/csrc/common -Idifftest/src/test/csrc/difftest \
  -Isrc/main/resources/mdp_oracle scripts/tests/mdp_oracle_test.cpp \
  -ldl -o "$HOME/.tmp/mdp-oracle-model-test"
"$HOME/.tmp/mdp-oracle-model-test" "$PWD/ready-to-run/riscv64-nemu-interpreter-so"
```

This checks SQ wrap/byte overlap/unknown fallback, compressed-half squash,
negative store offsets, real NEMU lookahead and parent-state isolation, and page
translation. Full-core DiffTest remains necessary for the pipeline integration.

After building `MdpOracleConfig`, run `scripts/tests/mdp_oracle_targeted.sh` for
the interrupt-boundary, LR/SC and AMO resynchronization, and partial-overlap
wait cases in native and wait modes. The timer case checks vectored entry,
register preservation, handler progress, and `mret` return under DiffTest.
The workloads pass `a0` to XSTrap. The script also checks that the terminal PC
matches the ELF's `pass_trap` symbol so a failure-path trap cannot pass the suite.

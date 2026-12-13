# Performance CI: GSIM host threads and contiguous placement

Based on XiangShan `origin/feat/looppoint-multicore-wse` (`f0391ddd19`) and its
pinned DiffTest (`e277b1cb7`). This is a local integration patch, not a deployed CI run.

## Inputs

`perf-trigger.yml` exposes `gsim_threads` (default **8**, 1 selects the serial
emitter), independently of `num_cores` (simulated harts). `gsim_bin` optionally
selects a compatible compiler. The default MT compiler comes from `GSIM_MT_BIN`
or the local `gsim-cptopdown-dirty-chunk` installation. The serial default remains
the previous reset/printf optimized tool. `--threads` must match the width used
when generating the model; this is not a dynamic runtime resize.

Reusable `perf-build.yml` exports `GSIM_THREADS`; `perf-run.yml` must receive the
same value. Trigger, nightly and weekly call chains propagate that output.
Result names contain `-gsim-tN` to prevent collisions with serial artifacts.

## Build and PGO

Workflow-owned tools are extracted from `github.workflow_sha`, even when building
another hardware commit. Preparation patches only the selected checkout's known
`difftest/gsim.mk` and `gsim.cpp`, retains their original files, and fails closed
for an unsupported source layout. No shared skill or scheduler is edited.

The shared native generator and upstream `scripts/xiangshan.py` retain ownership
of generation, O3 compilation, native Make BOLT optimization and final validation.
A small adapter changes only the per-hart trainer to understand host thread
width. Each training EMU gets its own contiguous N-core block; the active/parked
hart checks and original BOLT/static validators remain mandatory. The installed
BOLT tool path and runtime library are selected explicitly.

The old serial reset-chunk probe is not used for this MT compiler: its reset
chunking exists only in the MT emitter. printf64 is retained. No counters are
removed. ChiselDB recording remains controlled by the existing workflow inputs.

`gsim-thread-contract.json` binds the actual generated width, compilation flags,
PGO runtime width/affinity and final EMU hash. A requested 8-thread run rejects a
16-thread or serial artifact rather than silently changing its environment.

## Runtime placement

SPEC directly reuses the existing Verilator scheduling path: native
`perf_trigger --threads N` allocates a consecutive CPU-number window and launches
`numactl -m <node> -C <start>-<end> emu-gsim ...`. No extra SPEC launch wrapper,
core allocator, or per-checkpoint lock/admission layer is installed. Before
scheduling, the run workflow validates the requested width against the build
manifest and final EMU hash. The model constructor sets `GSIM_THREADS` to its
compiled width when absent (including remote SSH launches), rejects a conflicting
value, and uses dense execution with automatic affinity inside the inherited
mask. Thus SSH environment forwarding is not required.

The existing scheduler assumes physical cores occupy the first contiguous CPU
IDs; it does not prove that mapping on arbitrary machines. Verify the target
runner topology before treating eight consecutive CPU IDs as eight distinct
physical cores. SPEC deliberately retains this existing scheduler policy rather
than implementing a second scheduler.

LoopPoint/full ROI does not use `perf_trigger`, so it retains the contiguous
physical-core helper before every EMU; frozen ROIperf tools and W/S/E/profile
hashes remain unchanged. Both checking and no-diff ROI modes retain their existing
boundary contracts. This helper (also used during PGO training) prefers one L3
domain, checks CPU usage and physical-core occupancy, respects affinity and
readable cgroup-v2 root CPU/memory limits, and holds per-physical-core locks until
its child exits. Locks coordinate this user's launchers, not unrelated host
controllers. Lack of an eligible block waits with a bound, then fails; there is
no scattered-core fallback. Placement receipts apply to PGO and LoopPoint, not
the native SPEC scheduler.

LoopPoint `workers=-1` now queues the whole selected task set but bounds active
jobs by physical CPUs divided by N and by available memory. `workers` counts
EMU processes, not model threads or simulated harts.

## Validation and limits

```sh
python3 -m unittest discover -s .github/tests -p 'test_gsim_mt_ci.py' -v
GSIM_MT_TEST_BIN=/path/to/mt-capable/gsim \
  python3 -m unittest discover -s .github/tests -p 'test_gsim_mt8_smoke.py' -v
```

The opt-in smoke generates a register/reset/printf circuit twice, compiles and
runs serial and MT8 versions, checks the actual `/proc/self/task` count and
consecutive physical placement, and compares output byte for byte. Unit tests
cover topology rejection, width/hash mismatches, source preparation, actual
native-generator adaptation, shell parsing and workflow propagation.

These tests do **not** prove full XiangShan MT correctness. A separate MT16
Zhujiang SPEC diagnostic still has an unresolved differential mismatch; a
same-RTL serial control is running separately. Do not claim a successful full
SPEC/LoopPoint run, a fix to that mismatch, or a performance speedup based on
this integration alone. Fork/FST is not enabled by this patch. No workflow is
submitted, pushed, or triggered by the local tests.

## Concise ROI progress display

LoopPoint/full-ROI console updates show only the event, execution node, total,
launched, finished and failed counts, plus the case ID for launch/completion.
Completion displays the runner's `host_wall_seconds` (wall time, not target
simulation time); absent timing evidence displays unknown instead of an estimate.
An individual execution completion is explicitly pending receipt validation. The
final line uses authoritative invalid/duplicate receipt failures and batch wall
time; blocked and missing cases are shown when nonzero. Detailed queued-case
paths, PID evidence, receipts and validation rows remain in `progress.jsonl` and
other artifacts rather than being repeated on the console. This changes the
local ROI reporter only, not shared SPEC scheduling or an external notification
service. `python3 -m unittest discover -s .github/tests -p test_roi_ci_progress.py -v`
checks the concise console and retained journal evidence.

# ICache DUT test helpers

Each `test_` function describes a hardware scenario. Keep its steps easy to
follow in this order when practical:

1. Declare the intended coverage bins with `funcov_bins` when the scenario has
   explicit bin targets. Keep parameter-specific targets on `pytest.param`.
2. Prepare the instruction stream, DUT state, and observers.
3. Apply the scenario stimulus and advance the DUT with bounded waits.
4. Check the hardware behavior, checker errors, and intended coverage evidence.
5. Restore changed test inputs in a fixture teardown or `finally` block.

Every directed DUT test module uses `DirectedDutCase` from `case_framework.py`
for initialization, cycle capture, bounded waits, and final error checking. The
scenario module supplies its own stimulus and assertions. A unit contract test
checks that each `test_*.py` module in this directory constructs the shared
framework.

The directed and randomized DUT tests share the following helpers.

| Module | Responsibility |
| --- | --- |
| `case_framework.py` | Shared directed-test initialization, capture lifecycle, bounded waits, and clean-state checking |
| `support.py` | Startup plans, basic cache controls, PrefetchPipe probes and transaction tracking, and the single-block check shared by P01 and P02 |

Use `tests.py.support.instructions` for instruction encoding and the existing
Frontend APIs for startup, bounded waits, and seed replay. Keep program
layouts, random parameters, residency preparation, capture timing, and
scenario-specific assertions in the owning `test_*.py` file. Local helpers can
name individual steps in a long test. Extract a shared check when several tests
need to maintain the same hardware rule.

P03 trains a loop of short taken blocks. For HH, software prefetch warms the
target lines, and a delayed demand refill gives the BPU time to build a
prediction backlog. For MM, a component fence clears the trained loop's
cache lines before the target request. Both cases check the two FTQ identities
in one WayLookup write and count PrefetchPipe-to-MissUnit handshakes for the
shared line. The case evidence records the actual bank ranges and set parity
from the accepted pair.

The generic DUT layer at `tests/py/support/dut_support.py` owns cycle-limit
parsing, cached DUT signal lookup, and bounded polling/waits. It has no
dependency on ICache or coverage. Recorder-based snapshots remain separate
from direct live-pin reads. `run_until` returns a boolean and performs a final
predicate check, including for a zero-cycle window. `wait_until` raises an
exception if the condition times out.

Use `env.runtime.frontend_init.initialize_frontend` with a `FrontendInitConfig`
plan. Keep program images and agent settings in the test that needs them.
ICache scenarios can use `make_program_init_config` to assemble the plan.
The common executor owns `before_reset`, `before_release`, and `after_reset`,
and records each step's phase and start/end cycle in `env.init_result.steps`.

```python
import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.icache.directed_dut.support import CACHEABLE_BASE, build_nop_program, make_program_init_config

@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
def test_example(env):
    config = make_program_init_config(
        env.config,
        reset_vector=CACHEABLE_BASE,
        images=(ProgramImage(build_nop_program(), CACHEABLE_BASE),),
        icache_parameters={"hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0, "seed": 0x6219},
    )
    initialize_frontend(env, config)
    # Register observers at the scenario's required sampling boundary.
    # Apply stimulus, wait for behavior, and assert the coverage evidence.
```

`make_program_init_config` defaults to clearing the monitor and setting the
expected PC in `after_reset`. Pass `after_reset=()` to preserve existing evidence
or provide an ordered tuple for a different post-reset sequence. A direct
`FrontendInitConfig` has an empty `after_reset` unless the test supplies steps.

Runtime program loads, translation changes, agent reconfiguration and retraining
continue to use `run_initialization_steps`; they must not add a hardware reset.
Call the common executor explicitly and keep observer registration separate
from startup configuration. Unit tests exercise the plans, public initialization
steps and runtime helpers directly.

Build ordinary NOP payloads with `support.build_nop_program`.

Existing fixture defaults and per-test `defer` markers are preserved. A test
using fixture startup must preserve its reset and observer boundaries when
changing preparation steps, and validate behavior changes with the DUT.
Do not make this directory deferred by default while existing tests rely on
fixture startup followed by runtime-only loading. Preserve observer boundaries
and any explicit loader `step_cycles`.

Keep the dependency direction as `test scenario -> local ICache support ->
shared environment/generic DUT support`. Do not import test modules from
another testcase directory or call their `test_` functions as helpers. The
generic layer must not import an ICache module. Unit tests can import the
owning DUT test module to probe local flow contracts and must patch that actual
owner. An integration test may compose stage-specific
snapshot and match predicates from its sibling scenarios when those predicates
are the evidence under test; those scenario modules are not general support.
A single scenario may target bins from more than one ICache block.

Random scenario identifiers retain their original strings because they feed
seed derivation and replay metadata; those strings are not module dependencies.

When editing a test, preserve its pytest node ID, parameter cases, markers,
stimulus timing, and failure conditions unless the change explicitly intends
to alter test behavior. `funcov_closure_pending` tests are excluded by the
normal regression runner and exercised by its separate reachability mode.

### BPU flush reachability

The BPUFL reachability cases exercise real predictor corrections through
FrontendTop. With the current prediction pipeline, a newly predicted block
can reach PrefetchPipe S0 during BPU S2, and S1 during BPU S3. MainPipe first
requires a matching WayLookup record. The second block of a paired request
must also have passed the FTQ point of no return. These timing constraints
restrict the combinations of a flush boundary and the active requests.
Use the recorded candidate/qualified-hit counters to diagnose missing
combinations. An ITLB exception makes PrefetchPipe enqueue a single block
and disables later WayLookup writes, so the exception pointer remains at
the tail until cleanup.

The directed cases check these ordering constraints against the sampled FTQ
and ICache state. The cases record the combinations excluded by the current
Frontend architecture, the qualified functional hits, and the remaining
reachability requirements. Missing feasible combinations retain the
`funcov_closure_pending` marker. All stimulus uses FrontendTop program,
predictor controls and external agent interfaces.

The BPUFL-007 closure workload trains returns on a separate instruction
page and invalidates its translation while fetching the caller chain.
Separate backend-pressure workloads exercise the WayLookup enqueue wait.
For BPUFL-010, cold translations and delayed demand refills preserve a
single WayLookup record across an FTQ generation boundary. Both cases
check the sampled owner identity, the correction edge, and subsequent
pipeline or queue progress.

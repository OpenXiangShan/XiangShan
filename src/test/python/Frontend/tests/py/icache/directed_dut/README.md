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
| `support.py` | Startup plans, program builders, software prefetch controls, and cache residency preparation |
| [`common/prefetchpipe.py`](../common/prefetchpipe.py) | PrefetchPipe signal sampling, transaction matching, and P01–P03 checks |

Shared instruction encoders live in `tests.py.support.instructions`. Keep
scenario-specific stimulus, timeout evidence, and assertions in their owning
test modules. P01–P03 use the same preparation and checks in their directed
and randomized runs.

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

All explicit startup uses `env.runtime.frontend_init.initialize_frontend` with
a plan from `support.py`. Plan factories only construct configuration: they
do not receive an env, access the DUT, register observers, or advance time.
The common executor owns `before_reset`, `before_release`, and `after_reset`,
and records each step's phase and start/end cycle in `env.init_result.steps`.

```python
import pytest

from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.icache.directed_dut.support import CACHEABLE_BASE, make_cacheable_init_config

@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
def test_example(env):
    initialize_frontend(
        env, make_cacheable_init_config(env.config, CACHEABLE_BASE, latency=8)
    )
    # Register observers at the scenario's required sampling boundary.
    # Apply stimulus, wait for behavior, and assert the coverage evidence.
```

Use `make_cacheable_init_config` to load a cacheable NOP stream and
`make_program_init_config` for scenario-owned images and agent parameters.
The default `after_reset` explicitly clears the monitor and sets the expected
PC. Pass `after_reset=()` to preserve existing evidence or provide an ordered
tuple for a different post-reset sequence. The generic `initialize_frontend`
preserves errors and accumulated coverage.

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

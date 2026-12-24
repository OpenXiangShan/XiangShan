"""Native IFU fixtures for address boundary checks."""

from env.funcov.toffee_runtime import create_toffee_runtime
from tests.py.jiabowen.test_ifu_compact_functional_coverage import (
    _PREFIX, _make_recorder, _set_ifu_output,
)


_LOW = 0x1000


def _output(dut, pc, **kwargs):
    _set_ifu_output(dut, [(0, pc, 0x13, 0, 1, 0, 3, 0)],
                    s2_fetch_block_start_pc=pc, **kwargs)
    dut.set(_PREFIX + "s2_fetchBlock_0_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 0)
    dut.set(_PREFIX + "s2_icacheMeta_0_exception_value", kwargs.get("exception_type", 0))
    dut.set(_PREFIX + "s2_icacheMeta_1_exception_value", 0)


def _runtime(tmp_path):
    hub, env, dut, _ = _make_recorder(tmp_path)
    _output(dut, _LOW)
    runtime = create_toffee_runtime(hub, hub.toffee_sink)
    model = next(m for m in runtime.cycle_models if type(m).__name__ == "IfuCfvecToffeeCoverage")
    dut.set("reset", 1)
    _cycle(hub, env, model, 0)
    dut.set("reset", 0)
    return hub, env, dut, model


def _cycle(hub, env, model, cycle):
    hub.begin_cycle_snapshot(cycle)
    hub.on_cycle(cycle, env)
    model.on_cycle(cycle)

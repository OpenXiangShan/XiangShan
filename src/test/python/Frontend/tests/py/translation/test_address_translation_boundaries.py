"""High GPA fault retained under backpressure, then flushed by trap recovery."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.support.address_boundaries import (
    boundary_witness, _prepare, _finish_fault, _redirect, _check_translation, _RECOVERY,
)
from tests.py.support.dut_support import wait_until

pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.funcov_tps("TP-F62B65B788F5")
def test_high_gpa_fault_backpressure_and_recovery(env, boundary_witness):
    edge = 1 << 50
    fault_address = edge + 0x20
    assert _RECOVERY >> 12 != fault_address >> 12
    assert _RECOVERY & 0xFFF != fault_address & 0xFFF
    witness, _ = _prepare(env, boundary_witness, "g48", edge - 112, pressure=True)
    wait_until(env, lambda: len([r for r in witness.held if r["gpa"] == fault_address]) >= 3,
               max_cycles=4000, label="held high-GPA fault", diagnostics=witness.diagnostics)
    held = [r for r in witness.held if r["gpa"] == fault_address]
    assert all(not r["flush"] and r["way_valid"] and r["way_gpa"] == fault_address for r in held), held
    assert len({r["ftq"] for r in held}) == 1, held
    assert [r["cycle"] for r in held[-3:]] == list(range(held[-1]["cycle"] - 2, held[-1]["cycle"] + 1))
    env.backend_model.set_can_accept(1)
    _finish_fault(env, witness, "g48", fault_address, fault_address, cross=False)
    write_cursor = len(witness.gpa_writes)
    _redirect(env, witness, fault_address, _RECOVERY, trap=True)
    wait_until(env, lambda: bool(witness.target_deliveries(_RECOVERY)), max_cycles=4000,
               label="legal GPA after exception recovery", diagnostics=witness.diagnostics)
    _check_translation(witness, _RECOVERY, 0)
    assert all(not r["exception_bits"] for r in witness.target_deliveries(_RECOVERY))
    assert not witness.gpa_writes[write_cursor:], witness.gpa_writes[write_cursor:]
    assert not env.get_errors()

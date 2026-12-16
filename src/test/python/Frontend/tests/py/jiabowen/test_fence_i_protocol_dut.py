from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.sequences import LoadProgramSequence


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x80000000


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fence_i_transaction_drives_redirect_and_checks_icache_observation(env) -> None:
    LoadProgramSequence(
        image=ProgramImage(payload=(0x00000013).to_bytes(4, "little") * 32, base_addr=_BASE),
        step_cycles=0,
    ).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)
    env.step(2)

    transaction = env.issue_fence_i(
        transaction_id="fence-i-dut-contract",
        target_pc=_BASE,
        timeout_cycles=8,
    )
    state = env.wait_fence_i(transaction, max_cycles=8)

    assert state["state"] == "completed"
    checker_record = env.fence_i_checker.completed_record(transaction.transaction_id)
    assert checker_record is not None
    assert checker_record["fencei_drive_cycle"] < checker_record["redirect_drive_cycle"]
    assert checker_record["fencei_input_cycle"] == checker_record["fencei_drive_cycle"] + 1
    assert checker_record["fencei_internal_cycle"] == checker_record["fencei_input_cycle"] + 1
    assert checker_record["redirect_input_cycle"] == checker_record["redirect_drive_cycle"] + 1
    assert checker_record["redirect_internal_cycle"] == checker_record["redirect_input_cycle"] + 1
    assert checker_record["observed_cycle"] == checker_record["redirect_internal_cycle"]
    assert checker_record["top_fencei"] == 1
    assert checker_record["icache_fencei"] == 1
    assert checker_record["backend_redirect_valid"] == 1
    assert checker_record["ftq_backend_redirect_valid"] == 1
    assert checker_record["icache_redirect_flush"] == 1
    assert checker_record["redirect_flush_proven_by_ftq_contract"] is True
    assert checker_record["errors"] == []
    assert env.get_errors() == []

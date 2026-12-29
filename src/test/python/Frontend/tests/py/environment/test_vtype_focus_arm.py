"""Offline VPI doubles only. No DUT fixtures or simulation."""
from pathlib import Path
from types import SimpleNamespace

import pytest

from tests.py.vtype.focus_arm import FocusArm, command_for, target

_FILE = Path(__file__).resolve().parents[1] / "vtype/test_vector_vtype_dut.py"


def _node(spacing, sequence="multiple_imm"):
    block = "separate_fetch_blocks" if spacing else "same_fetch_block"
    name = f"test_vector_vtype_instruction_order[{sequence}-{block}-frontend_init_config0]"
    return SimpleNamespace(name=name, path=_FILE, callspec=SimpleNamespace(
        params={"sequence": sequence, "spacing": spacing}))


def _records(spacing=0, gap=0, page=7):
    base = 0x80000000 + (page << 12)
    node = f"tests/py/vtype/test_vector_vtype_dut.py::{_node(spacing).name}"
    return [
        dict(testcase_nodeid=node, scenario_label=f"instruction_order/multiple_imm/{spacing}",
             parameters={"pc": base}),
        dict(testcase_nodeid=node, scenario_label=f"order/multiple_imm/{spacing}", parameters={
            "sequence": "multiple_imm", "spacing_class": spacing, "initial_gap": 16,
            "instruction_spacing": gap, "program": [0x13] * (20 + 3 * gap),
            "focus_pcs": [base + 68, base + 72 + 4 * gap, base + 76 + 8 * gap],
        }),
    ]


class _Pin:
    def __init__(self, width):
        self.width, self.value = width, 0

    def W(self):
        return self.width

    def ImmSet(self, word):
        self.value = word

    def IsVPIBinded(self):
        return True


def _env(spacing=0, gap=0):
    pins = {
        "Frontend.u_frontend_vtype_funcov.focus_command": _Pin(11),
        "Frontend.u_frontend_vtype_funcov.focus_result": _Pin(2),
        "Frontend.inner_ibuffer.reset": _Pin(1),
    }
    dut = SimpleNamespace(reset=SimpleNamespace(value=1),
                          GetInternalSignal=lambda name, use_vpi: pins[name] if use_vpi else None)
    return SimpleNamespace(dut=dut, random_scenario_records=_records(spacing, gap))


@pytest.mark.parametrize("spacing", [0, 16])
def test_only_two_directed_nodes(spacing):
    node = _node(spacing)
    assert target(node) == spacing
    for name in ("plain_vsetvl_plain", "imm_then_vsetvl", "vsetvl_then_imm", "multiple_imm_extra"):
        assert target(_node(spacing, name)) is None
    node.name += "-stress"
    assert target(node) is None
    node = _node(spacing)
    node.path = _FILE.with_name("other.py")
    assert target(node) is None
    node = _node(spacing)
    node.callspec.params["sequence"] = "other"
    assert target(node) is None


@pytest.mark.parametrize("spacing,gap,result", [(0, 0, 1), (16, 16, 2), (16, 31, 2)])
def test_one_arm_and_no_reentry_during_stress(spacing, gap, result):
    env = _env(spacing, gap)
    w = FocusArm(env, spacing)
    w.falling(0)
    env.dut.reset.value, w.ib_reset.value = 0, 1
    w.falling(1)
    assert w.command.value == 0
    w.ib_reset.value = 0
    w.falling(2)
    assert w.command.value == 0x400 + 7 * 32 + gap
    w.result.value = result
    w.falling(3)
    w.verify()
    w.result.value = 0
    for cycle in range(4, 15):
        w.falling(cycle)
        assert w.command.value == 0
    w.close()
    assert w.command.value == 0


@pytest.mark.parametrize("fault", ["missing", "duplicate", "mismatch", "gap", "pc", "page", "layout", "node"])
def test_bad_records_cannot_arm(fault):
    records = _records()
    order = records[1]["parameters"]
    if fault == "missing":
        records.pop()
    elif fault == "duplicate":
        records.append(records[1])
    elif fault == "mismatch":
        order["sequence"] = "other"
    elif fault == "gap":
        order["instruction_spacing"] = 16
    elif fault == "pc":
        order["focus_pcs"][2] += 4
    elif fault == "page":
        records[0]["parameters"]["pc"] += 4096 * 32
    elif fault == "layout":
        order["program"].pop()
    elif fault == "node":
        records[0]["testcase_nodeid"] += "-extra"
    with pytest.raises(AssertionError):
        command_for(records, 0)


@pytest.mark.parametrize("fault", ["missing_ack", "wrong_ack", "reset", "no_reset", "bad_record"])
def test_no_silent_fallback_or_leaked_command(fault):
    env = _env()
    w = FocusArm(env, 0)
    if fault != "no_reset":
        w.falling(0)
    if fault == "bad_record":
        env.random_scenario_records.clear()
    env.dut.reset.value = 0
    w.falling(1)
    env.dut.reset.value = int(fault == "reset")
    w.result.value = 2 if fault == "wrong_ack" else 0
    w.falling(2)
    with pytest.raises(AssertionError):
        w.verify()
    w.close()
    assert w.command.value == 0


def test_missing_vpi_pin_and_bad_deposit_fail_closed():
    env = _env()
    env.dut.GetInternalSignal = lambda name, use_vpi: None
    with pytest.raises(AssertionError):
        FocusArm(env, 0)
    w = FocusArm(_env(), 0)
    w.command = SimpleNamespace(ImmSet=lambda word: None, value=0)
    with pytest.raises(AssertionError, match="readback"):
        w.write(0x400)


def test_scalar_reset_and_closed_callback_in_reused_process():
    env = _env()
    env.dut.GetInternalSignal("Frontend.inner_ibuffer.reset", True).width = 0
    first = FocusArm(env, 0)
    first.falling(0)
    env.dut.reset.value = 0
    first.falling(1)
    assert first.command.value
    first.close()
    env.dut.reset.value = 1
    env.random_scenario_records = _records(16, 23)
    second = FocusArm(env, 16)
    second.falling(2)
    env.dut.reset.value = 0
    second.falling(3)
    first.falling(3)
    assert second.command.value == 0x400 + 7 * 32 + 23
    second.result.value = 2
    second.falling(4)
    second.verify()
    second.close()


@pytest.mark.parametrize("bad_width", [0, 1, 10, 12])
def test_wrong_width_never_deposits(bad_width):
    env = _env()
    pin = env.dut.GetInternalSignal("Frontend.u_frontend_vtype_funcov.focus_command", True)
    pin.width, pin.value = bad_width, 99
    with pytest.raises(AssertionError):
        FocusArm(env, 0)
    assert pin.value == 99

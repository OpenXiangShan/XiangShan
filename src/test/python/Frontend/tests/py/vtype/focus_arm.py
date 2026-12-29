"""Opt-in pytest plugin for the staged 006/007 VCS coverage unit only."""

from pathlib import Path
import os

import pytest


_TARGET = Path(__file__).with_name("test_vector_vtype_dut.py").resolve()
_INSTANCE = "Frontend.u_frontend_vtype_funcov."
_NAMES = {
    0: "test_vector_vtype_instruction_order[multiple_imm-same_fetch_block-frontend_init_config0]",
    16: "test_vector_vtype_instruction_order[multiple_imm-separate_fetch_blocks-frontend_init_config0]",
}


def target(node):
    if Path(node.path).resolve() != _TARGET:
        return None
    params = getattr(getattr(node, "callspec", None), "params", {})
    spacing = params.get("spacing")
    if params.get("sequence") != "multiple_imm" or node.name != _NAMES.get(spacing):
        return None
    return spacing


def command_for(records, spacing):
    """Use the two existing scenario records. Never infer a test from opcodes."""
    node = f"tests/py/vtype/test_vector_vtype_dut.py::{_NAMES[spacing]}"

    def unique(label):
        matches = [r for r in records if r["scenario_label"] == label]
        assert len(matches) == 1 and matches[0]["testcase_nodeid"] == node, label
        return matches[0]["parameters"]

    base = unique(f"instruction_order/multiple_imm/{spacing}")["pc"]
    order = unique(f"order/multiple_imm/{spacing}")
    assert order["sequence"] == "multiple_imm" and order["spacing_class"] == spacing
    assert 0x80000000 <= base < 0x80020000 and base % 4096 == 0
    gap = order["instruction_spacing"]
    assert order["initial_gap"] == 16 and (gap == 0 if spacing == 0 else 16 <= gap <= 31)
    indices = [17, 18 + gap, 19 + 2 * gap]
    assert order["focus_pcs"] == [base + 4 * index for index in indices]
    assert len(order["program"]) == 20 + 3 * gap and order["program"][indices[1]] == 0x13
    return (1 << 10) | (((base - 0x80000000) >> 12) << 5) | gap


class FocusArm:
    """One low-to-high command per target, retired on acknowledgement or teardown."""

    def __init__(self, env, spacing):
        self.env = env
        self.spacing = spacing
        self.closed = self.reset_seen = self.sent = self.ack = False
        self.error = None

        def pin(path, width):
            signal = env.dut.GetInternalSignal(path, use_vpi=True)
            assert signal is not None and signal.IsVPIBinded(), path
            # xspcomm may represent a single scalar with W() == 0.
            assert signal.W() in ((0, 1) if width == 1 else (width,)), path
            return signal

        self.command = pin(_INSTANCE + "focus_command", 11)
        self.result = pin(_INSTANCE + "focus_result", 2)
        self.ib_reset = pin("Frontend.inner_ibuffer.reset", 1)
        self.write(0)

    def write(self, word):
        self.command.ImmSet(word)
        assert int(self.command.value) == word, "coverage command VPI readback failed"

    def falling(self, cycle):
        if self.closed or self.ack or self.error is not None:
            return
        try:
            if int(self.env.dut.reset.value) or int(self.ib_reset.value):
                assert not self.sent, "reset during focus"
                self.reset_seen = True
                return
            if not self.sent:
                assert self.reset_seen and int(self.result.value) == 0, "no clean reset before focus"
                self.write(command_for(self.env.random_scenario_records, self.spacing))
                self.sent = True
                return
            result = int(self.result.value)
            if result:
                assert result == (1 if self.spacing == 0 else 2), "wrong SV first-presentation class"
                self.write(0)
                self.ack = True
        except Exception as exc:
            # Clock bridges can defer callback exceptions. Keep the failure for teardown.
            self.error = exc
            self.close()

    def verify(self):
        if self.error is not None:
            raise self.error
        assert self.sent and self.ack, "missing VType focus acknowledgement"

    def close(self):
        self.closed = True
        self.write(0)


@pytest.fixture(autouse=True)
def _vtype_focus_window(request):
    spacing = target(request.node)
    if (spacing is None or os.getenv("TB_FRONTEND_SIM", "").strip().lower() != "vcs"
            or os.getenv("TB_ENABLE_DUT_TESTS") != "1"):
        yield
        return
    env = request.getfixturevalue("env")
    window = FocusArm(env, spacing)
    try:
        env.dut.StepFal(window.falling)
        yield
        window.verify()
    finally:
        window.close()

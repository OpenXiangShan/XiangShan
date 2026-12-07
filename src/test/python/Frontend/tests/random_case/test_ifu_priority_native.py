"""Exercise native sampling with independent per-edge probe values."""
from types import SimpleNamespace

import pytest

from .ifu_priority import ExceptionType
from .ifu_priority_native import NativeCollector, aliases, inventory_paths, probe_names


_PC = 0x80000000
_OWNER = (0, 63)
_NEXT = (1, 0)


def _fetch(stage, block, ftq, pc, size, taken=0):
    flag, index = ftq
    base = f"{stage}_fetchBlock_{block}_"
    return {base + field: value for field, value in {
        "valid": 1, "ftqIdx_flag": flag, "ftqIdx_value": index,
        "startVAddr_addr": pc >> 1, "size": size, "takenCfiOffset_valid": taken,
    }.items()}


def _lane(lane, ftq, pc, offset):
    return {
        f"s2_alignedInstrPcVec_{lane}_addr": pc >> 1,
        f"io_toIBuffer_bits_ftqPtr_{lane}_flag": ftq[0],
        f"io_toIBuffer_bits_ftqPtr_{lane}_value": ftq[1],
        f"io_toIBuffer_bits_instrEndOffset_{lane}_offset": offset,
    }


def _edges(two=False, stall=False):
    faults = 0 if two else 5
    frames = [{"reset": 1}, {}, {}, {}, {}]
    source, middle, delivery, wb = frames[1:]
    source.update(s0_fire=1, io_fromICache_req_valid=1, io_fromICache_req_ready=1)
    middle.update(s1_valid=1, s1_fire=1)
    delivery.update(s2_valid_valid=1, wbEnable=1, io_toIBuffer_valid=1,
                    s2_icacheMeta_0_exception_value=faults)
    if not stall:
        delivery.update(s2_fire=1, io_toIBuffer_ready=1)
    wb.update(wbValid=1)
    middle["s1_icacheMeta_0_exception_value"] = faults
    source["s1_firstICacheData"] = 0xFFFFFFFF  # prior register contents at S0 accept
    middle["s1_firstICacheData"] = 0x00010001 if two else 0x00010000
    middle["s1_secondICacheData"] = 1 << 32
    delivery.update(
        io_toIBuffer_bits_valid=7 if two else 1,
        io_toIBuffer_bits_enqEnable=7 if two else 1,
        io_toIBuffer_bits_exceptionType_value=faults,
        io_toIBuffer_bits_exceptionMask=0 if two else 1,
    )
    delivery.update(_lane(0, _OWNER, _PC, 0))
    if two:
        delivery.update(_lane(1, _OWNER, _PC + 2, 1))
        delivery.update(_lane(2, _NEXT, _PC + 4, 0))
    for block, ftq, pc, size in [(0, _OWNER, _PC, 2)] + (
        [(1, _NEXT, _PC + 4, 1)] if two else []
    ):
        for stage, frame in zip(("s0", "s1", "s2"), (source, middle, delivery), strict=True):
            frame.update(_fetch(stage, block, ftq, pc, size))
        wb.update({f"wbAlignFetchBlock_{block}_ftqIdx_flag": ftq[0],
                   f"wbAlignFetchBlock_{block}_ftqIdx_value": ftq[1],
                   f"wbAlignFetchBlock_{block}_startVAddr_addr": pc >> 1})
    if stall:
        wb.update({name: value for name, value in delivery.items() if name != "wbEnable"})
        wb.update(s2_fire=1, s2_ready=1, io_toIBuffer_ready=1)
        delivery["s2_ready"] = 0
    return frames


class _Pin:
    def __init__(self, bus, stem):
        self.bus = bus
        self.stem = stem

    @property
    def value(self):
        value = self.bus.values[self.stem]
        return value & 0xffffffff if self.W() == 512 else value

    def W(self):
        return 512 if self.stem in ("s1_firstICacheData", "s1_secondICacheData") else 32

    def GetBytes(self):
        return self.bus.values[self.stem].to_bytes(64, "little")


def _run(frames, *, missing=(), skip_cycle=None, select_source=lambda _: True):
    bus = SimpleNamespace(values={})
    paths = {aliases(stem)[0]: _Pin(bus, stem) for stem in probe_names() if stem not in missing}
    bus.GetInternalSignal = paths.get
    collector = NativeCollector(bus, select_source=select_source, select_window=lambda *_: True)
    for cycle, overrides in enumerate(frames):
        if cycle == skip_cycle:
            continue
        bus.values = dict.fromkeys(probe_names(), 0)
        bus.values.update(s1_ready=1, s2_ready=1)
        bus.values.update(overrides)
        collector.on_cycle(cycle)
    return collector


@pytest.mark.parametrize("two, stall", [(False, False), (True, False), (True, True)])
def test_probe_contract_checks_exact_delivery_and_writeback(two, stall):
    collector = _run(_edges(two, stall))
    assert len(collector.completed) == 1
    record = collector.completed[0]
    assert (record.source_cycle, record.stage1_cycle, record.writeback_cycle) == (1, 2, 4)
    assert record.data_cycle == 2
    if two:
        assert record.data == (b"\x01\x00\x01\x00", b"\x01\x00")
    assert record.delivery_cycle == (4 if stall else 3)
    assert record.delivery.exception == (ExceptionType.NONE if two else ExceptionType.HARDWARE)
    assert {lane.ftq for lane in record.delivery.lanes} == ({_OWNER, _NEXT} if two else {_OWNER})


@pytest.mark.parametrize(("index", "stem", "value", "message"), [
    (1, "io_fromICache_req_ready", 0, "S0 accepted"),
    (2, "s1_fetchBlock_0_ftqIdx_value", 0, "source descriptor"),
    (3, "io_toIBuffer_ready", 0, "S2 IBuffer handshake"),
    (3, "s2_flush", 1, "flushed window"),
    (3, "wbEnable", 0, "writeback enable"),
    (3, "s2_fetchBlock_1_ftqIdx_flag", 0, "source descriptor"),
    (3, "s2_icacheMeta_1_exception_value", 3, "S2 exception metadata"),
    (3, "io_toIBuffer_bits_ftqPtr_2_flag", 0, "IBuffer delivery"),
    (3, "io_toIBuffer_bits_instrEndOffset_2_offset", 1, "IBuffer delivery"),
    (4, "wbValid", 0, "wb validity"),
    (4, "wbAlignFetchBlock_1_ftqIdx_flag", 0, "writeback owner"),
    (4, "io_toFtq_wbRedirect_valid", 1, "writeback valid"),
])
def test_inconsistent_native_observations_fail(index, stem, value, message):
    frames = _edges(two=True)
    frames[index][stem] = value
    with pytest.raises(AssertionError, match=message):
        _run(frames)


def test_flushed_held_window_cannot_complete():
    frames = _edges(stall=True)
    frames[4].update(io_toIBuffer_valid=0, s2_fire=0, s2_flush=1)
    collector = _run(frames)
    assert not collector.completed
    assert len(collector.discarded) == 1


def test_missing_probe_and_missed_clock_edge_fail():
    with pytest.raises(AssertionError, match="missing native IFU probe.*wbValid"):
        _run(_edges(), missing=("wbValid",))
    with pytest.raises(AssertionError, match="missing or repeated"):
        _run(_edges(), skip_cycle=2)


@pytest.mark.parametrize("stem", ["s1_firstICacheData", "s1_secondICacheData"])
def test_missing_active_cache_data_fails_closed(stem):
    with pytest.raises(AssertionError, match=f"missing native IFU probe {stem}"):
        _run(_edges(two=True), missing=(stem,))


def test_single_fetch_uses_only_its_active_cache_data():
    collector = _run(_edges(), missing=("s1_secondICacheData",))
    assert collector.completed[0].data == (b"\x00\x00\x01\x00",)


def test_s1_cache_data_stays_bound_while_s1_waits_for_s2():
    reset, source, first_s1, delivery, wb = _edges(two=True)
    old_pc = _PC + 64
    old_owner = (0, 62)
    old_accept = {**source, **_fetch("s0", 0, old_owner, old_pc, 1), "s0_fetchBlock_1_valid": 0}
    simultaneous_accept = {
        **source, **_fetch("s1", 0, old_owner, old_pc, 1), "s1_valid": 1, "s1_fire": 1,
    }
    old_s2 = {**_fetch("s2", 0, old_owner, old_pc, 1),
              "s2_valid_valid": 1, "io_toIBuffer_valid": 1}
    stalled_s1 = {**first_s1, **old_s2, "s1_fire": 0, "s1_ready": 0,
                  "s2_ready": 0, "wbEnable": 1}
    issuing_s1 = {**first_s1, **old_s2, "s2_fire": 1, "io_toIBuffer_ready": 1,
                  "wbValid": 1, "s1_firstICacheData": 0xFFFFFFFF, "s1_secondICacheData": 0}
    collector = _run(
        [reset, old_accept, simultaneous_accept, stalled_s1, issuing_s1, delivery, wb],
        select_source=lambda requests: requests[0].pc == _PC,
    )
    record, = collector.completed
    assert (record.sequence, record.source_cycle, record.data_cycle, record.stage1_cycle) == (2, 2, 3, 4)
    assert record.data == (b"\x01\x00\x01\x00", b"\x01\x00")


def test_inventory_uses_exact_registered_aliases(tmp_path):
    path = tmp_path / "offset.yaml"
    path.write_text(
        '  - name: "inner_ifu.s1_firstICacheData"\n'
        '  - name: Frontend_top.Frontend.inner_ifu.wbValid_old\n'
        '  - name: Frontend_top.Frontend.inner_ifu.__Vtogcov__s0_fire\n'
    )
    assert inventory_paths(path) == {
        "s1_firstICacheData": "inner_ifu.s1_firstICacheData",
        "s0_fire": "Frontend_top.Frontend.inner_ifu.__Vtogcov__s0_fire",
    }

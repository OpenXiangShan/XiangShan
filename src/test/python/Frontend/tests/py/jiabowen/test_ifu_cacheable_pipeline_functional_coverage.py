from pathlib import Path
from types import SimpleNamespace

import pytest

from env.funcov.py.ifu.cacheable_pipeline_funcov import (
    _BIN907_SIGNALS,
    IFU_CACHEABLE_PIPELINE_SAMPLER_BIN_KEYS,
    _LATE_FAULT_SIGNALS,
    _SIGNALS,
    _UPSTREAM_SIGNALS,
    _decode_branch_type,
    _req_signal_names,
)
from env.funcov.runtime_context import FrontendFuncovSampleHub, default_pilot_csv_path
from env.funcov.toffee_bridge import ToffeeCoverageSink


_ICACHE_PREFIX = "Frontend_top.Frontend.inner_icache."
_IFU_PREFIX = "Frontend_top.Frontend.inner_ifu."
_NOP_CACHE_LINE = sum(0x00000013 << (32 * index) for index in range(16))


class _Signal:
    def __init__(self, value=0):
        self.value = int(value)


class _FakeDut:
    def set(self, name, value):
        name = str(name).replace(".__Vtogcov__", ".")
        signal = getattr(self, str(name), None)
        if signal is None:
            signal = _Signal()
            setattr(self, str(name), signal)
        signal.value = int(value)


def _make_recorder(tmp_path):
    dut = _FakeDut()
    env = SimpleNamespace(dut=dut)
    recorder = FrontendFuncovSampleHub.from_pilot_csv(
        default_pilot_csv_path(),
        testcase_name="ifu_cacheable_pipeline_unit",
        artifact_tag="ifu_cacheable_pipeline_unit",
        output_dir=tmp_path,
    )
    # Fake-DUT units have no compiled inventory; generated-ABI gates below
    # independently require the published inventory and every native parent.
    recorder._registered_internal_signals = None
    recorder.attach(env)
    sink = ToffeeCoverageSink.from_registry(default_pilot_csv_path())
    recorder.attach_toffee_sink(sink)
    for candidates in _SIGNALS.values():
        dut.set(candidates[0], 0)
    for candidates in _UPSTREAM_SIGNALS.values():
        dut.set(candidates[0], 0)
    for candidates in _LATE_FAULT_SIGNALS.values():
        dut.set(candidates[0], 0)
    for candidates in _BIN907_SIGNALS.values():
        dut.set(candidates[0], 0)
    for index in range(32):
        dut.set(f"{_IFU_PREFIX}s1_instrEndMask_{index}", 0)
    for stem in (
        "s1_prevIBufEnqPtrDup_dup_0_value",
        "s1_prevIBufEnqPtrDup_dup_1_value",
        "s1_prevEndHalfRviInfo_valid",
        "s1_prevEndHalfRviInfo_bits_data",
        "s1_prevEndHalfRviInfo_bits_pc_addr",
    ):
        dut.set(f"{_IFU_PREFIX}{stem}", 0)
    return recorder, env, dut


def _set_request(
    dut,
    *,
    valid=1,
    ready=1,
    fire=1,
    flush=0,
    ftq0=(0, 3),
    start0=0x40000000,
    taken0=(0, 7),
    size0=8,
    range0=0xFF,
    data0=_NOP_CACHE_LINE,
    maybe_rvc_map=0,
    second=None,
):
    dut.set(_SIGNALS["req_valid"][0], valid)
    dut.set(_SIGNALS["req_ready"][0], ready)
    dut.set(_SIGNALS["s0_fire"][0], fire)
    dut.set(_SIGNALS["s0_flush"][0], flush)
    blocks = [
        {
            "valid": 1,
            "ftqIdx_flag": ftq0[0],
            "ftqIdx_value": ftq0[1],
            "startVAddr_addr": start0,
            "takenCfiOffset_valid": taken0[0],
            "takenCfiOffset_bits": taken0[1],
            "range": range0,
            "size": size0,
            "data": int(data0),
            "maybeRvcMap": int(maybe_rvc_map),
        },
        second
        or {
            "valid": 0,
        },
    ]
    for index, block in enumerate(blocks):
        for field, value in block.items():
            if field in {"data", "maybeRvcMap", "range"}:
                continue
            dut.set(
                f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_info_{index}_{field}",
                value,
            )
        if block.get("valid"):
            # The compiled request size is six bits and comes from this
            # five-bit native offset plus one. Supply the actual source in
            # fake fixtures; the legacy short size alias cannot stand in for
            # a missing native probe.
            size = int(block["size"])
            assert 1 <= size <= 32
            dut.set(
                f"{_ICACHE_PREFIX}mainPipe.s1_maybeRvcAlignInfo_takenCfiOffset_{index}",
                size - 1,
            )
            data = int(block["data"])
            for local_bank in range(8):
                bank = index * 8 + local_bank
                reg_suffix = "" if bank == 0 else f"_{bank}"
                data_index = 3 * bank + int(bank >= 8)
                valid_suffix = f"_{data_index + 1}"
                dut.set(f"{_ICACHE_PREFIX}mainPipe._s1_data_T{valid_suffix}", 0)
                dut.set(
                    f"{_ICACHE_PREFIX}mainPipe.s1_data_r{reg_suffix}",
                    (data >> (64 * local_bank)) & ((1 << 64) - 1),
                )
    first_range = int(blocks[0].get("range", 0))
    second_range = int(blocks[1].get("range", 0)) if blocks[1].get("valid") else 0
    dut.set(f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_firstRange", first_range)
    dut.set(
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_totalRange",
        first_range | second_range,
    )
    dut.set(
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_maybeRvcMap",
        int(blocks[0].get("maybeRvcMap", 0)),
    )
    return blocks


def _set_s1(dut, blocks, *, valid=1, ready=1, fire=None, req_is_uncache=0, exception=0):
    dut.set(_SIGNALS["s1_valid"][0], valid)
    dut.set(_SIGNALS["s1_ready"][0], ready)
    dut.set(_SIGNALS["s1_fire"][0], int(valid and ready) if fire is None else fire)
    dut.set(_SIGNALS["s1_req_uncache"][0], req_is_uncache)
    dut.set(_SIGNALS["s1_exception"][0], exception)
    for index, block in enumerate(blocks):
        for field, value in block.items():
            if field in {"data", "maybeRvcMap"}:
                continue
            if field == "range":
                continue
            dut.set(f"{_IFU_PREFIX}s1_fetchBlock_{index}_{field}", value)
        if block.get("valid"):
            stem = "s1_firstICacheData" if index == 0 else "s1_secondICacheData"
            dut.set(f"{_IFU_PREFIX}{stem}", block["data"])
    first_range = int(blocks[0].get("range", 0))
    second_range = int(blocks[1].get("range", 0)) if blocks[1].get("valid") else 0
    dut.set(f"{_IFU_PREFIX}s1_firstRange", first_range)
    dut.set(f"{_IFU_PREFIX}s1_totalRange", first_range | second_range)


def _idle_request(dut):
    dut.set(_SIGNALS["req_valid"][0], 0)
    dut.set(_SIGNALS["req_ready"][0], 1)
    dut.set(_SIGNALS["s0_fire"][0], 0)
    dut.set(_SIGNALS["s0_flush"][0], 0)


@pytest.mark.parametrize("instruction", (0x8002, 0x9002))
def test_cacheable_predecode_matches_rtl_cebreak_priority(instruction):
    assert _decode_branch_type(instruction) == 0


def test_cacheable_sampler_signals_match_generated_contract():
    root = Path(__file__).resolve().parents[7]
    offset = root / "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml"
    from env.funcov.registry import decode_signal_inventory_name
    from env.funcov.py.ifu.cacheable_pipeline_funcov import _native_signal_names

    names = {
        decode_signal_inventory_name(line[len("  - name: ") :])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ")
    }
    required = {
        candidates[0]
        for key, candidates in _SIGNALS.items()
        if key not in {"wb_redirect"}
    }
    request_fields = (
        "ftqIdx_flag", "ftqIdx_value", "startVAddr_addr",
        "takenCfiOffset_valid", "takenCfiOffset_bits",
    )
    missing_request_fields = [
        _req_signal_names(index, field)
        for index in range(2)
        for field in (*request_fields, *(("valid",) if index else ()))
        if not any(name in names for name in _native_signal_names(_req_signal_names(index, field)))
    ]
    assert not missing_request_fields, {"missing_request_fields": missing_request_fields}
    missing_waylookup_exception = [
        key
        for key in ("first_itlb_exception", "second_itlb_exception")
        if not any(name in names for name in _native_signal_names(_UPSTREAM_SIGNALS[key]))
    ]
    assert not missing_waylookup_exception, {"missing_waylookup_exception": missing_waylookup_exception}
    # Size is the six-bit offset+1 projection, not a truncated output alias.
    for index in range(2):
        source = f"{_ICACHE_PREFIX}mainPipe.s1_maybeRvcAlignInfo_takenCfiOffset_{index}"
        assert any(name in names for name in _native_signal_names((source,))), source
    required |= {
        _SIGNALS["wb_redirect"][0],
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_info_0_ftqIdx_flag",
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_info_0_startVAddr_addr",
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_info_1_valid",
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_firstRange",
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_totalRange",
        f"{_ICACHE_PREFIX}__Vtogcov__io_toIfu_req_bits_maybeRvcMap",
        f"{_IFU_PREFIX}s1_fetchBlock_0_ftqIdx_flag",
        f"{_IFU_PREFIX}s1_fetchBlock_0_startVAddr_addr",
        f"{_IFU_PREFIX}s1_fetchBlock_1_valid",
        f"{_IFU_PREFIX}s1_firstRange",
        f"{_IFU_PREFIX}s1_totalRange",
        f"{_IFU_PREFIX}s1_firstICacheData",
        f"{_IFU_PREFIX}s1_secondICacheData",
        f"{_IFU_PREFIX}_s1_alignedInstrValid_T",
        f"{_IFU_PREFIX}s1_alignedInstrVec_0_data",
        f"{_IFU_PREFIX}s1_alignedInstrVec_0_isRvc",
        f"{_IFU_PREFIX}s1_alignedInstrVec_0_blockSel",
        f"{_IFU_PREFIX}s1_alignedInstrVec_0_isCrossBlockInstr",
        f"{_IFU_PREFIX}s1_alignedInstrPcVec_0_addr",
        f"{_IFU_PREFIX}s1_alignedPdInfoVec_0_brAttribute_branchType",
        f"{_IFU_PREFIX}s2_alignedInstrValid",
        f"{_IFU_PREFIX}s2_alignedInstrVec_0_data",
        f"{_IFU_PREFIX}s2_alignedInstrVec_0_isRvc",
        f"{_IFU_PREFIX}s2_alignedInstrVec_0_blockSel",
        f"{_IFU_PREFIX}s2_alignedInstrVec_0_isCrossBlockInstr",
        f"{_IFU_PREFIX}s2_alignedInstrPcVec_0_addr",
        f"{_IFU_PREFIX}s2_alignedPdInfoVec_0_brAttribute_branchType",
        f"{_IFU_PREFIX}s1_prevIBufEnqPtrDup_dup_0_value",
        f"{_IFU_PREFIX}s1_prevIBufEnqPtrDup_dup_1_value",
        f"{_IFU_PREFIX}s1_prevEndHalfRviInfo_valid",
        f"{_IFU_PREFIX}s1_prevEndHalfRviInfo_bits_data",
        f"{_IFU_PREFIX}s1_prevEndHalfRviInfo_bits_pc_addr",
        _UPSTREAM_SIGNALS["mainpipe_fire"][0],
        _UPSTREAM_SIGNALS["second_requested"][0],
        _UPSTREAM_SIGNALS["second_waylookup_valid"][0],
        _UPSTREAM_SIGNALS["first_mmio"][0],
        _UPSTREAM_SIGNALS["second_mmio"][0],
        _UPSTREAM_SIGNALS["first_ftq_flag"][1],
        _UPSTREAM_SIGNALS["first_ftq_value"][1],
        _UPSTREAM_SIGNALS["real_two_fetch"][0],
        *(
            candidates[0]
            for key, candidates in _LATE_FAULT_SIGNALS.items()
            if key not in {"line0_tl_corrupt", "line0_tl_denied"}
        ),
    }
    required.add(f"{_IFU_PREFIX}__Vtogcov__io_toIBuffer_bits_exceptionMask")
    required |= {
        f"{_IFU_PREFIX}s1_alignedInstrVec_{slot}_index"
        for slot in range(35)
    }
    required |= {
        f"{_IFU_PREFIX}s2_alignedInstrVec_{slot}_endOffset"
        for slot in range(35)
    }
    required |= {
        f"{_IFU_PREFIX}s2_alignedJumpOffsetVec_{slot}_addr"
        for slot in range(35)
    }
    required |= {
        f"{_IFU_PREFIX}s2_alignedPdInfoVec_{slot}_isRVC"
        for slot in range(35)
    }
    required |= {
        f"{_IFU_PREFIX}s2_alignedPdInfoVec_{slot}_brAttribute_rasAction"
        for slot in range(35)
    }
    required |= {
        f"{_IFU_PREFIX}s1_alignedInstrVec_{slot}_data"
        for slot in range(4)
    }
    required |= {
        f"{_IFU_PREFIX}s1_baseInstrData_{slot}"
        for slot in range(4, 35)
    }
    required |= {
        f"{_ICACHE_PREFIX}mainPipe._s1_data_T_{3 * bank + int(bank >= 8) + 1}"
        for bank in range(16)
    }
    required |= {
        f"{_ICACHE_PREFIX}mainPipe._s1_data_T{'' if bank == 0 else f'_{3 * bank + int(bank >= 8)}'}"
        for bank in range(16)
    }
    required |= {
        f"{_ICACHE_PREFIX}mainPipe.s1_data_r{'' if bank == 0 else f'_{bank}'}"
        for bank in range(16)
    }
    from env.support.ifu_native_aliases import LINE0_TL_EXCEPTION_PATHS, LINE0_PRIOR_EXCEPTION_PATHS
    required.add(LINE0_TL_EXCEPTION_PATHS[0])
    required.add(LINE0_PRIOR_EXCEPTION_PATHS[0])
    # Use exactly the sampler's declared alternatives for optional export
    # spellings; each semantic dependency must still have a native source.
    source_groups = {
        path: candidates
        for table in (_SIGNALS, _UPSTREAM_SIGNALS, _LATE_FAULT_SIGNALS)
        for candidates in table.values()
        for path in candidates
    }
    missing = sorted(
        name for name in required
        if not any(candidate in names for candidate in
                   _native_signal_names(source_groups.get(name, (name,))))
    )
    assert not missing, {"missing_native_signals": missing}
    assert len(IFU_CACHEABLE_PIPELINE_SAMPLER_BIN_KEYS) == 30


@pytest.mark.parametrize("key,value", [("req_ready", 1), ("ifu_backend_redirect", 1),
    ("wb_redirect", 1), ("bpu_s3_flush", 1)])
def test_cacheable_control_reads_native_alias_not_toggle_shadow(tmp_path, key, value):
    from env.funcov.py.ifu.cacheable_pipeline_funcov import _read_signal
    recorder, env, dut = _make_recorder(tmp_path)
    for name in _SIGNALS[key]:
        native = name.replace(".__Vtogcov__", ".")
        if hasattr(dut, native): delattr(dut, native)
        if ".__Vtogcov__" in name:
            setattr(dut, name, _Signal(1 - value))
    semantic = _SIGNALS[key][0].replace(".__Vtogcov__", ".").removeprefix("Frontend_top.Frontend.")
    dut.set(semantic, value)
    assert _read_signal(recorder, key) == value


def test_cacheable_shadow_only_control_is_unobservable(tmp_path):
    from env.funcov.py.ifu.cacheable_pipeline_funcov import _read_signal
    recorder, env, dut = _make_recorder(tmp_path)
    key = "req_ready"
    for native in _SIGNALS[key]:
        if hasattr(dut, native): delattr(dut, native)
    setattr(dut, _ICACHE_PREFIX + "__Vtogcov__io_toIfu_req_ready", _Signal(1))
    assert _read_signal(recorder, key) is None

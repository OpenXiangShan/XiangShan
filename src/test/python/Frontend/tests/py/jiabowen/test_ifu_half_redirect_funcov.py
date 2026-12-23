"""BIN-920/960 must survive the cfVec guard and close on a physical queue update."""
import pytest

from env.funcov.py.ifu.cfvec_toffee import IfuCfvecToffeeCoverage
from env.funcov.toffee_runtime import create_toffee_runtime
from env.support.pc_utils import pc_from_ftq_start
from tests.py.jiabowen.test_ifu_compact_functional_coverage import _make_recorder
from tests.random_case.ifu_half_redirect import BASE, SPLIT_PC, make_case
from tests.random_case.test_ifu_half_redirect_dut import CASES, IFU, LANES, PROBES
from tests.random_case.test_ifu_half_redirect_offline import _edges


_FTQ = "Frontend_top.Frontend.inner_ftq."
_PATHS = {
    **PROBES, **{stem: IFU + stem for stem in LANES},
    "uncacheRedirect_valid": IFU + "uncacheRedirect_valid",
    **{stem: _FTQ + stem for stem in (
        "aheadIdxMatch", "redirectReg_valid", "redirectReg_bits_pc", "redirectReg_bits_target",
        "redirectReg_bits_ftqIdx_flag", "redirectReg_bits_ftqIdx_value", "redirectReg_bits_ftqOffset",
        "redirectReg_bits_debugIsCtrl", "redirectReg_bits_taken", "redirectReg_bits_level",
        "backendRedirect_valid", "redirect_1_valid", "redirect_1_bits_ftqIdx_flag",
        "redirect_1_bits_ftqIdx_value", "redirect_1_bits_ftqOffset",
        "redirect_1_bits_pc", "io_toBpu_redirect_bits_target_addr",
    )},
}
_BINS = ("BIN-920", "BIN-960")


def _samples(case):
    # The setup of each edge represents the preceding settled RTL state.
    rows = _edges(case)
    rows[3]["s1_prevIBufEnqPtrDup_dup_0_value"] = 7
    flush = rows[-6]
    flush.update(backendRedirect_valid=1, redirect_1_valid=1, uncacheRedirect_valid=0,
                 aheadIdxMatch=0, redirectReg_valid=1, redirectReg_bits_pc=BASE + 4,
                 redirectReg_bits_target=case.target,
                 redirectReg_bits_ftqIdx_flag=0, redirectReg_bits_ftqIdx_value=0, redirectReg_bits_ftqOffset=3,
                 redirectReg_bits_debugIsCtrl=1, redirectReg_bits_taken=1, redirectReg_bits_level=0,
                 redirect_1_bits_ftqIdx_flag=0, redirect_1_bits_ftqIdx_value=0,
                 redirect_1_bits_pc=(BASE + 4) >> 1, redirect_1_bits_ftqOffset=3,
                 io_toBpu_redirect_bits_target_addr=case.target >> 1)
    rows[-3].update(s1_alignedInstrPcVec_0_addr=case.target >> 1,
                    s1_alignedInstrVec_0_data=case.word(case.target))
    return rows


def _replay(tmp_path, case, rows, *, missing=None, repeat=False, paths=_PATHS):
    hub, env, dut, memory = _make_recorder(tmp_path)
    sink = hub.toffee_sink
    runtime = create_toffee_runtime(hub, sink)
    native = next(model for model in runtime.cycle_models if isinstance(model, IfuCfvecToffeeCoverage))
    for i in range(0, len(case.image), 2):
        memory.write16(BASE + i, int.from_bytes(case.image[i:i + 2], "little"))

    def resolve(slot):
        pc = BASE if row is rows[1] else case.target
        return pc_from_ftq_start(pc, row[f"cf{slot}_offset"], row[f"cf{slot}_rvc"])

    env.observed_cfvec_pc = resolve
    for index, row in enumerate(rows):
        # The public input has already been driven for the next rise.
        # The qualified backing signal still belongs to this sample.
        drive = rows[index + 1] if index + 1 < len(rows) else row
        for key, path in paths.items():
            if key != missing:
                dut.set(path, row.get(key, 0))
                if path.startswith("Frontend_top.io_backend_"):
                    source = row if key.startswith("cf") else drive
                    dut.set(path.removeprefix("Frontend_top."), source.get(key, 0))
        dut.set("reset", row["reset"])
        hub.begin_cycle_snapshot(row["cycle"])
        native.on_cycle(row["cycle"])
        if repeat:
            native.on_cycle(row["cycle"])
    return sink


@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_half_redirect_native_once_after_queue_update(tmp_path, case):
    rows = _samples(case)
    sink = _replay(tmp_path, case, rows, repeat=True)
    for bin_id in _BINS:
        assert sink.hit_count_by_bin_id(bin_id) == 1
        detail = sink.hit_detail_by_bin_id(bin_id)
        assert detail["hits"] == 1 and detail["first_cycle"] == rows[-1]["cycle"]
        event, = detail["evidence"]
        assert event["producer"] == "ifu_redirect_cleanup_sampler"
        proof = event["observations"]
        assert proof["shape"] == case.phase
        assert proof["raw_at_flush"] == int(case.phase == "attached")
        assert proof["cleanup"]["s1_half_valid"] == proof["raw_at_flush"]
        assert proof["cleanup"]["cycle"] == proof["flush_cycle"] + 1
        assert proof["recovery_half_valid"] == 0
        assert proof["held_cycles"] == [r["cycle"] for r in rows[4:-6]]
        assert proof["source"]["owner"] == (0, 0)
        assert proof["old"]["owner"] == (0, 4)
        assert proof["recovery"]["owner"] == (0, 1)
        assert proof["half_pc"] == SPLIT_PC and proof["lanes"] == 27
        assert proof["backend_cycle"] + 1 == proof["flush_cycle"] == rows[-6]["cycle"]
        assert proof["offer_cycle"] + 1 == proof["check_cycle"] == rows[-1]["cycle"]
    assert sink.hit_count_by_bin_id("BIN-923") == 1
    assert sink.hit_count_by_bin_id("BIN-950") == 0
    assert sink.hit_count_by_bin_id("BIN-951") == 0


def test_half_redirect_full_ftq_pointer_wrap_and_delayed_enqueue(tmp_path):
    case = make_case(9602, "attached")
    rows = _samples(case)
    # Shift every tag back one slot, wrapping the accepted source to 1:63.
    for row in rows:
        for key in row:
            if key.endswith("_value") and key[:-5] + "flag" in row:
                row[key[:-5] + "flag"] = int(row[key] == 0)
                row[key] = (row[key] - 1) % 64
    stalled = dict(rows[-2], io_toIBuffer_ready=0, s2_fire=0)
    rows.insert(-2, stalled)
    rows[-2]["cycle"] += 1
    rows[-1]["cycle"] += 1
    sink = _replay(tmp_path, case, rows)
    for bin_id in _BINS:
        event, = sink.hit_detail_by_bin_id(bin_id)["evidence"]
        assert event["observations"]["source"]["owner"] == (1, 63)
        assert event["observations"]["recovery"]["owner"] == (0, 0)
        assert event["observations"]["check_cycle"] == rows[-1]["cycle"]

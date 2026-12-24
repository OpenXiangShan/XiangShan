"""Shared half-RVI sample construction and replay for writeback tests."""

from env.funcov.py.ifu.cfvec_toffee import IfuCfvecToffeeCoverage
from env.funcov.toffee_runtime import create_toffee_runtime
from env.support.pc_utils import pc_from_ftq_start
from tests.py.jiabowen.test_ifu_compact_functional_coverage import _make_recorder
from tests.random_case.ifu_half_redirect import BASE
from tests.random_case.test_ifu_half_redirect_offline import _edges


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


def _replay(tmp_path, case, rows, *, paths, missing=None, repeat=False):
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

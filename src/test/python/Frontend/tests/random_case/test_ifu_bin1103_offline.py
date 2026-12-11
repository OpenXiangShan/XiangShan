import pytest

from .ifu_bin1103 import check_pending_d_redirect, pointer_distance


def witness():
    values = dict(
        backend_redirect=0,
        ifu_flush=0,
        tl_d_valid=0,
        uncache_state=0,
        entry_state=2,
        instr_resp_valid=0,
        finish=0,
        to_valid=0,
        to_ready=0,
        to_enq=0,
        to_ftq_flag=0,
        to_ftq_value=0,
        entry_req_addr=0x9000,
    )
    samples = [
        {**values, "cycle": 10, "uncache_state": 3},
        {**values, "cycle": 11, "uncache_state": 3},
        {**values, "cycle": 12, "uncache_state": 3, "backend_redirect": 1},
        {**values, "cycle": 13, "ifu_flush": 1},
        {**values, "cycle": 20, "tl_d_valid": 1},
        {**values, "cycle": 21, "instr_resp_valid": 1},
        {**values, "cycle": 22, "entry_state": 0},
    ]
    return samples


def check(samples, **overrides):
    arguments = {
        "source_pc": 0x3000,
        "recovery_pc": 0x3100,
        "source_owner": (0, 2),
        "redirect_owner": (0, 0),
        "owner_capture": {
            "s2_valid": 1,
            "s2_ftq_flag": 0,
            "s2_ftq_value": 2,
            "s2_pc": 0x3000 >> 1,
            "s2_instr_pc": 0x3000 >> 1,
        },
        "pre_redirect": {
            "cycle": 9,
            "uncache_state": 3,
            "entry_state": 2,
            "entry_req_addr": 0x9000,
            "tl_d_valid": 0,
        },
        "samples": samples,
        "response_before": 4,
        "response_after": 5,
        "source_observed_after_redirect": False,
    }
    arguments.update(overrides)
    return check_pending_d_redirect(**arguments)


def test_pending_d_discard_witness_passes():
    proof = check(witness())
    assert proof["redirect_cycle"] == 12
    assert proof["ifu_flush_cycle"] == 13
    assert proof["old_d_cycle"] == 20
    assert proof["source_owner_distance"] == 2
    assert proof["canonical_hint_only"] is True
    assert proof["bin_1103_condition_met"] is True


@pytest.mark.parametrize(("defect", "message"), [
    ("d-before-redirect", "D already arrived before redirect"),
    ("no-d", "one naturally returned old D"),
    ("duplicate-d", "one naturally returned old D"),
    ("missing-flush", "did not flush IFU"),
    ("live-consumer", "old InstrUncache response was consumed"),
    ("ibuffer-delivery", "valid IBuffer delivery offer"),
    ("finish-delivery", "raised IFU uncacheFinish"),
    ("missing-finish", "missing IFU uncacheFinish sample"),
    ("unreadable-finish", "unreadable IFU uncacheFinish sample"),
    ("wrong-entry", "did not target the pending entry"),
    ("wrong-owner", "old request owner identity mismatch"),
    ("old-owner-valid-offer", "valid IBuffer delivery offer"),
    ("old-owner-held-offer", "valid IBuffer delivery offer"),
    ("old-owner-accepted", "actually accepted by IBuffer"),
    ("younger-redirect", "not older than the old MMIO owner"),
    ("same-owner", "not older than the old MMIO owner"),
    ("entry-not-retired", "did not retire"),
    ("old-owner-observed", "old source PC was observed"),
    ("missing-owner", "missing old FTQ owner"),
    ("wrong-response-count", "complete exactly once"),
])
def test_pending_d_discard_fails_closed(defect, message):
    samples = witness()
    overrides = {}
    if defect == "d-before-redirect":
        overrides["pre_redirect"] = {"cycle": 9, "uncache_state": 3, "entry_state": 2, "tl_d_valid": 1}
    elif defect == "no-d":
        samples[4] = {**samples[4], "tl_d_valid": 0}
    elif defect == "duplicate-d":
        samples.insert(5, {**samples[4], "cycle": 20.5})
    elif defect == "missing-flush":
        samples[3] = {**samples[3], "ifu_flush": 0}
    elif defect == "live-consumer":
        samples[3] = {**samples[3], "uncache_state": 3, "instr_resp_valid": 1}
    elif defect == "ibuffer-delivery":
        samples[4] = {
            **samples[4], "to_valid": 1,
            "to_ftq_flag": 0, "to_ftq_value": 2,
        }
    elif defect == "finish-delivery":
        samples[4] = {**samples[4], "finish": 1}
    elif defect == "missing-finish":
        samples[4].pop("finish")
    elif defect == "unreadable-finish":
        samples[4]["finish"] = None
    elif defect == "wrong-entry":
        samples[4] = {**samples[4], "entry_state": 1}
    elif defect == "wrong-owner":
        overrides["source_owner"] = (0, 3)
    elif defect == "old-owner-valid-offer":
        samples[3] = {**samples[3], "to_valid": 1, "to_ftq_flag": 0, "to_ftq_value": 2}
    elif defect == "old-owner-held-offer":
        samples[3] = {
            **samples[3], "to_valid": 1, "to_ready": 0,
            "to_ftq_flag": 0, "to_ftq_value": 2,
        }
    elif defect == "old-owner-accepted":
        samples[3] = {
            **samples[3], "to_valid": 1, "to_ready": 1, "to_enq": 1,
            "to_ftq_flag": 0, "to_ftq_value": 2,
        }
    elif defect == "younger-redirect":
        overrides["redirect_owner"] = (0, 4)
    elif defect == "same-owner":
        overrides["redirect_owner"] = (0, 2)
    elif defect == "entry-not-retired":
        samples.pop()
    elif defect == "old-owner-observed":
        overrides["source_observed_after_redirect"] = True
    elif defect == "missing-owner":
        overrides["source_owner"] = None
    else:
        overrides["response_after"] = 6
    with pytest.raises(AssertionError, match=message):
        check(samples, **overrides)


def test_pointer_distance_handles_wrap():
    assert pointer_distance((0, 63), (1, 0)) == 1
    assert pointer_distance((1, 63), (0, 0)) == 1
    assert pointer_distance((0, 0), (0, 63)) == 63


def test_invalid_owner_pointer_residue_is_not_delivery():
    samples = witness()
    samples[3] = {**samples[3], "to_ftq_flag": 0, "to_ftq_value": 2}
    proof = check(samples)
    assert proof["invalid_owner_pointer_residue_ignored"] == 1


def test_first_owner_is_legal_when_redirect_is_older_across_wrap():
    samples = witness()
    owner_capture = {
        "s2_valid": 1,
        "s2_ftq_flag": 0,
        "s2_ftq_value": 0,
        "s2_pc": 0x3000 >> 1,
        "s2_instr_pc": 0x3000 >> 1,
    }
    proof = check(
        samples,
        source_owner=(0, 0),
        redirect_owner=(1, 62),
        owner_capture=owner_capture,
    )
    assert proof["source_owner"] == [0, 0]
    assert proof["source_owner_distance"] == 2


def test_old_d_can_return_while_new_mmio_owner_is_active():
    samples = witness()
    samples[4] = {**samples[4], "uncache_state": 3}
    proof = check(samples)
    assert proof["old_d_consumer"] == "inactive-owned"


def test_cacheable_preamble_uses_real_default_memory_model():
    from env.model.memory_model import MemoryModel

    from .ifu_bin1103 import cacheable_preamble_images

    target = 0x1008F050
    pages, cfi_pcs, payloads, image_hashes = cacheable_preamble_images(target)
    model = MemoryModel()
    assert model.is_mmio(target)
    for page in pages:
        assert not model.is_mmio(page)
    assert pages == (0x80000000, 0x80001000)
    assert cfi_pcs == (0x80000004, 0x80001004)
    for page, cf, payload in zip(pages, cfi_pcs, payloads, strict=True):
        model.load_bin(payload, page)
        assert model.read_block(page, len(payload)) == payload
        auipc = model.read_u32(page)
        jalr = model.read_u32(cf)
        assert auipc & 0x7F == 0x17 and ((auipc >> 7) & 0x1F) == 6
        assert jalr & 0x7F == 0x67 and ((jalr >> 15) & 0x1F) == 6
    assert len(payloads) == len(image_hashes) == 2
    assert image_hashes[0] != image_hashes[1]


def _canary_sample(**changes):
    value = {
        "s2_valid": 1,
        "s2_pc": 0x3000 >> 1,
        "s2_instr_pc": 0x3000 >> 1,
        "s2_ftq_flag": 0,
        "s2_ftq_value": 2,
        "is_first": 0,
        "backend_empty": 1,
        "backend_accept": 1,
    }
    value.update(changes)
    return value


def _check_canary(**overrides):
    from .ifu_bin1103 import check_preamble_canary

    args = {
        "target_pc": 0x3000,
        "preamble_cfi_pcs": (0x80000004, 0x80001004),
        "fallthrough_pcs": (0x80000008, 0x80001008),
        "observed_pcs": {0x80000004, 0x80001004},
        "target_sample": _canary_sample(),
    }
    args.update(overrides)
    return check_preamble_canary(**args)


def test_preamble_canary_accepts_both_taken_cfis_and_target_s2():
    proof = _check_canary()
    assert proof["status"] == "PASS"
    assert proof["target_owner"] == [0, 2]


@pytest.mark.parametrize(("defect", "message"), [
    ("missing-first", "CFIs were not delivered"),
    ("missing-second", "CFIs were not delivered"),
    ("first-fallthrough", "JALR fell through"),
    ("second-fallthrough", "JALR fell through"),
    ("missing-target", "target S2 was never observed"),
    ("invalid-target", "target S2 sample is not valid"),
    ("wrong-target", "wrong S2 PC"),
    ("nonfirst-not-empty", "not released by backendEmpty"),
    ("decode-blocked", "cannot reach decode acceptance"),
])
def test_preamble_canary_rejects_fallthrough_and_wrong_target(defect, message):
    overrides = {}
    if defect == "missing-first":
        overrides["observed_pcs"] = {0x80001004}
    elif defect == "missing-second":
        overrides["observed_pcs"] = {0x80000004}
    elif defect == "first-fallthrough":
        overrides["observed_pcs"] = {0x80000004, 0x80001004, 0x80000008}
    elif defect == "second-fallthrough":
        overrides["observed_pcs"] = {0x80000004, 0x80001004, 0x80001008}
    elif defect == "missing-target":
        overrides["target_sample"] = None
    elif defect == "invalid-target":
        overrides["target_sample"] = _canary_sample(s2_valid=0)
    elif defect == "wrong-target":
        overrides["target_sample"] = _canary_sample(s2_pc=0x4000 >> 1, s2_instr_pc=0x4000 >> 1)
    elif defect == "nonfirst-not-empty":
        overrides["target_sample"] = _canary_sample(backend_empty=0)
    else:
        overrides["target_sample"] = _canary_sample(backend_accept=0)
    with pytest.raises(AssertionError, match=message):
        _check_canary(**overrides)


def _admission_samples(is_first, *, current_empty, delayed_empty, backend_empty):
    common = {
        "backend_empty": backend_empty,
        "backend_accept": 1,
        "source_owner": (0, 2),
        "s2_pc": 0x3000 >> 1,
        "s2_instr_pc": 0x3000 >> 1,
    }
    prefix = {
        "is_first_mmio": is_first,
        "ibuffer_empty_current": current_empty,
        "ibuffer_empty_delayed": delayed_empty,
        "pipeline_empty": int(current_empty == delayed_empty == backend_empty == 1),
        "pipeline_empty_reg": int(current_empty == delayed_empty == backend_empty == 1),
        **common,
    }
    return [
        {"cycle": 2, "state": 1, **prefix},
        {"cycle": 3, "state": 2, **prefix},
    ]


def test_admission_records_external_empty_inputs_for_nonfirst_mmio():
    from .ifu_bin1103 import admission_transition

    proof = admission_transition(
        _admission_samples(0, current_empty=1, delayed_empty=1, backend_empty=1),
        0x3000, expected_source_owner=(0, 2),
    )
    assert proof["pipeline_empty"] == 1
    assert proof["tb_backend_empty_forced"] is True
    assert proof["tb_commit_delay_forced"] == 4096
    assert proof["whole_core_reachability_claimed"] is False


@pytest.mark.parametrize(("current_empty", "delayed_empty", "backend_empty", "message"), [
    (0, 1, 1, "non-empty IBuffer"),
    (1, 0, 1, "delayed non-empty IBuffer"),
    (1, 1, 0, "backendEmpty=0"),
])
def test_admission_rejects_nonfirst_mmio_without_all_empty_inputs(
    current_empty, delayed_empty, backend_empty, message,
):
    from .ifu_bin1103 import admission_transition

    with pytest.raises(AssertionError, match=message):
        admission_transition(
            _admission_samples(
                0, current_empty=current_empty,
                delayed_empty=delayed_empty, backend_empty=backend_empty,
            ),
            0x3000, expected_source_owner=(0, 2),
        )


def test_first_mmio_does_not_require_empty_inputs_but_records_them():
    from .ifu_bin1103 import admission_transition

    proof = admission_transition(
        _admission_samples(1, current_empty=0, delayed_empty=0, backend_empty=0),
        0x3000, expected_source_owner=(0, 2),
    )
    assert proof["is_first_mmio"] == 1
    assert proof["pipeline_empty"] == 0


def test_admission_rejects_direct_register_mismatch_and_wrong_owner():
    from .ifu_bin1103 import admission_transition

    gates = _admission_samples(0, current_empty=1, delayed_empty=1, backend_empty=1)
    gates[0]["pipeline_empty_reg"] = 0
    with pytest.raises(AssertionError, match="direct pipelineEmpty register"):
        admission_transition(gates, 0x3000, expected_source_owner=(0, 2))

    gates = _admission_samples(0, current_empty=1, delayed_empty=1, backend_empty=1)
    with pytest.raises(AssertionError, match="differs from the first target S2 owner"):
        admission_transition(gates, 0x3000, expected_source_owner=(0, 1))


def test_capture_mmio_snapshots_preserves_finish_producer_field(monkeypatch):
    from tests.py.mmio import support

    class Env:
        functional_coverage = object()
        dut = object()

        def __init__(self):
            self.observer = None

        def register_cycle_observer(self, observer):
            self.observer = observer

    monkeypatch.setattr(
        support.owner_funcov,
        "_snapshot",
        lambda _recorder, _dut: {"finish": 0, "entry_state": 2},
    )
    env = Env()
    snapshots = support.capture_mmio_snapshots(env)
    env.observer(37, env)
    assert snapshots == [{"finish": 0, "entry_state": 2, "cycle": 37}]


def test_recovery_suffix_trace_starts_at_redirect_target():
    from .ifu_bin1103 import recovery_suffix_trace, check_recovery_accepted

    recovery = [(0x3100, 0x00000013, True), (0x3102, 0x00100093, False)]
    trace = recovery_suffix_trace(recovery)
    assert [(entry.pc, entry.instr, entry.size) for entry in trace.entries] == [
        (0x3100, 0x00000013, 2),
        (0x3102, 0x00100093, 4),
    ]
    accepted = [(0x2000, 0x13, True), *recovery]
    assert check_recovery_accepted(accepted, recovery, start=1) == recovery
    with pytest.raises(AssertionError, match="expected_recovery"):
        check_recovery_accepted(accepted, recovery, start=2)
    with pytest.raises(AssertionError, match="expected_recovery"):
        check_recovery_accepted([*accepted, (0x4000, 0x13, True)], recovery, start=1)


def test_complete_recovery_waits_for_six_and_grades_only_suffix(monkeypatch):
    from types import SimpleNamespace
    from tests.py.mmio import support

    recovery = [
        (0x3100, 0x0001, True),
        (0x3102, 0x00100093, False),
        (0x3106, 0x0001, False),
        (0x3108, 0x0001, True),
        (0x310A, 0x0001, True),
        (0x310C, 0x0001, True),
    ]
    requests = [0x3100, 0x3100, 0x3100, 0x3108, 0x3108, 0x3108, 0x3108]
    accepted = [(0x80000000, 0x13, False)]
    agent = SimpleNamespace(
        req_count=0, resp_count=0, request_addrs=[], response_addrs=[],
        configure=lambda **_kwargs: None,
        set_a_ready=lambda _value: None,
        get_stats=lambda: {},
    )
    release_calls = []
    backend_model = SimpleNamespace(
        commit_min_delay=4096,
        commit_max_delay=4096,
        set_can_accept=lambda value: setattr(backend_model, "can_accept", value),
        release_commit_ready_holds=lambda **kwargs: release_calls.append(kwargs) or 1,
    )
    monitor = SimpleNamespace(observations=[])
    env = SimpleNamespace(
        uncache_agent=agent, backend_model=backend_model,
        monitor=monitor, get_errors=lambda: [],
    )
    parameters = {
        "mode": "before_d",
        "recovery": recovery,
        "recovery_latency": 1,
    }
    calls = {"count": 0}

    def fake_run_until(_env, predicate, max_cycles):
        calls["count"] += 1
        call = calls["count"]
        if call == 1:
            agent.request_addrs.append(requests[0])
            agent.req_count = 1
        elif 2 <= call <= len(requests):
            agent.request_addrs.append(requests[call - 1])
            agent.req_count = call
        elif call == len(requests) + 1:
            agent.resp_count = agent.req_count
            agent.response_addrs = list(agent.request_addrs)
        else:
            accepted.extend(recovery)
        assert predicate()
        return True

    monkeypatch.setattr(support, "run_until", fake_run_until)
    support.complete_mmio_redirect_recovery(
        env, parameters, accepted, [], recovery_accept_start=1,
        drain_backend=True,
    )
    assert accepted == [(0x80000000, 0x13, False), *recovery]
    assert backend_model.can_accept == 1
    assert release_calls == [{"min_delay": 3, "max_delay": 10}]

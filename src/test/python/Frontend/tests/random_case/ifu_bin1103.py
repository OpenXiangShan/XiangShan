"""Reusable observation contract for a pending MMIO D overtaken by redirect."""
from __future__ import annotations


IFU_INVALID = 0
IFU_WAIT_RESP = 3
ENTRY_INVALID = 0
ENTRY_REFILL_RESP = 2


def pointer_distance(older, younger):
    """Return the positive FTQ enqueue distance from older to younger."""
    older_flag, older_value = older
    younger_flag, younger_value = younger
    return (((int(younger_flag) - int(older_flag)) << 6)
            + int(younger_value) - int(older_value)) % 128


def check_pending_d_redirect(
    *,
    source_pc,
    recovery_pc,
    source_owner,
    redirect_owner,
    owner_capture,
    pre_redirect,
    samples,
    response_before,
    response_after,
    source_observed_after_redirect,
):
    """Prove an old D completed after redirect without reaching its old IFU owner."""
    assert source_pc != recovery_pc, "old and recovery identities must differ"
    assert response_after == response_before + 1, "old pending D did not complete exactly once"
    assert not source_observed_after_redirect, "old source PC was observed after redirect"
    assert source_owner is not None and tuple(source_owner) != (0, 0), "missing old FTQ owner"
    assert (
        owner_capture["s2_valid"], owner_capture["s2_ftq_flag"], owner_capture["s2_ftq_value"]
    ) == (1, *tuple(source_owner)), "old request owner identity mismatch"
    assert source_pc in {
        owner_capture["s2_pc"] << 1,
        owner_capture["s2_instr_pc"] << 1,
    }, "old request PC identity mismatch"
    assert redirect_owner is not None, "missing redirect source owner"
    owner_distance = pointer_distance(redirect_owner, source_owner)
    assert 1 <= owner_distance < 64, "backend redirect source was not older than the old MMIO owner"

    assert pre_redirect["uncache_state"] == IFU_WAIT_RESP, "old request was not pending in IFU WAIT_RESP"
    assert pre_redirect["entry_state"] == ENTRY_REFILL_RESP, "old entry was not in REFILL_RESP"
    assert pre_redirect["tl_d_valid"] == 0, "D already arrived before redirect"

    redirects = [sample for sample in samples if sample["backend_redirect"] == 1]
    assert len(redirects) == 1, "expected exactly one backend redirect"
    redirect = redirects[0]
    redirect_cycle = redirect["cycle"]
    assert redirect_cycle > pre_redirect["cycle"], "redirect was not after the before-D point"

    flushes = [
        sample for sample in samples
        if sample["ifu_flush"] == 1 and redirect_cycle <= sample["cycle"] <= redirect_cycle + 1
    ]
    assert flushes, "backend redirect did not flush IFU on its edge or next phase"

    after_redirect = sorted(
        (sample for sample in samples if sample["cycle"] > redirect_cycle),
        key=lambda sample: sample["cycle"],
    )
    d_samples = [sample for sample in after_redirect if sample["tl_d_valid"] == 1]
    assert len(d_samples) == 1, "expected one naturally returned old D after redirect"
    old_d = d_samples[0]
    assert old_d["uncache_state"] == IFU_INVALID, "IFU accepted old D instead of staying idle"
    assert old_d["entry_state"] == ENTRY_REFILL_RESP, "old D did not target the pending entry"
    assert not old_d["finish"], "redirected old D raised IFU uncacheFinish"
    assert not old_d["to_valid"], "redirected old D drove IBuffer valid"

    for sample in after_redirect:
        assert not sample["finish"], "redirected old D raised IFU uncacheFinish"
        assert not sample["to_valid"], "redirected old D drove IBuffer valid"
        assert (sample["to_ftq_flag"], sample["to_ftq_value"]) != tuple(source_owner), (
            "old FTQ owner appeared on the IBuffer delivery port"
        )
        assert not (sample["instr_resp_valid"] == 1 and sample["uncache_state"] == IFU_WAIT_RESP), (
            "old InstrUncache response was consumed by a live IFU WAIT_RESP owner"
        )

    assert any(
        sample["cycle"] > old_d["cycle"] and sample["entry_state"] == ENTRY_INVALID
        for sample in samples
    ), "pending InstrUncache entry did not retire after the ignored old response"
    return {
        "source_pc": hex(source_pc),
        "recovery_pc": hex(recovery_pc),
        "source_owner": list(source_owner),
        "redirect_owner": list(redirect_owner),
        "source_owner_distance": owner_distance,
        "redirect_cycle": redirect_cycle,
        "ifu_flush_cycle": flushes[0]["cycle"],
        "old_d_cycle": old_d["cycle"],
        "old_d_consumer": "inactive-owned",
        "old_entry_retired": True,
        "old_source_observed": False,
        "canonical_hint_only": True,
        "bin_1103_condition_met": True,
    }

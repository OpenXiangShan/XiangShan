from __future__ import annotations

from typing import Any, Optional

from ..common.dut import _read
from ..common.fetch_memory import _read_expected_fetch_raw, _recover_unavailable_instr
from ..common.utils import circular_distance
from ....support.ifu_native_aliases import read_last_in_ftq
from ....support.pc_utils import fold_pc
from ....support.rvc_decoder import expand_rvc
from .owner_v3_funcov import mark_owner_v3_checked


_IFU_INTERNAL_PREFIXES = (
    "Frontend_top.Frontend.inner_ifu.",
    "Frontend_top.Frontend._inner_ifu_",
    "inner_ifu.",
)
_IFU_OUTPUT_SLOT_COUNT = 36
_FETCH_BLOCK_INST_COUNT = 32
_IBUFFER_ENTRY_COUNT = 48
_FETCH_EXCEPTION_VALUES = frozenset({1, 2, 3, 5})
_INVALID_TAKEN_S2_TIMEOUT_CYCLES = 16
_INVALID_TAKEN_HOLD_TIMEOUT_CYCLES = 512
_GUARDED_PC_ADDR_WIDTH = 50
_OWNER_ADDRESS_BOUNDARY_BYTES = 0x2000


def _read_ifu_internal(recorder, dut, stem: str) -> Optional[int]:
    return recorder._read_first_dut_signal(
        dut,
        tuple(prefix + str(stem) for prefix in _IFU_INTERNAL_PREFIXES),
    )


def _read_ifu_internal_with_path(
    recorder, dut, stem: str
) -> tuple[Optional[int], Optional[str]]:
    for prefix in _IFU_INTERNAL_PREFIXES:
        path = prefix + str(stem)
        value = recorder._try_read_dut_signal(dut, path)
        if value is not None:
            return int(value), path
    return None, None


def _read_ifu_request_is_uncache(recorder, dut, stage: str) -> Optional[int]:
    """Reconstruct the removed reqIsUncache predicate from current metadata.

    Unlike useUncacheFetch, request classification remains true when an
    uncacheable request carries a fetch exception.  That distinction is
    required before promoting cacheable exception evidence.
    """
    stage = str(stage)
    valid_stem = "s1_valid" if stage == "s1" else "s2_valid_valid"
    meta_stem = "s1_icacheMetaIn_0" if stage == "s1" else "s2_icacheMeta_0"
    valid = _read_ifu_internal(recorder, dut, valid_stem)
    pmp_mmio = _read_ifu_internal(recorder, dut, f"{meta_stem}_pmpMmio")
    pbmt = _read_ifu_internal(recorder, dut, f"{meta_stem}_itlbPbmt")
    if None not in {valid, pmp_mmio, pbmt}:
        return int(
            int(valid) == 1
            and (int(pmp_mmio) == 1 or int(pbmt) in {1, 2})
        )
    # This fallback keeps focused model tests useful without weakening the
    # generated-DUT path, whose metadata signals are contract-checked.
    return _read_ifu_internal(recorder, dut, f"{stage}_useUncacheFetch")


def _record_cfi_offset_risk_once(
    recorder,
    cycle: int,
    risk: str,
    **observations: Any,
) -> None:
    key = (str(risk), tuple(sorted((str(k), repr(v)) for k, v in observations.items())))
    seen = getattr(recorder, "_ifu_predecode_cfi_offset_risks", set())
    if key in seen:
        return
    seen.add(key)
    recorder._ifu_predecode_cfi_offset_risks = seen
    recorder.risk_observations.append(
        {"cycle": int(cycle), "risk": str(risk), **observations}
    )


def _record_preclip_witness_risk_once(
    recorder,
    cycle: int,
    event: str,
    **observations: Any,
) -> None:
    seen = getattr(recorder, "_ifu_preclip_witness_risks", set())
    key = (str(event), repr(observations))
    if key in seen:
        return
    seen.add(key)
    recorder._ifu_preclip_witness_risks = seen
    recorder.risk_observations.append(
        {"event": str(event), "cycle": int(cycle), **observations}
    )


def _record_predchecker_jalr_form_candidate(
    recorder,
    cycle: int,
    forms: set[tuple[str, int]],
    entries: list[dict[str, Any]],
) -> None:
    """Expose partial JALR-form observation without promoting an owner leaf."""

    observed = tuple(sorted((str(kind), int(width)) for kind, width in forms))
    if not observed:
        return
    previous = getattr(recorder, "_ifu_owner_reported_jalr_forms", ())
    if observed == previous:
        return
    recorder._ifu_owner_reported_jalr_forms = observed
    recorder.risk_observations.append(
        {
            "event": "ifu_predchecker_correct_jalr_form_candidate",
            "cycle": int(cycle),
            "observed_correct_jalr_forms": [list(form) for form in observed],
            "taken_jalr_entries": [
                entry
                for entry in entries
                if entry["pred_taken"] == 1 and entry["branch_type"] == 3
            ],
            "coverage_promotion": "none",
        }
    )


def _taken_jalr_form(entry: dict[str, Any]) -> tuple[str, int] | None:
    if entry["pred_taken"] != 1 or entry["branch_type"] != 3:
        return None
    if entry["ras_action"] & 1:
        kind = "ret"
    elif entry["ras_action"] & 2:
        kind = "call"
    else:
        kind = "jalr"
    return kind, int(entry["is_rvc"])


def _record_predchecker_taken_jalr_form_observation(
    recorder,
    cycle: int,
    entries: list[dict[str, Any]],
    faults: list[dict[str, Any]],
) -> None:
    """Record raw taken forms so co-faults cannot be mistaken for misses."""

    forms = tuple(
        sorted(form for entry in entries if (form := _taken_jalr_form(entry)) is not None)
    )
    if not forms:
        return
    previous = getattr(recorder, "_ifu_owner_reported_taken_jalr_forms", ())
    if forms == previous:
        return
    recorder._ifu_owner_reported_taken_jalr_forms = forms
    recorder.risk_observations.append(
        {
            "event": "ifu_predchecker_taken_jalr_form_observation",
            "cycle": int(cycle),
            "observed_taken_jalr_forms": [list(form) for form in forms],
            "same_request_faults": [
                str(entry["fault"]) for entry in faults if entry["fault"] is not None
            ],
            "eligible_for_bin973": not bool(faults),
            "coverage_promotion": "none",
        }
    )


def _read_ifu_output_slot(recorder, dut, field: str, slot: int, suffix: str = "") -> Optional[int]:
    if field == "isLastInFtqEntry" and not suffix:
        projection = read_last_in_ftq(lambda name: recorder._try_read_dut_signal(dut, name), int(slot))
        witnesses = getattr(recorder, "_ifu_last_in_ftq_projections", {})
        if projection is None:
            witnesses.pop(int(slot), None)
            recorder._ifu_last_in_ftq_projections = witnesses
            return None
        witnesses[int(slot)] = {
            "value": projection.value, "expression": projection.expression,
            "source_values": projection.source_values,
            "snapshot_cycle": getattr(recorder, "_cycle_snapshot_cycle", None),
        }
        recorder._ifu_last_in_ftq_projections = witnesses
        return projection.value
    return _read_ifu_internal(recorder, dut, f"io_toIBuffer_bits_{field}_{int(slot)}{suffix}")


def _read_packed_exception_mask(recorder, dut) -> Optional[int]:
    """Read the current packed toIBuffer exceptionMask ([35:0])."""

    return _read_ifu_internal(recorder, dut, "io_toIBuffer_bits_exceptionMask")


def _read_exception_mask_bit(recorder, dut, slot: int) -> Optional[int]:
    packed = _read_packed_exception_mask(recorder, dut)
    if packed is None:
        return None
    return (int(packed) >> int(slot)) & 1


def _read_ibuffer_internal(recorder, dut, stem: str) -> Optional[int]:
    return recorder._read_first_dut_signal(
        dut,
        (
            "Frontend_top.Frontend.inner_ibuffer." + str(stem),
            "Frontend_top.Frontend.inner_ibuffer.__Vtogcov__" + str(stem),
            "Frontend_top.Frontend._inner_ibuffer_" + str(stem),
        ),
    )


def _ibuffer_pointer(flag: Optional[int], value: Optional[int]) -> Optional[tuple[int, int]]:
    if flag is None or value is None:
        return None
    return int(flag), int(value)


def _advance_ibuffer_pointer(pointer: tuple[int, int], count: int) -> tuple[int, int]:
    absolute = (int(pointer[0]) & 1) * _IBUFFER_ENTRY_COUNT + int(pointer[1])
    advanced = (absolute + int(count)) % (2 * _IBUFFER_ENTRY_COUNT)
    return advanced // _IBUFFER_ENTRY_COUNT, advanced % _IBUFFER_ENTRY_COUNT


def _ibuffer_pointer_distance(
    newer: tuple[int, int], older: tuple[int, int]
) -> int:
    newer_absolute = (int(newer[0]) & 1) * _IBUFFER_ENTRY_COUNT + int(newer[1])
    older_absolute = (int(older[0]) & 1) * _IBUFFER_ENTRY_COUNT + int(older[1])
    return (newer_absolute - older_absolute) % (2 * _IBUFFER_ENTRY_COUNT)


def _read_ibuffer_state(recorder, dut) -> dict[str, Any]:
    enq_pointer = _ibuffer_pointer(
        _read_ibuffer_internal(recorder, dut, "enqPtrDup_0_flag"),
        _read_ibuffer_internal(recorder, dut, "enqPtrDup_0_value"),
    )
    deq_pointer = _ibuffer_pointer(
        _read_ibuffer_internal(recorder, dut, "deqPtrVec_0_flag"),
        _read_ibuffer_internal(recorder, dut, "deqPtrVec_0_value"),
    )
    head_values = (
        _read_ibuffer_internal(recorder, dut, "outputEntries_0_bits_foldpc"),
        _read_ibuffer_internal(recorder, dut, "outputEntries_0_bits_ftqPtr_flag"),
        _read_ibuffer_internal(recorder, dut, "outputEntries_0_bits_ftqPtr_value"),
        _read_ibuffer_internal(recorder, dut, "outputEntries_0_bits_instrEndOffset"),
        _read_ibuffer_internal(recorder, dut, "outputEntries_0_bits_inst"),
    )
    head_identity = (
        None
        if any(value is None for value in head_values)
        else tuple(int(value) for value in head_values)
    )
    return {
        "num_valid": _read_ibuffer_internal(recorder, dut, "numValid"),
        "enq_pointer": enq_pointer,
        "deq_pointer": deq_pointer,
        "head_valid": _read_ibuffer_internal(recorder, dut, "outputEntries_0_valid"),
        "head_identity": head_identity,
        "head_pc_encoding": "foldpc",
        "flush": recorder._read_first_dut_signal(
            dut,
            (
                "Frontend_top.Frontend.inner_needFlush",
                "Frontend_top.Frontend.__Vtogcov__inner_needFlush",
            ),
        ),
        "backend_can_accept": recorder._read_first_dut_signal(
            dut,
            (
                "Frontend_top.io_backend_toIBuf_decodeCanAccept",
                "Frontend_top.__Vtogcov__io_backend_toIBuf_decodeCanAccept",
            ),
        ),
    }


def _ibuffer_state_complete(state: dict[str, Any]) -> bool:
    return all(
        state.get(field) is not None
        for field in (
            "num_valid",
            "enq_pointer",
            "deq_pointer",
            "head_valid",
            "head_identity",
            "flush",
            "backend_can_accept",
        )
    )


def _read_predchecker(recorder, dut, stem: str) -> Optional[int]:
    value = recorder._read_first_dut_signal(
        dut,
        (
            "Frontend_top.Frontend.inner_ifu.predChecker." + str(stem),
        ),
    )
    if value is not None:
        return value
    return _read_ifu_internal(recorder, dut, f"predChecker.{stem}")


def _read_predchecker_with_path(
    recorder, dut, stem: str
) -> tuple[Optional[int], Optional[str]]:
    """Read a PredChecker probe and retain the concrete DUT path used."""

    for prefix in (
        "Frontend_top.Frontend.inner_ifu.predChecker.",
    ):
        path = prefix + str(stem)
        value = recorder._try_read_dut_signal(dut, path)
        if value is not None:
            return int(value), path
    return _read_ifu_internal_with_path(recorder, dut, f"predChecker.{stem}")


def _read_predchecker_or_ifu(recorder, dut, pred_stem: str, ifu_stem: str) -> Optional[int]:
    value = _read_predchecker(recorder, dut, pred_stem)
    if value is not None:
        return value
    return _read_ifu_internal(recorder, dut, ifu_stem)


def _read_ftq_first(recorder, dut, *stems: str) -> Optional[int]:
    return recorder._read_first_dut_signal(
        dut,
        tuple(
            prefix + str(stem)
            for stem in stems
            for prefix in (
                "Frontend_top.Frontend.inner_ftq.",
                "Frontend_top.Frontend._inner_ftq_",
                "Frontend_top.Frontend.inner_ftq.__Vtogcov__",
            )
        ),
    )


def _read_gpaddr_output(recorder, dut, stem: str) -> Optional[int]:
    return _read_gpaddr_output_with_path(recorder, dut, stem)[0]


def _read_gpaddr_output_with_path(recorder, dut, stem: str):
    value, path = _read_ifu_internal_with_path(recorder, dut, f"io_toBackend_gpAddrMem_{stem}")
    if value is not None:
        return value, path
    for path in (
        f"Frontend_top.io_backend_fromIfu_gpAddrMem_{stem}",
        f"Frontend_top.__Vtogcov__io_backend_fromIfu_gpAddrMem_{stem}",
    ):
        value = recorder._try_read_dut_signal(dut, path)
        if value is not None:
            return int(value), path
    return None, None


_FRONTEND_TRIGGER_PREFIXES = (
    "Frontend_top.Frontend.inner_ifu.frontendTrigger.__Vtogcov__",
    "Frontend_top.Frontend.inner_ifu.frontendTrigger.",
)
_FRONTEND_TRIGGER_CONFIG_FIELDS = ("matchType", "select", "timing", "action", "chain", "tdata2")
_FRONTEND_TRIGGER_PC_FIELDS = ("matchType", "select", "action", "chain", "tdata2")


def _read_frontend_trigger(recorder, dut, stem: str) -> Optional[int]:
    for prefix in _FRONTEND_TRIGGER_PREFIXES:
        path = prefix + str(stem)
        value = recorder._try_read_dut_signal(dut, path)
        if value is not None:
            paths = getattr(recorder, "_ifu_frontend_trigger_signal_paths", {})
            paths[str(stem)] = path
            recorder._ifu_frontend_trigger_signal_paths = paths
            return int(value)
    return None


def _frontend_trigger_config(recorder, dut, slot: int) -> tuple[Optional[int], ...]:
    values = tuple(
        _read_frontend_trigger(recorder, dut, f"tdataVec_{int(slot)}_{field}")
        for field in _FRONTEND_TRIGGER_CONFIG_FIELDS
    )
    # None stays explicitly unknown. Timing-independent leaves use only the
    # five real fields; BIN-1000 still requires actual timing observations.
    return values


def _frontend_trigger_compare(pc: int, match_type: int, tdata2: int) -> bool:
    if int(match_type) == 0:
        return int(pc) == int(tdata2)
    if int(match_type) == 2:
        return int(pc) >= int(tdata2)
    if int(match_type) == 3:
        return int(pc) < int(tdata2)
    return False


def _frontend_trigger_can_fire_name(lane: int, slot: int) -> str:
    if int(lane) == 0:
        return f"triggerCanFireVec_{int(slot)}"
    return f"triggerCanFireVec_{int(lane)}_{int(slot)}"


def _frontend_trigger_state(recorder) -> dict[str, Any]:
    state = getattr(recorder, "_ifu_frontend_trigger_state", None)
    if state is None:
        state = {
            "last_configs": None,
            "verified_updates": {},
            "update_samples": {},
            "enable_samples": {},
            "match_type_samples": {0: set(), 2: set(), 3: set()},
            "suppression_samples": set(),
            "chain_samples": set(),
            "action_samples": set(),
            "s2_transaction_baselines": {},
            "s2_transaction_missing": set(),
            "held_trigger": None,
            "marked": set(),
            "timing_observable": None,
        }
        recorder._ifu_frontend_trigger_state = state
    return state


def _mark_frontend_trigger_once(
    recorder,
    state: dict[str, Any],
    bin_id: str,
    cycle: int,
    observations: dict[str, Any],
) -> None:
    if str(bin_id) in state["marked"]:
        return
    if mark_owner_v3_checked(
        recorder,
        str(bin_id),
        int(cycle),
        {**observations,
         "required_config_fields": list(_FRONTEND_TRIGGER_CONFIG_FIELDS if str(bin_id) == "BIN-1000"
                                        else _FRONTEND_TRIGGER_PC_FIELDS),
         "observed_timing": [config[2] for config in (state.get("last_configs") or ())],
         "trigger_signal_paths": dict(getattr(recorder, "_ifu_frontend_trigger_signal_paths", {}))},
        producer="ifu_frontend_trigger_v3_sampler",
    ):
        state["marked"].add(str(bin_id))


def _read_frontend_trigger_s2_transaction(recorder, dut, lane: int) -> Optional[dict[str, int]]:
    """Read the registered S2 payload needed to prove trigger lane semantics."""

    prefix = f"s2_alignedInstrVec_{int(lane)}"
    pd_prefix = f"s2_alignedPdInfoVec_{int(lane)}"
    values = {
        "instr": _read_ifu_internal(recorder, dut, f"{prefix}_data"),
        "pc_addr": _read_ifu_internal(recorder, dut, f"s2_alignedInstrPcVec_{int(lane)}_addr"),
        "is_rvc": _read_ifu_internal(recorder, dut, f"{prefix}_isRvc"),
        "pred_taken": _read_ifu_internal(recorder, dut, f"{prefix}_isPredTaken"),
        "invalid_taken": _read_ifu_internal(recorder, dut, f"{prefix}_invalidTaken"),
        "block_sel": _read_ifu_internal(recorder, dut, f"{prefix}_blockSel"),
        "is_cross_block_instr": _read_ifu_internal(
            recorder, dut, f"{prefix}_isCrossBlockInstr"
        ),
        "end_offset": _read_ifu_internal(recorder, dut, f"{prefix}_endOffset"),
        "pd_is_rvc": _read_ifu_internal(recorder, dut, f"{pd_prefix}_isRVC"),
        "branch_type": _read_ifu_internal(
            recorder, dut, f"{pd_prefix}_brAttribute_branchType"
        ),
        "ras_action": _read_ifu_internal(
            recorder, dut, f"{pd_prefix}_brAttribute_rasAction"
        ),
        "jump_offset_addr": _read_ifu_internal(
            recorder, dut, f"s2_alignedJumpOffsetVec_{int(lane)}_addr"
        ),
        "expanded": _read_ifu_internal(
            recorder, dut, f"s2_expandedInstrDataVec_{int(lane)}"
        ),
        "exception_mask": _read_exception_mask_bit(recorder, dut, int(lane)),
    }
    missing = tuple(name for name, value in values.items() if value is None)
    if missing:
        return None
    return {name: int(value) for name, value in values.items()}


def _sample_frontend_trigger(recorder, dut, cycle: int) -> None:
    state = _frontend_trigger_state(recorder)
    configs = tuple(_frontend_trigger_config(recorder, dut, slot) for slot in range(4))
    missing_required = any(
        value is None for config in configs for index, value in enumerate(config) if index != 2
    )
    timing_observable = tuple(config[2] is not None for config in configs)
    timing_transition = state.get("timing_observable") is None
    if state.get("timing_observable") is not None and state.get("timing_observable") != timing_observable:
        # A capability transition cannot join proofs collected under different
        # observable contracts. Stable unavailable timing need not suppress
        # independent PC/config predicates forever.
        recorder._ifu_frontend_trigger_state = None
        state = _frontend_trigger_state(recorder)
    state["timing_observable"] = timing_observable
    if missing_required or not all(timing_observable):
        missing = [f"tdataVec_{slot}_{field}"
                   for slot, config in enumerate(configs)
                   for field, value in zip(_FRONTEND_TRIGGER_CONFIG_FIELDS, config) if value is None]
        affected = (["BIN-927", "BIN-928", *[f"BIN-{i}" for i in range(996, 1004)]]
                    if missing_required else ["BIN-1000"])
        previous = getattr(recorder, "_ifu_frontend_trigger_config_gap", None)
        diagnostics = dict(
            first_cycle=int(cycle) if previous is None else previous["first_cycle"],
            last_cycle=int(cycle), active=True,
            rejected_samples=1 if previous is None else previous["rejected_samples"] + 1,
            missing=missing,
            attempted_paths={stem: [prefix + stem for prefix in _FRONTEND_TRIGGER_PREFIXES]
                             for stem in missing},
            affected_bin_ids=affected,
            coverage_promotion="none_for_affected_bins", pending_history_discarded=missing_required,
        )
        # Preserve capability failures outside the bounded recent-risk tail;
        # otherwise ordinary later risks can silently erase a permanent gap.
        recorder._ifu_frontend_trigger_config_gap = diagnostics
        _record_preclip_witness_risk_once(
            recorder, cycle, "frontend_trigger_config_probe_missing",
            missing=missing,
            attempted_paths={stem: [prefix + stem for prefix in _FRONTEND_TRIGGER_PREFIXES]
                             for stem in missing},
            affected_bin_ids=affected,
            coverage_promotion="none_for_affected_bins", pending_history_discarded=missing_required,
        )
        # A sampling gap cannot bridge verified updates, baseline payloads,
        # held identities or multi-configuration samples from before the gap.
        # Do not infer constant timing from a missing pin / source comment.
        if missing_required:
            recorder._ifu_frontend_trigger_state = None
            return
        state["chain_samples"].clear()
    if not all(timing_observable) and timing_transition:
        # First observation under an ABI without timing must not inherit
        # update/held/baseline history constructed by an older contract.
        state["verified_updates"].clear()
        state["update_samples"].clear()
        state["enable_samples"].clear()
        state["s2_transaction_baselines"].clear()
        state["held_trigger"] = None
    elif all(timing_observable):
        gap = getattr(recorder, "_ifu_frontend_trigger_config_gap", None)
        if gap is not None:
            gap["active"] = False

    update_valid = _read_ifu_internal(recorder, dut, "io_frontendTrigger_tUpdate_valid")
    update_addr = _read_ifu_internal(recorder, dut, "io_frontendTrigger_tUpdate_bits_addr")
    if update_valid == 1 and update_addr is not None:
        slot = int(update_addr) & 0x3
        input_values = tuple(
            _read_ifu_internal(
                recorder,
                dut,
                f"io_frontendTrigger_tUpdate_bits_tdata_{field}",
            )
            for field in ("matchType", "select", "timing", "action", "chain", "tdata2")
        )
        previous = state.get("last_configs")
        non_target_stable = previous is not None and all(
            configs[index] == previous[index] for index in range(4) if index != slot
        )
        if not any(value is None for index, value in enumerate(input_values) if index != 2):
            input_config = tuple(None if value is None else int(value) for value in input_values)
            if configs[slot] == input_config and non_target_stable:
                signature = (slot, *input_config)
                state["verified_updates"][signature] = {
                    "cycle": int(cycle),
                    "slot": slot,
                    "config": input_config,
                    "non_target_configs_unchanged": True,
                }

    state["last_configs"] = configs

    s2_valid = _read_ifu_internal(recorder, dut, "s2_valid_valid")
    s2_flush = _read_ifu_internal(recorder, dut, "s2_flush")
    valid_mask = _read_ifu_internal(recorder, dut, "s2_alignedInstrValid")
    output_valid = _read_ifu_internal(recorder, dut, "io_toIBuffer_valid")
    output_ready = _read_ifu_internal(recorder, dut, "io_toIBuffer_ready")
    output_enq = _read_ifu_internal(recorder, dut, "io_toIBuffer_bits_enqEnable")

    if s2_flush == 1:
        held = state.get("held_trigger")
        backend_redirect = _read_ifu_internal(
            recorder, dut, "io_fromFtq_redirect_valid"
        )
        if held is not None and backend_redirect == 1 and output_valid == 0:
            same_identity = all(
                _read_ifu_internal(recorder, dut, f"s2_alignedInstrPcVec_{lane['lane']}_addr")
                == (int(lane["pc"]) >> 1)
                and _read_ifu_output_slot(recorder, dut, "foldpc", lane["lane"])
                == fold_pc(int(lane["pc"]))
                and _read_ifu_output_slot(
                    recorder, dut, "ftqPtr", lane["lane"], "_flag"
                )
                == lane["ftq_flag"]
                and _read_ifu_output_slot(
                    recorder, dut, "ftqPtr", lane["lane"], "_value"
                )
                == lane["ftq_value"]
                for lane in held["lanes"]
            )
            if same_identity:
                _mark_frontend_trigger_once(
                    recorder,
                    state,
                    "BIN-1003",
                    cycle,
                    {
                        "event": "frontend_trigger_held_identity_flushed",
                        "held_cycle": held["cycle"],
                        "flush_cycle": int(cycle),
                        "held_lanes": held["lanes"],
                        "backend_redirect": int(backend_redirect),
                        "s2_flush": int(s2_flush),
                        "to_ibuffer_valid_during_flush": int(output_valid),
                        "same_pc_ftq_identity_during_flush": True,
                        "old_identity_delivery_suppressed": True,
                    },
                )
            else:
                _record_preclip_witness_risk_once(
                    recorder, cycle, "frontend_trigger_flush_identity_mismatch",
                    held_lanes=held.get("lanes", []), backend_redirect=int(backend_redirect),
                    output_valid=output_valid, coverage_promotion="none",
                )
        elif backend_redirect == 1 and output_valid == 0:
            _record_preclip_witness_risk_once(
                recorder, cycle, "frontend_trigger_flush_without_held_identity",
                coverage_promotion="none",
            )
        state["held_trigger"] = None
        return

    if s2_valid != 1 or valid_mask is None:
        return

    debug_mode = _read_ifu_internal(recorder, dut, "io_frontendTrigger_debugMode")
    can_raise_bp = _read_ifu_internal(
        recorder, dut, "io_frontendTrigger_triggerCanRaiseBpExp"
    )
    if debug_mode is None or can_raise_bp is None:
        return

    enable = tuple(
        _read_frontend_trigger(recorder, dut, f"triggerEnableVec_{slot}")
        for slot in range(4)
    )
    if any(value is None for value in enable):
        return
    enable = tuple(int(value) for value in enable if value is not None)

    lanes: list[dict[str, Any]] = []
    for lane in range(_IFU_OUTPUT_SLOT_COUNT):
        if not (int(valid_mask) & (1 << lane)):
            continue
        pc_encoded = _read_ifu_internal(recorder, dut, f"s2_alignedInstrPcVec_{lane}_addr")
        if pc_encoded is None:
            continue
        pc = int(pc_encoded) << 1
        hits = tuple(
            _read_frontend_trigger(recorder, dut, f"triggerHitVec_{lane}_{slot}")
            for slot in range(3)
        )
        can_fire = tuple(
            _read_frontend_trigger(
                recorder,
                dut,
                _frontend_trigger_can_fire_name(lane, slot),
            )
            for slot in range(4)
        )
        output_triggered = _read_ifu_output_slot(recorder, dut, "triggered", lane)
        if any(value is None for value in (*hits, *can_fire)):
            continue
        lane_observation = {
            "lane": lane,
            "pc": pc,
            "hits": tuple(int(value) for value in hits if value is not None),
            "can_fire": tuple(int(value) for value in can_fire if value is not None),
            "output_triggered": None
            if output_triggered is None
            else int(output_triggered),
        }
        lanes.append(lane_observation)

        s2_transaction = _read_frontend_trigger_s2_transaction(recorder, dut, lane)
        trigger_hit_slots = [
            slot
            for slot, value in enumerate(lane_observation["hits"])
            if int(value) == 1
        ]
        if s2_transaction is None:
            if trigger_hit_slots:
                missing_key = (int(lane), tuple(trigger_hit_slots))
                if missing_key not in state["s2_transaction_missing"]:
                    state["s2_transaction_missing"].add(missing_key)
                    recorder.risk_observations.append(
                        {
                            "event": "frontend_trigger_s2_transaction_probe_missing",
                            "cycle": int(cycle),
                            "lane": int(lane),
                            "trigger_hit_slots": trigger_hit_slots,
                            "coverage_promotion": "none",
                        }
                    )
        else:
            s2_pc = int(s2_transaction["pc_addr"]) << 1
            s2_transaction["pc"] = s2_pc
            no_trigger_hit = not trigger_hit_slots
            if no_trigger_hit:
                state["s2_transaction_baselines"][s2_pc] = {
                    key: value
                    for key, value in s2_transaction.items()
                    if key not in {"exception_mask", "pc"}
                }

            for slot in trigger_hit_slots:
                config = configs[slot] if slot < len(configs) else None
                if config is None:
                    continue
                match_type, select, _timing, _action, _chain, tdata2 = config
                expected_hit = int(
                    _frontend_trigger_compare(s2_pc, match_type, tdata2)
                    and enable[slot] == 1
                    and select == 0
                    and int(debug_mode) == 0
                )
                if expected_hit != 1 or s2_pc != int(pc):
                    continue
                trigger_evidence = {
                    "event": "frontend_trigger_s2_lane_consistency",
                    "cycle": int(cycle),
                    "lane": int(lane),
                    "trigger_slot": int(slot),
                    "pc": int(pc),
                    "s2_transaction": s2_transaction,
                    "trigger_config": list(config),
                    "trigger_hit_slots": trigger_hit_slots,
                    "pc_matches_s2_lane": True,
                }
                _mark_frontend_trigger_once(
                    recorder, state, "BIN-927", cycle, trigger_evidence
                )
                baseline = state["s2_transaction_baselines"].get(s2_pc)
                if baseline is not None:
                    current = {
                        key: value
                        for key, value in s2_transaction.items()
                        if key not in {"exception_mask", "pc"}
                    }
                    if current == baseline:
                        _mark_frontend_trigger_once(
                            recorder,
                            state,
                            "BIN-928",
                            cycle,
                            {
                                **trigger_evidence,
                                "baseline_s2_transaction": baseline,
                                "s2_transaction_unchanged": True,
                                "predchecker_input_unchanged": True,
                            },
                        )

        for slot, config in enumerate(configs[:3]):
            match_type, select, timing, action, chain, tdata2 = config
            raw_match = _frontend_trigger_compare(pc, match_type, tdata2)
            actual_hit = lane_observation["hits"][slot]
            expected_hit = int(
                raw_match
                and enable[slot] == 1
                and select == 0
                and int(debug_mode) == 0
            )
            if actual_hit != expected_hit:
                recorder.risk_observations.append(
                    {
                        "event": "frontend_trigger_compare_mismatch",
                        "cycle": int(cycle),
                        "lane": lane,
                        "slot": slot,
                        "pc": pc,
                        "config": list(config),
                        "enable": enable[slot],
                        "debug_mode": int(debug_mode),
                        "expected_hit": expected_hit,
                        "actual_hit": actual_hit,
                    }
                )
                continue

            signature = (slot, *config)
            if signature in state["verified_updates"] and select == 0 and int(debug_mode) == 0:
                samples = state["update_samples"].setdefault(signature, set())
                samples.add("hit" if actual_hit == 1 else "miss")
                if {"hit", "miss"} <= samples:
                    _mark_frontend_trigger_once(
                        recorder,
                        state,
                        "BIN-996",
                        cycle,
                        {
                            "event": "frontend_trigger_update_applied",
                            **state["verified_updates"][signature],
                            "pc": pc,
                            "observed_outcomes": sorted(samples),
                        },
                    )

            if raw_match and select == 0 and int(debug_mode) == 0:
                enable_key = (slot, *config, pc)
                samples = state["enable_samples"].setdefault(enable_key, set())
                if enable[slot] == 0 and actual_hit == 0:
                    samples.add("disabled")
                if enable[slot] == 1 and actual_hit == 1:
                    samples.add("enabled")
                if {"disabled", "enabled"} <= samples:
                    _mark_frontend_trigger_once(
                        recorder,
                        state,
                        "BIN-997",
                        cycle,
                        {
                            "event": "frontend_trigger_enable_toggle",
                            "slot": slot,
                            "pc": pc,
                            "config": list(config),
                            "observed_states": sorted(samples),
                        },
                    )

            if match_type in state["match_type_samples"] and enable[slot] == 1 and select == 0 and int(debug_mode) == 0:
                state["match_type_samples"][match_type].add(
                    "hit" if actual_hit == 1 else "miss"
                )
                if all(
                    {"hit", "miss"} <= state["match_type_samples"][mode]
                    for mode in (0, 2, 3)
                ):
                    _mark_frontend_trigger_once(
                        recorder,
                        state,
                        "BIN-998",
                        cycle,
                        {
                            "event": "frontend_trigger_match_types",
                            "mode_outcomes": {
                                str(mode): sorted(state["match_type_samples"][mode])
                                for mode in (0, 2, 3)
                            },
                            "last_lane": lane,
                            "last_pc": pc,
                        },
                    )

            if raw_match and enable[slot] == 1 and actual_hit == 0:
                if select == 1:
                    state["suppression_samples"].add("select")
                if int(debug_mode) == 1:
                    state["suppression_samples"].add("debug")
                if {"select", "debug"} <= state["suppression_samples"]:
                    _mark_frontend_trigger_once(
                        recorder,
                        state,
                        "BIN-999",
                        cycle,
                        {
                            "event": "frontend_trigger_match_suppressed",
                            "slot": slot,
                            "lane": lane,
                            "pc": pc,
                            "config": list(config),
                            "suppression_modes": sorted(state["suppression_samples"]),
                        },
                    )

        if len(configs) >= 2:
            first = configs[0]
            second = configs[1]
            if (
                first[2] is not None and second[2] is not None
                and first[4] == 1
                and second[4] == 0
                and lane_observation["hits"][0] == 1
                and lane_observation["hits"][1] == 1
                and lane_observation["can_fire"][0] == 0
            ):
                if first[2] == second[2] and lane_observation["can_fire"][1] == 1:
                    state["chain_samples"].add("chain_pass")
                if first[2] != second[2] and lane_observation["can_fire"][1] == 0:
                    state["chain_samples"].add("timing_block")
                if {"chain_pass", "timing_block"} <= state["chain_samples"]:
                    _mark_frontend_trigger_once(
                        recorder,
                        state,
                        "BIN-1000",
                        cycle,
                        {
                            "event": "frontend_trigger_chain_timing",
                            "lane": lane,
                            "pc": pc,
                            "configs": [list(first), list(second)],
                            "hits": list(lane_observation["hits"][:2]),
                            "can_fire": list(lane_observation["can_fire"][:2]),
                            "observed_states": sorted(state["chain_samples"]),
                        },
                    )

        firing_slots = [
            slot for slot, value in enumerate(lane_observation["can_fire"]) if value == 1
        ]
        if len(firing_slots) == 1 and output_triggered is not None:
            firing_slot = firing_slots[0]
            action = configs[firing_slot][3]
            if action == 1 and int(output_triggered) == 1:
                state["action_samples"].add("debug_action")
            if action == 0 and int(can_raise_bp) == 1 and int(output_triggered) == 0:
                state["action_samples"].add("breakpoint_action")
            if {"debug_action", "breakpoint_action"} <= state["action_samples"]:
                _mark_frontend_trigger_once(
                    recorder,
                    state,
                    "BIN-1001",
                    cycle,
                    {
                        "event": "frontend_trigger_action_generation",
                        "lane": lane,
                        "pc": pc,
                        "firing_slot": firing_slot,
                        "action": action,
                        "trigger_can_raise_bp": int(can_raise_bp),
                        "output_triggered": int(output_triggered),
                        "observed_actions": sorted(state["action_samples"]),
                    },
                )

    if output_valid == 1 and output_ready == 1 and output_enq is not None:
        state["held_trigger"] = None
        delivered = [lane for lane in lanes if int(output_enq) & (1 << lane["lane"])]
        firing_delivered = [lane for lane in delivered if sum(lane["can_fire"]) == 1]
        if len(firing_delivered) == 1:
            selected = firing_delivered[0]
            peers_clean = all(
                lane["output_triggered"] == 15
                for lane in delivered
                if lane["lane"] != selected["lane"] and sum(lane["can_fire"]) == 0
            )
            if selected["output_triggered"] in {0, 1} and peers_clean:
                _mark_frontend_trigger_once(
                    recorder,
                    state,
                    "BIN-1002",
                    cycle,
                    {
                        "event": "frontend_trigger_lane_delivery_alignment",
                        "selected_lane": selected,
                        "delivered_lanes": delivered,
                        "to_ibuffer_fire": True,
                        "peer_lanes_untriggered": True,
                    },
                )

    if output_valid == 1 and output_ready == 0 and output_enq is not None:
        held_lanes = []
        for lane in lanes:
            lane_index = int(lane["lane"])
            if not (int(output_enq) & (1 << lane_index)):
                continue
            if sum(lane["can_fire"]) != 1 or lane["output_triggered"] not in {0, 1}:
                continue
            ftq_flag = _read_ifu_output_slot(
                recorder, dut, "ftqPtr", lane_index, "_flag"
            )
            ftq_value = _read_ifu_output_slot(
                recorder, dut, "ftqPtr", lane_index, "_value"
            )
            if ftq_flag is None or ftq_value is None:
                continue
            held_lanes.append(
                {
                    "lane": lane_index,
                    "pc": int(lane["pc"]),
                    "ftq_flag": int(ftq_flag),
                    "ftq_value": int(ftq_value),
                    "can_fire": list(lane["can_fire"]),
                    "output_triggered": int(lane["output_triggered"]),
                }
            )
        if held_lanes:
            state["held_trigger"] = {
                "cycle": int(cycle),
                "lanes": held_lanes,
            }


def _sample_ftq_training_mask(recorder, dut, cycle: int) -> None:
    """Check the V3 FTQ mask after the first mispredict in one train entry."""

    source_valid = _read_ftq_first(
        recorder,
        dut,
        "resolveQueue.io_bpuTrain_valid",
        "_resolveQueue_io_bpuTrain_valid",
    )
    source_ready = _read_ftq_first(
        recorder,
        dut,
        "resolveQueue.io_bpuTrain_ready",
        "resolveQueue_io_bpuTrain_ready",
        "__Vtogcov__resolveQueue_io_bpuTrain_ready",
    )
    if source_valid == 1 and source_ready == 1:
        branches = []
        for index in range(8):
            valid = _read_ftq_first(
                recorder,
                dut,
                f"resolveQueue.io_bpuTrain_bits_branches_{index}_valid",
                f"_resolveQueue_io_bpuTrain_bits_branches_{index}_valid",
            )
            position = _read_ftq_first(
                recorder,
                dut,
                f"resolveQueue.io_bpuTrain_bits_branches_{index}_bits_cfiPosition",
                f"_resolveQueue_io_bpuTrain_bits_branches_{index}_bits_cfiPosition",
            )
            mispredict = _read_ftq_first(
                recorder,
                dut,
                f"resolveQueue.io_bpuTrain_bits_branches_{index}_bits_mispredict",
                f"_resolveQueue_io_bpuTrain_bits_branches_{index}_bits_mispredict",
            )
            if None in {valid, position, mispredict}:
                return
            if int(valid) == 1:
                branches.append(
                    {
                        "index": index,
                        "position": int(position),
                        "mispredict": int(mispredict),
                    }
                )
        mispredicts = [branch for branch in branches if branch["mispredict"] == 1]
        first_mispredict_position = min(
            (branch["position"] for branch in mispredicts), default=None
        )
        if first_mispredict_position is not None and any(
            branch["position"] > first_mispredict_position for branch in branches
        ):
            recorder._ifu_ftq_training_mask_pending = {
                "cycle": int(cycle),
                "branches": branches,
                "first_mispredict_position": int(first_mispredict_position),
            }

    pending = getattr(recorder, "_ifu_ftq_training_mask_pending", None)
    if pending is None or int(cycle) <= int(pending["cycle"]):
        return
    output_valid = _read_ftq_first(recorder, dut, "trainCache_valid")
    if output_valid != 1:
        if int(cycle) - int(pending["cycle"]) > 2:
            recorder._ifu_ftq_training_mask_pending = None
        return
    cached = []
    for index in range(8):
        valid = _read_ftq_first(
            recorder, dut, f"trainCache_bits_branches_{index}_valid"
        )
        if valid is None:
            return
        cached.append(int(valid))
    younger = [
        branch["index"]
        for branch in pending["branches"]
        if branch["position"] > pending["first_mispredict_position"]
    ]
    retained = [
        branch["index"]
        for branch in pending["branches"]
        if branch["position"] <= pending["first_mispredict_position"]
    ]
    if (
        younger
        and retained
        and all(cached[index] == 0 for index in younger)
        and all(cached[index] == 1 for index in retained)
    ):
        mark_owner_v3_checked(
            recorder,
            "BIN-958",
            cycle,
            {
                "event": "ftq_first_mispredict_training_mask",
                "resolve_cycle": int(pending["cycle"]),
                "branches": pending["branches"],
                "first_mispredict_position": pending["first_mispredict_position"],
                "train_cache_branch_valid": cached,
                "retained_branch_indices": retained,
                "younger_branch_indices": younger,
            },
            producer="ifu_ftq_training_mask_sampler",
        )
    recorder._ifu_ftq_training_mask_pending = None


def _decode_pruned_pc(encoded_pc: Optional[int]) -> Optional[int]:
    """Restore the byte address carried by the IFU PrunedAddr bundle.

    ``PrunedAddr.addr`` omits the instruction-alignment bit, so the generated
    DUT signal is a halfword address rather than a byte address.
    """

    if encoded_pc is None:
        return None
    return (int(encoded_pc) << 1) & ((1 << _GUARDED_PC_ADDR_WIDTH) - 1)


def _active_ifu_output_slots(enq_enable: int, valid_mask: int) -> list[int]:
    active_mask = int(enq_enable) & int(valid_mask)
    return [slot for slot in range(_IFU_OUTPUT_SLOT_COUNT) if active_mask & (1 << slot)]


def _sample_owner_address_boundary(
    recorder,
    dut,
    cycle: int,
    records: list[dict[str, Any]],
    *,
    exception_type: Optional[int],
    output_req_is_uncache: Optional[int],
) -> None:
    """Check BIN-900 at the two ends of the current 50-bit IFU PC space."""

    if output_req_is_uncache != 0 or exception_type is None or not records:
        return
    start_pc, start_path = _read_ifu_internal_with_path(
        recorder, dut, "s2_fetchBlock_0_startVAddr_addr"
    )
    start_pc_pruned_addr = start_pc
    start_pc = _decode_pruned_pc(start_pc)
    if start_pc is None:
        return

    address_limit = 1 << _GUARDED_PC_ADDR_WIDTH
    if int(start_pc) < _OWNER_ADDRESS_BOUNDARY_BYTES:
        region = "low"
    elif int(start_pc) >= address_limit - _OWNER_ADDRESS_BOUNDARY_BYTES:
        region = "high"
    else:
        return

    def in_region(pc: int) -> bool:
        if region == "low":
            return 0 <= int(pc) < _OWNER_ADDRESS_BOUNDARY_BYTES
        return address_limit - _OWNER_ADDRESS_BOUNDARY_BYTES <= int(pc) < address_limit

    # Ifu may leave ECC payload from an invalid fetch block on exceptionType.
    # Qualify the *accepted* entries, while independently rejecting a fault on
    # any valid fetch block. Missing scope probes must never imply a clean run.
    scope_fields = (
        "io_toIBuffer_valid", "io_toIBuffer_ready",
        "io_toIBuffer_bits_valid", "io_toIBuffer_bits_enqEnable",
        "io_toIBuffer_bits_exceptionMask", "io_toIBuffer_bits_exceptionType_value",
        "s2_fetchBlock_0_valid", "s2_fetchBlock_1_valid",
        "s2_icacheMeta_0_exception_value", "s2_icacheMeta_1_exception_value",
    )
    scope = {}
    scope_paths = {}
    for field in scope_fields:
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        if value is None or int(value) < 0:
            return
        scope[field] = int(value)
        scope_paths[field] = path
    if int(exception_type) < 0 or scope["io_toIBuffer_bits_exceptionType_value"] != int(exception_type):
        return
    if scope["io_toIBuffer_valid"] != 1 or scope["io_toIBuffer_ready"] != 1:
        return
    enq = scope["io_toIBuffer_bits_enqEnable"]
    valid = scope["io_toIBuffer_bits_valid"]
    if enq == 0 or enq & ~valid:
        return
    block_valids = [scope[f"s2_fetchBlock_{i}_valid"] for i in range(2)]
    if any(value not in (0, 1) for value in block_valids) or 1 not in block_valids:
        return
    block_exceptions = [scope[f"s2_icacheMeta_{i}_exception_value"] for i in range(2)]
    if any(block_valids[i] and block_exceptions[i] != 0 for i in range(2)):
        return
    effective_exception_mask = scope["io_toIBuffer_bits_exceptionMask"] & enq & valid
    if effective_exception_mask != 0:
        return
    # Records must retain their actual per-lane observation, never a default 0.
    if any(item.get("exception_mask") != 0 for item in records):
        return
    exception_scope = {
        "exception_type_payload": int(exception_type),
        "exception_mask": scope["io_toIBuffer_bits_exceptionMask"],
        "enq_enable": enq,
        "valid_mask": valid,
        "effective_entry_mask": enq & valid,
        "effective_exception_mask": effective_exception_mask,
        "fetch_block_valids": block_valids,
        "fetch_block_exceptions": block_exceptions,
        "signal_paths": scope_paths,
    }
    checks = {
        "all_delivery_pcs_observable": all(item["pc"] is not None for item in records),
        "all_foldpcs_match_delivery_pc": all(item["foldpc_matches_pc"] for item in records),
        "all_delivery_pcs_in_region": all(
            item["pc"] is not None and in_region(int(item["pc"])) for item in records
        ),
    }
    evidence = {
        "sample_event": "ifu_address_boundary_delivery",
        "region": region,
        "address_bits": _GUARDED_PC_ADDR_WIDTH,
        "boundary_bytes": _OWNER_ADDRESS_BOUNDARY_BYTES,
        "start_pc": int(start_pc),
        "start_pc_pruned_addr": int(start_pc_pruned_addr),
        "start_pc_guarded": int(start_pc_pruned_addr) << 1,
        "start_pc_signal_path": start_path,
        "slots": records,
        "exception_scope": exception_scope,
        "checks": checks,
    }
    if not all(checks.values()):
        recorder.record_contract_error(
            "ifu_address_boundary_pc_reconstruction_mismatch",
            cycle,
            evidence,
        )
        return

    # The native coverage model wraps the runtime hub. Keep run-level
    # witnesses on that hub so the testcase and sink observe the same state.
    owner = getattr(recorder, "_runtime", recorder)
    witnesses = getattr(owner, "_ifu_owner_address_boundary_witnesses", {})
    witnesses.setdefault(region, {"cycle": int(cycle), **evidence})
    owner._ifu_owner_address_boundary_witnesses = witnesses
    if set(witnesses) == {"low", "high"}:
        mark_owner_v3_checked(
            recorder,
            "BIN-900",
            cycle,
            {
                "event": "ifu_low_high_address_boundary_pc_reconstruction",
                "address_bits": _GUARDED_PC_ADDR_WIDTH,
                "boundary_bytes": _OWNER_ADDRESS_BOUNDARY_BYTES,
                "witnesses": witnesses,
                "same_recorder_run": True,
            },
            producer="ifu_address_boundary_sampler",
        )


def _read_ifu_output_mask(recorder, dut, field: str) -> Optional[int]:
    # Current V3 exports exceptionMask as a packed [35:0] bus.
    if field == "exceptionMask":
        packed = _read_packed_exception_mask(recorder, dut)
        if packed is None:
            return None
        return int(packed)

    mask = 0
    for slot in range(_IFU_OUTPUT_SLOT_COUNT):
        value = _read_ifu_output_slot(recorder, dut, field, slot)
        if value is None:
            return None
        mask |= (int(value) & 1) << slot
    return mask


def _is_contiguous(slots: list[int]) -> bool:
    return len(slots) >= 2 and slots == list(range(slots[0], slots[-1] + 1))


def _records_follow_instruction_boundaries(records: list[dict[str, Any]]) -> bool:
    if len(records) < 2:
        return False
    for before, after in zip(records, records[1:]):
        if None in {before["pc"], before["is_rvc"], after["pc"]}:
            return False
        expected_pc = int(before["pc"]) + (2 if int(before["is_rvc"]) else 4)
        if int(after["pc"]) != expected_pc:
            return False
    return True


def _read_raw_instruction(env, pc: int, is_rvc: bool) -> Optional[int]:
    raw, metadata = _read_expected_fetch_raw(env, int(pc), 2 if bool(is_rvc) else 4)
    if raw is None or not bool(metadata.get("ok", False)):
        return None
    return int(raw) & (0xFFFF if bool(is_rvc) else 0xFFFFFFFF)


def _decode_branch_type(instr: int) -> int:
    opcode = int(instr) & 0x7F
    if opcode == 0x63:
        return 1
    if opcode == 0x6F:
        return 2
    if opcode == 0x67:
        return 3
    return 0


def _decode_cfi_offset(instr: int, branch_type: int) -> Optional[int]:
    instr = int(instr) & 0xFFFFFFFF
    if int(branch_type) == 1:
        immediate = (
            (((instr >> 31) & 1) << 12)
            | (((instr >> 7) & 1) << 11)
            | (((instr >> 25) & 0x3F) << 5)
            | (((instr >> 8) & 0xF) << 1)
        )
        width = 13
    elif int(branch_type) == 2:
        immediate = (
            (((instr >> 31) & 1) << 20)
            | (((instr >> 12) & 0xFF) << 12)
            | (((instr >> 20) & 1) << 11)
            | (((instr >> 21) & 0x3FF) << 1)
        )
        width = 21
    else:
        return None
    sign = 1 << (width - 1)
    return (immediate ^ sign) - sign


def _read_ibuffer_payload_signature(recorder, dut, enq_enable: int, valid_mask: int) -> tuple:
    values: list[Any] = [int(enq_enable), int(valid_mask)]
    for slot in _active_ifu_output_slots(enq_enable, valid_mask):
        values.append(
            (
                int(slot),
                _read_ifu_output_slot(recorder, dut, "instrs", slot),
                _read_ifu_output_slot(recorder, dut, "foldpc", slot),
                _read_ifu_output_slot(recorder, dut, "isRvc", slot),
                _read_ifu_output_slot(recorder, dut, "ftqPtr", slot, "_flag"),
                _read_ifu_output_slot(recorder, dut, "ftqPtr", slot, "_value"),
                _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_offset"),
                _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_predTaken"),
                _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_fixedTaken"),
            )
        )
    return tuple(values)


def _sample_ibuffer_backpressure(
    recorder,
    dut,
    cycle: int,
    ready: int,
    valid: int,
    enq_enable: int,
    valid_mask: int,
    pointer_redirect: bool,
) -> None:
    pending = getattr(recorder, "_ifu_ibuffer_hold_pending", None)
    if pointer_redirect:
        if pending is not None and not (int(valid) == 1 and int(ready) == 1):
            mark_owner_v3_checked(
                recorder,
                "BIN-943",
                cycle,
                {
                    "held_cycle": int(pending["cycle"]),
                    "redirect_cycle": int(cycle),
                    "held_signature": pending["signature"],
                    "to_ibuffer_valid": int(valid),
                    "to_ibuffer_ready": int(ready),
                    "old_payload_fired": False,
                },
                producer="ifu_ibuffer_backpressure_sampler",
            )
        recorder._ifu_ibuffer_hold_pending = None
        return

    if int(valid) == 1 and int(ready) == 0:
        signature = _read_ibuffer_payload_signature(recorder, dut, enq_enable, valid_mask)
        evidence = {
            "event": "ifu_to_ibuffer_backpressure",
            "enq_enable": int(enq_enable),
            "valid_mask": int(valid_mask),
        }
        if pending is not None and signature == pending["signature"]:
            recorder.mark("ifu_ibuffer_backpressure", "payload_stable", cycle, evidence)
        recorder._ifu_ibuffer_hold_pending = {
            "cycle": int(cycle),
            "signature": signature,
        }
        s1_valid = _read_ifu_internal(recorder, dut, "s1_valid")
        s1_ready = _read_ifu_internal(recorder, dut, "s1_ready")
        if s1_valid == 1 and s1_ready == 0:
            recorder.mark("ifu_ibuffer_backpressure", "upstream_stalled", cycle, evidence)
        return

    if int(valid) == 1 and int(ready) == 1 and pending is not None:
        signature = _read_ibuffer_payload_signature(recorder, dut, enq_enable, valid_mask)
        if signature == pending["signature"]:
            recorder.mark(
                "ifu_ibuffer_backpressure",
                "held_payload_delivered",
                cycle,
                {
                    "event": "ifu_to_ibuffer_backpressure_release",
                    "held_cycle": int(pending["cycle"]),
                    "enq_enable": int(enq_enable),
                    "valid_mask": int(valid_mask),
                },
            )
    recorder._ifu_ibuffer_hold_pending = None


def _sample_backend_checker_priority(recorder, dut, cycle: int) -> None:
    """FTQ arbitrates an IFU candidate; IFU's outgoing valid need not drop."""
    pending = getattr(recorder, "_ifu_backend_checker_pending", None)
    recorder._ifu_backend_checker_pending = None
    if pending is not None and int(cycle) == int(pending["cycle"]) + 1:
        cleanup = {
            "ifu_redirect_valid": _read_ftq_first(recorder, dut, "ifuRedirect_valid"),
            "ifu_resolve_valid": _read_ftq_first(recorder, dut, "ifuResolve_valid"),
            **{stem: _read_ifu_internal(recorder, dut, stem) for stem in (
                "s1_valid", "s2_valid_valid", "s0_prevEndIsHalfRvi",
                "s1_prevEndHalfRviInfo_valid", "s1_prevEndHalfRviInfo_bits_data",
                "s1_prevEndHalfRviInfo_bits_pc_addr", "s1_prevIBufEnqPtrDup_dup_0_value",
            )},
        }
        if all(value == 0 for value in cleanup.values()):
            evidence = {**pending, "check_cycle": int(cycle), "cleanup": cleanup,
                        "backend_won": True}
            for bin_id in ("BIN-949", "BIN-995"):
                mark_owner_v3_checked(recorder, bin_id, cycle, evidence,
                                      producer="ifu_redirect_priority_sampler")

    if not all(_read_ifu_internal(recorder, dut, stem) == 1 for stem in (
        "io_fromFtq_redirect_valid", "wbRedirect_valid", "io_toFtq_wbRedirect_valid",
        "s0_flush", "s1_flush", "s2_flush",
    )):
        return
    if _read_ftq_first(recorder, dut, "backendRedirect_valid") != 1:
        return
    # The receiver either bypasses an advance-matched backend redirect or
    # uses its registered payload. Observe that choice; never infer from age.
    ahead = _read_ftq_first(recorder, dut, "aheadIdxMatch")
    if ahead == 0:
        backend_target = _read_ftq_first(recorder, dut, "redirectReg_bits_target")
    elif ahead == 1:
        backend_target = recorder._read_first_dut_signal(dut, (
            "io_backend_toFtq_redirect_bits_target",
            "Frontend_top.Frontend.inner_ftq.io_fromBackend_redirect_bits_target",
        ))
    else:
        return
    fields = {
        "backend_target": backend_target,
        "backend_flag": _read_ftq_first(recorder, dut, "resolveQueue_io_backendRedirectPtr_flag"),
        "backend_value": _read_ftq_first(recorder, dut, "resolveQueue_io_backendRedirectPtr_value"),
        "backend_offset": _read_ftq_first(recorder, dut, "backendRedirect_bits_ftqOffset"),
        "selected_valid": _read_ftq_first(recorder, dut, "redirect_1_valid"),
        "selected_flag": _read_ftq_first(recorder, dut, "redirect_1_bits_ftqIdx_flag"),
        "selected_value": _read_ftq_first(recorder, dut, "redirect_1_bits_ftqIdx_value"),
        "selected_offset": _read_ftq_first(recorder, dut, "redirect_1_bits_ftqOffset"),
        "selected_target_addr": _read_ftq_first(recorder, dut, "io_toBpu_redirect_bits_target_addr"),
        "checker_flag": _read_ifu_internal(recorder, dut, "io_toFtq_wbRedirect_bits_ftqIdx_flag"),
        "checker_value": _read_ifu_internal(recorder, dut, "io_toFtq_wbRedirect_bits_ftqIdx_value"),
        "checker_offset": _read_ifu_internal(recorder, dut, "io_toFtq_wbRedirect_bits_ftqOffset"),
        "checker_target": _read_ifu_internal(recorder, dut, "io_toFtq_wbRedirect_bits_target"),
    }
    if any(value is None for value in fields.values()):
        return
    matches = (
        fields["selected_valid"] == 1
        and fields["selected_flag"] == fields["backend_flag"]
        and fields["selected_value"] == fields["backend_value"]
        and fields["selected_offset"] == fields["backend_offset"]
        and int(fields["selected_target_addr"]) << 1 == fields["backend_target"]
    )
    if matches:
        recorder._ifu_backend_checker_pending = {
            "cycle": int(cycle), "ahead_match": int(ahead), **fields,
            "backend_redirect": 1, "internal_wb_redirect": 1,
            "outbound_ifu_redirect": 1, "flushes": [1, 1, 1],
        }


def _half_fetch_block(recorder, dut, stage: str):
    """Identify a single sequential block within one cache line."""
    def read(field):
        return _read_ifu_internal(recorder, dut, f"{stage}_fetchBlock_{field}")

    if read("0_valid") != 1 or read("1_valid") != 0 or read("0_takenCfiOffset_valid") != 0:
        return None
    owner = (read("0_ftqIdx_flag"), read("0_ftqIdx_value"))
    pc = _decode_pruned_pc(read("0_startVAddr_addr"))
    size = read("0_size")
    if None in (*owner, pc, size) or size <= 0 or (pc & 63) + 2 * size > 64:
        return None
    if stage == "s1" and any(_read_ifu_internal(recorder, dut, stem) != 0 for stem in (
        "s1_icacheMetaIn_0_itlbPbmt", "s1_icacheMetaIn_0_pmpMmio", "s1_icacheMeta_0_exception_value",
    )):
        return None
    return {"owner": owner, "pc": pc, "size": size}


def _half_backend_source(recorder, dut):
    def port(field):
        return recorder._try_read_dut_signal(dut, "Frontend_top.io_backend_toFtq_redirect_bits_" + field)

    if (port("debugIsCtrl"), port("taken"), port("level")) != (1, 1, 0):
        return None
    source = {
        "owner": (port("ftqIdx_flag"), port("ftqIdx_value")),
        "pc": port("pc"), "offset": port("ftqOffset"), "target": port("target"),
    }
    cfi = getattr(recorder, "_ifu_half_cfi", None)
    if not cfi or None in (*source["owner"], source["pc"], source["offset"], source["target"]):
        return None
    if (any(source[key] != cfi[key] for key in ("owner", "pc", "offset"))
            or cfi["instr"] is None or _decode_branch_type(cfi["instr"]) == 0
            or cfi["foldpc"] != fold_pc(source["pc"])):
        return None
    source.update(cf_cycle=cfi["cycle"], instruction=cfi["instr"])
    return source


def _half_selected_redirect(recorder, dut, source):
    # Prefer the connected wire: some pickers publish the FTQ target port
    # itself as an unevaluable array expression. Only read live aliases.
    def read(stem):
        value = recorder._try_read_dut_signal(dut, "Frontend_top.Frontend._inner_ftq_" + stem)
        if value is None:
            value = recorder._try_read_dut_signal(dut, "Frontend_top.Frontend.inner_ftq." + stem)
        return value

    return (
        read("aheadIdxMatch") == 0 and read("redirectReg_valid") == 1
        and read("backendRedirect_valid") == read("redirect_1_valid") == 1
        and (read("redirectReg_bits_debugIsCtrl"), read("redirectReg_bits_taken"),
             read("redirectReg_bits_level")) == (1, 1, 0)
        and (read("redirectReg_bits_ftqIdx_flag"), read("redirectReg_bits_ftqIdx_value")) == source["owner"]
        and read("redirectReg_bits_ftqOffset") == source["offset"]
        and read("redirectReg_bits_pc") == source["pc"]
        and read("redirectReg_bits_target") == source["target"]
        and (read("redirect_1_bits_ftqIdx_flag"), read("redirect_1_bits_ftqIdx_value")) == source["owner"]
        and read("redirect_1_bits_ftqOffset") == source["offset"]
        and _decode_pruned_pc(read("redirect_1_bits_pc")) == source["pc"]
        and _decode_pruned_pc(read("io_toBpu_redirect_bits_target_addr")) == source["target"]
    )


def _half_recovery_packet(recorder, dut, block, data):
    """Check the first post-flush packet against its own registered cache data."""
    def read(stem):
        return _read_ifu_internal(recorder, dut, stem)

    mask = read("io_toIBuffer_bits_enqEnable")
    if not mask or mask != read("io_toIBuffer_bits_valid") or mask & (mask + 1):
        return None
    if any(read(stem) != 0 for stem in (
        "s2_prevEndIsHalfRviInfo_valid", "s2_useUncacheFetch",
        "io_toIBuffer_bits_exceptionType_value", "io_toIBuffer_bits_exceptionMask",
    )):
        return None
    pc = block["pc"]
    limit = pc + 2 * block["size"]
    packet = []
    for slot in range(mask.bit_count()):
        if pc >= limit:
            return None
        raw = (data >> (8 * (pc & 63))) & 0xFFFFFFFF
        rvc = (raw & 3) != 3
        try:
            instruction = expand_rvc(raw & 0xFFFF) if rvc else raw
        except ValueError:
            return None
        offset = (pc - block["pc"]) // 2 + int(not rvc)
        owner = tuple(read(f"io_toIBuffer_bits_ftqPtr_{slot}_{field}") for field in ("flag", "value"))
        if (owner != block["owner"] or _decode_pruned_pc(read(f"s2_alignedInstrPcVec_{slot}_addr")) != pc
                or read(f"io_toIBuffer_bits_instrs_{slot}") != instruction
                or read(f"io_toIBuffer_bits_isRvc_{slot}") != rvc
                or read(f"io_toIBuffer_bits_instrEndOffset_{slot}_offset") != offset):
            return None
        packet.append((pc, instruction, int(rvc), offset))
        pc += 2 if rvc else 4
    return packet if pc == limit else None


def _half_queue_update(recorder, dut, block, packet, count):
    # A post-StepRis ready/valid pair only predicts a transfer. On the next
    # rise the empty IBuffer must contain the packet less the bypassed slots.
    def read(slot, field):
        return recorder._try_read_dut_signal(dut, f"io_backend_cfVec_{slot}_" + field)

    visible = min(len(packet), 8)
    if count != len(packet) - visible:
        return False
    for slot in range(8):
        if read(slot, "valid") != int(slot < visible):
            return False
        if slot < visible:
            pc, instruction, rvc, offset = packet[slot]
            if ((read(slot, "bits_ftqPtr_flag"), read(slot, "bits_ftqPtr_value")) != block["owner"]
                    or read(slot, "bits_foldpc") != fold_pc(pc) or read(slot, "bits_instr") != instruction
                    or read(slot, "bits_isRvc") != rvc or read(slot, "bits_ftqOffset") != offset):
                return False
    return True


def _half_jal_request(recorder, dut, previous, state, proof):
    """Bind the remasked, stalled S2 request before the WB registers load."""
    def read(stem):
        return _read_ifu_internal(recorder, dut, stem)

    ptr = read("s2_prevIBufEnqPtr_value")
    slot = read("predChecker.mispredIdx_bits")
    if (previous["cycle"] != proof["save_cycle"] or proof["incoming_half"] != 0
            or ptr is None or not 0 <= ptr < _IBUFFER_ENTRY_COUNT or ptr != previous["s1_ptr"]
            or previous["first_half"] != 1 or previous["second_ptr"] != ptr
            or slot is None or not (ptr & 3) <= slot < _IFU_OUTPUT_SLOT_COUNT
            or read("predChecker.mispredIdx_valid") != 1 or read("wbEnable") != 1
            or read("wbValid") != 0 or read("s2_wbNotFlush") != 0
            or read("s2_prevEndIsHalfRviInfo_valid") != 0
            or read("io_toIBuffer_bits_exceptionMask") != 0):
        return None
    lane = f"s2_alignedInstrVec_{slot}_"
    pc = _decode_pruned_pc(read(f"s2_alignedInstrPcVec_{slot}_addr"))
    word = read(lane + "data")
    start = proof["old"]["pc"]
    # A cold JAL x0 has a direct attribute and no RAS action. Re-decode
    # the independently read instruction instead of trusting either mux.
    if (pc is None or not start <= pc <= proof["half_pc"] - 4 or word is None
            or word & 0xFFF != 0x06F or word != _read_raw_instruction(recorder.env, pc, False)
            or read(lane + "valid") != 1 or any(read(lane + field) != 0 for field in (
                "isRvc", "isPredTaken", "invalidTaken", "blockSel", "isCrossBlockInstr"))):
        return None
    # Derive lane and valid width from the accepted S1 bytes. This profile
    # contains one complete JAL, a compressed prefix/suffix and the saved low half.
    line = previous["half_line"] >> (8 * (start & 63))
    index = (pc - start) // 2
    if (line >> (16 * index)) & 0xFFFFFFFF != word:
        return None
    if any((line >> (16 * i)) & 3 == 3 for i in range(proof["old"]["size"] - 1)
           if i not in (index, index + 1)):
        return None
    shift = ptr & 3
    count = index + 1
    remask = ((1 << count) - 1) << shift
    valid = ((1 << (proof["old"]["size"] - 2)) - 1) << shift
    restore = (ptr + count) % _IBUFFER_ENTRY_COUNT
    offered_owner = tuple(read(f"io_toIBuffer_bits_ftqPtr_{slot}_{key}") for key in ("flag", "value"))
    if (slot != shift + index or read(lane + "endOffset") != index + 1
            or offered_owner != proof["old"]["owner"] or read(f"io_toIBuffer_bits_instrs_{slot}") != word
            or read(f"io_toIBuffer_bits_isRvc_{slot}") != 0
            or read(f"io_toIBuffer_bits_instrEndOffset_{slot}_offset") != index + 1
            or read("io_toIBuffer_bits_valid") != valid
            or read("s2_fixedInstrValid") != remask or read("io_toIBuffer_bits_enqEnable") != remask
            or state["s1_ptr"] != (ptr + valid.bit_count()) % _IBUFFER_ENTRY_COUNT
            or read("s1_prevIBufEnqPtrDup_dup_1_value") != state["s1_ptr"] or not restore
            or read("s2_firstEndHalfRvi_valid") != 1
            or _decode_pruned_pc(read("s2_firstEndHalfRvi_bits_pc_addr")) != proof["half_pc"]
            or read("s2_firstEndHalfRvi_bits_data") != proof["low"]):
        return None
    return dict(cycle=state["cycle"], slot=slot, pc=pc, instruction=word, block_pc=start,
                owner=proof["old"]["owner"], end_offset=index + 1, target=pc + _decode_cfi_offset(word, 2),
                attribute=(2, 0), block_sel=0, cross=0, prev_ptr=ptr, instr_count=count,
                wb_restore_ptr=restore, speculative_ptr=state["s1_ptr"], enq_enable=remask, valid_mask=valid)


def _half_registered_jal(recorder, dut, previous, state, proof, source):
    """Require the same single-block JAL on both registered redirect paths."""
    req = previous.get("jal_request")
    if (not req or not proof["successor"] or proof["held_cycles"] != [req["cycle"]]
            or req["cycle"] + 1 != state["cycle"] or req["target"] == source["target"]
            or state["s1_ptr"] != req["speculative_ptr"]
            or proof["stitched"] != _read_raw_instruction(recorder.env, proof["half_pc"], False)):
        return None
    lane = f"s2_alignedInstrVec_{req['slot']}_"
    expected = {
        "wbValid": 1, "wbEnable": 0, "s2_wbNotFlush": 1, "s0_flushFromBpu": 0,
        "s1_fire": 0, "io_toIBuffer_ready": 0, "s2_prevIBufEnqPtr_value": req["prev_ptr"],
        "s2_prevEndIsHalfRviInfo_valid": 0, "s2_firstEndHalfRvi_valid": 1,
        "s2_firstEndHalfRvi_bits_pc_addr": proof["half_pc"] >> 1,
        "s2_firstEndHalfRvi_bits_data": proof["low"],
        "s2_fixedInstrValid": req["enq_enable"], "io_toIBuffer_bits_enqEnable": req["enq_enable"],
        "io_toIBuffer_bits_valid": req["valid_mask"], "io_toIBuffer_bits_exceptionMask": 0,
        f"s2_alignedInstrPcVec_{req['slot']}_addr": req["pc"] >> 1,
        lane + "data": req["instruction"], lane + "valid": 1, lane + "endOffset": req["end_offset"],
        **{lane + name: 0 for name in ("isRvc", "isPredTaken", "invalidTaken", "blockSel", "isCrossBlockInstr")},
        "wbAlignFetchBlock_0_ftqIdx_flag": req["owner"][0],
        "wbAlignFetchBlock_0_ftqIdx_value": req["owner"][1],
        "wbAlignFetchBlock_0_startVAddr_addr": req["block_pc"] >> 1,
        "wbPrevIBufEnqPtr_value": req["prev_ptr"], "wbInstrCount": req["instr_count"],
        "s1_prevIBufEnqPtrDup_dup_1_value": state["s1_ptr"], "checkFlushWb_select": 0,
        "predChecker.wbValid": 1, "predChecker.mispredIdxNext_valid": 1,
        "predChecker.mispredIdxNext_bits": req["slot"], "predChecker.fixedIsJumpNext": 1,
        "predChecker.io_resp_stage2Out_checkerRedirect_valid": 1,
    }
    # FTQ ownership uses blockSel | isCrossBlockInstr. The half mux uses
    # raw blockSel only. Both ends must agree for this single-block proof.
    for which in ("First", "Total"):
        expected[f"wb{which}EndHalfRvi_valid"] = 1
        expected[f"wb{which}EndHalfRvi_bits_pc_addr"] = proof["half_pc"] >> 1
        expected[f"wb{which}EndHalfRvi_bits_data"] = proof["low"]
    attrs = dict(attribute_branchType=req["attribute"][0], attribute_rasAction=req["attribute"][1],
                 taken=1, isRVC=0)
    checker = dict(**attrs, invalidTaken=0, notCfiTaken=0, blockSel=req["block_sel"], isCrossBlockInstr=req["cross"],
                   endOffset=req["end_offset"], target_addr=req["target"] >> 1)
    outbound = dict(**attrs, pc=req["block_pc"], ftqIdx_flag=req["owner"][0],
                    ftqIdx_value=req["owner"][1], ftqOffset=req["end_offset"],
                    target=req["target"], canTrain=1, isMisPred=1)
    expected.update({"predChecker.io_resp_stage2Out_checkerRedirect_bits_" + k: v for k, v in checker.items()})
    expected.update({"io_toFtq_wbRedirect_bits_" + k: v for k, v in outbound.items()})
    if any(_read_ifu_internal(recorder, dut, key) != val for key, val in expected.items()):
        return None
    # Ifu.scala gates selected.valid with invalidTaken. A real saved tail
    # is present, but the cold JAL does not request half restoration.
    return dict(**req, half_pc=proof["half_pc"], half_data=proof["low"], selected_half_valid=1,
                wb_half_valid=0, checker=checker, outbound=outbound, s2_wb_not_flush=1)


def _half_ftq_matches(recorder, dut, source=None):
    backend = source is not None
    expected = {"ifuRedirect_valid": 0, "ifuResolve_valid": 0,
                "backendRedirect_valid": int(backend), "redirect_1_valid": int(backend)}
    if backend:
        expected.update(resolveQueue_io_backendRedirectPtr_flag=source["owner"][0],
                        resolveQueue_io_backendRedirectPtr_value=source["owner"][1],
                        backendRedirect_bits_ftqOffset=source["offset"])
    return all(recorder._try_read_dut_signal(dut, "Frontend_top.Frontend.inner_ftq." + stem) == value
               for stem, value in expected.items())


def _half_wb_recovery_clean(recorder, dut, state, proof):
    def read(stem):
        return _read_ifu_internal(recorder, dut, stem)

    if not _half_ftq_matches(recorder, dut):
        return False
    if state["cycle"] == proof["flush_cycle"] + 1:
        if (read("io_fromICache_req_valid"), state["s0_fire"], read("s1_fire")) != (0, 0, 0):
            return False
    if proof["phase"] == "enqueue":
        block = proof["recovery"]
        return (recorder._try_read_dut_signal(dut, "Frontend_top.io_backend_toIBuf_decodeCanAccept") == 1
                and recorder._try_read_dut_signal(dut, "Frontend_top.io_backend_toIBuf_resumingVType") == 0
                and read("wbValid") == 1 and read("wbPrevIBufEnqPtr_value") == 0
                and read("wbInstrCount") == len(proof["packet"])
                and _decode_pruned_pc(read("wbAlignFetchBlock_0_startVAddr_addr")) == block["pc"]
                and (read("wbAlignFetchBlock_0_ftqIdx_flag"), read("wbAlignFetchBlock_0_ftqIdx_value"))
                == block["owner"])
    if read("wbValid") != 0 or read("wbEnable") != int(proof["phase"] == "s2"):
        return False
    if proof["phase"] == "s2":
        return read("s2_prevIBufEnqPtr_value") == 0
    return read("s1_prevIBufEnqPtrDup_dup_1_value") == 0


def _advance_half_recovery(recorder, dut, cycle, state, proof, ftq_size):
    """Track the first recovery through S0, S1, S2 fire and actual queue update."""
    def read(stem):
        return _read_ifu_internal(recorder, dut, stem)

    phase = proof["phase"]
    if "writeback" in proof and not _half_wb_recovery_clean(recorder, dut, state, proof):
        return None
    count = recorder._try_read_dut_signal(dut, "Frontend_top.Frontend.inner_ibuffer.numValid")
    if phase == "enqueue":
        packet = proof["packet"]
        if _half_queue_update(recorder, dut, proof["recovery"], packet, count):
            evidence = {
                **proof, "event": "cacheable_half_redirect_recovery", "check_cycle": cycle,
                "lanes": len(packet), "queue_count": count,
            }
            if "writeback" in proof:
                evidence["event"] = "registered_wb_half_cancellation"
                mark_owner_v3_checked(recorder, "BIN-951", cycle, evidence,
                                      producer="ifu_registered_wb_cleanup_sampler")
                return None
            for bin_id in ("BIN-920", "BIN-960"):
                mark_owner_v3_checked(recorder, bin_id, cycle, evidence,
                                      producer="ifu_redirect_cleanup_sampler")
        return None

    if count != 0 or any(
        recorder._try_read_dut_signal(dut, f"io_backend_cfVec_{slot}_valid") != 0 for slot in range(8)
    ):
        return None
    if phase != "s2" and (state["s2_valid"], read("io_toIBuffer_valid"), read("s2_fire")) != (0, 0, 0):
        return None
    if phase == "s0":
        # Ifu.scala clears bits and s0_prevEndIsHalfRvi at redirect. Raw
        # S1 valid is enabled by s0_fire only, including after a held stitch.
        if (state["s1_valid"], state["s0_half"], state["s1_half_valid"], state["s1_half_pc"],
                state["s1_half_data"], state["s1_ptr"]) != (0, 0, proof["raw_at_flush"], 0, 0, 0):
            return None
        if cycle == proof["flush_cycle"] + 1:
            proof["cleanup"] = {key: state[key] for key in (
                "cycle", "s0_half", "s1_valid", "s2_valid", "s1_half_valid",
                "s1_half_pc", "s1_half_data", "s1_ptr",
            )}
        if state["s0_fire"] == 0:
            return proof
        block = state["accepted"]
        source = proof["source"]
        if (not block or block["pc"] != source["target"]
                or circular_distance(*block["owner"], *source["owner"], ftq_size) != 1):
            return None
        proof.update(phase="s1", recovery=block, s0_cycle=cycle)
    elif phase == "s1":
        block = proof["recovery"]
        if (state["s1_valid"], state["s1_half_valid"], state["s1_ptr"],
                state["s1_half_pc"], state["s1_half_data"]) != (1, 0, 0, 0, 0):
            return None
        if _half_fetch_block(recorder, dut, "s1") != block:
            return None
        data = read("s1_firstICacheData")
        pc = block["pc"]
        raw = _read_raw_instruction(recorder.env, pc, False)
        if (data is None or raw is None or (data >> (8 * (pc & 63))) & 0xFFFFFFFF != raw
                or _decode_pruned_pc(read("s1_alignedInstrPcVec_0_addr")) != pc
                or read("s1_alignedInstrVec_0_data") != raw or proof.get("data", data) != data):
            return None
        proof["data"] = data
        if read("s1_fire") == 1:
            proof.update(phase="s2", s1_cycle=cycle, recovery_half_valid=state["s1_half_valid"])
        elif read("s1_fire") != 0:
            return None
    elif phase == "s2":
        if (state["s2_valid"] != 1 or read("io_toIBuffer_valid") != 1
                or _half_fetch_block(recorder, dut, "s2") != proof["recovery"]):
            return None
        packet = _half_recovery_packet(recorder, dut, proof["recovery"], proof["data"])
        if not packet or packet != proof.get("packet", packet):
            return None
        proof["packet"] = packet
        handshake = (read("s2_fire"), read("io_toIBuffer_ready"))
        if handshake == (1, 1):
            proof.update(phase="enqueue", offer_cycle=cycle)
        elif handshake != (0, 0):
            return None
    return proof


def _advance_half_redirect(recorder, dut, cycle, previous, state):
    """Follow one cacheable tail from the accepted fetch to cancellation."""
    def read(stem):
        return _read_ifu_internal(recorder, dut, stem)

    proof = getattr(recorder, "_ifu_half_redirect", None)
    if proof is None and (state["s0_half"] != 1 or read("s1_totalEndIsHalfRvi") != 1
                          or state["s1_valid"] != 1 or read("s1_fire") != 1):
        return None
    redirects = (state["wb"], read("uncacheRedirect_valid"), read("io_toFtq_wbRedirect_valid"))
    collision = (redirects == (1, 0, 1) and state["ifu_redirect"] == 1
                 and proof is not None and proof["phase"] == "old")
    if redirects != (0, 0, 0) and not collision:
        return None
    config = getattr(getattr(recorder.env, "config", None), "backend", None)
    ftq_size = int(getattr(config, "ftq_size", 64))
    flush = state["ifu_redirect"]
    ibuf_flush = recorder._try_read_dut_signal(dut, "Frontend_top.Frontend.inner_ibuffer.io_flush")
    if flush not in (0, 1) or state["flushes"] != [flush] * 3 or ibuf_flush != flush:
        return None
    if proof is not None and proof["phase"] != "old":
        if flush or state["backend"] != 0:
            return None
        return _advance_half_recovery(recorder, dut, cycle, state, proof, ftq_size)

    if proof is None:
        old = previous.get("accepted")
        if (not old or flush or _half_fetch_block(recorder, dut, "s1") != old
                or previous["s0_half"] not in (0, 1) or state["s1_half_valid"] != previous["s0_half"]):
            return None
        pc = old["pc"] + 2 * (old["size"] - 1)
        low = read("s1_totalEndHalfRvi_bits_data")
        line = read("s1_firstICacheData")
        if (low is None or low & 3 != 3 or line is None or (line >> (8 * (pc & 63))) & 0xFFFF != low
                or _decode_pruned_pc(read("s1_totalEndHalfRvi_bits_pc_addr")) != pc):
            return None
        proof = dict(phase="old", old=old, old_s0_cycle=previous["cycle"], save_cycle=cycle, half_pc=pc, low=low,
                     incoming_half=previous["s0_half"], held_cycles=[], successor=None)
        state.update(half_line=line, first_half=read("s1_firstEndIsHalfRvi"),
                     second_ptr=read("s1_prevIBufEnqPtrDup_dup_1_value"))
    else:
        old, pc, low = proof["old"], proof["half_pc"], proof["low"]
        if (state["s0_half"] != 1 or state["s2_valid"] != 1 or read("s2_totalEndHalfRvi_valid") != 1
                or _half_fetch_block(recorder, dut, "s2") != old or read("s2_useUncacheFetch") != 0
                or read("io_toIBuffer_bits_exceptionType_value") != 0 or read("s2_fire") != 0
                or _decode_pruned_pc(read("s2_totalEndHalfRvi_bits_pc_addr")) != pc
                or read("s2_totalEndHalfRvi_bits_data") != low
                or (state["s1_half_pc"], state["s1_half_data"]) != (pc >> 1, low)):
            return None
        successor = proof["successor"]
        if state["s1_valid"] != int(successor is not None):
            return None
        if successor:
            if (state["s1_half_valid"] != 1 or state["s1_ptr"] is None
                    or _half_fetch_block(recorder, dut, "s1") != successor):
                return None
            lane = state["s1_ptr"] & 3
            line = read("s1_firstICacheData")
            stitched = read(f"s1_alignedInstrVec_{lane}_data")
            if line is None:
                return None
            high = (line >> (8 * (successor["pc"] & 63))) & 0xFFFF
            if (stitched != (high << 16 | low)
                    or _decode_pruned_pc(read(f"s1_alignedInstrPcVec_{lane}_addr")) != pc
                    or proof.get("stitched", stitched) != stitched or proof.get("lane", lane) != lane):
                return None
            proof.update(stitched=stitched, lane=lane)
            if not flush:
                proof.setdefault("stitch_cycle", cycle)
        if flush:
            source = previous.get("source")
            if (not source or state["backend"] != 0 or state["s0_fire"] != 0
                    or read("io_toIBuffer_valid") != 0 or not _half_selected_redirect(recorder, dut, source)
                    or not 0 < circular_distance(*old["owner"], *source["owner"], ftq_size) < ftq_size
                    or source["target"] in (pc, pc + 2)):
                return None
            if collision:
                wb = _half_registered_jal(recorder, dut, previous, state, proof, source)
                if not wb or not _half_ftq_matches(recorder, dut, source):
                    return None
                proof["writeback"] = wb
            elif successor:
                if proof.get("stitch_cycle") not in proof["held_cycles"]:
                    return None
            elif state["s1_half_valid"] != 0 or cycle != proof["save_cycle"] + 1:
                return None
            proof.update(phase="s0", shape="attached" if successor else "pending",
                         source=source, backend_cycle=cycle - 1, flush_cycle=cycle,
                         raw_at_flush=state["s1_half_valid"], flushes=state["flushes"])
            return proof
        if (read("io_toIBuffer_valid"), read("io_toIBuffer_ready"), read("s1_fire")) != (1, 0, 0):
            return None
        if state["backend"] == 1 and state["s0_fire"] == 1 and _half_ftq_matches(recorder, dut):
            state["jal_request"] = _half_jal_request(recorder, dut, previous, state, proof)
        proof["held_cycles"].append(cycle)

    if previous.get("backend") != 0 or state["backend"] not in (0, 1):
        return None
    if state["s0_fire"] != 0:
        successor = state["accepted"]
        if (not successor or proof["successor"] or successor["pc"] != pc + 2
                or circular_distance(*successor["owner"], *old["owner"], ftq_size) != 1):
            return None
        proof.update(successor=successor, successor_cycle=cycle)
    return proof


def _sample_redirect_lifecycle(recorder, dut, cycle: int, *, half_only=False) -> None:
    previous = getattr(recorder, "_ifu_redirect_last_state", None)
    if previous and previous["cycle"] == cycle:
        return
    if not previous or previous["cycle"] + 1 != cycle:
        previous = {}
        recorder._ifu_redirect_cleanup_pending = None
        recorder._ifu_half_redirect = None
        recorder._ifu_half_cfi = None
    backend_redirect = _read_ifu_internal(recorder, dut, "io_fromFtq_redirect_valid")
    wb_redirect = _read_ifu_internal(recorder, dut, "wbRedirect_valid")
    s0_flush = _read_ifu_internal(recorder, dut, "s0_flush")
    s1_flush = _read_ifu_internal(recorder, dut, "s1_flush")
    s2_flush = _read_ifu_internal(recorder, dut, "s2_flush")
    s0_half = _read_ifu_internal(recorder, dut, "s0_prevEndIsHalfRvi")
    s1_half_valid = _read_ifu_internal(recorder, dut, "s1_prevEndHalfRviInfo_valid")
    s1_half_data = _read_ifu_internal(
        recorder, dut, "s1_prevEndHalfRviInfo_bits_data"
    )
    s1_half_pc = _read_ifu_internal(
        recorder, dut, "s1_prevEndHalfRviInfo_bits_pc_addr"
    )
    s1_ptr = _read_ifu_internal(recorder, dut, "s1_prevIBufEnqPtrDup_dup_0_value")
    s1_valid = _read_ifu_internal(recorder, dut, "s1_valid")
    s2_valid = _read_ifu_internal(recorder, dut, "s2_valid_valid")

    # StepRis runs after the driver writes next cycle's XData.In. The
    # qualified backing pin still describes what the FTQ actually sees.
    backend = recorder._try_read_dut_signal(dut, "Frontend_top.io_backend_toFtq_redirect_valid")
    s0_fire = _read_ifu_internal(recorder, dut, "s0_fire")
    accepted = None
    if (s0_fire == 1 and s0_flush == 0
            and _read_ifu_internal(recorder, dut, "io_fromICache_req_valid") == 1
            and _read_ifu_internal(recorder, dut, "io_fromICache_req_ready") == 1):
        accepted = _half_fetch_block(recorder, dut, "s0")
    state = {
        "cycle": cycle, "s0_fire": s0_fire, "accepted": accepted,
        "backend": backend, "source": _half_backend_source(recorder, dut) if backend == 1 else None,
        "ifu_redirect": backend_redirect, "wb": wb_redirect,
        "flushes": [s0_flush, s1_flush, s2_flush],
        "s0_half": s0_half,
        "s1_half_valid": s1_half_valid,
        "s1_half_data": s1_half_data,
        "s1_half_pc": s1_half_pc,
        "s1_ptr": s1_ptr,
        "s1_valid": s1_valid,
        "s2_valid": s2_valid,
        "pipeline_valid": s1_valid == 1 or s2_valid == 1,
    }
    recorder._ifu_half_redirect = _advance_half_redirect(recorder, dut, cycle, previous, state)
    recorder._ifu_redirect_last_state = state
    if backend != 0 or backend_redirect != 0 or wb_redirect != 0:
        recorder._ifu_half_cfi = None
    if half_only:
        # The cfVec guard deliberately masks the independent pointer and
        # writeback observers. Never extend their sampling window here.
        recorder._ifu_redirect_cleanup_pending = None
        return

    pending = getattr(recorder, "_ifu_redirect_cleanup_pending", None)
    if pending is not None and int(cycle) == int(pending["cycle"]) + 1:
        cleared_valids = s1_valid == 0 and s2_valid == 0
        evidence = {
            **pending,
            "check_cycle": int(cycle),
            "s0_prev_end_is_half_rvi": s0_half,
            "s1_prev_end_half_rvi_valid": s1_half_valid,
            "s1_prev_end_half_data": s1_half_data,
            "s1_prev_end_half_pc": s1_half_pc,
            "s1_prev_ibuf_enq_ptr": s1_ptr,
            "s1_valid": s1_valid,
            "s2_valid": s2_valid,
        }
        if pending["kind"] == "backend":
            pre_redirect = pending.get("pre_redirect") or {}
            if pre_redirect.get("s1_ptr") not in {None, 0} and cleared_valids and s1_ptr == 0:
                mark_owner_v3_checked(
                    recorder,
                    "BIN-923",
                    cycle,
                    evidence,
                    producer="ifu_redirect_cleanup_sampler",
                )
        elif (
            pending["kind"] == "wb"
            and pending.get("pre_redirect", {}).get("pipeline_valid") is True
            and cleared_valids
        ):
            mark_owner_v3_checked(
                recorder,
                "BIN-950",
                cycle,
                evidence,
                producer="ifu_redirect_cleanup_sampler",
            )
        recorder._ifu_redirect_cleanup_pending = None

    all_stages_flush = s0_flush == 1 and s1_flush == 1 and s2_flush == 1
    if backend_redirect == 1 and all_stages_flush:
        recorder._ifu_redirect_cleanup_pending = {
            "kind": "backend",
            "cycle": int(cycle),
            "flushes": [int(s0_flush), int(s1_flush), int(s2_flush)],
            "pre_redirect": previous,
        }
    elif wb_redirect == 1 and all_stages_flush:
        recorder._ifu_redirect_cleanup_pending = {
            "kind": "wb",
            "cycle": int(cycle),
            "flushes": [int(s0_flush), int(s1_flush), int(s2_flush)],
            "pre_redirect": previous,
        }


def _sample_reset_release_state(recorder, dut, cycle: int) -> None:
    """Record the reset-state leaf only from visible DUT state on release."""

    if getattr(recorder, "_reset_release_cycle", None) != int(cycle):
        return

    fields = (
        "s0_prevEndIsHalfRvi",
        "s1_prevEndHalfRviInfo_valid",
        "s1_prevEndHalfRviInfo_bits_data",
        "s1_prevEndHalfRviInfo_bits_pc_addr",
        "s1_prevIBufEnqPtrDup_dup_0_value",
        "s1_prevIBufEnqPtrDup_dup_1_value",
        "s1_valid",
        "s2_valid_valid",
    )
    values: dict[str, int | None] = {}
    paths: dict[str, str] = {}
    missing: list[str] = []
    for field in fields:
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        values[field] = value
        if value is None:
            missing.append(field)
        elif path is not None:
            paths[field] = path

    if missing:
        _record_cfi_offset_risk_once(
            recorder,
            cycle,
            "ifu_reset_state_probe_unavailable",
            missing=missing,
        )
        return
    if any(int(value) != 0 for value in values.values() if value is not None):
        recorder.risk_observations.append(
            {
                "event": "ifu_reset_state_not_initial",
                "cycle": int(cycle),
                "observations": values,
                "coverage_promotion": "none",
            }
        )
        return

    mark_owner_v3_checked(
        recorder,
        "BIN-953",
        cycle,
        {
            "event": "ifu_reset_release_state",
            "reset_release_cycle": int(cycle),
            "observations": values,
            "signal_paths": paths,
        },
        producer="ifu_reset_release_sampler",
    )


def _sample_writeback(recorder, dut, cycle: int, pointer_redirect: bool) -> None:
    pending = list(getattr(recorder, "_ifu_wb_pending", ()))
    pending = [item for item in pending if int(cycle) - int(item["cycle"]) <= 4]
    if pointer_redirect:
        pending.clear()

    wb_valid = _read_ifu_internal(recorder, dut, "wbValid")
    wb_count = _read_ifu_internal(recorder, dut, "wbInstrCount")
    outbound_redirect = _read_ifu_internal(recorder, dut, "io_toFtq_wbRedirect_valid")
    checker_redirect = _read_predchecker(
        recorder, dut, "io_resp_stage2Out_checkerRedirect_valid"
    )
    if wb_valid == 1 and wb_count is not None and pending:
        match = next((item for item in pending if int(item["count"]) == int(wb_count)), None)
        if match is not None:
            evidence = {
                "event": "ifu_normal_writeback",
                "enqueue_cycle": int(match["cycle"]),
                "enqueue_count": int(match["count"]),
                "wb_instr_count": int(wb_count),
                "source_valids": match["source_valids"],
                "source_tags": match["source_tags"],
            }
            recorder.mark("ifu_writeback", "ordinary_no_redirect", cycle, evidence)
            recorder.mark("ifu_writeback", "instr_count_matches_enq", cycle, evidence)
            if outbound_redirect == 0 and checker_redirect == 0 and not pointer_redirect:
                mark_owner_v3_checked(
                    recorder,
                    "BIN-933",
                    cycle,
                    {
                        **evidence,
                        "ordinary_ibuffer_delivery": True,
                        "checker_redirect_valid": int(checker_redirect),
                        "uncache_redirect_valid": 0,
                        "to_ftq_wb_redirect_valid": int(outbound_redirect),
                    },
                    producer="ifu_normal_writeback_sampler",
                )
                mark_owner_v3_checked(
                    recorder,
                    "BIN-886",
                    cycle,
                    {
                        **evidence,
                        "ordinary_writeback_bookkeeping": True,
                        "checker_redirect_valid": int(checker_redirect),
                        "to_ftq_wb_redirect_valid": int(outbound_redirect),
                    },
                    producer="ifu_normal_writeback_sampler",
                )

            wb_tags = []
            for block in range(2):
                flag = _read_ifu_internal(recorder, dut, f"wbAlignFetchBlock_{block}_ftqIdx_flag")
                value = _read_ifu_internal(recorder, dut, f"wbAlignFetchBlock_{block}_ftqIdx_value")
                wb_tags.append(None if flag is None or value is None else (int(flag), int(value)))
            if (
                tuple(match["source_valids"]) == (1, 1)
                and len(match["source_tags"]) == 2
                and tuple(wb_tags) == tuple(match["source_tags"])
            ):
                recorder.mark(
                    "ifu_writeback",
                    "dual_fetch_sources_match",
                    cycle,
                    {**evidence, "wb_tags": wb_tags},
                )
            pending.remove(match)
    recorder._ifu_wb_pending = pending


def _gpf_metadata_delivery_scope(read, exception: int, meta_exception: int):
    """Prove the selected GPF owns an effective accepted entry, or return None.

    PriorityMux uses exception payload even on invalid blocks. Never skip that
    candidate and borrow a different block. Missing reads propagate KeyError;
    callers record a gap instead of inventing a value. No cross-cycle state.
    """
    if exception != 2 or read("io_toIBuffer_valid") != 1 or read("io_toIBuffer_ready") != 1:
        return None
    if meta_exception == 2:
        source = 0
    elif meta_exception == 0 and read("s2_icacheMeta_1_exception_value") == 2:
        source = 1
    else:
        return None
    if read(f"s2_fetchBlock_{source}_valid") != 1:
        return None
    valid = read("io_toIBuffer_bits_valid")
    enq = read("io_toIBuffer_bits_enqEnable")
    mask = read("io_toIBuffer_bits_exceptionMask")
    limit = (1 << _IFU_OUTPUT_SLOT_COUNT) - 1
    if any(value < 0 or value > limit for value in (valid, enq, mask)) or enq & ~valid:
        return None
    effective = valid & enq & mask
    # The ICache exception index is emitted as UIntToOH. A bus payload without
    # its one valid/enqueued exception entry is not a delivered GPF witness.
    if not effective or mask & (mask - 1):
        return None
    lane = effective.bit_length() - 1
    block_sel = read(f"s2_alignedInstrVec_{lane}_blockSel")
    cross_block = read(f"s2_alignedInstrVec_{lane}_isCrossBlockInstr")
    if block_sel not in (0, 1) or cross_block not in (0, 1):
        return None
    if (block_sel | cross_block) != source:
        return None
    ftq = [read(f"s2_fetchBlock_{source}_ftqIdx_flag"),
           read(f"s2_fetchBlock_{source}_ftqIdx_value")]
    delivered_ftq = [read(f"io_toIBuffer_bits_ftqPtr_{lane}_{field}") for field in ("flag", "value")]
    if ftq[0] not in (0, 1) or delivered_ftq != ftq:
        return None
    start_pc = read(f"s2_fetchBlock_{source}_startVAddr_addr") << 1
    nonleaf = read(f"s2_icacheMeta_{source}_isForVSnonLeafPTE")
    if nonleaf not in (0, 1):
        return None
    if (read("wen", gp=True) != 1 or read("waddr", gp=True) != ftq[1]
            or read("wdata_gpaddr", gp=True) != read(f"s2_icacheMeta_{source}_gpAddr_addr") << 1
            or read("wdata_isForVSnonLeafPTE", gp=True) != nonleaf):
        return None
    return {"ftq": ftq, "start_pc": start_pc, "gpaddr_source_block": source,
            "gpaddr_priority": "first_gpf_candidate", "effective_exception_mask": effective,
            "exception_lane": lane, "delivered_ftq": delivered_ftq,
            "selected_block_valid": True, "vs_nonleaf_pte": bool(nonleaf)}


def _cross_page_metadata_delivery_scope(read, exception: int, meta_exception: int):
    """Bind either RTL half-RVI source to its accepted exception entry.

    Ifu.scala permits a saved half before block 0, or a clean block 0 ending
    in half an RVI followed by a faulting block 1. The latter entry belongs
    to block 1's FTQ even though its first half/data/PC originate in block 0.
    All fields are read in one sample; missing probes remain an explicit gap.
    """
    if (read("io_toIBuffer_valid") != 1 or read("io_toIBuffer_ready") != 1
            or read("io_toIBuffer_bits_exceptionCrossPage") != 1
            or exception not in _FETCH_EXCEPTION_VALUES):
        return None
    if meta_exception == exception:
        source, half = 0, "s2_prevEndIsHalfRviInfo"
        path = "saved_half_before_block0"
    elif meta_exception == 0 and read("s2_icacheMeta_1_exception_value") == exception:
        source, half = 1, "s2_firstEndHalfRvi"
        path = "block0_half_before_faulting_block1"
    else:
        return None
    if read(f"{half}_valid") != 1 or read(f"s2_fetchBlock_{source}_valid") != 1:
        return None
    if source == 1 and read("s2_fetchBlock_0_valid") != 1:
        return None
    half_pc = read(f"{half}_bits_pc_addr") << 1
    half_data = read(f"{half}_bits_data")
    source_start = read(f"s2_fetchBlock_{source}_startVAddr_addr") << 1
    if (half_pc & 0xFFF != 0xFFE or source_start != half_pc + 2
            or not 0 <= half_data < (1 << 16) or half_data & 3 != 3):
        return None
    if source == 1:
        first_start = read("s2_fetchBlock_0_startVAddr_addr") << 1
        if not 0 <= half_pc - first_start < 64:
            return None
    valid = read("io_toIBuffer_bits_valid")
    enq = read("io_toIBuffer_bits_enqEnable")
    mask = read("io_toIBuffer_bits_exceptionMask")
    limit = (1 << _IFU_OUTPUT_SLOT_COUNT) - 1
    if (any(value < 0 or value > limit for value in (valid, enq, mask))
            or enq & ~valid or not mask or mask & (mask - 1)
            or valid & enq & mask != mask):
        return None
    lane = mask.bit_length() - 1
    block_sel = read(f"s2_alignedInstrVec_{lane}_blockSel")
    cross_block = read(f"s2_alignedInstrVec_{lane}_isCrossBlockInstr")
    if block_sel != 0 or cross_block != source:
        return None
    delivered_pc = read(f"s2_alignedInstrPcVec_{lane}_addr") << 1
    raw = read(f"s2_alignedInstrVec_{lane}_data")
    output = read(f"io_toIBuffer_bits_instrs_{lane}")
    if (delivered_pc != half_pc or raw & 0xFFFF != half_data
            or output != raw or read(f"s2_alignedInstrVec_{lane}_isRvc") != 0
            or read(f"io_toIBuffer_bits_foldpc_{lane}") != fold_pc(half_pc)):
        return None
    ftq = [read(f"s2_fetchBlock_{source}_ftqIdx_{field}") for field in ("flag", "value")]
    delivered_ftq = [read(f"io_toIBuffer_bits_ftqPtr_{lane}_{field}") for field in ("flag", "value")]
    if ftq[0] not in (0, 1) or delivered_ftq != ftq:
        return None
    return {"cross_page_source": path, "exception_source_block": source,
            "ftq": ftq, "delivered_ftq": delivered_ftq, "start_pc": source_start,
            "half_pc": half_pc, "half_data": half_data, "delivered_pc": delivered_pc,
            "exception_lane": lane, "effective_exception_mask": mask,
            "accepted_exception_type": exception, "delivered_instruction": output}


def _sample_exception_metadata(recorder, dut, cycle: int) -> None:
    """Accumulate the five separately specified BIN-954 components in one run.

    Each witness is a complete accepted S2 transaction, not a pending bit or
    a fragment joined to a later request. Completed component witnesses may
    survive reset (like coverage counters); no in-flight proof is retained.
    SatpFlush is independent of ExceptionType (Ftq.scala backend flags).
    """
    values, paths = {}, {}

    def read(stem, *, gp=False):
        key = f"gpAddrMem.{stem}" if gp else stem
        value, path = (_read_gpaddr_output_with_path(recorder, dut, stem) if gp
                       else _read_ifu_internal_with_path(recorder, dut, stem))
        if value is None:
            raise KeyError(key)
        values[key], paths[key] = int(value), path
        return int(value)

    def note_gap(component, exc):
        key = (component, str(exc.args[0]))
        seen = getattr(recorder, "_ifu_exception_metadata_gaps", set())
        if key not in seen:
            recorder.risk_observations.append({
                "event": "ifu_exception_metadata_missing_probe", "cycle": int(cycle),
                "component": component, "missing": key[1], "bin_id": "BIN-954",
            })
            seen.add(key)
            recorder._ifu_exception_metadata_gaps = seen

    try:
        if read("io_toIBuffer_valid") != 1 or read("io_toIBuffer_ready") != 1:
            return
        if read("io_toIBuffer_bits_enqEnable") == 0:
            return
        ftq = [read("s2_fetchBlock_0_ftqIdx_flag"), read("s2_fetchBlock_0_ftqIdx_value")]
        start_pc = read("s2_fetchBlock_0_startVAddr_addr") << 1
        exception = read("io_toIBuffer_bits_exceptionType_value")
        meta_exception = read("s2_icacheMeta_0_exception_value")
    except KeyError as exc:
        note_gap("delivery", exc)
        return

    observed = set()
    for component, stem in (("backend_exception", "isBackendException"), ("satp_flush", "hasSatpFlush")):
        try:
            if read(f"s2_icacheMeta_0_{stem}") == read(f"io_toIBuffer_bits_{stem}") == 1:
                if component == "satp_flush" or exception == meta_exception in (1, 2, 3):
                    observed.add(component)
        except KeyError as exc:
            note_gap(component, exc)

    cross_scope = None
    if exception in _FETCH_EXCEPTION_VALUES:
        try:
            cross_scope = _cross_page_metadata_delivery_scope(read, exception, meta_exception)
            if cross_scope is not None:
                observed.add("cross_page")
        except KeyError as exc:
            note_gap("cross_page", exc)

    gp_scope = None
    if exception == 2:
        try:
            gp_scope = _gpf_metadata_delivery_scope(read, exception, meta_exception)
            if gp_scope is not None:
                observed.add("gpaddr")
                if gp_scope["vs_nonleaf_pte"]:
                    observed.add("vs_nonleaf_pte")
        except KeyError as exc:
            note_gap("gpaddr", exc)

    witnesses = getattr(recorder, "_ifu_exception_metadata_witnesses", {})
    added = observed - witnesses.keys()
    if not added:
        return
    witness = {"cycle": int(cycle), "ftq": ftq, "start_pc": start_pc,
               "values": dict(values), "signal_paths": dict(paths), "ibuffer_delivery": True}
    for component in added:
        if component in {"gpaddr", "vs_nonleaf_pte"}:
            witnesses[component] = dict(witness, **gp_scope)
        elif component == "cross_page":
            witnesses[component] = dict(witness, **cross_scope)
        else:
            witnesses[component] = witness
    recorder._ifu_exception_metadata_witnesses = witnesses
    recorder._ifu_exception_metadata_checks = set(witnesses)
    evidence = {"event": "ifu_exception_metadata_contract", "cycle": int(cycle),
                "observed_checks": sorted(observed), "accumulated_checks": sorted(witnesses),
                "component_witnesses": dict(witnesses), "ibuffer_delivery": True}
    recorder.risk_observations.append(evidence)
    if {"backend_exception", "satp_flush", "cross_page", "gpaddr", "vs_nonleaf_pte"} <= witnesses.keys():
        mark_owner_v3_checked(
            recorder,
            "BIN-954",
            cycle,
            evidence,
            producer="ifu_exception_metadata_sampler",
        )


def _record_invalid_taken_risk(
    recorder,
    cycle: int,
    risk: str,
    pending: dict[str, Any],
    **observations: Any,
) -> None:
    recorder.risk_observations.append(
        {
            "cycle": int(cycle),
            "risk": str(risk),
            **pending,
            **observations,
        }
    )
    recorder._ifu_invalid_taken_exception_pending = None


def _sample_invalid_taken_exception_cross(recorder, dut, cycle: int) -> None:
    pending = getattr(recorder, "_ifu_invalid_taken_exception_pending", None)
    if pending is not None and int(cycle) > int(pending["s1_cycle"]):
        if pending.get("phase") == "await_ibuffer_post":
            fire_cycle = int(pending["fire_cycle"])
            if int(cycle) > fire_cycle:
                pre_state = pending["ibuffer_pre_fire"]
                post_state = _read_ibuffer_state(recorder, dut)
                s1_state = pending["ibuffer_s1"]
                if not _ibuffer_state_complete(post_state):
                    _record_invalid_taken_risk(
                        recorder,
                        cycle,
                        "ifu_invalid_taken_exception_ibuffer_post_unavailable",
                        pending,
                        ibuffer_post=post_state,
                    )
                else:
                    expected_enq_pointer = _advance_ibuffer_pointer(
                        pre_state["enq_pointer"], 1
                    )
                    pre_distance = _ibuffer_pointer_distance(
                        pre_state["enq_pointer"], pre_state["deq_pointer"]
                    )
                    post_distance = _ibuffer_pointer_distance(
                        post_state["enq_pointer"], post_state["deq_pointer"]
                    )
                    old_head_distinct = (
                        int(pre_state["head_identity"][0])
                        != fold_pc(int(pending["output_pc"]))
                        or tuple(pre_state["head_identity"][1:3])
                        != tuple(pending["output_ftq_identity"])
                    )
                    old_entry_preserved = (
                        int(s1_state["num_valid"]) > 0
                        and int(pre_state["num_valid"]) > 0
                        and int(s1_state["head_valid"]) == 1
                        and int(pre_state["head_valid"]) == 1
                        and int(post_state["head_valid"]) == 1
                        and s1_state["head_identity"] == pre_state["head_identity"]
                        and pre_state["head_identity"] == post_state["head_identity"]
                        and s1_state["deq_pointer"] == pre_state["deq_pointer"]
                        and pre_state["deq_pointer"] == post_state["deq_pointer"]
                        and old_head_distinct
                    )
                    pointer_update_correct = (
                        post_state["enq_pointer"] == expected_enq_pointer
                        and int(post_state["num_valid"])
                        == int(pre_state["num_valid"]) + 1
                        and pre_distance == int(pre_state["num_valid"])
                        and post_distance == int(post_state["num_valid"])
                    )
                    pressure_held = (
                        int(s1_state["backend_can_accept"]) == 0
                        and int(pre_state["backend_can_accept"]) == 0
                        and int(post_state["backend_can_accept"]) == 0
                    )
                    no_ibuffer_flush = (
                        int(s1_state["flush"]) == 0
                        and int(pre_state["flush"]) == 0
                        and int(post_state["flush"]) == 0
                    )
                    checkpoint_passed = (
                        bool(pending["s2_checkpoint_passed"])
                        and old_entry_preserved
                        and pointer_update_correct
                        and pressure_held
                        and no_ibuffer_flush
                    )
                    observations = {
                        **pending,
                        "event": "ifu_invalid_taken_fetch_exception_priority",
                        "ibuffer_post_cycle": int(cycle),
                        "ibuffer_post": post_state,
                        "expected_enq_pointer": expected_enq_pointer,
                        "pre_pointer_distance": int(pre_distance),
                        "post_pointer_distance": int(post_distance),
                        "old_head_distinct_from_exception": bool(old_head_distinct),
                        "old_unconsumed_entry_preserved": bool(old_entry_preserved),
                        "ibuffer_pointer_update_correct": bool(pointer_update_correct),
                        "backend_pressure_held": bool(pressure_held),
                        "no_ibuffer_flush": bool(no_ibuffer_flush),
                        "checkpoint_passed": bool(checkpoint_passed),
                    }
                    if checkpoint_passed:
                        recorder.mark(
                            "ifu_invalid_taken_exception",
                            "observed",
                            cycle,
                            observations,
                        )
                        recorder._ifu_invalid_taken_exception_pending = None
                    else:
                        _record_invalid_taken_risk(
                            recorder,
                            cycle,
                            "ifu_invalid_taken_exception_checkpoint_failed",
                            pending,
                            **observations,
                        )
        else:
            age = int(cycle) - int(pending["s1_cycle"])
            values = {
                "s2_valid": _read_ifu_internal(recorder, dut, "s2_valid_valid"),
                "s2_flush": _read_ifu_internal(recorder, dut, "s2_flush"),
                "s2_req_is_uncache": _read_ifu_request_is_uncache(recorder, dut, "s2"),
                "s2_ftq_flag": _read_ifu_internal(
                    recorder, dut, "s2_fetchBlock_0_ftqIdx_flag"
                ),
                "s2_ftq_value": _read_ifu_internal(
                    recorder, dut, "s2_fetchBlock_0_ftqIdx_value"
                ),
                "s2_exception": _read_ifu_internal(
                    recorder, dut, "s2_icacheMeta_0_exception_value"
                ),
                "s2_instr_count": _read_ifu_internal(recorder, dut, "s2_instrCount"),
                "to_ibuffer_valid": _read_ifu_internal(
                    recorder, dut, "io_toIBuffer_valid"
                ),
                "to_ibuffer_ready": _read_ifu_internal(
                    recorder, dut, "io_toIBuffer_ready"
                ),
                "to_ibuffer_enq": _read_ifu_internal(
                    recorder, dut, "io_toIBuffer_bits_enqEnable"
                ),
                "to_ibuffer_valid_mask": _read_ifu_internal(
                    recorder, dut, "io_toIBuffer_bits_valid"
                ),
                "to_ibuffer_exception": _read_ifu_internal(
                    recorder, dut, "io_toIBuffer_bits_exceptionType_value"
                ),
            }
            exception_mask = _read_ifu_output_mask(recorder, dut, "exceptionMask")
            if values["s2_flush"] == 1:
                recorder._ifu_invalid_taken_exception_pending = None
            elif age > _INVALID_TAKEN_S2_TIMEOUT_CYCLES and not pending.get(
                "held_payload_signature"
            ):
                _record_invalid_taken_risk(
                    recorder,
                    cycle,
                    "ifu_invalid_taken_exception_s2_timeout",
                    pending,
                    s2_observation=values,
                )
            elif all(value is not None for value in values.values()) and exception_mask is not None:
                observed_identity = (
                    int(values["s2_ftq_flag"]),
                    int(values["s2_ftq_value"]),
                )
                same_s2_identity = (
                    int(values["s2_valid"]) == 1
                    and observed_identity == tuple(pending["ftq_identity"])
                )
                if int(values["s2_valid"]) == 1 and not same_s2_identity:
                    _record_invalid_taken_risk(
                        recorder,
                        cycle,
                        "ifu_invalid_taken_exception_s2_identity_mismatch",
                        pending,
                        observed_s2_identity=observed_identity,
                        s2_observation=values,
                    )
                elif same_s2_identity:
                    if int(values["to_ibuffer_valid"]) != 1:
                        if pending.get("held_payload_signature") is not None:
                            _record_invalid_taken_risk(
                                recorder,
                                cycle,
                                "ifu_invalid_taken_exception_payload_dropped_under_backpressure",
                                pending,
                                s2_observation=values,
                            )
                    else:
                        active_mask = int(values["to_ibuffer_enq"]) & int(
                            values["to_ibuffer_valid_mask"]
                        )
                        active_slots = _active_ifu_output_slots(
                            int(values["to_ibuffer_enq"]),
                            int(values["to_ibuffer_valid_mask"]),
                        )
                        active_slot = active_slots[0] if len(active_slots) == 1 else None
                        output_pc = (
                            None
                            if active_slot is None
                            else _decode_pruned_pc(
                                _read_ifu_internal(
                                    recorder, dut, f"s2_alignedInstrPcVec_{active_slot}_addr"
                                )
                            )
                        )
                        output_foldpc = (
                            None if active_slot is None
                            else _read_ifu_output_slot(recorder, dut, "foldpc", active_slot)
                        )
                        foldpc_matches_pc = (
                            output_pc is not None
                            and output_foldpc is not None
                            and int(output_foldpc) == fold_pc(int(output_pc))
                        )
                        output_ftq = (
                            None
                            if active_slot is None
                            else (
                                _read_ifu_output_slot(
                                    recorder, dut, "ftqPtr", active_slot, "_flag"
                                ),
                                _read_ifu_output_slot(
                                    recorder, dut, "ftqPtr", active_slot, "_value"
                                ),
                            )
                        )
                        s2_checkpoint_passed = (
                            int(values["s2_req_is_uncache"]) == 0
                            and int(values["s2_exception"])
                            == int(pending["exception_type"])
                            and int(values["to_ibuffer_exception"])
                            == int(pending["exception_type"])
                            and int(values["s2_instr_count"]) == 1
                            and int(values["to_ibuffer_enq"]).bit_count() == 1
                            and int(values["to_ibuffer_valid_mask"]).bit_count() == 1
                            and active_mask.bit_count() == 1
                            and int(exception_mask) == active_mask
                            and output_pc == pending["expected_pc"]
                            and foldpc_matches_pc
                            and output_ftq == tuple(pending["ftq_identity"])
                        )
                        payload_signature = (
                            int(active_mask),
                            int(exception_mask),
                            output_pc,
                            output_foldpc,
                            output_ftq,
                            int(values["to_ibuffer_exception"]),
                            int(values["s2_instr_count"]),
                        )
                        held_signature = pending.get("held_payload_signature")
                        if held_signature is not None and payload_signature != tuple(
                            held_signature
                        ):
                            _record_invalid_taken_risk(
                                recorder,
                                cycle,
                                "ifu_invalid_taken_exception_payload_changed_under_backpressure",
                                pending,
                                current_payload_signature=payload_signature,
                                s2_observation=values,
                            )
                        elif not s2_checkpoint_passed:
                            _record_invalid_taken_risk(
                                recorder,
                                cycle,
                                "ifu_invalid_taken_exception_checkpoint_failed",
                                pending,
                                s2_observation=values,
                                active_slot=active_slot,
                                active_mask=int(active_mask),
                                exception_mask=int(exception_mask),
                                output_pc=output_pc,
                                output_foldpc=output_foldpc,
                                foldpc_matches_pc=foldpc_matches_pc,
                                output_ftq_identity=output_ftq,
                            )
                        elif int(values["to_ibuffer_ready"]) == 0:
                            pending["held_payload_signature"] = payload_signature
                            pending["held_cycles"] = int(pending.get("held_cycles", 0)) + 1
                            pending["last_held_cycle"] = int(cycle)
                            if int(pending["held_cycles"]) > _INVALID_TAKEN_HOLD_TIMEOUT_CYCLES:
                                _record_invalid_taken_risk(
                                    recorder,
                                    cycle,
                                    "ifu_invalid_taken_exception_backpressure_timeout",
                                    pending,
                                    s2_observation=values,
                                )
                        else:
                            pre_state = _read_ibuffer_state(recorder, dut)
                            if not _ibuffer_state_complete(pre_state):
                                _record_invalid_taken_risk(
                                    recorder,
                                    cycle,
                                    "ifu_invalid_taken_exception_ibuffer_pre_unavailable",
                                    pending,
                                    ibuffer_pre_fire=pre_state,
                                )
                            else:
                                pending.update(
                                    {
                                        "phase": "await_ibuffer_post",
                                        "fire_cycle": int(cycle),
                                        "s2_cycle": int(cycle),
                                        "s2_observation": values,
                                        "active_slot": active_slot,
                                        "active_mask": int(active_mask),
                                        "exception_mask": int(exception_mask),
                                        "output_pc": output_pc,
                                        "output_foldpc": output_foldpc,
                                        "foldpc_matches_pc": foldpc_matches_pc,
                                        "output_ftq_identity": output_ftq,
                                        "exception_won": True,
                                        "single_instruction_delivered": True,
                                        "younger_normal_instruction_delivered": False,
                                        "s2_checkpoint_passed": True,
                                        "ibuffer_pre_fire": pre_state,
                                    }
                                )

    s1_valid = _read_ifu_internal(recorder, dut, "s1_valid")
    s1_fire = _read_ifu_internal(recorder, dut, "s1_fire")
    invalid_taken = _read_ifu_internal(recorder, dut, "s1_invalidTaken_0")
    exception = _read_ifu_internal(recorder, dut, "s1_icacheMeta_0_exception_value")
    instr_count = _read_ifu_internal(recorder, dut, "s1_instrCount")
    s1_flush = _read_ifu_internal(recorder, dut, "s1_flush")
    ftq_flag = _read_ifu_internal(recorder, dut, "s1_fetchBlock_0_ftqIdx_flag")
    ftq_value = _read_ifu_internal(recorder, dut, "s1_fetchBlock_0_ftqIdx_value")
    start_pc = _read_ifu_internal(recorder, dut, "s1_fetchBlock_0_startVAddr_addr")
    prev_half_valid = _read_ifu_internal(
        recorder, dut, "s1_prevEndHalfRviInfo_valid"
    )
    prev_half_pc = _read_ifu_internal(
        recorder, dut, "s1_prevEndHalfRviInfo_bits_pc_addr"
    )
    if None in {
        s1_valid,
        s1_fire,
        invalid_taken,
        exception,
        instr_count,
        s1_flush,
        ftq_flag,
        ftq_value,
        start_pc,
        prev_half_valid,
        prev_half_pc,
    }:
        return
    if (
        getattr(recorder, "_ifu_invalid_taken_exception_pending", None) is None
        and int(s1_valid) == 1
        and int(s1_fire) == 1
        and int(invalid_taken) == 1
        and int(exception) in _FETCH_EXCEPTION_VALUES
        and int(s1_flush) == 0
    ):
        evidence = {
            "event": "ifu_s1_invalid_taken_with_fetch_exception",
            "s1_cycle": int(cycle),
            "exception_type": int(exception),
            "s1_instr_count": int(instr_count),
            "ftq_identity": (int(ftq_flag), int(ftq_value)),
            "expected_pc": (
                int(prev_half_pc) if int(prev_half_valid) else int(start_pc)
            )
            << 1,
            "previous_half_rvi": bool(prev_half_valid),
            "invalid_taken_observed": True,
            "fetch_exception_observed": True,
        }
        if int(instr_count) == 1:
            ibuffer_s1 = _read_ibuffer_state(recorder, dut)
            evidence.update(
                {
                    "phase": "await_s2",
                    "held_cycles": 0,
                    "ibuffer_s1": ibuffer_s1,
                }
            )
            s1_pointer_consistent = (
                _ibuffer_state_complete(ibuffer_s1)
                and _ibuffer_pointer_distance(
                    ibuffer_s1["enq_pointer"], ibuffer_s1["deq_pointer"]
                )
                == int(ibuffer_s1["num_valid"])
            )
            old_unconsumed_entry_present = (
                _ibuffer_state_complete(ibuffer_s1)
                and int(ibuffer_s1["num_valid"]) > 0
                and int(ibuffer_s1["head_valid"]) == 1
                and int(ibuffer_s1["backend_can_accept"]) == 0
                and int(ibuffer_s1["flush"]) == 0
                and s1_pointer_consistent
            )
            if (
                getattr(recorder, "_ifu_invalid_taken_exception_pending", None)
                is None
                and old_unconsumed_entry_present
            ):
                recorder._ifu_invalid_taken_exception_pending = evidence
            elif not old_unconsumed_entry_present:
                _record_invalid_taken_risk(
                    recorder,
                    cycle,
                    "ifu_invalid_taken_exception_missing_old_ibuffer_entry",
                    evidence,
                    s1_pointer_consistent=bool(s1_pointer_consistent),
                )
        else:
            recorder.risk_observations.append(
                {
                    "cycle": int(cycle),
                    "risk": "ifu_invalid_taken_exception_not_truncated_in_s1",
                    **evidence,
                }
            )


def _sample_instr_boundary_tail(recorder, dut, cycle: int) -> None:
    s1_valid = _read_ifu_internal(recorder, dut, "s1_valid")
    s1_fire = _read_ifu_internal(recorder, dut, "s1_fire")
    s1_flush = _read_ifu_internal(recorder, dut, "s1_flush")
    s1_req_is_uncache = _read_ifu_request_is_uncache(recorder, dut, "s1")
    total_end_is_half_rvi = _read_ifu_internal(
        recorder, dut, "s1_totalEndIsHalfRvi"
    )
    total_end_pc = _read_ifu_internal(
        recorder, dut, "s1_totalEndHalfRvi_bits_pc_addr"
    )
    total_end_data = _read_ifu_internal(
        recorder, dut, "s1_totalEndHalfRvi_bits_data"
    )
    if None in {s1_valid, s1_fire, s1_flush, s1_req_is_uncache, total_end_is_half_rvi}:
        return
    if (
        int(s1_valid) == 1
        and int(s1_fire) == 1
        and int(s1_flush) == 0
        and int(s1_req_is_uncache) == 0
        and int(total_end_is_half_rvi) == 1
    ):
        recorder.mark(
            "ifu_instr_boundary_half",
            "tail_half_detected",
            cycle,
            {
                "event": "ifu_s1_boundary_tail_half_rvi",
                "s1_total_end_half_pc": total_end_pc,
                "s1_total_end_half_data": total_end_data,
                "s1_total_end_is_half_rvi": 1,
            },
        )
        # Current RTL represents the cross-fetch-block RVI case either as a
        # stitched output or as an explicit saved half-RVI state.  The latter
        # is the observable implementation when the first block ends before
        # the next block is available, and is the same functional leaf's
        # accepted "or enter half state" outcome.
        recorder.mark(
            "ifu_data_slice",
            "rvi_crosses_fetch_blocks",
            cycle,
            {
                "event": "ifu_rvi_crosses_fetch_blocks_half_state",
                "s1_total_end_half_pc": total_end_pc,
                "s1_total_end_half_data": total_end_data,
                "s1_total_end_is_half_rvi": 1,
                "boundary_state": "saved_half_rvi",
                "mapping_note": "current_rtl_uses_half_state_when_second_block_is_not_yet_available",
            },
        )
        recorder.mark(
            "ifu_instr_boundary_v3",
            "tail_half_state",
            cycle,
            {
                "event": "ifu_s0_v3_tail_half_state",
                "s1_total_end_half_pc": total_end_pc,
                "s1_total_end_half_data": total_end_data,
                "s1_total_end_is_half_rvi": 1,
            },
        )


def _sample_pred_taken_index_mapping(recorder, dut, cycle: int) -> None:
    s1_valid = _read_ifu_internal(recorder, dut, "s1_valid")
    raw_valid = _read_ifu_internal(recorder, dut, "s1_rawInstrValid")
    total_range = _read_ifu_internal(recorder, dut, "s1_totalRange")
    first_range = _read_ifu_internal(recorder, dut, "s1_firstRange")
    merged_taken_mask = _read_ifu_internal(recorder, dut, "s1_mergedPredTakenMask")
    if None in {s1_valid, raw_valid, total_range, first_range, merged_taken_mask} or s1_valid != 1:
        return

    block_valid = [
        _read_ifu_internal(recorder, dut, f"s1_fetchBlock_{block}_valid")
        for block in range(2)
    ]
    taken_valid = [
        _read_ifu_internal(
            recorder, dut, f"s1_fetchBlock_{block}_takenCfiOffset_valid"
        )
        for block in range(2)
    ]
    taken_bits = [
        _read_ifu_internal(
            recorder, dut, f"s1_fetchBlock_{block}_takenCfiOffset_bits"
        )
        for block in range(2)
    ]
    if None in {*block_valid, *taken_valid}:
        return

    total_raw_valid = int(raw_valid) & int(total_range)
    first_range = int(first_range)
    merged_taken_mask = int(merged_taken_mask)
    first_count = (total_raw_valid & first_range).bit_count()
    total_count = total_raw_valid.bit_count()
    first_end_half = _read_ifu_internal(recorder, dut, "s1_firstEndIsHalfRvi")
    total_end_half = _read_ifu_internal(recorder, dut, "s1_totalEndIsHalfRvi")
    common = {
        "s1_total_raw_instr_valid": total_raw_valid,
        "s1_first_range": first_range,
        "s1_merged_pred_taken_mask": merged_taken_mask,
        "first_instr_count": first_count,
        "total_instr_count": total_count,
        "block_valid": block_valid,
        "taken_valid": taken_valid,
    }
    if (
        block_valid[0] == 1
        and taken_valid[0] == 1
        and taken_valid[1] == 0
        and first_end_half == 0
        and first_count > 0
        and merged_taken_mask == 1 << (first_count - 1)
    ):
        mapping_evidence = {
            **common,
            "selected_block": 0,
            "expected_compacted_index": first_count - 1,
        }
        mark_owner_v3_checked(
            recorder,
            "BIN-916",
            cycle,
            mapping_evidence,
            producer="ifu_pred_taken_index_sampler",
        )
        mark_owner_v3_checked(
            recorder,
            "BIN-915",
            cycle,
            {**mapping_evidence, "end_boundary_checked": True},
            producer="ifu_pred_taken_index_sampler",
        )
        # If the first block has a taken CFI, its offset is the RTL source of
        # s1_firstEndPos; the private alias itself is not emitted by Verilator.
        first_end_pos = taken_bits[0]
        if first_end_pos is not None and 0 <= int(first_end_pos) <= 15:
            mark_owner_v3_checked(
                recorder,
                "BIN-914",
                cycle,
                {
                    **mapping_evidence,
                    "first_end_pos": int(first_end_pos),
                    "first_range_checked": True,
                },
                producer="ifu_pred_taken_index_sampler",
            )
    if (
        block_valid[1] == 1
        and taken_valid[0] == 0
        and taken_valid[1] == 1
        and total_end_half == 0
        and total_count > first_count > 0
        and merged_taken_mask == 1 << (total_count - 1)
    ):
        mapping_evidence = {
            **common,
            "selected_block": 1,
            "expected_compacted_index": total_count - 1,
            "first_block_contribution": first_count,
        }
        mark_owner_v3_checked(
            recorder,
            "BIN-918",
            cycle,
            mapping_evidence,
            producer="ifu_pred_taken_index_sampler",
        )
        mark_owner_v3_checked(
            recorder,
            "BIN-915",
            cycle,
            {**mapping_evidence, "end_boundary_checked": True},
            producer="ifu_pred_taken_index_sampler",
        )


def _record_predchecker_wb_half_rvi_observation_once(
    recorder,
    cycle: int,
    event: str,
    **observations: Any,
) -> None:
    """Keep a failed BIN-948 writeback proof visible without promoting it."""

    key = (str(event), repr(observations))
    seen = getattr(recorder, "_ifu_predchecker_wb_half_rvi_observations", set())
    if key in seen:
        return
    seen.add(key)
    recorder._ifu_predchecker_wb_half_rvi_observations = seen
    recorder.risk_observations.append(
        {
            "event": str(event),
            "cycle": int(cycle),
            "coverage_promotion": "none",
            **observations,
        }
    )


def _sample_predchecker_wb_half_rvi_selection(recorder, dut, cycle: int) -> None:
    """Prove the current V3 registered writeback selection for BIN-948.

    #6220 deliberately keeps two meanings of the checker block selector:
    raw ``blockSel`` selects the first/total saved half-RVI record, while
    ``blockSel | isCrossBlockInstr`` selects the FTQ owner.  The proof reads
    both meanings from the same writeback cycle and fails closed on any
    unobservable probe or payload disagreement.
    """

    redirect_valid, redirect_valid_path = _read_predchecker_with_path(
        recorder, dut, "io_resp_stage2Out_checkerRedirect_valid"
    )
    registered_invalid_taken, registered_invalid_taken_path = _read_predchecker_with_path(
        recorder, dut, "invalidTakenNext"
    )
    if redirect_valid != 1 or registered_invalid_taken != 1:
        return

    pred_fields = (
        "io_resp_stage2Out_checkerRedirect_bits_invalidTaken",
        "io_resp_stage2Out_checkerRedirect_bits_blockSel",
        "io_resp_stage2Out_checkerRedirect_bits_isCrossBlockInstr",
        "io_resp_stage2Out_checkerRedirect_bits_target_addr",
        "io_resp_stage2Out_checkerRedirect_bits_taken",
        "io_resp_stage2Out_checkerRedirect_bits_isRVC",
        "io_resp_stage2Out_checkerRedirect_bits_attribute_branchType",
        "io_resp_stage2Out_checkerRedirect_bits_attribute_rasAction",
        "io_resp_stage2Out_checkerRedirect_bits_endOffset",
    )
    ifu_fields = (
        "wbRedirect_valid",
        "io_toFtq_wbRedirect_valid",
        "io_toFtq_wbRedirect_bits_target",
        "io_toFtq_wbRedirect_bits_taken",
        "io_toFtq_wbRedirect_bits_isRVC",
        "io_toFtq_wbRedirect_bits_attribute_branchType",
        "io_toFtq_wbRedirect_bits_attribute_rasAction",
        "io_toFtq_wbRedirect_bits_ftqOffset",
        "io_toFtq_wbRedirect_bits_ftqIdx_flag",
        "io_toFtq_wbRedirect_bits_ftqIdx_value",
        "io_toFtq_wbRedirect_bits_pc",
    )
    values: dict[str, Optional[int]] = {
        "checker_redirect_valid": redirect_valid,
        "invalid_taken_next": registered_invalid_taken,
    }
    paths: dict[str, Optional[str]] = {
        "checker_redirect_valid": redirect_valid_path,
        "invalid_taken_next": registered_invalid_taken_path,
    }
    for field in pred_fields:
        value, path = _read_predchecker_with_path(recorder, dut, field)
        values[field] = value
        paths[field] = path
    for field in ifu_fields:
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        values[field] = value
        paths[field] = path

    raw_block_sel = values[
        "io_resp_stage2Out_checkerRedirect_bits_blockSel"
    ]
    is_cross_block_instr = values[
        "io_resp_stage2Out_checkerRedirect_bits_isCrossBlockInstr"
    ]
    if raw_block_sel is not None and is_cross_block_instr is not None:
        effective_owner = int(raw_block_sel) | int(is_cross_block_instr)
        selected_half = "wbTotalEndHalfRvi" if int(raw_block_sel) else "wbFirstEndHalfRvi"
        for field in (
            f"{selected_half}_valid",
            f"{selected_half}_bits_pc_addr",
            f"{selected_half}_bits_data",
            f"wbAlignFetchBlock_{effective_owner}_ftqIdx_flag",
            f"wbAlignFetchBlock_{effective_owner}_ftqIdx_value",
            f"wbAlignFetchBlock_{effective_owner}_startVAddr_addr",
        ):
            value, path = _read_ifu_internal_with_path(recorder, dut, field)
            values[field] = value
            paths[field] = path
    else:
        effective_owner = None
        selected_half = None

    missing = sorted(name for name, value in values.items() if value is None)
    if missing:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_probe_missing",
            missing=missing,
            signal_paths={name: paths.get(name) for name in sorted(paths)},
        )
        return

    assert raw_block_sel is not None
    assert is_cross_block_instr is not None
    assert effective_owner is not None
    assert selected_half is not None
    checker_invalid_taken = int(
        values["io_resp_stage2Out_checkerRedirect_bits_invalidTaken"]
    )
    transport_valid = (
        int(values["wbRedirect_valid"]) == 1
        and int(values["io_toFtq_wbRedirect_valid"]) == 1
    )
    if checker_invalid_taken != 1 or not transport_valid:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_transport_mismatch",
            checker_invalid_taken=checker_invalid_taken,
            wb_redirect_valid=int(values["wbRedirect_valid"]),
            to_ftq_wb_redirect_valid=int(values["io_toFtq_wbRedirect_valid"]),
            raw_block_sel=int(raw_block_sel),
            is_cross_block_instr=int(is_cross_block_instr),
            effective_owner=int(effective_owner),
            signal_paths={name: paths.get(name) for name in sorted(paths)},
        )
        return

    selected_valid = int(values[f"{selected_half}_valid"])
    expected_ftq_idx = (
        int(values[f"wbAlignFetchBlock_{effective_owner}_ftqIdx_flag"]),
        int(values[f"wbAlignFetchBlock_{effective_owner}_ftqIdx_value"]),
    )
    observed_ftq_idx = (
        int(values["io_toFtq_wbRedirect_bits_ftqIdx_flag"]),
        int(values["io_toFtq_wbRedirect_bits_ftqIdx_value"]),
    )
    checker_target_addr = int(
        values["io_resp_stage2Out_checkerRedirect_bits_target_addr"]
    )
    checker_target = _decode_pruned_pc(checker_target_addr)
    assert checker_target is not None
    expected_ftq_pc_addr = int(
        values[f"wbAlignFetchBlock_{effective_owner}_startVAddr_addr"]
    )
    expected_ftq_pc = _decode_pruned_pc(expected_ftq_pc_addr)
    assert expected_ftq_pc is not None
    payload_checks = {
        "target": int(checker_target)
        == int(values["io_toFtq_wbRedirect_bits_target"]),
        "taken": int(values["io_resp_stage2Out_checkerRedirect_bits_taken"])
        == int(values["io_toFtq_wbRedirect_bits_taken"]),
        "is_rvc": int(values["io_resp_stage2Out_checkerRedirect_bits_isRVC"])
        == int(values["io_toFtq_wbRedirect_bits_isRVC"]),
        "branch_type": int(
            values["io_resp_stage2Out_checkerRedirect_bits_attribute_branchType"]
        )
        == int(values["io_toFtq_wbRedirect_bits_attribute_branchType"]),
        "ras_action": int(
            values["io_resp_stage2Out_checkerRedirect_bits_attribute_rasAction"]
        )
        == int(values["io_toFtq_wbRedirect_bits_attribute_rasAction"]),
        "end_offset": int(values["io_resp_stage2Out_checkerRedirect_bits_endOffset"])
        == int(values["io_toFtq_wbRedirect_bits_ftqOffset"]),
        "ftq_idx": observed_ftq_idx == expected_ftq_idx,
        "ftq_pc": int(values["io_toFtq_wbRedirect_bits_pc"])
        == int(expected_ftq_pc),
    }
    payload_matches = all(payload_checks.values())
    evidence = {
        "event": "ifu_predchecker_wb_half_rvi_selected",
        "checker_redirect_valid": 1,
        "invalid_taken_next": 1,
        "checker_invalid_taken": 1,
        "raw_block_sel": int(raw_block_sel),
        "is_cross_block_instr": int(is_cross_block_instr),
        "effective_owner": int(effective_owner),
        "selected_half_record": selected_half,
        "selected_half_valid": selected_valid,
        "selected_half_pc": _decode_pruned_pc(
            values[f"{selected_half}_bits_pc_addr"]
        ),
        "selected_half_data": int(values[f"{selected_half}_bits_data"]),
        "expected_ftq_idx": expected_ftq_idx,
        "observed_ftq_idx": observed_ftq_idx,
        "checker_target_addr": checker_target_addr,
        "checker_target": int(checker_target),
        "outbound_target": int(values["io_toFtq_wbRedirect_bits_target"]),
        "checker_payload": {
            "taken": int(values["io_resp_stage2Out_checkerRedirect_bits_taken"]),
            "is_rvc": int(values["io_resp_stage2Out_checkerRedirect_bits_isRVC"]),
            "branch_type": int(
                values["io_resp_stage2Out_checkerRedirect_bits_attribute_branchType"]
            ),
            "ras_action": int(
                values["io_resp_stage2Out_checkerRedirect_bits_attribute_rasAction"]
            ),
            "end_offset": int(values["io_resp_stage2Out_checkerRedirect_bits_endOffset"]),
        },
        "outbound_payload": {
            "taken": int(values["io_toFtq_wbRedirect_bits_taken"]),
            "is_rvc": int(values["io_toFtq_wbRedirect_bits_isRVC"]),
            "branch_type": int(values["io_toFtq_wbRedirect_bits_attribute_branchType"]),
            "ras_action": int(values["io_toFtq_wbRedirect_bits_attribute_rasAction"]),
            "end_offset": int(values["io_toFtq_wbRedirect_bits_ftqOffset"]),
            "pc_addr": int(values["io_toFtq_wbRedirect_bits_pc"]),
        },
        "expected_ftq_pc_addr": expected_ftq_pc_addr,
        "expected_ftq_pc": int(expected_ftq_pc),
        "payload_checks": payload_checks,
        "payload_matches": payload_matches,
        "signal_paths": {name: paths.get(name) for name in sorted(paths)},
    }
    if selected_valid == 1 and payload_matches:
        mark_owner_v3_checked(
            recorder,
            "BIN-948",
            cycle,
            evidence,
            producer="ifu_predchecker_wb_half_rvi_sampler",
        )
        recorder._ifu_predchecker_wb_half_rvi_recovery = {
            "redirect_cycle": int(cycle),
            "s0_fire_seen": False,
            "s0_fire_cycle": None,
            "selected_half_record": selected_half,
            "selected_half_pc_addr": int(
                values[f"{selected_half}_bits_pc_addr"]
            ),
            "selected_half_data": int(values[f"{selected_half}_bits_data"]),
            "signal_paths": {name: paths.get(name) for name in sorted(paths)},
        }
        # BIN-940 additionally requires the restored instruction to reach a
        # real S2/IBuffer transfer, without an intervening cancellation.
        recorder._ifu_invalid_taken_half_delivery = {
            "redirect_cycle": int(cycle), "phase": "s0",
            "last_cycle": int(cycle), "redirect": evidence,
            "signal_paths": dict(paths),
        }
    else:
        mismatch_evidence = dict(evidence)
        mismatch_evidence["source_event"] = mismatch_evidence.pop("event")
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_selection_mismatch",
            **mismatch_evidence,
        )


def _sample_predchecker_wb_half_rvi_recovery(recorder, dut, cycle: int) -> None:
    """Check that a checker redirect's saved half-RVI is consumed by S1.

    The V3 valid bit is updated only when the following S0 transaction fires;
    observing the writeback record alone therefore cannot prove BIN-921.
    Keep the redirect payload pending until a subsequent S0/S1 transaction
    reconstructs the same instruction at the saved PC.
    """

    pending = getattr(recorder, "_ifu_predchecker_wb_half_rvi_recovery", None)
    if pending is None or int(cycle) <= int(pending["redirect_cycle"]):
        return

    if int(cycle) - int(pending["redirect_cycle"]) > 64:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_recovery_timeout",
            redirect_cycle=int(pending["redirect_cycle"]),
            signal_paths=pending.get("signal_paths", {}),
        )
        recorder._ifu_predchecker_wb_half_rvi_recovery = None
        return

    s0_fire, s0_fire_path = _read_ifu_internal_with_path(recorder, dut, "s0_fire")
    s1_valid, s1_valid_path = _read_ifu_internal_with_path(recorder, dut, "s1_valid")
    if s0_fire is None or s1_valid is None:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_recovery_probe_missing",
            missing=[
                name
                for name, value in (("s0_fire", s0_fire), ("s1_valid", s1_valid))
                if value is None
            ],
            signal_paths={"s0_fire": s0_fire_path, "s1_valid": s1_valid_path},
        )
        return

    if not pending["s0_fire_seen"]:
        if int(s0_fire) == 1:
            pending["s0_fire_seen"] = True
        return
    if int(s1_valid) != 1:
        return

    fields = {
        "s1_prevEndHalfRviInfo_valid": None,
        "s1_prevIBufEnqPtrDup_dup_0_value": None,
        "s1_useUncacheFetch": None,
    }
    paths = dict(pending.get("signal_paths", {}))
    for field in fields:
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        fields[field] = value
        paths[field] = path
    missing = sorted(name for name, value in fields.items() if value is None)
    if missing:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_recovery_probe_missing",
            missing=missing,
            signal_paths=paths,
        )
        return
    if int(fields["s1_useUncacheFetch"]) != 0:
        return
    if int(fields["s1_prevEndHalfRviInfo_valid"]) != 1:
        return

    lane = int(fields["s1_prevIBufEnqPtrDup_dup_0_value"]) & 0x3
    lane_fields = {
        "pc_addr": f"s1_alignedInstrPcVec_{lane}_addr",
        "data": f"s1_alignedInstrVec_{lane}_data",
        "is_rvc": f"s1_alignedInstrVec_{lane}_isRvc",
    }
    lane_values = {}
    for name, field in lane_fields.items():
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        lane_values[name] = value
        paths[field] = path
    missing = sorted(name for name, value in lane_values.items() if value is None)
    if missing:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_recovery_lane_probe_missing",
            lane=lane,
            missing=missing,
            signal_paths=paths,
        )
        return

    reconstructed = (
        int(lane_values["pc_addr"]) == int(pending["selected_half_pc_addr"])
        and (int(lane_values["data"]) & 0xFFFF) == int(pending["selected_half_data"])
        and int(lane_values["is_rvc"]) == 0
    )
    evidence = {
        "event": "ifu_predchecker_wb_half_rvi_recovered",
        "redirect_cycle": int(pending["redirect_cycle"]),
        "recovery_cycle": int(cycle),
        "s0_fire_cycle": int(pending["s0_fire_cycle"]),
        "selected_half_record": pending["selected_half_record"],
        "selected_half_pc": _decode_pruned_pc(pending["selected_half_pc_addr"]),
        "selected_half_data": int(pending["selected_half_data"]),
        "s1_prev_end_half_valid": int(fields["s1_prevEndHalfRviInfo_valid"]),
        "s1_prev_ibuf_ptr": int(fields["s1_prevIBufEnqPtrDup_dup_0_value"]),
        "lane": lane,
        "reconstructed_pc": _decode_pruned_pc(lane_values["pc_addr"]),
        "reconstructed_data": int(lane_values["data"]),
        "reconstructed_is_rvc": int(lane_values["is_rvc"]),
        "reconstructed": bool(reconstructed),
        "signal_paths": paths,
    }
    if reconstructed:
        mark_owner_v3_checked(
            recorder,
            "BIN-921",
            cycle,
            evidence,
            producer="ifu_predchecker_wb_half_rvi_recovery_sampler",
        )
        recorder._ifu_predchecker_wb_half_rvi_recovery = None
    else:
        _record_predchecker_wb_half_rvi_observation_once(
            recorder,
            cycle,
            "ifu_predchecker_wb_half_rvi_recovery_mismatch",
            **evidence,
        )


def _sample_invalid_taken_half_delivery(recorder, dut, cycle: int) -> None:
    """BIN-940: one checked invalidTaken writeback through restored delivery.

    Called before the backend recovery guard so cancellation cannot disappear
    during skipped cfVec sampling. Missing probes and broken cycle continuity
    invalidate the pending proof; no reset/default value is a witness.
    """
    pending = getattr(recorder, "_ifu_invalid_taken_half_delivery", None)
    if pending is None or cycle <= pending["redirect_cycle"]:
        return
    paths = pending["signal_paths"]

    def read(stem):
        value, path = _read_ifu_internal_with_path(recorder, dut, stem)
        paths[stem] = path
        if value is None:
            raise KeyError(stem)
        return int(value)

    def require(condition, reason):
        if not condition:
            raise ValueError(reason)

    def read_predecode(stage, lane):
        # Generated Ifu.sv registers S1 instruction.isRvc directly into
        # S2 pdInfo.isRVC; the duplicate S1 pdInfo width wire is optimized out.
        width = (f"s1_alignedInstrVec_{lane}_isRvc" if stage == "s1"
                 else f"s2_alignedPdInfoVec_{lane}_isRVC")
        return {"isRVC": read(width), "brAttribute_branchType":
                read(f"{stage}_alignedPdInfoVec_{lane}_brAttribute_branchType")}

    try:
        require(cycle == pending["last_cycle"] + 1, "sampling_gap")
        pending["last_cycle"] = int(cycle)
        require(cycle - pending["redirect_cycle"] <= 128, "recovery_timeout")
        require(read("io_fromFtq_redirect_valid") == 0, "backend_cancellation")
        require(read("uncacheRedirect_valid") == 0, "uncache_cancellation")
        require(read("wbRedirect_valid") == 0, "new_checker_cancellation")
        saved = pending["redirect"]
        pc = int(saved["selected_half_pc"])
        low = int(saved["selected_half_data"])
        require(low & 3 == 3, "saved_half_not_rvi")
        require(saved["outbound_target"] == pc + 2, "nonsequential_half_target")
        if pending["phase"] == "s0":
            require(read("s0_flush") == 0, "s0_flush")
            if read("s0_fire") != 1:
                return
            pending.update(phase="s1", s0_cycle=int(cycle))
            return
        if pending["phase"] == "s1":
            require(read("s1_valid") == 1 and read("s1_flush") == 0, "s1_invalid_or_flushed")
            require(read("s1_useUncacheFetch") == 0, "s1_uncache")
            require(read("s1_prevEndHalfRviInfo_valid") == 1, "half_not_retained")
            require(_decode_pruned_pc(read("s1_prevEndHalfRviInfo_bits_pc_addr")) == pc,
                    "saved_pc_changed")
            require(read("s1_prevEndHalfRviInfo_bits_data") == low, "saved_data_changed")
            lane = read("s1_prevIBufEnqPtrDup_dup_0_value") & 3
            require(_decode_pruned_pc(read(f"s1_alignedInstrPcVec_{lane}_addr")) == pc,
                    "s1_pc_mismatch")
            instruction = ((read(f"s1_baseInstrData_{lane}") & 0xFFFF) << 16) | low
            require(read(f"s1_alignedInstrVec_{lane}_data") == instruction, "s1_stitch_mismatch")
            require(read(f"s1_alignedInstrVec_{lane}_isRvc") == 0, "s1_width_mismatch")
            require(read("s1_fetchBlock_0_valid") == 1, "s1_source_invalid")
            require(_decode_pruned_pc(read("s1_fetchBlock_0_startVAddr_addr")) == pc + 2,
                    "s1_recovery_target_mismatch")
            predecode = read_predecode("s1", lane)
            branch_type = _decode_branch_type(instruction)
            # The emitted vector is the actual source of aligned valid,
            # not a default for an absent s1_alignedPdInfoVec_*_valid wire.
            require((read("_s1_alignedInstrValid_T") >> lane) & 1 == 1,
                    "s1_predecode_invalid")
            require(predecode["isRVC"] == 0
                    and predecode["brAttribute_branchType"] == branch_type,
                    "s1_predecode_mismatch")
            context = dict(lane=lane, instruction=instruction,
                           predecode=predecode,
                           ftq=[read(f"s1_fetchBlock_0_ftqIdx_{f}") for f in ("flag", "value")])
            require(pending.get("s1", context) == context, "s1_stall_payload_changed")
            pending["s1"] = context
            if read("s1_fire") == 1:
                pending.update(phase="s2", s1_cycle=int(cycle))
            return
        require(read("s2_valid_valid") == 1 and read("s2_flush") == 0, "s2_invalid_or_flushed")
        require(read("s2_useUncacheFetch") == 0, "s2_uncache")
        lane, instruction, ftq = (pending["s1"][k] for k in ("lane", "instruction", "ftq"))
        prefix = f"s2_alignedInstrVec_{lane}_"
        require(read(prefix + "valid") == 1 and read(prefix + "invalidTaken") == 0,
                "s2_incomplete_instruction")
        require(read(prefix + "blockSel") == 0 and read(prefix + "isCrossBlockInstr") == 0,
                "recovery_owner_mismatch")
        require(_decode_pruned_pc(read(f"s2_alignedInstrPcVec_{lane}_addr")) == pc,
                "s2_pc_mismatch")
        require(read(prefix + "data") == instruction and read(prefix + "isRvc") == 0,
                "s2_instruction_mismatch")
        require([read(f"s2_fetchBlock_0_ftqIdx_{f}") for f in ("flag", "value")] == ftq,
                "s2_ftq_mismatch")
        require(_decode_pruned_pc(read("s2_fetchBlock_0_startVAddr_addr")) == pc + 2,
                "s2_recovery_target_mismatch")
        require(read_predecode("s2", lane) == pending["s1"]["predecode"],
                "s2_registered_predecode_mismatch")
        branch_type = pending["s1"]["predecode"]["brAttribute_branchType"]
        ras = read(f"s2_alignedPdInfoVec_{lane}_brAttribute_rasAction")
        if branch_type in (0, 1):
            require(ras == 0, "s2_ras_mismatch")
        offset = _decode_cfi_offset(instruction, branch_type)
        jump_offset = read(f"s2_alignedJumpOffsetVec_{lane}_addr")
        if offset is not None:
            require(jump_offset == ((offset >> 1) & ((1 << _GUARDED_PC_ADDR_WIDTH) - 1)),
                    "s2_jump_offset_mismatch")
        # Ifu.scala's saved-half stitch explicitly assigns endOffset=0:
        # the upper half starts the recovery fetch block. This is not the
        # physical cacheline halfword index or the original redirect offset.
        end_offset = 0
        require(read(prefix + "endOffset") == end_offset, "s2_end_offset_mismatch")
        require(read("io_toIBuffer_valid") == 1, "output_invalid")
        for stem in ("s2_fixedInstrValid", "io_toIBuffer_bits_enqEnable", "io_toIBuffer_bits_valid"):
            require((read(stem) >> lane) & 1 == 1, "restored_instruction_masked")
        require(read(f"io_toIBuffer_bits_instrs_{lane}") == instruction, "output_bits_mismatch")
        require(read(f"io_toIBuffer_bits_foldpc_{lane}") == fold_pc(pc), "output_pc_mismatch")
        require(read(f"io_toIBuffer_bits_isRvc_{lane}") == 0, "output_width_mismatch")
        require(read(f"io_toIBuffer_bits_instrEndOffset_{lane}_offset") == end_offset,
                "output_offset_mismatch")
        require([read(f"io_toIBuffer_bits_ftqPtr_{lane}_{f}") for f in ("flag", "value")] == ftq,
                "output_owner_mismatch")
        if read("s2_fire") != 1:
            return
        require(read("io_toIBuffer_ready") == 1, "output_not_accepted")
        mark_owner_v3_checked(recorder, "BIN-940", cycle, {
            "event": "ifu_invalid_taken_half_restored_delivery", "redirect": saved,
            "redirect_cycle": pending["redirect_cycle"], "s0_cycle": pending["s0_cycle"],
            "s1_cycle": pending["s1_cycle"], "delivery_cycle": int(cycle),
            "pc": pc, "instruction": instruction, "lane": lane, "ftq": ftq,
            "predecode": dict(pending["s1"]["predecode"], ras_action=ras,
                              jump_offset_addr=jump_offset),
            "end_offset": end_offset, "signal_paths": dict(paths),
        }, producer="ifu_invalid_taken_half_delivery_sampler")
        recorder._ifu_invalid_taken_half_delivery = None
    except (KeyError, ValueError) as error:
        _record_preclip_witness_risk_once(recorder, cycle, "ifu_invalid_taken_half_delivery_rejected",
            reason=str(error), phase=pending["phase"], redirect_cycle=pending["redirect_cycle"],
            signal_paths=dict(paths))
        recorder._ifu_invalid_taken_half_delivery = None


def _check_second_owner_writeback(recorder, dut, cycle, pending, checked_redirect):
    """BIN-947 needs a real FTQ write, not merely a PredChecker output."""
    paths = dict(pending.get("source_signal_paths", {}))
    fields = (
        "wbValid", "io_toFtq_wbRedirect_valid", "io_toFtq_wbRedirect_bits_ftqIdx_flag",
        "io_toFtq_wbRedirect_bits_ftqIdx_value", "io_toFtq_wbRedirect_bits_pc",
        "io_toFtq_wbRedirect_bits_target", "io_toFtq_wbRedirect_bits_ftqOffset",
        "io_toFtq_wbRedirect_bits_isRVC", "io_toFtq_wbRedirect_bits_taken",
        "io_toFtq_wbRedirect_bits_attribute_branchType",
        "io_toFtq_wbRedirect_bits_attribute_rasAction",
        *(f"wbAlignFetchBlock_{b}_{field}" for b in range(2)
          for field in ("ftqIdx_flag", "ftqIdx_value", "startVAddr_addr")),
    )
    values = {}
    for field in fields:
        value, path = _read_ifu_internal_with_path(recorder, dut, field)
        values[field] = value
        if path is not None:
            paths[field] = path
    blocks = pending.get("source_blocks", [])
    missing = [k for k, v in values.items() if v is None]
    source_ok = (len(blocks) == 2 and all(None not in b.values() and b["valid"] == 1 for b in blocks)
                 and pending.get("source_active") is True)
    expected = {}
    if source_ok:
        selected = blocks[1]
        observed = checked_redirect["observed"]
        expected = {
            "wbValid": 1, "io_toFtq_wbRedirect_valid": 1,
            "io_toFtq_wbRedirect_bits_ftqIdx_flag": selected["ftqIdx_flag"],
            "io_toFtq_wbRedirect_bits_ftqIdx_value": selected["ftqIdx_value"],
            "io_toFtq_wbRedirect_bits_pc": _decode_pruned_pc(selected["startVAddr_addr"]),
            "io_toFtq_wbRedirect_bits_target": _decode_pruned_pc(checked_redirect["expected_target"]),
            "io_toFtq_wbRedirect_bits_ftqOffset": observed["end_offset"],
            "io_toFtq_wbRedirect_bits_isRVC": observed["is_rvc"],
            "io_toFtq_wbRedirect_bits_taken": observed["taken"],
            "io_toFtq_wbRedirect_bits_attribute_branchType": observed["branch_type"],
            "io_toFtq_wbRedirect_bits_attribute_rasAction": observed["ras_action"],
            **{f"wbAlignFetchBlock_{b}_{field}": value
               for b, block in enumerate(blocks) for field, value in block.items()
               if field != "valid"},
        }
    accepted = (source_ok and not missing and int(cycle) == pending["cycle"] + 1
                and (blocks[0]["ftqIdx_flag"], blocks[0]["ftqIdx_value"])
                != (blocks[1]["ftqIdx_flag"], blocks[1]["ftqIdx_value"])
                and all(value is not None and values[key] == value for key, value in expected.items()))
    evidence = dict(checked_redirect, request_cycle=pending["cycle"], writeback_cycle=int(cycle),
                    source_blocks=blocks, writeback=values, expected_writeback=expected,
                    missing_probes=missing, signal_paths=paths, checkpoint_passed=bool(accepted))
    if accepted:
        for owner_bin_id in ("BIN-944", "BIN-947"):
            mark_owner_v3_checked(recorder, owner_bin_id, cycle, evidence,
                                  producer="ifu_second_owner_writeback_sampler")
    else:
        _record_preclip_witness_risk_once(recorder, cycle, "ifu_second_owner_writeback_rejected", **evidence)


def _sample_predchecker_v3(recorder, dut, cycle: int) -> None:
    if not hasattr(recorder, "_ifu_predchecker_v3_target_kinds"):
        recorder._ifu_predchecker_v3_target_kinds = set()
    pending = getattr(recorder, "_ifu_predchecker_v3_pending", None)
    # The response is registered. Re-entering this cycle must not consume
    # the held S2 request just sampled as the source of the current WB.
    if pending is not None and int(pending["cycle"]) == int(cycle):
        return
    training_pending = getattr(recorder, "_ifu_not_cfi_training_pending", None)
    if training_pending is not None and int(cycle) > int(training_pending["cycle"]):
        resolve_valid = _read_ftq_first(recorder, dut, "ifuResolve_valid")
        resolve_ftq_idx = _read_ftq_first(
            recorder, dut, "ifuResolve_bits_ftqIdx_value"
        )
        if (
            resolve_valid == 1
            and resolve_ftq_idx is not None
            and int(resolve_ftq_idx) == int(training_pending["ftq_idx"])
        ):
            mark_owner_v3_checked(
                recorder,
                "BIN-934",
                cycle,
                {
                    "event": "not_cfi_taken_to_ftq_resolve",
                    "redirect_cycle": int(training_pending["cycle"]),
                    "can_train": int(training_pending["can_train"]),
                    "ifu_resolve_valid": int(resolve_valid),
                    "ifu_resolve_ftq_idx": int(resolve_ftq_idx),
                    "not_cfi_taken": True,
                },
                producer="ifu_predchecker_ftq_training_sampler",
            )
            training_pending = None
            recorder._ifu_not_cfi_training_pending = None
        elif int(cycle) - int(training_pending["cycle"]) > 2:
            recorder._ifu_not_cfi_training_pending = None
    redirect_valid = _read_predchecker(
        recorder, dut, "io_resp_stage2Out_checkerRedirect_valid"
    )
    registered_invalid_taken = _read_predchecker(recorder, dut, "invalidTakenNext")
    if redirect_valid == 1 and registered_invalid_taken == 1:
        recorder.mark(
            "ifu_predchecker_v3_fault",
            "invalid_taken",
            cycle,
            {
                "event": "ifu_predchecker_v3_registered_invalid_taken",
                "checker_redirect_valid": 1,
                "invalid_taken_next": 1,
            },
        )
    _sample_predchecker_wb_half_rvi_selection(recorder, dut, cycle)
    recovery_pending = getattr(
        recorder, "_ifu_predchecker_wb_half_rvi_recovery", None
    )
    if recovery_pending is not None and not recovery_pending["s0_fire_seen"]:
        s0_fire = _read_ifu_internal(recorder, dut, "s0_fire")
        if s0_fire == 1:
            recovery_pending["s0_fire_seen"] = True
            recovery_pending["s0_fire_cycle"] = int(cycle)
    _sample_predchecker_wb_half_rvi_recovery(recorder, dut, cycle)
    if (
        pending is not None
        and pending["fault"] is None
        and int(cycle) > int(pending["cycle"])
    ):
        pending_entries = pending.get("entries", [])
        canonical_no_fault = bool(pending_entries) and all(
            entry["pred_taken"] == 0 and entry["branch_type"] in {0, 1}
            for entry in pending_entries
        )
        if redirect_valid == 0 and canonical_no_fault:
            recorder.mark(
                "ifu_predchecker_v3_fault",
                "no_remask_fault",
                cycle,
                {
                    "event": "ifu_predchecker_v3_no_fault",
                    "request_cycle": int(pending["cycle"]),
                    "entries": pending["entries"],
                },
            )
        recorder._ifu_predchecker_v3_pending = None
        pending = None
    if pending is not None and redirect_valid == 1:
        target = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_target_addr"
        )
        taken = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_taken"
        )
        invalid_taken = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_invalidTaken"
        )
        is_rvc = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_isRVC"
        )
        block_sel = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_blockSel"
        )
        is_cross_block_instr = _read_predchecker(
            recorder,
            dut,
            "io_resp_stage2Out_checkerRedirect_bits_isCrossBlockInstr",
        )
        effective_owner = (
            None
            if block_sel is None or is_cross_block_instr is None
            else int(block_sel) | int(is_cross_block_instr)
        )
        branch_type = _read_predchecker(
            recorder,
            dut,
            "io_resp_stage2Out_checkerRedirect_bits_attribute_branchType",
        )
        ras_action = _read_predchecker(
            recorder,
            dut,
            "io_resp_stage2Out_checkerRedirect_bits_attribute_rasAction",
        )
        end_offset = _read_predchecker(
            recorder, dut, "io_resp_stage2Out_checkerRedirect_bits_endOffset"
        )
        observed = {
            "target": target,
            "taken": taken,
            "invalid_taken": invalid_taken,
            "is_rvc": is_rvc,
            "block_sel": block_sel,
            "is_cross_block_instr": is_cross_block_instr,
            "effective_owner": effective_owner,
            "branch_type": branch_type,
            "ras_action": ras_action,
            "end_offset": end_offset,
        }
        evidence = {
            "event": "ifu_predchecker_v3_redirect",
            "request_cycle": int(pending["cycle"]),
            "fault": pending["fault"],
            "slot": int(pending["slot"]),
            "expected": pending,
            "observed": observed,
        }
        expected_target = (
            int(pending["pc_addr"]) + int(pending["jump_offset_addr"])
            if pending["fault"] == "jal_not_taken"
            else int(pending["pc_addr"])
            + (1 if pending["is_rvc"] or pending["invalid_taken"] else 2)
        )
        target_matches = target == expected_target
        if target_matches:
            target_kind = (
                "direct_jump" if pending["fault"] == "jal_not_taken" else "sequential"
            )
            recorder._ifu_predchecker_v3_target_kinds.add(target_kind)
            if recorder._ifu_predchecker_v3_target_kinds == {"direct_jump", "sequential"}:
                recorder.mark(
                    "ifu_predchecker_v3_redirect",
                    "target_by_fault_kind",
                    cycle,
                    evidence,
                )
        expected_branch_type = 0 if pending["invalid_taken"] else pending["branch_type"]
        expected_ras_action = 0 if pending["invalid_taken"] else pending["ras_action"]
        metadata_matches = (
            invalid_taken == pending["invalid_taken"]
            and is_rvc == pending["is_rvc"]
            and block_sel == pending["block_sel"]
            and is_cross_block_instr == pending["is_cross_block_instr"]
            and effective_owner == pending["effective_owner"]
            and branch_type == expected_branch_type
            and ras_action == expected_ras_action
            and end_offset == pending["end_offset"]
        )
        if metadata_matches:
            recorder.mark(
                "ifu_predchecker_v3_redirect",
                "metadata_matches_earliest_fault",
                cycle,
                evidence,
            )
        if target_matches and metadata_matches:
            checked_redirect = {
                "fault": pending["fault"],
                "slot": int(pending["slot"]),
                "expected_target": int(expected_target),
                "observed": observed,
            }
            for owner_bin_id in ("BIN-941", "BIN-945"):
                mark_owner_v3_checked(
                    recorder,
                    owner_bin_id,
                    cycle,
                    checked_redirect,
                    producer="ifu_predchecker_v3_sampler",
                )
            if effective_owner == 0:
                mark_owner_v3_checked(
                    recorder,
                    "BIN-946",
                    cycle,
                    checked_redirect,
                    producer="ifu_predchecker_v3_sampler",
                )
            elif effective_owner == 1:
                _check_second_owner_writeback(recorder, dut, cycle, pending, checked_redirect)
        if (
            pending["fault"] == "not_cfi_taken"
            and target_matches
            and metadata_matches
        ):
            wb_redirect_valid = _read_ifu_internal(
                recorder, dut, "io_toFtq_wbRedirect_valid"
            )
            can_train = _read_ifu_internal(
                recorder, dut, "io_toFtq_wbRedirect_bits_canTrain"
            )
            ftq_idx = _read_ifu_internal(
                recorder, dut, "io_toFtq_wbRedirect_bits_ftqIdx_value"
            )
            if wb_redirect_valid == 1 and can_train == 1 and ftq_idx is not None:
                recorder._ifu_not_cfi_training_pending = {
                    "cycle": int(cycle),
                    "ftq_idx": int(ftq_idx),
                    "can_train": int(can_train),
                }
        recorder._ifu_predchecker_v3_pending = None
    elif pending is not None and int(cycle) - int(pending["cycle"]) > 2:
        recorder._ifu_predchecker_v3_pending = None

    req_valid = _read_predchecker_or_ifu(
        recorder, dut, "io_req_valid", "s2_valid_valid"
    )
    if req_valid != 1:
        return

    entries = []
    for slot in range(_IFU_OUTPUT_SLOT_COUNT):
        prefix = f"io_req_bits_instrVec_{slot}_"
        valid = _read_predchecker_or_ifu(
            recorder, dut, prefix + "valid", f"s2_alignedInstrVec_{slot}_valid"
        )
        invalid_taken = _read_predchecker_or_ifu(
            recorder,
            dut,
            prefix + "invalidTaken",
            f"s2_alignedInstrVec_{slot}_invalidTaken",
        )
        # IFU removes the incomplete tail RVI from instrValid but retains its
        # invalidTaken marker. PredChecker includes that marker in remaskFault
        # independently of instrValid; ordinary CFI faults remain valid-gated.
        if valid not in (0, 1) or (valid == 0 and invalid_taken != 1):
            continue
        pred_taken = _read_predchecker_or_ifu(
            recorder,
            dut,
            prefix + "isPredTaken",
            f"s2_alignedInstrVec_{slot}_isPredTaken",
        )
        is_rvc = _read_predchecker_or_ifu(
            recorder, dut, prefix + "isRvc", f"s2_alignedInstrVec_{slot}_isRvc"
        )
        block_sel = _read_predchecker_or_ifu(
            recorder, dut, prefix + "blockSel", f"s2_alignedInstrVec_{slot}_blockSel"
        )
        is_cross_block_instr = _read_predchecker_or_ifu(
            recorder,
            dut,
            prefix + "isCrossBlockInstr",
            f"s2_alignedInstrVec_{slot}_isCrossBlockInstr",
        )
        effective_owner = (
            None
            if block_sel is None or is_cross_block_instr is None
            else int(block_sel) | int(is_cross_block_instr)
        )
        end_offset = _read_predchecker_or_ifu(
            recorder, dut, prefix + "endOffset", f"s2_alignedInstrVec_{slot}_endOffset"
        )
        branch_type = _read_predchecker_or_ifu(
            recorder,
            dut,
            f"io_req_bits_pdInfoVec_{slot}_brAttribute_branchType",
            f"s2_alignedPdInfoVec_{slot}_brAttribute_branchType",
        )
        ras_action = _read_predchecker(
            recorder, dut, f"io_req_bits_pdInfoVec_{slot}_brAttribute_rasAction"
        )
        if ras_action is None:
            ras_action = _read_ifu_internal(
                recorder,
                dut,
                f"s2_alignedPdInfoVec_{slot}_brAttribute_rasAction",
            )
        pc_addr = _read_predchecker_or_ifu(
            recorder,
            dut,
            f"io_req_bits_instrPcVec_{slot}_addr",
            f"s2_alignedInstrPcVec_{slot}_addr",
        )
        jump_offset_addr = _read_predchecker_or_ifu(
            recorder,
            dut,
            f"io_req_bits_jumpOffsetVec_{slot}_addr",
            f"s2_alignedJumpOffsetVec_{slot}_addr",
        )
        fixed_valid = _read_predchecker(
            recorder, dut, f"io_resp_stage1Out_fixedInstrValid_{slot}"
        )
        if fixed_valid is None:
            fixed_mask = _read_ifu_internal(recorder, dut, "s2_fixedInstrValid")
            if fixed_mask is not None:
                fixed_valid = (int(fixed_mask) >> slot) & 1
        if None in {
            pred_taken,
            invalid_taken,
            is_rvc,
            block_sel,
            is_cross_block_instr,
            effective_owner,
            end_offset,
            branch_type,
            ras_action,
            pc_addr,
            jump_offset_addr,
            fixed_valid,
        }:
            continue
        fault = None
        if valid == 1 and int(branch_type) == 2 and int(pred_taken) == 0:
            fault = "jal_not_taken"
        elif valid == 1 and int(branch_type) == 3 and not (int(ras_action) & 1) and int(pred_taken) == 0:
            fault = "jalr_not_taken"
        elif valid == 1 and int(ras_action) & 1 and int(pred_taken) == 0:
            fault = "ret_not_taken"
        elif valid == 1 and int(branch_type) == 0 and int(pred_taken) == 1:
            fault = "not_cfi_taken"
        elif int(invalid_taken) == 1:
            fault = "invalid_taken"
        entries.append(
            {
                "slot": int(slot),
                "valid": int(valid),
                "fault": fault,
                "pred_taken": int(pred_taken),
                "invalid_taken": int(invalid_taken),
                "is_rvc": int(is_rvc),
                "block_sel": int(block_sel),
                "is_cross_block_instr": int(is_cross_block_instr),
                "effective_owner": int(effective_owner),
                "end_offset": int(end_offset),
                "branch_type": int(branch_type),
                "ras_action": int(ras_action),
                "pc_addr": int(pc_addr),
                "jump_offset_addr": int(jump_offset_addr),
                "fixed_valid": int(fixed_valid),
            }
        )

    faults = [entry for entry in entries if entry["fault"] is not None]
    _record_predchecker_taken_jalr_form_observation(recorder, cycle, entries, faults)
    if not faults:
        not_taken_no_ending_cfi = bool(entries) and all(
            entry["pred_taken"] == 0 and entry["branch_type"] in {0, 1}
            for entry in entries
        )
        if not_taken_no_ending_cfi:
            mark_owner_v3_checked(
                recorder,
                "BIN-930",
                cycle,
                {"entries": entries, "checker_faults": []},
                producer="ifu_predchecker_v3_sampler",
            )

        taken_entries = [entry for entry in entries if entry["pred_taken"] == 1]
        if any(entry["branch_type"] == 1 for entry in taken_entries):
            mark_owner_v3_checked(
                recorder,
                "BIN-931",
                cycle,
                {"entries": entries, "matched_type": "branch"},
                producer="ifu_predchecker_v3_sampler",
            )

        correct_cfi_kinds = getattr(recorder, "_ifu_owner_correct_cfi_kinds", set())
        correct_jalr_forms = getattr(recorder, "_ifu_owner_correct_jalr_forms", set())
        for entry in taken_entries:
            if entry["branch_type"] == 2:
                correct_cfi_kinds.add("jal")
            elif (form := _taken_jalr_form(entry)) is not None:
                correct_cfi_kinds.add(form[0])
                correct_jalr_forms.add(form)
        recorder._ifu_owner_correct_cfi_kinds = correct_cfi_kinds
        recorder._ifu_owner_correct_jalr_forms = correct_jalr_forms
        _record_predchecker_jalr_form_candidate(
            recorder,
            cycle,
            correct_jalr_forms,
            entries,
        )
        if {"jal", "jalr", "ret"}.issubset(correct_cfi_kinds):
            mark_owner_v3_checked(
                recorder,
                "BIN-932",
                cycle,
                {"observed_correct_cfi_kinds": sorted(correct_cfi_kinds)},
                producer="ifu_predchecker_v3_sampler",
            )
        if {kind for kind, _width in correct_jalr_forms} == {"jalr", "call", "ret"}:
            mark_owner_v3_checked(
                recorder,
                "BIN-973",
                cycle,
                {
                    "observed_correct_jalr_forms": sorted(
                        [kind, width] for kind, width in correct_jalr_forms
                    )
                },
                producer="ifu_predchecker_v3_sampler",
            )

        taken_offsets = getattr(recorder, "_ifu_owner_taken_cfi_offsets", set())
        taken_offsets.update(
            int(entry["end_offset"])
            for entry in taken_entries
            if 0 <= int(entry["end_offset"]) < 16
        )
        recorder._ifu_owner_taken_cfi_offsets = taken_offsets
        if taken_offsets == set(range(16)):
            mark_owner_v3_checked(
                recorder,
                "BIN-974",
                cycle,
                {"observed_taken_cfi_offsets": sorted(taken_offsets)},
                producer="ifu_predchecker_v3_sampler",
            )

        boundary_widths = getattr(recorder, "_ifu_owner_taken_cfi_widths", {})
        for entry in taken_entries:
            kind = {1: "branch", 2: "jal", 3: "jalr"}.get(entry["branch_type"])
            if kind is not None:
                boundary_widths.setdefault(kind, set()).add(int(entry["is_rvc"]))
        recorder._ifu_owner_taken_cfi_widths = boundary_widths
        for kind, bin_id in (("branch", "BIN-971"), ("jal", "BIN-972")):
            observed_widths = boundary_widths.get(kind, set())
            if observed_widths:
                mark_owner_v3_checked(
                    recorder,
                    bin_id,
                    cycle,
                    {
                        "cfi_kind": kind,
                        "observed_is_rvc": sorted(observed_widths),
                        "mapping_note": (
                            "the leaf covers a correct taken CFI at either legal "
                            "instruction width; width accumulation remains in evidence"
                        ),
                    },
                    producer="ifu_predchecker_v3_sampler",
                )

        recorder._ifu_predchecker_v3_pending = {
            "fault": None,
            "cycle": int(cycle),
            "entries": entries,
        }
        return

    first = faults[0]
    fault_evidence = {
        "event": "ifu_predchecker_v3_fault",
        "faults": faults,
        "entries": entries,
    }
    canonical_fault = first["fault"]
    if canonical_fault == "not_cfi_taken":
        canonical_fault = (
            canonical_fault
            if first["is_rvc"] == 0 and first["end_offset"] <= 14
            else None
        )
    if canonical_fault is not None:
        recorder.mark(
            "ifu_predchecker_v3_fault",
            canonical_fault,
            cycle,
            fault_evidence,
        )

    # BIN-934 is reserved for the complete notCfiTaken -> canTrain -> FTQ
    # resolve chain, sampled above.  Seeing the checker fault alone is not a
    # valid FTQ resolve observation.
    if (
        first["fault"] == "invalid_taken"
        and first["branch_type"] == 1
        and first["end_offset"] == 15
    ):
        for owner_bin_id in ("BIN-917", "BIN-935", "BIN-988", "BIN-991", "BIN-992"):
            mark_owner_v3_checked(
                recorder,
                owner_bin_id,
                cycle,
                fault_evidence,
                producer="ifu_predchecker_v3_sampler",
            )
        # A same-cycle half-valid bit does not prove invalidTaken recovery.
        # BIN-940 is emitted only by the causal restored-delivery sampler.

    fault_kinds = getattr(recorder, "_ifu_owner_fault_kinds", set())
    for entry in faults:
        if entry["fault"] == "jal_not_taken":
            fault_kinds.add("call" if entry["ras_action"] & 2 else "jal")
        elif entry["fault"] == "jalr_not_taken":
            fault_kinds.add("jalr")
        elif entry["fault"] == "ret_not_taken":
            fault_kinds.add("ret")
    recorder._ifu_owner_fault_kinds = fault_kinds
    if {"jal", "jalr", "call", "ret"}.issubset(fault_kinds):
        mark_owner_v3_checked(
            recorder,
            "BIN-936",
            cycle,
            {"observed_fault_kinds": sorted(fault_kinds)},
            producer="ifu_predchecker_v3_sampler",
        )

    first_is_cross_block_rvi = (
        first["is_rvc"] == 0
        and first["block_sel"] == 0
        and first["is_cross_block_instr"] == 1
        and first["effective_owner"] == 1
    )
    if first["fault"] == "jal_not_taken" and first["is_rvc"] == 1:
        mark_owner_v3_checked(recorder, "BIN-975", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "jal_not_taken" and first_is_cross_block_rvi:
        mark_owner_v3_checked(recorder, "BIN-976", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "jalr_not_taken" and first["is_rvc"] == 1:
        mark_owner_v3_checked(recorder, "BIN-980", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "jalr_not_taken" and first_is_cross_block_rvi:
        mark_owner_v3_checked(recorder, "BIN-982", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "not_cfi_taken" and first_is_cross_block_rvi:
        mark_owner_v3_checked(recorder, "BIN-985", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "not_cfi_taken" and first["is_rvc"] == 1:
        mark_owner_v3_checked(recorder, "BIN-986", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    younger_faults = [entry for entry in faults if entry["slot"] > first["slot"]]
    younger_taken_cfi = [
        entry
        for entry in entries
        if entry["slot"] > first["slot"]
        and entry["valid"] == 1
        and entry["pred_taken"] == 1
        and entry["branch_type"] in {1, 2, 3}
    ]
    if first["fault"] == "jal_not_taken" and younger_taken_cfi:
        mark_owner_v3_checked(
            recorder,
            "BIN-977",
            cycle,
            fault_evidence,
            producer="ifu_predchecker_v3_sampler",
        )
        if any(
            entry["is_rvc"] == 0
            and entry["block_sel"] == 0
            and entry["is_cross_block_instr"] == 1
            and entry["effective_owner"] == 1
            and entry["end_offset"] == 0
            # GuardedPc.addr is expressed in halfwords.  A 32-bit
            # instruction starting in halfword 15 is the only legal
            # position-15 instruction that ends in the following block.
            and (entry["pc_addr"] & 0xF) == 15
            for entry in younger_taken_cfi
        ):
            mark_owner_v3_checked(
                recorder,
                "BIN-978",
                cycle,
                fault_evidence,
                producer="ifu_predchecker_v3_sampler",
            )
    if first["fault"] == "jalr_not_taken" and any(
        entry["fault"] in {"jal_not_taken", "jalr_not_taken"}
        for entry in younger_faults
    ):
        mark_owner_v3_checked(
            recorder,
            "BIN-981",
            cycle,
            fault_evidence,
            producer="ifu_predchecker_v3_sampler",
        )
    if first["fault"] == "jalr_not_taken" and younger_taken_cfi:
        mark_owner_v3_checked(
            recorder,
            "BIN-983",
            cycle,
            fault_evidence,
            producer="ifu_predchecker_v3_sampler",
        )
    if first["fault"] == "jal_not_taken" and any(entry["fault"] == "invalid_taken" for entry in younger_faults):
        mark_owner_v3_checked(recorder, "BIN-989", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] == "jalr_not_taken" and any(entry["fault"] == "invalid_taken" for entry in younger_faults):
        mark_owner_v3_checked(recorder, "BIN-990", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    if first["fault"] in {"jal_not_taken", "jalr_not_taken"} and any(
        entry["fault"] == "not_cfi_taken" for entry in younger_faults
    ):
        mark_owner_v3_checked(recorder, "BIN-993", cycle, fault_evidence, producer="ifu_predchecker_v3_sampler")
    younger = [entry for entry in entries if entry["valid"] == 1 and entry["slot"] > first["slot"]]
    older = [entry for entry in entries if entry["valid"] == 1 and entry["slot"] < first["slot"]]
    fixed_range_checked = (
        bool(older)
        and bool(younger)
        and first["fixed_valid"] == 1
        and all(entry["fixed_valid"] == 1 for entry in older)
        and all(entry["fixed_valid"] == 0 for entry in younger)
    )
    if fixed_range_checked:
        recorder.mark(
            "ifu_predchecker_v3_range",
            "fault_inclusive_younger_masked",
            cycle,
            {"event": "ifu_predchecker_v3_fixed_range", "faults": faults, "entries": entries},
        )
        mark_owner_v3_checked(
            recorder,
            "BIN-961",
            cycle,
            {
                "event": "ifu_predchecker_v3_fixed_range",
                "faults": faults,
                "entries": entries,
                "older_fixed_valid": True,
                "younger_fixed_valid": False,
            },
            producer="ifu_predchecker_v3_sampler",
        )
        for owner_bin_id in ("BIN-938", "BIN-939"):
            mark_owner_v3_checked(
                recorder,
                owner_bin_id,
                cycle,
                fault_evidence,
                producer="ifu_predchecker_v3_sampler",
            )
    if len(faults) >= 2 and first["slot"] == min(entry["slot"] for entry in faults):
        recorder.mark(
            "ifu_predchecker_v3_range",
            "earliest_fault_selected",
            cycle,
            {"event": "ifu_predchecker_v3_multi_fault", "faults": faults},
        )
        for owner_bin_id in ("BIN-937", "BIN-994"):
            mark_owner_v3_checked(
                recorder,
                owner_bin_id,
                cycle,
                fault_evidence,
                producer="ifu_predchecker_v3_sampler",
            )
    pending = {**first, "cycle": int(cycle)}
    if first["effective_owner"] == 1:
        source_paths, blocks = {}, []
        for block in range(2):
            values = {}
            for field in ("valid", "ftqIdx_flag", "ftqIdx_value", "startVAddr_addr"):
                stem = f"s2_fetchBlock_{block}_{field}"
                values[field], path = _read_ifu_internal_with_path(recorder, dut, stem)
                if path is not None:
                    source_paths[stem] = path
            blocks.append(values)
        active = {}
        for stem in ("s2_valid_valid", "s2_flush", "s2_useUncacheFetch"):
            active[stem], path = _read_ifu_internal_with_path(recorder, dut, stem)
            if path is not None:
                source_paths[stem] = path
        pending.update(source_blocks=blocks, source_signal_paths=source_paths,
                       source_active=active == {"s2_valid_valid": 1, "s2_flush": 0, "s2_useUncacheFetch": 0})
    recorder._ifu_predchecker_v3_pending = pending


def _sample_uncache_half_isolation(recorder, dut, cycle: int) -> None:
    """BIN-922: a saved uncache half is killed before unrelated cacheable S1.

    Natural NC-to-cacheable cross-page completion legitimately consumes the
    saved half. This producer covers backend cancellation instead, retaining
    the old PC/data through the second-page transaction and the flush. The
    directed checker separately checks recovery delivery and late response drain.
    """
    if getattr(recorder, "_ifu_uncache_half_isolation_sample_cycle", None) == int(cycle):
        return
    recorder._ifu_uncache_half_isolation_sample_cycle = int(cycle)
    pending = getattr(recorder, "_ifu_uncache_half_isolation", None)
    paths = {} if pending is None else pending["signal_paths"]

    def read(stem):
        value, path = _read_ifu_internal_with_path(recorder, dut, stem)
        paths[stem] = path
        if value is None:
            raise KeyError(stem)
        return int(value)

    def reject(reason, **details):
        _record_preclip_witness_risk_once(
            recorder, cycle, "ifu_uncache_half_isolation_rejected",
            reason=reason, signal_paths=dict(paths), **details,
        )
        recorder._ifu_uncache_half_isolation = None

    try:
        redirect, redirect_path = _read_ifu_internal_with_path(
            recorder, dut, "uncacheRedirect_valid"
        )
        paths["uncacheRedirect_valid"] = redirect_path
        # FakeDut/model tests and older generated packages may not expose any
        # of this optional producer's signals. Stay silent in that case;
        # once the anchor exists, every missing/mismatched field is visible as
        # a fail-closed risk observation.
        if pending is None and redirect is None:
            return
        if redirect is None:
            reject("missing_probe", missing="uncacheRedirect_valid")
            return
        if pending is None and redirect != 1:
            return
        backend = read("io_fromFtq_redirect_valid")
        wb = read("wbRedirect_valid")
        if pending is None:
            if backend or wb or read("uncacheNeedResend") != 1:
                return
            if read("s2_valid_valid") != 1 or read("s2_useUncacheFetch") != 1:
                return
            pc = read("uncachePc_addr")
            # This semantic response port drives uncacheRedirect.halfRviInfo
            # directly in current generated Ifu.sv (the bundle is optimized).
            data = read("uncacheUnit.io_resp_bits_uncacheData") & 0xFFFF
            if (pc << 1) & 0xFFF != 0xFFE or data & 3 != 3:
                return
            recorder._ifu_uncache_half_isolation = dict(
                phase="saved", source_cycle=int(cycle), half_pc_addr=pc,
                half_data=data, signal_paths=paths,
            )
            return
        if int(cycle) - pending["source_cycle"] > 512:
            reject("timeout", phase=pending["phase"])
            return
        if wb or redirect:
            reject("intervening_redirect")
            return
        phase = pending["phase"]
        if phase == "saved":
            if backend or read("s0_prevEndIsHalfRvi") != 1 or (
                read("s1_prevEndHalfRviInfo_bits_pc_addr") != pending["half_pc_addr"]
                or read("s1_prevEndHalfRviInfo_bits_data") != pending["half_data"]
            ):
                reject("saved_payload_mismatch")
                return
            pending.update(phase="backend", saved_cycle=int(cycle))
        elif phase == "backend" and backend:
            expected = {
                "s2_valid_valid": 1, "s2_useUncacheFetch": 1,
                "s2_prevEndIsHalfRviInfo_valid": 1,
                "s2_prevEndIsHalfRviInfo_bits_pc_addr": pending["half_pc_addr"],
                "s2_prevEndIsHalfRviInfo_bits_data": pending["half_data"],
                "s2_fetchBlock_0_startVAddr_addr": pending["half_pc_addr"] + 1,
                "s0_flush": 1, "s1_flush": 1, "s2_flush": 1,
                "io_toIBuffer_valid": 0,
            }
            observed = {stem: read(stem) for stem in expected}
            if observed != expected:
                reject("cancelled_transaction_mismatch", observed=observed)
                return
            pending.update(phase="clear", redirect_cycle=int(cycle),
                           cancelled_transaction=observed,
                           cancelled_ftq=[read("s2_fetchBlock_0_ftqIdx_flag"),
                                          read("s2_fetchBlock_0_ftqIdx_value")])
        elif phase != "backend" and backend:
            reject("second_backend_redirect")
        elif phase == "clear":
            expected = (
                "s0_prevEndIsHalfRvi", "s1_prevEndHalfRviInfo_bits_pc_addr",
                "s1_prevEndHalfRviInfo_bits_data", "s1_valid", "s2_valid_valid",
                "io_toIBuffer_valid",
            )
            if any(read(stem) != 0 for stem in expected):
                reject("state_not_isolated")
                return
            pending["phase"] = "s0"
        elif phase == "s0" and read("s0_fire"):
            if read("s0_prevEndIsHalfRvi") != 0:
                reject("stale_s0_half")
                return
            pending.update(phase="s1", s0_cycle=int(cycle))
        elif phase == "s1":
            if (read("s1_valid") != 1 or read("s1_flush") != 0
                    or read("s1_useUncacheFetch") != 0
                    or read("s1_prevEndHalfRviInfo_valid") != 0):
                reject("recovery_not_clean_cacheable")
                return
            if read("s1_fire") != 1:
                return
            lane = read("s1_prevIBufEnqPtrDup_dup_0_value") & 3
            start = read("s1_fetchBlock_0_startVAddr_addr")
            pc = read(f"s1_alignedInstrPcVec_{lane}_addr")
            if pc != start or pc in (pending["half_pc_addr"], pending["half_pc_addr"] + 1):
                reject("recovery_pc_mismatch")
                return
            mark_owner_v3_checked(
                recorder, "BIN-922", cycle,
                {**pending, "event": "ifu_uncache_half_isolated_by_backend",
                 "recovery_cycle": int(cycle), "recovery_pc": pc << 1,
                 "recovery_instruction": read(f"s1_alignedInstrVec_{lane}_data"),
                 "recovery_ftq": [read("s1_fetchBlock_0_ftqIdx_flag"),
                                  read("s1_fetchBlock_0_ftqIdx_value")],
                 "recovery_half_valid": 0, "signal_paths": dict(paths)},
                producer="ifu_uncache_half_isolation_sampler",
            )
            recorder._ifu_uncache_half_isolation = None
    except KeyError as exc:
        reject("missing_probe", missing=str(exc.args[0]))


def _sample_instr_compact_coverage(recorder, env, cycle: int) -> None:
    dut = getattr(env, "dut", None)
    if dut is None:
        return

    _sample_reset_release_state(recorder, dut, cycle)
    _sample_invalid_taken_exception_cross(recorder, dut, cycle)
    _sample_instr_boundary_tail(recorder, dut, cycle)
    _sample_pred_taken_index_mapping(recorder, dut, cycle)
    _sample_predchecker_v3(recorder, dut, cycle)
    _sample_frontend_trigger(recorder, dut, cycle)
    _sample_ftq_training_mask(recorder, dut, cycle)
    _sample_exception_metadata(recorder, dut, cycle)
    _sample_uncache_half_isolation(recorder, dut, cycle)

    wb_redirect = _read_ifu_internal(recorder, dut, "wbRedirect_valid")
    uncache_redirect = _read_ifu_internal(recorder, dut, "uncacheRedirect_valid")
    pointer_redirect = wb_redirect == 1 or uncache_redirect == 1
    if pointer_redirect:
        recorder._ifu_ibuffer_alignment_pending = None

    _sample_writeback(recorder, dut, cycle, pointer_redirect)
    _sample_redirect_lifecycle(recorder, dut, cycle)

    ready = _read_ifu_internal(recorder, dut, "io_toIBuffer_ready")
    valid = _read_ifu_internal(recorder, dut, "io_toIBuffer_valid")
    enq_enable = _read_ifu_internal(recorder, dut, "io_toIBuffer_bits_enqEnable")
    valid_mask = _read_ifu_internal(recorder, dut, "io_toIBuffer_bits_valid")
    if None in {ready, valid, enq_enable, valid_mask}:
        return
    _sample_ibuffer_backpressure(
        recorder,
        dut,
        cycle,
        int(ready),
        int(valid),
        int(enq_enable),
        int(valid_mask),
        pointer_redirect,
    )
    if int(ready) != 1 or int(valid) != 1:
        return

    slots = _active_ifu_output_slots(int(enq_enable), int(valid_mask))
    if not slots:
        return

    exception_type = _read_ifu_internal(recorder, dut, "io_toIBuffer_bits_exceptionType_value")
    output_req_is_uncache = _read_ifu_request_is_uncache(recorder, dut, "s2")
    records: list[dict[str, Any]] = []
    for slot in slots:
        folded_pc = _read_ifu_output_slot(recorder, dut, "foldpc", slot)
        expected_pc = _decode_pruned_pc(
            _read_ifu_internal(recorder, dut, f"s2_alignedInstrPcVec_{slot}_addr")
        )
        foldpc_matches = (
            folded_pc is not None
            and expected_pc is not None
            and int(folded_pc) == fold_pc(int(expected_pc))
        )
        instr = _read_ifu_output_slot(recorder, dut, "instrs", slot)
        is_rvc = _read_ifu_output_slot(recorder, dut, "isRvc", slot)
        end_offset = _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_offset")
        pred_taken = _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_predTaken")
        is_last_in_ftq_entry = _read_ifu_output_slot(recorder, dut, "isLastInFtqEntry", slot)
        fixed_taken = _read_ifu_output_slot(recorder, dut, "instrEndOffset", slot, "_fixedTaken")
        exception_mask = _read_exception_mask_bit(recorder, dut, slot)
        ftq_flag = _read_ifu_output_slot(recorder, dut, "ftqPtr", slot, "_flag")
        ftq_value = _read_ifu_output_slot(recorder, dut, "ftqPtr", slot, "_value")
        records.append(
            {
                "slot": int(slot),
                "pc": expected_pc if foldpc_matches else None,
                "expected_pc": expected_pc,
                "foldpc": folded_pc,
                "foldpc_matches_pc": bool(foldpc_matches),
                "instr": instr,
                "is_rvc": is_rvc,
                "end_offset": end_offset,
                "pred_taken": pred_taken,
                "fixed_taken": fixed_taken,
                "is_last_in_ftq_entry": is_last_in_ftq_entry,
                "last_in_ftq_source": getattr(recorder, "_ifu_last_in_ftq_projections", {}).get(slot),
                "exception_mask": exception_mask,
                "ftq_ptr": None if ftq_flag is None or ftq_value is None else (int(ftq_flag), int(ftq_value)),
            }
        )

    evidence = {
        "event": "ifu_to_ibuffer_fire",
        "slots": records,
        "enq_enable": int(enq_enable),
        "valid_mask": int(valid_mask),
        "exception_type": exception_type,
    }

    _sample_owner_address_boundary(
        recorder,
        dut,
        cycle,
        records,
        exception_type=exception_type,
        output_req_is_uncache=output_req_is_uncache,
    )

    if (
        output_req_is_uncache == 0
        and exception_type is not None
        and int(exception_type) != 0
    ):
        exception_records = [record for record in records if record["exception_mask"] == 1]
        if exception_records:
            first_exception = exception_records[0]
            exception_evidence = {
                **evidence,
                "first_exception_slot": int(first_exception["slot"]),
                "first_exception_pc": first_exception["pc"],
                "first_exception_is_rvc": first_exception["is_rvc"],
            }
            if first_exception["pc"] is not None and first_exception["is_rvc"] in {0, 1}:
                for owner_bin_id in ("BIN-942", "BIN-970"):
                    mark_owner_v3_checked(
                        recorder,
                        owner_bin_id,
                        cycle,
                        exception_evidence,
                        producer="ifu_compact_exception_sampler",
                    )
                if int(exception_type) in {1, 2, 3}:
                    mark_owner_v3_checked(
                        recorder,
                        "BIN-905",
                        cycle,
                        {
                            **exception_evidence,
                            "exception_class": "itlb_or_pmp",
                            "exception_type": int(exception_type),
                        },
                        producer="ifu_compact_exception_sampler",
                    )
            no_normal_delivery_after_exception = all(
                int(record["slot"]) <= int(first_exception["slot"])
                or record["exception_mask"] == 1
                for record in records
            )
            first_exception_block = _read_ifu_internal(
                recorder,
                dut,
                f"s2_alignedInstrVec_{int(first_exception['slot'])}_blockSel",
            )
            first_exception_cross_block = _read_ifu_internal(
                recorder,
                dut,
                f"s2_alignedInstrVec_{int(first_exception['slot'])}_isCrossBlockInstr",
            )
            first_exception_owner = (
                None
                if first_exception_block is None or first_exception_cross_block is None
                else int(first_exception_block) | int(first_exception_cross_block)
            )
            second_fetch_valid = _read_ifu_internal(
                recorder, dut, "s2_fetchBlock_1_valid"
            )
            if (
                int(exception_type) in _FETCH_EXCEPTION_VALUES
                and no_normal_delivery_after_exception
            ):
                for owner_bin_id in ("BIN-910", "BIN-929", "BIN-962"):
                    mark_owner_v3_checked(
                        recorder,
                        owner_bin_id,
                        cycle,
                        exception_evidence,
                        producer="ifu_compact_exception_sampler",
                    )
    source_tags: list[tuple[int, int]] = []
    for record in records:
        if record["ftq_ptr"] is not None and record["ftq_ptr"] not in source_tags:
            source_tags.append(record["ftq_ptr"])
    fetch0_valid = _read_ifu_internal(recorder, dut, "s2_fetchBlock_0_valid")
    fetch1_valid = _read_ifu_internal(recorder, dut, "s2_fetchBlock_1_valid")
    recorder._ifu_wb_pending.append(
        {
            "cycle": int(cycle),
            "count": len(slots),
            "source_valids": (fetch0_valid, fetch1_valid),
            "source_tags": tuple(source_tags),
        }
    )

    prev_ibuf_enq_ptr = _read_ifu_internal(recorder, dut, "s2_prevIBufEnqPtr_value")
    align_shift_num = _read_ifu_internal(recorder, dut, "s2_alignShiftNum")
    instr_count = _read_ifu_internal(recorder, dut, "s2_instrCount")
    s2_fire = _read_ifu_internal(recorder, dut, "s2_fire")
    s2_req_is_uncache = _read_ifu_request_is_uncache(recorder, dut, "s2")
    if (
        s2_fire == 1
        and s2_req_is_uncache == 0
        and fetch0_valid == 1
        and fetch1_valid == 1
        and int(exception_type or 0) == 0
    ):
        recorder.mark("ifu_cacheable_main_path", "dual_clean_delivery", cycle, evidence)
    if (
        None not in {prev_ibuf_enq_ptr, align_shift_num, instr_count, s2_fire}
        and int(s2_fire) == 1
    ):
        alignment_evidence = {
            **evidence,
            "event": "ifu_s2_ibuffer_alignment",
            "prev_ibuf_enq_ptr": int(prev_ibuf_enq_ptr),
            "align_shift_num": int(align_shift_num),
            "instr_count": int(instr_count),
        }
        first_slot = int(slots[0])
        if int(prev_ibuf_enq_ptr) == 0 and int(align_shift_num) == 0 and first_slot == 0:
            recorder.mark(
                "ifu_ibuffer_alignment",
                "zero_pointer_slot_zero",
                cycle,
                alignment_evidence,
            )
        if (
            int(prev_ibuf_enq_ptr) != 0
            and int(align_shift_num) != 0
            and int(align_shift_num) == (int(prev_ibuf_enq_ptr) & 0x3)
            and first_slot == int(align_shift_num)
        ):
            recorder.mark(
                "ifu_ibuffer_alignment",
                "nonzero_shift_matches_slot",
                cycle,
                alignment_evidence,
            )
        max_window_slots = list(
            range(int(align_shift_num), int(align_shift_num) + _FETCH_BLOCK_INST_COUNT)
        )
        if (
            int(instr_count) == _FETCH_BLOCK_INST_COUNT
            and int(align_shift_num) == 3
            and slots == max_window_slots
            and max_window_slots[-1] < _IFU_OUTPUT_SLOT_COUNT
        ):
            recorder.mark(
                "ifu_ibuffer_alignment",
                "max_window_shift_bounded",
                cycle,
                alignment_evidence,
            )

        pending = getattr(recorder, "_ifu_ibuffer_alignment_pending", None)
        if s2_req_is_uncache == 0 and not pointer_redirect:
            if pending is not None:
                expected_ptr = (
                    int(pending["prev_ibuf_enq_ptr"]) + int(pending["instr_count"])
                ) % _IBUFFER_ENTRY_COUNT
                update_evidence = {
                    **alignment_evidence,
                    "event": "ifu_s2_ibuffer_pointer_update",
                    "previous_cycle": int(pending["cycle"]),
                    "previous_prev_ibuf_enq_ptr": int(pending["prev_ibuf_enq_ptr"]),
                    "previous_instr_count": int(pending["instr_count"]),
                    "expected_prev_ibuf_enq_ptr": int(expected_ptr),
                }
                if int(prev_ibuf_enq_ptr) == expected_ptr:
                    recorder.mark(
                        "ifu_ibuffer_alignment",
                        "pointer_advance_matches_count",
                        cycle,
                        update_evidence,
                    )
                else:
                    recorder.risk_observations.append(
                        {**update_evidence, "event": "ifu_s2_ibuffer_pointer_update_mismatch"}
                    )
            recorder._ifu_ibuffer_alignment_pending = {
                "cycle": int(cycle),
                "prev_ibuf_enq_ptr": int(prev_ibuf_enq_ptr),
                "instr_count": int(instr_count),
            }
        else:
            recorder._ifu_ibuffer_alignment_pending = None

        prev_end_is_half_rvi = _read_ifu_internal(
            recorder, dut, "s2_prevEndIsHalfRviInfo_valid"
        )
        prev_end_half_pc = _decode_pruned_pc(
            _read_ifu_internal(
                recorder, dut, "s2_prevEndIsHalfRviInfo_bits_pc_addr"
            )
        )
        prev_end_half_data = _read_ifu_internal(
            recorder, dut, "s2_prevEndIsHalfRviInfo_bits_data"
        )
        fetch_block_start_pc = _decode_pruned_pc(
            _read_ifu_internal(recorder, dut, "s2_fetchBlock_0_startVAddr_addr")
        )
        first_record = records[0]
        if (
            s2_req_is_uncache == 0
            and prev_end_is_half_rvi == 1
            and first_record["is_rvc"] == 0
            and int(first_record["slot"]) == int(align_shift_num)
        ):
            half_evidence = {
                **alignment_evidence,
                "event": "ifu_s2_cross_block_rvi_completion",
                "previous_half_pc": prev_end_half_pc,
                "previous_half_data": prev_end_half_data,
                "fetch_block_start_pc": fetch_block_start_pc,
                "first_record": first_record,
            }
            recorder.mark(
                "ifu_instr_boundary_half",
                "head_half_completion",
                cycle,
                half_evidence,
            )
            pc_matches = first_record["pc"] == prev_end_half_pc
            if pc_matches:
                recorder.mark(
                    "ifu_instr_boundary_half",
                    "stitched_pc_uses_half_pc",
                    cycle,
                    half_evidence,
                )
            data_matches = False
            raw = None
            if None not in {first_record["pc"], first_record["instr"], prev_end_half_data}:
                raw = _read_raw_instruction(env, int(first_record["pc"]), False)
                data_matches = (
                    raw is not None
                    and (int(raw) & 0xFFFF) == int(prev_end_half_data)
                    and (int(first_record["instr"]) & 0xFFFFFFFF) == int(raw)
                )
                if data_matches:
                    recorder.mark(
                        "ifu_instr_boundary_half",
                        "stitched_data_matches",
                        cycle,
                        {**half_evidence, "raw": int(raw)},
                    )
            complete_evidence = {
                **half_evidence,
                "raw": raw,
                "pc_matches": bool(pc_matches),
                "data_matches": bool(data_matches),
            }
            starts_on_high_half = (
                fetch_block_start_pc is not None
                and prev_end_half_pc is not None
                and int(fetch_block_start_pc) == int(prev_end_half_pc) + 2
            )
            if starts_on_high_half and pc_matches and data_matches:
                recorder.mark(
                    "ifu_instr_boundary_source",
                    "saved_half_selected",
                    cycle,
                    complete_evidence,
                )
                recorder.mark(
                    "ifu_instr_boundary_v3",
                    "next_block_completion",
                    cycle,
                    complete_evidence,
                )
            if pc_matches and data_matches:
                recorder.mark(
                    "ifu_instr_boundary_half",
                    "saved_half_forwarded",
                    cycle,
                    complete_evidence,
                )
            if first_record["end_offset"] == 0:
                recorder.mark(
                    "ifu_instr_boundary_alignment",
                    "stitched_at_align_head",
                    cycle,
                    complete_evidence,
                )
            no_halfword_duplicate = all(
                record["pc"] is None
                or first_record["pc"] is None
                or int(record["pc"]) != int(first_record["pc"]) + 2
                for record in records[1:]
            )
            if pc_matches and data_matches and no_halfword_duplicate:
                recorder.mark(
                    "ifu_instr_boundary_expansion",
                    "stitched_single_rvi",
                    cycle,
                    complete_evidence,
                )
            if (
                starts_on_high_half
                and pc_matches
                and data_matches
                and _records_follow_instruction_boundaries(records)
            ):
                recorder.mark(
                    "ifu_instr_boundary_v3",
                    "continuation_after_stitch",
                    cycle,
                    complete_evidence,
                )

    internal_records: list[dict[str, Any]] = []
    for record in records:
        slot = int(record["slot"])
        aligned_valid = _read_ifu_internal(recorder, dut, f"s2_alignedInstrVec_{slot}_valid")
        aligned_pc = _decode_pruned_pc(
            _read_ifu_internal(recorder, dut, f"s2_alignedInstrPcVec_{slot}_addr")
        )
        aligned_is_rvc = _read_ifu_internal(recorder, dut, f"s2_alignedInstrVec_{slot}_isRvc")
        block_sel = _read_ifu_internal(recorder, dut, f"s2_alignedInstrVec_{slot}_blockSel")
        is_cross_block_instr = _read_ifu_internal(
            recorder, dut, f"s2_alignedInstrVec_{slot}_isCrossBlockInstr"
        )
        effective_owner = (
            None
            if block_sel is None or is_cross_block_instr is None
            else int(block_sel) | int(is_cross_block_instr)
        )
        aligned_end_offset = _read_ifu_internal(
            recorder, dut, f"s2_alignedInstrVec_{slot}_endOffset"
        )
        expanded = _read_ifu_internal(recorder, dut, f"s2_expandedInstrDataVec_{slot}")
        branch_type = _read_ifu_internal(
            recorder, dut, f"s2_alignedPdInfoVec_{slot}_brAttribute_branchType"
        )
        ras_action = _read_ifu_internal(
            recorder, dut, f"s2_alignedPdInfoVec_{slot}_brAttribute_rasAction"
        )
        internal_records.append(
            {
                **record,
                "aligned_valid": aligned_valid,
                "aligned_pc": aligned_pc,
                "aligned_is_rvc": aligned_is_rvc,
                "block_sel": block_sel,
                "is_cross_block_instr": is_cross_block_instr,
                "effective_owner": effective_owner,
                "aligned_end_offset": aligned_end_offset,
                "expanded": expanded,
                "branch_type": branch_type,
                "ras_action": ras_action,
            }
        )

    coherent = [
        item
        for item in internal_records
        if item["aligned_valid"] == 1
        and item["aligned_pc"] == item["pc"]
        and item["foldpc_matches_pc"]
        and item["aligned_is_rvc"] == item["is_rvc"]
        and item["aligned_end_offset"] == item["end_offset"]
        and item["expanded"] == item["instr"]
    ]
    if len(coherent) == len(internal_records):
        recorder.mark(
            "ifu_aligned_slot",
            "pc_data_valid_coherent",
            cycle,
            {**evidence, "internal": internal_records},
        )

    first_source = [
        item
        for item in coherent
        if item["block_sel"] == 0
        and item["is_cross_block_instr"] == 0
        and item["effective_owner"] == 0
    ]
    second_source = [item for item in coherent if item["effective_owner"] == 1]
    if first_source:
        recorder.mark(
            "ifu_data_slice",
            "first_block_coherent",
            cycle,
            {**evidence, "internal": first_source},
        )

    fetch_tags = []
    for block in range(2):
        flag = _read_ifu_internal(recorder, dut, f"s2_fetchBlock_{block}_ftqIdx_flag")
        value = _read_ifu_internal(recorder, dut, f"s2_fetchBlock_{block}_ftqIdx_value")
        fetch_tags.append(None if flag is None or value is None else (int(flag), int(value)))
    if second_source and fetch_tags[1] is not None and all(
        item["ftq_ptr"] == fetch_tags[1] for item in second_source
    ):
        recorder.mark(
            "ifu_data_slice",
            "second_block_source_coherent",
            cycle,
            {**evidence, "internal": second_source},
        )

    for before, after in zip(internal_records, internal_records[1:]):
        if before["block_sel"] != 0 or after["block_sel"] != 1:
            continue
        if None in {
            before["pc"],
            before["is_rvc"],
            before["is_cross_block_instr"],
            before["effective_owner"],
            after["pc"],
            after["effective_owner"],
        }:
            continue
        contiguous = int(after["pc"]) == int(before["pc"]) + (2 if before["is_rvc"] else 4)
        second_owner_coherent = (
            fetch_tags[1] is not None
            and before["ftq_ptr"] == fetch_tags[1]
            and after["ftq_ptr"] == fetch_tags[1]
            and before["effective_owner"] == 1
            and after["effective_owner"] == 1
        )
        if (
            contiguous
            and before["is_rvc"] == 0
            and before["is_cross_block_instr"] == 1
            and second_owner_coherent
        ):
            recorder.mark("ifu_data_slice", "rvi_crosses_fetch_blocks", cycle, evidence)
        if (
            contiguous
            and before["is_rvc"] == 1
            and before["is_cross_block_instr"] == 0
            and before["effective_owner"] == 0
            and after["effective_owner"] == 1
        ):
            recorder.mark("ifu_data_slice", "rvc_keeps_second_halfword", cycle, evidence)

    preclip_second_slots = []
    preclip_second_paths = {}
    preclip_probe_missing = []
    for slot in range(_IFU_OUTPUT_SLOT_COUNT):
        valid_stem = f"s2_alignedInstrVec_{slot}_valid"
        block_sel_stem = f"s2_alignedInstrVec_{slot}_blockSel"
        aligned_valid, valid_path = _read_ifu_internal_with_path(
            recorder, dut, valid_stem
        )
        if aligned_valid != 1:
            continue
        block_sel, block_sel_path = _read_ifu_internal_with_path(
            recorder, dut, block_sel_stem
        )
        if block_sel is None:
            preclip_probe_missing.append(block_sel_stem)
            continue
        if block_sel == 1:
            preclip_second_slots.append(slot)
            preclip_second_paths[str(slot)] = {
                "valid": valid_path,
                "block_sel": block_sel_path,
            }
    active_second_slots = [
        item["slot"] for item in internal_records if item["effective_owner"] == 1
    ]
    second_block_suppression_candidate = (
        fetch0_valid == 1
        and fetch1_valid == 1
        and s2_fire == 1
        and s2_req_is_uncache == 0
        and first_source
        and len(first_source) == len(internal_records)
        and not active_second_slots
        and all(not (int(enq_enable) & (1 << slot)) for slot in preclip_second_slots)
    )
    if second_block_suppression_candidate and preclip_probe_missing:
        _record_preclip_witness_risk_once(
            recorder,
            cycle,
            "ifu_second_block_preclip_probe_unobservable",
            missing=preclip_probe_missing,
            fetch_block_1_valid=int(fetch1_valid),
        )
    elif second_block_suppression_candidate and not preclip_second_slots:
        _record_preclip_witness_risk_once(
            recorder,
            cycle,
            "ifu_second_block_preclip_witness_absent",
            fetch_block_1_valid=int(fetch1_valid),
            delivered_first_block_slots=[item["slot"] for item in first_source],
        )
    elif second_block_suppression_candidate:
        mark_owner_v3_checked(
            recorder,
            "BIN-912",
            cycle,
            {
                **evidence,
                "event": "ifu_instr_range_first_block_only",
                "fetch_block_1_valid": int(fetch1_valid),
                "preclip_second_block_slots": preclip_second_slots,
                "preclip_signal_paths": preclip_second_paths,
                "delivered_first_block_slots": [item["slot"] for item in first_source],
                "delivered_second_block_slots": active_second_slots,
                "first_block_only_after_range_clip": True,
            },
            producer="ifu_instr_range_sampler",
        )
        mark_owner_v3_checked(
            recorder,
            "BIN-874",
            cycle,
            {
                **evidence,
                "event": "ifu_second_block_range_suppressed",
                "fetch_block_1_valid": int(fetch1_valid),
                "preclip_second_block_slots": preclip_second_slots,
                "preclip_signal_paths": preclip_second_paths,
                "valid_mask": int(valid_mask),
                "enq_enable": int(enq_enable),
                "range_source": "predchecker_fixed_instr_valid",
                "mapping_note": "block-one aligned slots exist before clipping and no block-one owner is delivered",
            },
            producer="ifu_instr_range_sampler",
        )
        recorder.mark(
            "ifu_data_slice",
            "second_block_suppressed",
            cycle,
            {
                **evidence,
                "fetch_block_1_valid": int(fetch1_valid),
                "preclip_second_block_slots": preclip_second_slots,
                "preclip_signal_paths": preclip_second_paths,
                "delivered_first_block_slots": [item["slot"] for item in first_source],
                "delivered_second_slots": active_second_slots,
                "range_clip_checkpoint": "preclip_block_one_to_fired_block_zero",
            },
        )
    if (
        align_shift_num is not None
        and instr_count is not None
        and slots == list(range(int(align_shift_num), int(align_shift_num) + len(slots)))
        and len(slots) == min(int(instr_count), _IFU_OUTPUT_SLOT_COUNT - int(align_shift_num))
    ):
        recorder.mark("ifu_instr_compact_rank", "rank_matches_output_slot", cycle, evidence)

    predecode_coherent = []
    for item in coherent:
        if item["instr"] is None or item["branch_type"] is None:
            continue
        expected_type = _decode_branch_type(int(item["instr"]))
        if int(item["branch_type"]) != expected_type:
            continue
        predecode_coherent.append(item)
        seen_types = getattr(recorder, "_ifu_predecode_seen_types", set())
        seen_types.add(expected_type)
        recorder._ifu_predecode_seen_types = seen_types
        if expected_type == 0:
            recorder.mark("ifu_predecode", "non_cfi_correct", cycle, {**evidence, "slot": item})

        ras_seen = getattr(recorder, "_ifu_predecode_ras_seen", set())
        ras_action = item["ras_action"]
        if (
            expected_type in {2, 3}
            and ras_action is not None
            and int(ras_action) & 2
        ):
            ras_seen.add("call")
        if (
            expected_type == 3
            and ras_action is not None
            and int(ras_action) & 1
        ):
            ras_seen.add("return")
        recorder._ifu_predecode_ras_seen = ras_seen

        expected_offset = _decode_cfi_offset(int(item["instr"]), expected_type)
        if expected_offset is not None:
            offset_stem = f"s2_alignedJumpOffsetVec_{int(item['slot'])}_addr"
            observed_offset, offset_path = _read_ifu_internal_with_path(
                recorder,
                dut,
                offset_stem,
            )
            if observed_offset is None:
                _record_cfi_offset_risk_once(
                    recorder,
                    cycle,
                    "ifu_predecode_cfi_offset_probe_missing",
                    slot=int(item["slot"]),
                    required_paths=[
                        prefix + offset_stem for prefix in _IFU_INTERNAL_PREFIXES
                    ],
                )
                continue

            sign_bit = 1 << (_GUARDED_PC_ADDR_WIDTH - 1)
            observed_halfwords = (int(observed_offset) ^ sign_bit) - sign_bit
            observed_byte_offset = int(observed_halfwords) << 1
            offset_evidence = {
                **evidence,
                "slot": item,
                "decoded_byte_offset": int(expected_offset),
                "observed_pruned_addr": int(observed_offset),
                "observed_byte_offset": int(observed_byte_offset),
                "signal_path": str(offset_path),
                "signal_stage": "ifu_s2_registered_predecode",
            }
            if observed_byte_offset == int(expected_offset):
                recorder.mark(
                    "ifu_predecode",
                    "cfi_offset_correct",
                    cycle,
                    offset_evidence,
                )
            else:
                _record_cfi_offset_risk_once(
                    recorder,
                    cycle,
                    "ifu_predecode_cfi_offset_mismatch",
                    slot=int(item["slot"]),
                    decoded_byte_offset=int(expected_offset),
                    observed_pruned_addr=int(observed_offset),
                    observed_byte_offset=int(observed_byte_offset),
                    signal_path=str(offset_path),
                )

    if len(predecode_coherent) == len(internal_records):
        recorder.mark(
            "ifu_predecode",
            "slot_mapping_coherent",
            cycle,
            {**evidence, "internal": internal_records},
        )
    if {1, 2, 3}.issubset(getattr(recorder, "_ifu_predecode_seen_types", set())):
        recorder.mark("ifu_predecode", "branch_jal_jalr_correct", cycle, evidence)
    if {"call", "return"}.issubset(getattr(recorder, "_ifu_predecode_ras_seen", set())):
        recorder.mark("ifu_predecode", "call_return_correct", cycle, evidence)
    if {0, 1, 2, 3}.issubset(getattr(recorder, "_ifu_predecode_seen_types", set())):
        recorder.mark("ifu_ibuffer_output", "predecode_matches_encoding", cycle, evidence)

    raw_records = []
    for record in records:
        if None in {record["pc"], record["instr"], record["is_rvc"]}:
            continue
        raw = _read_raw_instruction(env, int(record["pc"]), bool(record["is_rvc"]))
        if raw is not None:
            raw_records.append({"slot": record["slot"], "raw": raw})
    if raw_records:
        recorder.mark(
            "ifu_ibuffer_output",
            "instr_pc_isrvc_observed",
            cycle,
            {**evidence, "raw_records": raw_records},
        )
        recorder.mark(
            "ifu_cacheable_compact",
            "raw_start_slots_observed",
            cycle,
            {**evidence, "raw_records": raw_records},
        )

    if all(record["ftq_ptr"] is not None and record["end_offset"] is not None for record in records):
        recorder.mark("ifu_ibuffer_output", "ftq_offset_observed", cycle, evidence)

    if int(valid_mask) & ~int(enq_enable):
        recorder.mark("ifu_ibuffer_output", "fixed_range_clipped", cycle, evidence)
        mark_owner_v3_checked(
            recorder,
            "BIN-912",
            cycle,
            {
                **evidence,
                "event": "ifu_instr_range_fixed_mask",
                "fetch_block_1_valid": fetch1_valid,
                "valid_mask": int(valid_mask),
                "enq_enable": int(enq_enable),
                "younger_slots_masked": True,
                "range_source": "predchecker_fixed_instr_valid",
            },
            producer="ifu_instr_range_sampler",
        )
    if any(record["is_last_in_ftq_entry"] == 1 for record in records):
        recorder.mark("ifu_ibuffer_output", "last_in_ftq_entry", cycle, evidence)

    if all(
        None not in {record["pred_taken"], record["fixed_taken"], record["end_offset"]}
        for record in records
    ) and any(record["pred_taken"] == 1 or record["fixed_taken"] == 1 for record in records):
        recorder.mark("ifu_ibuffer_output", "taken_end_metadata", cycle, evidence)
    if _is_contiguous(slots):
        recorder.mark("ifu_instr_compact", "contiguous_slots", cycle, evidence)
        recorder.mark(
            "ifu_cacheable_compact", "contiguous_slots_observed", cycle, evidence
        )

    typed_records = [
        record
        for record in records
        if record["pc"] is not None and record["is_rvc"] in {0, 1}
    ]
    if len(typed_records) >= 2:
        all_rvi = all(record["is_rvc"] == 0 for record in typed_records) and all(
            int(after["pc"]) - int(before["pc"]) == 4
            for before, after in zip(typed_records, typed_records[1:])
        )
        all_rvc = all(record["is_rvc"] == 1 for record in typed_records) and all(
            int(after["pc"]) - int(before["pc"]) == 2
            for before, after in zip(typed_records, typed_records[1:])
        )
        mixed = {record["is_rvc"] for record in typed_records} == {0, 1} and all(
            int(after["pc"]) - int(before["pc"])
            == (2 if before["is_rvc"] == 1 else 4)
            for before, after in zip(typed_records, typed_records[1:])
        )
        if all_rvi:
            recorder.mark("ifu_cacheable_boundary", "all_rvi_4b", cycle, evidence)
        if all_rvc:
            recorder.mark("ifu_cacheable_boundary", "all_rvc_2b", cycle, evidence)
        if mixed:
            recorder.mark("ifu_cacheable_boundary", "mixed_rvc_rvi", cycle, evidence)

    rvi_high_half_rvc_like = False
    for record in typed_records:
        if record["is_rvc"] != 0:
            continue
        raw = _read_raw_instruction(env, int(record["pc"]), False)
        if raw is not None and ((int(raw) >> 16) & 0x3) != 0x3:
            rvi_high_half_rvc_like = True
            recorder.mark(
                "ifu_cacheable_boundary",
                "rvi_high_half_rvc_like",
                cycle,
                {**evidence, "slot": record["slot"], "raw": int(raw)},
            )
            break

    if rvi_high_half_rvc_like and len(predecode_coherent) == len(internal_records):
        mark_owner_v3_checked(
            recorder,
            "BIN-911",
            cycle,
            {
                **evidence,
                "event": "ifu_maybe_rvc_map_high_half_guard",
                "rvi_high_half_rvc_like": True,
                "predecode_slot_mapping_coherent": True,
                "internal": internal_records,
            },
            producer="ifu_maybe_rvc_map_sampler",
        )

    if any(record["is_rvc"] == 0 for record in records):
        recorder.mark("ifu_instr_compact", "rvi_single_slot", cycle, evidence)

    for before, after in zip(records, records[1:]):
        if (
            before["is_rvc"] == 1
            and after["is_rvc"] == 1
            and before["pc"] is not None
            and after["pc"] is not None
            and int(after["pc"]) - int(before["pc"]) == 2
        ):
            recorder.mark("ifu_instr_compact", "rvc_multi_slot", cycle, evidence)
            break

    has_rvc_end = False
    has_rvi_end = False
    for before, after in zip(records, records[1:]):
        if any(value is None for value in (before["pc"], after["pc"], before["end_offset"], after["end_offset"])):
            continue
        pc_step = int(after["pc"]) - int(before["pc"])
        end_step = int(after["end_offset"]) - int(before["end_offset"])
        has_rvc_end |= before["is_rvc"] == 1 and pc_step == 2 and end_step == 1
        has_rvi_end |= before["is_rvc"] == 0 and pc_step == 4 and end_step == 2
    if has_rvc_end and has_rvi_end:
        recorder.mark("ifu_instr_end_offset", "rvc_rvi_end_offset", cycle, evidence)
        recorder.mark(
            "ifu_cacheable_compact", "mixed_end_offset_observed", cycle, evidence
        )

    read_expected_tags = getattr(recorder, "_expected_ibuffer_tags_at_cycle", None)
    if read_expected_tags is None:
        expected = getattr(recorder, "_two_fetch_expected_cfvec", None)
        expected_tags = tuple(expected.get("tags") or ()) if isinstance(expected, dict) else ()
    else:
        expected_tags = read_expected_tags(cycle)
    source_tags: list[tuple[int, int]] = []
    for record in records:
        tag = record["ftq_ptr"]
        if tag is not None and tag not in source_tags:
            source_tags.append(tag)
    if len(expected_tags) == 2 and tuple(source_tags[:2]) == expected_tags:
        recorder.mark("ifu_instr_compact_source", "two_fetch_select_block", cycle, evidence)
        recorder.mark(
            "ifu_cacheable_compact", "two_fetch_source_observed", cycle, evidence
        )

    for record in records:
        pc = record["pc"]
        instr = record["instr"]
        is_rvc = record["is_rvc"]
        if pc is None or instr is None or is_rvc is None:
            continue
        raw = _read_raw_instruction(env, int(pc), bool(is_rvc))
        if raw is None:
            continue
        if int(is_rvc) == 0:
            recorder.mark(
                "ifu_cacheable_expander",
                "rvi_input_seen",
                cycle,
                {**evidence, "slot": record["slot"], "raw": raw},
            )
            if int(instr) & 0xFFFFFFFF == int(raw):
                recorder.mark(
                    "ifu_rvc_expander",
                    "rvi_passthrough",
                    cycle,
                    {**evidence, "slot": record["slot"], "raw": raw},
                )
            continue

        try:
            expanded = int(expand_rvc(int(raw))) & 0xFFFFFFFF
        except ValueError:
            mask_hit = record["exception_mask"] == 1
            if int(exception_type or 0) == 4 and mask_hit:
                recorder.mark(
                    "ifu_rvc_exception",
                    "illegal_rvc",
                    cycle,
                    {**evidence, "slot": record["slot"], "raw": raw},
                )
                mark_owner_v3_checked(
                    recorder,
                    "BIN-963",
                    cycle,
                    {
                        **evidence,
                        "event": "ifu_illegal_rvc_exception",
                        "slot": record["slot"],
                        "raw": int(raw),
                        "exception_type": int(exception_type),
                        "exception_mask": int(record["exception_mask"]),
                    },
                    producer="ifu_rvc_exception_sampler",
                )
            elif int(exception_type or 0) in _FETCH_EXCEPTION_VALUES and mask_hit:
                recorder.mark(
                    "ifu_rvc_exception",
                    "fetch_exception_over_illegal_rvc",
                    cycle,
                    {**evidence, "slot": record["slot"], "raw": raw},
                )
                # This priority observation proves only the delivered slot.
                # BIN-907 additionally requires a pre-truncation S1 window and
                # same-transaction S2/IBuffer proof, which is checked by the
                # cacheable-pipeline sampler.
                priority_evidence = {
                    **evidence,
                    "event": "ifu_fetch_exception_over_illegal_rvc",
                    "slot": record["slot"],
                    "raw": int(raw),
                    "exception_type": int(exception_type),
                    "exception_mask": int(record["exception_mask"]),
                    "second_fetch_block_valid": int(
                        _read_ifu_internal(
                            recorder,
                            env.dut,
                            "s2_fetchBlock_1_valid",
                        )
                        or 0
                    ),
                    "exception_slot_preserved": True,
                    "younger_normal_slots_suppressed": True,
                    "output_context_preserved": True,
                }
                if priority_evidence["second_fetch_block_valid"] == 1:
                    for bin_id in (
                        "BIN-910",
                        "BIN-929",
                        "BIN-942",
                        "BIN-962",
                        "BIN-970",
                    ):
                        mark_owner_v3_checked(
                            recorder,
                            bin_id,
                            cycle,
                            priority_evidence,
                            producer="ifu_rvc_exception_sampler",
                        )
            continue
        recorder.mark(
            "ifu_cacheable_expander",
            "legal_rvc_input_seen",
            cycle,
            {**evidence, "slot": record["slot"], "raw": raw},
        )
        if int(instr) & 0xFFFFFFFF == expanded:
            recorder.mark(
                "ifu_rvc_expander",
                "legal_rvc_expanded",
                cycle,
                {**evidence, "slot": record["slot"], "raw": raw, "expanded": expanded},
            )


COMPACT_COVERPOINTS = {
    "ifu_aligned_slot": "coherence",
    "ifu_cacheable_boundary": "sequence_shape",
    "ifu_cacheable_compact": "output_shape",
    "ifu_cacheable_expander": "input_type",
    "ifu_cacheable_main_path": "delivery",
    "ifu_data_slice": "source_selection",
    "ifu_ibuffer_alignment": "pointer_alignment",
    "ifu_ibuffer_backpressure": "hold_sequence",
    "ifu_ibuffer_output": "field_observation",
    "ifu_invalid_taken_exception": "stimulus_cross",
    "ifu_instr_boundary_alignment": "output_slot",
    "ifu_instr_boundary_expansion": "width_preservation",
    "ifu_instr_boundary_half": "cross_block_state",
    "ifu_instr_boundary_source": "high_half_entry",
    "ifu_instr_boundary_v3": "cross_block_delivery",
    "ifu_instr_compact": "instruction_layout",
    "ifu_instr_compact_rank": "rank_mapping",
    "ifu_instr_compact_source": "two_fetch_source",
    "ifu_instr_end_offset": "end_offset",
    "ifu_predecode": "decode_coherence",
    "ifu_predchecker_v3_fault": "fault_type",
    "ifu_predchecker_v3_range": "first_fault_range",
    "ifu_predchecker_v3_redirect": "registered_redirect",
    "ifu_rvc_expander": "expansion_mode",
    "ifu_rvc_exception": "exception_mode",
    "ifu_writeback": "ftq_update",
}

COMPACT_SAMPLER_BIN_KEYS = frozenset(
    {
        ("ifu_cacheable_boundary", "all_rvi_4b"),
        ("ifu_cacheable_boundary", "all_rvc_2b"),
        ("ifu_cacheable_boundary", "mixed_rvc_rvi"),
        ("ifu_cacheable_boundary", "rvi_high_half_rvc_like"),
        ("ifu_cacheable_compact", "raw_start_slots_observed"),
        ("ifu_cacheable_compact", "two_fetch_source_observed"),
        ("ifu_cacheable_compact", "mixed_end_offset_observed"),
        ("ifu_cacheable_compact", "contiguous_slots_observed"),
        ("ifu_cacheable_expander", "legal_rvc_input_seen"),
        ("ifu_cacheable_expander", "rvi_input_seen"),
        ("ifu_cacheable_main_path", "dual_clean_delivery"),
        ("ifu_data_slice", "first_block_coherent"),
        ("ifu_data_slice", "second_block_source_coherent"),
        ("ifu_data_slice", "rvi_crosses_fetch_blocks"),
        ("ifu_data_slice", "rvc_keeps_second_halfword"),
        ("ifu_data_slice", "second_block_suppressed"),
        ("ifu_instr_compact_rank", "rank_matches_output_slot"),
        ("ifu_aligned_slot", "pc_data_valid_coherent"),
        ("ifu_predecode", "non_cfi_correct"),
        ("ifu_predecode", "branch_jal_jalr_correct"),
        ("ifu_predecode", "call_return_correct"),
        ("ifu_predecode", "cfi_offset_correct"),
        ("ifu_predecode", "slot_mapping_coherent"),
        ("ifu_predchecker_v3_fault", "no_remask_fault"),
        ("ifu_predchecker_v3_fault", "jal_not_taken"),
        ("ifu_predchecker_v3_fault", "jalr_not_taken"),
        ("ifu_predchecker_v3_fault", "ret_not_taken"),
        ("ifu_predchecker_v3_fault", "not_cfi_taken"),
        ("ifu_predchecker_v3_fault", "invalid_taken"),
        ("ifu_predchecker_v3_range", "earliest_fault_selected"),
        ("ifu_predchecker_v3_range", "fault_inclusive_younger_masked"),
        ("ifu_predchecker_v3_redirect", "target_by_fault_kind"),
        ("ifu_predchecker_v3_redirect", "metadata_matches_earliest_fault"),
        ("ifu_ibuffer_output", "predecode_matches_encoding"),
        ("ifu_ibuffer_backpressure", "payload_stable"),
        ("ifu_ibuffer_backpressure", "held_payload_delivered"),
        ("ifu_ibuffer_backpressure", "upstream_stalled"),
        ("ifu_writeback", "ordinary_no_redirect"),
        ("ifu_writeback", "dual_fetch_sources_match"),
        ("ifu_writeback", "instr_count_matches_enq"),
        ("ifu_ibuffer_alignment", "zero_pointer_slot_zero"),
        ("ifu_ibuffer_alignment", "nonzero_shift_matches_slot"),
        ("ifu_ibuffer_alignment", "max_window_shift_bounded"),
        ("ifu_ibuffer_alignment", "pointer_advance_matches_count"),
        ("ifu_ibuffer_output", "instr_pc_isrvc_observed"),
        ("ifu_ibuffer_output", "ftq_offset_observed"),
        ("ifu_ibuffer_output", "fixed_range_clipped"),
        ("ifu_ibuffer_output", "last_in_ftq_entry"),
        ("ifu_ibuffer_output", "taken_end_metadata"),
        ("ifu_invalid_taken_exception", "observed"),
        ("ifu_instr_boundary_alignment", "stitched_at_align_head"),
        ("ifu_instr_boundary_expansion", "stitched_single_rvi"),
        ("ifu_instr_boundary_half", "tail_half_detected"),
        ("ifu_instr_boundary_half", "head_half_completion"),
        ("ifu_instr_boundary_half", "saved_half_forwarded"),
        ("ifu_instr_boundary_half", "stitched_data_matches"),
        ("ifu_instr_boundary_half", "stitched_pc_uses_half_pc"),
        ("ifu_instr_boundary_source", "saved_half_selected"),
        ("ifu_instr_boundary_v3", "tail_half_state"),
        ("ifu_instr_boundary_v3", "next_block_completion"),
        ("ifu_instr_boundary_v3", "continuation_after_stitch"),
        ("ifu_instr_compact", "contiguous_slots"),
        ("ifu_instr_compact", "rvi_single_slot"),
        ("ifu_instr_compact", "rvc_multi_slot"),
        ("ifu_instr_compact_source", "two_fetch_select_block"),
        ("ifu_instr_end_offset", "rvc_rvi_end_offset"),
        ("ifu_rvc_expander", "legal_rvc_expanded"),
        ("ifu_rvc_expander", "rvi_passthrough"),
        ("ifu_rvc_exception", "illegal_rvc"),
        ("ifu_rvc_exception", "fetch_exception_over_illegal_rvc"),
    }
)


def sample_compact_coverage(recorder, env, cycle: int) -> None:
    _sample_instr_compact_coverage(recorder, env, cycle)


__all__ = ["COMPACT_COVERPOINTS", "COMPACT_SAMPLER_BIN_KEYS", "sample_compact_coverage"]

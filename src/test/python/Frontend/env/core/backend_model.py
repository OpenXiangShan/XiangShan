from __future__ import annotations
import logging
import random
from collections import deque
from dataclasses import replace
from itertools import islice
from typing import Callable, Deque, Dict, Optional

from ..agents.backend_agent import BackendAgent
from ..checkers.vtype_checker import VTypeChecker
from ..bundles import (
    BackendCfVecBundle,
    BackendFromFtqBundle,
    BackendStatusBundle,
    BackendToFtqBundle,
    BackendToIBufBundle,
    BackendWfiBundle,
    bind_bundle_optional,
)
from ..support.pc_utils import fold_pc, pc_from_ftq_start
from ..model.backend_runtime import (
    BackendCycleActions,
    BackendObservationSnapshot,
    CfVecCycleSnapshot,
    CfVecSlotSnapshot,
)
from ..model.backend_state import (
    ActiveWrongPathEpisode,
    BackendEvent,
    BackendState,
    FtqEntry,
    GOLDEN_MATCH_STATE_MATCHED,
    GOLDEN_MATCH_STATE_MISMATCHED,
    GOLDEN_MATCH_STATE_UNKNOWN,
    PATH_STATE_CORRECT,
    PATH_STATE_UNKNOWN,
    PATH_STATE_WRONG,
    QueueInstr,
    ResolveEntry,
    ROB_COMMIT_STATE_PENDING,
    ROB_COMMIT_STATE_COMMITTED,
    RESOLVE_STATE_EMITTED,
    RESOLVE_STATE_NOT_NEEDED,
    RESOLVE_STATE_PENDING,
    RESOLVE_STATE_SKIPPED,
)
from ..model.ftq_scoreboard import FtqScoreboard
from ..model.golden_trace import GoldenTrace, TraceEntry
from .transactions import BackendRedirectClass, FenceITransaction, FtqIdxAheadTxn

_MIN_BACKEND_DELAY = 3
_GOLDEN_TRACE_RESOLVE_MIN_DELAY = 3
_GOLDEN_TRACE_RESOLVE_MAX_DELAY = 5
_FETCH_FAULT_BITS = ((1, "backend_iaf"), (12, "backend_ipf"), (20, "backend_igpf"))
_FETCH_FAULT_MASK = sum(1 << bit for bit, _ in _FETCH_FAULT_BITS)

# BackendModel owns backend-side semantic planning for FTQ, golden-trace,
# resolve, redirect, and commit behavior.


class BackendModel:
    def __init__(
        self,
        ftq_size: int = 64,
        ibuf_watchdog_threshold: int = 32,
        safe_pc: int = 0x80000000,
        instruction_commit_width: int = 8,
        resolve_min_delay: int = 3,
        resolve_max_delay: int = 8,
        redirect_min_delay: int = 5,
        redirect_max_delay: int = 8,
        commit_min_delay: int = 3,
        commit_max_delay: int = 10,
        auto_redirect_on_golden_mispredict: bool = True,
        backend_mode: str = "auto_python",
        random_seed: Optional[int] = None,
    ) -> None:
        self.logger = logging.getLogger("env.backend_model")
        self.dut = None
        self.to_ftq_if = None
        self.cfvec_if = None
        self.from_ftq_if = None
        self.to_ibuf_if = None
        self.status_if = None
        self.wfi_if = None
        self.fencei_signal = None
        self.env = None
        self.monitor = None
        self.branch_checker = None
        self.event_sink: Optional[Callable[[Dict], None]] = None

        self.ftq_size = int(ftq_size)
        self.ibuf_watchdog_threshold = int(ibuf_watchdog_threshold)
        self.safe_pc = int(safe_pc)
        self.instruction_commit_width = int(instruction_commit_width)
        if not 1 <= self.instruction_commit_width <= 8:
            raise ValueError("instruction_commit_width must be within [1, 8]")
        self.can_accept = 1
        self.wfi_req = 0

        self.resolve_min_delay = int(resolve_min_delay)
        self.resolve_max_delay = int(resolve_max_delay)
        self._default_resolve_min_delay = int(resolve_min_delay)
        self._default_resolve_max_delay = int(resolve_max_delay)
        self.redirect_min_delay = int(redirect_min_delay)
        self.redirect_max_delay = int(redirect_max_delay)
        if self.redirect_max_delay < self.redirect_min_delay:
            raise ValueError("redirect_max_delay must be >= redirect_min_delay")
        self.commit_min_delay = int(commit_min_delay)
        self.commit_max_delay = int(commit_max_delay)
        if self.commit_max_delay < self.commit_min_delay:
            raise ValueError("commit_max_delay must be >= commit_min_delay")
        self._rng = random.Random(int(random_seed)) if random_seed is not None else random

        self.current_cycle = 0
        self._previous_epoch_commit_count = 0
        self.hardware_reset_count = 0
        self._hardware_reset_active = False
        self.last_events: Deque[dict] = deque(maxlen=64)
        self.golden_trace: Optional[GoldenTrace] = None
        self.vtype_checker: Optional[VTypeChecker] = None
        self._explicit_injection_enabled = True
        self._explicit_injection_block_reason = ""
        self._fence_i_records: Dict[str, dict] = {}
        self._next_fence_i_id = 0
        self.backend_mode = "auto_python"
        self.set_backend_mode(backend_mode)
        self._initialize_epoch_state()

    def _initialize_epoch_state(self) -> None:
        """Invalidate hardware-associated state, not run configuration/history."""
        self.commit_count = 0
        self.ftq_entries: Deque[FtqEntry] = deque()
        self._pending_resolves: Deque[ResolveEntry] = deque()
        self._current_ftq_entry: Optional[FtqEntry] = None
        self._current_ftq_seen_packets: set[tuple[int, int, int, int, int]] = set()
        self._current_ftq_max_offset = -1
        self._current_ftq_observed_pending_target_pc = False
        self.pending_events: Deque[BackendEvent] = deque()
        self._fence_i_pulses: Deque[FenceITransaction] = deque()

        self.commit_ptr_flag = 0
        self.commit_ptr_value = 0
        self._reuse_commit_ptr_once = False
        self.ibuf_full_streak = 0
        self._ftq_start_pc_cache: Dict[int, int] = {}
        self._ftq_start_pc_by_value: Dict[int, int] = {}
        self._ftq_write_proof_by_value: Dict[int, tuple[int, int, int]] = {}
        self._empty_uncache_ftqs: set[tuple[int, int]] = set()
        self._ftq_previous_start_pc_cache: Dict[int, int] = {}
        self._ftq_previous_start_pc_by_value: Dict[int, int] = {}
        self._ftq_group_pc_history: Dict[tuple[int, int], list[tuple[int, bool]]] = {}
        self._pc_group_occurrences: Dict[int, list[tuple[int, int, int]]] = {}
        self._pending_level0_target_ftq: Optional[tuple[int, int]] = None
        self._pending_level0_target_pc: Optional[int] = None
        self._cfvec_queue: Deque[QueueInstr] = deque()
        self._pending_queue_resolve_indices: Deque[int] = deque()
        self._active_wrong_path_episode_state: Optional[ActiveWrongPathEpisode] = None
        self._cycle_start_golden_pc: Optional[int] = None
        self._cycle_start_golden_cursor: Optional[int] = None
        self._last_observation = BackendObservationSnapshot()
        self._cfvec_cycle_snapshot: Optional[CfVecCycleSnapshot] = None
        self._cfvec_snapshot_pc_cache: Dict[int, int] = {}
        self._last_correct_cfi_context: Optional[dict] = None
        self._last_committed_correct_cfi_context: Optional[dict] = None
        self._planned_commit_apply: Optional[dict] = None
        self._auto_fencei_pulse_cycle: Optional[int] = None
        self._auto_sfence_pulse_cycle: Optional[int] = None
        self._recovery_commit_block_ftq: Optional[tuple[int, int]] = None
        self._recovery_commit_block_cycle = -1
        self._last_driven_redirect_signature: Optional[tuple[int, int, int, int, int, int]] = None
        self._last_driven_redirect_cycle: Optional[int] = None
        self._skip_cfvec_until_cycle: Optional[int] = None
        self._planned_fence_i_for_cycle: Optional[FenceITransaction] = None

        self._backend_state = BackendState(ftq_size=self.ftq_size)
        self._ftq_scoreboard = FtqScoreboard(self._backend_state)
        self._sync_backend_state()

    def on_hardware_reset(self, cycle: int) -> None:
        """Start one clean FTQ epoch per reset assertion.

        Keep cumulative diagnostics, RNG/configuration, bindings and attached
        golden cursor unchanged. Replaying a program after reset requires an
        explicit trace/cursor choice by the testcase, never an automatic seek.
        commit_count is epoch-local for FTQ bootstrap/stale checks; get_stats
        separately reports the preserved run total.
        """
        self.current_cycle = int(cycle)
        if self._hardware_reset_active:
            return
        previous = {
            "commit_ptr": [self.commit_ptr_flag, self.commit_ptr_value],
            "epoch_commit_count": self.commit_count,
            "pending_work": self.pending_work_count(),
            "ftq_pc_entries": len(self._ftq_start_pc_by_value),
            "golden_cursor": None if self.golden_trace is None else int(self.golden_trace.cursor),
        }
        self._previous_epoch_commit_count += self.commit_count
        for record in self._fence_i_records.values():
            if record["state"] in ("queued", "active", "fencei_driven", "driven"):
                record["state"] = "cancelled"
                record["cancelled_cycle"] = int(cycle)
                record["error"] = "hardware_reset"
        self._planned_fence_i_for_cycle = None
        self._initialize_epoch_state()
        self.hardware_reset_count += 1
        self._hardware_reset_active = True
        self._emit_event("hardware_reset", {
            "reset_epoch": self.hardware_reset_count, "discarded_epoch": previous,
            "cumulative_commit_count": self._previous_epoch_commit_count,
            "golden_policy": "preserve_cursor_require_explicit_testcase_reentry",
        })

    def _set_active_wrong_path_episode(
        self,
        *,
        origin_index: int,
        target_pc: Optional[int],
        redirect_context: Optional[dict],
        redirect_driven: bool = False,
        expected_recovery_ftq: Optional[tuple[int, int]] = None,
        redirect_driven_cycle: Optional[int] = None,
    ) -> None:
        normalized_origin = int(origin_index)
        self._active_wrong_path_episode_state = ActiveWrongPathEpisode(
            origin_index=normalized_origin,
            target_pc=(None if target_pc is None else int(target_pc)),
            redirect_context=(None if redirect_context is None else dict(redirect_context)),
            redirect_driven=bool(redirect_driven),
            expected_recovery_ftq=(
                None
                if expected_recovery_ftq is None
                else (int(expected_recovery_ftq[0]), int(expected_recovery_ftq[1]))
            ),
            redirect_driven_cycle=(
                None if redirect_driven_cycle is None else int(redirect_driven_cycle)
            ),
        )

    def _clear_active_wrong_path_episode(self) -> None:
        self._active_wrong_path_episode_state = None

    def _has_active_wrong_path_episode(self) -> bool:
        return self._active_wrong_path_episode_state is not None

    def _active_wrong_path_origin_index(self) -> Optional[int]:
        episode = self._active_wrong_path_episode_state
        if episode is None:
            return None
        return int(episode.origin_index)

    def _active_wrong_path_episode(self) -> Optional[dict]:
        episode = self._active_wrong_path_episode_state
        if episode is None:
            return None
        return {
            "origin_index": int(episode.origin_index),
            "target_pc": (
                None
                if episode.target_pc is None
                else int(episode.target_pc)
            ),
            "redirect_context": (
                None
                if episode.redirect_context is None
                else dict(episode.redirect_context)
            ),
            "redirect_driven": bool(episode.redirect_driven),
            "expected_recovery_ftq": (
                None
                if episode.expected_recovery_ftq is None
                else (
                    int(episode.expected_recovery_ftq[0]),
                    int(episode.expected_recovery_ftq[1]),
                )
            ),
            "redirect_driven_cycle": (
                None
                if episode.redirect_driven_cycle is None
                else int(episode.redirect_driven_cycle)
            ),
        }

    def _active_wrong_path_view(self) -> Optional[dict]:
        episode = self._active_wrong_path_episode()
        if episode is None:
            return None
        return {
            "origin_index": (
                None
                if episode["origin_index"] is None
                else int(episode["origin_index"])
            ),
            "target_pc": (
                None
                if episode["target_pc"] is None
                else int(episode["target_pc"])
            ),
            "redirect_driven": bool(episode["redirect_driven"]),
            "stage": (
                "recovery"
                if bool(episode["redirect_driven"])
                else "pre_redirect"
            ),
            "has_redirect_context": bool(episode["redirect_context"] is not None),
        }

    @staticmethod
    def _copy_active_wrong_path_episode(
        episode: Optional[ActiveWrongPathEpisode],
    ) -> Optional[ActiveWrongPathEpisode]:
        if episode is None:
            return None
        return ActiveWrongPathEpisode(
            origin_index=int(episode.origin_index),
            target_pc=(None if episode.target_pc is None else int(episode.target_pc)),
            redirect_context=(
                None
                if episode.redirect_context is None
                else dict(episode.redirect_context)
            ),
            redirect_driven=bool(episode.redirect_driven),
            expected_recovery_ftq=(
                None
                if episode.expected_recovery_ftq is None
                else (
                    int(episode.expected_recovery_ftq[0]),
                    int(episode.expected_recovery_ftq[1]),
                )
            ),
            redirect_driven_cycle=(
                None
                if episode.redirect_driven_cycle is None
                else int(episode.redirect_driven_cycle)
            ),
        )

    def _active_wrong_path_in_recovery(self) -> bool:
        episode = self._active_wrong_path_episode()
        return bool(
            episode is not None
            and episode["redirect_driven"]
            and episode["target_pc"] is not None
        )

    def _wrong_path_target_is_mmio(self, episode: Optional[dict] = None) -> bool:
        current = self._active_wrong_path_episode() if episode is None else episode
        if current is None:
            return False
        target_pc = current.get("target_pc")
        if target_pc is None:
            return False
        return int(target_pc) < 0x80000000

    def _current_wrong_path_target_pc(self) -> Optional[int]:
        episode = self._active_wrong_path_episode()
        if episode is None or episode["target_pc"] is None:
            return None
        return int(episode["target_pc"])

    def _current_recovery_target_pc(self) -> Optional[int]:
        episode = self._active_wrong_path_episode()
        if (
            episode is not None
            and episode["redirect_driven"]
            and episode["target_pc"] is not None
        ):
            return int(episode["target_pc"])
        return None

    def _current_expected_recovery_ftq(self) -> Optional[tuple[int, int]]:
        episode = self._active_wrong_path_episode()
        if episode is None or not bool(episode["redirect_driven"]):
            return None
        expected_ftq = episode["expected_recovery_ftq"]
        if expected_ftq is None:
            return None
        return (int(expected_ftq[0]), int(expected_ftq[1]))

    def _queue_entry_matches_recovery_target(
        self,
        entry: QueueInstr,
        target_pc: int,
    ) -> bool:
        if int(entry.pc) != int(target_pc):
            return False
        expected_ftq = self._current_expected_recovery_ftq()
        if expected_ftq is None:
            return False
        episode = self._active_wrong_path_episode()
        if episode is not None and episode["redirect_driven_cycle"] is not None:
            if int(entry.cycle) <= int(episode["redirect_driven_cycle"]):
                return False
        entry_ftq = (int(entry.ftq_flag), int(entry.ftq_value))
        if entry_ftq == expected_ftq:
            return True
        # cfVec carries the FTQ of the instruction's ending halfword. A
        # noncompressed target straddling the first two recovery blocks has
        # endOffset=0 in the immediately following FTQ entry. Require both
        # fromFtq start PCs to have been freshly observed after this redirect;
        # never accept a matching PC with an arbitrary different FTQ identity.
        driven_cycle = None if episode is None else episode["redirect_driven_cycle"]
        if (
            driven_cycle is None
            or bool(entry.is_rvc)
            or int(entry.ftq_offset) != 0
            or int(entry.exception_bits) != 0
            or int(target_pc) & 1
            or entry_ftq != self._increment_ftq_ptr(*expected_ftq)
        ):
            return False
        for (flag, value), start_pc in (
            (expected_ftq, int(target_pc)),
            (entry_ftq, int(target_pc) + 2),
        ):
            proof = self._ftq_write_proof_by_value.get(int(value))
            if proof is None:
                return False
            observed_flag, observed_pc, observed_cycle = proof
            if (observed_flag != int(flag) or observed_pc != start_pc
                    or not int(driven_cycle) < observed_cycle <= int(entry.cycle)):
                return False
        return True

    def _queue_entry_is_after_expected_recovery_ftq(self, entry: QueueInstr) -> bool:
        expected_ftq = self._current_expected_recovery_ftq()
        if expected_ftq is None:
            return True
        modulus = max(1, int(self.ftq_size) * 2)
        expected_abs = int(expected_ftq[0]) * int(self.ftq_size) + int(expected_ftq[1])
        entry_abs = int(entry.ftq_flag) * int(self.ftq_size) + int(entry.ftq_value)
        distance = (int(entry_abs) - int(expected_abs)) % int(modulus)
        return 0 < int(distance) < int(self.ftq_size)

    def _queue_entry_misses_expected_recovery_ftq(self, entry: QueueInstr) -> bool:
        expected_ftq = self._current_expected_recovery_ftq()
        if expected_ftq is None:
            return True
        return (int(entry.ftq_flag), int(entry.ftq_value)) != expected_ftq

    def _expected_recovery_ftq_for_redirect(
        self,
        *,
        ftq_flag: int,
        ftq_value: int,
        ftq_offset: int,
        is_rvc: bool,
        taken: bool = True,
        flush_itself: bool = False,
    ) -> tuple[int, int]:
        del taken
        if not bool(flush_itself):
            return self._increment_ftq_ptr(int(ftq_flag), int(ftq_value))
        if self._redirect_reuses_same_ftq_slot(int(ftq_offset), bool(is_rvc)):
            return (int(ftq_flag), int(ftq_value))
        return self._increment_ftq_ptr(int(ftq_flag), int(ftq_value))

    def _current_recovery_queue_start(self) -> int:
        origin_index = self._active_wrong_path_origin_index()
        if origin_index is None:
            first_non_correct = self._first_non_correct_queue_index()
            return 0 if first_non_correct is None else max(0, int(first_non_correct))
        for idx, entry in enumerate(self._cfvec_queue):
            if int(idx) >= int(origin_index):
                break
            if entry.path_state == PATH_STATE_UNKNOWN:
                return int(idx)
        return max(0, int(origin_index))

    def _recovery_phase_active(self) -> bool:
        return self._active_wrong_path_in_recovery()

    @staticmethod
    def _detach_redirect_context_from_queue(redirect_context: Optional[dict]) -> Optional[dict]:
        if redirect_context is None:
            return None
        detached_context = dict(redirect_context)
        detached_context["queue_index"] = None
        detached_context["queue_context_optional"] = True
        return detached_context

    def _mark_active_wrong_path_redirect_driven(
        self,
        target_pc: int,
        *,
        redirect_context: Optional[dict] = None,
        expected_recovery_ftq: Optional[tuple[int, int]] = None,
    ) -> None:
        episode = self._active_wrong_path_episode()
        origin_index = (
            len(self._cfvec_queue)
            if episode is None or episode["origin_index"] is None
            else int(episode["origin_index"])
        )
        if redirect_context is None and episode is not None:
            redirect_context = self._detach_redirect_context_from_queue(
                episode["redirect_context"]
            )
        else:
            redirect_context = self._detach_redirect_context_from_queue(redirect_context)
        if expected_recovery_ftq is None and episode is not None:
            expected_recovery_ftq = episode["expected_recovery_ftq"]
        if redirect_context is None:
            self._last_driven_redirect_signature = None
            self._last_driven_redirect_cycle = None
        else:
            self._last_driven_redirect_signature = (
                self._redirect_signature_from_context(target_pc, redirect_context)
            )
            self._last_driven_redirect_cycle = int(self.current_cycle)
        self._set_active_wrong_path_episode(
            origin_index=int(origin_index),
            target_pc=int(target_pc),
            redirect_context=redirect_context,
            redirect_driven=True,
            expected_recovery_ftq=expected_recovery_ftq,
            redirect_driven_cycle=int(self.current_cycle),
        )

    @staticmethod
    def _redirect_signature_from_payload(target_pc: int, payload: dict) -> tuple[int, int, int, int, int, int]:
        return (
            int(payload.get("guarded_target", BackendAgent._encode_guarded_pc(target_pc))),
            int(payload.get("pc", -1)),
            int(payload.get("ftq_flag", -1)),
            int(payload.get("ftq_value", -1)),
            int(payload.get("ftq_offset", -1)),
            int(payload.get("is_rvc", -1)),
        )

    def _redirect_signature_from_context(
        self,
        target_pc: int,
        redirect_context: dict,
    ) -> tuple[int, int, int, int, int, int]:
        return self._redirect_signature_from_payload(int(target_pc), redirect_context)

    def _redirect_context_matches_last_driven(
        self,
        target_pc: Optional[int],
        redirect_context: Optional[dict],
    ) -> bool:
        if target_pc is None or redirect_context is None:
            return False
        driven_signature = self._last_driven_redirect_signature
        if driven_signature is None:
            return False
        return (
            self._redirect_signature_from_context(int(target_pc), redirect_context)
            == driven_signature
        )

    def _redirect_taken(self, target_pc: int, redirect_context: dict) -> bool:
        # JAL and JALR are taken even when they land on the sequential PC.
        return int(redirect_context["branch_type"]) in (2, 3) or int(target_pc) != self._sequential_next_pc(
            redirect_context["pc"], redirect_context["is_rvc"]
        )

    def _expected_recovery_ftq_from_context(
        self,
        target_pc: int,
        redirect_context: dict,
    ) -> tuple[int, int]:
        redirect_is_rvc = bool(redirect_context["is_rvc"])
        return self._expected_recovery_ftq_for_redirect(
            ftq_flag=int(redirect_context["ftq_flag"]),
            ftq_value=int(redirect_context["ftq_value"]),
            ftq_offset=int(redirect_context["ftq_offset"]),
            is_rvc=bool(redirect_is_rvc),
            taken=self._redirect_taken(target_pc, redirect_context),
            flush_itself=False,
        )

    def _remap_active_wrong_path_episode(
        self,
        *,
        new_origin_index: Optional[int],
        queue_index_map: Optional[dict[int, int]] = None,
        reason: str = "remap_active_wrong_path_episode",
    ) -> None:
        episode = self._active_wrong_path_episode()
        if episode is None:
            return
        redirect_context = episode["redirect_context"]
        if redirect_context is not None and bool(episode["redirect_driven"]):
            redirect_context = self._detach_redirect_context_from_queue(redirect_context)
        elif redirect_context is not None:
            try:
                redirect_context = self._remap_redirect_context_queue_index(
                    redirect_context,
                    queue_index_map=queue_index_map,
                    reason=reason,
                )
            except AssertionError:
                if str(reason) != "cfvec_queue_pop_head":
                    raise
                redirect_context = self._detach_redirect_context_from_queue(redirect_context)
        if new_origin_index is None:
            self._clear_active_wrong_path_episode()
            return
        self._set_active_wrong_path_episode(
            origin_index=int(new_origin_index),
            target_pc=episode["target_pc"],
            redirect_context=redirect_context,
            redirect_driven=bool(episode["redirect_driven"]),
            expected_recovery_ftq=episode["expected_recovery_ftq"],
            redirect_driven_cycle=episode["redirect_driven_cycle"],
        )

    def _restore_active_wrong_path_episode_after_queue_edit(
        self,
        prior_episode: Optional[dict],
    ) -> None:
        if prior_episode is None:
            return
        if self._has_active_wrong_path_episode():
            episode = self._active_wrong_path_episode()
            assert episode is not None
            redirect_context = episode["redirect_context"]
            if redirect_context is None and not bool(episode["redirect_driven"]):
                redirect_context = prior_episode["redirect_context"]
            if redirect_context is not None and bool(episode["redirect_driven"]):
                redirect_context = self._detach_redirect_context_from_queue(redirect_context)
            elif redirect_context is not None:
                redirect_context = self._remap_redirect_context_queue_index(
                    redirect_context,
                    reason="restore_after_queue_edit",
                )
            self._set_active_wrong_path_episode(
                origin_index=int(episode["origin_index"]),
                target_pc=episode["target_pc"],
                redirect_context=redirect_context,
                redirect_driven=bool(episode["redirect_driven"]),
                expected_recovery_ftq=episode["expected_recovery_ftq"],
                redirect_driven_cycle=episode["redirect_driven_cycle"],
            )
            return
        if not any(evt.kind in ("redirect", "fence_i") for evt in self.pending_events):
            return
        start_idx = self._first_non_correct_queue_index()
        if start_idx is None:
            return
        redirect_context = None
        if bool(prior_episode["redirect_driven"]):
            redirect_context = self._detach_redirect_context_from_queue(
                prior_episode["redirect_context"]
            )
        else:
            redirect_context = self._remap_redirect_context_queue_index(
                prior_episode["redirect_context"],
                reason="restore_after_queue_edit",
            )
        self._set_active_wrong_path_episode(
            origin_index=int(start_idx),
            target_pc=prior_episode["target_pc"],
            redirect_context=redirect_context,
            redirect_driven=bool(prior_episode["redirect_driven"]),
            expected_recovery_ftq=prior_episode["expected_recovery_ftq"],
            redirect_driven_cycle=prior_episode["redirect_driven_cycle"],
        )

    def _remap_last_correct_cfi_context_after_queue_edit(
        self,
        queue_index_map: dict[int, int],
        *,
        reason: str,
    ) -> None:
        if self._last_correct_cfi_context is None:
            return
        queue_index = self._last_correct_cfi_context.get("queue_index")
        if queue_index is None:
            return
        if int(queue_index) not in queue_index_map:
            if str(reason) == "cfvec_queue_pop_head":
                self._last_correct_cfi_context = dict(self._last_correct_cfi_context)
                self._last_correct_cfi_context["queue_index"] = None
                self._last_correct_cfi_context["queue_context_optional"] = True
                return
            self._last_correct_cfi_context = None
            return
        self._last_correct_cfi_context = self._remap_redirect_context_queue_index(
            self._last_correct_cfi_context,
            queue_index_map=queue_index_map,
            reason=reason,
        )

    def _sync_backend_state(self) -> BackendState:
        state = self._backend_state
        state.ftq_size = int(self.ftq_size)
        state.current_cycle = int(self.current_cycle)
        state.commit_count = int(self.commit_count)
        state.ftq_entries = self.ftq_entries
        state.pending_resolves = self._pending_resolves
        state.current_ftq_entry = self._current_ftq_entry
        state.current_ftq_seen_packets = self._current_ftq_seen_packets
        state.pending_events = self.pending_events
        state.last_events = self.last_events
        state.commit_ptr_flag = int(self.commit_ptr_flag)
        state.commit_ptr_value = int(self.commit_ptr_value)
        state.reuse_commit_ptr_once = bool(self._reuse_commit_ptr_once)
        state.ibuf_full_streak = int(self.ibuf_full_streak)
        state.ftq_start_pc_cache = self._ftq_start_pc_cache
        state.ftq_start_pc_by_value = self._ftq_start_pc_by_value
        state.ftq_previous_start_pc_cache = self._ftq_previous_start_pc_cache
        state.ftq_previous_start_pc_by_value = self._ftq_previous_start_pc_by_value
        state.ftq_group_pc_history = self._ftq_group_pc_history
        state.pc_group_occurrences = self._pc_group_occurrences
        state.pending_level0_target_ftq = self._pending_level0_target_ftq
        state.cfvec_queue = self._cfvec_queue
        state.active_wrong_path_episode = self._copy_active_wrong_path_episode(
            self._active_wrong_path_episode_state
        )
        state.pending_queue_resolve_indices = self._pending_queue_resolve_indices
        state.commit_min_delay = int(self.commit_min_delay)
        state.commit_max_delay = int(self.commit_max_delay)
        state.rng = self._rng
        return state

    def _apply_backend_state(self) -> None:
        state = self._backend_state
        self.current_cycle = int(state.current_cycle)
        self.commit_count = int(state.commit_count)
        self.ftq_entries = state.ftq_entries
        self._pending_resolves = state.pending_resolves
        self._current_ftq_entry = state.current_ftq_entry
        self._current_ftq_seen_packets = state.current_ftq_seen_packets
        self.pending_events = state.pending_events
        self.last_events = state.last_events
        self.commit_ptr_flag = int(state.commit_ptr_flag)
        self.commit_ptr_value = int(state.commit_ptr_value)
        self._reuse_commit_ptr_once = bool(state.reuse_commit_ptr_once)
        self.ibuf_full_streak = int(state.ibuf_full_streak)
        self._ftq_start_pc_cache = state.ftq_start_pc_cache
        self._ftq_start_pc_by_value = state.ftq_start_pc_by_value
        self._ftq_previous_start_pc_cache = state.ftq_previous_start_pc_cache
        self._ftq_previous_start_pc_by_value = state.ftq_previous_start_pc_by_value
        self._ftq_group_pc_history = state.ftq_group_pc_history
        self._pc_group_occurrences = state.pc_group_occurrences
        self._pending_level0_target_ftq = state.pending_level0_target_ftq
        self._cfvec_queue = state.cfvec_queue
        self._active_wrong_path_episode_state = self._copy_active_wrong_path_episode(state.active_wrong_path_episode)
        self._pending_queue_resolve_indices = state.pending_queue_resolve_indices
        self.commit_min_delay = int(state.commit_min_delay)
        self.commit_max_delay = int(state.commit_max_delay)

    @staticmethod
    def _clamp_backend_delay(delay_cycles: int) -> int:
        return max(_MIN_BACKEND_DELAY, int(delay_cycles))

    def _sample_redirect_delay(self) -> int:
        min_delay = self._clamp_backend_delay(self.redirect_min_delay)
        max_delay = self._clamp_backend_delay(self.redirect_max_delay)
        return self._rng.randint(min_delay, max_delay)

    def _increment_ftq_ptr(self, flag: int, value: int) -> tuple[int, int]:
        return self._sync_backend_state().increment_ftq_ptr(flag, value)

    @staticmethod
    def _ftq_entry_matches(entry: FtqEntry, flag: int, value: int) -> bool:
        return BackendState.ftq_entry_matches(entry, flag, value)

    def _ftq_ptr_is_stale_relative_to_commit(self, flag: int, value: int) -> bool:
        state = self._sync_backend_state()
        if (
            int(state.commit_count) <= 0
            and int(state.commit_ptr_flag) == 0
            and int(state.commit_ptr_value) == 0
            and not bool(state.reuse_commit_ptr_once)
        ):
            return False
        rank = int(state.ftq_ptr_rank_after_commit(int(flag), int(value)))
        # A head flush moves the cursor onto a slot that must be refetched and
        # committed again. Equality is stale only after that reuse is consumed.
        return (rank == 0 and not bool(state.reuse_commit_ptr_once)) or rank > int(state.ftq_size)

    def _redirect_drive_ftq_is_stale_relative_to_commit(self, flag: int, value: int) -> bool:
        return self._ftq_ptr_is_stale_relative_to_commit(flag, value)

    def _assert_redirect_ftq_not_committed(
        self,
        ftq_flag: int,
        ftq_value: int,
        *,
        target_pc: int,
        reason: str,
        source: str,
    ) -> None:
        if not self._ftq_ptr_is_stale_relative_to_commit(ftq_flag, ftq_value):
            return
        state = self._sync_backend_state()
        rank = int(state.ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value)))
        committed_context = self._last_committed_correct_cfi_context
        if committed_context is not None and (
            int(committed_context.get("ftq_flag", -1)),
            int(committed_context.get("ftq_value", -1)),
        ) == (
            int(ftq_flag),
            int(ftq_value),
        ):
            return
        self._raise_logged_assertion(
            "[env bug] redirect references committed ftq entry: "
            f"source={str(source)} reason={str(reason)} "
            f"ftq=({int(ftq_flag)},{int(ftq_value)}) "
            f"commit_ptr=({int(state.commit_ptr_flag)},{int(state.commit_ptr_value)}) "
            f"rank={int(rank)} target_pc=0x{int(target_pc):x}"
        )

    def _assert_commit_ftq_is_contiguous(self, ftq_flag: int, ftq_value: int, *, mode: str) -> None:
        state = self._sync_backend_state()
        if (
            int(state.commit_count) <= 0
            and int(state.commit_ptr_flag) == 0
            and int(state.commit_ptr_value) == 0
        ):
            return
        expected = state.increment_ftq_ptr(int(state.commit_ptr_flag), int(state.commit_ptr_value))
        actual = (int(ftq_flag), int(ftq_value))
        if actual != expected:
            raise AssertionError(
                "commit ftq_idx is not contiguous: "
                f"mode={str(mode)} "
                f"expected=({int(expected[0])},{int(expected[1])}) "
                f"actual=({int(actual[0])},{int(actual[1])}) "
                f"prev=({int(state.commit_ptr_flag)},{int(state.commit_ptr_value)}) "
            )

    def _cfvec_queue_mode_active(self) -> bool:
        return self.golden_trace is not None and bool(self._cfvec_queue)

    def _semantic_fallback_commit_blocked(self) -> bool:
        if self.golden_trace is None:
            return False
        if self._cfvec_queue:
            return True
        # When recovery is in progress, keep commit gating on the
        # semantic-queue path semantics instead of falling back to FTQ-only rules.
        return (
            self._recovery_phase_active()
            or self._has_active_wrong_path_episode()
        )

    def _clear_stale_auxiliary_states(self) -> None:
        if self._pending_level0_target_ftq is not None:
            target_flag = int(self._pending_level0_target_ftq[0])
            target_value = int(self._pending_level0_target_ftq[1])
            target_rank = self._ftq_ptr_rank_after_commit(target_flag, target_value)
            target_present = bool(
                self._cfvec_queue_has_ftq(target_flag, target_value)
                or (
                    self._current_ftq_entry is not None
                    and self._ftq_entry_matches(self._current_ftq_entry, target_flag, target_value)
                )
                or any(self._ftq_entry_matches(entry, target_flag, target_value) for entry in self.ftq_entries)
            )
            if int(target_rank) >= int(self.ftq_size) and not target_present:
                self._clear_pending_level0_target_ftq()

        if (
            self._recovery_phase_active()
            and not any(evt.kind in ("redirect", "fence_i") for evt in self.pending_events)
            and not any(entry.path_state != PATH_STATE_CORRECT for entry in self._cfvec_queue)
        ):
            target_pc = self._current_recovery_target_pc()
            if target_pc is None or any(
                entry.path_state == PATH_STATE_CORRECT and int(entry.pc) == int(target_pc)
                for entry in self._cfvec_queue
            ):
                self._clear_active_wrong_path_episode()

        if (
            not self._recovery_phase_active()
            and not any(evt.kind in ("redirect", "fence_i") for evt in self.pending_events)
            and any(entry.path_state == PATH_STATE_WRONG for entry in self._cfvec_queue)
        ):
            raise AssertionError(
                "wrong-path residue exists without active redirect/recovery; "
                "silent cleanup is forbidden"
            )

    def _cfvec_queue_has_ftq(self, ftq_flag: int, ftq_value: int) -> bool:
        return any(
            int(entry.ftq_flag) == int(ftq_flag) and int(entry.ftq_value) == int(ftq_value)
            for entry in self._cfvec_queue
        )

    def _cfvec_queue_has_ftq_before_index(self, ftq_flag: int, ftq_value: int, queue_index: int) -> bool:
        return any(
            int(entry.ftq_flag) == int(ftq_flag) and int(entry.ftq_value) == int(ftq_value)
            for entry in list(self._cfvec_queue)[: max(0, int(queue_index))]
        )

    def _cfvec_queue_has_correct_path_pc_in_ftq(self, ftq_flag: int, ftq_value: int, pc: int) -> bool:
        return any(
            int(entry.ftq_flag) == int(ftq_flag)
            and int(entry.ftq_value) == int(ftq_value)
            and int(entry.pc) == int(pc)
            and entry.path_state == PATH_STATE_CORRECT
            for entry in self._cfvec_queue
        )

    def _recovery_commit_block_matches(self, ftq_flag: int, ftq_value: int) -> bool:
        if self._wrong_path_target_is_mmio():
            return False
        return (
            self._recovery_commit_block_ftq is not None
            and int(self.current_cycle) <= int(self._recovery_commit_block_cycle)
            and (int(ftq_flag), int(ftq_value))
            == (
                int(self._recovery_commit_block_ftq[0]),
                int(self._recovery_commit_block_ftq[1]),
            )
        )

    def _clear_pending_level0_target_ftq(self) -> None:
        self._pending_level0_target_ftq = None
        self._pending_level0_target_pc = None
        self._current_ftq_observed_pending_target_pc = False

    def _set_pending_level0_target_ftq(
        self,
        pending_ftq: Optional[tuple[int, int]],
        *,
        target_pc: Optional[int],
    ) -> None:
        if pending_ftq is None:
            self._clear_pending_level0_target_ftq()
            return
        self._pending_level0_target_ftq = (
            int(pending_ftq[0]),
            int(pending_ftq[1]),
        )
        self._pending_level0_target_pc = (
            None if target_pc is None else int(target_pc)
        )
        self._current_ftq_observed_pending_target_pc = False

    def _pending_level0_target_rank(self) -> Optional[int]:
        if self._pending_level0_target_ftq is None:
            return None
        pending_rank = int(
            self._ftq_ptr_rank_after_commit(
                int(self._pending_level0_target_ftq[0]),
                int(self._pending_level0_target_ftq[1]),
            )
        )
        if pending_rank <= 0 or pending_rank >= int(self.ftq_size):
            return None
        return int(pending_rank)

    def _candidate_is_pending_level0_target(self, ftq_flag: int, ftq_value: int) -> bool:
        return (
            self._pending_level0_target_ftq is not None
            and (int(ftq_flag), int(ftq_value))
            == (
                int(self._pending_level0_target_ftq[0]),
                int(self._pending_level0_target_ftq[1]),
            )
        )

    def _clear_pending_level0_target_ftq_if_reached(self, ftq_flag: int, ftq_value: int) -> None:
        if self._candidate_is_pending_level0_target(int(ftq_flag), int(ftq_value)):
            self._clear_pending_level0_target_ftq()

    def _observe_pending_level0_target_packet(
        self,
        *,
        ftq_flag: int,
        ftq_value: int,
        pc: int,
        is_last: bool,
    ) -> None:
        if not self._candidate_is_pending_level0_target(int(ftq_flag), int(ftq_value)):
            return
        if self._pending_level0_target_pc is None and not bool(is_last):
            self._pending_level0_target_pc = int(pc)
        if (
            self._pending_level0_target_pc is not None
            and int(pc) == int(self._pending_level0_target_pc)
        ):
            self._current_ftq_observed_pending_target_pc = True

    def _refresh_pending_level0_target_ftq_for_redirect(
        self,
        *,
        redirect_ftq_flag: int,
        redirect_ftq_value: int,
        target_pc: int,
        flush_itself: bool,
        commit_ptr: tuple[int, int],
    ) -> None:
        if bool(flush_itself):
            self._clear_pending_level0_target_ftq()
            return
        next_target_ftq = self._increment_ftq_ptr(int(redirect_ftq_flag), int(redirect_ftq_value))
        pending_target_ftq = (
            None
            if next_target_ftq == commit_ptr
            else next_target_ftq
        )
        self._set_pending_level0_target_ftq(
            pending_target_ftq,
            target_pc=(
                None if pending_target_ftq is None else int(target_pc)
            ),
        )

    def _queue_instruction_commit_candidate_indices(self) -> list[int]:
        candidates: list[int] = []
        for idx, entry in enumerate(self._cfvec_queue):
            if entry.path_state != PATH_STATE_CORRECT:
                break
            if entry.exception_marked:
                break
            if entry.rob_commit_state == ROB_COMMIT_STATE_COMMITTED:
                continue
            if entry.rob_commit_state != ROB_COMMIT_STATE_PENDING:
                break
            if int(entry.cycle) >= int(self.current_cycle):
                break
            if entry.is_cfi and entry.resolve_state != RESOLVE_STATE_EMITTED:
                break
            candidates.append(int(idx))
            if len(candidates) >= int(self.instruction_commit_width):
                break
        return candidates

    def _queue_head_ftq_commit_span(self) -> Optional[tuple[tuple[int, int], int]]:
        if not self._cfvec_queue:
            return None
        head_entry = self._cfvec_queue[0]
        if head_entry.path_state != PATH_STATE_CORRECT:
            return None
        key = (int(head_entry.ftq_flag), int(head_entry.ftq_value))
        span_len = 0
        saw_last = False
        for entry in self._cfvec_queue:
            if (int(entry.ftq_flag), int(entry.ftq_value)) != key:
                break
            if entry.path_state != PATH_STATE_CORRECT:
                break
            if entry.rob_commit_state != ROB_COMMIT_STATE_COMMITTED:
                return None
            if entry.is_cfi and entry.resolve_state != RESOLVE_STATE_EMITTED:
                return None
            span_len += 1
            if bool(entry.is_last_in_entry):
                saw_last = True
        if span_len <= 0:
            return None
        if not saw_last and self._queue_head_ftq_boundary_is_known(key):
            self._cfvec_queue[span_len - 1].is_last_in_entry = True
            saw_last = True
        if not saw_last:
            return None
        return key, int(span_len)

    def _drop_stale_committed_queue_head(self) -> bool:
        if not self._cfvec_queue:
            return False
        state = self._sync_backend_state()
        have_prior_commit = bool(
            int(state.commit_count) > 0
            or int(state.commit_ptr_flag) != 0
            or int(state.commit_ptr_value) != 0
            or bool(state.reuse_commit_ptr_once)
        )
        if not have_prior_commit or bool(state.reuse_commit_ptr_once):
            return False
        head_entry = self._cfvec_queue[0]
        key = (int(head_entry.ftq_flag), int(head_entry.ftq_value))
        head_rank = state.ftq_ptr_rank_after_commit(int(key[0]), int(key[1]))
        if int(head_rank) != 0 and int(head_rank) < int(state.ftq_size):
            return False
        span_len = 0
        for entry in self._cfvec_queue:
            if (int(entry.ftq_flag), int(entry.ftq_value)) != key:
                break
            if entry.path_state != PATH_STATE_CORRECT:
                return False
            if entry.rob_commit_state != ROB_COMMIT_STATE_COMMITTED:
                return False
            if entry.is_cfi and entry.resolve_state != RESOLVE_STATE_EMITTED:
                return False
            span_len += 1
        if span_len <= 0:
            return False
        head_entries = list(self._cfvec_queue)[: int(span_len)]
        head_summary = ",".join(
            "pc=0x%x ftq=(%d,%d) off=%d path=%s rob=%s resolve=%s last=%d"
            % (
                int(entry.pc),
                int(entry.ftq_flag),
                int(entry.ftq_value),
                int(entry.ftq_offset),
                str(entry.path_state),
                str(entry.rob_commit_state),
                str(entry.resolve_state),
                int(bool(entry.is_last_in_entry)),
            )
            for entry in head_entries
        )
        self._raise_logged_assertion(
            "[env bug] cfvec queue head references committed ftq entry: "
            f"ftq=({int(key[0])},{int(key[1])}) "
            f"commit_ptr=({int(state.commit_ptr_flag)},{int(state.commit_ptr_value)}) "
            f"rank={int(head_rank)} span_len={int(span_len)} "
            f"head=[{head_summary}]"
        )

    def _queue_head_ftq_boundary_is_known(self, key: tuple[int, int]) -> bool:
        ftq_flag, ftq_value = key
        current_matches_head = bool(
            self._current_ftq_entry is not None
            and int(self._current_ftq_entry.ftq_flag) == int(ftq_flag)
            and int(self._current_ftq_entry.ftq_value) == int(ftq_value)
        )
        if current_matches_head:
            return False
        return any(
            int(entry.ftq_flag) == int(ftq_flag)
            and int(entry.ftq_value) == int(ftq_value)
            and (bool(entry.dispatch_complete) or bool(entry.observed_last_in_entry))
            for entry in self.ftq_entries
        )

    def _semantic_commit_can_skip_missing_ftq(
        self,
        ftq_flag: int,
        ftq_value: int,
        *,
        before_queue_index: Optional[int] = None,
        before_ftq: Optional[tuple[int, int]] = None,
    ) -> bool:
        if before_queue_index is None:
            queue_has_blocking_ftq = self._cfvec_queue_has_ftq(int(ftq_flag), int(ftq_value))
        else:
            queue_has_blocking_ftq = self._cfvec_queue_has_ftq_before_index(
                int(ftq_flag),
                int(ftq_value),
                int(before_queue_index),
            )
        if queue_has_blocking_ftq:
            return False
        if (
            self._current_ftq_entry is not None
            and self._ftq_entry_matches(self._current_ftq_entry, int(ftq_flag), int(ftq_value))
        ):
            return False
        if self._has_pending_redirect_for_ftq(int(ftq_flag), int(ftq_value)):
            return False
        visible_ftq_entries = list(self.ftq_entries)
        if before_ftq is None:
            candidate_prefix = visible_ftq_entries
        else:
            first_candidate_index = next(
                (
                    idx
                    for idx, entry in enumerate(visible_ftq_entries)
                    if self._ftq_entry_matches(entry, int(before_ftq[0]), int(before_ftq[1]))
                ),
                len(visible_ftq_entries),
            )
            candidate_prefix = visible_ftq_entries[: int(first_candidate_index)]
        matching_ftq_entries = [
            entry for entry in candidate_prefix
            if self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value))
        ]
        if matching_ftq_entries:
            if any(
                self._ftq_entry_matches(resolve_entry, int(ftq_flag), int(ftq_value))
                for resolve_entry in self._pending_resolves
            ):
                return False
            if not all(
                bool(entry.dispatch_complete)
                and int(entry.resolved_cfi) >= int(entry.total_cfi)
                and int(entry.commit_ready_cycle) <= int(self.current_cycle)
                for entry in matching_ftq_entries
            ):
                return False
            self.ftq_entries = deque(
                entry
                for entry in self.ftq_entries
                if not self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value))
            )
            return True
        return True

    def _assert_no_stale_ftq_entries_behind_commit_ptr(self) -> None:
        have_prior_commit = bool(
            int(self.commit_count) > 0
            or int(self.commit_ptr_flag) != 0
            or int(self.commit_ptr_value) != 0
            or bool(self._reuse_commit_ptr_once)
        )
        if not have_prior_commit:
            return
        for entry in self.ftq_entries:
            rank = self._ftq_ptr_rank_after_commit(int(entry.ftq_flag), int(entry.ftq_value))
            if 0 < int(rank) < int(self.ftq_size):
                continue
            if self._cfvec_queue_has_ftq(int(entry.ftq_flag), int(entry.ftq_value)):
                continue
            if (
                self._current_ftq_entry is not None
                and self._ftq_entry_matches(
                    self._current_ftq_entry,
                    int(entry.ftq_flag),
                    int(entry.ftq_value),
                )
            ):
                continue
            if self._has_pending_redirect_for_ftq(int(entry.ftq_flag), int(entry.ftq_value)):
                continue
            raise AssertionError(
                "stale ftq entry remained behind commit_ptr without commit/redirect: "
                f"ftq=({int(entry.ftq_flag)},{int(entry.ftq_value)}) "
                f"commit_ptr=({int(self.commit_ptr_flag)},{int(self.commit_ptr_value)})"
            )

    def _append_cfvec_queue_instr(
        self,
        *,
        slot: int,
        pc: int,
        instr: int,
        is_rvc: bool,
        pred_taken: bool,
        ftq_flag: int,
        ftq_value: int,
        ftq_offset: int,
        is_last: bool,
        exception_bits: int = 0,
    ) -> int:
        exception_marked = int(exception_bits) != 0
        cfi = None if exception_marked else self._classify_cfi(int(instr), int(pc), bool(pred_taken), bool(is_rvc))
        queue_instr = QueueInstr(
            cycle=int(self.current_cycle),
            slot=int(slot),
            pc=int(pc),
            instr=int(instr),
            is_rvc=bool(is_rvc),
            pred_taken=bool(pred_taken),
            ftq_flag=int(ftq_flag),
            ftq_value=int(ftq_value),
            ftq_offset=int(ftq_offset),
            is_last_in_entry=bool(is_last),
            resolve_state=RESOLVE_STATE_PENDING if cfi is not None else RESOLVE_STATE_NOT_NEEDED,
            is_cfi=bool(cfi is not None),
            exception_marked=bool(exception_marked),
            exception_bits=int(exception_bits),
        )
        if self.golden_trace is None:
            queue_instr.path_state = PATH_STATE_CORRECT
        state = self._sync_backend_state()
        queue_index = state.append_cfvec_queue_instruction(queue_instr)
        if queue_instr.is_cfi:
            state.pending_queue_resolve_indices.append(int(queue_index))
        self._apply_backend_state()
        checker = getattr(self.env, "translation_checker", None)
        if checker is not None:
            checker.observe_backend_cfvec(queue_instr)
        return int(queue_index)

    def _cfvec_queue_mark_matched(self, queue_index: int, entry: TraceEntry) -> None:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        queue_entry = self._cfvec_queue[queue_index]
        queue_entry.path_state = PATH_STATE_CORRECT
        queue_entry.golden_match_state = GOLDEN_MATCH_STATE_MATCHED
        queue_entry.golden_index = int(entry.index)
        if queue_entry.is_cfi:
            queue_entry.golden_target_pc = self._golden_redirect_target_from_trace_entry(entry)

    @staticmethod
    def _golden_redirect_target_from_trace_entry(entry: TraceEntry) -> Optional[int]:
        kind = str(getattr(entry, "kind", "normal"))
        if kind not in {"branch", "jump", "jump_indirect", "call", "ret"}:
            return None
        if bool(entry.taken):
            target_pc = getattr(entry, "target_pc", None)
            if target_pc is None:
                return None
            return int(target_pc)
        return (int(entry.pc) + int(entry.size)) & 0xFFFFFFFFFFFFFFFF

    def _replay_golden_matches_from_queue_head(self) -> None:
        if self.golden_trace is None:
            return
        replayed_any = False
        for queue_index, entry in enumerate(list(self._cfvec_queue)):
            if entry.path_state == PATH_STATE_WRONG:
                break
            if entry.exception_marked:
                break
            if entry.golden_match_state == GOLDEN_MATCH_STATE_MATCHED:
                replayed_any = True
                continue
            golden_entry = self._consume_golden_entry(int(entry.pc))
            if golden_entry is None:
                break
            self._cfvec_queue_mark_matched(int(queue_index), golden_entry)
            replayed_any = True
            next_entry = self.golden_trace.peek()
            if next_entry is None:
                break
            if self._maybe_begin_active_wrong_path_after_correct_cfi(
                queue_index=int(queue_index),
                entry=entry,
                target_pc=int(next_entry.pc),
                target_visible_immediately=False,
            ):
                break

    def _fetch_fault_redirect_bits(self, exception_bits: int) -> dict:
        selected = {
            name: int((int(exception_bits) & (1 << bit)) != 0)
            for bit, name in _FETCH_FAULT_BITS
        }
        if sum(selected.values()) != 1:
            raise AssertionError(
                "fetch fault redirect needs exactly one of IAF/IPF/IGPF: "
                f"exception_bits=0x{int(exception_bits):x}"
            )
        return selected

    def _redirect_event_is_older(self, older: dict, younger: dict) -> bool:
        required = ("ftq_flag", "ftq_value", "ftq_offset")
        if any(key not in older or key not in younger for key in required):
            return False
        older_rank = self._ftq_ptr_rank_after_commit(int(older["ftq_flag"]), int(older["ftq_value"]))
        younger_rank = self._ftq_ptr_rank_after_commit(int(younger["ftq_flag"]), int(younger["ftq_value"]))
        if int(older_rank) != int(younger_rank):
            return int(older_rank) < int(younger_rank)
        return int(older["ftq_offset"]) < int(younger["ftq_offset"])

    def _drop_younger_pending_redirects(self, payload: dict) -> None:
        self.pending_events = deque(
            evt
            for evt in self.pending_events
            if not (
                evt.kind == "redirect"
                and self._redirect_event_is_older(payload, evt.payload)
            )
        )

    def _drop_unbound_redirects_while_fetch_fault_pending(self) -> None:
        """Keep a source-bound fetch fault ahead of target-only redirects."""
        self.pending_events = deque(
            evt
            for evt in self.pending_events
            if not (
                evt.kind == "redirect"
                and not bool(evt.payload.get("source_bound", False))
            )
        )

    def _note_fetch_fault(self, queue_index: int) -> None:
        entry = self._cfvec_queue[int(queue_index)]
        if sum((int(entry.exception_bits) & (1 << bit)) != 0 for bit, _name in _FETCH_FAULT_BITS) != 1:
            return
        if self._has_pending_redirect_for_ftq(int(entry.ftq_flag), int(entry.ftq_value)):
            entry.path_state = PATH_STATE_WRONG
            entry.golden_match_state = GOLDEN_MATCH_STATE_UNKNOWN
            return
        if any(
            evt.kind == "redirect"
            and self._redirect_event_is_older(evt.payload, {
                "ftq_flag": int(entry.ftq_flag),
                "ftq_value": int(entry.ftq_value),
                "ftq_offset": int(entry.ftq_offset),
            })
            for evt in self.pending_events
        ):
            entry.path_state = PATH_STATE_WRONG
            entry.golden_match_state = GOLDEN_MATCH_STATE_UNKNOWN
            return
        redirect_context, redirect_target_pc, _ = self._derive_wrong_path_redirect(
            queue_index=int(queue_index),
            queue_entry=entry,
        )
        if (
            redirect_context is not None
            and redirect_target_pc is not None
            and int(redirect_context.get("pc", entry.pc)) != int(entry.pc)
        ):
            self._cfvec_queue_note_mismatch(int(queue_index))
            return
        entry.path_state = PATH_STATE_WRONG
        entry.golden_match_state = GOLDEN_MATCH_STATE_UNKNOWN
        self._drop_younger_pending_redirects({
            "ftq_flag": int(entry.ftq_flag),
            "ftq_value": int(entry.ftq_value),
            "ftq_offset": int(entry.ftq_offset),
        })
        self._drop_unbound_redirects_while_fetch_fault_pending()
        fault_bits = self._fetch_fault_redirect_bits(int(entry.exception_bits))
        self._queue_redirect_event(
            target_pc=int(entry.pc),
            reason="backend_fetch_fault_redirect",
            flush_on_drive=True,
            payload_extra={
                "source_bound": True,
                "pc": int(entry.pc),
                "taken": 1,
                "ftq_flag": int(entry.ftq_flag),
                "ftq_value": int(entry.ftq_value),
                "ftq_offset": int(entry.ftq_offset),
                "is_rvc": int(entry.is_rvc),
                "level": 1,
                "redirect_class": BackendRedirectClass.OTHER,
                **fault_bits,
            },
        )

    def _drop_pending_redirects_for_target(self, target_pc: int) -> None:
        self.pending_events = deque(
            evt
            for evt in self.pending_events
            if not (
                evt.kind == "redirect"
                and str(evt.payload.get("reason", "")) == "golden_first_mismatch_redirect"
                and int(evt.payload.get("target_pc", -1)) == int(target_pc)
            )
        )

    def _has_pending_redirect_for_target(self, target_pc: int) -> bool:
        return any(
            evt.kind in ("redirect", "fence_i")
            and int(evt.payload.get("target_pc", -1)) == int(target_pc)
            for evt in self.pending_events
        )

    def _has_pending_redirect_for_signature(
        self,
        signature: tuple[int, int, int, int, int, int],
    ) -> bool:
        return any(
            evt.kind in ("redirect", "fence_i")
            and self._redirect_signature_from_payload(
                int(evt.payload.get("target_pc", -1)),
                evt.payload,
            ) == signature
            for evt in self.pending_events
        )

    def _find_preceding_correct_path_cfi(self, queue_index: int) -> Optional[tuple[int, QueueInstr]]:
        if queue_index <= 0:
            return None
        for idx in range(int(queue_index) - 1, -1, -1):
            entry = self._cfvec_queue[idx]
            if entry.path_state == PATH_STATE_WRONG:
                break
            if entry.path_state != PATH_STATE_CORRECT:
                continue
            if entry.is_cfi:
                return int(idx), entry
        return None

    def _has_wrong_path_barrier_before(self, queue_index: int) -> bool:
        if queue_index <= 0:
            return False
        for idx in range(int(queue_index) - 1, -1, -1):
            entry = self._cfvec_queue[idx]
            if entry.path_state == PATH_STATE_WRONG:
                return True
            if entry.path_state == PATH_STATE_CORRECT:
                continue
        return False

    def _build_redirect_context_from_queue_entry(
        self,
        queue_index: Optional[int],
        entry: QueueInstr,
    ) -> Optional[dict]:
        cfi = self._classify_cfi(
            int(entry.instr),
            int(entry.pc),
            bool(entry.pred_taken),
            bool(entry.is_rvc),
        )
        if cfi is None:
            return None
        branch_type, ras_action, _pred_target, _pred_taken = cfi
        return {
            "pc": int(entry.pc),
            "instr": int(entry.instr),
            "is_rvc": int(entry.is_rvc),
            "ftq_flag": int(entry.ftq_flag),
            "ftq_value": int(entry.ftq_value),
            "ftq_offset": int(entry.ftq_offset),
            "branch_type": int(branch_type),
            "ras_action": int(ras_action),
            "queue_index": None if queue_index is None else int(queue_index),
        }

    def _assert_active_redirect_context_valid(
        self,
        redirect_context: Optional[dict],
        *,
        reason: str,
    ) -> None:
        if redirect_context is None:
            return
        remapped_context = self._remap_redirect_context_queue_index(
            redirect_context,
            reason=reason,
        )
        redirect_context.clear()
        redirect_context.update(remapped_context)

    def _redirect_context_matches_queue_entry(
        self,
        redirect_context: dict,
        entry: QueueInstr,
    ) -> bool:
        cfi = self._classify_cfi(
            int(entry.instr),
            int(entry.pc),
            bool(entry.pred_taken),
            bool(entry.is_rvc),
        )
        if cfi is None:
            return False
        branch_type, ras_action, _pred_target, _pred_taken = cfi
        return bool(
            entry.is_cfi
            and int(entry.pc) == int(redirect_context.get("pc", -1))
            and (
                redirect_context.get("instr") is None
                or int(entry.instr) == int(redirect_context.get("instr", -1))
            )
            and int(entry.is_rvc) == int(redirect_context.get("is_rvc", -1))
            and int(entry.ftq_flag) == int(redirect_context.get("ftq_flag", -1))
            and int(entry.ftq_value) == int(redirect_context.get("ftq_value", -1))
            and int(entry.ftq_offset) == int(redirect_context.get("ftq_offset", -1))
            and int(branch_type) == int(redirect_context.get("branch_type", -1))
            and int(ras_action) == int(redirect_context.get("ras_action", -1))
        )

    def _matching_redirect_context_queue_indices(self, redirect_context: dict) -> list[int]:
        return [
            int(idx)
            for idx, entry in enumerate(self._cfvec_queue)
            if self._redirect_context_matches_queue_entry(redirect_context, entry)
        ]

    def _raise_stale_redirect_context(
        self,
        redirect_context: dict,
        *,
        reason: str,
        queue_index: object,
    ) -> None:
        ftq_flag = int(redirect_context.get("ftq_flag", -1))
        ftq_value = int(redirect_context.get("ftq_value", -1))
        raise AssertionError(
            "active redirect context became stale before queue/drive: "
            f"reason={str(reason)} ftq=({int(ftq_flag)},{int(ftq_value)}) "
            f"commit_ptr=({int(self.commit_ptr_flag)},{int(self.commit_ptr_value)}) "
            f"queue_index={queue_index} "
            f"context_pc=0x{int(redirect_context.get('pc', -1)):x}"
        )

    def _remap_redirect_context_queue_index(
        self,
        redirect_context: Optional[dict],
        *,
        queue_index_map: Optional[dict[int, int]] = None,
        reason: str,
    ) -> Optional[dict]:
        if redirect_context is None:
            return None
        remapped_context = dict(redirect_context)
        queue_index = remapped_context.get("queue_index")
        if queue_index is None and bool(remapped_context.get("queue_context_optional", False)):
            return remapped_context
        if queue_index_map is not None and queue_index is not None:
            old_idx = int(queue_index)
            new_idx = queue_index_map.get(old_idx)
            if new_idx is None:
                self._raise_stale_redirect_context(
                    remapped_context,
                    reason=reason,
                    queue_index=old_idx,
                )
            remapped_context["queue_index"] = int(new_idx)
            if self._redirect_context_queue_index_matches(remapped_context):
                return remapped_context
            self._raise_stale_redirect_context(
                remapped_context,
                reason=reason,
                queue_index=int(new_idx),
            )
        if queue_index is not None and self._redirect_context_queue_index_matches(remapped_context):
            return remapped_context
        matches = self._matching_redirect_context_queue_indices(remapped_context)
        if len(matches) == 1:
            remapped_context["queue_index"] = int(matches[0])
            return remapped_context
        self._raise_stale_redirect_context(
            remapped_context,
            reason=reason,
            queue_index=queue_index,
        )

    def _redirect_context_queue_index_matches(self, redirect_context: dict) -> bool:
        queue_index = redirect_context.get("queue_index")
        if queue_index is None:
            return False
        idx = int(queue_index)
        if idx < 0 or idx >= len(self._cfvec_queue):
            return False
        return self._redirect_context_matches_queue_entry(
            redirect_context,
            self._cfvec_queue[int(idx)],
        )

    def _queue_entry_predicted_target_mismatches(self, entry: QueueInstr, target_pc: int) -> bool:
        predicted = self._predicted_cfi_outcome(
            int(entry.instr),
            int(entry.pc),
            bool(entry.pred_taken),
            bool(entry.is_rvc),
        )
        if predicted is None:
            return False
        _pred_taken, pred_target = predicted
        if pred_target is None:
            return False
        return int(pred_target) != int(target_pc)

    def _redirect_context_ftq_is_stale_for_drive(self, redirect_context: dict) -> bool:
        if "ftq_flag" not in redirect_context or "ftq_value" not in redirect_context:
            return False
        return self._redirect_drive_ftq_is_stale_relative_to_commit(
            int(redirect_context["ftq_flag"]),
            int(redirect_context["ftq_value"]),
        )

    def _invalidate_last_correct_cfi_context_after_commit(self) -> None:
        if self._last_correct_cfi_context is None:
            return
        state = self._sync_backend_state()
        have_prior_commit = bool(
            int(state.commit_count) > 0
            or int(state.commit_ptr_flag) != 0
            or int(state.commit_ptr_value) != 0
            or bool(state.reuse_commit_ptr_once)
        )
        if not have_prior_commit:
            return
        if self._redirect_context_ftq_is_stale_for_drive(self._last_correct_cfi_context):
            self._last_correct_cfi_context = None

    def _record_last_committed_correct_cfi_context(self, entries: list[QueueInstr]) -> None:
        for entry in reversed(entries):
            if not entry.is_cfi or entry.path_state != PATH_STATE_CORRECT:
                continue
            cfi = self._classify_cfi(
                int(entry.instr),
                int(entry.pc),
                bool(entry.pred_taken),
                bool(entry.is_rvc),
            )
            if cfi is None:
                continue
            branch_type, ras_action, _pred_target, _pred_taken = cfi
            self._last_committed_correct_cfi_context = {
                "pc": int(entry.pc),
                "instr": int(entry.instr),
                "is_rvc": int(entry.is_rvc),
                "pred_taken": int(entry.pred_taken),
                "ftq_flag": int(entry.ftq_flag),
                "ftq_value": int(entry.ftq_value),
                "ftq_offset": int(entry.ftq_offset),
                "branch_type": int(branch_type),
                "ras_action": int(ras_action),
                "queue_index": None,
                "queue_context_optional": True,
                "golden_target_pc": (
                    None if entry.golden_target_pc is None else int(entry.golden_target_pc)
                ),
            }
            return

    def _queue_active_wrong_path_redirect(self) -> bool:
        if self.backend_mode == "manual_python":
            return False
        episode = self._active_wrong_path_episode()
        if episode is None or bool(episode["redirect_driven"]):
            return False
        redirect_context = episode["redirect_context"]
        redirect_target_pc = episode["target_pc"]
        if redirect_context is None or redirect_target_pc is None:
            return False
        redirect_target_pc = int(redirect_target_pc)
        if self._has_pending_redirect_for_ftq(
            int(redirect_context["ftq_flag"]), int(redirect_context["ftq_value"])
        ):
            return False
        self._assert_active_redirect_context_valid(
            redirect_context,
            reason="queue_active_wrong_path_redirect",
        )
        self._set_active_wrong_path_episode(
            origin_index=int(episode["origin_index"]),
            target_pc=int(redirect_target_pc),
            redirect_context=redirect_context,
            redirect_driven=bool(episode["redirect_driven"]),
        )
        if self._has_pending_redirect_for_target(int(redirect_target_pc)):
            return False
        redirect_pc = int(redirect_context["pc"])
        redirect_taken = self._redirect_taken(redirect_target_pc, redirect_context)
        redirect_context_queue_index = redirect_context.get("queue_index")
        if redirect_context_queue_index is not None:
            for resolve_entry in self._pending_resolves:
                if resolve_entry.queue_index != int(redirect_context_queue_index):
                    continue
                resolve_entry.mispredict = True
                resolve_entry.target = int(redirect_target_pc)
                resolve_entry.taken = bool(redirect_taken)
                break
        self._mark_ftq_redirect_pending(
            int(redirect_context["ftq_flag"]),
            int(redirect_context["ftq_value"]),
        )
        self._queue_redirect_event(
            target_pc=int(redirect_target_pc),
            reason="golden_first_mismatch_redirect",
            flush_on_drive=True,
            payload_extra={
                "pc": int(redirect_pc),
                "taken": int(redirect_taken),
                "ftq_flag": int(redirect_context["ftq_flag"]),
                "ftq_value": int(redirect_context["ftq_value"]),
                "ftq_offset": int(redirect_context["ftq_offset"]),
                "branch_type": int(redirect_context["branch_type"]),
                "ras_action": int(redirect_context["ras_action"]),
                "is_rvc": int(redirect_context["is_rvc"]),
                "level": 0,
            },
        )
        return True

    def _begin_active_wrong_path_episode(
        self,
        *,
        origin_index: int,
        target_pc: Optional[int],
        redirect_context: Optional[dict],
        queue_redirect: bool = True,
    ) -> None:
        redirect_driven = self._redirect_context_matches_last_driven(
            target_pc,
            redirect_context,
        )
        expected_recovery_ftq = (
            self._expected_recovery_ftq_from_context(int(target_pc), redirect_context)
            if bool(redirect_driven)
            and target_pc is not None
            and redirect_context is not None
            else None
        )
        self._set_active_wrong_path_episode(
            origin_index=max(0, int(origin_index)),
            target_pc=None if target_pc is None else int(target_pc),
            redirect_context=redirect_context,
            redirect_driven=bool(redirect_driven),
            expected_recovery_ftq=expected_recovery_ftq,
            redirect_driven_cycle=(
                self._last_driven_redirect_cycle if bool(redirect_driven) else None
            ),
        )
        if redirect_context is not None:
            self._mark_ftq_redirect_pending(
                int(redirect_context["ftq_flag"]),
                int(redirect_context["ftq_value"]),
            )
        if bool(queue_redirect) and not bool(redirect_driven):
            self._queue_active_wrong_path_redirect()

    def _refresh_active_wrong_path_redirect_cause(
        self,
        *,
        origin_index: int,
        target_pc: int,
        redirect_context: dict,
        redirect_driven: bool,
    ) -> None:
        expected_recovery_ftq = (
            self._expected_recovery_ftq_from_context(int(target_pc), redirect_context)
            if bool(redirect_driven)
            else None
        )
        self._set_active_wrong_path_episode(
            origin_index=int(origin_index),
            target_pc=int(target_pc),
            redirect_context=dict(redirect_context),
            redirect_driven=bool(redirect_driven),
            expected_recovery_ftq=expected_recovery_ftq,
            redirect_driven_cycle=(
                self._last_driven_redirect_cycle if bool(redirect_driven) else None
            ),
        )

    def _begin_active_wrong_path_episode_from_redirect_context(
        self,
        *,
        origin_index: int,
        target_pc: int,
        redirect_context: dict,
        queue_redirect: bool = True,
    ) -> None:
        self._begin_active_wrong_path_episode(
            origin_index=int(origin_index),
            target_pc=int(target_pc),
            redirect_context=dict(redirect_context),
            queue_redirect=bool(queue_redirect),
        )

    def _begin_active_wrong_path_episode_from_queue_cfi(
        self,
        *,
        queue_index: int,
        entry: QueueInstr,
        target_pc: int,
        queue_redirect: bool = True,
    ) -> None:
        redirect_context = self._build_redirect_context_from_queue_entry(
            int(queue_index),
            entry,
        )
        if redirect_context is None:
            raise AssertionError(
                "cannot establish wrong-path episode without attributable queue CFI: "
                f"queue_index={int(queue_index)} pc=0x{int(entry.pc):x}"
            )
        self._begin_active_wrong_path_episode_from_redirect_context(
            origin_index=int(queue_index) + 1,
            target_pc=int(target_pc),
            redirect_context=redirect_context,
            queue_redirect=bool(queue_redirect),
        )

    def _maybe_begin_active_wrong_path_after_correct_cfi(
        self,
        *,
        queue_index: int,
        entry: QueueInstr,
        target_pc: Optional[int],
        target_visible_immediately: bool,
        queue_redirect: bool = True,
    ) -> bool:
        if target_pc is None:
            return False
        if not bool(entry.is_cfi):
            return False
        if int(target_pc) == self._sequential_next_pc(int(entry.pc), bool(entry.is_rvc)):
            return False
        golden_taken = True
        predicted = self._predicted_cfi_outcome(
            int(entry.instr),
            int(entry.pc),
            bool(entry.pred_taken),
            bool(entry.is_rvc),
        )
        if predicted is not None:
            _pred_taken, pred_target = predicted
            if pred_target is not None and int(pred_target) == int(target_pc):
                return False
            if bool(_pred_taken) == bool(golden_taken) and pred_target is None:
                return False
        if bool(target_visible_immediately):
            return False
        if self._has_active_wrong_path_episode():
            return False
        self._begin_active_wrong_path_episode_from_queue_cfi(
            queue_index=int(queue_index),
            entry=entry,
            target_pc=int(target_pc),
            queue_redirect=bool(queue_redirect),
        )
        return True

    def _derive_wrong_path_redirect(
        self,
        *,
        queue_index: int,
        queue_entry: QueueInstr,
    ) -> tuple[Optional[dict], Optional[int], Optional[int]]:
        episode = self._active_wrong_path_episode()
        redirect_queue_index: Optional[int] = None
        redirect_entry: Optional[QueueInstr] = None
        redirect_context: Optional[dict] = None
        redirect_target_pc = None if episode is None else episode["target_pc"]
        if redirect_target_pc is None:
            redirect_target_pc = self.current_golden_pc()
        if episode is not None and episode["redirect_context"] is not None:
            redirect_context = dict(episode["redirect_context"])
        else:
            prev_cfi = self._find_preceding_correct_path_cfi(int(queue_index))
            if prev_cfi is not None:
                prev_idx, prev_entry = prev_cfi
                prev_entry_redirects_to_current = (
                    prev_entry.golden_target_pc is not None
                    and int(prev_entry.golden_target_pc) == int(queue_entry.pc)
                )
                if (
                    not bool(queue_entry.is_cfi)
                    or not bool(prev_entry_redirects_to_current)
                    or (
                        redirect_target_pc is not None
                        and self._queue_entry_predicted_target_mismatches(prev_entry, int(redirect_target_pc))
                    )
                ):
                    redirect_queue_index = int(prev_idx)
                    redirect_entry = prev_entry
                    if prev_entry.golden_target_pc is not None:
                        redirect_target_pc = int(prev_entry.golden_target_pc)
            if redirect_entry is None and bool(queue_entry.is_cfi):
                redirect_queue_index = int(queue_index)
                redirect_entry = queue_entry
            if redirect_entry is not None:
                redirect_context = self._build_redirect_context_from_queue_entry(
                    redirect_queue_index,
                    redirect_entry,
                )
            elif self._last_correct_cfi_context is not None and (
                self._recovery_phase_active()
                or not self._has_wrong_path_barrier_before(int(queue_index))
            ):
                if self._redirect_context_ftq_is_stale_for_drive(self._last_correct_cfi_context):
                    self._last_correct_cfi_context = None
                    return None, None, None
                redirect_context = self._remap_redirect_context_queue_index(
                    self._last_correct_cfi_context,
                    reason="derive_wrong_path_redirect",
                )
                if redirect_context.get("golden_target_pc") is not None:
                    redirect_target_pc = int(redirect_context["golden_target_pc"])
            elif (
                int(queue_index) == 0
                and self._last_committed_correct_cfi_context is not None
            ):
                redirect_context = dict(self._last_committed_correct_cfi_context)
                if redirect_context.get("golden_target_pc") is not None:
                    redirect_target_pc = int(redirect_context["golden_target_pc"])
        return redirect_context, (
            None if redirect_target_pc is None else int(redirect_target_pc)
        ), redirect_queue_index

    def _begin_active_wrong_path_episode_for_first_mismatch(
        self,
        *,
        queue_index: int,
        queue_entry: QueueInstr,
        queue_redirect: bool,
    ) -> bool:
        redirect_context, redirect_target_pc, _redirect_queue_index = self._derive_wrong_path_redirect(
            queue_index=int(queue_index),
            queue_entry=queue_entry,
        )
        if redirect_context is not None and redirect_target_pc is not None:
            self._begin_active_wrong_path_episode_from_redirect_context(
                origin_index=int(queue_index),
                target_pc=int(redirect_target_pc),
                redirect_context=redirect_context,
                queue_redirect=bool(queue_redirect),
            )
            return True
        if not bool(queue_redirect):
            self._begin_active_wrong_path_episode(
                origin_index=int(queue_index),
                target_pc=None if redirect_target_pc is None else int(redirect_target_pc),
                redirect_context=None,
                queue_redirect=False,
            )
            return True
        return False

    def _continue_preceding_fetch_fault(self, queue_index: int) -> bool:
        if int(queue_index) <= 0:
            return False
        fault = self._cfvec_queue[int(queue_index) - 1]
        if not fault.exception_marked or fault.path_state != PATH_STATE_WRONG:
            return False
        if sum((int(fault.exception_bits) & (1 << bit)) != 0 for bit, _name in _FETCH_FAULT_BITS) != 1:
            return False
        pending = next(
            (
                evt
                for evt in self.pending_events
                if evt.kind == "redirect"
                and str(evt.payload.get("reason", "")) == "backend_fetch_fault_redirect"
                and int(evt.payload.get("ftq_flag", -1)) == int(fault.ftq_flag)
                and int(evt.payload.get("ftq_value", -1)) == int(fault.ftq_value)
            ),
            None,
        )
        if pending is None:
            return False
        self._begin_active_wrong_path_episode(
            origin_index=int(queue_index) - 1,
            target_pc=int(pending.payload["target_pc"]),
            redirect_context={
                "pc": int(fault.pc),
                "ftq_flag": int(fault.ftq_flag),
                "ftq_value": int(fault.ftq_value),
                "ftq_offset": int(fault.ftq_offset),
                "is_rvc": int(fault.is_rvc),
                "branch_type": 0,
                "ras_action": 0,
                "queue_index": int(queue_index) - 1,
                "queue_context_optional": True,
            },
            queue_redirect=False,
        )
        return True

    def _cfvec_queue_note_mismatch(self, queue_index: int, *, queue_redirect: bool = True) -> None:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        queue_entry = self._cfvec_queue[queue_index]
        queue_entry.golden_match_state = GOLDEN_MATCH_STATE_MISMATCHED
        if not self._has_active_wrong_path_episode():
            queue_entry.path_state = PATH_STATE_WRONG
            queued_redirect = self._begin_active_wrong_path_episode_for_first_mismatch(
                queue_index=int(queue_index),
                queue_entry=queue_entry,
                queue_redirect=bool(queue_redirect),
            )
            if not bool(queue_redirect) and queued_redirect:
                return
            if not queued_redirect:
                if self._continue_preceding_fetch_fault(int(queue_index)):
                    return
                mismatch_target_pc = self.current_golden_pc()
                self._raise_logged_assertion(
                    "first mismatch has no attributable CFI for redirect; "
                    "treat as env-model or DUT bug: "
                    f"queue_index={int(queue_index)} pc=0x{int(queue_entry.pc):x} "
                    f"target_pc={None if mismatch_target_pc is None else hex(int(mismatch_target_pc))}"
                )
            return
        origin_index = self._active_wrong_path_origin_index()
        if origin_index is not None and int(queue_index) >= int(origin_index):
            queue_entry.path_state = PATH_STATE_WRONG
            if self._recovery_phase_active():
                recovery_target_pc = self._current_recovery_target_pc()
                if (
                    bool(queue_redirect)
                    and recovery_target_pc is not None
                    and int(queue_entry.pc) == int(recovery_target_pc)
                ):
                    redirect_context, redirect_target_pc, _ = self._derive_wrong_path_redirect(
                        queue_index=int(queue_index),
                        queue_entry=queue_entry,
                    )
                    if (
                        redirect_context is not None
                        and redirect_target_pc is not None
                        and int(redirect_target_pc) != int(recovery_target_pc)
                    ):
                        self._refresh_active_wrong_path_redirect_cause(
                            origin_index=int(origin_index),
                            target_pc=int(redirect_target_pc),
                            redirect_context=redirect_context,
                            redirect_driven=False,
                        )
                        self._queue_active_wrong_path_redirect()
                return
            if bool(queue_redirect):
                if self._queue_active_wrong_path_redirect():
                    return
                redirect_context, redirect_target_pc, _ = self._derive_wrong_path_redirect(
                    queue_index=int(queue_index),
                    queue_entry=queue_entry,
                )
                if redirect_context is not None and redirect_target_pc is not None:
                    self._refresh_active_wrong_path_redirect_cause(
                        origin_index=int(origin_index),
                        target_pc=int(redirect_target_pc),
                        redirect_context=redirect_context,
                        redirect_driven=False,
                    )
                    self._queue_active_wrong_path_redirect()

    def _queue_entry_should_enqueue_resolve(self, queue_index: int) -> bool:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return False
        entry = self._cfvec_queue[int(queue_index)]
        if not entry.is_cfi:
            return False
        if entry.path_state != PATH_STATE_WRONG:
            return True
        episode = self._active_wrong_path_episode()
        if episode is None:
            return False
        redirect_context = episode["redirect_context"]
        if redirect_context is None or redirect_context.get("queue_index") is None:
            return False
        return int(redirect_context["queue_index"]) == int(queue_index)

    def _cfvec_queue_mark_resolve_state(self, queue_index: Optional[int], resolve_state: str) -> None:
        if queue_index is None:
            return
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        self._cfvec_queue[queue_index].resolve_state = str(resolve_state)
        self._pending_queue_resolve_indices = deque(
            idx for idx in self._pending_queue_resolve_indices if int(idx) != int(queue_index)
        )

    def _requeue_resolve_for_queue_cfi(self, queue_index: int) -> None:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        if any(entry.queue_index is not None and int(entry.queue_index) == int(queue_index) for entry in self._pending_resolves):
            return
        queue_entry = self._cfvec_queue[int(queue_index)]
        if not queue_entry.is_cfi:
            return
        cfi = self._classify_cfi(
            int(queue_entry.instr),
            int(queue_entry.pc),
            bool(queue_entry.pred_taken),
            bool(queue_entry.is_rvc),
        )
        if cfi is None:
            return
        branch_type, ras_action, target, taken = cfi
        golden_entry = None
        if self.golden_trace is not None and queue_entry.golden_index is not None:
            golden_index = int(queue_entry.golden_index)
            if 0 <= golden_index < len(self.golden_trace.entries):
                golden_entry = self.golden_trace.entries[golden_index]
        golden_cfi = self._golden_cfi_outcome(
            golden_entry,
            int(queue_entry.instr),
            int(queue_entry.pc),
            bool(queue_entry.is_rvc),
        )
        mispredict = False
        if golden_cfi is not None:
            golden_taken, golden_target = golden_cfi
            taken = bool(golden_taken)
            if golden_target is not None:
                target = int(golden_target)
            pred_cfi = self._predicted_cfi_outcome(
                int(queue_entry.instr),
                int(queue_entry.pc),
                bool(queue_entry.pred_taken),
                bool(queue_entry.is_rvc),
            )
            if pred_cfi is not None:
                pred_taken_out, pred_target = pred_cfi
                if bool(pred_taken_out) != bool(golden_taken):
                    mispredict = True
                elif bool(golden_taken) and pred_target is not None and golden_target is not None:
                    mispredict = int(pred_target) != int(golden_target)

        ftq_key = (int(queue_entry.ftq_flag) << 6) | (int(queue_entry.ftq_value) & 0x3F)
        start_pc = self._ftq_start_pc_cache.get(
            ftq_key,
            self._ftq_start_pc_by_value.get(
                int(queue_entry.ftq_value),
                (
                    int(queue_entry.pc)
                    - int(queue_entry.ftq_offset) * 2
                    + (0 if bool(queue_entry.is_rvc) else 2)
                ) & 0xFFFFFFFFFFFFFFFF,
            ),
        )
        delay = self._rng.randint(self.resolve_min_delay, self.resolve_max_delay)
        self._pending_resolves.append(
            ResolveEntry(
                ready_cycle=int(self.current_cycle) + int(delay),
                inst_pc=int(queue_entry.pc),
                pc=int(start_pc),
                target=int(target),
                taken=bool(taken),
                mispredict=bool(mispredict),
                ftq_flag=int(queue_entry.ftq_flag),
                ftq_value=int(queue_entry.ftq_value),
                ftq_offset=int(queue_entry.ftq_offset),
                branch_type=int(branch_type),
                ras_action=int(ras_action),
                queued_cycle=int(self.current_cycle),
                is_rvc=bool(queue_entry.is_rvc),
                queue_index=int(queue_index),
            )
        )
        self._recompute_cfi_budgets_from_pending_resolves()

    def _cfvec_queue_mark_committed(self, queue_index: int) -> None:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        queue_entry = self._cfvec_queue[queue_index]
        queue_entry.rob_commit_state = ROB_COMMIT_STATE_COMMITTED

    def _cfvec_queue_mark_recovery_residual(self, queue_index: int) -> None:
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            return
        queue_entry = self._cfvec_queue[queue_index]
        queue_entry.path_state = PATH_STATE_WRONG
        queue_entry.golden_match_state = GOLDEN_MATCH_STATE_MISMATCHED
        if queue_entry.is_cfi:
            self._cfvec_queue_mark_resolve_state(int(queue_index), RESOLVE_STATE_SKIPPED)

    def _coalesce_unknown_suffix_into_wrong_path(self, *, queue_redirect: bool) -> None:
        first_non_correct = self._first_non_correct_queue_index()
        if first_non_correct is None:
            return
        if not self._has_active_wrong_path_episode():
            self._begin_active_wrong_path_episode(
                origin_index=int(first_non_correct),
                target_pc=self._current_recovery_target_pc(),
                redirect_context=self._last_correct_cfi_context,
                queue_redirect=False,
            )
        episode = self._active_wrong_path_episode()
        start_idx = int(episode["origin_index"])
        for idx in range(int(start_idx), len(self._cfvec_queue)):
            entry = self._cfvec_queue[idx]
            if entry.path_state == PATH_STATE_CORRECT:
                continue
            entry.path_state = PATH_STATE_WRONG
            if entry.golden_match_state == GOLDEN_MATCH_STATE_UNKNOWN:
                entry.golden_match_state = GOLDEN_MATCH_STATE_MISMATCHED
            if not bool(queue_redirect) and entry.is_cfi and entry.resolve_state == RESOLVE_STATE_NOT_NEEDED:
                continue

    def _first_non_correct_queue_index(self) -> Optional[int]:
        for idx, entry in enumerate(self._cfvec_queue):
            if entry.path_state != PATH_STATE_CORRECT:
                return int(idx)
        return None

    def _cfvec_queue_recompute_redirect_origin(self) -> None:
        # redirect origin tracks an active mismatch episode that is expected to
        # be recovered by a queued redirect event. Do not infer a new origin
        # from residual wrong-path entries when there is no pending redirect.
        start_idx = self._first_non_correct_queue_index()
        if not any(evt.kind in ("redirect", "fence_i") for evt in self.pending_events):
            if self._active_wrong_path_in_recovery():
                self._remap_active_wrong_path_episode(
                    new_origin_index=(
                        len(self._cfvec_queue)
                        if start_idx is None
                        else int(start_idx)
                    ),
                    reason="recompute_redirect_origin",
                )
                return
            self._clear_active_wrong_path_episode()
            return
        if start_idx is None:
            if self._has_active_wrong_path_episode():
                self._remap_active_wrong_path_episode(
                    new_origin_index=len(self._cfvec_queue),
                    reason="recompute_redirect_origin",
                )
                return
            self._clear_active_wrong_path_episode()
            return
        for idx, entry in enumerate(self._cfvec_queue):
            if int(idx) < int(start_idx):
                continue
            if entry.path_state == PATH_STATE_WRONG:
                self._remap_active_wrong_path_episode(
                    new_origin_index=int(idx),
                    reason="recompute_redirect_origin",
                )
                return
        self._remap_active_wrong_path_episode(
            new_origin_index=int(start_idx),
            reason="recompute_redirect_origin",
        )

    @staticmethod
    def _format_queue_pc_ranges(entries: list[QueueInstr]) -> str:
        if not entries:
            return "none"
        ranges: list[str] = []
        range_start = int(entries[0].pc)
        range_end = int(entries[0].pc)
        range_ftq_flag = int(entries[0].ftq_flag)
        range_ftq_value = int(entries[0].ftq_value)
        for entry in entries[1:]:
            pc = int(entry.pc)
            ftq_flag = int(entry.ftq_flag)
            ftq_value = int(entry.ftq_value)
            if (
                (pc == range_end or pc == range_end + 2 or pc == range_end + 4)
                and ftq_flag == range_ftq_flag
                and ftq_value == range_ftq_value
            ):
                range_end = pc
                continue
            pc_range = f"0x{range_start:x}" if range_start == range_end else f"0x{range_start:x}-0x{range_end:x}"
            ranges.append(f"{pc_range}({range_ftq_flag},{range_ftq_value})")
            range_start = pc
            range_end = pc
            range_ftq_flag = ftq_flag
            range_ftq_value = ftq_value
        pc_range = f"0x{range_start:x}" if range_start == range_end else f"0x{range_start:x}-0x{range_end:x}"
        ranges.append(f"{pc_range}({range_ftq_flag},{range_ftq_value})")
        return ",".join(ranges)

    def _notify_translation_squash(self, entries, redirect: Optional[dict] = None) -> None:
        checker = getattr(self.env, "translation_checker", None)
        if checker is None:
            return
        if redirect is None:
            episode = self._active_wrong_path_episode()
            if episode is None or not episode["redirect_driven"]:
                return
            redirect = episode["redirect_context"]
        if redirect is not None:
            checker.observe_backend_squash(self.current_cycle, entries, redirect=redirect)

    def _cfvec_queue_flush_wrong_path(
        self,
        *,
        keep_open_ftqs: Optional[set[tuple[int, int]]] = None,
        redirect: Optional[dict] = None,
    ) -> Optional[dict]:
        state = self._sync_backend_state()
        episode = self._active_wrong_path_episode()
        origin_index = None if episode is None else episode["origin_index"]
        first_wrong_index = None
        for idx, entry in enumerate(state.cfvec_queue):
            if entry.path_state == PATH_STATE_WRONG:
                first_wrong_index = int(idx)
                break
        if first_wrong_index is not None:
            if origin_index is None:
                origin_index = int(first_wrong_index)
            else:
                origin_index = min(int(origin_index), int(first_wrong_index))
        if origin_index is None:
            return None
        remove_start = max(0, int(origin_index))
        remove_stop = len(state.cfvec_queue)
        removed_entries = list(state.cfvec_queue)[remove_start:remove_stop]
        self._notify_translation_squash(removed_entries, redirect)
        summary = {
            "removed_count": len(removed_entries),
            "queue_index_start": remove_start if removed_entries else -1,
            "queue_index_end": remove_start + len(removed_entries) - 1 if removed_entries else -1,
            "observed_first_pc": int(removed_entries[0].pc) if removed_entries else None,
            "observed_last_pc": int(removed_entries[-1].pc) if removed_entries else None,
            "pc_ranges": self._format_queue_pc_ranges(removed_entries),
        }
        kept = [
            entry
            for idx, entry in enumerate(state.cfvec_queue)
            if int(idx) < int(remove_start) or int(idx) >= int(remove_stop)
        ]
        state.cfvec_queue = deque(kept)
        def _kept_index(old_idx: int) -> Optional[int]:
            if int(old_idx) < int(remove_start):
                return int(old_idx)
            if int(old_idx) >= int(remove_stop):
                return int(old_idx) - (int(remove_stop) - int(remove_start))
            return None
        state.pending_resolves = deque(
            (
                entry
                if entry.queue_index is None
                else replace(entry, queue_index=_kept_index(int(entry.queue_index)))
            )
            for entry in state.pending_resolves
            if entry.queue_index is None or _kept_index(int(entry.queue_index)) is not None
        )
        state.pending_queue_resolve_indices = deque(
            int(new_idx)
            for idx in state.pending_queue_resolve_indices
            if (new_idx := _kept_index(int(idx))) is not None
        )
        last_correct_queue_index_map = {
            int(old_idx): int(new_idx)
            for old_idx in range(len(state.cfvec_queue) + len(removed_entries))
            if (new_idx := _kept_index(int(old_idx))) is not None
        }
        self._apply_backend_state()
        self._remap_last_correct_cfi_context_after_queue_edit(
            last_correct_queue_index_map,
            reason="cfvec_queue_flush_wrong_path",
        )
        removed_ftqs = {
            (int(entry.ftq_flag), int(entry.ftq_value))
            for entry in removed_entries
        }
        if keep_open_ftqs:
            removed_ftqs -= {
                (int(ftq_flag), int(ftq_value))
                for ftq_flag, ftq_value in keep_open_ftqs
            }
        self._cfvec_queue_close_surviving_ftq_spans(removed_ftqs)
        self._redirect_flush_ftq_entries(removed_entries)
        if episode is not None:
            self._set_active_wrong_path_episode(
                origin_index=len(self._cfvec_queue),
                target_pc=episode["target_pc"],
                redirect_context=(
                    self._detach_redirect_context_from_queue(episode["redirect_context"])
                    if bool(episode["redirect_driven"])
                    else episode["redirect_context"]
                ),
                redirect_driven=bool(episode["redirect_driven"]),
                expected_recovery_ftq=episode["expected_recovery_ftq"],
                redirect_driven_cycle=episode["redirect_driven_cycle"],
            )
        else:
            self._clear_active_wrong_path_episode()
        return summary

    def _cfvec_queue_pop_head(self, count: int) -> None:
        pop_count = max(0, int(count))
        if pop_count <= 0:
            return
        prior_episode = self._active_wrong_path_episode()
        queue_index_map = {
            int(old_idx): int(old_idx) - pop_count
            for old_idx in range(pop_count, len(self._cfvec_queue))
        }
        for _ in range(pop_count):
            if not self._cfvec_queue:
                break
            self._cfvec_queue.popleft()
        self._pending_resolves = deque(
            replace(entry, queue_index=(None if entry.queue_index is None else int(entry.queue_index) - pop_count))
            for entry in self._pending_resolves
            if entry.queue_index is None or int(entry.queue_index) >= pop_count
        )
        episode = self._active_wrong_path_episode()
        origin_index = None if episode is None else episode["origin_index"]
        remapped_origin_index = (
            None
            if origin_index is None or int(origin_index) < pop_count
            else int(origin_index) - pop_count
        )
        self._remap_active_wrong_path_episode(
            new_origin_index=remapped_origin_index,
            queue_index_map=queue_index_map,
            reason="cfvec_queue_pop_head",
        )
        self._remap_last_correct_cfi_context_after_queue_edit(
            queue_index_map,
            reason="cfvec_queue_pop_head",
        )
        self._cfvec_queue_recompute_redirect_origin()
        self._restore_active_wrong_path_episode_after_queue_edit(prior_episode)
        self._pending_queue_resolve_indices = deque(
            int(idx) - pop_count
            for idx in self._pending_queue_resolve_indices
            if int(idx) >= pop_count
        )

    def _cfvec_queue_remove_range(self, start: int, stop: int) -> None:
        remove_start = max(0, int(start))
        remove_stop = max(remove_start, int(stop))
        if remove_start >= remove_stop:
            return
        prior_episode = self._active_wrong_path_episode()
        removed_entries = list(self._cfvec_queue)[remove_start:remove_stop]
        self._notify_translation_squash(removed_entries)
        removed_ftqs = {
            (int(entry.ftq_flag), int(entry.ftq_value))
            for entry in removed_entries
        }
        kept_queue: list[QueueInstr] = []
        queue_index_map: dict[int, int] = {}
        for old_idx, entry in enumerate(self._cfvec_queue):
            if remove_start <= int(old_idx) < remove_stop:
                continue
            queue_index_map[int(old_idx)] = len(kept_queue)
            kept_queue.append(entry)
        self._cfvec_queue = deque(kept_queue)
        episode = self._active_wrong_path_episode()
        origin_index = None if episode is None else episode["origin_index"]
        remapped_origin_index = None
        if origin_index is not None:
            remapped_origin_index = queue_index_map.get(int(origin_index))
        self._remap_active_wrong_path_episode(
            new_origin_index=remapped_origin_index,
            queue_index_map=queue_index_map,
            reason="cfvec_queue_remove_range",
        )
        self._remap_last_correct_cfi_context_after_queue_edit(
            queue_index_map,
            reason="cfvec_queue_remove_range",
        )
        self._pending_resolves = deque(
            replace(entry, queue_index=queue_index_map.get(int(entry.queue_index)))
            for entry in self._pending_resolves
            if entry.queue_index is None or int(entry.queue_index) in queue_index_map
        )
        self._pending_queue_resolve_indices = deque(
            int(queue_index_map[int(idx)])
            for idx in self._pending_queue_resolve_indices
            if int(idx) in queue_index_map
        )
        self._cfvec_queue_close_surviving_ftq_spans(removed_ftqs)
        self._cfvec_queue_recompute_redirect_origin()
        self._restore_active_wrong_path_episode_after_queue_edit(prior_episode)

    def _redirect_flush_ftq_entries(self, removed_entries: list[QueueInstr]) -> None:
        if not removed_entries:
            return
        removed_ftqs = {
            (int(entry.ftq_flag), int(entry.ftq_value))
            for entry in removed_entries
        }
        surviving_ftqs = {
            (int(entry.ftq_flag), int(entry.ftq_value))
            for entry in self._cfvec_queue
        }
        flushed_ftqs = removed_ftqs - surviving_ftqs
        flushed_ftqs.update(
            (int(entry.ftq_flag), int(entry.ftq_value))
            for entry in self.ftq_entries
            if (int(entry.ftq_flag), int(entry.ftq_value)) not in surviving_ftqs
        )
        if not flushed_ftqs:
            return
        self.ftq_entries = deque(
            entry
            for entry in self.ftq_entries
            if (int(entry.ftq_flag), int(entry.ftq_value)) not in flushed_ftqs
        )
        if (
            self._current_ftq_entry is not None
            and (
                int(self._current_ftq_entry.ftq_flag),
                int(self._current_ftq_entry.ftq_value),
            ) in flushed_ftqs
        ):
            self._current_ftq_entry = None
            self._current_ftq_seen_packets.clear()
            self._current_ftq_max_offset = -1

    def _apply_recovery_if_target_queued(self) -> None:
        target_pc = self._current_recovery_target_pc()
        if target_pc is None:
            return
        target_pc = int(target_pc)
        queue_start = max(
            0,
            min(
                len(self._cfvec_queue),
                int(self._current_recovery_queue_start()),
            ),
        )
        target_idx = next(
            (
                idx
                for idx, entry in enumerate(self._cfvec_queue)
                if (
                    int(idx) >= int(queue_start)
                    and self._queue_entry_matches_recovery_target(entry, int(target_pc))
                )
            ),
            None,
        )
        if target_idx is None:
            return
        target_entry = self._cfvec_queue[int(target_idx)]
        self._recovery_commit_block_ftq = (
            int(target_entry.ftq_flag),
            int(target_entry.ftq_value),
        )
        self._recovery_commit_block_cycle = int(self.current_cycle)
        have_prior_commit = bool(
            int(self.commit_count) > 0
            or int(self.commit_ptr_flag) != 0
            or int(self.commit_ptr_value) != 0
            or bool(self._reuse_commit_ptr_once)
        )
        if have_prior_commit and not bool(self._reuse_commit_ptr_once):
            target_rank = self._ftq_ptr_rank_after_commit(
                int(target_entry.ftq_flag),
                int(target_entry.ftq_value),
            )
            if int(target_rank) == 0 or int(target_rank) >= int(self.ftq_size):
                raise AssertionError(
                    "recovery target selected stale committed FTQ: "
                    f"target_pc=0x{int(target_pc):x} "
                    f"target_ftq=({int(target_entry.ftq_flag)},{int(target_entry.ftq_value)}) "
                    f"commit_ptr=({int(self.commit_ptr_flag)},{int(self.commit_ptr_value)})"
                )
        suffix_stop = int(target_idx) + 1
        for idx in range(int(target_idx) + 1, len(self._cfvec_queue)):
            if self._cfvec_queue[idx].path_state != PATH_STATE_WRONG:
                continue
            suffix_stop = int(idx) + 1
        prefix_removed_entries = list(self._cfvec_queue)[int(queue_start):int(target_idx)]
        suffix_removed_entries = list(self._cfvec_queue)[int(target_idx) + 1:int(suffix_stop)]
        removed_entries = prefix_removed_entries + suffix_removed_entries
        if int(suffix_stop) > int(target_idx) + 1:
            self._cfvec_queue_remove_range(int(target_idx) + 1, int(suffix_stop))
        if int(target_idx) > int(queue_start):
            self._cfvec_queue_remove_range(int(queue_start), int(target_idx))
        if removed_entries:
            self._redirect_flush_ftq_entries(removed_entries)
        # Release the kept suffix from the previous wrong-path episode so it
        # can be replayed against golden from the recovery target onward.
        for idx in range(int(queue_start), len(self._cfvec_queue)):
            entry = self._cfvec_queue[idx]
            if entry.path_state == PATH_STATE_WRONG:
                entry.path_state = PATH_STATE_UNKNOWN
                entry.golden_match_state = GOLDEN_MATCH_STATE_UNKNOWN
                if entry.is_cfi and entry.resolve_state == RESOLVE_STATE_SKIPPED:
                    entry.resolve_state = RESOLVE_STATE_PENDING
                    if int(idx) not in self._pending_queue_resolve_indices:
                        self._pending_queue_resolve_indices.append(int(idx))
                    self._requeue_resolve_for_queue_cfi(int(idx))
        if removed_entries:
            self.logger.info(
                "redirect recovery flush: target=0x%x removed=%d queue_idx=[%d,%d] queue_pc_ranges=%s",
                int(target_pc),
                int(len(removed_entries)),
                int(queue_start),
                int(suffix_stop) - 1,
                self._format_queue_pc_ranges(removed_entries),
            )
        remaining_wrong_index = self._first_non_correct_queue_index()
        if remaining_wrong_index is not None and any(
            entry.path_state == PATH_STATE_WRONG for entry in self._cfvec_queue
        ):
            self._remap_active_wrong_path_episode(
                new_origin_index=int(remaining_wrong_index),
                reason="apply_recovery_if_target_queued",
            )
        else:
            self._clear_active_wrong_path_episode()
        self._drop_pending_redirects_for_target(int(target_pc))
        self._replay_golden_matches_from_queue_head()

    def _flush_recovery_residuals_if_target_not_queued(self) -> None:
        episode = self._active_wrong_path_episode()
        target_pc = self._current_recovery_target_pc()
        if episode is None or target_pc is None:
            return
        queue_start = max(
            0,
            min(
                len(self._cfvec_queue),
                int(self._current_recovery_queue_start()),
            ),
        )
        if queue_start >= len(self._cfvec_queue):
            return
        target_idx = next(
            (
                idx
                for idx, entry in enumerate(self._cfvec_queue)
                if (
                    int(idx) >= int(queue_start)
                    and self._queue_entry_matches_recovery_target(entry, int(target_pc))
                )
            ),
            None,
        )
        if target_idx is None:
            return

    def _cfvec_queue_close_current_ftq_span(self, ftq_flag: int, ftq_value: int) -> None:
        for entry in reversed(self._cfvec_queue):
            if int(entry.ftq_flag) != int(ftq_flag) or int(entry.ftq_value) != int(ftq_value):
                continue
            entry.is_last_in_entry = True
            return

    def _cfvec_queue_close_surviving_ftq_spans(
        self,
        ftq_keys: set[tuple[int, int]],
    ) -> None:
        for ftq_flag, ftq_value in ftq_keys:
            if not self._cfvec_queue_has_ftq(int(ftq_flag), int(ftq_value)):
                continue
            self._cfvec_queue_close_current_ftq_span(int(ftq_flag), int(ftq_value))

    def _clear_cfvec_queue_state(self) -> None:
        self._cfvec_queue.clear()
        self._clear_active_wrong_path_episode()
        self._last_driven_redirect_signature = None
        self._last_driven_redirect_cycle = None
        self._skip_cfvec_until_cycle = None
        self._pending_queue_resolve_indices.clear()
        self._last_correct_cfi_context = None
        self._last_committed_correct_cfi_context = None

    @staticmethod
    def _redirect_reuses_same_ftq_slot(ftq_offset: int, is_rvc: bool) -> bool:
        return BackendState.redirect_reuses_same_ftq_slot(ftq_offset, is_rvc)

    def _ftq_ptr_rank_after_commit(self, flag: int, value: int) -> int:
        return self._sync_backend_state().ftq_ptr_rank_after_commit(flag, value)

    def _ftq_ptr_survives_redirect(self, flag: int, value: int, redirect_rank: int, flush_itself: bool) -> bool:
        return self._sync_backend_state().ftq_ptr_survives_redirect(flag, value, redirect_rank, flush_itself)

    @staticmethod
    def _same_entry_offset_survives(ftq_offset: int, redirect_offset: int, flush_itself: bool) -> bool:
        return BackendState.same_entry_offset_survives(ftq_offset, redirect_offset, flush_itself)

    def _pending_event_survives_redirect(
        self,
        evt: BackendEvent,
        redirect_flag: int,
        redirect_value: int,
        redirect_offset: int,
        redirect_rank: int,
        flush_itself: bool,
        keep_cycle: int,
    ) -> bool:
        return self._sync_backend_state().pending_event_survives_redirect(
            evt,
            redirect_flag,
            redirect_value,
            redirect_offset,
            redirect_rank,
            flush_itself,
            keep_cycle,
        )

    def _pending_python_fetch_fault(self) -> Optional[QueueInstr]:
        # Without a trace, the testcase owns trap recovery. Source-bound
        # flushes and reset remove the fault from the accepted cfVec queue.
        if self.golden_trace is None:
            for entry in self._cfvec_queue:
                if entry.exception_bits & _FETCH_FAULT_MASK and entry.path_state == PATH_STATE_CORRECT:
                    return entry
        return None

    def _find_next_commitable_entry(self) -> Optional[FtqEntry]:
        if self.golden_trace is not None and self._cfvec_queue:
            return None
        state = self._sync_backend_state()
        candidate = state.find_next_commitable_entry(
            golden_trace_attached=self.golden_trace is not None,
        )
        # The hardware commit input is a frontier. Cross an empty resend
        # slot only when its immediate successor is the oldest ready entry.
        if (
            candidate is None
            and self.golden_trace is None
            and self._empty_uncache_ftqs
            and state.commit_count > 0
            and not state.reuse_commit_ptr_once
            and state.pending_level0_target_ftq is None
            and state.ftq_entries
        ):
            gap = state.increment_ftq_ptr(state.commit_ptr_flag, state.commit_ptr_value)
            oldest = state.ftq_entries[0]
            if (
                gap in self._empty_uncache_ftqs
                and not state.has_seen_ftq_ptr(*gap)
                and not any((entry.ftq_flag, entry.ftq_value) == gap for entry in state.pending_resolves)
                and (oldest.ftq_flag, oldest.ftq_value) == state.increment_ftq_ptr(*gap)
                and state.ftq_entry_is_ready_to_commit(oldest, golden_trace_attached=False)
            ):
                candidate = oldest
        self._apply_backend_state()
        return candidate

    def _pending_redirect_blocks_commit(self, ftq_flag: int, ftq_value: int) -> bool:
        candidate_rank = int(self._ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value)))
        if candidate_rank <= 0 or candidate_rank >= int(self.ftq_size):
            return False
        for evt in self.pending_events:
            if evt.kind != "redirect":
                continue
            payload = evt.payload
            if "ftq_flag" not in payload or "ftq_value" not in payload:
                continue
            pending_rank = int(
                self._ftq_ptr_rank_after_commit(
                    int(payload.get("ftq_flag", -1)),
                    int(payload.get("ftq_value", -1)),
                )
            )
            if pending_rank < 0 or pending_rank >= int(self.ftq_size):
                continue
            if pending_rank == 0:
                return True
            if pending_rank <= candidate_rank:
                return True
        return False

    def _active_redirect_context_blocks_commit(self, ftq_flag: int, ftq_value: int) -> bool:
        episode = self._active_wrong_path_episode()
        if episode is None or not bool(episode["redirect_driven"]):
            return False
        if self._wrong_path_target_is_mmio(episode):
            return False
        redirect_context = episode["redirect_context"]
        if redirect_context is None:
            return False
        candidate_rank = int(self._ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value)))
        if candidate_rank <= 0 or candidate_rank >= int(self.ftq_size):
            return False
        context_rank = int(
            self._ftq_ptr_rank_after_commit(
                int(redirect_context.get("ftq_flag", -1)),
                int(redirect_context.get("ftq_value", -1)),
            )
        )
        if context_rank < 0 or context_rank >= int(self.ftq_size):
            return False
        if context_rank == 0:
            return False
        return context_rank < candidate_rank

    def _pending_target_redirect_blocks_commit(self, ftq_flag: int, ftq_value: int) -> bool:
        if (
            self.golden_trace is None
            or not self._recovery_phase_active()
        ):
            return False
        candidate_rank = int(self._ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value)))
        pending_rank = self._pending_level0_target_rank()
        if candidate_rank <= 0 or candidate_rank >= int(self.ftq_size):
            return False
        if pending_rank is None:
            return False
        if self._candidate_is_pending_level0_target(int(ftq_flag), int(ftq_value)):
            return False
        return candidate_rank >= int(pending_rank)

    def _mark_ftq_redirect_pending(self, ftq_flag: int, ftq_value: int) -> None:
        if (
            self._current_ftq_entry is not None
            and self._ftq_entry_matches(self._current_ftq_entry, int(ftq_flag), int(ftq_value))
        ):
            self._current_ftq_entry.has_redirect = True
        for entry in self.ftq_entries:
            if not self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value)):
                continue
            entry.has_redirect = True

    def _clear_ftq_redirect_pending(self, ftq_flag: int, ftq_value: int) -> None:
        if (
            self._current_ftq_entry is not None
            and self._ftq_entry_matches(self._current_ftq_entry, int(ftq_flag), int(ftq_value))
        ):
            self._current_ftq_entry.has_redirect = False
        for entry in self.ftq_entries:
            if not self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value)):
                continue
            entry.has_redirect = False

    def _seal_current_ftq_entry(self, *, observed_last_in_entry: bool = False) -> None:
        sealed_ftq = (
            None
            if self._current_ftq_entry is None
            else (
                int(self._current_ftq_entry.ftq_flag),
                int(self._current_ftq_entry.ftq_value),
                bool(self._current_ftq_entry.observed_last_in_entry or observed_last_in_entry),
            )
        )
        self._sync_backend_state().seal_current_ftq_entry(
            observed_last_in_entry=bool(observed_last_in_entry)
        )
        self._apply_backend_state()
        if (
            sealed_ftq is not None
            and self._candidate_is_pending_level0_target(int(sealed_ftq[0]), int(sealed_ftq[1]))
            and bool(sealed_ftq[2])
            and self._current_ftq_observed_pending_target_pc
        ):
            self._clear_pending_level0_target_ftq()
        else:
            self._current_ftq_observed_pending_target_pc = False
        self._current_ftq_max_offset = -1

    def bind(self, dut) -> None:
        self.dut = dut
        self.bind_interfaces(
            to_ftq_if=bind_bundle_optional(BackendToFtqBundle, dut),
            cfvec_if=bind_bundle_optional(BackendCfVecBundle, dut),
            from_ftq_if=bind_bundle_optional(BackendFromFtqBundle, dut),
            to_ibuf_if=bind_bundle_optional(BackendToIBufBundle, dut),
            status_if=bind_bundle_optional(BackendStatusBundle, dut),
            wfi_if=bind_bundle_optional(BackendWfiBundle, dut),
            fencei_signal=getattr(dut, "io_fencei", None),
        )

    @staticmethod
    def _read(signal, default: int = 0) -> int:
        try:
            value = getattr(signal, "value", None)
            return default if value is None else int(value)
        except Exception:
            return default

    def bind_interfaces(
        self,
        *,
        to_ftq_if,
        cfvec_if,
        from_ftq_if,
        to_ibuf_if,
        status_if,
        wfi_if,
        fencei_signal=None,
    ) -> None:
        self.to_ftq_if = to_ftq_if
        self.cfvec_if = cfvec_if
        self.from_ftq_if = from_ftq_if
        self.to_ibuf_if = to_ibuf_if
        self.status_if = status_if
        self.wfi_if = wfi_if
        self.fencei_signal = fencei_signal

    def attach_env(self, env) -> None:
        self.env = env

    def attach_monitor(self, monitor) -> None:
        self.monitor = monitor

    def attach_branch_checker(self, checker) -> None:
        self.branch_checker = checker

    def set_event_sink(self, sink: Optional[Callable[[Dict], None]]) -> None:
        self.event_sink = sink

    def current_golden_cursor(self) -> Optional[int]:
        trace = self.golden_trace
        if trace is None:
            return None
        return int(trace.cursor)

    def _raise_logged_assertion(self, message: str) -> None:
        cursor = self.current_golden_cursor()
        full_message = (
            f"{str(message)} cycle={int(self.current_cycle)} "
            f"cursor={'None' if cursor is None else int(cursor)}"
        )
        self.logger.error(full_message)
        raise AssertionError(full_message)

    def current_golden_pc(self) -> Optional[int]:
        trace = self.golden_trace
        if trace is None:
            return None
        cur = trace.peek()
        if cur is None:
            return None
        return int(cur.pc)

    def current_cycle_start_golden_pc(self) -> Optional[int]:
        if self._cycle_start_golden_pc is None:
            return self.current_golden_pc()
        return int(self._cycle_start_golden_pc)

    def current_cycle_start_golden_window(self, count: int) -> list[int]:
        trace = self.golden_trace
        if trace is None or self._cycle_start_golden_cursor is None or count <= 0:
            return []
        start = int(self._cycle_start_golden_cursor)
        stop = min(len(trace.entries), start + int(count))
        return [int(trace.entries[idx].pc) for idx in range(start, stop)]

    def resync_golden_cursor_to_pc(self, pc: int, *, max_ahead: int = 512) -> bool:
        trace = self.golden_trace
        if trace is None:
            return False
        start = int(trace.cursor)
        stop = min(len(trace.entries), start + max(1, int(max_ahead)))
        matches = [
            idx
            for idx in range(start, stop)
            if int(trace.entries[idx].pc) == int(pc)
        ]
        if len(matches) != 1:
            return False
        trace.reset(int(matches[0]))
        self._cycle_start_golden_cursor = int(matches[0])
        self._cycle_start_golden_pc = int(pc)
        self.logger.info(
            "golden cursor resynced to observed pc: pc=0x%x cursor=%d old_cursor=%d",
            int(pc),
            int(matches[0]),
            int(start),
        )
        return True

    def begin_cycle(self, cycle: int) -> None:
        self._hardware_reset_active = False
        self.current_cycle = int(cycle)
        self._cfvec_cycle_snapshot = None
        self._cfvec_snapshot_pc_cache.clear()
        self._cycle_start_golden_cursor = None if self.golden_trace is None else int(self.golden_trace.cursor)
        self._cycle_start_golden_pc = self.current_golden_pc()
        self._planned_commit_apply = None

    def note_dut_redirect_observed(self, cycle: int) -> None:
        skip_until = int(cycle) + 1
        if self._skip_cfvec_until_cycle is None:
            self._skip_cfvec_until_cycle = skip_until
            return
        self._skip_cfvec_until_cycle = max(int(self._skip_cfvec_until_cycle), skip_until)

    def consume_backend_observation(self, observation: BackendObservationSnapshot) -> None:
        self._last_observation = observation
        self._update_ftq_start_pc_cache(observation)
        if self._empty_uncache_ftqs and observation.from_ftq_wen:
            index = int(observation.from_ftq_ftq_idx) % self.ftq_size
            self._empty_uncache_ftqs.discard((0, index))
            self._empty_uncache_ftqs.discard((1, index))
        empty_ftq = observation.empty_uncache_ftq
        if self.golden_trace is None and empty_ftq is not None:
            if 0 < self._ftq_ptr_rank_after_commit(*empty_ftq) <= self.ftq_size:
                self._empty_uncache_ftqs.add(empty_ftq)

    def current_frontend_observation(self) -> BackendObservationSnapshot:
        return self._last_observation

    def _cfvec_uses_uncache_fetch(self, pc: int) -> bool:
        physical_pc = int(pc)
        pbmt = 0
        page_table = getattr(self.env, "page_table", None)
        if page_table is not None:
            translate_kwargs = {"priv_imode": int(self._last_observation.priv_imode)}
            if page_table.mode == "bare":
                oracle = getattr(self.env, "translation_oracle", None)
                active = oracle.get_active() if oracle is not None else None
                if active is not None and int(active["expected_ptw_request"]["s2xlate"]) == 2:
                    translate_kwargs["s2xlate"] = 2
            physical_pc, ok, metadata = page_table.translate(int(pc), **translate_kwargs)
            if not ok:
                return False
            # TLB gives nonzero stage-1 PBMT priority over stage-2 PBMT.
            pbmt = int(metadata.get("stage1_pbmt", 0)) or int(metadata.get("stage2_pbmt", 0))
        if pbmt in (1, 2):
            return True
        pma_cacheable_for_addr = getattr(self.env, "pma_cacheable_for_addr", None)
        if callable(pma_cacheable_for_addr):
            cacheable = pma_cacheable_for_addr(int(physical_pc))
            if cacheable is not None:
                return not bool(cacheable)
        memory = getattr(self.env, "memory", None)
        if memory is None:
            return False
        is_mmio = getattr(memory, "is_mmio", None)
        if callable(is_mmio):
            return bool(is_mmio(int(physical_pc)))
        return any(
            int(start) <= int(physical_pc) <= int(end)
            for start, end in getattr(memory, "mmio_ranges", ())
        )

    def accept_cfvec_snapshot(self, snapshot: CfVecCycleSnapshot) -> None:
        if int(snapshot.cycle) != int(self.current_cycle):
            raise AssertionError("BackendModel received a stale cfVec snapshot")
        self._cfvec_cycle_snapshot = snapshot
        self._cfvec_snapshot_pc_cache.clear()

    def _bound_backend_agent(self) -> BackendAgent:
        assert self.to_ftq_if is not None
        assert self.to_ibuf_if is not None
        assert self.status_if is not None
        assert self.wfi_if is not None
        agent = BackendAgent()
        agent.bind(
            to_ftq_if=self.to_ftq_if,
            to_ibuf_if=self.to_ibuf_if,
            status_if=self.status_if,
            wfi_if=self.wfi_if,
            fencei_signal=self.fencei_signal,
        )
        return agent

    def set_golden_trace(self, trace: Optional[GoldenTrace], *, start_cursor: int = 0) -> None:
        self.golden_trace = trace
        self.vtype_checker = (
            VTypeChecker.from_golden_trace(trace, start_cursor=start_cursor)
            if trace is not None and any(entry.vtype_after is not None for entry in trace.entries)
            else None
        )
        self._clear_active_wrong_path_episode()
        self._last_correct_cfi_context = None
        self._cycle_start_golden_pc = None
        self._cycle_start_golden_cursor = None
        if self.golden_trace is not None:
            self.set_backend_mode("auto_bin")
            self.resolve_min_delay = _GOLDEN_TRACE_RESOLVE_MIN_DELAY
            self.resolve_max_delay = _GOLDEN_TRACE_RESOLVE_MAX_DELAY
            self.golden_trace.reset(int(start_cursor))
            self._cycle_start_golden_cursor = int(start_cursor)
            self.logger.info(
                "golden trace attached: start_index=%d entries=%d",
                int(start_cursor),
                len(self.golden_trace.entries),
            )
        else:
            self.resolve_min_delay = int(self._default_resolve_min_delay)
            self.resolve_max_delay = int(self._default_resolve_max_delay)
            self.logger.info("golden trace detached")

    def set_backend_mode(self, mode: str) -> None:
        normalized = str(mode).strip().lower()
        if normalized not in {"auto_bin", "auto_python", "manual_python"}:
            raise ValueError(
                f"unsupported backend mode: {mode}; expected auto_bin, auto_python, manual_python"
            )
        self.backend_mode = normalized
        self._explicit_injection_enabled = normalized != "auto_bin"
        self._explicit_injection_block_reason = (
            "auto_bin mode uses automatic golden-trace policy"
            if normalized == "auto_bin"
            else ""
        )
        self.logger.info("backend mode set: %s", normalized)

    def _publish(self, event_type: str, payload: Dict, level: str = "INFO") -> None:
        if self.event_sink is None:
            return
        self.event_sink(
            {
                "type": event_type,
                "source": "backend_model",
                "cycle": int(self.current_cycle),
                "level": level,
                "payload": payload,
            }
        )

    def set_can_accept(self, value: int) -> None:
        self.can_accept = 1 if int(value) else 0
        self.logger.info("backend can_accept=%d", self.can_accept)
        self._publish("backend.can_accept", {"value": self.can_accept}, level="DEBUG")
    def release_commit_ready_holds(
        self, *, min_delay: int = 3, max_delay: int = 10,
    ) -> int:
        """Release an explicit test-only commit hold across the live FTQ epoch.

        Tests use long commit delays to hold a particular in-flight FTQ entry
        across a redirect. Because the resulting ``commit_ready_cycle`` is
        absolute, restoring delay configuration alone cannot release entries
        that were already sampled. This method deliberately clamps those active
        timers to the current cycle after the frozen proof has completed.
        """
        self.commit_min_delay = int(min_delay)
        self.commit_max_delay = int(max_delay)
        if self.commit_max_delay < self.commit_min_delay:
            raise ValueError("commit_max_delay must be >= commit_min_delay")
        now = int(self.current_cycle)
        released = 0
        entries = list(self.ftq_entries)
        if self._current_ftq_entry is not None:
            entries.append(self._current_ftq_entry)
        seen: set[int] = set()
        for entry in entries:
            identity = id(entry)
            if identity in seen:
                continue
            seen.add(identity)
            if int(entry.commit_ready_cycle) > now:
                entry.commit_ready_cycle = now
                released += 1
        self.logger.info(
            "commit holds released: entries=%d current_cycle=%d min_delay=%d max_delay=%d",
            released, now, self.commit_min_delay, self.commit_max_delay,
        )
        return released


    def live_ftq_identities(self) -> tuple[dict, ...]:
        """Snapshot observed, uncommitted instructions with authoritative FTQ start PCs."""
        identities = []
        for entry in self._cfvec_queue:
            if entry.path_state == PATH_STATE_WRONG or self._ftq_ptr_is_stale_relative_to_commit(entry.ftq_flag, entry.ftq_value):
                continue
            key = (int(entry.ftq_flag) << 6) | int(entry.ftq_value)
            start_pc = self._ftq_start_pc_cache.get(key)
            if start_pc is None:
                continue
            cfi = self._classify_cfi(
                int(entry.instr), int(entry.pc), bool(entry.pred_taken), bool(entry.is_rvc)
            )
            identities.append({
                "inst_pc": int(entry.pc), "start_pc": int(start_pc),
                "ftq_flag": int(entry.ftq_flag), "ftq_value": int(entry.ftq_value),
                "ftq_offset": int(entry.ftq_offset), "is_rvc": int(entry.is_rvc),
                "instr": int(entry.instr), "is_cfi": cfi is not None,
                "actual_target": None if cfi is None else int(cfi[2]),
                "branch_type": None if cfi is None else int(cfi[0]),
                "ras_action": None if cfi is None else int(cfi[1]),
                "observed_cycle": int(entry.cycle),
            })
        return tuple(identities)

    def queue_directed_resolve(self, identity: dict, *, target: int, branch_type: int = 3,
                               ras_action: int = 0, taken: bool = True, mispredict: bool = True) -> ResolveEntry:
        """Queue immediate synthetic predictor training on a currently live identity.

        This is a directed testbench resolve, not proof of a naturally executed
        branch. The normal backend agent drives the real resolve interface.
        Delay is deliberately unsupported so a captured identity cannot expire
        while waiting for a future stimulus window.
        """
        self._assert_explicit_injection_allowed("resolve")
        if self.golden_trace is not None:
            raise AssertionError("directed predictor training requires a non-golden test")
        if identity not in self.live_ftq_identities():
            raise AssertionError("directed resolve identity is stale or lacks authoritative startPc")
        if int(target) < 0 or int(target) & 1 or not 0 <= int(branch_type) <= 3 or not 0 <= int(ras_action) <= 3:
            raise ValueError("invalid directed resolve target or CFI attributes")
        if not bool(identity.get("is_cfi")):
            raise AssertionError("directed resolve identity is not a decoded CFI")
        if identity.get("actual_target") is not None and int(target) != int(identity["actual_target"]):
            raise AssertionError("directed resolve target must match decoded CFI target")
        branch_type = int(identity.get("branch_type", branch_type))
        ras_action = int(identity.get("ras_action", ras_action))
        entry = ResolveEntry(
            ready_cycle=int(self.current_cycle), queued_cycle=int(self.current_cycle),
            inst_pc=int(identity["inst_pc"]), pc=int(identity["start_pc"]), target=int(target),
            taken=bool(taken), mispredict=bool(mispredict),
            ftq_flag=int(identity["ftq_flag"]), ftq_value=int(identity["ftq_value"]),
            ftq_offset=int(identity["ftq_offset"]), is_rvc=bool(identity["is_rvc"]),
            branch_type=int(branch_type), ras_action=int(ras_action), queue_index=None,
        )
        self._pending_resolves.append(entry)
        self._recompute_cfi_budgets_from_pending_resolves()
        self._publish("backend.directed_resolve_queued", {**identity, "target": int(target),
                      "branch_type": int(branch_type), "synthetic_training": True})
        return entry

    def set_wfi_req(self, value: int) -> None:
        self.wfi_req = 1 if int(value) else 0
        self.logger.info("backend wfi_req=%d", self.wfi_req)
        self._publish("backend.wfi_req", {"value": self.wfi_req}, level="DEBUG")

    def set_explicit_injection_enabled(self, enabled: bool, reason: str = "") -> None:
        self._explicit_injection_enabled = bool(enabled)
        self._explicit_injection_block_reason = "" if bool(enabled) else str(reason)

    def _assert_explicit_injection_allowed(self, kind: str) -> None:
        if self._explicit_injection_enabled:
            return
        reason = str(self._explicit_injection_block_reason or "explicit injection disabled")
        raise AssertionError(f"{str(kind)} injection is disabled: {reason}")

    def _emit_event(self, kind: str, payload: dict) -> None:
        item = {"cycle": self.current_cycle, "kind": kind, **payload}
        self.last_events.append(item)
        self._publish(f"backend.{kind}", item, level="DEBUG")

    def _has_pending_redirect_for_ftq(self, ftq_flag: int, ftq_value: int) -> bool:
        for evt in self.pending_events:
            if evt.kind != "redirect":
                continue
            payload = evt.payload if isinstance(evt.payload, dict) else {}
            if "ftq_flag" not in payload or "ftq_value" not in payload:
                continue
            if (
                int(payload.get("ftq_flag", -1)) == int(ftq_flag)
                and int(payload.get("ftq_value", -1)) == int(ftq_value)
            ):
                return True
        return False

    def _target_observed_since(self, target_pc: int, start_cycle: int) -> bool:
        if self.monitor is None:
            return False
        for obs in reversed(self.monitor.observations):
            if int(obs.cycle) < int(start_cycle):
                break
            if int(obs.pc) == int(target_pc):
                return True
        return False

    def _target_path_progressed_since(self, target_pc: int, start_cycle: int) -> bool:
        if self.monitor is None:
            return False
        saw_target = False
        for obs in self.monitor.observations:
            if int(obs.cycle) < int(start_cycle):
                continue
            if not saw_target:
                if int(obs.pc) == int(target_pc):
                    saw_target = True
                continue
            if int(obs.pc) != int(target_pc):
                return True
        return False

    def _resolve_target_path_state(
        self,
        entry: ResolveEntry,
    ) -> tuple[bool, bool, bool, bool, bool]:
        if entry.queue_index is None:
            return False, False, False, False, False
        queue_index = int(entry.queue_index)
        if queue_index < 0 or queue_index >= len(self._cfvec_queue):
            raise AssertionError(
                "pending resolve queue index is out of range: "
                f"queue_index={queue_index} queue_size={len(self._cfvec_queue)}"
            )
        source = self._cfvec_queue[queue_index]
        identity_mismatches = []
        for field, actual, expected in (
            ("pc", source.pc, entry.inst_pc),
            ("ftq_flag", source.ftq_flag, entry.ftq_flag),
            ("ftq_value", source.ftq_value, entry.ftq_value),
            ("ftq_offset", source.ftq_offset, entry.ftq_offset),
        ):
            if int(actual) != int(expected):
                identity_mismatches.append(f"{field}={int(actual)} expected={int(expected)}")
        if not bool(source.is_cfi):
            identity_mismatches.append("is_cfi=0 expected=1")
        if identity_mismatches:
            raise AssertionError(
                "pending resolve queue entry identity mismatch: "
                f"queue_index={queue_index} " + " ".join(identity_mismatches)
            )

        golden_target_pc = None
        golden_successor_pc = None
        if (
            int(entry.branch_type) == 3
            and self.golden_trace is not None
            and source.golden_index is not None
        ):
            golden_index = int(source.golden_index)
            trace_entries = self.golden_trace.entries
            if 0 <= golden_index and golden_index + 2 < len(trace_entries):
                golden_entry = trace_entries[golden_index]
                if getattr(golden_entry, "target_pc", None) is not None:
                    golden_target_pc = int(trace_entries[golden_index + 1].pc)
                    golden_successor_pc = int(trace_entries[golden_index + 2].pc)

        target_pc = int(entry.target)
        queued_cycle = int(entry.queued_cycle)
        target_seen_after_issue = False
        target_path_progressed_after_issue = False
        target_seen_after_cycle = False
        target_path_progressed_after_cycle = False
        golden_target_seen_after_issue = False
        golden_successor_progressed_after_issue = False

        for queue_entry in islice(self._cfvec_queue, queue_index + 1, None):
            pc = int(queue_entry.pc)
            if not target_seen_after_issue:
                target_seen_after_issue = pc == target_pc
            elif pc != target_pc:
                target_path_progressed_after_issue = True

            if int(queue_entry.cycle) > queued_cycle:
                if not target_seen_after_cycle:
                    target_seen_after_cycle = pc == target_pc
                elif pc != target_pc:
                    target_path_progressed_after_cycle = True

            if golden_target_pc is not None and golden_successor_pc is not None:
                if not golden_target_seen_after_issue:
                    golden_target_seen_after_issue = pc == golden_target_pc
                elif pc == golden_successor_pc:
                    golden_successor_progressed_after_issue = True

        return (
            target_seen_after_issue,
            target_path_progressed_after_issue,
            target_seen_after_cycle,
            target_path_progressed_after_cycle,
            golden_successor_progressed_after_issue,
        )

    def _queue_redirect_event(
        self,
        target_pc: int,
        reason: str,
        delay_cycles: Optional[int] = None,
        flush_on_drive: bool = False,
        payload_extra: Optional[Dict] = None,
        allow_subminimum_delay: bool = False,
    ) -> None:
        if delay_cycles is None:
            effective_delay = self._sample_redirect_delay()
        else:
            effective_delay = (
                0
                if int(delay_cycles) <= 0
                else (
                    int(delay_cycles)
                    if allow_subminimum_delay
                    else self._clamp_backend_delay(delay_cycles)
                )
            )
        ready_cycle = self.current_cycle + effective_delay
        from_pc = int(target_pc)
        if self.monitor is not None and self.monitor.observations:
            from_pc = int(self.monitor.observations[-1].pc)
        payload = {
            "target_pc": int(target_pc),
            "reason": str(reason),
            "flush_on_drive": bool(flush_on_drive),
            "queued_cycle": int(self.current_cycle),
        }
        if payload_extra:
            payload.update(payload_extra)
        ahead_keys = {"ftq_idx_ahead_flag", "ftq_idx_ahead_value"} & set(payload)
        if ahead_keys and ahead_keys != {"ftq_idx_ahead_flag", "ftq_idx_ahead_value"}:
            raise ValueError("ftqIdxAhead requires both flag and value")
        if ahead_keys:
            if "ftq_flag" not in payload or "ftq_value" not in payload:
                raise ValueError("ftqIdxAhead requires explicit redirect FTQ flag/value")
            if any(payload[key] is None for key in ("ftq_idx_ahead_flag", "ftq_idx_ahead_value")):
                raise ValueError("ftqIdxAhead flag and value cannot be None")
            if int(ready_cycle) <= int(self.current_cycle):
                raise ValueError("ftqIdxAhead requires redirect ready at least one cycle later")
            ahead_flag = int(payload["ftq_idx_ahead_flag"])
            ahead_value = int(payload["ftq_idx_ahead_value"])
            if ahead_flag not in (0, 1):
                raise ValueError("ftqIdxAhead flag must be 0 or 1")
            if not 0 <= ahead_value < int(self.ftq_size):
                raise ValueError(f"ftqIdxAhead value must be within [0, {int(self.ftq_size) - 1}]")
        if "ftq_flag" in payload and "ftq_value" in payload:
            self._assert_redirect_ftq_not_committed(
                int(payload["ftq_flag"]),
                int(payload["ftq_value"]),
                target_pc=int(target_pc),
                reason=str(reason),
                source="queue_redirect_event",
            )
        if not bool(payload.get("source_bound", False)) and any(
            evt.kind == "redirect"
            and bool(evt.payload.get("source_bound", False))
            and str(evt.payload.get("reason", "")) == "backend_fetch_fault_redirect"
            for evt in self.pending_events
        ):
            # A target-only redirect must not flush the cfVec source of an
            # older fetch fault before that fault reaches the backend.
            return
        if "pc" in payload:
            from_pc = int(payload["pc"])
        driven_signature = self._last_driven_redirect_signature
        candidate_signature = self._redirect_signature_from_payload(int(target_pc), payload)
        if self._has_pending_redirect_for_signature(candidate_signature):
            return
        if driven_signature is not None:
            if candidate_signature == driven_signature:
                if self._recovery_phase_active():
                    keep_open_ftqs = None
                    if "ftq_flag" in payload and "ftq_value" in payload:
                        keep_open_ftqs = {
                            (int(payload["ftq_flag"]), int(payload["ftq_value"]))
                        }
                    self._cfvec_queue_flush_wrong_path(keep_open_ftqs=keep_open_ftqs)
                return
        self._drop_younger_pending_redirects(payload)
        self.pending_events.append(
            BackendEvent(
                kind="redirect",
                ready_cycle=ready_cycle,
                payload=payload,
            )
        )
        self.logger.info(
            "redirect queued: target=0x%x reason=%s ready_cycle=%d",
            int(target_pc),
            str(reason),
            int(ready_cycle),
        )
        self._publish(
            "backend.redirect_queued",
            {
                "target_pc": int(target_pc),
                "from_pc": int(from_pc),
                "reason": str(reason),
                "ready_cycle": int(ready_cycle),
            },
            level="DEBUG",
        )

    def _ready_ftq_idx_ahead_for_cycle(self) -> Optional[FtqIdxAheadTxn]:
        candidates = []
        for event in self.pending_events:
            if event.kind != "redirect":
                continue
            payload = event.payload
            if "ftq_idx_ahead_flag" not in payload or "ftq_idx_ahead_value" not in payload:
                continue
            if int(event.ready_cycle) - 1 != int(self.current_cycle):
                continue
            candidates.append(payload)
        if len(candidates) > 1:
            raise AssertionError("multiple ftqIdxAhead transactions are scheduled for one cycle")
        if not candidates:
            return None
        payload = candidates[0]
        return FtqIdxAheadTxn(
            ftq_flag=int(payload["ftq_idx_ahead_flag"]),
            ftq_value=int(payload["ftq_idx_ahead_value"]),
        )

    @staticmethod
    def _trace_entry_matches_obs(entry: TraceEntry, pc: int) -> bool:
        return int(entry.pc) == int(pc)

    @staticmethod
    def _sequential_next_pc(pc: int, is_rvc: bool) -> int:
        step = 2 if is_rvc else 4
        return (int(pc) + step) & 0xFFFFFFFFFFFFFFFF

    @staticmethod
    def _encode_backend_addr(addr: int) -> int:
        return int(addr) >> 1

    @staticmethod
    def _decode_backend_addr(addr: int) -> int:
        # fromFtq.startPc is GuardedPc: its addr field omits bit 0 but retains
        # the extra canonical guard bit. Backend comparisons use the 50-bit
        # architectural PC carried by cfVec, equivalent to RTL `.unGuard`.
        return (int(addr) << 1) & ((1 << BackendAgent._PC_BITS) - 1)

    def _consume_golden_entry(self, pc: int) -> Optional[TraceEntry]:
        trace = self.golden_trace
        if trace is None:
            return None
        cur = trace.peek()
        if cur is None:
            return None
        if self._trace_entry_matches_obs(cur, pc):
            trace.next_entry()
            return cur
        return None

    def _record_instruction_commit(self, queue_index: Optional[int]) -> None:
        if queue_index is not None:
            self._sync_backend_state()
            self._cfvec_queue_mark_committed(int(queue_index))
        self._apply_backend_state()

    @staticmethod
    def _is_vector_config(instr: int) -> bool:
        return (int(instr) & 0x707F) == 0x7057

    @staticmethod
    def _is_vsetvl(instr: int) -> bool:
        return (int(instr) & 0xFE00707F) == 0x80007057

    def _fail_vtype_stimulus(self, reason: str) -> None:
        cursor = None if self.golden_trace is None else int(self.golden_trace.cursor)
        message = f"backend vtype stimulus cycle={self.current_cycle} cursor={cursor}: {reason}"
        self.logger.error(message)
        raise AssertionError(message)

    def _committed_vtype_from_trace(self, queue_entry: QueueInstr) -> int:
        trace = self.golden_trace
        golden_index = queue_entry.golden_index
        if trace is None or golden_index is None or not 0 <= int(golden_index) < len(trace.entries):
            self._fail_vtype_stimulus(f"committed vector config has no golden instance: pc=0x{queue_entry.pc:x}")
        golden_entry = trace.entries[int(golden_index)]
        if (int(golden_entry.pc), int(golden_entry.instr)) != (int(queue_entry.pc), int(queue_entry.instr)):
            self._fail_vtype_stimulus(f"committed vector config has mismatched golden instance: pc=0x{queue_entry.pc:x}")
        if golden_entry.vtype_after is None:
            self._fail_vtype_stimulus(
                f"golden trace lacks vtype_after for committed vector config: pc=0x{queue_entry.pc:x} "
                f"index={int(golden_index)}"
            )
        return int(golden_entry.vtype_after)

    def _plan_instruction_commits_for_cycle(
        self, *, allow_vsetvl: bool = True
    ) -> tuple[Optional[tuple[int, bool]], Optional[QueueInstr]]:
        vtype_commit = None
        vsetvl_source = None
        for queue_index in self._queue_instruction_commit_candidate_indices():
            queue_entry = self._cfvec_queue[int(queue_index)]
            is_vsetvl = self.backend_mode == "auto_bin" and self._is_vsetvl(queue_entry.instr)
            if is_vsetvl and not allow_vsetvl:
                break
            if self.backend_mode == "auto_bin" and self._is_vector_config(queue_entry.instr):
                vtype_commit = (self._committed_vtype_from_trace(queue_entry), is_vsetvl)
            self._record_instruction_commit(int(queue_index))
            if is_vsetvl:
                vsetvl_source = queue_entry
                break
        return vtype_commit, vsetvl_source

    def _plan_vsetvl_redirect(self, source: QueueInstr) -> dict:
        if self.golden_trace is None or source.golden_index is None:
            self._fail_vtype_stimulus(f"vsetvl redirect has no golden instance: pc=0x{source.pc:x}")
        next_index = int(source.golden_index) + 1
        target_pc = (
            int(self.golden_trace.entries[next_index].pc)
            if next_index < len(self.golden_trace.entries)
            else self._sequential_next_pc(source.pc, source.is_rvc)
        )
        self._queue_redirect_event(
            target_pc=target_pc,
            reason="vsetvl_commit_redirect",
            delay_cycles=0,
            flush_on_drive=True,
            payload_extra={
                "source_bound": True,
                "pc": int(source.pc),
                "ftq_flag": int(source.ftq_flag),
                "ftq_value": int(source.ftq_value),
                "ftq_offset": int(source.ftq_offset),
                "is_rvc": int(source.is_rvc),
                "taken": 0,
                "level": 0,
                "redirect_class": BackendRedirectClass.OTHER,
            },
        )
        redirect = self._ready_redirect_for_cycle()
        if redirect is None:
            self._fail_vtype_stimulus(f"vsetvl commit did not produce a redirect: pc=0x{source.pc:x}")
        self.golden_trace.reset(next_index)
        return redirect

    def _predicted_cfi_outcome(self, instr: int, pc: int, pred_taken: bool, is_rvc: bool) -> Optional[tuple]:
        if bool(is_rvc) and self._is_compressed_indirect_jump(int(instr)):
            return bool(pred_taken), None
        step = 2 if is_rvc else 4
        opc = instr & 0x7F
        if opc == 0x63:
            branch_target = (int(pc) + self._decode_b_imm(int(instr))) & 0xFFFFFFFFFFFFFFFF
            fall_through = (int(pc) + step) & 0xFFFFFFFFFFFFFFFF
            return bool(pred_taken), (branch_target if pred_taken else fall_through)
        if opc == 0x6F:
            jump_target = (int(pc) + self._decode_j_imm(int(instr))) & 0xFFFFFFFFFFFFFFFF
            if not pred_taken:
                return False, (int(pc) + step) & 0xFFFFFFFFFFFFFFFF
            return True, jump_target
        if opc == 0x67:
            return bool(pred_taken), None
        return None

    def _golden_cfi_outcome(
        self,
        entry: Optional[TraceEntry],
        instr: int,
        pc: int,
        is_rvc: bool,
    ) -> Optional[tuple]:
        if entry is None:
            return None
        step = 2 if is_rvc else 4
        if bool(is_rvc) and self._is_compressed_indirect_jump(int(instr)):
            if entry.target_pc is None:
                return True, None
            return True, int(entry.target_pc) & 0xFFFFFFFFFFFFFFFF
        opc = instr & 0x7F
        if opc == 0x63:
            taken = bool(entry.taken)
            if taken:
                if entry.target_pc is not None:
                    target = int(entry.target_pc)
                else:
                    target = int(pc) + self._decode_b_imm(int(instr))
            else:
                target = int(pc) + step
            return taken, target & 0xFFFFFFFFFFFFFFFF
        if opc == 0x6F:
            if entry.target_pc is not None:
                target = int(entry.target_pc)
            else:
                target = int(pc) + self._decode_j_imm(int(instr))
            return True, target & 0xFFFFFFFFFFFFFFFF
        if opc == 0x67:
            if entry.target_pc is None:
                return True, None
            return True, int(entry.target_pc) & 0xFFFFFFFFFFFFFFFF
        return None

    @staticmethod
    def _decode_b_imm(instr: int) -> int:
        imm = (
            (((instr >> 31) & 0x1) << 12)
            | (((instr >> 7) & 0x1) << 11)
            | (((instr >> 25) & 0x3F) << 5)
            | (((instr >> 8) & 0xF) << 1)
        )
        if imm & (1 << 12):
            imm -= 1 << 13
        return imm

    @staticmethod
    def _decode_j_imm(instr: int) -> int:
        imm = (
            (((instr >> 31) & 0x1) << 20)
            | (((instr >> 12) & 0xFF) << 12)
            | (((instr >> 20) & 0x1) << 11)
            | (((instr >> 21) & 0x3FF) << 1)
        )
        if imm & (1 << 20):
            imm -= 1 << 21
        return imm

    def _classify_cfi(self, instr: int, pc: int, pred_taken: bool, is_rvc: bool = False):
        """Return (branch_type, ras_action, target, taken) or None if not CFI.

        target is the actual next PC:
          - taken branch / unconditional jump : branch/jump destination
          - not-taken branch                  : fall-through (pc + instr_size)
        """
        if bool(is_rvc) and self._is_compressed_indirect_jump(int(instr)):
            return 3, self._compressed_indirect_ras_action(int(instr)), 0, True
        opc = instr & 0x7F
        instr_size = 2 if is_rvc else 4
        if opc == 0x63:
            branch_target = (pc + self._decode_b_imm(instr)) & 0xFFFFFFFFFFFFFFFF
            fall_through  = (pc + instr_size) & 0xFFFFFFFFFFFFFFFF
            target = branch_target if pred_taken else fall_through
            return 1, 0, target, pred_taken
        if opc == 0x6F:
            rd = (instr >> 7) & 0x1F
            target = (pc + self._decode_j_imm(instr)) & 0xFFFFFFFFFFFFFFFF
            ras_action = 2 if rd == 1 else 0  # Push if call (rd=ra)
            return 2, ras_action, target, True
        if opc == 0x67:
            rd = (instr >> 7) & 0x1F
            rs1 = (instr >> 15) & 0x1F
            is_rd_link = rd in (1, 5)
            is_rs1_link = rs1 in (1, 5)
            if is_rd_link and is_rs1_link and rd != rs1:
                ras_action = 3  # PopAndPush
            elif is_rs1_link and not is_rd_link:
                ras_action = 1  # Pop
            elif is_rd_link:
                ras_action = 2  # Push
            else:
                ras_action = 0
            return 3, ras_action, 0, True
        return None

    @staticmethod
    def _is_compressed_indirect_jump(instr: int) -> bool:
        if (int(instr) & 0x3) != 0x2:
            return False
        funct4 = (int(instr) >> 12) & 0xF
        rs1 = (int(instr) >> 7) & 0x1F
        rs2 = (int(instr) >> 2) & 0x1F
        return funct4 in (0x8, 0x9) and rs1 != 0 and rs2 == 0

    @staticmethod
    def _compressed_indirect_ras_action(instr: int) -> int:
        funct4 = (int(instr) >> 12) & 0xF
        rs1 = (int(instr) >> 7) & 0x1F
        if funct4 == 0x8:
            return 1 if rs1 in (1, 5) else 0
        return 3 if rs1 in (1, 5) else 2

    def _update_ftq_start_pc_cache(self, observation: BackendObservationSnapshot) -> None:
        """Cache per-FTQ-entry start PCs reported by DUT's fromFtq interface.

        When io_backend_fromFtq_wen is high the DUT writes the canonical startPc
        for the given ftqIdx.  We index the cache by the packed FtqPtr integer
        (flag<<6 | value[5:0]) so that _sample_cfvec can look it up by the same
        key reconstructed from cfVec's ftqPtr_flag / ftqPtr_value fields.
        """
        if int(observation.from_ftq_wen):
            ftq_idx = int(observation.from_ftq_ftq_idx)
            start_pc = self._decode_backend_addr(int(observation.from_ftq_start_pc_addr))
            previous = self._ftq_start_pc_cache.get(ftq_idx)
            if previous is not None and int(previous) != int(start_pc):
                self._ftq_previous_start_pc_cache[ftq_idx] = int(previous)
            self._ftq_start_pc_cache[ftq_idx] = start_pc
            value_key = ftq_idx & 0x3F
            previous_by_value = self._ftq_start_pc_by_value.get(value_key)
            if previous_by_value is not None and int(previous_by_value) != int(start_pc):
                self._ftq_previous_start_pc_by_value[value_key] = int(previous_by_value)
            self._ftq_start_pc_by_value[value_key] = start_pc
            # Every slot write replaces any prior generation proof. The
            # public write index contains no flag; only a same-cycle native
            # prediction-pointer observation can supply it.
            self._ftq_write_proof_by_value.pop(value_key, None)
            if observation.from_ftq_flag in (0, 1):
                self._ftq_write_proof_by_value[value_key] = (
                    int(observation.from_ftq_flag), start_pc, int(self.current_cycle)
                )
                checker = getattr(self.env, "translation_checker", None)
                if checker is not None:
                    checker.observe_backend_ftq_write(
                        int(self.current_cycle),
                        ftq_flag=int(observation.from_ftq_flag),
                        ftq_value=int(value_key),
                        start_pc=int(start_pc),
                    )

    def _resolve_cfvec_pc(
        self,
        *,
        slot: int,
        ftq_flag: int,
        ftq_value: int,
        ftq_offset: int,
        is_rvc: bool,
        observed_foldpc: int,
    ) -> int:
        ftq_key = (int(ftq_flag) << 6) | (int(ftq_value) & 0x3F)
        start_candidates = []
        for start_pc in (
            self._ftq_start_pc_cache.get(ftq_key),
            self._ftq_previous_start_pc_cache.get(ftq_key),
            self._ftq_start_pc_by_value.get(int(ftq_value)),
            self._ftq_previous_start_pc_by_value.get(int(ftq_value)),
        ):
            if start_pc is not None and int(start_pc) not in start_candidates:
                start_candidates.append(int(start_pc))
        if not start_candidates:
            raise AssertionError(
                "cfVec references an FTQ entry without an observed start PC: "
                f"slot={slot} ftq=({int(ftq_flag)},{int(ftq_value)}) "
                f"offset={int(ftq_offset)} foldpc=0x{int(observed_foldpc):x}"
            )
        derived = [
            pc_from_ftq_start(start_pc, int(ftq_offset), bool(is_rvc)) & ((1 << BackendAgent._PC_BITS) - 1)
            for start_pc in start_candidates
        ]
        for pc in derived:
            if fold_pc(pc) == int(observed_foldpc):
                return int(pc)
        raise AssertionError(
            "cfVec foldpc does not match FTQ-derived PC: "
            f"pc=0x{derived[0]:x} expected_foldpc=0x{fold_pc(derived[0]):x} "
            f"observed_foldpc=0x{int(observed_foldpc):x}; "
            f"slot={slot} ftq=({int(ftq_flag)},{int(ftq_value)}) "
            f"offset={int(ftq_offset)} is_rvc={int(is_rvc)}"
        )

    def observed_cfvec_pc(self, slot: int) -> int:
        """Return the full PC derived from the current monitored cfVec slot."""
        snapshot = self._cfvec_cycle_snapshot
        if snapshot is None or snapshot.cycle != int(self.current_cycle):
            raise AssertionError("BackendModel requires the active cfVec snapshot for the current cycle")
        return self.observed_cfvec_snapshot_pc(snapshot, int(slot))

    def observed_cfvec_snapshot_pc(self, snapshot: CfVecCycleSnapshot, slot: int) -> int:
        if snapshot is not self._cfvec_cycle_snapshot:
            raise AssertionError("cfVec snapshot is not the active backend cycle snapshot")
        if int(snapshot.cycle) != int(self.current_cycle):
            raise AssertionError(
                f"stale cfVec snapshot: snapshot_cycle={int(snapshot.cycle)} "
                f"current_cycle={int(self.current_cycle)}"
            )
        slot = int(slot)
        if slot in self._cfvec_snapshot_pc_cache:
            return int(self._cfvec_snapshot_pc_cache[slot])
        entry = snapshot.slots[slot]
        pc = self._resolve_cfvec_pc(
            slot=slot,
            ftq_flag=int(entry.ftq_flag),
            ftq_value=int(entry.ftq_value),
            ftq_offset=int(entry.ftq_offset),
            is_rvc=bool(entry.is_rvc),
            observed_foldpc=int(entry.foldpc),
        )
        self._cfvec_snapshot_pc_cache[slot] = int(pc)
        return int(pc)

    def _has_later_cfvec_slot_matching_pc(
        self,
        snapshot: CfVecCycleSnapshot,
        current_slot: int,
        target_pc: int,
    ) -> bool:
        for slot in range(int(current_slot) + 1, 8):
            if not snapshot.slots[slot].valid:
                continue
            if self.observed_cfvec_snapshot_pc(snapshot, slot) == int(target_pc):
                return True
        return False

    def _record_ftq_group_pc(self, ftq_flag: int, ftq_value: int, pc: int, is_rvc: bool) -> None:
        group = (int(ftq_flag), int(ftq_value))
        history = self._ftq_group_pc_history.setdefault(group, [])
        entry = (int(pc), bool(is_rvc))
        if history and history[-1] == entry:
            return
        history.append(entry)
        occurrences = self._pc_group_occurrences.setdefault(int(pc), [])
        occurrence = (int(ftq_flag), int(ftq_value), len(history) - 1)
        if occurrences and occurrences[-1] == occurrence:
            return
        occurrences.append(occurrence)

    def _observed_ftq_start_pc(self, flag: int, value: int) -> Optional[int]:
        history = self._ftq_group_pc_history.get((int(flag), int(value)))
        if history:
            return int(history[0][0])
        start_pc = self._ftq_start_pc_by_value.get(int(value))
        if start_pc is None:
            return None
        return int(start_pc)

    def _simfrontend_redirect_drive_override(self, payload: dict) -> Optional[dict]:
        if bool(payload.get("source_bound", False)):
            return None
        if "mismatch" in str(payload.get("reason", "")):
            return None
        if int(payload.get("branch_type", 0)) == 3:
            return None
        target_pc = int(payload.get("target_pc", self.safe_pc))
        redirect_flag = int(payload.get("ftq_flag", self.commit_ptr_flag))
        redirect_value = int(payload.get("ftq_value", self.commit_ptr_value))
        next_flag, next_value = self._increment_ftq_ptr(redirect_flag, redirect_value)
        next_start_pc = self._observed_ftq_start_pc(next_flag, next_value)
        if next_start_pc is not None and int(next_start_pc) == int(target_pc):
            return None

        best_group: Optional[tuple[int, int]] = None
        best_target_idx = -1
        for group_flag, group_value, target_idx in reversed(self._pc_group_occurrences.get(int(target_pc), [])):
            if target_idx <= 0:
                continue
            group = (int(group_flag), int(group_value))
            group_pcs = self._ftq_group_pc_history.get(group)
            if group_pcs is None or target_idx >= len(group_pcs):
                continue
            if int(group_pcs[target_idx][0]) != int(target_pc):
                continue
            best_group = group
            best_target_idx = target_idx
            break

        if best_group is None or best_target_idx <= 0:
            return None

        group_pcs = self._ftq_group_pc_history[best_group]
        group_start_pc = int(group_pcs[0][0])
        prev_pc, prev_is_rvc = group_pcs[best_target_idx - 1]
        prev_pc = int(prev_pc)
        prev_is_rvc = bool(prev_is_rvc)
        drive_ftq_offset = (
            (prev_pc - group_start_pc + (0 if prev_is_rvc else 2)) // 2
        ) & 0x1F
        return {
            "ftq_flag": int(best_group[0]),
            "ftq_value": int(best_group[1]),
            "pc": int(group_start_pc),
            "ftq_offset": int(drive_ftq_offset),
            "is_rvc": int(prev_is_rvc),
        }

    def _redirect_drive_context_for_ftq_group(self, ftq_flag: int, ftq_value: int) -> Optional[dict]:
        group = (int(ftq_flag), int(ftq_value))
        history = self._ftq_group_pc_history.get(group)
        start_pc = self._observed_ftq_start_pc(int(ftq_flag), int(ftq_value))
        if not history or start_pc is None:
            return None
        last_pc, last_is_rvc = history[-1]
        last_pc = int(last_pc)
        last_is_rvc = bool(last_is_rvc)
        drive_ftq_offset = (
            (last_pc - int(start_pc) + (0 if last_is_rvc else 2)) // 2
        ) & 0x1F
        return {
            "ftq_flag": int(ftq_flag),
            "ftq_value": int(ftq_value),
            "pc": int(start_pc),
            "ftq_offset": int(drive_ftq_offset),
            "is_rvc": int(last_is_rvc),
        }

    def _latest_non_stale_redirect_drive_context(self) -> Optional[dict]:
        candidates: list[tuple[int, int]] = []
        for entry in reversed(self._cfvec_queue):
            if entry.path_state == PATH_STATE_WRONG:
                continue
            candidates.append((int(entry.ftq_flag), int(entry.ftq_value)))
        if self._current_ftq_entry is not None:
            candidates.append((int(self._current_ftq_entry.ftq_flag), int(self._current_ftq_entry.ftq_value)))
        candidates.extend((int(entry.ftq_flag), int(entry.ftq_value)) for entry in reversed(self.ftq_entries))

        seen: set[tuple[int, int]] = set()
        for ftq_flag, ftq_value in candidates:
            group = (int(ftq_flag), int(ftq_value))
            if group in seen:
                continue
            seen.add(group)
            if self._redirect_drive_ftq_is_stale_relative_to_commit(int(ftq_flag), int(ftq_value)):
                continue
            context = self._redirect_drive_context_for_ftq_group(int(ftq_flag), int(ftq_value))
            if context is not None:
                return context
        return None

    def _assert_redirect_drive_ftq_not_stale(
        self,
        *,
        payload_ftq_flag: int,
        payload_ftq_value: int,
        drive_ftq_flag: int,
        drive_ftq_value: int,
        target_pc: int,
        reason: str,
    ) -> None:
        if (int(drive_ftq_flag), int(drive_ftq_value)) != (int(payload_ftq_flag), int(payload_ftq_value)):
            return
        if not self._redirect_drive_ftq_is_stale_relative_to_commit(int(drive_ftq_flag), int(drive_ftq_value)):
            return
        committed_context = self._last_committed_correct_cfi_context
        if committed_context is not None and (
            int(committed_context.get("ftq_flag", -1)),
            int(committed_context.get("ftq_value", -1)),
        ) == (
            int(drive_ftq_flag),
            int(drive_ftq_value),
        ):
            return
        raise AssertionError(
            "redirect drive selected stale ftq context: "
            f"reason={str(reason)} "
            f"payload_ftq=({int(payload_ftq_flag)},{int(payload_ftq_value)}) "
            f"drive_ftq=({int(drive_ftq_flag)},{int(drive_ftq_value)}) "
            f"commit_ptr=({int(self.commit_ptr_flag)},{int(self.commit_ptr_value)}) "
            f"target_pc=0x{int(target_pc):x}"
        )

    def _sample_cfvec(self, snapshot: Optional[CfVecCycleSnapshot] = None) -> None:
        assert self.cfvec_if is not None
        if self._skip_cfvec_until_cycle is not None:
            if int(self.current_cycle) <= int(self._skip_cfvec_until_cycle):
                return
            self._skip_cfvec_until_cycle = None
        if snapshot is None:
            snapshot = self._cfvec_cycle_snapshot
        if (
            snapshot is None
            or snapshot is not self._cfvec_cycle_snapshot
            or int(snapshot.cycle) != int(self.current_cycle)
        ):
            raise AssertionError("BackendModel requires the active cfVec snapshot for the current cycle")
        # Valid output can remain visible across stalls without a new transfer.
        if not snapshot.decode_can_accept or snapshot.resuming_vtype:
            return
        recovery_first_cfvec_seen = False
        recovery_target_seen_this_cycle = False

        def _ensure_current_ftq_entry(ftq_flag: int, ftq_value: int) -> None:
            if self._current_ftq_entry is None or (
                self._current_ftq_entry.ftq_flag != ftq_flag
                or self._current_ftq_entry.ftq_value != ftq_value
            ):
                if self._current_ftq_entry is not None:
                    # Redirect/truncation can cut an FTQ entry short. Close the
                    # surviving prefix before continuing with the new pointer.
                    self._cfvec_queue_close_current_ftq_span(
                        int(self._current_ftq_entry.ftq_flag),
                        int(self._current_ftq_entry.ftq_value),
                    )
                    self._seal_current_ftq_entry(observed_last_in_entry=True)
                self._current_ftq_entry = FtqEntry(ftq_flag=ftq_flag, ftq_value=ftq_value)
                self._current_ftq_seen_packets.clear()
                self._current_ftq_max_offset = -1
                self._current_ftq_observed_pending_target_pc = False

        def _packet_key(
            pc: int,
            instr: int,
            is_rvc: bool,
            pred_taken: bool,
            ftq_offset: int,
        ) -> tuple[int, int, int, int, int]:
            return (
                int(pc),
                int(instr),
                1 if bool(is_rvc) else 0,
                int(ftq_offset),
                1 if bool(pred_taken) else 0,
            )

        for i in range(8):
            cfvec = snapshot.slots[i]
            if not cfvec.valid:
                continue
            pc = self.observed_cfvec_snapshot_pc(snapshot, i)
            instr = int(cfvec.instr)
            is_rvc = bool(cfvec.is_rvc)
            pred_taken = bool(cfvec.fixed_taken)
            ftq_flag = int(cfvec.ftq_flag)
            ftq_value = int(cfvec.ftq_value)
            ftq_offset = int(cfvec.ftq_offset)
            # Uncache entries hold one instruction. Cacheable entries can end
            # at the fetch-block or page boundary before the next pointer appears.
            is_last = (
                self._cfvec_uses_uncache_fetch(int(pc))
                or int(ftq_offset) == 31
                or ((int(pc) + (2 if is_rvc else 4)) & 0xFFF) == 0
            )
            exception_bits = int(cfvec.exception_bits)

            recovery_target_pc = self._current_recovery_target_pc()
            if (
                recovery_target_pc is not None
                and self._recovery_phase_active()
                and not recovery_first_cfvec_seen
            ):
                recovery_first_cfvec_seen = True
                if int(pc) != int(recovery_target_pc):
                    self._raise_logged_assertion(
                        "redirect recovery first cfvec is not target: "
                        f"slot={int(i)} actual_pc=0x{int(pc):x} "
                        f"target_pc=0x{int(recovery_target_pc):x}"
                    )

            _ensure_current_ftq_entry(int(ftq_flag), int(ftq_value))
            packet_key = _packet_key(
                int(pc),
                int(instr),
                bool(is_rvc),
                bool(pred_taken),
                int(ftq_offset),
            )
            if packet_key in self._current_ftq_seen_packets:
                continue
            self._current_ftq_seen_packets.add(packet_key)

            queue_index = self._append_cfvec_queue_instr(
                slot=int(i),
                pc=int(pc),
                instr=int(instr),
                is_rvc=bool(is_rvc),
                pred_taken=bool(pred_taken),
                ftq_flag=int(ftq_flag),
                ftq_value=int(ftq_value),
                ftq_offset=int(ftq_offset),
                is_last=bool(is_last),
                exception_bits=int(exception_bits),
            )

            episode = self._active_wrong_path_episode()
            hit_recovery_target = False
            expected_golden = self.current_golden_pc()
            golden_entry = None

            if (
                recovery_target_pc is not None
                and episode is not None
                and bool(episode["redirect_driven"])
                and not recovery_target_seen_this_cycle
            ):
                if self._queue_entry_matches_recovery_target(
                    self._cfvec_queue[int(queue_index)],
                    int(recovery_target_pc),
                ):
                    recovery_target_seen_this_cycle = True
                    hit_recovery_target = True
                else:
                    self._cfvec_queue_mark_recovery_residual(int(queue_index))
            elif (
                int(exception_bits) != 0
                and episode is None
                and self.golden_trace is not None
                and self.backend_mode == "auto_bin"
            ):
                # Bin-trace mode needs an autonomous backend policy to recover
                # from a frontend fetch fault. Directed tests without a golden
                # trace keep the exception cfVec live and choose recovery
                # explicitly when that is part of the scenario.
                self._note_fetch_fault(int(queue_index))
            elif episode is None and int(exception_bits) == 0:
                golden_entry = self._consume_golden_entry(int(pc))
            if golden_entry is not None:
                self._cfvec_queue_mark_matched(int(queue_index), golden_entry)
            # A matching recovery target is replayed below. Treating it as a
            # mismatch first can rearm an older CFI after a fence redirect.
            elif (
                not hit_recovery_target
                and int(exception_bits) == 0
                and (expected_golden is not None or episode is not None)
            ):
                self._cfvec_queue_note_mismatch(int(queue_index))
            self._current_ftq_max_offset = max(int(self._current_ftq_max_offset), int(ftq_offset))
            self._record_ftq_group_pc(int(ftq_flag), int(ftq_value), int(pc), bool(is_rvc))
            self._observe_pending_level0_target_packet(
                ftq_flag=int(ftq_flag),
                ftq_value=int(ftq_value),
                pc=int(pc),
                is_last=bool(is_last),
            )

            # Identify CFI and enqueue resolve.
            # resolve.pc_addr = fetch-block start PC from DUT's fromFtq.startPc (authoritative);
            # fall back to pc - ftqOffset*2 if the cache entry is not yet available.
            # resolve.target  = actual next PC (branch target if taken, fall-through if not)
            ftq_key = (int(ftq_flag) << 6) | (int(ftq_value) & 0x3F)
            start_pc = self._ftq_start_pc_cache.get(
                ftq_key,
                self._ftq_start_pc_by_value.get(
                    int(ftq_value),
                    (
                        int(pc) - int(ftq_offset) * 2 + (0 if bool(is_rvc) else 2)
                    ) & 0xFFFFFFFFFFFFFFFF,
                ),
            )
            cfi = None if int(exception_bits) != 0 else self._classify_cfi(instr, pc, pred_taken, is_rvc)
            if cfi is not None:
                branch_type, ras_action, target, taken = cfi
                if not self._queue_entry_should_enqueue_resolve(int(queue_index)):
                    self._cfvec_queue_mark_resolve_state(int(queue_index), RESOLVE_STATE_SKIPPED)
                else:
                    mispredict = False
                    golden_cfi = self._golden_cfi_outcome(golden_entry, int(instr), int(pc), bool(is_rvc))
                    if golden_cfi is not None:
                        golden_taken, golden_target = golden_cfi
                        taken = bool(golden_taken)
                        if golden_target is not None:
                            target = int(golden_target)
                        pred_cfi = self._predicted_cfi_outcome(int(instr), int(pc), bool(pred_taken), bool(is_rvc))
                        if pred_cfi is not None:
                            pred_taken_out, pred_target = pred_cfi
                            if bool(pred_taken_out) != bool(golden_taken):
                                mispredict = True
                            elif bool(golden_taken) and pred_target is not None and golden_target is not None:
                                mispredict = int(pred_target) != int(golden_target)
                    if mispredict and self.branch_checker is not None:
                        self.branch_checker.record_mispredict()
                    delay = self._rng.randint(self.resolve_min_delay, self.resolve_max_delay)
                    self._pending_resolves.append(ResolveEntry(
                        ready_cycle=self.current_cycle + delay,
                        inst_pc=int(pc),
                        pc=start_pc,
                        target=target,
                        taken=taken,
                        mispredict=mispredict,
                        ftq_flag=ftq_flag,
                        ftq_value=ftq_value,
                        ftq_offset=ftq_offset,
                        branch_type=branch_type,
                        ras_action=ras_action,
                        queued_cycle=int(self.current_cycle),
                        is_rvc=bool(is_rvc),
                        queue_index=int(queue_index),
                    ))
                    self._current_ftq_entry.total_cfi += 1
                    if self._cfvec_queue[int(queue_index)].path_state == PATH_STATE_CORRECT:
                        self._last_correct_cfi_context = {
                            "pc": int(pc),
                            "instr": int(instr),
                            "is_rvc": int(is_rvc),
                            "pred_taken": int(pred_taken),
                            "ftq_flag": int(ftq_flag),
                            "ftq_value": int(ftq_value),
                            "ftq_offset": int(ftq_offset),
                            "branch_type": int(branch_type),
                            "ras_action": int(ras_action),
                            "queue_index": int(queue_index),
                            "golden_target_pc": (
                                None
                                if self._cfvec_queue[int(queue_index)].golden_target_pc is None
                                else int(self._cfvec_queue[int(queue_index)].golden_target_pc)
                            ),
                        }

            if is_last:
                self._seal_current_ftq_entry(observed_last_in_entry=True)

            if hit_recovery_target:
                self._apply_recovery_if_target_queued()

            if golden_entry is None or self.golden_trace is None:
                continue
            next_entry = self.golden_trace.peek()
            if next_entry is None:
                continue
            if not self._maybe_begin_active_wrong_path_after_correct_cfi(
                queue_index=int(queue_index),
                entry=self._cfvec_queue[int(queue_index)],
                target_pc=int(next_entry.pc),
                target_visible_immediately=self._has_later_cfvec_slot_matching_pc(
                    snapshot,
                    i,
                    int(next_entry.pc),
                ),
            ):
                continue
            if self._current_ftq_entry is not None:
                self._cfvec_queue_close_current_ftq_span(
                    int(self._current_ftq_entry.ftq_flag),
                    int(self._current_ftq_entry.ftq_value),
                )
                self._seal_current_ftq_entry()
            continue

        if self._has_active_wrong_path_episode() or self._recovery_phase_active():
            self._coalesce_unknown_suffix_into_wrong_path(
                queue_redirect=not self._active_wrong_path_in_recovery()
            )
            self._queue_active_wrong_path_redirect()

        self._flush_recovery_residuals_if_target_not_queued()
        self._apply_recovery_if_target_queued()

    def _ready_resolves_for_cycle(self) -> tuple[ResolveEntry, ...]:
        ready_entries: list[ResolveEntry] = []
        to_remove = []
        frontier_pc = (
            self._current_recovery_target_pc()
            if self._recovery_phase_active()
            else self.current_golden_pc()
        )
        if frontier_pc is None:
            frontier_pc = self.current_golden_pc()
        for entry in self._pending_resolves:
            if len(ready_entries) >= 3:
                break
            if entry.ready_cycle > self.current_cycle:
                continue
            observed_indirect_mispredict = None
            if entry.queue_index is not None:
                if not (0 <= int(entry.queue_index) < len(self._cfvec_queue)):
                    raise AssertionError(
                        "pending resolve queue index is out of range: "
                        f"queue_index={int(entry.queue_index)} "
                        f"queue_size={len(self._cfvec_queue)}"
                    )
                queue_entry = self._cfvec_queue[int(entry.queue_index)]
                if queue_entry.path_state == PATH_STATE_WRONG:
                    self._cfvec_queue_mark_resolve_state(entry.queue_index, RESOLVE_STATE_SKIPPED)
                    to_remove.append(entry)
                    continue
                if queue_entry.path_state != PATH_STATE_CORRECT:
                    continue
                if int(entry.branch_type) == 3 and queue_entry.golden_target_pc is not None:
                    # cfVec.fixedTaken has already passed PredChecker. For an
                    # indirect CFI it does not tell us whether the predicted
                    # target was correct. Do not send an optimistic resolve
                    # before the actual successor is delivered: a later
                    # wrong-path redirect cannot repair an already sent resolve.
                    if entry.mispredict:
                        observed_indirect_mispredict = True
                    elif int(entry.queue_index) + 1 < len(self._cfvec_queue):
                        successor = self._cfvec_queue[int(entry.queue_index) + 1]
                        observed_indirect_mispredict = (
                            int(successor.pc) != int(queue_entry.golden_target_pc)
                        )
                    else:
                        continue
            effective_mispredict = bool(entry.mispredict)
            target_seen_after_queue = False
            target_path_progressed_after_queue = False
            target_seen_after_issue = False
            target_path_progressed_after_issue = False
            golden_successor_progressed_after_issue = False
            if frontier_pc is not None and entry.queue_index is not None:
                (
                    target_seen_after_issue,
                    target_path_progressed_after_issue,
                    target_seen_after_queue,
                    target_path_progressed_after_queue,
                    golden_successor_progressed_after_issue,
                ) = self._resolve_target_path_state(entry)
            if effective_mispredict and int(entry.branch_type) != 3 and (
                target_seen_after_issue or target_path_progressed_after_issue
            ):
                effective_mispredict = False
            if (
                effective_mispredict
                and int(entry.branch_type) == 3
                and (
                    target_path_progressed_after_queue
                    or golden_successor_progressed_after_issue
                )
            ):
                effective_mispredict = False
            if observed_indirect_mispredict is not None:
                # Recovery progress may suppress another redirect, but cannot
                # erase a target mismatch already observed for this occurrence.
                effective_mispredict = observed_indirect_mispredict
            ready_entries.append(replace(entry, mispredict=bool(effective_mispredict)))
            entry_flushes_itself = False
            self._sync_backend_state()
            self._ftq_scoreboard.note_resolve(entry, self.current_cycle, entry_flushes_itself)
            self._apply_backend_state()
            self._cfvec_queue_mark_resolve_state(entry.queue_index, RESOLVE_STATE_EMITTED)
            to_remove.append(entry)
        for entry in to_remove:
            self._pending_resolves.remove(entry)
        return tuple(ready_entries)

    def _drive_resolves(self) -> None:
        self._bound_backend_agent().drive_resolves(self._ready_resolves_for_cycle())

    def _apply_planned_commit_entry(self) -> None:
        plan = self._planned_commit_apply
        if plan is None:
            return
        self._planned_commit_apply = None

        mode = str(plan.get("mode", ""))
        if mode == "queue":
            ftq_flag = int(plan["ftq_flag"])
            ftq_value = int(plan["ftq_value"])
            span_len = int(plan["span_len"])
            pending_target_rank = self._pending_level0_target_rank()
            queue_head_entries = list(self._cfvec_queue)[: int(span_len)]
            self._record_last_committed_correct_cfi_context(queue_head_entries)
            self._cfvec_queue_pop_head(int(span_len))
            self.ftq_entries = deque(
                entry
                for entry in self.ftq_entries
                if not self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value))
            )
            committed_rank = self._ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value))
            if self._reuse_commit_ptr_once and (int(ftq_flag), int(ftq_value)) == (
                int(self.commit_ptr_flag), int(self.commit_ptr_value)
            ):
                self._reuse_commit_ptr_once = False
            self.commit_ptr_flag = int(ftq_flag)
            self.commit_ptr_value = int(ftq_value)
            if pending_target_rank is not None and int(pending_target_rank) <= int(committed_rank):
                self._clear_pending_level0_target_ftq_if_reached(int(ftq_flag), int(ftq_value))
            self.commit_count += 1
            self._invalidate_last_correct_cfi_context_after_commit()
            self._emit_event(
                "commit",
                {
                    "commit_count": int(self.commit_count),
                    "ftq_flag": int(ftq_flag),
                    "ftq_value": int(ftq_value),
                    "committed_entries": [{"ftq_flag": int(ftq_flag), "ftq_value": int(ftq_value)}],
                    "cfvec_queue_span": int(span_len),
                },
            )
            checker = getattr(self.env, "translation_checker", None)
            if checker is not None:
                checker.observe_backend_commit(
                    int(self.current_cycle), ftq_flag=int(ftq_flag), ftq_value=int(ftq_value)
                )
            return

        if mode == "fallback":
            head = plan.get("entry")
            if head is None:
                return
            head = FtqEntry(
                ftq_flag=int(head.ftq_flag),
                ftq_value=int(head.ftq_value),
                total_cfi=int(getattr(head, "total_cfi", 0)),
                resolved_cfi=int(getattr(head, "resolved_cfi", 0)),
                dispatch_complete=bool(getattr(head, "dispatch_complete", False)),
                observed_last_in_entry=bool(getattr(head, "observed_last_in_entry", False)),
                has_redirect=bool(getattr(head, "has_redirect", False)),
                commit_ready_cycle=int(getattr(head, "commit_ready_cycle", 0)),
            )
            state = self._sync_backend_state()
            committed_entries = []
            retained_entries: Deque[FtqEntry] = deque()
            while state.ftq_entries:
                entry = state.ftq_entries.popleft()
                if self._ftq_entry_matches(entry, int(head.ftq_flag), int(head.ftq_value)):
                    committed_entries.append(entry)
                    continue
                retained_entries.append(entry)
            state.ftq_entries = retained_entries
            commit_rank = state.ftq_ptr_rank_after_commit(int(head.ftq_flag), int(head.ftq_value))
            if self._empty_uncache_ftqs:
                self._empty_uncache_ftqs = {
                    ptr for ptr in self._empty_uncache_ftqs
                    if state.ftq_ptr_rank_after_commit(*ptr) > commit_rank
                }
            if state.reuse_commit_ptr_once and self._ftq_entry_matches(head, state.commit_ptr_flag, state.commit_ptr_value):
                state.reuse_commit_ptr_once = False
            state.commit_ptr_flag = int(head.ftq_flag)
            state.commit_ptr_value = int(head.ftq_value)
            if (
                state.pending_level0_target_ftq is not None
                and state.ftq_ptr_rank_after_commit(
                    int(state.pending_level0_target_ftq[0]),
                    int(state.pending_level0_target_ftq[1]),
                ) <= int(commit_rank)
                and (
                    int(head.ftq_flag),
                    int(head.ftq_value),
                ) == (
                    int(state.pending_level0_target_ftq[0]),
                    int(state.pending_level0_target_ftq[1]),
                )
            ):
                state.pending_level0_target_ftq = None
            state.commit_count += 1
            self._apply_backend_state()
            self._invalidate_last_correct_cfi_context_after_commit()
            self._emit_event(
                "commit",
                {
                    "commit_count": int(state.commit_count),
                    "ftq_flag": head.ftq_flag,
                    "ftq_value": head.ftq_value,
                    "committed_entries": [
                        {"ftq_flag": int(entry.ftq_flag), "ftq_value": int(entry.ftq_value)}
                        for entry in committed_entries
                    ],
                },
            )
            checker = getattr(self.env, "translation_checker", None)
            if checker is not None:
                checker.observe_backend_commit(
                    int(self.current_cycle),
                    ftq_flag=int(head.ftq_flag),
                    ftq_value=int(head.ftq_value),
                )

    def commit_entry_driven(self, entry: Optional[FtqEntry]) -> None:
        if entry is None:
            self._planned_commit_apply = None
            return
        self._apply_planned_commit_entry()

    def _planned_fence(self) -> Optional[tuple[QueueInstr, str]]:
        plan = self._planned_commit_apply
        if plan is None:
            return None
        if plan["mode"] == "queue":
            entries = islice(self._cfvec_queue, int(plan["span_len"]))
        else:
            candidate = plan["entry"]
            entries = (
                entry for entry in self._cfvec_queue
                if self._ftq_entry_matches(entry, candidate.ftq_flag, candidate.ftq_value)
            )
        for entry in entries:
            if entry.is_rvc or entry.exception_marked or entry.fence_redirect_scheduled:
                continue
            if entry.instr == 0x0000100F:
                return entry, "fencei"
            # Only x0,x0 has an invalidation scope determined by the opcode alone.
            if entry.instr == 0x12000073:
                return entry, "sfence"
            if entry.instr & 0x707F == 0x000F:
                return entry, "fence"
        return None

    def _schedule_fence_redirect(self, source: QueueInstr, fence: str) -> None:
        target_pc = self._sequential_next_pc(source.pc, source.is_rvc)
        if self.golden_trace is not None:
            index = source.golden_index
            entries = self.golden_trace.entries
            if index is None or not 0 <= index < len(entries):
                self._raise_logged_assertion(f"{fence} has no matched golden instruction at pc=0x{source.pc:x}")
            golden = entries[index]
            if (golden.pc, golden.instr, golden.size) != (source.pc, source.instr, 4):
                self._raise_logged_assertion(f"{fence} does not match golden instruction at pc=0x{source.pc:x}")

        delay = self._rng.randint(1, 3) if fence != "fence" else 0
        self._queue_redirect_event(
            target_pc=target_pc,
            reason=f"{fence}_sequential_redirect",
            delay_cycles=delay,
            flush_on_drive=True,
            payload_extra={
                "source_bound": True,
                "pc": source.pc,
                "ftq_flag": source.ftq_flag,
                "ftq_value": source.ftq_value,
                "ftq_offset": source.ftq_offset,
                "is_rvc": 0,
                "taken": 0,
                "level": 0,
                "redirect_class": BackendRedirectClass.OTHER,
                "fence_redirect": True,
            },
            allow_subminimum_delay=True,
        )
        source.fence_redirect_scheduled = True
        self.logger.info("%s stimulus: target=0x%x redirect_delay=%d mode=%s",
                         fence, target_pc, delay, self.backend_mode)

    def _plan_commit_entry_for_cycle(self, *, apply: bool = True) -> Optional[FtqEntry]:
        if self.can_accept == 0:
            return None
        self._planned_commit_apply = None
        if self.golden_trace is not None and self._cfvec_queue:
            if self._drop_stale_committed_queue_head():
                return None
            head_span = self._queue_head_ftq_commit_span()
            if head_span is None:
                return None
            (ftq_flag, ftq_value), span_len = head_span
            queue_head_entries = list(self._cfvec_queue)[: int(span_len)]
            state = self._sync_backend_state()
            have_prior_commit = bool(
                int(state.commit_count) > 0
                or int(state.commit_ptr_flag) != 0
                or int(state.commit_ptr_value) != 0
                or bool(state.reuse_commit_ptr_once)
            )
            if have_prior_commit:
                head_rank = state.ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value))
                if not bool(state.reuse_commit_ptr_once) and (
                    int(head_rank) == 0 or int(head_rank) >= int(state.ftq_size)
                ):
                    head_entries = list(self._cfvec_queue)[: int(span_len)]
                    head_summary = ",".join(
                        "pc=0x%x ftq=(%d,%d) off=%d path=%s rob=%s resolve=%s last=%d"
                        % (
                            int(entry.pc),
                            int(entry.ftq_flag),
                            int(entry.ftq_value),
                            int(entry.ftq_offset),
                            str(entry.path_state),
                            str(entry.rob_commit_state),
                            str(entry.resolve_state),
                            int(bool(entry.is_last_in_entry)),
                        )
                        for entry in head_entries
                    )
                    self._raise_logged_assertion(
                        "[env bug] cfvec queue head references committed ftq entry: "
                        f"ftq=({int(ftq_flag)},{int(ftq_value)}) "
                        f"commit_ptr=({int(state.commit_ptr_flag)},{int(state.commit_ptr_value)}) "
                        f"rank={int(head_rank)} span_len={int(span_len)} "
                        f"head=[{head_summary}]"
                    )
                expected_ftq = (
                    (int(state.commit_ptr_flag), int(state.commit_ptr_value))
                    if bool(state.reuse_commit_ptr_once)
                    else state.increment_ftq_ptr(int(state.commit_ptr_flag), int(state.commit_ptr_value))
                )
            if self._pending_target_redirect_blocks_commit(int(ftq_flag), int(ftq_value)):
                return None
            if self._recovery_commit_block_matches(int(ftq_flag), int(ftq_value)):
                return None
            if self._active_redirect_context_blocks_commit(int(ftq_flag), int(ftq_value)):
                return None
            if self._pending_redirect_blocks_commit(int(ftq_flag), int(ftq_value)):
                return None
            if self._has_pending_redirect_for_ftq(int(ftq_flag), int(ftq_value)):
                return None
            pending_target_rank = self._pending_level0_target_rank()
            if have_prior_commit:
                head_rank = state.ftq_ptr_rank_after_commit(int(ftq_flag), int(ftq_value))
                candidate_ftq = expected_ftq
                # Redirect-truncated holes may disappear entirely from both cfvec/commit queues
                # and FTQ bookkeeping. Those specific gaps can be skipped; any visible
                # intermediate FTQ still blocks commit to preserve in-order semantics.
                for _ in range(max(0, int(head_rank) - 1)):
                    if candidate_ftq == (int(ftq_flag), int(ftq_value)):
                        break
                    if not self._semantic_commit_can_skip_missing_ftq(
                        int(candidate_ftq[0]),
                        int(candidate_ftq[1]),
                        before_queue_index=0,
                        before_ftq=(int(ftq_flag), int(ftq_value)),
                    ):
                        return None
                    candidate_ftq = state.increment_ftq_ptr(int(candidate_ftq[0]), int(candidate_ftq[1]))
                if candidate_ftq != (int(ftq_flag), int(ftq_value)):
                    return None
            if (
                not self._wrong_path_target_is_mmio()
                and any(entry.path_state != PATH_STATE_CORRECT for entry in queue_head_entries)
            ):
                return None
            if any(entry.rob_commit_state != ROB_COMMIT_STATE_COMMITTED for entry in queue_head_entries):
                return None
            if any(entry.is_cfi and entry.resolve_state != RESOLVE_STATE_EMITTED for entry in queue_head_entries):
                return None

            committed_entry = FtqEntry(ftq_flag=int(ftq_flag), ftq_value=int(ftq_value))
            if self.ftq_entries:
                matching_entries = [
                    entry
                    for entry in self.ftq_entries
                    if self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value))
                ]
                if not matching_entries:
                    return None
                first_match_index = next(
                    idx
                    for idx, entry in enumerate(self.ftq_entries)
                    if self._ftq_entry_matches(entry, int(ftq_flag), int(ftq_value))
                )
                for older_entry in list(self.ftq_entries)[:first_match_index]:
                    older_rank = state.ftq_ptr_rank_after_commit(
                        int(older_entry.ftq_flag),
                        int(older_entry.ftq_value),
                    )
                    if not bool(state.reuse_commit_ptr_once) and (
                        int(older_rank) == 0 or int(older_rank) >= int(state.ftq_size)
                    ):
                        continue
                    if self._cfvec_queue_has_ftq(
                        int(older_entry.ftq_flag),
                        int(older_entry.ftq_value),
                    ):
                        continue
                    if bool(older_entry.dispatch_complete) or bool(older_entry.observed_last_in_entry):
                        return None
                head_ftq_entry = matching_entries[0]
                if int(self.current_cycle) < int(head_ftq_entry.commit_ready_cycle):
                    return None
                committed_entry = matching_entries[0]
            self._planned_commit_apply = {
                "mode": "queue",
                "ftq_flag": int(ftq_flag),
                "ftq_value": int(ftq_value),
                "span_len": int(span_len),
            }
            if bool(apply):
                self._apply_planned_commit_entry()
            return committed_entry
        if self.golden_trace is not None:
            return None
        if self._semantic_fallback_commit_blocked():
            return None
        self._assert_no_stale_ftq_entries_behind_commit_ptr()
        head = self._find_next_commitable_entry()
        if head is None:
            return None
        fault = self._pending_python_fetch_fault()
        if fault is not None and self._ftq_ptr_rank_after_commit(
            head.ftq_flag, head.ftq_value
        ) >= self._ftq_ptr_rank_after_commit(fault.ftq_flag, fault.ftq_value):
            return None
        if self._pending_target_redirect_blocks_commit(int(head.ftq_flag), int(head.ftq_value)):
            return None
        if self._recovery_commit_block_matches(int(head.ftq_flag), int(head.ftq_value)):
            return None
        if self._active_redirect_context_blocks_commit(int(head.ftq_flag), int(head.ftq_value)):
            return None
        if self._pending_redirect_blocks_commit(int(head.ftq_flag), int(head.ftq_value)):
            return None
        if self._has_pending_redirect_for_ftq(int(head.ftq_flag), int(head.ftq_value)):
            return None
        self._planned_commit_apply = {"mode": "fallback", "entry": head}
        if bool(apply):
            self._apply_planned_commit_entry()
        return head

    def _drive_commit(self) -> None:
        self._bound_backend_agent().drive_commit(self._plan_commit_entry_for_cycle())

    def _clear_one_shot_signals(self) -> None:
        self._bound_backend_agent().clear_one_shot_signals()

    def _recompute_cfi_budgets_from_pending_resolves(self) -> None:
        self._sync_backend_state()
        self._ftq_scoreboard.recompute_cfi_budgets_from_pending_resolves()
        self._apply_backend_state()

    def _plan_redirect_payload(self, payload: dict) -> dict:
        target_pc = int(payload.get("target_pc", self.safe_pc))
        reason = str(payload.get("reason", "redirect"))
        from_pc = int(payload.get("pc", target_pc))
        taken = int(payload.get("taken", 1))
        ftq_flag = int(payload.get("ftq_flag", self.commit_ptr_flag))
        ftq_value = int(payload.get("ftq_value", self.commit_ptr_value))
        ftq_offset = int(payload.get("ftq_offset", 0))
        branch_type = int(payload.get("branch_type", 0))
        ras_action = int(payload.get("ras_action", 0))
        is_rvc = int(payload.get("is_rvc", 0))
        level = int(payload.get("level", 0))
        backend_igpf = int(payload.get("backend_igpf", 0))
        backend_ipf = int(payload.get("backend_ipf", 0))
        backend_iaf = int(payload.get("backend_iaf", 0))
        satp_flush = int(payload.get("satp_flush", 0))
        try:
            redirect_class = BackendRedirectClass(
                payload.get("redirect_class", BackendRedirectClass.CONTROL_FLOW)
            )
        except ValueError as exc:
            raise ValueError("invalid backend redirect class") from exc
        if "ftq_flag" in payload and "ftq_value" in payload:
            self._assert_redirect_ftq_not_committed(
                int(ftq_flag),
                int(ftq_value),
                target_pc=int(target_pc),
                reason=str(reason),
                source="plan_redirect_payload",
            )
        if any((backend_igpf, backend_ipf, backend_iaf)):
            required_keys = ("ftq_flag", "ftq_value", "ftq_offset", "pc")
            missing = [key for key in required_keys if key not in payload]
            if missing:
                raise AssertionError(
                    "backend-fault redirect requires explicit FTQ context: "
                    + ", ".join(missing)
                )
        original_commit_ptr = (int(self.commit_ptr_flag), int(self.commit_ptr_value))
        pre_flush_current_ftq = (
            (int(self._current_ftq_entry.ftq_flag), int(self._current_ftq_entry.ftq_value))
            if self._current_ftq_entry is not None
            else None
        )
        flush_itself = bool(level & 0x1)
        expected_recovery_ftq = self._expected_recovery_ftq_for_redirect(
            ftq_flag=int(ftq_flag),
            ftq_value=int(ftq_value),
            ftq_offset=int(ftq_offset),
            is_rvc=bool(is_rvc),
            taken=bool(taken),
            flush_itself=bool(flush_itself),
        )
        if bool(payload.get("flush_on_drive", False)):
            if bool(payload.get("source_bound", False)):
                source_indices = [
                    int(idx)
                    for idx, entry in enumerate(self._cfvec_queue)
                    if int(entry.pc) == int(from_pc)
                    and int(entry.ftq_flag) == int(ftq_flag)
                    and int(entry.ftq_value) == int(ftq_value)
                    and int(entry.ftq_offset) == int(ftq_offset)
                ]
                if len(source_indices) != 1:
                    raise AssertionError(
                        "source-bound redirect lost its unique live cfVec source before drive: "
                        f"pc=0x{int(from_pc):x} ftq=({int(ftq_flag)},{int(ftq_value)}) "
                        f"offset={int(ftq_offset)} matches={len(source_indices)}"
                    )
                if payload.get("fence_redirect") and self.golden_trace is not None:
                    source = self._cfvec_queue[source_indices[0]]
                    # Entries younger than the fence will be fetched and matched again.
                    self.golden_trace.reset(source.golden_index + 1)
                flush_origin = int(source_indices[0]) + (0 if flush_itself else 1)
                self._set_active_wrong_path_episode(
                    origin_index=int(flush_origin),
                    target_pc=int(target_pc),
                    redirect_context=None,
                    expected_recovery_ftq=expected_recovery_ftq,
                )
            state = self._sync_backend_state()
            self._ftq_scoreboard.apply_redirect_flush(
                ftq_flag=ftq_flag,
                ftq_value=ftq_value,
                ftq_offset=ftq_offset,
                flush_itself=flush_itself,
                keep_cycle=int(self.current_cycle),
                current_cycle=int(self.current_cycle),
                is_rvc=bool(is_rvc),
                pending_event_survives=state.pending_event_survives_redirect,
            )
            self._apply_backend_state()
            if pre_flush_current_ftq is not None and self._current_ftq_entry is None:
                self._cfvec_queue_close_current_ftq_span(
                    int(pre_flush_current_ftq[0]),
                    int(pre_flush_current_ftq[1]),
                )
            self._cfvec_queue_flush_wrong_path(redirect=payload)
            if not flush_itself and bool(payload.get("source_bound", False)):
                self._cfvec_queue_close_current_ftq_span(int(ftq_flag), int(ftq_value))
                if (
                    self._current_ftq_entry is not None
                    and self._ftq_entry_matches(self._current_ftq_entry, int(ftq_flag), int(ftq_value))
                ):
                    self._seal_current_ftq_entry(observed_last_in_entry=True)
            self._mark_active_wrong_path_redirect_driven(
                int(target_pc),
                expected_recovery_ftq=expected_recovery_ftq,
            )
            if self._recovery_phase_active():
                self.logger.info(
                    "redirect recovery armed: reason=%s target=0x%x expected_recovery_ftq=(%d,%d)",
                    reason,
                    int(target_pc),
                    int(expected_recovery_ftq[0]),
                    int(expected_recovery_ftq[1]),
                )
            self._sync_backend_state()
            self._apply_backend_state()
        self._refresh_pending_level0_target_ftq_for_redirect(
            redirect_ftq_flag=int(ftq_flag),
            redirect_ftq_value=int(ftq_value),
            target_pc=int(target_pc),
            flush_itself=bool(flush_itself),
            commit_ptr=original_commit_ptr,
        )
        self._clear_ftq_redirect_pending(int(ftq_flag), int(ftq_value))
        if "pc" not in payload and self.monitor is not None and self.monitor.observations:
            from_pc = int(self.monitor.observations[-1].pc)

        drive_ftq_flag = ftq_flag
        drive_ftq_value = ftq_value
        drive_from_pc = from_pc
        drive_ftq_offset = ftq_offset
        drive_is_rvc = is_rvc
        if not bool(payload.get("source_bound", False)):
            drive_override = self._simfrontend_redirect_drive_override(payload)
            if drive_override is not None:
                drive_ftq_flag = int(drive_override.get("ftq_flag", drive_ftq_flag))
                drive_ftq_value = int(drive_override.get("ftq_value", drive_ftq_value))
                drive_from_pc = int(drive_override.get("pc", drive_from_pc))
                drive_ftq_offset = int(drive_override.get("ftq_offset", drive_ftq_offset))
                drive_is_rvc = int(drive_override.get("is_rvc", drive_is_rvc))
            if self._redirect_drive_ftq_is_stale_relative_to_commit(int(drive_ftq_flag), int(drive_ftq_value)):
                fallback_context = self._latest_non_stale_redirect_drive_context()
                if fallback_context is not None:
                    drive_ftq_flag = int(fallback_context.get("ftq_flag", drive_ftq_flag))
                    drive_ftq_value = int(fallback_context.get("ftq_value", drive_ftq_value))
                    drive_from_pc = int(fallback_context.get("pc", drive_from_pc))
                    drive_ftq_offset = int(fallback_context.get("ftq_offset", drive_ftq_offset))
                    drive_is_rvc = int(fallback_context.get("is_rvc", drive_is_rvc))
            if not bool(payload.get("trap_redirect", False)):
                self._assert_redirect_drive_ftq_not_stale(
                    payload_ftq_flag=int(ftq_flag),
                    payload_ftq_value=int(ftq_value),
                    drive_ftq_flag=int(drive_ftq_flag),
                    drive_ftq_value=int(drive_ftq_value),
                    target_pc=int(target_pc),
                    reason=str(reason),
                )

        drive_payload = {
            "pc": drive_from_pc,
            "target_pc": target_pc,
            "taken": taken,
            "ftq_flag": drive_ftq_flag,
            "ftq_value": drive_ftq_value,
            "ftq_offset": drive_ftq_offset,
            "is_rvc": drive_is_rvc,
            "branch_type": branch_type,
            "ras_action": ras_action,
            "level": level,
            "backend_igpf": backend_igpf,
            "backend_ipf": backend_ipf,
            "backend_iaf": backend_iaf,
            "satp_flush": satp_flush,
            "redirect_class": redirect_class,
        }
        if self._empty_uncache_ftqs:
            redirect_rank = self._ftq_ptr_rank_after_commit(drive_ftq_flag, drive_ftq_value)
            self._empty_uncache_ftqs = {
                ptr for ptr in self._empty_uncache_ftqs
                if self._ftq_ptr_rank_after_commit(*ptr) < redirect_rank <= self.ftq_size
            }
        if isinstance(payload.get("fence_i_transaction"), FenceITransaction):
            drive_payload["fence_i_transaction"] = payload["fence_i_transaction"]
        if payload.get("guarded_target") is not None:
            drive_payload["guarded_target"] = payload["guarded_target"]
        if payload.get("fence_redirect"):
            drive_payload["fence_redirect"] = True
        if self.monitor is not None:
            self.monitor.notify_redirect(target_pc, reason=reason)
        checker = getattr(self.env, "translation_checker", None)
        if checker is not None:
            checker.observe_backend_redirect(int(self.current_cycle), drive_payload)
        if "mispredict" in reason and self.branch_checker is not None:
            self.branch_checker.record_mispredict()
        self._emit_event("redirect", {"target_pc": target_pc, "reason": reason})
        self.logger.info(
            "redirect driven: from=0x%x target=0x%x reason=%s",
            from_pc,
            target_pc,
            reason,
        )
        self._publish(
            "backend.redirect",
            {"from_pc": int(from_pc), "target_pc": int(target_pc), "reason": reason},
        )
        return drive_payload

    def _drive_redirect(self, payload: dict) -> None:
        self._bound_backend_agent().drive_redirect(self._plan_redirect_payload(payload))

    def _ready_redirect_for_cycle(self) -> Optional[dict]:
        if not self.pending_events:
            return None
        ready_indices = [
            idx
            for idx, evt in enumerate(self.pending_events)
            if int(self.current_cycle) >= int(evt.ready_cycle)
        ]
        if not ready_indices:
            return None
        ready_exception_index = next(
            (idx for idx in ready_indices if self.pending_events[idx].kind == "exception"),
            None,
        )
        chosen_index = ready_exception_index if ready_exception_index is not None else ready_indices[0]
        top = self.pending_events[chosen_index]
        del self.pending_events[chosen_index]
        if top.kind == "redirect":
            if "ftq_flag" in top.payload and "ftq_value" in top.payload:
                self._assert_redirect_ftq_not_committed(
                    int(top.payload["ftq_flag"]),
                    int(top.payload["ftq_value"]),
                    target_pc=int(top.payload.get("target_pc", self.safe_pc)),
                    reason=str(top.payload.get("reason", "redirect")),
                    source="ready_redirect_for_cycle",
                )
            return self._plan_redirect_payload(top.payload)
        elif top.kind == "fence_i":
            # Fence.scala's architectural fencei pulse is paired with the
            # ROB flushPipe redirect on commit.  Re-establish the explicit
            # redirect baseline before driving that redirect so the shadow
            # backend stream cannot retain pre-fence entries.
            self.pending_events = deque(
                evt
                for evt in self.pending_events
                if evt.kind != "redirect"
                or not bool(evt.payload.get("source_bound", False))
            )
            self._pending_resolves.clear()
            self._clear_cfvec_queue_state()
            # A truncated pre-fence span can never receive its last packet now.
            self.ftq_entries = deque(entry for entry in self.ftq_entries if entry.dispatch_complete)
            self._current_ftq_entry = None
            self._current_ftq_seen_packets.clear()
            self._current_ftq_max_offset = -1
            redirect_payload = self._plan_redirect_payload(top.payload)
            transaction = top.payload.get("fence_i_transaction")
            if not isinstance(transaction, FenceITransaction):
                raise AssertionError("fence_i event lost its transaction object")
            record = self._fence_i_records.get(transaction.transaction_id)
            if record is None:
                raise AssertionError(
                    f"fence_i event lost its record: {transaction.transaction_id}"
                )
            record["redirect_driven_cycle"] = int(self.current_cycle)
            record["state"] = "active"
            redirect_payload["fence_i_transaction"] = transaction
            return redirect_payload
        elif top.kind == "exception":
            redirect_payload = self._plan_redirect_payload(
                {**top.payload, "trap_redirect": True}
            )
            self._emit_event("exception", {"cause": top.payload.get("cause", 0)})
            return redirect_payload
        return None

    def _ready_fence_i_pulse_for_cycle(self) -> Optional[FenceITransaction]:
        for index, transaction in enumerate(self._fence_i_pulses):
            if int(self.current_cycle) < int(transaction.fencei_assert_cycle):
                continue
            del self._fence_i_pulses[index]
            record = self._fence_i_records.get(transaction.transaction_id)
            if record is None:
                raise AssertionError(
                    f"fence.i pulse lost its record: {transaction.transaction_id}"
                )
            if record.get("fencei_driven_cycle") is not None:
                raise AssertionError(
                    f"fence.i pulse was already driven: {transaction.transaction_id}"
                )
            record["fencei_driven_cycle"] = int(self.current_cycle)
            record["state"] = (
                "active"
                if record.get("redirect_driven_cycle") is not None
                else "fencei_driven"
            )
            return transaction
        return None

    def _watchdog(self, observation: BackendObservationSnapshot) -> None:
        if int(observation.ibuf_full) == 1:
            self.ibuf_full_streak += 1
        else:
            self.ibuf_full_streak = 0
        if self.ibuf_full_streak >= self.ibuf_watchdog_threshold:
            self.logger.warning(
                "ibufFull watchdog fired without redirect: threshold=%d safe_pc=0x%x",
                self.ibuf_watchdog_threshold,
                self.safe_pc,
            )
            self._publish(
                "backend.watchdog",
                {
                    "reason": "ibuf_full_no_redirect",
                    "threshold": int(self.ibuf_watchdog_threshold),
                    "safe_pc": int(self.safe_pc),
                },
                level="WARNING",
            )
            self.ibuf_full_streak = 0

    def queue_fence_i(
        self,
        *,
        transaction_id: Optional[str] = None,
        target_pc: int,
        source_pc: Optional[int] = None,
        source_ftq_flag: Optional[int] = None,
        source_ftq_value: Optional[int] = None,
        source_ftq_offset: Optional[int] = None,
        redirect_level: int = 0,
        redirect_class: BackendRedirectClass = BackendRedirectClass.CONTROL_FLOW,
        delay_cycles: int = 0,
        redirect_delay_cycles: int = 1,
        timeout_cycles: int = 64,
    ) -> FenceITransaction:
        """Queue one fence.i plus its later backend redirect transaction."""
        self._assert_explicit_injection_allowed("fence.i")
        active = [
            record
            for record in self._fence_i_records.values()
            if record["state"] in ("queued", "active", "fencei_driven", "driven")
        ]
        if active:
            raise AssertionError(
                "cannot queue overlapping fence.i transaction: "
                f"active={active[0]['transaction'].transaction_id}"
            )
        if transaction_id is None:
            self._next_fence_i_id += 1
            transaction_id = f"fence-i-{self._next_fence_i_id:04d}"
        transaction_id = str(transaction_id)
        if transaction_id in self._fence_i_records:
            raise ValueError(f"duplicate fence.i transaction_id: {transaction_id}")
        if (source_ftq_flag is None) != (source_ftq_value is None):
            raise ValueError("source_ftq_flag and source_ftq_value must be provided together")
        if source_ftq_offset is not None and source_ftq_flag is None:
            raise ValueError("source_ftq_offset requires source FTQ flag/value")
        if source_ftq_flag is not None and int(source_ftq_flag) not in (0, 1):
            raise ValueError("source_ftq_flag must be 0 or 1")
        if source_ftq_value is not None and not 0 <= int(source_ftq_value) < self.ftq_size:
            raise ValueError(f"source_ftq_value must be within [0, {self.ftq_size - 1}]")
        if int(delay_cycles) < 0:
            raise ValueError("fence.i delay_cycles must be non-negative")
        if int(redirect_delay_cycles) < 0:
            raise ValueError("fence.i redirect_delay_cycles must be non-negative")
        effective_delay = 0 if int(delay_cycles) == 0 else self._clamp_backend_delay(delay_cycles)
        # Commands queued after a StepRis callback are first planned at the
        # next rising-edge callback.  Store that actual drive cycle, rather
        # than the just-completed callback cycle.
        fencei_ready_cycle = int(self.current_cycle) + 1 + int(effective_delay)
        redirect_ready_cycle = fencei_ready_cycle + int(redirect_delay_cycles)
        transaction = FenceITransaction(
            transaction_id=transaction_id,
            target_pc=int(target_pc),
            source_pc=None if source_pc is None else int(source_pc),
            source_ftq_flag=None if source_ftq_flag is None else int(source_ftq_flag),
            source_ftq_value=None if source_ftq_value is None else int(source_ftq_value),
            source_ftq_offset=(
                None if source_ftq_flag is None else int(source_ftq_offset or 0)
            ),
            redirect_level=int(redirect_level),
            redirect_class=redirect_class,
            delay_cycles=int(delay_cycles),
            redirect_delay_cycles=int(redirect_delay_cycles),
            fencei_assert_cycle=fencei_ready_cycle,
            redirect_cycle=redirect_ready_cycle,
            timeout_cycles=int(timeout_cycles),
            timeout_cycle=redirect_ready_cycle + int(timeout_cycles),
        )
        payload = {
            "target_pc": int(target_pc),
            "reason": f"fence.i:{transaction_id}",
            "flush_on_drive": False,
            "queued_cycle": int(self.current_cycle),
            "level": int(redirect_level),
            "redirect_class": redirect_class,
            "fence_i_transaction": transaction,
        }
        if source_pc is not None:
            payload["pc"] = int(source_pc)
        if source_ftq_flag is not None:
            payload.update(
                ftq_flag=int(source_ftq_flag),
                ftq_value=int(source_ftq_value),
                ftq_offset=int(source_ftq_offset or 0),
            )
        self.pending_events.append(
            BackendEvent(
                kind="fence_i",
                ready_cycle=redirect_ready_cycle,
                payload=payload,
            )
        )
        self._fence_i_pulses.append(transaction)
        self._fence_i_records[transaction_id] = {
            "transaction": transaction,
            "state": "queued",
            "queued_cycle": int(self.current_cycle),
            "fencei_ready_cycle": int(fencei_ready_cycle),
            "redirect_ready_cycle": int(redirect_ready_cycle),
            "fencei_driven_cycle": None,
            "redirect_driven_cycle": None,
            "observed_cycle": None,
            "error": None,
        }
        self.logger.info(
            "fence.i queued: id=%s target=0x%x fencei_ready=%d redirect_ready=%d timeout_cycle=%d",
            transaction_id,
            int(target_pc),
            int(fencei_ready_cycle),
            int(redirect_ready_cycle),
            int(transaction.timeout_cycle),
        )
        self._publish(
            "backend.fence_i_queued",
            {
                "transaction_id": transaction_id,
                "target_pc": int(target_pc),
                "fencei_ready_cycle": int(fencei_ready_cycle),
                "redirect_ready_cycle": int(redirect_ready_cycle),
                "timeout_cycle": int(transaction.timeout_cycle),
            },
        )
        return transaction

    def mark_fence_i_observed(self, transaction_id: str, cycle: int) -> None:
        record = self._fence_i_records.get(str(transaction_id))
        if record is None:
            raise KeyError(f"unknown fence.i transaction: {transaction_id}")
        record["state"] = "completed"
        record["observed_cycle"] = int(cycle)
        self._publish(
            "backend.fence_i_completed",
            {"transaction_id": str(transaction_id), "observed_cycle": int(cycle)},
        )

    def fail_fence_i(self, transaction_id: str, cycle: int, reason: str) -> None:
        record = self._fence_i_records.get(str(transaction_id))
        if record is None:
            return
        record["state"] = "failed"
        record["failed_cycle"] = int(cycle)
        record["error"] = str(reason)
        self._publish(
            "backend.fence_i_failed",
            {
                "transaction_id": str(transaction_id),
                "failed_cycle": int(cycle),
                "reason": str(reason),
            },
            level="WARNING",
        )

    def fence_i_record(self, transaction_id: str) -> dict:
        record = self._fence_i_records.get(str(transaction_id))
        if record is None:
            raise KeyError(f"unknown fence.i transaction: {transaction_id}")
        return dict(record)

    def inject_redirect(
        self,
        target_pc: int,
        reason: str,
        delay_cycles: Optional[int] = None,
        *,
        redirect_class: BackendRedirectClass = BackendRedirectClass.CONTROL_FLOW,
        ftq_idx_ahead_flag: Optional[int] = None,
        ftq_idx_ahead_value: Optional[int] = None,
    ) -> None:
        self._assert_explicit_injection_allowed("redirect")
        if redirect_class is not BackendRedirectClass.CONTROL_FLOW:
            raise ValueError("non-control redirect requires source-bound FTQ context")
        if ftq_idx_ahead_flag is not None or ftq_idx_ahead_value is not None:
            raise ValueError("ftqIdxAhead requires source-bound redirect FTQ context")
        # This explicit redirect replaces the live cfVec stream. Any queued
        # source-bound redirect from that stream must be retired with it.
        self.pending_events = deque(
            evt for evt in self.pending_events
            if evt.kind != "redirect" or not bool(evt.payload.get("source_bound", False))
        )
        self._queue_redirect_event(
            target_pc=int(target_pc),
            reason=str(reason),
            delay_cycles=delay_cycles,
            flush_on_drive=False,
        )
        self._pending_resolves.clear()
        self._clear_cfvec_queue_state()
        self._current_ftq_entry = None
        self._current_ftq_seen_packets.clear()
        self._last_correct_cfi_context = None
        # Note: do NOT clear ftq_entries — entries already dispatch-complete remain valid;
        # they will naturally drain via _drive_commit() until the redirect fires.

    def inject_redirect_from_cfvec(
        self,
        *,
        source_pc: int,
        source_ftq_flag: Optional[int],
        source_ftq_value: Optional[int],
        source_ftq_offset: Optional[int],
        target_pc: int,
        reason: str,
        taken: int = 1,
        level: int = 0,
        backend_igpf: int = 0,
        backend_ipf: int = 0,
        backend_iaf: int = 0,
        satp_flush: int = 0,
        redirect_class: BackendRedirectClass = BackendRedirectClass.CONTROL_FLOW,
        delay_cycles: Optional[int] = None,
        ftq_idx_ahead_flag: Optional[int] = None,
        ftq_idx_ahead_value: Optional[int] = None,
        guarded_target: Optional[int] = None,
    ) -> None:
        self._assert_explicit_injection_allowed("redirect")
        if not isinstance(redirect_class, BackendRedirectClass):
            raise TypeError("redirect_class must be a BackendRedirectClass")
        if int(level) not in (0, 1):
            raise ValueError("redirect level must be 0 (flushAfter) or 1 (flush)")
        if guarded_target is not None:
            guarded_target = BackendAgent.validate_guarded_target(target_pc, guarded_target)

        candidates = []
        for entry in self._cfvec_queue:
            if int(entry.pc) != int(source_pc) or entry.path_state == PATH_STATE_WRONG:
                continue
            if source_ftq_flag is not None and int(entry.ftq_flag) != int(source_ftq_flag):
                continue
            if source_ftq_value is not None and int(entry.ftq_value) != int(source_ftq_value):
                continue
            if source_ftq_offset is not None and int(entry.ftq_offset) != int(source_ftq_offset):
                continue
            candidates.append(entry)
        if len(candidates) != 1:
            raise AssertionError(
                "redirect source must match exactly one live cfVec entry: "
                f"pc=0x{int(source_pc):x} matches={len(candidates)}"
            )

        source = candidates[0]
        fault_bits = (
            ("backend_igpf", int(backend_igpf), 20),
            ("backend_ipf", int(backend_ipf), 12),
            ("backend_iaf", int(backend_iaf), 1),
        )
        selected_fault_bits = [bit for _name, enabled, bit in fault_bits if enabled]
        if redirect_class is BackendRedirectClass.MEMORY_VIOLATION and (
            selected_fault_bits or int(satp_flush)
        ):
            raise AssertionError("memory-violation redirect cannot carry backend fault or satpFlush")
        if redirect_class is BackendRedirectClass.TRAP_HANDLER:
            # CtrlBlock takes backendIAF/IPF/IGPF from the *trap target*,
            # not the exception cause of the flushed source instruction.
            # This class models only a normal target after a delivered fault.
            if int(level) != 1 or selected_fault_bits or int(satp_flush):
                raise AssertionError("trap-handler redirect requires level=1 and no target fault or satpFlush")
            if any(value is None for value in (source_ftq_flag, source_ftq_value, source_ftq_offset)):
                raise AssertionError("trap-handler redirect requires explicit source FTQ identity")
            if not source.exception_marked or not int(source.exception_bits):
                raise AssertionError("trap-handler redirect requires an exception-marked cfVec source")
        elif selected_fault_bits:
            if int(level) != 1:
                raise AssertionError("backend-fault redirect must use level=1 (flush)")
            for bit in selected_fault_bits:
                if (int(source.exception_bits) & (1 << int(bit))) == 0:
                    raise AssertionError(
                        "backend-fault redirect source lacks matching cfVec exception bit: "
                        f"pc=0x{int(source.pc):x} bit={int(bit)}"
                    )
        elif source.exception_marked:
            raise AssertionError("non-fault redirect cannot use an exception-marked cfVec source")
        elif (
            redirect_class is BackendRedirectClass.CONTROL_FLOW
            and not int(satp_flush)
            and not source.is_cfi
        ):
            raise AssertionError("control redirect source must be a CFI cfVec entry")
        elif redirect_class is BackendRedirectClass.MEMORY_VIOLATION and source.is_cfi:
            raise AssertionError("memory-violation redirect source cannot be a CFI cfVec entry")

        context = self._build_redirect_context_from_queue_entry(None, source)
        payload_extra = {
            "source_bound": True,
            "pc": int(source.pc),
            "ftq_flag": int(source.ftq_flag),
            "ftq_value": int(source.ftq_value),
            "ftq_offset": int(source.ftq_offset),
            "is_rvc": int(source.is_rvc),
            "taken": int(taken),
            "level": int(level),
            "backend_igpf": int(backend_igpf),
            "backend_ipf": int(backend_ipf),
            "backend_iaf": int(backend_iaf),
            "satp_flush": int(satp_flush),
            "redirect_class": redirect_class,
        }
        if guarded_target is not None:
            payload_extra["guarded_target"] = guarded_target
        if context is not None:
            payload_extra.update(
                branch_type=int(context["branch_type"]),
                ras_action=int(context["ras_action"]),
            )
        if ftq_idx_ahead_flag is not None or ftq_idx_ahead_value is not None:
            payload_extra.update(
                ftq_idx_ahead_flag=ftq_idx_ahead_flag,
                ftq_idx_ahead_value=ftq_idx_ahead_value,
            )
        self._queue_redirect_event(
            target_pc=int(target_pc),
            reason=str(reason),
            delay_cycles=delay_cycles,
            flush_on_drive=True,
            payload_extra=payload_extra,
        )

    def inject_exception(
        self,
        cause: int,
        tval: int,
        pc: int,
        delay_cycles: int = _MIN_BACKEND_DELAY,
        *,
        satp_flush: int = 0,
    ) -> None:
        self._assert_explicit_injection_allowed("exception")
        self._pending_resolves.clear()
        self._clear_cfvec_queue_state()
        self.ftq_entries.clear()
        self._current_ftq_entry = None
        self._current_ftq_seen_packets.clear()
        self._last_correct_cfi_context = None
        ready_cycle = self.current_cycle + self._clamp_backend_delay(delay_cycles)
        from_pc = int(pc)
        if self.monitor is not None and self.monitor.observations:
            from_pc = int(self.monitor.observations[-1].pc)
        self.pending_events.append(
            BackendEvent(
                kind="exception",
                ready_cycle=ready_cycle,
                payload={
                    "target_pc": int(pc),
                    "reason": "exception",
                    "cause": int(cause),
                    "tval": int(tval),
                    "satp_flush": int(bool(satp_flush)),
                },
            )
        )
        self.logger.info(
            "exception queued: cause=%d tval=0x%x pc=0x%x ready_cycle=%d",
            int(cause),
            int(tval),
            int(pc),
            int(ready_cycle),
        )
        self._publish(
            "backend.exception_queued",
            {
                "cause": int(cause),
                "tval": int(tval),
                "pc": int(pc),
                "from_pc": int(from_pc),
                "ready_cycle": int(ready_cycle),
            },
            level="DEBUG",
        )

    def wait_for_commits(self, n: int, max_cycles: int) -> int:
        target = max(0, int(n))
        start = self.commit_count
        if target == 0:
            return 0
        for _ in range(max(0, int(max_cycles))):
            if self.commit_count - start >= target:
                break
            if self.env is None:
                break
            self.env.step(1)
        return self.commit_count - start

    def plan_cycle_actions(self) -> BackendCycleActions:
        observation = self._last_observation
        self._planned_fence_i_for_cycle = None
        self._clear_stale_auxiliary_states()
        self._watchdog(observation)
        if self.cfvec_if is not None:
            self._sample_cfvec(self._cfvec_cycle_snapshot)
        ftq_idx_ahead = self._ready_ftq_idx_ahead_for_cycle()
        redirect_payload = self._ready_redirect_for_cycle()
        fence_i_pulse = self._ready_fence_i_pulse_for_cycle()
        redirect_fence = (
            redirect_payload.get("fence_i_transaction")
            if redirect_payload is not None
            else None
        )
        if fence_i_pulse is not None and redirect_fence not in (None, fence_i_pulse):
            raise AssertionError(
                "fence.i pulse conflicts with a different same-cycle redirect: "
                f"fence_i={fence_i_pulse.transaction_id} "
                f"redirect_fence={redirect_fence.transaction_id}"
            )
        if isinstance(redirect_fence, FenceITransaction) and fence_i_pulse is None:
            record = self._fence_i_records.get(redirect_fence.transaction_id)
            if record is None or record.get("fencei_driven_cycle") is None:
                raise AssertionError(
                    "fence.i redirect became ready before its fence.i pulse: "
                    f"{redirect_fence.transaction_id}"
                )
        self._planned_fence_i_for_cycle = fence_i_pulse
        resolve_entries = self._ready_resolves_for_cycle()
        vtype_commit, vsetvl_source = self._plan_instruction_commits_for_cycle(
            allow_vsetvl=redirect_payload is None and not any(
                event.kind in ("redirect", "exception", "fence_i")
                for event in self.pending_events
            )
        )
        if vsetvl_source is not None:
            redirect_payload = self._plan_vsetvl_redirect(vsetvl_source)
        exception_redirect = bool(
            redirect_payload is not None
            and (
                redirect_payload.get("redirect_class") is BackendRedirectClass.TRAP_HANDLER
                or any(
                    int(redirect_payload.get(key, 0))
                    for key in ("backend_iaf", "backend_ipf", "backend_igpf")
                )
            )
        )
        fence_redirect = redirect_payload is not None and redirect_payload.get("fence_redirect", False)
        commit_entry = None if exception_redirect or fence_redirect else (
            self._plan_commit_entry_for_cycle(apply=False)
        )
        fencei_valid = None
        if self._auto_fencei_pulse_cycle is not None and self.current_cycle > self._auto_fencei_pulse_cycle:
            self._auto_fencei_pulse_cycle = None
            fencei_valid = False
        sfence_payload = None
        if self._auto_sfence_pulse_cycle is not None and self.current_cycle > self._auto_sfence_pulse_cycle:
            self._auto_sfence_pulse_cycle = None
            sfence_payload = {"valid": 0}

        planned_fence = self._planned_fence() if commit_entry is not None else None
        if planned_fence is not None:
            source, fence = planned_fence
            self._planned_commit_apply = None
            commit_entry = None
            if redirect_payload is None and not self.pending_events and fencei_valid is None and sfence_payload is None:
                self._schedule_fence_redirect(source, fence)
                if fence == "fencei":
                    fencei_valid = True
                    self._auto_fencei_pulse_cycle = self.current_cycle
                elif fence == "sfence":
                    sfence_payload = {"valid": 1, "addr": 0, "rs1": 1, "rs2": 1, "id": 0, "hv": 0, "hg": 0}
                    self._auto_sfence_pulse_cycle = self.current_cycle
                else:
                    redirect_payload = self._ready_redirect_for_cycle()
        if self.vtype_checker is not None and self._cfvec_cycle_snapshot is not None:
            snapshot = self._cfvec_cycle_snapshot
            self.vtype_checker.check_cycle(
                snapshot,
                self._cfvec_queue,
                lambda slot: self.observed_cfvec_snapshot_pc(snapshot, slot),
                cursor=self.current_golden_cursor(),
            )
        return BackendCycleActions(
            can_accept=self.can_accept,
            backend_empty=0 if redirect_payload is not None else self.backend_empty_for_dut(),
            wfi_req=self.wfi_req,
            commit_entry=commit_entry,
            resolve_entries=resolve_entries,
            ftq_idx_ahead=ftq_idx_ahead,
            redirect_payload=redirect_payload,
            fence_i=self._planned_fence_i_for_cycle,
            vtype_commit=vtype_commit,
            fencei_valid=fencei_valid,
            sfence_payload=sfence_payload,
        )

    def on_clock_edge(self, cycle: int) -> None:
        if (
            self.to_ftq_if is None
            or self.cfvec_if is None
            or self.from_ftq_if is None
            or self.to_ibuf_if is None
            or self.status_if is None
            or self.wfi_if is None
        ):
            return
        if self._read(getattr(self.dut, "reset", None)):
            self.on_hardware_reset(cycle)
            agent = self._bound_backend_agent()
            agent.drive_reset_idle()
            return
        cycle_monitor = getattr(self.env, "monitor", None)
        if cycle_monitor is None:
            raise AssertionError("BackendModel standalone cycle requires a FrontendMonitor")
        self.begin_cycle(cycle)
        empty_uncache_ftq = cycle_monitor.capture_empty_uncache_ftq(self.dut)
        agent = self._bound_backend_agent()
        agent.start_cycle(self.can_accept, self.wfi_req, self.backend_empty_for_dut())
        snapshot = cycle_monitor.capture_cycle_observation(cycle, empty_uncache_ftq=empty_uncache_ftq)
        self.consume_backend_observation(snapshot.backend)
        self.accept_cfvec_snapshot(snapshot.cfvec)
        actions = self.plan_cycle_actions()
        if self.backend_mode == "auto_bin":
            agent.drive_vtype_commit(actions.vtype_commit)
        agent.drive_ftq_idx_ahead(actions.ftq_idx_ahead)
        agent.drive_resolves(actions.resolve_entries)
        agent.drive_commit(actions.commit_entry)
        self.commit_entry_driven(actions.commit_entry)
        if actions.fence_i is not None:
            marker = (
                actions.redirect_payload.get("fence_i_transaction")
                if actions.redirect_payload is not None
                else None
            )
            if marker is not None and marker != actions.fence_i:
                raise AssertionError("fence.i pulse and redirect transactions differ")
            agent.drive_fence_i(
                actions.fence_i,
                actions.redirect_payload if marker == actions.fence_i else None,
            )
        elif actions.redirect_payload is not None:
            agent.drive_redirect(actions.redirect_payload)

    def get_stats(self) -> dict:
        return {
            "commit_count": self._previous_epoch_commit_count + self.commit_count,
            "epoch_commit_count": self.commit_count,
            "hardware_reset_count": self.hardware_reset_count,
            "ftq_entries_pending": len(self.ftq_entries),
            "pending_resolves": len(self._pending_resolves),
            "pending_events": len(self.pending_events),
            "can_accept": self.can_accept,
        }

    def pending_work_count(self) -> int:
        return (
            len(self.ftq_entries)
            + len(self._pending_resolves)
            + len(self.pending_events)
            + (1 if self._current_ftq_entry is not None else 0)
            + (1 if self._pending_level0_target_ftq is not None else 0)
            + (1 if self._has_active_wrong_path_episode() else 0)
        )

    def backend_empty_for_dut(self) -> int:
        pending_work = (
            len(self.ftq_entries)
            + len(self._pending_resolves)
            + len(self.pending_events)
            + (1 if self._current_ftq_entry is not None else 0)
        )
        if self._skip_cfvec_until_cycle is not None and self.current_cycle <= self._skip_cfvec_until_cycle:
            return 0
        return int(not pending_work and self._pending_python_fetch_fault() is None)

    def golden_completion_pending_work_count(self) -> int:
        matched_queue_indices = {
            int(idx)
            for idx, entry in enumerate(self._cfvec_queue)
            if entry.golden_match_state == GOLDEN_MATCH_STATE_MATCHED
            or entry.golden_index is not None
        }
        pending_resolve_count = sum(
            1
            for entry in self._pending_resolves
            if entry.queue_index is None or int(entry.queue_index) in matched_queue_indices
        )
        active_recovery_count = 1 if self._has_active_wrong_path_episode() else 0
        return (
            len(matched_queue_indices)
            + pending_resolve_count
            + len(self.pending_events)
            + active_recovery_count
        )

    def has_pending_work(self) -> bool:
        return self.pending_work_count() > 0

    def recent_events(self, limit: int = 16) -> list:
        if limit <= 0:
            return []
        return list(self.last_events)[-limit:]

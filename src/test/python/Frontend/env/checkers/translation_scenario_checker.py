from __future__ import annotations

from typing import Callable, Dict, Optional

from ..support.pc_utils import fold_pc, pc_from_ftq_start

_EXCEPTION_BITS = {
    1: "instruction_access_fault",
    12: "instruction_page_fault",
    20: "instruction_guest_page_fault",
}

_FTQ_SIZE = 64
_FTQ_MODULUS = 2 * _FTQ_SIZE
_MAX_REDIRECT_CAUSAL_DELAY = 10
# The checker records the model drive cycle. The native redirect is sampled one
# edge later, so a wrong-path cfVec can remain visible for one further sample.
_MAX_REDIRECT_RESIDUAL_DELAY = 2

class TranslationScenarioChecker:
    """Check one armed translation scenario against DUT-facing observations."""

    def __init__(self) -> None:
        self.env = None
        self.event_sink: Optional[Callable[[Dict], None]] = None
        self.active: Optional[dict] = None
        self.errors: list[dict] = []
        self.records: list[dict] = []
        self._ptw_requests: list[dict] = []
        self._icache_cursor = 0
        self._uncache_cursor = 0
        self._replay_trace = None
        self._replay_faults: list[dict] = []
        self._ftq_writes: list[dict] = []
        self._commits: list[dict] = []
        self._control_redirects: list[dict] = []

    def bind_env(self, env) -> None:
        self.env = env

    def set_event_sink(self, sink: Optional[Callable[[Dict], None]]) -> None:
        self.event_sink = sink

    def _emit(self, cycle: int, event_type: str, payload: dict, level: str = "INFO") -> None:
        if self.event_sink is None:
            return
        self.event_sink(
            {
                "type": event_type,
                "source": "translation_scenario_checker",
                "cycle": int(cycle),
                "level": level,
                "payload": dict(payload),
            }
        )

    def _context(self) -> dict:
        if self.active is None:
            return {}
        return {
            "scenario_id": self.active["scenario_id"],
            "translation_epoch": self.active["translation_epoch"],
            "va": self.active["va"],
            "vpn": self.active["expected_ptw_request"]["vpn"],
        }

    def _record(self, cycle: int, kind: str, **details) -> None:
        entry = {"cycle": int(cycle), "kind": str(kind), **self._context(), **details}
        self.records.append(entry)
        self._emit(cycle, f"translation.{kind}", entry, level="DEBUG")

    def _error(self, cycle: int, reason: str, **details) -> None:
        entry = {"cycle": int(cycle), "reason": str(reason), **self._context(), **details}
        self.errors.append(entry)
        self._emit(cycle, f"translation.{reason}", entry, level="WARNING")

    @staticmethod
    def _expected_fault(state, outcome: Optional[dict] = None) -> Optional[str]:
        selected_outcome = state.expected_outcome if outcome is None else outcome
        outcome_name = str(selected_outcome.get("outcome", ""))
        if outcome_name in _EXCEPTION_BITS.values():
            return outcome_name
        return {
            "page_fault": "instruction_page_fault",
            "access_fault": "instruction_access_fault",
            "guest_fault": "instruction_guest_page_fault",
        }.get(str(state.scenario.expected_result))

    def arm(
        self, state, *, translation_epoch: int, page_indexes=None, expect_ptw: bool = True,
        optional_stage1_fault_vpn: Optional[int] = None,
    ) -> dict:
        all_page_outcomes = [dict(outcome) for outcome in getattr(state, "expected_page_outcomes", (state.expected_outcome,))]
        if page_indexes is None:
            selected_pages = tuple(range(len(all_page_outcomes)))
        else:
            selected_pages = tuple(int(page) for page in page_indexes)
        if (
            not selected_pages
            or len(set(selected_pages)) != len(selected_pages)
            or any(page < 0 or page >= len(all_page_outcomes) for page in selected_pages)
        ):
            raise ValueError("translation checker page_indexes must select declared scenario pages")
        page_outcomes = [all_page_outcomes[page] for page in selected_pages]
        fault_outcome = next(
            (outcome for outcome in page_outcomes if not bool(outcome.get("ok", False))),
            page_outcomes[0],
        )
        first_fault_page = next(
            (page for page, outcome in zip(selected_pages, page_outcomes) if not bool(outcome.get("ok", False))),
            None,
        )
        expected_fault = self._expected_fault(state, fault_outcome)
        s2xlate = int(state.expected_ptw_request["s2xlate"])
        response_covers_selected_pages = (
            (s2xlate != 2 and int(state.scenario.s1_pte.level) > 0)
            or (s2xlate in {2, 3} and int(state.scenario.s2_pte.level) > 0)
        )
        if response_covers_selected_pages:
            ptw_pages = selected_pages[:1]
        elif state.scenario.s1_sector_lanes:
            invalid_lanes = {
                int(entry.lane)
                for entry in state.scenario.s1_sector_lanes
                if not int(entry.valid)
            }
            base_vpn = int(state.scenario.va) >> 12
            ptw_pages = selected_pages[:1] + tuple(
                page
                for page in selected_pages[1:]
                if ((base_vpn + page) & 0x7) in invalid_lanes
            )
        elif (
            selected_pages == (0,) and first_fault_page == 0
            and len(all_page_outcomes) > 1
            and (int(state.scenario.va) & 0xFFF) + len(state.scenario.payload) > 0x1000
        ):
            # The next walk can start before cfVec reports the first fault.
            # Keep fetch and fault attribution limited to the selected page.
            ptw_pages = (0, 1)
        else:
            ptw_pages = selected_pages
        expected_ptw_requests = [] if not expect_ptw or (
            str(state.scenario.mode).lower() == "bare" and s2xlate == 0
        ) else [
            {
                "scenario_id": str(state.scenario.scenario_id),
                "vpn": self.env.page_table.normalize_ptw_vpn((int(state.scenario.va) >> 12) + page),
                "s2xlate": s2xlate,
                "get_gpa": int(state.expected_ptw_request["get_gpa"]),
            }
            for page in ptw_pages
        ]
        if expect_ptw and s2xlate == 3:
            guest_fault_pages = tuple(
                page
                for page, outcome in zip(selected_pages, page_outcomes)
                if str(outcome.get("outcome", ""))
                == "instruction_guest_page_fault"
            )
            expected_ptw_requests.extend(
                {
                    "scenario_id": str(state.scenario.scenario_id),
                    "vpn": self.env.page_table.normalize_ptw_vpn((int(state.scenario.va) >> 12) + page),
                    "s2xlate": int(state.expected_ptw_request["s2xlate"]),
                    "get_gpa": 1,
                }
                for page in guest_fault_pages
            )
        required_ptw_vpns = {
            self.env.page_table.normalize_ptw_vpn((int(state.scenario.va) >> 12) + page)
            for page in selected_pages
            if first_fault_page is None or page <= first_fault_page
        }
        required_ptw_request_keys = [
            (int(request["vpn"]), int(request["s2xlate"]), int(request["get_gpa"]))
            for request in expected_ptw_requests
            if int(request["vpn"]) in required_ptw_vpns
        ]
        expected_fetches = []
        allowed_out_of_scope_fetches = []
        expected_gpaddr_writes = []
        for page, outcome in zip(selected_pages, page_outcomes):
            if str(outcome.get("outcome")) != "instruction_guest_page_fault":
                continue
            fault_va = int(outcome["va"])
            pte_gpa = outcome.get("vs_pte_gpa")
            if pte_gpa is None:
                guest_base = int(state.scenario.gpa) if s2xlate == 3 else int(state.scenario.va)
                gpaddr = guest_base + fault_va - int(state.scenario.va)
            else:
                gpaddr = pte_gpa
            expected_gpaddr_writes.append({
                "page": int(page),
                "vpn": self.env.page_table.normalize_ptw_vpn(fault_va >> 12),
                "gpaddr": gpaddr,
                "nonleaf": int(pte_gpa is not None),
                "vs_pte_response_level": outcome.get("vs_pte_response_level"),
            })
        payload_end = int(state.scenario.va) + len(state.scenario.payload)
        selected_page_set = set(selected_pages)
        for page, outcome in enumerate(all_page_outcomes):
            if not outcome.get("ok", False):
                continue
            path = "icache" if outcome["expected_path"] == "cacheable" else "uncache"
            outcome_va = int(outcome["va"])
            page_base_va = outcome_va & ~0xFFF
            start_va = max(int(state.scenario.va), page_base_va)
            end_va = min(payload_end, page_base_va + 0x1000)
            if page not in selected_page_set and end_va <= start_va:
                continue
            pa = int(outcome["pa"]) + (start_va - outcome_va)
            if path == "icache" and end_va > start_va:
                fetch_addrs = range(pa & ~0x3F, ((pa + (end_va - start_va - 1)) & ~0x3F) + 1, 0x40)
            elif path == "uncache":
                fetch_addrs = (pa & ~0x7,)
            else:
                fetch_addrs = (pa,)
            fetches = [
                {
                    "page": page,
                    "vpn": page_base_va >> 12,
                    "path": path,
                    "pa": fetch_pa,
                }
                for fetch_pa in fetch_addrs
            ]
            target_fetches = expected_fetches if page in selected_page_set else allowed_out_of_scope_fetches
            target_fetches.extend(fetches)
        # A sequential walk can overlap the last ICache line of the final page.
        if (
            optional_stage1_fault_vpn is None
            and expected_ptw_requests and expected_fault is None
            and s2xlate != 2 and not state.scenario.s1_sector_lanes
            and expected_fetches and expected_fetches[-1]["path"] == "icache"
            and expected_fetches[-1]["page"] == state.scenario.page_count - 1
            and expected_fetches[-1]["pa"] & 0xFFF == 0xFC0
        ):
            next_vpn = self.env.page_table.normalize_ptw_vpn(expected_fetches[-1]["vpn"] + 1)
            response = self.env.page_table.build_ptw_resp(next_vpn, s2xlate=s2xlate)
            if response["s1_pf"] and not response["s1_entry_v"] and not response["s1_af"]:
                optional_stage1_fault_vpn = next_vpn
        self._replay_trace = None
        self._replay_faults.clear()
        self._ftq_writes.clear()
        self._commits.clear()
        self._control_redirects.clear()
        self.active = {
            "scenario_id": str(state.scenario.scenario_id),
            "translation_epoch": int(translation_epoch),
            "va": int(page_outcomes[0]["va"]),
            "payload_size": len(state.scenario.payload),
            "expected_ptw_request": dict(state.expected_ptw_request),
            "expected_ptw_requests": expected_ptw_requests,
            "required_ptw_request_keys": required_ptw_request_keys,
            "optional_stage1_fault_vpn": optional_stage1_fault_vpn,
            "expected_outcome": dict(page_outcomes[0]),
            "selected_pages": list(selected_pages),
            "expected_page_outcomes": page_outcomes,
            "expected_gpaddr_writes": expected_gpaddr_writes,
            "observed_gpaddr_writes": [],
            "fault_ftq_value": None,
            "expected_fetches": expected_fetches,
            "allowed_out_of_scope_fetches": allowed_out_of_scope_fetches,
            "expected_path": "fault" if expected_fault else str(state.scenario.expected_path),
            "expected_fault": expected_fault,
            "first_fault_page": first_fault_page,
            "expected_permission_probes": [
                dict(probe) for probe in getattr(state, "expected_permission_probes", ())
            ],
            "max_ptw_requests_per_key": getattr(state.scenario, "max_ptw_requests_per_key", None),
            "request_seen": False,
            "response_seen": False,
            "fetch_seen": False,
            "fault_seen": False,
            "requested_ptw_vpns": [],
            "responded_ptw_vpns": [],
            "requested_ptw_request_keys": [],
            "responded_ptw_request_keys": [],
            "ptw_request_counts": [],
            "fetched_pages": [],
            "observed_fetch_pas": [],
            "observed_out_of_scope_fetch_pas": [],
            "observed_normal_cfvec_pages": [],
            "observed_normal_cfvec_count": 0,
            "unattributed_cfvec_occurrences": [],
            "allow_speculative_before_response": False,
            "fetch_observation_ready": True,
            "early_ptw_context": {},
            "fetch_observation_not_before": 0,
            "redirect_count_at_arm": int(getattr(getattr(self.env, "monitor", None), "redirect_count", 0)),
        }
        self._icache_cursor = len(getattr(getattr(self.env, "icache_agent", None), "request_records", []))
        self._uncache_cursor = len(getattr(getattr(self.env, "uncache_agent", None), "request_addrs", []))
        self._record(getattr(self.env, "current_cycle", 0), "armed")
        return self.get_active()

    def bind_golden_replay(self, trace) -> None:
        """Scope a successful replay to executed pages/blocks, retaining PTW checks."""
        if self.active is None or self.active["expected_fault"] is not None:
            raise ValueError("golden replay requires an armed successful translation scenario")
        if not trace.entries or any(entry.exception is not None for entry in trace.entries):
            raise ValueError("golden replay requires a nonempty trace without architectural exceptions")
        pages = self.active["expected_page_outcomes"]
        required_fetches = {}
        required_vpns = set()
        for entry in trace.entries:
            for va in range(int(entry.pc), int(entry.pc) + int(entry.size)):
                matched = next(((page_index, page) for page_index, page in
                                zip(self.active["selected_pages"], pages)
                                if bool(page.get("ok")) and (int(page["va"]) >> 12) == (va >> 12)), None)
                if matched is None:
                    raise ValueError("golden PC has no successful scenario mapping")
                page_index, outcome = matched
                pa = int(outcome["pa"]) + va - int(outcome["va"])
                path = "icache" if outcome["expected_path"] == "cacheable" else "uncache"
                fetch_pa = pa & ~(0x3F if path == "icache" else 0x7)
                required_fetches[(path, fetch_pa)] = {
                    "page": page_index, "vpn": va >> 12, "path": path, "pa": fetch_pa,
                }
                required_vpns.add(self.env.page_table.normalize_ptw_vpn(va >> 12))
        self.active["required_fetches"] = list(required_fetches.values())
        known_fetches = {(fetch["path"], int(fetch["pa"])) for fetch in self.active["expected_fetches"]}
        self.active["expected_fetches"].extend(
            fetch for key, fetch in required_fetches.items() if key not in known_fetches
        )
        self.active["required_ptw_request_keys"] = [
            key for key in self.active["required_ptw_request_keys"] if key[0] in required_vpns
        ]
        self._replay_trace = trace
        self._record(getattr(self.env, "current_cycle", 0), "golden_replay_bound",
                     trace_entries=len(trace.entries), required_fetches=len(required_fetches))

    def observe_backend_cfvec(self, entry) -> None:
        if self._replay_trace is None or not int(entry.exception_bits):
            return
        self._replay_faults.append({"entry": entry, "squashed": False})
        self._record(entry.cycle, "pending_cfvec_exception", pc=int(entry.pc),
                     ftq_flag=int(entry.ftq_flag), ftq_value=int(entry.ftq_value),
                     ftq_offset=int(entry.ftq_offset), slot=int(entry.slot))

    def observe_backend_ftq_write(
        self, cycle: int, *, ftq_flag: int, ftq_value: int, start_pc: int,
    ) -> None:
        if self.active is None:
            return
        pointer = (int(ftq_flag) << 6) | (int(ftq_value) & 0x3F)
        self._ftq_writes.append({
            "cycle": int(cycle),
            "ftq_flag": int(ftq_flag),
            "ftq_value": int(ftq_value),
            "pointer": int(pointer),
            "start_pc": int(start_pc),
        })

    def observe_backend_commit(self, cycle: int, *, ftq_flag: int, ftq_value: int) -> None:
        if self.active is None:
            return
        self._commits.append({
            "cycle": int(cycle),
            "ftq_flag": int(ftq_flag),
            "ftq_value": int(ftq_value),
            "pointer": (int(ftq_flag) << 6) | (int(ftq_value) & 0x3F),
        })

    @staticmethod
    def _redirect_is_control_flow(redirect: dict) -> bool:
        redirect_class = getattr(redirect.get("redirect_class", "control_flow"), "value",
                                 redirect.get("redirect_class", "control_flow"))
        return bool(
            str(redirect_class) == "control_flow"
            and all(key in redirect for key in ("pc", "target_pc", "ftq_flag", "ftq_value"))
            and int(redirect.get("branch_type", 0)) in (1, 2, 3)
            and not any(int(redirect.get(key, 0)) for key in
                        ("backend_iaf", "backend_ipf", "backend_igpf", "satp_flush"))
        )

    def observe_backend_redirect(self, cycle: int, redirect: dict) -> None:
        if self.active is None or not self._redirect_is_control_flow(redirect):
            return
        item = {"cycle": int(cycle), **{key: int(redirect[key]) for key in
                                     ("pc", "target_pc", "ftq_flag", "ftq_value")}}
        self._control_redirects.append(item)
        self._record(
            cycle,
            "control_flow_redirect_evidence",
            **{key: value for key, value in item.items() if key != "cycle"},
        )

    def observe_backend_squash(self, cycle: int, entries, *, redirect: dict) -> None:
        if self._replay_trace is None:
            return
        # Only a CFI recovery can excuse a fault. A fault retry or an unrelated
        # redirect cannot excuse it, and object identity prevents FTQ reuse aliases.
        if (redirect.get("redirect_class", "control_flow") != "control_flow"
                or not all(key in redirect for key in ("pc", "ftq_flag", "ftq_value", "ftq_offset"))
                or int(redirect.get("branch_type", 0)) not in (1, 2, 3)
                or any(int(redirect.get(key, 0)) for key in
                       ("backend_iaf", "backend_ipf", "backend_igpf", "satp_flush"))):
            return
        for fault in self._replay_faults:
            entry = fault["entry"]
            if fault["squashed"] or not any(entry is removed for removed in entries):
                continue
            fault["squashed"] = True
            self._record(cycle, "squashed_cfvec_exception", pc=int(entry.pc),
                         observed_cycle=int(entry.cycle), ftq_flag=int(entry.ftq_flag),
                         ftq_value=int(entry.ftq_value), ftq_offset=int(entry.ftq_offset),
                         redirect=dict(redirect))

    def _replay_background_request(self, actual: dict) -> bool:
        if self._replay_trace is None:
            return False
        expected = self.active["expected_ptw_requests"]
        return (bool(expected)
                and all(int(item["vpn"]) != actual["vpn"] for item in expected)
                and any((int(item["s2xlate"]), int(item["get_gpa"]))
                        == (actual["s2xlate"], actual["get_gpa"]) for item in expected))

    def get_active(self) -> Optional[dict]:
        return None if self.active is None else dict(self.active)

    def _observation_ready(self, cycle: int) -> bool:
        return bool(
            self.active is not None
            and self.active["fetch_observation_ready"]
            and int(cycle) >= int(self.active["fetch_observation_not_before"])
        )

    def _cfvec_pc_attribution(self, pc: Optional[int]) -> str:
        if pc is None:
            return "unresolved_ftq_start_pc"
        if self.active is None:
            return "no_active_scenario"
        value = int(pc)
        outcomes = self.active.get("expected_page_outcomes", ())
        if not outcomes:
            return "resolved_pc"
        for outcome in outcomes:
            page_base = int(outcome["va"]) & ~0xFFF
            if page_base <= value < page_base + 0x1000:
                return "selected_translation_page"
        return "outside_selected_translation_pages"

    def _selected_page_contains(self, pc: int) -> bool:
        if self.active is None:
            return False
        return any(
            (int(outcome["va"]) & ~0xFFF) <= int(pc)
            < (int(outcome["va"]) & ~0xFFF) + 0x1000
            for outcome in self.active.get("expected_page_outcomes", ())
        )

    def _record_speculative_exception(
        self,
        cycle: int,
        *,
        raw_resolved_pc: Optional[int],
        pc_attribution: str,
        actual_fault: str,
        cross_page: bool,
        folded_pc: Optional[int],
        ftq_flag: Optional[int],
        ftq_value: Optional[int],
        ftq_offset: Optional[int],
        is_rvc: Optional[bool],
        resolver_error: Optional[str],
    ) -> None:
        self._record(
            cycle,
            "speculative_cfvec_exception",
            pc=None if raw_resolved_pc is None else int(raw_resolved_pc),
            pc_attribution=str(pc_attribution),
            folded_pc=None if folded_pc is None else int(folded_pc),
            fault=str(actual_fault),
            cross_page=bool(cross_page),
            ftq_flag=None if ftq_flag is None else int(ftq_flag),
            ftq_value=None if ftq_value is None else int(ftq_value),
            ftq_offset=None if ftq_offset is None else int(ftq_offset),
            is_rvc=None if is_rvc is None else bool(is_rvc),
            resolver_error=None if resolver_error is None else str(resolver_error),
        )

    def _replay_ftq_generation(self, record: dict) -> Optional[dict]:
        if record.get("ftq_flag") is None or record.get("ftq_value") is None:
            return None
        matches = [
            write for write in self._ftq_writes
            if int(write["ftq_flag"]) == int(record["ftq_flag"])
            and int(write["ftq_value"]) == int(record["ftq_value"])
            and int(write["cycle"]) <= int(record["cycle"])
        ]
        if not matches:
            return None
        write = max(matches, key=lambda item: int(item["cycle"]))
        later_writes = [
            candidate for candidate in self._ftq_writes
            if int(candidate["pointer"]) == int(write["pointer"])
            and int(candidate["cycle"]) > int(write["cycle"])
        ]
        generation_end = min(
            (int(candidate["cycle"]) for candidate in later_writes),
            default=None,
        )
        return {"write": write, "end_cycle": generation_end}

    @staticmethod
    def _redirect_causally_covers(record: dict, redirect: dict) -> bool:
        raw_pointer = int(record["ftq_flag"]) * _FTQ_SIZE + int(record["ftq_value"])
        redirect_pointer = int(redirect["ftq_flag"]) * _FTQ_SIZE + int(redirect["ftq_value"])
        younger_distance = (raw_pointer - redirect_pointer) % _FTQ_MODULUS
        if not 0 < younger_distance < _FTQ_SIZE:
            return False
        raw_cycle = int(record["cycle"])
        redirect_cycle = int(redirect["cycle"])
        return bool(
            (redirect_cycle >= raw_cycle
             and redirect_cycle - raw_cycle <= _MAX_REDIRECT_CAUSAL_DELAY)
            or (raw_cycle >= redirect_cycle
                and raw_cycle - redirect_cycle <= _MAX_REDIRECT_RESIDUAL_DELAY)
        )

    def _validate_speculative_exception(self, record: dict) -> Optional[str]:
        if bool(record.get("cross_page")):
            return "cross_page_exception"
        if str(record.get("fault")) != "instruction_page_fault":
            return "unsupported_exception_type"
        if record.get("ftq_offset") is None or record.get("is_rvc") is None:
            return "missing_ftq_context"
        generation = self._replay_ftq_generation(record)
        if generation is None:
            return "missing_ftq_generation"
        write = generation["write"]
        derived_pc = pc_from_ftq_start(
            int(write["start_pc"]), int(record["ftq_offset"]), bool(record["is_rvc"])
        )
        if record.get("pc") is not None and int(record["pc"]) != int(derived_pc):
            return "ftq_start_pc_mismatch"
        if record.get("folded_pc") is None or fold_pc(int(derived_pc)) != int(record["folded_pc"]):
            return "ftq_folded_pc_mismatch"
        if self._selected_page_contains(int(derived_pc)):
            return "exception_pc_inside_selected_pages"
        if self._replay_trace is None:
            vpn = self.env.page_table.normalize_ptw_vpn(int(derived_pc) >> 12)
            if vpn != self.active["optional_stage1_fault_vpn"]:
                return "exception_pc_outside_optional_fault_page"
        for commit in self._commits:
            if (
                int(commit["pointer"]) == int(write["pointer"])
                and int(commit["cycle"]) >= int(write["cycle"])
                and (generation["end_cycle"] is None
                     or int(commit["cycle"]) < int(generation["end_cycle"]))
            ):
                return "same_generation_commit"
        if not any(
            self._redirect_causally_covers(record, redirect)
            and self._selected_page_contains(int(redirect["target_pc"]))
            for redirect in self._control_redirects
        ):
            return "no_control_flow_redirect_proof"
        return None

    def _validate_speculative_exceptions(self) -> None:
        failures = []
        context = self._context()
        for record in self.records:
            if record.get("kind") != "speculative_cfvec_exception" or any(
                record.get(key) != value for key, value in context.items()
            ):
                continue
            reason = self._validate_speculative_exception(record)
            if reason is None:
                continue
            failures.append({
                "cycle": int(record["cycle"]),
                "reason": reason,
                "pc": record.get("pc"),
                "folded_pc": record.get("folded_pc"),
                "ftq_flag": record.get("ftq_flag"),
                "ftq_value": record.get("ftq_value"),
                "ftq_offset": record.get("ftq_offset"),
            })
        if failures:
            self._error(
                getattr(self.env, "current_cycle", 0),
                "unattributed_cfvec_exception",
                count=len(failures),
                occurrences=failures,
            )

    def _observe_unattributed_cfvec_exception(
        self,
        cycle: int,
        *,
        raw_resolved_pc: Optional[int],
        pc_attribution: str,
        actual_fault: str,
        cross_page: bool,
        folded_pc: Optional[int],
        ftq_flag: Optional[int],
        ftq_value: Optional[int],
        ftq_offset: Optional[int],
        resolver_error: Optional[str],
    ) -> None:
        if self.active is None:
            return
        identity = {
            "pc_attribution": str(pc_attribution),
            "raw_resolved_pc": None if raw_resolved_pc is None else int(raw_resolved_pc),
            "folded_pc": None if folded_pc is None else int(folded_pc),
            "ftq_flag": None if ftq_flag is None else int(ftq_flag),
            "ftq_value": None if ftq_value is None else int(ftq_value),
            "ftq_offset": None if ftq_offset is None else int(ftq_offset),
            "fault": str(actual_fault),
            "cross_page": bool(cross_page),
            "resolver_error": None if resolver_error is None else str(resolver_error),
        }
        occurrences = self.active["unattributed_cfvec_occurrences"]
        existing = next((item for item in occurrences if item["identity"] == identity), None)
        if existing is None:
            existing = {"identity": identity, "count": 0, "first_cycle": int(cycle), "last_cycle": int(cycle)}
            occurrences.append(existing)
            self._record(cycle, "unattributed_cfvec_exception", **identity)
        existing["count"] = int(existing["count"]) + 1
        existing["last_cycle"] = int(cycle)

    def _unmapped_prefetch_after_fault(self, cycle: int, actual: dict, epoch: int) -> bool:
        # A cfVec exception is not a redirect. Require a live FTQ transition
        # from the selected page into the unmapped neighbor, not a time window.
        active = self.active
        if (
            not active["fault_seen"] or epoch != active["translation_epoch"]
            or not active["response_seen"] or not active["expected_ptw_requests"]
            or active["expected_ptw_request"]["s2xlate"] != 0
            or actual["s2xlate"] != 0 or actual["get_gpa"]
            or self.env.monitor.redirect_count != active["redirect_count_at_arm"]
        ):
            return False
        normalize = self.env.page_table.normalize_ptw_vpn
        for previous, entry in zip(self._ftq_writes, self._ftq_writes[1:]):
            pc = entry["start_pc"]
            if (
                entry["cycle"] > cycle or pc & 0xFFF or normalize(pc >> 12) != actual["vpn"]
                or (previous["start_pc"] >> 12) + 1 != pc >> 12
                or not self._selected_page_contains(previous["start_pc"])
                or (previous["pointer"] + 1) % _FTQ_MODULUS != entry["pointer"]
            ):
                continue
            if any(
                item["ftq_value"] == entry["ftq_value"] and item["cycle"] > entry["cycle"]
                for item in self._ftq_writes
            ) or any(
                item["pointer"] == entry["pointer"] and item["cycle"] >= entry["cycle"]
                for item in self._commits
            ):
                continue
            response = self.env.page_table.build_ptw_resp(**actual)
            return bool(response["s1_pf"] and not response["s1_entry_v"] and not response["s1_af"])
        return False

    def observe_ptw_request(
        self, cycle: int, *, vpn: int, s2xlate: int, get_gpa: int,
        sequence_id: Optional[int] = None, context: Optional[dict] = None,
    ) -> None:
        if self.active is None:
            return
        actual = {"vpn": int(vpn), "s2xlate": int(s2xlate), "get_gpa": int(get_gpa)}
        epoch = int(getattr(self.env, "translation_epoch", self.active["translation_epoch"]))
        record = {**actual, "translation_epoch": epoch, "sequence_id": sequence_id}
        expected = next(
            (
                request
                for request in self.active["expected_ptw_requests"]
                if int(request["vpn"]) == int(actual["vpn"])
                and int(request["s2xlate"]) == int(actual["s2xlate"])
                and int(request["get_gpa"]) == int(actual["get_gpa"])
            ),
            None,
        )
        optional_stage1_fault = expected is None and actual["vpn"] == self.active["optional_stage1_fault_vpn"] and any(
            (actual["s2xlate"], actual["get_gpa"]) == (item["s2xlate"], item["get_gpa"])
            for item in self.active["expected_ptw_requests"]
        )
        if not self._observation_ready(cycle):
            early_context = self.active["early_ptw_context"]
            if (
                not (expected is not None or optional_stage1_fault)
                or not early_context
                or context is None
                or any(context.get(key) != value for key, value in early_context.items())
            ):
                self._record(cycle, "pre_redirect_ptw_request", actual=actual)
                self._ptw_requests.append({**record, "speculative": True})
                return
            record["early_context_match"] = True
        if optional_stage1_fault or (
            expected is None and self._unmapped_prefetch_after_fault(cycle, actual, epoch)
        ):
            self._ptw_requests.append({**record, "optional_stage1_fault": True})
            self._record(cycle, "optional_stage1_fault_ptw_request", actual=actual)
            return
        if expected is None and self._replay_background_request(actual):
            # The top PTW port has no FTQ owner. Keep this traffic explicitly
            # unattributed; it neither satisfies scenario evidence nor proves a bug.
            self._ptw_requests.append({**record, "replay_background": True})
            self._record(cycle, "background_ptw_request", actual=actual)
            return
        if expected is None and self.active["expected_ptw_requests"] and not self.active["request_seen"]:
            self._record(cycle, "pre_target_ptw_request", actual=actual)
            self._ptw_requests.append({**record, "speculative": True})
            return
        request_key = (actual["vpn"], actual["s2xlate"], actual["get_gpa"])
        # A later page can already be in flight when cfVec reports the first
        # fault. Only its completed two-stage walk can justify a GPA lookup.
        later_gpa = (
            expected is not None and actual["s2xlate"] == 3 and actual["get_gpa"] == 1
            and request_key not in self.active["required_ptw_request_keys"]
        )
        if later_gpa:
            walk_key = (actual["vpn"], 3, 0)
            # PTWFilterEntry merges matching VPN/context while the entry
            # is live. A response frees it; there is no lifetime count here.
            pending = any(
                item["translation_epoch"] == epoch and item["vpn"] == actual["vpn"]
                and item["s2xlate"] == actual["s2xlate"]
                for item in self._ptw_requests
            )
            if (
                epoch != self.active["translation_epoch"]
                or walk_key not in self.active["requested_ptw_request_keys"]
                or walk_key not in self.active["responded_ptw_request_keys"]
                or pending
            ):
                self._error(cycle, "unexpected_followup_ptw_request", actual=actual)
                return
        elif self.active["fault_seen"]:
            self._error(cycle, "unexpected_followup_ptw_request", actual=actual)
            return
        if expected is None:
            if self.active["allow_speculative_before_response"] and not self.active["response_seen"]:
                self._record(cycle, "pre_response_ptw_request", actual=actual)
                self._ptw_requests.append({**record, "speculative": True})
                return
            self._error(cycle, "ptw_request_mismatch", expected=self.active["expected_ptw_requests"], actual=actual)
            return
        self._ptw_requests.append(record)
        self.active["request_seen"] = True
        request_count = next(
            (
                item
                for item in self.active["ptw_request_counts"]
                if (int(item["vpn"]), int(item["s2xlate"]), int(item["get_gpa"])) == request_key
            ),
            None,
        )
        if request_count is None:
            request_count = {"vpn": request_key[0], "s2xlate": request_key[1], "get_gpa": request_key[2], "count": 0}
            self.active["ptw_request_counts"].append(request_count)
        request_count["count"] += 1
        max_requests = self.active["max_ptw_requests_per_key"]
        if max_requests is not None and int(request_count["count"]) > int(max_requests):
            self._error(
                cycle,
                "ptw_request_limit_exceeded",
                actual=actual,
                max_ptw_requests_per_key=int(max_requests),
                request_count=int(request_count["count"]),
            )
        if request_key not in self.active["requested_ptw_request_keys"]:
            self.active["requested_ptw_request_keys"].append(request_key)
        if int(actual["vpn"]) not in self.active["requested_ptw_vpns"]:
            self.active["requested_ptw_vpns"].append(int(actual["vpn"]))
        self._record(cycle, "ptw_request", actual=actual)

    def observe_ptw_response(
        self, cycle: int, *, vpn: int, s2xlate: int, get_gpa: int, response: dict,
        sequence_id: Optional[int] = None,
    ) -> None:
        if self.active is None:
            return
        actual = {"vpn": int(vpn), "s2xlate": int(s2xlate), "get_gpa": int(get_gpa)}
        request_index = next(
            (
                index
                for index, item in enumerate(self._ptw_requests)
                if item["sequence_id"] == sequence_id
                and all(item[key] == value for key, value in actual.items())
            ),
            None,
        )
        request_record = None if request_index is None else self._ptw_requests.pop(request_index)
        request_epoch = None if request_record is None else request_record["translation_epoch"]
        if request_epoch is not None and int(request_epoch) != int(self.active["translation_epoch"]):
            self._record(cycle, "stale_ptw_response", response_epoch=request_epoch, actual=actual)
            return
        if not self._observation_ready(cycle) and not (request_record and request_record.get("early_context_match")):
            self._record(cycle, "pre_redirect_ptw_response", actual=actual)
            return
        if sequence_id is not None and request_record is None:
            self._record(cycle, "unattributed_ptw_response", actual=actual)
            return
        expected = next(
            (
                request
                for request in self.active["expected_ptw_requests"]
                if int(request["vpn"]) == int(actual["vpn"])
                and int(request["s2xlate"]) == int(actual["s2xlate"])
                and int(request["get_gpa"]) == int(actual["get_gpa"])
            ),
            None,
        )
        if (
            expected is None
            and request_record is None
            and actual["vpn"] != self.active["optional_stage1_fault_vpn"]
            and self.active["expected_ptw_requests"]
            and not self.active["request_seen"]
        ):
            self._record(cycle, "pre_target_ptw_response", actual=actual)
            return
        response_record = {
            "ppn": int(response.get("s1_entry_ppn", 0)),
            "pbmt": int(response.get("s1_entry_pbmt", 0)),
            "s1_perm_x": int(response.get("s1_entry_perm_x", 0)),
            "s2_perm_x": int(response.get("s2_entry_perm_x", 0)),
            "s1_pf": int(response.get("s1_pf", 0)),
            "s1_af": int(response.get("s1_af", 0)),
            "s2_gpf": int(response.get("s2_gpf", 0)),
            "s2_gaf": int(response.get("s2_gaf", 0)),
        }
        self._record(cycle, "ptw_response", actual=actual, response=response_record)
        if request_record is not None and request_record.get("replay_background"):
            self._record(cycle, "background_ptw_response", actual=actual, response=response_record)
            return
        if request_record is not None and request_record.get("speculative"):
            self._record(cycle, "stale_speculative_ptw_response", actual=actual)
            return
        if request_record is not None and request_record.get("optional_stage1_fault"):
            if (response_record["s1_pf"] != 1 or int(response.get("s1_entry_v", 0)) != 0
                    or any(response_record[key] for key in ("s1_af", "s2_gpf", "s2_gaf"))):
                self._error(cycle, "optional_stage1_fault_ptw_response_mismatch",
                            actual=actual, response={**response_record, "s1_entry_v": response.get("s1_entry_v")})
            else:
                self._record(cycle, "optional_stage1_fault_ptw_response", actual=actual, response=response_record)
            return
        if expected is None:
            self._error(
                cycle,
                "ptw_response_context_mismatch",
                expected=self.active["expected_ptw_requests"],
                actual=actual,
            )
            return
        self.active["response_seen"] = True
        response_key = (int(actual["vpn"]), int(actual["s2xlate"]), int(actual["get_gpa"]))
        if response_key not in self.active["responded_ptw_request_keys"]:
            self.active["responded_ptw_request_keys"].append(response_key)
        if int(actual["vpn"]) not in self.active["responded_ptw_vpns"]:
            self.active["responded_ptw_vpns"].append(int(actual["vpn"]))
        if int(s2xlate) == 3 and not int(get_gpa):
            is_fake_pte = not int(response.get("s1_entry_v", 0))
            has_rwx = any(int(response.get(f"s1_entry_perm_{perm}", 0)) for perm in "rwx")
            implicit_gpf = (
                int(response.get("s2_gpf", 0)) and not int(response.get("s2_gaf", 0))
                and not int(response.get("s1_pf", 0)) and not int(response.get("s1_af", 0))
                and (is_fake_pte or not has_rwx)
            )
            for item in self.active["expected_gpaddr_writes"]:
                if int(vpn) != int(item["vpn"]):
                    continue
                expected_level = item["vs_pte_response_level"]
                if expected_level is None:
                    if implicit_gpf:
                        self._error(cycle, "missing_vs_pte_fault_location", actual=actual)
                    continue
                ppn_low = response.get("s1_ppn_low", ())
                lane = int(vpn) & 7
                table_ppn = (
                    (int(response["s1_entry_ppn"]) << 3) | int(ppn_low[lane])
                    if "s1_entry_ppn" in response and lane < len(ppn_low) else None
                )
                if (
                    not implicit_gpf or is_fake_pte != (expected_level == 0)
                    or int(response.get("s1_entry_level", -1)) != expected_level
                    or table_ppn != (int(item["gpaddr"]) >> 12)
                    or any(int(response.get(f"s1_entry_perm_{perm}", 0)) for perm in "rwxadu")
                    or int(response.get("s1_entry_n", 0)) or int(response.get("s1_entry_pbmt", 0))
                ):
                    self._error(
                        cycle, "vs_pte_fault_response_mismatch", expected=item,
                        actual={**response_record, "table_ppn": table_ppn,
                                "level": response.get("s1_entry_level"), "fake_pte": is_fake_pte},
                    )

    def observe_gpaddr_write(self, cycle: int, *, wen: int, waddr: int, gpaddr: int, nonleaf: int) -> None:
        if self.active is None or not int(wen):
            return
        actual = {"waddr": int(waddr), "gpaddr": int(gpaddr), "nonleaf": int(nonleaf)}
        if not self._observation_ready(cycle) or (
            self.active["expected_ptw_requests"] and not self.active["response_seen"]
        ):
            self._record(cycle, "pre_response_gpaddr_write", actual=actual)
            return
        self._record(cycle, "gpaddr_write", actual=actual)
        expected = self.active["expected_gpaddr_writes"]
        if not expected:
            self._error(cycle, "unexpected_gpaddr_write", actual=actual)
            return
        if not any(
            int(item["gpaddr"]) == actual["gpaddr"]
            and int(item["nonleaf"]) == actual["nonleaf"]
            for item in expected
        ):
            self._error(cycle, "gpaddr_write_mismatch", expected=expected, actual=actual)
            return
        ftq_value = self.active["fault_ftq_value"]
        if ftq_value is not None and actual["waddr"] != int(ftq_value):
            self._error(cycle, "gpaddr_write_ftq_mismatch", expected_ftq_value=ftq_value, actual=actual)
            return
        self.active["observed_gpaddr_writes"].append({"cycle": int(cycle), **actual})

    def observe_fetch_request(self, cycle: int, *, path: str, pa: int, mem_page_type_nc: Optional[int] = None) -> None:
        if self.active is None:
            return
        actual_path = str(path)
        actual_pa = int(pa)
        if not self._observation_ready(cycle):
            self._record(cycle, "pre_redirect_fetch_request", path=actual_path, pa=actual_pa)
            return
        known_out_of_scope_fetch = any(
            int(item["pa"]) == actual_pa
            and int(item["pa"]) not in self.active["observed_out_of_scope_fetch_pas"]
            for item in self.active["allowed_out_of_scope_fetches"]
        )
        if self.active["expected_ptw_requests"] and not self.active["response_seen"] and not known_out_of_scope_fetch:
            # A phase transition can leave prior ICache requests in flight. They
            # cannot be attributed to the newly armed translation epoch yet.
            self._record(cycle, "pre_response_fetch_request", path=actual_path, pa=actual_pa)
            return
        matching_fetches = [
            item
            for item in self.active["expected_fetches"]
            if int(item["pa"]) == actual_pa
            and not (self.active["expected_path"] == "fault" and self.active["fault_seen"])
        ]
        if matching_fetches:
            expected = matching_fetches[0]
            self._record(cycle, "fetch_request", page=expected["page"], path=actual_path, pa=actual_pa)
            if actual_path != expected["path"]:
                self._error(
                    cycle,
                    "translated_pa_or_path_mismatch",
                    page=expected["page"],
                    expected_path=expected["path"],
                    actual_path=actual_path,
                    expected_pa=expected["pa"],
                    actual_pa=actual_pa,
                )
                return
            if actual_path == "uncache" and mem_page_type_nc is not None:
                outcome = self.active["expected_page_outcomes"][self.active["selected_pages"].index(expected["page"])]
                expected_nc = int(outcome.get("fetch_path") == "uncache")
                if int(mem_page_type_nc) != expected_nc:
                    self._error(
                        cycle,
                        "translated_pbmt_mismatch",
                        page=expected["page"],
                        pa=actual_pa,
                        expected_fetch_path=outcome.get("fetch_path"),
                        expected_mem_page_type_nc=expected_nc,
                        actual_mem_page_type_nc=int(mem_page_type_nc),
                    )
                    return
            if actual_pa not in self.active["observed_fetch_pas"]:
                self.active["fetched_pages"].append(int(expected["page"]))
                self.active["observed_fetch_pas"].append(actual_pa)
            self.active["fetch_seen"] = True
            return
        # A fault on a selected page can coexist with speculative ICache
        # requests to explicitly mapped, unselected pages.
        matching_out_of_scope_fetches = [
            item
            for item in self.active["allowed_out_of_scope_fetches"]
            if int(item["pa"]) == actual_pa
            and (self.active["expected_path"] != "fault" or item["path"] == "icache")
        ]
        if matching_out_of_scope_fetches:
            expected = matching_out_of_scope_fetches[0]
            self._record(
                cycle,
                "out_of_scope_fetch_request",
                page=expected["page"],
                path=actual_path,
                pa=actual_pa,
            )
            if actual_path != expected["path"]:
                self._error(
                    cycle,
                    "translated_pa_or_path_mismatch",
                    page=expected["page"],
                    expected_path=expected["path"],
                    actual_path=actual_path,
                    expected_pa=expected["pa"],
                    actual_pa=actual_pa,
                )
                return
            self.active["observed_out_of_scope_fetch_pas"].append(actual_pa)
            return
        if self.active["expected_path"] == "fault":
            self._record(cycle, "fetch_request", path=actual_path, pa=actual_pa)
            self._error(cycle, "unexpected_fetch_after_fault", path=actual_path, pa=actual_pa)
            return
        if self.active["fetch_seen"] and (
            self.active["optional_stage1_fault_vpn"] is None
            or any(item["pa"] >> 12 == actual_pa >> 12 and item["path"] == actual_path
                   for item in self.active["expected_fetches"])
        ):
            return
        expected = self.active["expected_fetches"][0]
        self._record(cycle, "fetch_request", page=expected["page"], path=actual_path, pa=actual_pa)
        if actual_path != expected["path"] or actual_pa != int(expected["pa"]):
            self._error(
                cycle,
                "translated_pa_or_path_mismatch",
                page=expected["page"],
                expected_path=expected["path"],
                actual_path=actual_path,
                expected_pa=expected["pa"],
                actual_pa=actual_pa,
            )
            return
        self.active["fetched_pages"].append(int(expected["page"]))
        self.active["observed_fetch_pas"].append(actual_pa)
        self.active["fetch_seen"] = True

    def observe_cfvec(
        self,
        cycle: int,
        *,
        pc: Optional[int],
        exception_bits: dict[int, int],
        cross_page: bool = False,
        folded_pc: Optional[int] = None,
        raw_resolved_pc: Optional[int] = None,
        ftq_flag: Optional[int] = None,
        ftq_value: Optional[int] = None,
        ftq_offset: Optional[int] = None,
        is_rvc: Optional[bool] = None,
        pc_attribution: Optional[str] = None,
        resolver_error: Optional[str] = None,
    ) -> None:
        if self.active is None:
            return
        if pc is not None and folded_pc is not None and int(folded_pc) != fold_pc(int(pc)):
            self._error(
                cycle,
                "cfvec_foldpc_mismatch",
                pc=int(pc),
                expected_foldpc=fold_pc(int(pc)),
                actual_foldpc=int(folded_pc),
            )
            return
        actual_faults = [name for bit, name in _EXCEPTION_BITS.items() if int(exception_bits.get(bit, 0))]
        if not actual_faults:
            if not self._observation_ready(cycle):
                self._record(cycle, "pre_redirect_cfvec_normal", pc=None if pc is None else int(pc), cross_page=bool(cross_page))
                return
            if self.active["expected_ptw_requests"] and not self.active["request_seen"]:
                self._record(cycle, "pre_target_cfvec_normal", pc=None if pc is None else int(pc), cross_page=bool(cross_page))
                return
            expected_page = next(
                (
                    page
                    for page, outcome in zip(self.active["selected_pages"], self.active["expected_page_outcomes"])
                    if bool(outcome.get("ok", False))
                    and pc is not None
                    and int(outcome["va"]) <= int(pc) < (int(outcome["va"]) & ~0xFFF) + 0x1000
                ),
                None,
            )
            if expected_page is None:
                return
            self._record(cycle, "cfvec_normal", pc=int(pc), page=int(expected_page), cross_page=bool(cross_page))
            self.active["observed_normal_cfvec_count"] += 1
            if int(expected_page) not in self.active["observed_normal_cfvec_pages"]:
                self.active["observed_normal_cfvec_pages"].append(int(expected_page))
            return
        actual_fault = actual_faults[0] if len(actual_faults) == 1 else "multiple"
        if not self._observation_ready(cycle):
            self._record(
                cycle,
                "pre_redirect_cfvec_exception",
                pc=None if pc is None else int(pc),
                fault=actual_fault,
                cross_page=bool(cross_page),
            )
            return
        if (
            self.active["optional_stage1_fault_vpn"] is None
            and self.active["expected_ptw_requests"]
            and not self.active["request_seen"]
        ):
            self._record(
                cycle,
                "pre_target_cfvec_exception",
                pc=None if pc is None else int(pc),
                fault=actual_fault,
                cross_page=bool(cross_page),
            )
            return
        expected_fault = self.active["expected_fault"]
        if expected_fault is not None and self.active["fault_seen"]:
            return
        attribution = pc_attribution or (
            "resolved_pc" if pc is not None else "unresolved_ftq_start_pc"
        )
        if pc is None or self._cfvec_pc_attribution(pc) == "outside_selected_translation_pages":
            if self._replay_trace is not None or self.active["optional_stage1_fault_vpn"] is not None:
                self._record_speculative_exception(
                    cycle,
                    raw_resolved_pc=raw_resolved_pc if raw_resolved_pc is not None else pc,
                    pc_attribution=attribution,
                    actual_fault=actual_fault,
                    cross_page=cross_page,
                    folded_pc=folded_pc,
                    ftq_flag=ftq_flag,
                    ftq_value=ftq_value,
                    ftq_offset=ftq_offset,
                    is_rvc=is_rvc,
                    resolver_error=resolver_error,
                )
                return
            self._observe_unattributed_cfvec_exception(
                cycle,
                raw_resolved_pc=raw_resolved_pc if raw_resolved_pc is not None else pc,
                pc_attribution=attribution,
                actual_fault=actual_fault,
                cross_page=cross_page,
                folded_pc=folded_pc,
                ftq_flag=ftq_flag,
                ftq_value=ftq_value,
                ftq_offset=ftq_offset,
                resolver_error=resolver_error,
            )
            return
        self._record(
            cycle,
            "cfvec_exception",
            pc=int(pc),
            folded_pc=None if folded_pc is None else int(folded_pc),
            ftq_flag=None if ftq_flag is None else int(ftq_flag),
            ftq_value=None if ftq_value is None else int(ftq_value),
            ftq_offset=None if ftq_offset is None else int(ftq_offset),
            fault=actual_fault,
            cross_page=bool(cross_page),
        )
        if expected_fault is None:
            if self._replay_trace is not None:
                # Raw cfVec valid is not a retirement or even an enqueue event.
                # Backend queue instances below must each acquire squash proof.
                return
            self._error(cycle, "unexpected_cfvec_exception", pc=int(pc), actual_fault=actual_fault)
            return
        va = int(self.active["va"])
        pc_matches = va <= int(pc) < va + int(self.active["payload_size"])
        if not pc_matches:
            self._error(cycle, "cfvec_exception_pc_mismatch", expected_va=va, actual_pc=int(pc), actual_fault=actual_fault)
            return
        if actual_fault != expected_fault:
            self._error(cycle, "cfvec_exception_type_mismatch", expected_fault=expected_fault, actual_fault=actual_fault, pc=int(pc))
            return
        if actual_fault == "instruction_guest_page_fault" and ftq_value is not None:
            self.active["fault_ftq_value"] = int(ftq_value)
            for write in self.active["observed_gpaddr_writes"]:
                if int(write["waddr"]) != int(ftq_value):
                    self._error(cycle, "gpaddr_write_ftq_mismatch", expected_ftq_value=int(ftq_value), actual=write)
        self.active["fault_seen"] = True

    def on_clock_edge(self, cycle: int) -> None:
        if self.active is None or self.env is None:
            return
        snapshot = getattr(self.env.monitor, "cycle_snapshot", None)
        if snapshot is None or snapshot.cycle != int(cycle):
            raise AssertionError("translation checker requires a current FrontendMonitor snapshot")
        if not self.active["fetch_observation_ready"]:
            redirect_count = int(getattr(getattr(self.env, "monitor", None), "redirect_count", 0))
            if redirect_count > int(self.active["redirect_count_at_arm"]):
                self.active["fetch_observation_ready"] = True
                self.active["fetch_observation_not_before"] = int(cycle) + 2
        agent = self.env.ptw_agent
        request = agent.get_last_request_expectation()
        if request is not None:
            self.observe_ptw_request(
                cycle,
                vpn=request["vpn"],
                s2xlate=request["s2xlate"],
                get_gpa=request["get_gpa"],
                sequence_id=request["sequence_id"],
                context=self.env.monitor.ptw_agent_input_snapshot.context,
            )
        response = agent.last_accepted_response
        if response is not None:
            self.observe_ptw_response(
                cycle,
                vpn=response["vpn"],
                s2xlate=response["s2xlate"],
                get_gpa=response["get_gpa"],
                response=response["resp"],
                sequence_id=response["sequence_id"],
            )
        gpaddr_if = self.env.backend_from_ifu_if
        if int(gpaddr_if.gpaddr_mem_wen.value):
            self.observe_gpaddr_write(
                cycle,
                wen=1,
                waddr=int(gpaddr_if.gpaddr_mem_waddr.value),
                gpaddr=int(gpaddr_if.gpaddr_mem_gpaddr.value),
                nonleaf=int(gpaddr_if.gpaddr_mem_is_for_vs_nonleaf_pte.value),
            )
        icache_records = self.env.icache_agent.request_records
        for record in icache_records[self._icache_cursor :]:
            self.observe_fetch_request(record["cycle"], path="icache", pa=record["address"])
        self._icache_cursor = len(icache_records)
        uncache_records = self.env.uncache_agent.request_records
        for record in uncache_records[self._uncache_cursor :]:
            self.observe_fetch_request(
                record["cycle"],
                path="uncache",
                pa=record["address"],
                mem_page_type_nc=record["mem_page_type_nc"],
            )
        self._uncache_cursor = len(uncache_records)
        for slot in range(8):
            sampled_cfvec = snapshot.cfvec.slots[slot]
            if not sampled_cfvec.valid:
                continue
            resolver = getattr(self.env.backend_model, "observed_cfvec_snapshot_pc", None)
            if not callable(resolver):
                raise AssertionError("translation checker requires an FTQ-backed cfVec PC resolver")
            resolver_error = None
            try:
                resolved_pc = int(resolver(snapshot.cfvec, slot))
            except AssertionError as exc:
                resolved_pc = None
                resolver_error = str(exc)
            attribution = self._cfvec_pc_attribution(resolved_pc)
            attributed_pc = (
                resolved_pc
                if attribution in {"resolved_pc", "selected_translation_page"}
                else None
            )
            self.observe_cfvec(
                cycle,
                pc=attributed_pc,
                folded_pc=int(sampled_cfvec.foldpc),
                raw_resolved_pc=resolved_pc,
                exception_bits={
                    bit: int(bool(sampled_cfvec.exception_bits & (1 << bit)))
                    for bit in _EXCEPTION_BITS
                },
                cross_page=bool(sampled_cfvec.cross_page_ipf_fix),
                ftq_flag=int(sampled_cfvec.ftq_flag),
                ftq_value=int(sampled_cfvec.ftq_value),
                ftq_offset=int(sampled_cfvec.ftq_offset),
                is_rvc=bool(sampled_cfvec.is_rvc),
                pc_attribution=attribution,
                resolver_error=resolver_error,
            )

    def assert_complete(self) -> dict:
        if self.active is None:
            raise AssertionError("translation checker has no armed scenario")
        missing = []
        if self._replay_trace is not None:
            result = getattr(self.env, "_last_run_until_golden_result", None)
            if (result is None or result.completed is not True or result.status != "completed"
                    or result.cursor != len(self._replay_trace.entries)
                    or result.total_entries != len(self._replay_trace.entries)
                    or result.pending_work != 0 or result.monitor_error_count != 0
                    or self.env.backend_model.golden_trace is not self._replay_trace):
                missing.append("golden_replay_completion")
            for fault in self._replay_faults:
                entry = fault["entry"]
                if not fault["squashed"]:
                    self._error(entry.cycle, "unresolved_cfvec_exception", pc=int(entry.pc),
                                ftq_flag=int(entry.ftq_flag), ftq_value=int(entry.ftq_value),
                                ftq_offset=int(entry.ftq_offset), exception_bits=int(entry.exception_bits))
        if self._replay_trace is not None or self.active["optional_stage1_fault_vpn"] is not None:
            self._validate_speculative_exceptions()
        expected_ptw_request_keys = set(self.active["required_ptw_request_keys"])
        if not expected_ptw_request_keys.issubset(self.active["requested_ptw_request_keys"]):
            missing.append("ptw_request")
        if not expected_ptw_request_keys.issubset(self.active["responded_ptw_request_keys"]):
            missing.append("ptw_response")
        if self.active["expected_path"] == "fault":
            if not self.active["fault_seen"]:
                missing.append("cfvec_exception")
        else:
            missing_fetches = [
                int(item["pa"])
                for item in self.active.get("required_fetches", self.active["expected_fetches"])
                if int(item["pa"]) not in self.active["observed_fetch_pas"]
            ]
            if missing_fetches:
                missing.append(f"fetch_block_{missing_fetches}")
        observed_gpaddrs = {int(item["gpaddr"]) for item in self.active["observed_gpaddr_writes"]}
        # Later pages may be translated speculatively but cannot commit a fault after the first fault.
        first_fault_page = self.active["first_fault_page"]
        for expected in self.active["expected_gpaddr_writes"]:
            if first_fault_page is not None and int(expected["page"]) != first_fault_page:
                continue
            if int(expected["gpaddr"]) not in observed_gpaddrs:
                missing.append(f"gpaddr_write_page_{expected['page']}")
        if self.active["unattributed_cfvec_occurrences"]:
            identities = [dict(item) for item in self.active["unattributed_cfvec_occurrences"]]
            self._error(
                getattr(self.env, "current_cycle", 0),
                "unattributed_cfvec_exception",
                count=sum(int(item["count"]) for item in identities),
                identities=identities,
            )
        if missing:
            self._error(getattr(self.env, "current_cycle", 0), "missing_observation", missing=missing)
        if self.errors:
            raise AssertionError(f"translation checker failed: {self.errors}")
        return self.get_stats()

    def get_stats(self) -> dict:
        return {
            "active": self.get_active(),
            "error_count": len(self.errors),
            "errors": [dict(error) for error in self.errors],
            "records": [dict(record) for record in self.records],
        }

    def set_speculative_request_policy(self, *, allow_before_response: bool) -> None:
        if self.active is not None:
            self.active["allow_speculative_before_response"] = bool(allow_before_response)

    def set_fetch_observation_ready(self, *, ready: bool) -> None:
        if self.active is not None:
            self.active["fetch_observation_ready"] = bool(ready)

    def set_early_ptw_context(self, context: dict[str, int]) -> None:
        if self.active is not None:
            self.active["early_ptw_context"] = dict(context)

    def discard_pending_ptw_responses(self, cycle: int, *, agent_dropped: int) -> None:
        if self.active is None or int(agent_dropped) <= 0:
            return
        pending = len(self._ptw_requests)
        self._ptw_requests.clear()
        self._record(
            cycle,
            "sfence_dropped_ptw_requests",
            oracle_pending=pending,
            agent_dropped=int(agent_dropped),
        )

    def disarm(self) -> None:
        if self.active is not None:
            self._record(getattr(self.env, "current_cycle", 0), "disarmed")
        self.active = None

    def clear(self) -> None:
        self.active = None
        self.errors.clear()
        self.records.clear()
        self._ptw_requests.clear()
        self._replay_trace = None
        self._replay_faults.clear()
        self._ftq_writes.clear()
        self._commits.clear()
        self._control_redirects.clear()


__all__ = ["TranslationScenarioChecker"]

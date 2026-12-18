from __future__ import annotations

import logging
import os
from contextlib import contextmanager
from importlib import import_module
from pathlib import Path
from typing import Any, Callable, Dict, Optional

from ..agents.backend_agent import BackendAgent
from ..agents.icache_agent import ICacheAgent
from ..agents.icache_control_agent import ICacheControlAgent
from ..agents.icache_ecc_injection_agent import ICacheECCInjectionAgent
from ..agents.ptw_agent import PTWAgent
from ..agents.uncache_agent import UncacheAgent
from ..checkers.frontend_flow_checker import FrontendFlowChecker
from ..checkers.fence_i_protocol_checker import FenceIProtocolChecker
from ..checkers.fallthrough_reference_checker import FallThroughReferenceChecker
from ..checkers.mbtb_reference_checker import MbtbReferenceChecker
from ..checkers.ptw_checker import PTWFullPpnChecker, PTWRespInputChecker
from ..checkers.ras_reference_checker import RasReferenceChecker
from ..checkers.translation_scenario_checker import TranslationScenarioChecker
from ..checkers.ubtb_reference_checker import UbtbReferenceChecker
from .backend_model import BackendModel
from .transactions import FenceITransaction
from ..bundles import (
    BackendCfVecBundle,
    BackendFromFtqBundle,
    BackendFromIfuBundle,
    BackendStatusBundle,
    BackendToFtqBundle,
    BackendToIBufBundle,
    BackendWfiBundle,
    CSRControlBundle,
    ClockResetBundle,
    DFTControlBundle,
    EccErrorBundle,
    FrontendPerformanceBundle,
    ICacheBundle,
    ICacheControlBundle,
    PTWBundle,
    SoftPrefetchBundle,
    TlbCsrBundle,
    UncacheBundle,
    bind_bundle_required,
)
from toffee.bundle import DummySignal
from ..support.env_config import DEFAULT_ENV_CONFIG, EnvConfig
from ..support.logging_utils import configure_env_logging, parse_log_level
from ..support.pmp_pma import (
    PmpPmaConfig,
    csr_addresses_for_entry,
    encode_pmp_pma_addr,
    encode_pmp_pma_cfg,
)
from ..support.signal_utils import read_internal_signal
from ..support.ftq_write_identity import read_ftq_write_flag
from ..runtime.pylib import frontend_itlb_ptw_req_get_gpa_path
from ..support.bpu_ftq_scheduler import BpuFtqScheduler
from ..model import GoldenTrace, MemoryModel, PageTableModel
from ..model.backend_runtime import CfVecCycleSnapshot
from ..checkers.branch_checker import BranchChecker
from ..monitors.frontend_monitor import FrontendMonitor


class FrontendEnv:
    def __init__(
        self,
        dut,
        memory_model: Optional[MemoryModel] = None,
        page_table_model: Optional[PageTableModel] = None,
        register_callbacks: bool = True,
        log_level: Optional[str] = None,
        event_sink: Optional[Callable[[Dict], None]] = None,
        config: Optional[EnvConfig] = None,
        bp_ctrl_ubtb_enable: int = 1,
        bp_ctrl_abtb_enable: int = 1,
        bp_ctrl_mbtb_enable: int = 1,
        bp_ctrl_tage_enable: int = 1,
        bp_ctrl_sc_enable: int = 1,
        bp_ctrl_ittage_enable: int = 1,
        bp_ctrl_ras_enable: int = 1,
        reference_model_enable: Optional[bool] = None,
        reference_model_strict: Optional[bool] = None,
    ) -> None:
        configure_env_logging(log_level)
        self.logger = logging.getLogger("env.frontend_env")
        self.dut = dut
        self.waveform_path: Optional[str] = None
        self.line_coverage_path: Optional[str] = None
        self.functional_coverage = None
        self.event_sink = event_sink
        self.config = config or DEFAULT_ENV_CONFIG
        self.itlb_ptw_req_get_gpa_path = frontend_itlb_ptw_req_get_gpa_path()
        self._nemu_sync_module: Optional[Any] = None
        self._nemu_sync_adapter_spec: Optional[str] = None
        self._nemu_satp_override: Optional[int] = None
        self._nemu_vsatp_override: Optional[int] = None
        self._nemu_hgatp_override: Optional[int] = None
        self.current_cycle = 0
        self.translation_epoch = 0
        self._pre_drive_cycle_observers = []
        self._cycle_observers = []
        self.csr_write_log = []
        self._pmp_pma_cfg_words = {"pmp": {}, "pma": {}}
        self._pma_napot_entries: Dict[int, tuple[int, int, bool]] = {}
        self.bp_ctrl_ubtb_enable = 1 if int(bp_ctrl_ubtb_enable) else 0
        self.bp_ctrl_abtb_enable = 1 if int(bp_ctrl_abtb_enable) else 0
        self.bp_ctrl_mbtb_enable = 1 if int(bp_ctrl_mbtb_enable) else 0
        self.bp_ctrl_tage_enable = 1 if int(bp_ctrl_tage_enable) else 0
        self.bp_ctrl_sc_enable = 1 if int(bp_ctrl_sc_enable) else 0
        self.bp_ctrl_ittage_enable = 1 if int(bp_ctrl_ittage_enable) else 0
        self.bp_ctrl_ras_enable = 1 if int(bp_ctrl_ras_enable) else 0
        self.memory = memory_model or MemoryModel()
        self.page_table = page_table_model or PageTableModel(mode=self.config.ptw.mode)
        self._create_interfaces()
        self._apply_collaborators(self._create_collaborators())
        self._configure_collaborators(explicit_page_table=page_table_model is not None)
        self._bind_collaborators()
        self._connect_collaborators()
        self.icache_ecc_agent = ICacheECCInjectionAgent(self)
        self.bpu_ftq_scheduler = BpuFtqScheduler(self)
        if reference_model_enable is None:
            reference_model_enable = os.getenv(
                "TB_ENABLE_REFERENCE_MODEL", "1"
            ).strip().lower() not in {"0", "false", "off", "no"}
        self.reference_model_enabled = bool(reference_model_enable)
        if reference_model_strict is None:
            reference_model_strict = os.getenv(
                "TB_REFERENCE_MODEL_STRICT", "0"
            ).strip().lower() not in {"0", "false", "off", "no"}
        self.reference_model_strict = bool(reference_model_strict)
        self.fallthrough_checker = None
        self.mbtb_checker = None
        self.ubtb_checker = None
        self.ras_checker = None
        if self.reference_model_enabled and not getattr(dut, "_is_fake_frontend_dut", False):
            self.fallthrough_checker = FallThroughReferenceChecker(
                strict=self.reference_model_strict
            )
            self.register_cycle_observer(self.fallthrough_checker.on_cycle)
            self.mbtb_checker = MbtbReferenceChecker(strict=self.reference_model_strict)
            self.register_cycle_observer(self.mbtb_checker.on_cycle)
            self.ubtb_checker = UbtbReferenceChecker(strict=self.reference_model_strict)
            self.register_cycle_observer(self.ubtb_checker.on_cycle)
            self.ras_checker = RasReferenceChecker(strict=self.reference_model_strict)
            self.register_cycle_observer(self.ras_checker.on_cycle)

        self._init_inputs()
        self._register_callbacks(register_callbacks)
        self.logger.info("frontend env initialized")
        self._emit_event("session.init", {"register_callbacks": bool(register_callbacks)})

    def set_event_sink(self, sink: Optional[Callable[[Dict], None]]) -> None:
        self.event_sink = sink
        for collaborator in self._bindable_collaborators():
            collaborator.set_event_sink(sink)

    def register_cycle_observer(self, observer: Callable[[int, "FrontendEnv"], None]) -> None:
        self._cycle_observers.append(observer)

    def register_pre_drive_cycle_observer(
        self, observer: Callable[[int, "FrontendEnv"], None]
    ) -> None:
        self._pre_drive_cycle_observers.append(observer)

    def _create_collaborators(self) -> Dict[str, object]:
        backend_random_seed = os.getenv(
            "TB_BACKEND_RANDOM_SEED", os.getenv("TB_SEED", "1")
        ).strip()
        branch_checker = BranchChecker()
        return {
            "branch_checker": branch_checker,
            "monitor": FrontendMonitor(),
            "flow_checker": FrontendFlowChecker(memory=self.memory, page_table=self.page_table, branch_checker=branch_checker),
            "fence_i_checker": FenceIProtocolChecker(
                require_internal_probes=not bool(
                    getattr(self.dut, "_is_fake_frontend_dut", False)
                )
            ),
            "icache_agent": ICacheAgent(self.memory),
            "icache_control_agent": ICacheControlAgent(),
            "uncache_agent": UncacheAgent(self.memory),
            "ptw_agent": PTWAgent(self.page_table),
            "ptw_full_ppn_checker": PTWFullPpnChecker(),
            "ptw_resp_input_checker": PTWRespInputChecker(),
            "translation_checker": TranslationScenarioChecker(),
            "backend_agent": BackendAgent(),
            "backend_model": BackendModel(
                ftq_size=self.config.backend.ftq_size,
                ibuf_watchdog_threshold=self.config.backend.ibuf_watchdog_threshold,
                safe_pc=self.config.backend.safe_pc,
                instruction_commit_width=self.config.backend.instruction_commit_width,
                resolve_min_delay=self.config.backend.resolve_min_delay,
                resolve_max_delay=self.config.backend.resolve_max_delay,
                redirect_min_delay=self.config.backend.redirect_min_delay,
                redirect_max_delay=self.config.backend.redirect_max_delay,
                commit_min_delay=self.config.backend.commit_min_delay,
                commit_max_delay=self.config.backend.commit_max_delay,
                auto_redirect_on_golden_mispredict=self.config.backend.auto_redirect_on_golden_mispredict,
                backend_mode=self.config.backend.backend_mode,
                random_seed=int(backend_random_seed or "1", 0),
            ),
        }

    def _apply_collaborators(self, collaborators: Dict[str, object]) -> None:
        self.branch_checker = collaborators["branch_checker"]
        self.monitor = collaborators["monitor"]
        self.flow_checker = collaborators["flow_checker"]
        self.fence_i_checker = collaborators["fence_i_checker"]
        self.icache_agent = collaborators["icache_agent"]
        self.icache_control_agent = collaborators["icache_control_agent"]
        self.uncache_agent = collaborators["uncache_agent"]
        self.ptw_agent = collaborators["ptw_agent"]
        self.ptw_full_ppn_checker = collaborators["ptw_full_ppn_checker"]
        self.ptw_resp_input_checker = collaborators["ptw_resp_input_checker"]
        self.translation_checker = collaborators["translation_checker"]
        self.translation_oracle = self.translation_checker
        self.backend_agent = collaborators["backend_agent"]
        self.backend_model = collaborators["backend_model"]

    def _configure_collaborators(self, explicit_page_table: bool = False) -> None:
        self.icache_agent.configure(
            hit_latency=self.config.icache.hit_latency,
            miss_latency=self.config.icache.miss_latency,
            miss_rate=self.config.icache.miss_rate,
            seed=self.config.icache.seed,
            back_to_back_rate=self.config.icache.back_to_back_rate,
        )
        self.uncache_agent.configure(
            latency=self.config.uncache.latency,
            mmio_latency=self.config.uncache.mmio_latency,
        )
        self.ptw_agent.configure(
            latency=self.config.ptw.latency,
            latency_max=self.config.ptw.latency_max,
            mode=(None if explicit_page_table else self.config.ptw.mode),
            response_source=self.config.ptw.response_source,
            compare_drive_source=self.config.ptw.compare_drive_source,
            nemu_ptw_adapter=self.config.ptw.nemu_ptw_adapter,
            req_ready_strategy=self.config.ptw.req_ready_strategy,
            req_ready_probability=self.config.ptw.req_ready_probability,
            req_ready_high_cycles=self.config.ptw.req_ready_high_cycles,
            req_ready_low_cycles=self.config.ptw.req_ready_low_cycles,
            seed=self.config.ptw.seed,
            flush_pending_on_sfence=self.config.ptw.flush_pending_on_sfence,
            strict_bare_mode=self.config.ptw.strict_bare_mode,
        )

    @staticmethod
    def _write(signal, value: int) -> None:
        try:
            signal.value = int(value)
        except Exception:
            return

    @staticmethod
    def _read(signal, default: int = 0) -> int:
        try:
            value = getattr(signal, "value", None)
            return default if value is None else int(value)
        except Exception:
            return default

    def _create_interfaces(self) -> None:
        self.clock_reset = bind_bundle_required(ClockResetBundle, self.dut)
        self.csr_ctrl_if = bind_bundle_required(CSRControlBundle, self.dut)
        self.tlb_csr_if = bind_bundle_required(TlbCsrBundle, self.dut)
        self.dft_ctrl_if = bind_bundle_required(DFTControlBundle, self.dut)
        self.soft_prefetch_if = bind_bundle_required(SoftPrefetchBundle, self.dut)
        self.ecc_error_if = bind_bundle_required(EccErrorBundle, self.dut)
        self.icache_if = bind_bundle_required(ICacheBundle, self.dut)
        self.icache_control_if = bind_bundle_required(ICacheControlBundle, self.dut)
        self.uncache_if = bind_bundle_required(UncacheBundle, self.dut)
        self.ptw_if = bind_bundle_required(PTWBundle, self.dut)
        self.backend_cfvec_if = bind_bundle_required(BackendCfVecBundle, self.dut)
        self.backend_status_if = bind_bundle_required(BackendStatusBundle, self.dut)
        self.backend_from_ftq_if = bind_bundle_required(BackendFromFtqBundle, self.dut)
        self.backend_from_ifu_if = bind_bundle_required(BackendFromIfuBundle, self.dut)
        self.backend_to_ftq_if = bind_bundle_required(BackendToFtqBundle, self.dut)
        self.backend_to_ibuf_if = bind_bundle_required(BackendToIBufBundle, self.dut)
        self.backend_wfi_if = bind_bundle_required(BackendWfiBundle, self.dut)
        self.performance_if = bind_bundle_required(FrontendPerformanceBundle, self.dut)

    def _bind_collaborators(self) -> None:
        self.icache_agent.bind(self.icache_if)
        self.icache_control_agent.bind(self.icache_control_if)
        self.uncache_agent.bind(self.uncache_if)
        self.ptw_agent.bind(self.ptw_if)
        self.ptw_agent.set_request_context_provider(self._build_ptw_request_context)
        self.ptw_agent.set_nemu_sync_hook(self._sync_nemu_ptw_state)
        self.ptw_full_ppn_checker.bind_env(self)
        self.ptw_resp_input_checker.bind_env(self)
        self.translation_checker.bind_env(self)
        self.fence_i_checker.bind_env(self)
        self.backend_agent.bind(
            to_ftq_if=self.backend_to_ftq_if,
            to_ibuf_if=self.backend_to_ibuf_if,
            status_if=self.backend_status_if,
            wfi_if=self.backend_wfi_if,
            fencei_signal=self.clock_reset.io_fencei,
        )
        self.monitor.bind_cfvec(self.backend_cfvec_if)
        self.monitor.bind_backend_to_ftq(self.backend_to_ftq_if)
        self.monitor.bind_backend_to_ibuf(self.backend_to_ibuf_if)
        self.monitor.bind_backend_from_ifu(self.backend_from_ifu_if)
        self.monitor.bind_icache(self.icache_if)
        self.monitor.bind_uncache(self.uncache_if)
        self.monitor.bind_icache_control(self.icache_control_if)
        self.monitor.bind_ptw_context(self.tlb_csr_if)
        self.monitor.bind_observation_interfaces(
            from_ftq_if=self.backend_from_ftq_if,
            ptw_if=self.ptw_if,
            ptw_get_gpa_provider=lambda: read_internal_signal(self.dut, self.itlb_ptw_req_get_gpa_path),
            ftq_write_flag_provider=lambda index: read_ftq_write_flag(self.dut, index),
        )
        self.flow_checker.bind_monitor(self.monitor)
        if hasattr(self.backend_model, "bind_interfaces"):
            self.backend_model.bind_interfaces(
                to_ftq_if=self.backend_to_ftq_if,
                cfvec_if=self.backend_cfvec_if,
                from_ftq_if=self.backend_from_ftq_if,
                to_ibuf_if=self.backend_to_ibuf_if,
                status_if=self.backend_status_if,
                wfi_if=self.backend_wfi_if,
                fencei_signal=self.clock_reset.io_fencei,
            )
        else:
            self.backend_model.bind(self.dut)
        for collaborator in self._bindable_collaborators():
            collaborator.set_event_sink(self.event_sink)

    def _connect_collaborators(self) -> None:
        self.monitor.attach_checker(self.flow_checker)
        self.flow_checker.attach_backend_model(self.backend_model)
        self.backend_model.attach_env(self)
        self.backend_model.attach_monitor(self.flow_checker)
        self.backend_model.attach_branch_checker(self.branch_checker)

    def _register_callbacks(self, register_callbacks: bool) -> None:
        if register_callbacks:
            self.dut.StepRis(self._on_clock_edge)

    def _bindable_collaborators(self) -> tuple:
        return (
            self.icache_agent,
            self.icache_control_agent,
            self.uncache_agent,
            self.ptw_agent,
            self.ptw_full_ppn_checker,
            self.ptw_resp_input_checker,
            self.translation_checker,
            self.flow_checker,
            self.fence_i_checker,
            self.backend_model,
        )

    @staticmethod
    def _compose_nemu_satp(mode: int, asid: int, ppn: int) -> int:
        return ((int(mode) & 0xF) << 60) | ((int(asid) & 0xFFFF) << 44) | (int(ppn) & ((1 << 44) - 1))

    @staticmethod
    def _compose_nemu_hgatp(mode: int, vmid: int, ppn: int) -> int:
        return ((int(mode) & 0xF) << 60) | ((int(vmid) & 0x3FFF) << 44) | (int(ppn) & ((1 << 44) - 1))

    def _build_ptw_request_context(self, raw_context: Dict[str, int]) -> Dict[str, int]:
        satp_mode = raw_context["satp_mode"]
        vsatp_mode = raw_context["vsatp_mode"]
        hgatp_mode = raw_context["hgatp_mode"]
        satp_full = self._nemu_satp_override
        if satp_full is None:
            satp_full = self._compose_nemu_satp(satp_mode, raw_context["satp_asid"], raw_context["satp_ppn"])
        vsatp_full = self._nemu_vsatp_override
        if vsatp_full is None:
            vsatp_full = self._compose_nemu_satp(vsatp_mode, raw_context["vsatp_asid"], raw_context["vsatp_ppn"])
        hgatp_full = self._nemu_hgatp_override
        if hgatp_full is None:
            hgatp_full = self._compose_nemu_hgatp(hgatp_mode, raw_context["hgatp_vmid"], raw_context["hgatp_ppn"])
        return {
            "cycle": raw_context["cycle"],
            **{
                key: raw_context[key]
                for key in (
                    "priv_imode", "satp_mode", "vsatp_mode", "hgatp_mode",
                    "sfence_valid", "sfence_bits_rs1", "sfence_bits_rs2",
                    "sfence_bits_addr", "sfence_bits_id", "sfence_bits_hv", "sfence_bits_hg",
                )
            },
            "satp": int(satp_full),
            "vsatp": int(vsatp_full),
            "hgatp": int(hgatp_full),
            "virt": int(raw_context["priv_virt"]),
        }

    def _get_nemu_sync_module(self) -> Any:
        adapter_spec = str(self.ptw_agent.nemu_ptw_adapter or self.config.ptw.nemu_ptw_adapter or "")
        if self._nemu_sync_module is not None and self._nemu_sync_adapter_spec == adapter_spec:
            return self._nemu_sync_module
        if ":" not in adapter_spec:
            raise RuntimeError(f"invalid NEMU PTW adapter spec: {adapter_spec!r}")
        module_name, _ = adapter_spec.split(":", 1)
        module = import_module(module_name)
        required = ("sync_memory", "sync_sv39_page_table", "sync_sv39x4_page_table")
        if any(not hasattr(module, name) for name in required):
            raise RuntimeError(
                f"NEMU PTW adapter module {module_name!r} does not expose "
                "sync_memory/sync_sv39_page_table/sync_sv39x4_page_table"
            )
        self._nemu_sync_module = module
        self._nemu_sync_adapter_spec = adapter_spec
        return module

    def _iter_memory_ranges(self):
        mem_items = sorted((int(addr), int(val) & 0xFF) for addr, val in self.memory.mem.items())
        if not mem_items:
            return
        pmem_base = int(os.environ.get("FRONTEND_NEMU_PMEM_BASE", "0x80000000"), 0)
        start = None
        prev = None
        buf = bytearray()
        for addr, value in mem_items:
            if addr < pmem_base:
                continue
            if start is None:
                start = addr
                prev = addr
                buf = bytearray([value])
                continue
            if addr == prev + 1:
                buf.append(value)
            else:
                yield start, bytes(buf)
                start = addr
                buf = bytearray([value])
            prev = addr
        if start is not None and buf:
            yield start, bytes(buf)

    @staticmethod
    def _align_up(value: int, alignment: int) -> int:
        alignment = max(1, int(alignment))
        return (int(value) + alignment - 1) & ~(alignment - 1)

    def _pick_nemu_page_table_base(self, *, slot: int = 0, alignment: int = 0x1000, stride: int = 0x400000) -> int:
        override = os.environ.get("FRONTEND_NEMU_PGTABLE_BASE", "").strip()
        if override:
            base = int(override, 0)
            return self._align_up(base + int(slot) * int(stride), int(alignment))
        if not self.memory.mem:
            base = 0x81000000
            return self._align_up(base + int(slot) * int(stride), int(alignment))
        high_addr = max(int(addr) for addr in self.memory.mem.keys())
        base = self._align_up(high_addr + 0x1000, int(alignment))
        return self._align_up(base + int(slot) * int(stride), int(alignment))

    def _pick_nemu_page_table_roots(self) -> Dict[str, int]:
        return {
            "satp": self._pick_nemu_page_table_base(slot=0, alignment=0x1000, stride=0x400000),
            "vsatp": self._pick_nemu_page_table_base(slot=0, alignment=0x1000, stride=0x400000),
            "hgatp": self._pick_nemu_page_table_base(slot=1, alignment=0x4000, stride=0x400000),
        }

    def _clear_nemu_ptw_overrides(self) -> None:
        self._nemu_satp_override = None
        self._nemu_vsatp_override = None
        self._nemu_hgatp_override = None

    @staticmethod
    def _page_table_entries(pte_map) -> list[dict]:
        entries = []
        for vpn, pte in sorted(pte_map.items()):
            entries.append(
                {
                    "vpn": int(vpn),
                    "ppn": int(pte.ppn),
                    "v": int(pte.v),
                    "r": int(pte.r),
                    "w": int(pte.w),
                    "x": int(pte.x),
                    "u": int(pte.u),
                    "g": int(pte.g),
                    "a": int(pte.a),
                    "d": int(pte.d),
                    "n": int(pte.n),
                    "pbmt": int(pte.pbmt),
                    "level": int(pte.level),
                    "asid": int(pte.asid),
                    "vmid": int(pte.vmid),
                }
            )
        return entries

    def _sync_nemu_ptw_state(self, *, ptw_context: Dict[str, int], **_request: Any) -> None:
        if self.page_table.mode != "sv39" or self.csr_ctrl_if is None:
            self._clear_nemu_ptw_overrides()
            return
        module = self._get_nemu_sync_module()

        self._clear_nemu_ptw_overrides()
        roots = self._pick_nemu_page_table_roots()
        stage1_entries = self._page_table_entries(self.page_table.pte_map)
        stage2_entries = self._page_table_entries(self.page_table.stage2_pte_map)

        satp_mode = ptw_context["satp_mode"]
        satp_asid = ptw_context["satp_asid"]
        vsatp_mode = ptw_context["vsatp_mode"]
        vsatp_asid = ptw_context["vsatp_asid"]
        hgatp_mode = ptw_context["hgatp_mode"]
        hgatp_vmid = ptw_context["hgatp_vmid"]

        stage1_root_ppn = None
        if int(satp_mode) != 0 or int(vsatp_mode) != 0:
            stage1_root_ppn = module.sync_sv39_page_table(stage1_entries, root_paddr=roots["satp"])

        if int(satp_mode) != 0 and stage1_root_ppn is not None:
            self._nemu_satp_override = self._compose_nemu_satp(satp_mode, satp_asid, stage1_root_ppn)
        if int(vsatp_mode) != 0 and stage1_root_ppn is not None:
            self._nemu_vsatp_override = self._compose_nemu_satp(vsatp_mode, vsatp_asid, stage1_root_ppn)
        if int(hgatp_mode) != 0:
            stage2_root_ppn = module.sync_sv39x4_page_table(stage2_entries, root_paddr=roots["hgatp"])
            self._nemu_hgatp_override = self._compose_nemu_hgatp(hgatp_mode, hgatp_vmid, stage2_root_ppn)

        self.logger.debug(
            "synced NEMU PTW state: s1_entries=%d s2_entries=%d satp=0x%x vsatp=0x%x hgatp=0x%x",
            len(stage1_entries),
            len(stage2_entries),
            int(self._nemu_satp_override or 0),
            int(self._nemu_vsatp_override or 0),
            int(self._nemu_hgatp_override or 0),
        )
        for paddr, payload in self._iter_memory_ranges():
            module.sync_memory(int(paddr), payload)

    def _begin_backend_cycle(self, cycle: int) -> CfVecCycleSnapshot:
        self.backend_model.begin_cycle(cycle)
        snapshot = self.monitor.cycle_snapshot
        if snapshot is None or snapshot.cycle != int(cycle):
            raise AssertionError("FrontendMonitor has no current pre-backend observation")
        self.backend_model.consume_backend_observation(snapshot.backend)
        self.backend_model.accept_cfvec_snapshot(snapshot.cfvec)
        return snapshot.cfvec

    def _drive_backend_cycle(self, cycle: int) -> None:
        actions = self.backend_model.plan_cycle_actions()
        if bool(actions.fencei_valid) and actions.fence_i is not None:
            raise AssertionError(
                "automatic architecture fence.i pulse conflicts with an explicit "
                "fence.i transaction"
            )
        if actions.fencei_valid is not None:
            self.clock_reset.io_fencei.value = int(actions.fencei_valid)
        if actions.sfence_payload is not None:
            sfence = actions.sfence_payload
            self.ptw_if.sfence_bits_addr.value = int(sfence.get("addr", 0))
            self.ptw_if.sfence_bits_rs1.value = int(sfence.get("rs1", 0))
            self.ptw_if.sfence_bits_rs2.value = int(sfence.get("rs2", 0))
            self.ptw_if.sfence_bits_id.value = int(sfence.get("id", 0))
            self.ptw_if.sfence_bits_hv.value = int(sfence.get("hv", 0))
            self.ptw_if.sfence_bits_hg.value = int(sfence.get("hg", 0))
            self.ptw_if.sfence_valid.value = int(sfence.get("valid", 0))
        self.backend_agent.start_cycle(actions.can_accept, actions.wfi_req, actions.backend_empty)
        if self.backend_model.backend_mode == "auto_bin":
            self.backend_agent.drive_vtype_commit(actions.vtype_commit)
        self.backend_agent.drive_commit(actions.commit_entry)
        if hasattr(self.backend_model, "commit_entry_driven"):
            self.backend_model.commit_entry_driven(actions.commit_entry)
        self.backend_agent.drive_resolves(actions.resolve_entries)
        self.backend_agent.drive_ftq_idx_ahead(actions.ftq_idx_ahead)
        redirect_payload = actions.redirect_payload
        redirect_fence = (
            redirect_payload.get("fence_i_transaction")
            if redirect_payload is not None
            else None
        )
        if actions.fence_i is not None:
            if redirect_payload is not None and redirect_fence != actions.fence_i:
                raise AssertionError(
                    "fence.i pulse conflicts with a non-transaction redirect"
                )
            same_cycle_redirect = redirect_fence == actions.fence_i
            self.backend_agent.drive_fence_i(
                actions.fence_i,
                redirect_payload if same_cycle_redirect else None,
            )
            self.fence_i_checker.expect_fencei_drive(actions.fence_i, cycle)
            if same_cycle_redirect:
                self.fence_i_checker.expect_redirect_drive(
                    actions.fence_i, redirect_payload, cycle
                )
        elif redirect_payload is not None:
            self.backend_agent.drive_redirect(redirect_payload)
            if isinstance(redirect_fence, FenceITransaction):
                self.fence_i_checker.expect_redirect_drive(
                    redirect_fence, redirect_payload, cycle
                )

    def _emit_event(self, event_type: str, payload: Dict, level: str = "INFO") -> None:
        if self.event_sink is None:
            return
        evt = {
            "type": event_type,
            "source": "frontend_env",
            "cycle": int(self.current_cycle),
            "level": level,
            "payload": payload,
        }
        self.event_sink(evt)

    def _init_inputs(self) -> None:
        self.clock_reset.drive_idle(reset_vector_addr=0x40000000)
        self.csr_ctrl_if.drive_idle(
            ubtb_enable=self.bp_ctrl_ubtb_enable,
            abtb_enable=self.bp_ctrl_abtb_enable,
            mbtb_enable=self.bp_ctrl_mbtb_enable,
            tage_enable=self.bp_ctrl_tage_enable,
            sc_enable=self.bp_ctrl_sc_enable,
            ittage_enable=self.bp_ctrl_ittage_enable,
            ras_enable=self.bp_ctrl_ras_enable,
        )
        self.tlb_csr_if.drive_idle()
        self.dft_ctrl_if.drive_idle()
        self.soft_prefetch_if.drive_idle()
        self.icache_if.drive_idle()
        self.icache_control_if.drive_idle()
        self.uncache_if.drive_idle()
        self.ptw_if.drive_idle()
        self.backend_status_if.drive_idle()
        self.backend_to_ftq_if.drive_idle()
        self.backend_to_ibuf_if.drive_idle()
        self.backend_wfi_if.drive_idle()

    def _on_clock_edge(self, cycle: int) -> None:
        self.current_cycle = int(cycle)
        for observer in list(self._pre_drive_cycle_observers):
            observer(int(cycle), self)
        in_reset = bool(self._read(self.clock_reset.reset, 0))
        if not in_reset and self._read(self.backend_to_ibuf_if.walk_vtype_valid):
            if not self._read(self.backend_to_ibuf_if.resuming_vtype):
                raise AssertionError(
                    "walkVType.valid requires resumingVType in the same cycle"
                )
        if in_reset:
            self.clock_reset.io_fencei.value = 0
            self.ptw_if.sfence_valid.value = 0
            self.icache_agent.reset()
            self.icache_control_agent.reset()
            self.uncache_agent.reset()
            self.ptw_agent.reset()
            self.fence_i_checker.on_hardware_reset(cycle)
        else:
            empty_uncache_ftq = self.monitor.capture_empty_uncache_ftq(self.dut)
            icache_request = self.monitor.capture_icache_request(cycle)
            self.icache_agent.on_clock_edge(cycle, icache_request)
            icache_control = self.monitor.capture_icache_control(cycle)
            self.icache_control_agent.on_clock_edge(cycle, icache_control)
            uncache_request = self.monitor.capture_uncache_request(cycle)
            self.uncache_agent.on_clock_edge(cycle, uncache_request)
            ptw_flushes_before = int(self.ptw_agent.sfence_dropped_responses)
            ptw_inputs = self.monitor.capture_ptw_agent_inputs(cycle)
            self.ptw_agent.on_clock_edge(cycle, ptw_inputs)
            ptw_flushes_after = int(self.ptw_agent.sfence_dropped_responses)
            if ptw_flushes_after > ptw_flushes_before:
                self.translation_checker.discard_pending_ptw_responses(
                    int(cycle), agent_dropped=ptw_flushes_after - ptw_flushes_before
                )
            self.monitor.capture_cycle_observation(cycle, empty_uncache_ftq=empty_uncache_ftq)
            self.ptw_full_ppn_checker.on_clock_edge(cycle)
            self.ptw_resp_input_checker.on_clock_edge(cycle)
            self.fence_i_checker.on_clock_edge(cycle, self.monitor.cycle_snapshot)
        if in_reset:
            self.backend_model.on_hardware_reset(cycle)
            self.backend_agent.drive_reset_idle()
            self.monitor.on_hardware_reset()
            self.flow_checker.on_hardware_reset(
                cycle, self._read(self.clock_reset.io_reset_vector_addr, 0) << 1,
            )
            # An armed oracle is not silently completed/disarmed. Its existing
            # evidence/errors remain, but reset cycles are not transactions.
        else:
            self._begin_backend_cycle(cycle)
            self.flow_checker.on_clock_edge(cycle)
            self.translation_checker.on_clock_edge(cycle)
            self._drive_backend_cycle(cycle)
        # Cycle observers run after the environment has driven backend and
        # agent state.  Native Toffee direct models use a read-once snapshot;
        # start it at this same post-drive boundary so observers and the
        # later StepRis coverage callback read the identical DUT values.
        coverage = getattr(self, "functional_coverage", None)
        begin_snapshot = getattr(coverage, "begin_cycle_snapshot", None)
        if callable(begin_snapshot) and getattr(
            coverage, "native_toffee_runtime_enabled", False
        ):
            begin_snapshot(int(cycle))
        for observer in list(self._cycle_observers):
            observer(int(cycle), self)
        self._emit_event("clock.tick", {"cycle": int(cycle)}, level="DEBUG")

    def step(self, cycles: int = 1) -> int:
        return self.dut.Step(int(cycles))

    def issue_fence_i(
        self,
        *,
        target_pc: int,
        transaction_id: Optional[str] = None,
        source_pc: Optional[int] = None,
        source_ftq_flag: Optional[int] = None,
        source_ftq_value: Optional[int] = None,
        source_ftq_offset: Optional[int] = None,
        redirect_level: int = 0,
        delay_cycles: int = 0,
        redirect_delay_cycles: int = 1,
        timeout_cycles: int = 64,
    ) -> FenceITransaction:
        """Queue one architectural fence.i plus redirect transaction."""
        transaction = self.backend_model.queue_fence_i(
            transaction_id=transaction_id,
            target_pc=int(target_pc),
            source_pc=source_pc,
            source_ftq_flag=source_ftq_flag,
            source_ftq_value=source_ftq_value,
            source_ftq_offset=source_ftq_offset,
            redirect_level=int(redirect_level),
            delay_cycles=int(delay_cycles),
            redirect_delay_cycles=int(redirect_delay_cycles),
            timeout_cycles=int(timeout_cycles),
        )
        self.fence_i_checker.register_transaction(transaction)
        return transaction

    def wait_fence_i(
        self,
        transaction: FenceITransaction,
        *,
        max_cycles: int = 128,
    ) -> dict:
        """Advance until the transaction is observed by the protocol checker."""
        if not isinstance(transaction, FenceITransaction):
            raise TypeError("wait_fence_i requires a FenceITransaction")
        deadline = int(self.current_cycle) + max(0, int(max_cycles))
        while True:
            record = self.backend_model.fence_i_record(transaction.transaction_id)
            if record["state"] == "completed":
                return record
            if record["state"] in ("failed", "cancelled"):
                fence_errors = [
                    item for item in self.fence_i_checker.get_errors()
                    if item.get("transaction_id") == transaction.transaction_id
                ]
                raise AssertionError(
                    "fence.i transaction did not complete: "
                    f"id={transaction.transaction_id} state={record['state']} "
                    f"error={record.get('error')} checker_errors={fence_errors[-2:]}"
                )
            if int(self.current_cycle) >= deadline:
                raise AssertionError(
                    "fence.i transaction timed out: "
                    f"id={transaction.transaction_id} cycle={self.current_cycle} "
                    f"max_cycles={max_cycles} record={record}"
                )
            self.step(1)

    def wait_fence_i_drive(
        self,
        transaction: FenceITransaction,
        *,
        max_cycles: int = 64,
    ) -> dict:
        """Advance until the fence.i pulse has been driven to the DUT.

        This phase boundary lets a directed test update the backing memory
        after ICache invalidation is requested but before the associated ROB
        redirect starts the recovery fetch.
        """
        if not isinstance(transaction, FenceITransaction):
            raise TypeError("wait_fence_i_drive requires a FenceITransaction")
        deadline = int(self.current_cycle) + max(0, int(max_cycles))
        while True:
            record = self.backend_model.fence_i_record(transaction.transaction_id)
            if record["state"] in ("failed", "cancelled"):
                raise AssertionError(
                    "fence.i transaction failed before pulse: "
                    f"id={transaction.transaction_id} state={record['state']} "
                    f"error={record.get('error')}"
                )
            if record.get("fencei_driven_cycle") is not None:
                return record
            if int(self.current_cycle) >= deadline:
                raise AssertionError(
                    "fence.i pulse timed out: "
                    f"id={transaction.transaction_id} cycle={self.current_cycle} "
                    f"max_cycles={max_cycles} record={record}"
                )
            self.step(1)

    @contextmanager
    def component_fence_i(self, *, cycles: Optional[int] = None, reason: str = "component"):
        """Explicitly isolate raw fence.i for ICache/MainPipe component tests."""
        self.fence_i_checker.allow_component_fencei(True)
        self._emit_event(
            "fence_i.component_mode",
            {"active": True, "cycles": cycles, "reason": reason},
            level="DEBUG",
        )
        self._write(self.clock_reset.io_fencei, 1)
        try:
            yield self
        finally:
            self._write(self.clock_reset.io_fencei, 0)
            self.fence_i_checker.allow_component_fencei(False)
            self._emit_event(
                "fence_i.component_mode",
                {"active": False, "reason": reason},
                level="DEBUG",
            )

    def observed_cfvec_pc(self, slot: int) -> int:
        return int(self.backend_model.observed_cfvec_pc(int(slot)))

    def Step(self, cycles: int = 1) -> int:
        return self.step(cycles)

    def reset(self, cycles: int = 20, *, before_release: Optional[Callable[[], None]] = None) -> None:
        self.logger.info("reset dut: cycles=%d", int(cycles))
        self._emit_event("control.reset", {"cycles": int(cycles)})
        self._pma_napot_entries.clear()
        self._write(self.clock_reset.reset, 1)
        self.step(cycles)
        if before_release is not None:
            before_release()
        self._write(self.clock_reset.reset, 0)
        self.step(1)

    def initialize(
        self,
        reset_vector: int = 0x80000000,
        bare_mode: Optional[bool] = None,
        reset_cycles: int = 20,
        *,
        before_release: Optional[Callable[[], None]] = None,
    ) -> None:
        """Compatibility entry; all startup execution lives in frontend_init."""
        from ..runtime.frontend_init import (
            FrontendInitConfig,
            InitCallback,
            initialize_frontend,
        )

        initialize_frontend(
            self,
            FrontendInitConfig(
                env_config=self.config,
                reset_vector=reset_vector,
                bare_mode=bare_mode,
                reset_cycles=reset_cycles,
                before_release=(
                    ()
                    if before_release is None
                    else (InitCallback(lambda _env: before_release()),)
                ),
            ),
        )

    def load_program(self, data: bytes, base_addr: int) -> None:
        self.memory.load_bin(data, int(base_addr))
        self.backend_model.set_explicit_injection_enabled(True)
        self.logger.info("program loaded: base=0x%x size=%d", int(base_addr), len(data))
        self._emit_event("control.load_program", {"base_addr": int(base_addr), "size": len(data)})

    def load_program_file(self, path: str, base_addr: int) -> int:
        data = Path(path).read_bytes()
        size = len(data)
        self.memory.load_bin(data, int(base_addr))
        materialized_payload_bytes = self.memory.materialize_nexus_am_loader_payload(data, int(base_addr))
        self.backend_model.set_explicit_injection_enabled(
            False,
            reason=f"bin/program-file mode active ({str(path)})",
        )
        self.logger.info(
            "program file loaded: path=%s base=0x%x size=%d materialized_payload_bytes=%d",
            path,
            int(base_addr),
            size,
            materialized_payload_bytes,
        )
        self._emit_event(
            "control.load_program",
            {
                "path": str(path),
                "base_addr": int(base_addr),
                "size": int(size),
                "materialized_payload_bytes": int(materialized_payload_bytes),
            },
        )
        return int(size)

    def load_golden_trace_file(self, path: str, start_index: int = 0) -> int:
        trace = GoldenTrace.from_file(str(path))
        materialized_bytes = self.memory.materialize_trace_instructions(trace.entries)
        self.backend_model.set_golden_trace(trace, start_cursor=int(start_index))
        self.logger.info(
            "golden trace loaded: path=%s start_index=%d entries=%d materialized_bytes=%d",
            str(path),
            int(start_index),
            len(trace.entries),
            int(materialized_bytes),
        )
        self._emit_event(
            "control.load_golden_trace",
            {
                "path": str(path),
                "entries": int(len(trace.entries)),
                "start_index": int(start_index),
                "materialized_bytes": int(materialized_bytes),
            },
        )
        return int(len(trace.entries))

    def set_bp_ctrl_enable(
        self,
        ubtb_enable: Optional[int] = None,
        abtb_enable: Optional[int] = None,
        mbtb_enable: Optional[int] = None,
        tage_enable: Optional[int] = None,
        sc_enable: Optional[int] = None,
        ittage_enable: Optional[int] = None,
        ras_enable: Optional[int] = None,
    ) -> dict:
        if ubtb_enable is not None:
            self.bp_ctrl_ubtb_enable = 1 if int(ubtb_enable) else 0
        if abtb_enable is not None:
            self.bp_ctrl_abtb_enable = 1 if int(abtb_enable) else 0
        if mbtb_enable is not None:
            self.bp_ctrl_mbtb_enable = 1 if int(mbtb_enable) else 0
        if tage_enable is not None:
            self.bp_ctrl_tage_enable = 1 if int(tage_enable) else 0
        if sc_enable is not None:
            self.bp_ctrl_sc_enable = 1 if int(sc_enable) else 0
        if ittage_enable is not None:
            self.bp_ctrl_ittage_enable = 1 if int(ittage_enable) else 0
        if ras_enable is not None:
            self.bp_ctrl_ras_enable = 1 if int(ras_enable) else 0

        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_ubtbEnable, self.bp_ctrl_ubtb_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_abtbEnable, self.bp_ctrl_abtb_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_mbtbEnable, self.bp_ctrl_mbtb_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_tageEnable, self.bp_ctrl_tage_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_scEnable, self.bp_ctrl_sc_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_ittageEnable, self.bp_ctrl_ittage_enable)
        self._write(self.csr_ctrl_if.io_csrCtrl_bpCtrl_rasEnable, self.bp_ctrl_ras_enable)

        cfg = {
            "ubtb_enable": int(self.bp_ctrl_ubtb_enable),
            "abtb_enable": int(self.bp_ctrl_abtb_enable),
            "mbtb_enable": int(self.bp_ctrl_mbtb_enable),
            "tage_enable": int(self.bp_ctrl_tage_enable),
            "sc_enable": int(self.bp_ctrl_sc_enable),
            "ittage_enable": int(self.bp_ctrl_ittage_enable),
            "ras_enable": int(self.bp_ctrl_ras_enable),
        }
        self.logger.info("bp ctrl config updated: %s", cfg)
        self._emit_event("control.bp_ctrl_enable", cfg)
        return cfg

    def pulse_tlb_csr_changes(
        self,
        *,
        satp: bool = False,
        vsatp: bool = False,
        hgatp: bool = False,
        priv_virt: bool = False,
        cycles: int = 1,
    ) -> int:
        prepared = self.prepare_tlb_csr_changes(
            satp=satp,
            vsatp=vsatp,
            hgatp=hgatp,
            priv_virt=priv_virt,
        )
        if not prepared["changed"]:
            return 0
        step_cycles = max(1, int(cycles))
        end_cycle = self.step(step_cycles)
        if end_cycle is not None:
            self.current_cycle = max(int(self.current_cycle), int(end_cycle))
        self.release_tlb_csr_changes(prepared)
        self._emit_event(
            "control.tlb_csr_changed",
            {**prepared, "cycles": step_cycles},
        )
        return step_cycles

    def prepare_tlb_csr_changes(
        self,
        *,
        satp: bool = False,
        vsatp: bool = False,
        hgatp: bool = False,
        priv_virt: bool = False,
    ) -> dict:
        """Assert TLB CSR changed inputs without advancing the DUT clock."""

        changed = {
            "satp": bool(satp),
            "vsatp": bool(vsatp),
            "hgatp": bool(hgatp),
            "priv_virt": bool(priv_virt),
        }
        signals = {
            "satp": self.tlb_csr_if.io_tlbCsr_satp_changed,
            "vsatp": self.tlb_csr_if.io_tlbCsr_vsatp_changed,
            "hgatp": self.tlb_csr_if.io_tlbCsr_hgatp_changed,
            "priv_virt": self.tlb_csr_if.io_tlbCsr_priv_virtChanged,
        }
        for name, signal in signals.items():
            if changed[name]:
                self._write(signal, 1)
        if any(changed.values()):
            self.translation_epoch += 1
        return {
            **changed,
            "changed": any(changed.values()),
            "translation_epoch": int(self.translation_epoch),
        }

    def release_tlb_csr_changes(self, prepared: dict) -> None:
        signals = {
            "satp": self.tlb_csr_if.io_tlbCsr_satp_changed,
            "vsatp": self.tlb_csr_if.io_tlbCsr_vsatp_changed,
            "hgatp": self.tlb_csr_if.io_tlbCsr_hgatp_changed,
            "priv_virt": self.tlb_csr_if.io_tlbCsr_priv_virtChanged,
        }
        for name, signal in signals.items():
            if bool(prepared.get(name, False)):
                self._write(signal, 0)

    def write_distributed_csr(self, addr: int, data: int, *, settle_cycles: int = 0) -> dict:
        """Drive one complete distributed CSR write and retain its transaction record."""

        csr_addr = int(addr)
        csr_data = int(data)
        if not 0 <= csr_addr < (1 << 12):
            raise ValueError(f"CSR address is outside the 12-bit DUT interface: 0x{csr_addr:x}")
        if not 0 <= csr_data < (1 << 64):
            raise ValueError(f"CSR data is outside the 64-bit DUT interface: 0x{csr_data:x}")
        if int(settle_cycles) < 0:
            raise ValueError("settle_cycles must be non-negative")

        self._write(self.csr_ctrl_if.io_csrCtrl_distributeCsr_w_bits_addr, csr_addr)
        self._write(self.csr_ctrl_if.io_csrCtrl_distributeCsr_w_bits_data, csr_data)
        self._write(self.csr_ctrl_if.io_csrCtrl_distributeCsr_w_valid, 1)
        start_cycle = int(self.current_cycle)
        end_cycle = self.step(1)
        if end_cycle is not None:
            self.current_cycle = max(int(self.current_cycle), int(end_cycle))
        self._write(self.csr_ctrl_if.io_csrCtrl_distributeCsr_w_valid, 0)
        if int(settle_cycles):
            end_cycle = self.step(int(settle_cycles))
            if end_cycle is not None:
                self.current_cycle = max(int(self.current_cycle), int(end_cycle))
        record = {
            "cycle": start_cycle,
            "addr": csr_addr,
            "data": csr_data,
            "settle_cycles": int(settle_cycles),
        }
        self.csr_write_log.append(record)
        self._emit_event("control.distributed_csr_write", record)
        return dict(record)

    def _write_pmp_pma_entry(
        self,
        kind: str,
        index: int,
        config: PmpPmaConfig,
        addr: int,
        *,
        size: Optional[int] = None,
        settle_cycles: int = 0,
    ) -> dict:
        normalized_kind = str(kind).lower()
        cfg_csr, addr_csr, byte_offset = csr_addresses_for_entry(normalized_kind, int(index))
        cfg_byte = encode_pmp_pma_cfg(config)
        encoded_addr = encode_pmp_pma_addr(addr, config, size=size)
        cfg_word = int(self._pmp_pma_cfg_words[normalized_kind].get(cfg_csr, 0))
        byte_mask = 0xFF << (8 * byte_offset)
        cfg_word = (cfg_word & ~byte_mask) | (cfg_byte << (8 * byte_offset))
        if config.locked:
            self.write_distributed_csr(addr_csr, encoded_addr, settle_cycles=settle_cycles)
            self.write_distributed_csr(cfg_csr, cfg_word, settle_cycles=settle_cycles)
        else:
            self.write_distributed_csr(cfg_csr, cfg_word, settle_cycles=settle_cycles)
            self.write_distributed_csr(addr_csr, encoded_addr, settle_cycles=settle_cycles)
        self._pmp_pma_cfg_words[normalized_kind][cfg_csr] = cfg_word
        if normalized_kind == "pma":
            if ((cfg_byte >> 3) & 0x3) == 3:
                self._pma_napot_entries[int(index)] = (
                    int(addr), int(addr) + int(size), bool(config.cacheable)
                )
            else:
                self._pma_napot_entries.pop(int(index), None)
        record = {
            "kind": normalized_kind,
            "index": int(index),
            "cfg": cfg_byte,
            "cfg_csr": cfg_csr,
            "addr_csr": addr_csr,
            "encoded_addr": encoded_addr,
        }
        self._emit_event(f"control.{normalized_kind}_entry_write", record)
        return record

    def pma_cacheable_for_addr(self, addr: int) -> Optional[bool]:
        for index in sorted(self._pma_napot_entries):
            start, end, cacheable = self._pma_napot_entries[index]
            if start <= int(addr) < end:
                return cacheable
        return None

    def write_pmp_entry(
        self,
        index: int,
        config: PmpPmaConfig,
        addr: int,
        *,
        size: Optional[int] = None,
        settle_cycles: int = 0,
    ) -> dict:
        return self._write_pmp_pma_entry("pmp", index, config, addr, size=size, settle_cycles=settle_cycles)

    def write_pma_entry(
        self,
        index: int,
        config: PmpPmaConfig,
        addr: int,
        *,
        size: Optional[int] = None,
        settle_cycles: int = 0,
    ) -> dict:
        return self._write_pmp_pma_entry("pma", index, config, addr, size=size, settle_cycles=settle_cycles)

    def pulse_sfence(
        self,
        *,
        addr: int = 0,
        rs1: int = 0,
        rs2: int = 0,
        ident: int = 0,
        hv: int = 0,
        hg: int = 0,
        cycles: int = 1,
        advance_translation_epoch: bool = True,
    ) -> dict:
        """Drive one SFENCE/HFENCE pulse through the public PTW bundle.

        Set ``advance_translation_epoch`` only when the caller has proved that
        the SFENCE scope cannot invalidate its currently armed scenario.
        """
        prepared = self.prepare_sfence(
            addr=addr,
            rs1=rs1,
            rs2=rs2,
            ident=ident,
            hv=hv,
            hg=hg,
            advance_translation_epoch=advance_translation_epoch,
        )
        pulse_cycles = max(1, int(cycles))
        end_cycle = self.step(pulse_cycles)
        if end_cycle is not None:
            self.current_cycle = max(int(self.current_cycle), int(end_cycle))
        self.release_sfence(prepared)
        fields = {
            key: prepared[key]
            for key in ("addr", "rs1", "rs2", "id", "hv", "hg", "cycle")
        }
        fields["cycles"] = pulse_cycles
        self._emit_event("control.sfence", {**fields, "translation_epoch": int(self.translation_epoch)})
        return dict(fields)

    def prepare_sfence(
        self,
        *,
        addr: int = 0,
        rs1: int = 0,
        rs2: int = 0,
        ident: int = 0,
        hv: int = 0,
        hg: int = 0,
        advance_translation_epoch: bool = True,
    ) -> dict:
        """Assert SFENCE/HFENCE inputs without advancing the DUT clock."""
        fields = {
            "addr": int(addr),
            "rs1": int(bool(rs1)),
            "rs2": int(bool(rs2)),
            "id": int(ident),
            "hv": int(bool(hv)),
            "hg": int(bool(hg)),
        }
        self._write(self.ptw_if.sfence_bits_addr, fields["addr"])
        self._write(self.ptw_if.sfence_bits_rs1, fields["rs1"])
        self._write(self.ptw_if.sfence_bits_rs2, fields["rs2"])
        self._write(self.ptw_if.sfence_bits_id, fields["id"])
        self._write(self.ptw_if.sfence_bits_hv, fields["hv"])
        self._write(self.ptw_if.sfence_bits_hg, fields["hg"])
        self._write(self.ptw_if.sfence_valid, 1)
        if advance_translation_epoch:
            self.translation_epoch += 1
        fields["cycle"] = int(self.current_cycle)
        fields["translation_epoch"] = int(self.translation_epoch)
        return fields

    def release_sfence(self, prepared: dict) -> None:
        self._write(self.ptw_if.sfence_valid, 0)

    def set_translation_pbmte(
        self,
        *,
        machine: Optional[int] = None,
        hypervisor: Optional[int] = None,
    ) -> dict:
        """Configure PTW PBMTE policy and drive a real top-level control when available."""

        requested = {
            "machine": None if machine is None else int(bool(machine)),
            "hypervisor": None if hypervisor is None else int(bool(hypervisor)),
        }
        ptw_policy = self.page_table.set_ptw_pbmte_policy(machine=machine, hypervisor=hypervisor)
        signals = {
            "machine": self.tlb_csr_if.io_tlbCsr_mPBMTE,
            "hypervisor": self.tlb_csr_if.io_tlbCsr_hPBMTE,
        }
        driven = {}
        unsupported = []
        if bool(getattr(self.dut, "_is_fake_frontend_dut", False)):
            unsupported = [name for name, value in requested.items() if value is not None]
        for name, value in requested.items():
            if value is None:
                continue
            if name in unsupported:
                continue
            signal = signals[name]
            if isinstance(signal, DummySignal):
                unsupported.append(name)
                continue
            self._write(signal, int(value))
            driven[name] = int(value)
        record = {
            "requested": requested,
            "ptw_policy": ptw_policy,
            "driven": driven,
            "unsupported": unsupported,
            "supported": not unsupported,
        }
        self._emit_event("control.translation_pbmte", record)
        return record

    def update_translation_context(
        self,
        *,
        satp_mode: Optional[int] = None,
        satp_asid: Optional[int] = None,
        satp_ppn: Optional[int] = None,
        vsatp_mode: Optional[int] = None,
        vsatp_asid: Optional[int] = None,
        vsatp_ppn: Optional[int] = None,
        hgatp_mode: Optional[int] = None,
        hgatp_vmid: Optional[int] = None,
        hgatp_ppn: Optional[int] = None,
        priv_imode: Optional[int] = None,
        priv_virt: Optional[int] = None,
        priv_fence_virt: Optional[int] = None,
        cycles: int = 1,
    ) -> dict:
        """Update translation context; fence virtualization is independent of data virtualization."""
        prepared = self.prepare_translation_context_change(
            satp_mode=satp_mode,
            satp_asid=satp_asid,
            satp_ppn=satp_ppn,
            vsatp_mode=vsatp_mode,
            vsatp_asid=vsatp_asid,
            vsatp_ppn=vsatp_ppn,
            hgatp_mode=hgatp_mode,
            hgatp_vmid=hgatp_vmid,
            hgatp_ppn=hgatp_ppn,
            priv_imode=priv_imode,
            priv_virt=priv_virt,
            priv_fence_virt=priv_fence_virt,
        )
        pulse_cycles = max(1, int(cycles)) if any(prepared["changed"].values()) else 0
        if pulse_cycles:
            end_cycle = self.step(pulse_cycles)
            if end_cycle is not None:
                self.current_cycle = max(int(self.current_cycle), int(end_cycle))
        self.release_translation_context_change(prepared)
        record = {"changed": prepared["changed"], "cycles": pulse_cycles}
        if priv_fence_virt is not None:
            record["priv_fence_virt"] = int(priv_fence_virt)
        self._emit_event("control.translation_context", {**record, "translation_epoch": int(self.translation_epoch)})
        return record

    def prepare_translation_context_change(self, **kwargs) -> dict:
        """Drive translation context fields and changed pins without stepping."""
        fence_virt = kwargs.get("priv_fence_virt")
        if fence_virt is not None:
            if fence_virt not in (0, 1):
                raise ValueError("priv_fence_virt must be 0 or 1")
            if isinstance(self.tlb_csr_if.io_tlbCsr_priv_fenceVirt, DummySignal):
                raise RuntimeError("DUT does not expose priv_fenceVirt")
        groups = {
            "satp": ((kwargs.get("satp_mode"), self.tlb_csr_if.io_tlbCsr_satp_mode), (kwargs.get("satp_asid"), self.tlb_csr_if.io_tlbCsr_satp_asid), (kwargs.get("satp_ppn"), self.tlb_csr_if.io_tlbCsr_satp_ppn)),
            "vsatp": ((kwargs.get("vsatp_mode"), self.tlb_csr_if.io_tlbCsr_vsatp_mode), (kwargs.get("vsatp_asid"), self.tlb_csr_if.io_tlbCsr_vsatp_asid), (kwargs.get("vsatp_ppn"), self.tlb_csr_if.io_tlbCsr_vsatp_ppn)),
            "hgatp": ((kwargs.get("hgatp_mode"), self.tlb_csr_if.io_tlbCsr_hgatp_mode), (kwargs.get("hgatp_vmid"), self.tlb_csr_if.io_tlbCsr_hgatp_vmid), (kwargs.get("hgatp_ppn"), self.tlb_csr_if.io_tlbCsr_hgatp_ppn)),
            "priv_virt": ((kwargs.get("priv_imode"), self.tlb_csr_if.io_tlbCsr_priv_imode), (kwargs.get("priv_virt"), self.tlb_csr_if.io_tlbCsr_priv_virt)),
        }
        changed_groups = {name: any(value is not None for value, _signal in members) for name, members in groups.items()}
        for members in groups.values():
            for value, signal in members:
                if value is not None:
                    self._write(signal, int(value))
        if fence_virt is not None:
            self._write(self.tlb_csr_if.io_tlbCsr_priv_fenceVirt, int(fence_virt))
        control = self.prepare_tlb_csr_changes(**changed_groups)
        return {**control, "changed": changed_groups}

    def release_translation_context_change(self, prepared: dict) -> None:
        self.release_tlb_csr_changes(prepared)

    def set_log_level(self, level: str) -> int:
        value = parse_log_level(level)
        logging.getLogger("env").setLevel(value)
        self.logger.info("env log level set to %s", str(level).upper())
        return value

    def set_waveform_path(self, path: str) -> str:
        p = Path(path)
        p.parent.mkdir(parents=True, exist_ok=True)
        self.dut.SetWaveform(str(p))
        self.waveform_path = str(p)
        self.logger.info("waveform path set: %s", self.waveform_path)
        self._emit_event("waveform.set_path", {"path": self.waveform_path})
        return self.waveform_path

    def resume_waveform_dump(self) -> bool:
        self.dut.ResumeWaveformDump()
        self.logger.info("waveform dump resumed")
        self._emit_event("waveform.resume", {})
        return True

    def pause_waveform_dump(self) -> bool:
        self.dut.PauseWaveformDump()
        self.logger.info("waveform dump paused")
        self._emit_event("waveform.pause", {})
        return True

    def flush_waveform(self) -> bool:
        self.dut.FlushWaveform()
        self.logger.info("waveform flushed")
        self._emit_event("waveform.flush", {})
        return True

    def waveform_paused(self) -> Optional[int]:
        if not hasattr(self.dut, "WaveformPaused"):
            return None
        return int(self.dut.WaveformPaused())

    def enable_fst_dump(self, path: Optional[str] = None) -> Optional[str]:
        if path:
            self.set_waveform_path(path)
        self.resume_waveform_dump()
        return self.waveform_path

    def disable_fst_dump(self, flush: bool = False) -> bool:
        if flush:
            self.flush_waveform()
        self.pause_waveform_dump()
        return True

    def get_errors(self) -> list:
        errors = self.flow_checker.get_errors()
        errors.extend(
            {"checker": "translation_scenario", **error}
            for error in self.translation_checker.errors
        )
        for name in ("ptw_full_ppn_checker", "ptw_resp_input_checker"):
            error = getattr(getattr(self, name), "last_error", None)
            if error is not None:
                errors.append({"checker": name, **error})
        errors.extend(
            {"checker": "fence_i_protocol", **error}
            for error in self.fence_i_checker.get_errors()
        )
        vtype_checker = self.backend_model.vtype_checker
        if vtype_checker is not None:
            errors.extend({"checker": "vtype", **error} for error in vtype_checker.errors)
        return errors

    def arm_translation_scenario(
        self, state, *, page_indexes=None, expect_ptw: bool = True,
        optional_stage1_fault_vpn: Optional[int] = None,
    ) -> dict:
        state_epoch = int(state.translation_epoch)
        if state_epoch != int(self.translation_epoch):
            raise ValueError(
                f"cannot arm translation scenario from epoch {state_epoch} after environment advanced to {self.translation_epoch}"
            )
        self.flow_checker.set_translation_context(
            s2xlate=int(state.scenario.s2xlate),
            priv_imode=int(state.scenario.priv_imode),
        )
        return self.translation_checker.arm(
            state,
            translation_epoch=state_epoch,
            page_indexes=page_indexes,
            expect_ptw=bool(expect_ptw),
            optional_stage1_fault_vpn=optional_stage1_fault_vpn,
        )

    def assert_translation_scenario(self) -> dict:
        return self.translation_checker.assert_complete()

    def get_stats(self) -> dict:
        out = {
            "monitor": self.flow_checker.get_stats(),
            "icache": self.icache_agent.get_stats(),
            "uncache": self.uncache_agent.get_stats(),
            "ptw": self.ptw_agent.get_stats(),
            "ptw_resp_input_checker": self.ptw_resp_input_checker.get_stats(),
            "translation_oracle": self.translation_checker.get_stats(),
            "fence_i_protocol": self.fence_i_checker.get_stats(),
            "backend": self.backend_model.get_stats(),
            "branch": self.branch_checker.get_stats(),
        }
        return out

    def finish(self) -> None:
        self.logger.info("finish dut")
        self.dut.Finish()

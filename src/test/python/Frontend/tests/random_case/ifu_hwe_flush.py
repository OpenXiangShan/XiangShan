"""Offline contract for flushing a held Hwe before its IBuffer write."""
from dataclasses import dataclass, replace

from env.support.signal_utils import read_first_signal

from .ifu_hwe_multicycle import Case as MultiCycleCase, RecoveryProbes
from .ifu_hwe_pressure import BASE, QueueEntry, QueueState, TARGET
from .ifu_priority import ExceptionType


REDIRECT_PC = BASE + 0x100
REDIRECT_SOURCE = (0, 0)
SEEDS = (201, 202)
# The backend queue is empty before this witness.  An immediately ready
# redirect still crosses the backend drive boundary and is then registered by
# FTQ before its registered redirect becomes visible to IFU.  The native
# pre-drive observer sees FTQ's invalidating edge one sample before the paired
# IFU/IBuffer flush edge, so these are separate, fixed phase boundaries.
BACKEND_ENQUEUE_TO_FTQ_VISIBLE = 3
FTQ_VISIBLE_TO_FLUSH = 1


@dataclass(frozen=True)
class Case:
    seed: int
    flush: bool
    prefix_counts: tuple[int, int] = (24, 31)

    @property
    def name(self):
        return f"hwe-flush-{self.seed}" if self.flush else f"hwe-noflush-control-{self.seed}"

    @property
    def target(self):
        return TARGET

    @property
    def redirect_pc(self):
        return REDIRECT_PC

    @property
    def cache(self):
        return MultiCycleCase(self.seed, self.prefix_counts, 2, 0)

    @property
    def image(self):
        return self.cache.image

    @property
    def queue_tail_before(self):
        return self.cache.queue_tail_before

    @property
    def enqueue_slot(self):
        return self.cache.enqueue_slot

    def select_source(self, requests):
        return self.cache.select_source(requests)

    def select_window(self, requests, data, faults):
        return self.cache.select_window(requests, data, faults)

    def manifest_row(self):
        row = self.cache.manifest_row()
        row.update(id=self.name, mode="flush" if self.flush else "no_flush_control",
                   redirect_pc=hex(self.redirect_pc) if self.flush else None,
                   max_post_flush_cycles=8)
        return row


CASES = (Case(201, True), Case(202, False))


@dataclass(frozen=True)
class TargetPayload:
    valid: int
    enqueue: int
    exception_type: int
    exception_mask: int
    lane: int
    pc: int
    ftq: tuple[int, int]
    end_offset: int
    instr: int
    is_rvc: int
    triggered: int


@dataclass(frozen=True)
class Edge:
    cycle: int
    target_valid: int
    target_ready: int
    s2_flush: int
    ibuffer_flush: int
    redirect_valid: int
    redirect_is_ctrl: int
    ifu_backend_redirect: int
    wb_redirect: int
    redirect_source: tuple[int, int] | None
    redirect_target: int | None
    payload: TargetPayload | None
    pre: QueueState
    output_valid: tuple[int, ...]
    post: QueueState | None
    post_output_valid: tuple[int, ...] | None = None


def _top(dut, stem, handles):
    value = read_first_signal(dut, (f"Frontend_top.{stem}", f"Frontend.{stem}"), cache=handles)
    assert value is not None, f"missing top-level flush probe {stem}"
    return value


def attach_edges(env, collector, case, edges):
    probes = RecoveryProbes(env.dut, collector.read, case.target, case.enqueue_slot)
    handles, pending = {}, {}

    def sample(cycle):
        target_valid = collector.read("s2_valid_valid") and (
            collector.read("s2_fetchBlock_0_startVAddr_addr") << 1 == case.target
        )
        offer = probes.edge_offer() if target_valid else None
        payload = None
        if offer is not None:
            valid, enqueue, exception, mask, lane, pc, flag, value, offset = offer.hwe.payload
            entry = QueueEntry(probes.ifu(f"io_toIBuffer_bits_instrs_{lane}"),
                               probes.ifu(f"io_toIBuffer_bits_isRvc_{lane}"), (flag, value), offset)
            assert entry == offer.hwe.entry
            payload = TargetPayload(valid, enqueue, exception, mask, lane, pc, (flag, value), offset,
                                    entry.instr, entry.is_rvc, probes.ifu(f"io_toIBuffer_bits_triggered_{lane}"))
        redirect_valid = _top(env.dut, "io_backend_toFtq_redirect_valid", handles)
        source = None
        target = None
        if redirect_valid:
            redirect_is_ctrl = _top(env.dut, "io_backend_toFtq_redirect_bits_debugIsCtrl", handles)
            source = (_top(env.dut, "io_backend_toFtq_redirect_bits_ftqIdx_flag", handles),
                      _top(env.dut, "io_backend_toFtq_redirect_bits_ftqIdx_value", handles))
            target = _top(env.dut, "io_backend_toFtq_redirect_bits_target", handles)
        else:
            redirect_is_ctrl = 0
        edge = Edge(cycle, int(bool(target_valid)), offer.hwe.ready if offer else probes.read("allowEnq"),
                    collector.read("s2_flush"), probes.read("io_flush"), redirect_valid, redirect_is_ctrl,
                    collector.read("io_fromFtq_redirect_valid"), collector.read("wbRedirect_valid"),
                    source, target,
                    payload, probes.state(), tuple(probes.read(f"outputEntries_{i}_valid") for i in range(8)), None)
        pending[cycle] = edge
        edges.append(edge)

    def on_falling(cycle):
        assert cycle == env.current_cycle + 1, "flush falling phase does not precede the paired rise"
        sample(cycle)

    def on_rising(cycle, _env):
        if cycle in pending:
            index = next(i for i, edge in enumerate(edges) if edge.cycle == cycle)
            edges[index] = replace(edges[index], post=probes.state(),
                                   post_output_valid=tuple(probes.read(f"outputEntries_{i}_valid") for i in range(8)))

    env.dut.StepFal(on_falling)
    env.register_pre_drive_cycle_observer(on_rising)


def _pointer_order(pointer):
    return (pointer[0] << 6) | pointer[1]


def _state_signature(state):
    """Hash live target occupancy and only valid exception metadata."""
    exception_metadata = (
        (state.first_exception_index, state.first_exception_type)
        if state.first_exception_valid else ()
    )
    return (
        state.count,
        state.tail,
        state.head,
        state.entry,
        state.first_exception_valid,
        exception_metadata,
    )


def causal_flush(case, edges, injection_cycle):
    """Return the flush edge causally tied to our injected backend redirect."""
    if injection_cycle is None:
        return None
    redirects = [edge for edge in edges if edge.redirect_valid and edge.cycle > injection_cycle]
    if len(redirects) != 1:
        return None
    redirect = redirects[0]
    if (redirect.redirect_source != REDIRECT_SOURCE or redirect.redirect_target != case.redirect_pc
            or redirect.redirect_is_ctrl != 1 or not redirect.target_valid or redirect.target_ready):
        return None
    flush = next((edge for edge in edges if edge.cycle == redirect.cycle + 1), None)
    if (flush is None or flush.s2_flush != 1 or flush.ibuffer_flush != 1
            or flush.ifu_backend_redirect != 1 or flush.wb_redirect != 0):
        return None
    return redirect, flush


def check_flush(case, edges, discarded, inject_after_cycle):
    assert case.flush
    target_holds = [edge for edge in edges if edge.target_valid and not edge.target_ready
                    and not edge.s2_flush and not edge.ibuffer_flush]
    assert len(target_holds) >= 2, "target Hwe did not remain held long enough"
    assert all(edge.payload is not None for edge in target_holds), "target HWE payload missing"
    assert all((edge.payload.valid, edge.payload.enqueue, edge.payload.exception_type,
                edge.payload.exception_mask, edge.payload.lane, edge.payload.pc,
                edge.payload.ftq, edge.payload.end_offset) ==
               (8, 8, int(ExceptionType.HARDWARE), 8, 3, TARGET, (0, 2), 0)
               for edge in target_holds), "target payload owner or lane mismatch"
    assert inject_after_cycle == target_holds[1].cycle, "redirect not requested on the second hold edge"
    assert target_holds[0].payload is not None and target_holds[1].payload == target_holds[0].payload
    for left, right in zip(target_holds, target_holds[1:]):
        if right.cycle <= inject_after_cycle:
            assert right.payload == left.payload and _state_signature(right.pre) == _state_signature(left.pre), (
                "target changed before redirect"
            )

    causal = causal_flush(case, edges, inject_after_cycle)
    assert causal is not None, "no causally bound redirect/flush pair"
    redirect, flush = causal
    redirect_latency = redirect.cycle - inject_after_cycle
    assert redirect_latency == BACKEND_ENQUEUE_TO_FTQ_VISIBLE, (
        "backend enqueue did not cross the expected drive/FTQ register phases"
    )
    assert flush.cycle - redirect.cycle == FTQ_VISIBLE_TO_FLUSH, (
        "IFU/IBuffer flush was not the next phase after FTQ redirect visibility"
    )
    assert redirect.redirect_target == case.redirect_pc
    assert redirect.redirect_is_ctrl == 1, "redirect is not a control-flow flush"
    assert redirect.ifu_backend_redirect == 0 and redirect.wb_redirect == 0, (
        "backend redirect timing reached IFU unexpectedly early"
    )
    assert redirect.redirect_source == REDIRECT_SOURCE, "unexpected redirect source"
    assert _pointer_order(redirect.redirect_source) < _pointer_order((0, 2)), "redirect source is not older"
    assert redirect.target_valid and not redirect.target_ready, "redirect was not coincident with target hold"
    assert not redirect.s2_flush and not redirect.ibuffer_flush, (
        "IFU/IBuffer flush was not the next phase after FTQ redirect visibility"
    )

    flush_cycle = flush.cycle
    assert flush.post is not None, "missing post-flush register state"

    writes = [edge for edge in edges if edge.target_valid and edge.target_ready
              and not edge.ibuffer_flush and edge.cycle <= flush_cycle]
    assert not writes, "held Hwe physically accepted before flush"
    for edge in edges:
        if edge.cycle < flush_cycle and edge.target_valid:
            assert not edge.target_ready and edge.post is not None
            assert edge.post.tail == edge.pre.tail and not edge.post.first_exception_valid
    assert (flush.post.count, flush.post.tail, flush.post.head) == (0, (0, 0), (0, 0)), (
        "flush did not clear queue and pointers"
    )
    assert not flush.post.first_exception_valid, "flush left stale firstException"
    assert flush.post_output_valid == (0,) * 8, "flush left stale output entries"
    assert flush.post.entry.ftq != (0, 2), "flush left target owner in physical slot"
    target_discards = [item for item in discarded if tuple(item[0].owners) == ((0, 2),)]
    assert len(target_discards) == 1, "target transaction was not recorded exactly once as flushed"
    target_discard = target_discards[0]
    assert target_discard[1] == redirect.cycle and target_discard[2] == "s2 flush", (
        "discard identity was not bound to the FTQ redirect-invalidating edge: "
        f"{target_discard[1:]} != {(redirect.cycle, 's2 flush')}"
    )
    for edge in edges:
        if edge.cycle <= flush_cycle or edge.post is None:
            continue
        assert not (edge.target_valid and edge.target_ready and not edge.ibuffer_flush), (
            "flushed target was restored or enqueued later"
        )
        assert edge.post.entry.ftq != (0, 2), "flushed target owner appeared in a physical slot"
        assert not (edge.post.first_exception_valid
                    and edge.post.first_exception_type == int(ExceptionType.HARDWARE)), (
            "flushed Hwe left a stale firstException"
        )
    return {
        "hold_cycles": [edge.cycle for edge in target_holds if edge.cycle <= inject_after_cycle],
        "redirect_cycle": redirect.cycle,
        "redirect_latency": redirect_latency,
        "ifu_flush_cycle": flush_cycle,
        "ibuffer_flush_cycle": flush_cycle,
        "target_discard_cycle": target_discard[1],
        "post_flush_effective_cycle": flush_cycle,
        "post_flush": flush.post,
        "target_owner": (0, 2),
        "target_discard_identity": {
            "sequence": target_discard[0].sequence,
            "owners": target_discard[0].owners,
            "cycle": target_discard[1],
            "reason": target_discard[2],
        },
        "target_physical_write": False,
        "bin_943_condition_met": True,
    }


def check_control(case, record, samples, offers, updates, release_cycle, reason):
    assert not case.flush
    from .ifu_hwe_multicycle import check_edges
    return check_edges(case.cache, record, samples, offers, updates, release_cycle, reason)

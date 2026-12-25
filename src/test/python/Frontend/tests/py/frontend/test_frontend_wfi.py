"""Exercise real ICache MSHR lifetimes while WFI blocks new acquires."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, require_sig, scenario_rng
from tests.py.icache.directed_dut.support import (
    drive_soft_prefetch,
    make_cacheable_init_config,
)
from tests.py.support.dut_support import run_until
from tests.py.support import uncache_scenarios as uncache


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _observe_wfi(env, prefetch_pcs=()):
    samples = []

    def capture(cycle, active):
        valid, issued, software = 0, 0, 0
        for index in range(14):
            prefix = f"Frontend_top.Frontend.inner_icache.missUnit.allMshr_{index}."
            valid |= require_sig(active.dut, prefix + "valid") << index
            issued |= require_sig(active.dut, prefix + "issue") << index
            if prefetch_pcs and index >= 4 and valid & (1 << index):
                if (require_sig(active.dut, prefix + "io_info_bits_blkPAddr") << 6) in prefetch_pcs:
                    software |= 1 << index
        samples.append({
            "cycle": int(cycle),
            "reset": int(active.dut.reset.value),
            "req": require_sig(active.dut, "io_backend_wfi_wfiReq"),
            "delayed": require_sig(active.dut, "inner_wfiReq_delay.io_out"),
            "safe": require_sig(active.dut, "io_backend_wfi_wfiSafe"),
            "icache_safe": require_sig(active.dut, "inner_icache.io_wfi_wfiSafe"),
            "unissued": valid & ~issued,
            "issued": valid & issued,
            "software": software,
            "a_valid": int(active.icache_if.a_valid.value),
            "redirect": require_sig(active.dut, "io_backend_toFtq_redirect_valid"),
        })

    env.register_pre_drive_cycle_observer(capture)
    return samples


def _enqueue_prefetches(env, batches, accepted):
    queue = "Frontend_top.Frontend.inner_ftq.prefetchQueue."

    def pointer(name):
        stem = queue + name + "Ptr_"
        return (require_sig(env.dut, stem + "flag") << 3) | require_sig(env.dut, stem + "value")

    assert run_until(env, lambda: not require_sig(env.dut, queue + "reset"), max_cycles=32)
    for batch in batches:
        drive_soft_prefetch(env, batch)
        # One slot is reserved. Only the first valid ports that fit may write.
        assert pointer("enq") == len(accepted)
        available = 7 - (len(accepted) - pointer("deq"))
        assert 0 <= available <= 7
        accepted.extend([pc for pc in batch if pc is not None][:available])
        env.step(1)
        assert pointer("enq") == len(accepted)
        head = pointer("deq")
        assert head <= len(accepted)
        pending = {index % 8: accepted[index] for index in range(head, len(accepted))}
        for index in range(8):
            slot = queue + f"mem_{index}_"
            assert require_sig(env.dut, slot + "valid") == int(index in pending)
            if index in pending:
                assert require_sig(env.dut, slot + "bits_vAddr_addr") == pending[index] >> 1


@pytest.mark.parametrize("action", ["release", "redirect"])
def test_wfi_blocks_unissued_cacheable_and_prefetch_mshr(env, action):
    scenario_label = f"stimulus/{action}"
    base_seed, seed, rng = scenario_rng(scenario_label)
    base = rng.randrange(0x8004_0000, 0x800C_0000, 0x1_0000)
    latency = rng.randint(16, 64)
    prefetch_offsets = sorted(rng.sample(range(0x200, 0x1000, 0x80), 3))
    prefetch_pcs = [base + offset for offset in prefetch_offsets]
    hold_cycles = rng.randint(4, 16)
    redirect_offset = rng.randrange(0x40, 0x100, 8)
    masks = [rng.randint(1, 7) for _ in range(4)]
    extra = iter(rng.sample(range(base + 0x2000, base + 0x4000, 0x40), sum(m.bit_count() for m in masks)))
    bursts = [[next(extra) if mask & (1 << port) else None for port in range(3)] for mask in masks]
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "action": action,
            "base": base,
            "latency": latency,
            "prefetch_pcs": prefetch_pcs,
            "hold_cycles": hold_cycles,
            "redirect_offset": redirect_offset,
            "bursts": bursts,
        },
    )
    samples = _observe_wfi(env, prefetch_pcs)
    env.icache_agent.set_a_ready(0)
    env.backend_model.set_wfi_req(1)
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=latency))
    accepted = []
    _enqueue_prefetches(env, [prefetch_pcs], accepted)
    assert run_until(
        env,
        lambda: samples[-1]["delayed"] and samples[-1]["unissued"] & samples[-1]["software"],
        max_cycles=2000,
    ), samples[-16:]
    assert samples[-1]["a_valid"] == 0
    requests_before = env.icache_agent.req_count
    blocked = len(samples)
    _enqueue_prefetches(env, bursts, accepted)
    env.step(hold_cycles)
    assert env.icache_agent.req_count == requests_before
    assert all(sample["delayed"] and not sample["a_valid"] for sample in samples[blocked:])
    if action == "redirect":
        cursor = len(samples)
        uncache._force_redirect_to(env, base + redirect_offset)
        env.step(8)
        assert any(sample["delayed"] and sample["redirect"] for sample in samples[cursor:])
        assert env.icache_agent.req_count == requests_before
    env.icache_agent.set_a_ready(1)
    env.backend_model.set_wfi_req(0)
    assert run_until(env, lambda: env.icache_agent.req_count > requests_before, max_cycles=2000)
    assert run_until(env, lambda: bool(env.monitor.observations), max_cycles=2000)
    assert not env.get_errors()


def test_wfi_waits_for_multiple_issued_mshr_and_then_returns_safe(env):
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    base = rng.randrange(0x800C_0000, 0x8014_0000, 0x1_0000)
    latency = rng.randint(64, 192)
    # Keep software requests distinct from the sequential fetch stream.
    prefetch_pcs = [base + offset for offset in rng.sample(range(0x2000, 0x4000, 0x40), rng.randint(3, 6))]
    batches = []
    remaining = prefetch_pcs.copy()
    while remaining:
        ports = rng.sample(range(3), rng.randint(1, min(3, len(remaining))))
        batches.append([remaining.pop() if port in ports else None for port in range(3)])
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "base": base,
            "latency": latency,
            "prefetch_pcs": prefetch_pcs,
            "batches": batches,
        },
    )
    samples = _observe_wfi(env, prefetch_pcs)
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=latency))
    _enqueue_prefetches(env, batches, [])
    assert run_until(
        env, lambda: samples[-1]["issued"].bit_count() >= 2 and samples[-1]["issued"] & samples[-1]["software"],
        max_cycles=2000,
    ), (prefetch_pcs, env.icache_agent.request_records, samples[-16:])
    env.backend_model.set_wfi_req(1)
    assert run_until(
        env,
        lambda: samples[-1]["delayed"] and samples[-1]["issued"].bit_count() >= 2,
        max_cycles=16,
    ), samples[-16:]
    assert samples[-1]["icache_safe"] == samples[-1]["safe"] == 0
    assert samples[-1]["issued"] & samples[-1]["software"]
    assert any(req["address"] in prefetch_pcs and samples[-1]["software"] & (1 << req["source"])
               for req in env.icache_agent.request_records)
    pending = len(samples)
    assert run_until(
        env,
        lambda: samples[-1]["delayed"] and samples[-1]["issued"] == 0
        and samples[-1]["icache_safe"] == samples[-1]["safe"] == 1,
        max_cycles=2000,
    ), samples[-16:]
    for sample in samples[pending:]:
        if sample["issued"]:
            assert sample["icache_safe"] == sample["safe"] == 0, sample
    env.backend_model.set_wfi_req(0)
    assert not env.get_errors()


def test_wfi_request_held_through_reset_returns_idle_safe(env):
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    base = rng.randrange(0x8014_0000, 0x801C_0000, 0x1_0000)
    latency = rng.randint(8, 32)
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={"base": base, "latency": latency},
    )
    samples = _observe_wfi(env)
    # BackendAgent idles all its controls during reset. Hold this external WFI
    # input explicitly after its drive phase to exercise the reset condition.
    def hold_reset_wfi(cycle, active):
        if int(active.dut.reset.value):
            active.dut.io_backend_wfi_wfiReq.value = 1

    env.register_cycle_observer(hold_reset_wfi)
    env.backend_model.set_wfi_req(1)
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=latency))
    assert any(sample["reset"] and sample["req"] for sample in samples)
    assert run_until(
        env, lambda: samples[-1]["delayed"] and samples[-1]["safe"], max_cycles=2000,
    ), samples[-16:]
    assert samples[-1]["a_valid"] == samples[-1]["issued"] == 0
    env.backend_model.set_wfi_req(0)
    assert run_until(env, lambda: bool(env.monitor.observations), max_cycles=2000)
    assert not env.get_errors()

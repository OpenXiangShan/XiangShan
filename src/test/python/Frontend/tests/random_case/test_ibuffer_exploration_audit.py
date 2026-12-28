"""Offline synthetic log tests and a temporary assembler check; never DUT/corpus."""
from dataclasses import replace
import json
import shutil
import subprocess

import pytest

from . import ibuffer_exploration_audit as audit
from .generate_random_asm import CaseSpec, generate_case
from .program_map import build_program_map
from .scenario_coordinator import TimingPlan
from .test_native_funcov_adapter import native, _write
from .test_coverage_growth_audit import measured, _repin


def _logs():
    trigger = {'from_pc': 0x801e, 'target_pc': 0x8040, 'ready_cycle': 11, 'reason': 'mispredict'}
    action = {'action_id': 'pressure-0', 'kind': 'backend_can_accept_low',
              'start_cycle': 10, 'trigger_cycle': 10, 'end_cycle_inclusive': 13,
              'duration_cycles': 4, 'confirmed_low_cycles': 4,
              'completion_cycle': 13, 'status': 'REALIZED',
              'trigger_event': 'backend.redirect_queued', 'trigger_payload': trigger}
    events = [{'type': 'backend.redirect_queued', 'cycle': 10, 'payload': trigger},
              {'type': 'backend.redirect', 'cycle': 11,
               'payload': {'from_pc': 0x801e, 'target_pc': 0x8040, 'reason': 'mispredict'}},
              {'type': 'handshake.icache_d', 'cycle': 11,
               'payload': {'beat_idx': 0, 'address': 0x8000, 'denied': 0, 'corrupt': 0}}]
    pm = {'instructions': [{'pc': 0x801e, 'size': 4, 'mnemonic': 'jalr', 'indirect_jump': True},
                           {'pc': 0x8040, 'size': 2, 'mnemonic': 'c.nop'}]}
    return {'dropped_timeline_events': 0, 'actions': [action], 'timeline': events}, pm


@pytest.fixture
def exploration(measured):
    root, campaign, _, _ = measured
    cases = json.loads(campaign.read_text())
    for case in cases['cases']:
        name = case['name']
        timeline_path = root/f'{name}.scenario_timeline.json'
        timeline = json.loads(timeline_path.read_text())
        logs, pm = _logs()
        # Current recipe is long-pressure; short logs above test general analysis only.
        action = logs['actions'][0]
        action.update(duration_cycles=1200, end_cycle_inclusive=1209,
                      completion_cycle=1209, confirmed_low_cycles=1200)
        timeline.update(logs)
        plan = replace(TimingPlan.from_seed(case['timing_seed'], 'ibuffer_pressure_cross'),
                       maximum_backpressure_windows=1, backpressure_durations=(1200,)).to_dict()
        timeline['timing_plan'] = plan
        timeline['details']['cycles_run'] = 2000
        _write(timeline_path, timeline)
        pm.update(binary_text_verified=True, binary_sha256=case['bin_sha256'],
                  source_sha256=case['source_sha256'])
        scenario = {'scenario_id': name, 'family': 'ibuffer_pressure_cross',
                    'program_seed': case['spec']['seed'], 'timing_seed': case['timing_seed'],
                    'parameters': {'timing_plan': plan}}
        realization = {'scenario_id': name, 'status': 'REALIZED', 'missing_events': []}
        for kind, payload in [('program_map', pm), ('scenario_spec', scenario), ('scenario_realization', realization)]:
            path = root/f'{name}.{kind}.json'
            case[kind+'_path'] = path.name
            case[kind+'_sha256'] = _write(path, payload)
    _write(campaign, cases)
    _repin(measured)
    return measured


def _report(exploration):
    _, campaign, index, scope = exploration
    return audit.build_ibuffer_report(campaign, index, audit._sha(index), scope, audit._sha(scope))


def test_campaign_curve_counts_semantic_combination_once_and_keeps_cost(exploration):
    root = exploration[0]
    originals = {p: p.read_bytes() for p in root.iterdir() if p.is_file()}
    report = _report(exploration)
    assert report['status'] == 'logged_stimulus_audited'
    assert report['logged_combination_count'] == 1
    assert [p['new_logged_combinations'] for p in report['combination_curve']] == [1, 0]
    assert report['growth']['total_measured_cycles'] == 4000
    assert not report['canonical_hit_eligible'] and not report['rtl_overlap_proved']
    assert all(p.read_bytes() == original for p, original in originals.items())


def test_cli_never_overwrites_output(exploration):
    root, campaign, index, scope = exploration
    output = root/'exploration.json'
    args = ['--campaign', str(campaign), '--binding-index', str(index),
            '--binding-index-sha256', audit._sha(index), '--scope', str(scope),
            '--scope-sha256', audit._sha(scope), '--output', str(output)]
    assert audit.main(args) == 0
    original = output.read_bytes()
    with pytest.raises(FileExistsError): audit.main(args)
    assert output.read_bytes() == original


@pytest.mark.skipif(any(shutil.which(x) is None for x in ('riscv64-unknown-elf-gcc', 'riscv64-unknown-elf-objcopy', 'riscv64-unknown-elf-objdump')),
                    reason='requires actual RISC-V assembler/ELF tools')
def test_ibuffer_actual_linked_cfi_offset_is_not_requested_padding(tmp_path):
    # Same fixed synthetic seed used by existing assembly tests, no search or replay.
    source, metadata = generate_case(CaseSpec(family='ibuffer_pressure_cross', seed=0xA55A,
                                             blocks=16, iterations=2, max_call_depth=4))
    asm, elf, binary = (tmp_path/name for name in ('case.S', 'case.elf', 'case.bin'))
    asm.write_text(source)
    subprocess.run(['riscv64-unknown-elf-gcc', '-march=rv64gc_zicsr_zifencei', '-mabi=lp64',
                    '-static', '-no-pie', '-nostdlib', '-nostartfiles', '-Wl,--build-id=none',
                    '-Wl,-Ttext=0x80000000', '-Wl,-e,_start', '-o', str(elf), str(asm)],
                   check=True, capture_output=True)
    subprocess.run(['riscv64-unknown-elf-objcopy', '-O', 'binary', '-j', '.text', str(elf), str(binary)],
                   check=True, capture_output=True)
    pm = build_program_map(asm, binary, metadata, link_address=0x80000000, binary_base=0x80000000)
    # Branch sites emit a 32-bit ANDI before their CFI; JALR sites emit LA first.
    branch_episodes = [e for e in metadata['episodes'] if e['parameters'].get('cfi_kind') == 'branch_rvi']
    assert branch_episodes, 'fixed test program should include conditional sites'
    for episode in branch_episodes:
        entry_pc = pm['labels'][episode['entry_labels'][0]]
        expected_pc = entry_pc + episode['parameters']['cfi_offset'] + 4
        sites = [i for i in pm['instructions'] if i['pc'] == expected_pc]
        assert len(sites) == 1 and sites[0]['conditional_branch'] is True
        assert sites[0]['episode_id'] == episode['episode_id']
        assert sites[0]['pc'] % 64 == (episode['parameters']['cfi_offset'] + 4) % 64
        assert audit._site(sites[0])['offset64'] != episode['parameters']['cfi_offset']


def test_unreviewed_bin951_label_cannot_prove_rtl_overlap(exploration):
    path = exploration[0]/'run-0.scenario_timeline.json'
    payload = json.loads(path.read_text())
    payload['bin951_event_contract'] = {'sampled_events': [{'status': 'REALIZED'}]}
    _write(path, payload)
    _repin(exploration)
    report = _report(exploration)
    assert report['rtl_overlap_proved'] is False
    assert 'post-redirect target recovery' in report['unmeasured']

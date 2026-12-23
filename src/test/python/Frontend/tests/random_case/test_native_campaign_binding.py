"""Offline campaign admission with explicit coord pins; no replay subprocesses."""
import hashlib
import json
import sys

import pytest

from . import run_random_campaign as runner
from .test_native_funcov_adapter import native, _load


def _write(path, payload):
    path.write_text(json.dumps(payload))
    return hashlib.sha256(path.read_bytes()).hexdigest()


@pytest.fixture
def campaign_binding(native):
    assert _load(native).eligible
    root = native[0]
    artifact = root / 'toffee.funcov.json'
    execution = json.loads(artifact.read_text())['run_metadata']['execution']
    case = {'name': 'case', 'spec': {'seed': 12}, 'timing_seed': 34,
            'functional_coverage_artifacts': [artifact.name],
            'functional_coverage_sha256': [runner._sha256(artifact)],
            'qualification_pass': False}
    for kind, source in [('source', 'asm'), ('bin', 'bin'), ('trace', 'trace')]:
        case[kind + '_sha256'] = execution[source + '_sha256']
    campaign = root / 'campaign.json'
    index = {'schema_version': 1, 'campaign_sha256': _write(campaign, {'cases': [case]}),
             'artifacts': [{'path': artifact.name, 'sidecar_path': 'coord-sidecar.json',
                            'sidecar_sha256': runner._sha256(root / 'coord-sidecar.json')}]}
    provenance = json.loads((root / 'frozen.json').read_text())['provenance']
    index['expected_provenance'] = {key: provenance[key] for key in (
        'compatibility_signature', 'definitions_sha256', 'dut_source_sha',
        'build_manifest_sha256', 'dut_build_sha256', 'dut_python_extension_sha256',
        'generated_rtl_sha256', 'signal_contract_sha256', 'registry_sha256',
        'sampler_sha256', 'verification_env_sha256')}
    binding = root / 'binding-index.json'
    pin = _write(binding, index)
    return root, campaign, binding, pin


def test_native_campaign_binding_admits_evidence_without_changing_original(campaign_binding):
    root, campaign, index, pin = campaign_binding
    original = {p: p.read_bytes() for p in root.iterdir() if p.is_file()}
    report = runner.audit_native_campaign(campaign, index, pin)
    assert report['evidence']['status'] == 'eligible'
    assert report['evidence']['observed_bin_ids'] == ['test-hit']
    assert report['original_case_qualification_unchanged']
    assert not report['canonical_hit_eligible']
    assert all(p.read_bytes() == b for p, b in original.items())
    assert not json.loads(campaign.read_text())['cases'][0]['qualification_pass']


@pytest.mark.parametrize('change', ['wrong_program_seed', 'wrong_timing_seed'])
def test_native_campaign_binding_rejects_mismatch(campaign_binding, change):
    _, campaign, index, _ = campaign_binding
    binding = json.loads(index.read_text())
    cases = json.loads(campaign.read_text())
    case = cases['cases'][0]
    if change == 'wrong_program_seed':
        case['spec']['seed'] += 1
    else:
        case['timing_seed'] += 1
    binding['campaign_sha256'] = _write(campaign, cases)
    pin = _write(index, binding)
    with pytest.raises(ValueError, match='program/timing seed mismatch'):
        runner.audit_native_campaign(campaign, index, pin)


def test_campaign_cli_audit_never_finds_nemu_or_runs_pipeline(campaign_binding, monkeypatch):
    root, campaign, index, pin = campaign_binding
    def forbidden(*args, **kwargs):
        raise AssertionError('offline audit attempted replay/generation')
    monkeypatch.setattr(runner, '_find_nemu', forbidden)
    monkeypatch.setattr(runner, '_run_with_timeout', forbidden)
    monkeypatch.setattr(runner, 'write_cases', forbidden)
    output = root / 'native-admission.json'
    monkeypatch.setattr(sys, 'argv', ['run_random_campaign.py', '--mode', 'audit-native',
        '--output-root', str(root), '--native-binding-index', str(index),
        '--native-binding-index-sha256', pin, '--native-audit-output', str(output)])
    assert runner.main() == 0
    assert output.is_file()
    before = output.read_bytes()
    with pytest.raises(SystemExit, match='native audit rejected'):
        runner.main()
    assert output.read_bytes() == before


@pytest.mark.parametrize('field', ['dut_build_sha256', 'sampler_sha256'])
def test_old_or_different_provenance_cannot_enter_current_campaign(campaign_binding, field):
    root, campaign, index, pin = campaign_binding
    binding = json.loads(index.read_text())
    binding['expected_provenance'][field] = 'c' * len(binding['expected_provenance'][field])
    pin = _write(index, binding)
    result = runner.audit_native_campaign(campaign, index, pin)
    assert result['evidence']['status'] == 'ineligible'
    assert not result['evidence']['observed_bin_ids']
    assert not result['evidence']['eligible_artifact_paths']
    assert any('current provenance mismatch' in reason for reason in result['evidence']['reasons'])

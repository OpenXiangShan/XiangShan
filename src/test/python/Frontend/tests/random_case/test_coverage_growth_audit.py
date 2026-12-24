"""Synthetic measurements shared by offline exploration tests."""
import copy
import json

import pytest

from . import coverage_growth_audit as growth
from .test_native_funcov_adapter import native, _write


@pytest.fixture
def measured(native):
    root, raw, frozen, timeline = native
    cases, rows = [], []
    provenance = frozen['provenance']
    for ordinal, (cycles, hits) in enumerate(((100, {'hit'}), (300, {'hit', 'miss'}))):
        name = f'run-{ordinal}'
        report = copy.deepcopy(raw)
        report['run_metadata']['run_id'] = name
        timing_seed = 34 + ordinal
        report['run_metadata']['execution']['seeds']['backend'] = timing_seed
        for b in report['groups'][0]['points'][0]['bins']:
            b['hints'] = int(b['name'] in hits)
        tl = copy.deepcopy(timeline)
        tl['scenario_id'] = name
        tl['timing_plan']['timing_seed'] = timing_seed
        tl['details']['cycles_run'] = cycles
        artifact = root/f'{name}.funcov.json'
        binding = {'schema_version': 1, 'run_id': name,
                   'artifact_sha256': _write(artifact, report)}
        for key, payload in [('frozen_contract', frozen), ('scenario_timeline', tl)]:
            path = root/f'{name}.{key}.json'
            binding[key] = {'path': path.name, 'sha256': _write(path, payload)}
        sidecar = root/f'{name}.binding.json'
        rows.append({'path': artifact.name, 'sidecar_path': sidecar.name,
                     'sidecar_sha256': _write(sidecar, binding)})
        case = {'name': name, 'spec': {'seed': 12, 'family': 'ibuffer_pressure_cross'},
                'timing_seed': timing_seed, 'qualification_pass': True,
                'functional_coverage_artifacts': [artifact.name],
                'functional_coverage_sha256': [binding['artifact_sha256']]}
        for kind, source in [('source', 'asm'), ('bin', 'bin'), ('trace', 'trace')]:
            case[kind+'_sha256'] = report['run_metadata']['execution'][source+'_sha256']
        cases.append(case)
    campaign, index, scope = (root/p for p in ('campaign.json', 'index.json', 'scope.json'))
    index_payload = {'schema_version': 1, 'campaign_sha256': _write(campaign, {'cases': cases}),
                     'artifacts': rows,
                     'expected_provenance': {k: provenance[k] for k in (
                         'compatibility_signature', 'definitions_sha256', 'dut_source_sha',
                         'build_manifest_sha256', 'dut_build_sha256', 'dut_python_extension_sha256',
                         'generated_rtl_sha256', 'signal_contract_sha256', 'registry_sha256',
                         'sampler_sha256', 'verification_env_sha256')}}
    _write(index, index_payload)
    _write(scope, {'schema_version': 1, 'family': 'ibuffer_pressure_cross',
                   'bin_ids': ['test-hit', 'test-miss']})
    return root, campaign, index, scope


def _repin(measured):
    root, campaign, index, _ = measured
    payload = json.loads(index.read_text())
    for row in payload['artifacts']:
        artifact, sidecar = root/row['path'], root/row['sidecar_path']
        binding = json.loads(sidecar.read_text())
        binding['artifact_sha256'] = growth._sha(artifact)
        for key in ['frozen_contract', 'scenario_timeline']:
            binding[key]['sha256'] = growth._sha(root/binding[key]['path'])
        row['sidecar_sha256'] = _write(sidecar, binding)
    campaign_payload = json.loads(campaign.read_text())
    for case in campaign_payload['cases']:
        case['functional_coverage_sha256'] = [growth._sha(root/p) for p in case['functional_coverage_artifacts']]
    payload['campaign_sha256'] = _write(campaign, campaign_payload)
    _write(index, payload)

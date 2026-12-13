#!/usr/bin/env python3
"""Run frozen sampled or full-ROI profiles through the existing ROIperf runner."""
import argparse
from collections import Counter, defaultdict
import hashlib
import importlib
import importlib.util
import json
import math
import os
from pathlib import Path
import subprocess
import sys
from gsim_ci_runtime import positive, validate as validate_gsim_threads, host_core_limit, available_memory

DEFAULT_PROFILE = Path('/nfs/home/zhengzhongqiang/WorkL3Prefetch/looppoint-experiments/20261210-multi-merged-ci-v1/profile.json')
DEFAULT_PROFILE_SHA256 = 'bf3a4a7998cb8e367b2d78899321816e4892e474f71219f68fe43ecf2b1b130e'
PROFILES = {
    'splash2-full-roi': (
        DEFAULT_PROFILE.parent.parent / '20261210-full-roi-ci-v1/profile.json',
        '05a1e82a7f5df7c72a01dd8b9b69e9e754d56a7d3c2d396e76a4ef35c9154586'),
    'splash2-looppoint-multi': (DEFAULT_PROFILE, DEFAULT_PROFILE_SHA256),
    'splash2-looppoint-single': (
        DEFAULT_PROFILE.parent.parent / '20261210-single-ci-v1/profile.json',
        '542597ca051b9d99cc5cbd5a93e3a2f2271b4916686630f26d0374c87001c5b5'),
    'splash2-looppoint-dcfg-113': (
        DEFAULT_PROFILE.parent.parent / '20261210-dcfg-113-ci-v1/profile.json',
        'cdd66ad509cc95fa2c9eb9577509bfe4dae7966c6b7ffef0b3016e66d174e9be'),
}
CORE_CHECK = Path('/nfs/home/zhengzhongqiang/.codex/skills/xiangshan/xiangshan-run/xiangshan-core-contract-check/scripts/check_core_contract.py')
DRAM_CONFIG = Path('/nfs/home/share/ci-workloads/DRAMsim3/configs/XiangShan.ini')


def select_profile(benchmark_type, override=None, sha256=None):
    if benchmark_type not in PROFILES:
        raise ValueError('unknown LoopPoint checkpoint set: ' + benchmark_type)
    if (override is None) != (sha256 is None):
        raise ValueError('--profile and --profile-sha256 must be specified together')
    if override is not None:
        if len(sha256) != 64 or any(ch not in '0123456789abcdef' for ch in sha256):
            raise ValueError('invalid profile SHA256')
        return Path(override), sha256
    return PROFILES[benchmark_type]


def read(path):
    return json.loads(Path(path).read_text())


def digest(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b''):
            h.update(block)
    return h.hexdigest()


def write(path, value):
    with Path(path).open('x') as stream:
        json.dump(value, stream, indent=2, allow_nan=False)
        stream.write('\n')


def verify(item, seen):
    key = (item['path'], item['sha256'])
    if key not in seen:
        if digest(item['path']) != item['sha256']:
            raise ValueError('artifact changed: ' + item['path'])
        seen.add(key)


def point(value):
    if value.get('kind') != 'pc':
        raise ValueError('LoopPoint CI requires plain PC/count markers')
    pc, count = int(str(value['pc']), 0), int(str(value['count']), 0)
    if pc <= 0 or count <= 0:
        raise ValueError('invalid marker')
    return {'pc': hex(pc), 'count': str(count), 'kind': 'pc'}


def marker_issues(case, counts):
    w, s, e = (point(case[label]) for label in ('W', 'S', 'E'))
    issues = []
    if counts.get(int(w['pc'], 0), 0) != int(w['count']) - 1:
        issues.append('W_BASELINE_MISMATCH')
    for label, marker in [('S', s), ('E', e)]:
        if counts.get(int(marker['pc'], 0), 0) >= int(marker['count']):
            issues.append(label + '_ALREADY_PASSED')
    if s['pc'] == e['pc'] and int(e['count']) <= int(s['count']):
        issues.append('SHARED_PC_ORDER_INVALID')
    return issues


def region_config(case, counts, output):
    config = {'version': 3, 'region': int(case['representative'] or 0),
              'app_begin': case['app_begin'], 'app_end': case['app_end'],
              'warmup_regions': case['warmup_regions'], 'output': str(output),
              'effective_diagnostics': 1, 'effective_exclude_ranges': case['exclusions']['path']}
    for prefix, label in [('start', 'S'), ('end', 'E')]:
        marker = point(case[label])
        config.update({prefix + '_pc': marker['pc'], prefix + '_count': int(marker['count']),
                       prefix + '_baseline': counts.get(int(marker['pc'], 0), 0),
                       prefix + '_target': '0x0', prefix + '_kind': 'pc'})
    for key in ['expected_warmup_effective', 'expected_measurement_effective']:
        if case.get(key) is not None:
            config[key] = case[key]
    return config


def load_full_roi_profile(profile, path):
    cases = profile.get('cases', [])
    if profile.get('schema_version') != 1 or profile.get('harts') != 2 or not cases:
        raise ValueError('unsupported or empty full-ROI profile')
    ids = [c['case_id'] for c in cases]
    workloads = {c['workload'] for c in cases}
    if (len(ids) != len(set(ids)) or len(cases) != len(workloads)
            or len(cases) != profile['expected_workloads']
            or len({c['image']['path'] for c in cases}) != profile['expected_unique_images']):
        raise ValueError('full-ROI population mismatch')
    if {Path(t['path']).name for t in profile['tools']} != {
            'roi_performance.py', 'run_roi_performance.py', 'batch_resources.py'}:
        raise ValueError('unexpected ROIperf tool bundle')
    seen = set()
    for item in [*profile['tools'], profile['restorer'], profile['registry'], profile['batch_contract']]:
        verify(item, seen)
    batch, registry = read(profile['batch_contract']['path']), read(profile['registry']['path'])
    if batch.get('harts') != 2 or len(registry.get('profiles', [])) != len(cases):
        raise ValueError('invalid original-image hart evidence')
    roots = {str(Path(r['checkpoint_home']).resolve()): r for r in registry['profiles']}
    for case in cases:
        w = case['workload']
        if (w in ('.', '..') or Path(w).name != w or case['case_id'] != w + '/full_roi'
                or case['representative'] is not None or case['warmup_regions'] != 0):
            raise ValueError('invalid full-ROI program identity')
        for key in ['image', 'binary', 'image_metadata', 'identity', 'roi_map', 'roi_trace', 'exclusions']:
            verify(case[key], seen)
        image, identity, mapping = (read(case[k]['path']) for k in ['image_metadata', 'identity', 'roi_map'])
        if (image.get('status') != 'PASS' or image.get('harts') != 2 or identity.get('harts') != 2
                or mapping.get('harts') != 2 or image['argv'] != case['argv'] or identity['argv'] != case['argv']):
            raise ValueError('original-image configuration mismatch: ' + w)
        for key, source, hash_key in [('image', 'firmware', 'firmware_sha256'),
                                      ('binary', 'binary', 'binary_sha256')]:
            if (Path(image[source]).resolve() != Path(case[key]['path']).resolve()
                    or case[key]['sha256'] != image[hash_key]
                    or case[key]['sha256'] != identity[hash_key]
                    or case[key]['sha256'] != batch['inputs'][w][hash_key]):
                raise ValueError('original-image artifact binding mismatch: ' + w)
        if mapping['binary_sha256'] != case['binary']['sha256']:
            raise ValueError('ROI map belongs to another binary: ' + w)
        for label, key in [('S', 'roi_begin'), ('E', 'roi_end')]:
            marker = point(case[label])
            if marker['pc'] != hex(int(mapping[key], 0)) or marker['count'] != '1':
                raise ValueError('full-ROI marker/map mismatch: ' + w)
            if not int(case['app_begin'], 0) <= int(marker['pc'], 0) < int(case['app_end'], 0):
                raise ValueError('full-ROI marker outside application: ' + w)
        if any(case[k] != mapping[k] for k in ['app_begin', 'app_end']):
            raise ValueError('full-ROI application range mismatch: ' + w)
        root = roots.get(str(Path(case['image']['path']).resolve().parent), {})
        if (root.get('num_harts') != 2 or root.get('image_sha256') != case['image']['sha256']
                or root.get('evidence') != case['image_metadata']['path']):
            raise ValueError('original image lacks registered dual-hart evidence: ' + w)
    profile['_manifest'] = {'path': str(path), 'sha256': digest(path)}
    return profile


def load_profile(path, expected_sha=None):
    path = Path(path).resolve()
    if expected_sha and digest(path) != expected_sha:
        raise ValueError('profile manifest hash mismatch')
    profile = read(path)
    if profile.get('mode') == 'full_roi':
        return load_full_roi_profile(profile, path)
    cases = profile.get('cases', [])
    if profile.get('schema_version') != 1 or profile.get('harts') != 2 or not cases:
        raise ValueError('unsupported or empty LoopPoint profile')
    ids = [case['case_id'] for case in cases]
    workloads = {case['workload'] for case in cases}
    images = {str(Path(case['checkpoint']['path']).resolve()) for case in cases}
    if (len(ids) != len(set(ids)) or len(cases) != profile['expected_representatives']
            or len(workloads) != profile['expected_workloads']
            or len(images) != profile['expected_unique_checkpoints']):
        raise ValueError('profile population mismatch')
    tool_names = {Path(item['path']).name for item in profile['tools']}
    if tool_names != {'roi_performance.py', 'run_roi_performance.py', 'batch_resources.py'}:
        raise ValueError('unexpected ROIperf tool bundle')
    seen, metadata_cache = set(), {}
    for item in profile['tools'] + [profile['restorer'], profile['checkpoint_list'], profile['registry']]:
        verify(item, seen)
    weights = defaultdict(float)
    for case in cases:
        if case['case_id'] != case['workload'] + '/' + str(case['representative']):
            raise ValueError('representative identity mismatch')
        if (case['workload'] in ('.', '..') or Path(case['workload']).name != case['workload']
                or not str(case['representative']).isdigit()):
            raise ValueError('unsafe representative path')
        for key in ['checkpoint', 'marker_snapshot', 'exclusions', 'generation', 'restore', 'metadata']:
            verify(case[key], seen)
        generation, restore = read(case['generation']['path']), read(case['restore']['path'])
        if (generation.get('status') != 'PASS' or generation.get('harts') != 2
                or generation.get('checkpoint_sha256') != case['checkpoint']['sha256']
                or generation.get('restorer_sha256') != profile['restorer']['sha256']
                or Path(generation['checkpoint']).resolve() != Path(case['checkpoint']['path']).resolve()
                or restore.get('status') != 'NORMAL_EXIT_PASS' or restore.get('returncode') != 0
                or restore.get('normal_exit') is not True
                or Path(restore['checkpoint']).resolve() != Path(case['checkpoint']['path']).resolve()):
            raise ValueError('checkpoint generation/restore identity mismatch: ' + case['case_id'])
        key = case['metadata']['path']
        if key not in metadata_cache:
            metadata_cache[key] = read(key)
        item = metadata_cache[key][str(case['representative'])]
        expected_w = item.get('warmup', {}).get('start', item['simulation']['start'])
        for expected, actual in [(expected_w, case['W']), (item['simulation']['start'], case['S']),
                                 (item['simulation']['end'], case['E']), (generation['W'], case['W'])]:
            if point(expected) != point(actual):
                raise ValueError('frozen marker changed: ' + case['case_id'])
        for key in ['multiplier', 'cluster_weight']:
            value = case[key]
            if not isinstance(value, (float, int)) or not math.isfinite(value) or value <= 0 or value != item[key]:
                raise ValueError('invalid or changed representative ' + key)
        weights[case['workload']] += case['cluster_weight']
    if any(not math.isclose(weight, 1, abs_tol=1e-6) for weight in weights.values()):
        raise ValueError('workload representative weights do not cover the frozen population')
    profile['_manifest'] = {'path': str(path), 'sha256': digest(path)}
    return profile


def load_tools(profile):
    folder = str(Path(profile['tools'][0]['path']).parent)
    if any(str(Path(item['path']).parent) != folder for item in profile['tools']):
        raise ValueError('ROIperf tools must share one frozen folder')
    sys.path.insert(0, folder)
    modules = [importlib.import_module(name) for name in ['roi_performance', 'run_roi_performance']]
    if any(str(Path(module.__file__).resolve().parent) != folder for module in modules):
        raise ValueError('ROIperf module cache does not match the frozen tool bundle')
    return tuple(modules)


def classify(profile, workloads=None):
    selected = set(workloads or {case['workload'] for case in profile['cases']})
    known = {case['workload'] for case in profile['cases']}
    if not selected or not selected <= known:
        raise ValueError('unknown or empty workload selection: ' + ','.join(sorted(selected - known)))
    if profile.get('mode') == 'full_roi':
        return [(case, {}) for case in profile['cases'] if case['workload'] in selected], []
    ready, blocked = [], []
    for case in profile['cases']:
        if case['workload'] not in selected:
            continue
        counts = {int(pc, 0): int(count) for pc, count in read(case['marker_snapshot']['path'])['pc_counts'].items()}
        errors = marker_issues(case, counts)
        if errors:
            blocked.append({'case_id': case['case_id'], 'workload': case['workload'], 'errors': errors})
        else:
            ready.append((case, counts))
    return ready, blocked


def nodiff_tools():
    path = Path(__file__).with_name('looppoint_nodiff.py')
    spec = importlib.util.spec_from_file_location('looppoint_nodiff', path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def build_plan(profile, output, workloads=None, no_diff=False):
    roi, runner = load_tools(profile)
    ready, blocked = classify(profile, workloads)
    output = Path(output).resolve()
    output.mkdir(parents=True, exist_ok=False)
    full = profile.get('mode') == 'full_roi'
    cases, artifacts = [], [profile['_manifest'], *profile['tools'], profile['restorer']]
    if full:
        artifacts.extend([profile['registry'], profile['batch_contract']])
    layouts = {}
    if no_diff:
        nd = nodiff_tools()
        nd.image_evidence(profile)
        if not full:
            artifacts.extend([profile['registry'], profile['checkpoint_list']])
        selected = {c['workload'] for c, _ in ready} | {c['workload'] for c in blocked}
        for original in profile['cases']:
            workload = original['workload']
            if workload in selected and workload not in layouts:
                binding, evidence = nd.instruction_layout(profile, original, output / 'layouts' / workload)
                layouts[workload] = binding
                artifacts.extend([binding[k] for k in ['binary', 'identity', 'instruction_layout', 'disassembler']])
                artifacts.append(evidence)
    for original, counts in ready:
        directory = output / 'cases' / original['case_id']
        directory.mkdir(parents=True)
        config_path = directory / 'region.cfg'
        config = region_config(original, counts, directory / 'region-end.json')
        if no_diff:
            config['instruction_layout'] = layouts[original['workload']]['instruction_layout']['path']
        config_path.write_text(''.join(f'{key} {value}\n' for key, value in config.items()))
        cases.append({'case_id': original['case_id'], 'arm': 'full_roi' if full else 'checkpoint',
                      'workload': original['workload'], 'representative': original['representative'],
                      'multiplier': original.get('multiplier', 1), 'repetition': 0,
                      'W': None if full else point(original['W']), 'S': point(original['S']), 'E': point(original['E']),
                      'image': original['image' if full else 'checkpoint']['path'], 'config': roi.artifact(config_path),
                      'expected_receipt': config['output'],
                      'launch_mode': 'boot_original_image' if full else 'restore_checkpoint'})
        keys = (['image', 'binary', 'image_metadata', 'identity', 'roi_map', 'roi_trace', 'exclusions'] if full
                else ['checkpoint', 'marker_snapshot', 'exclusions', 'generation', 'restore', 'metadata'])
        for key in keys:
            artifacts.append(original[key])
    # Shared W images remain shared, but each representative has its own config and execution.
    artifacts = list({(item['path'], item['sha256']): item for item in artifacts}.values())
    requested = [case['case_id'] for case, _ in ready] + [case['case_id'] for case in blocked]
    plan = {'schema_version': 1, 'workload': profile['id'], 'harts': 2, 'frequency_hz': None,
            'interval': roi.INTERVAL, 'artifacts': artifacts, 'cases': cases,
            'requested_case_ids': requested, 'blocked_cases': blocked,
            'status': 'PREPARED_NOT_MEASURED', 'numeric_correctness_validated': False,
            'performance_accuracy_validated': False}
    if no_diff:
        plan.update(checking_mode='no-diff', differential_checking=False,
                    differential_correctness_validated=False)
        plan['artifacts'].append(roi.artifact(Path(__file__).with_name('looppoint_nodiff.py')))
    write(output / 'plan.json', plan)
    return plan, roi, runner


def summarize(requested, blocked, measurements):
    expected, blocked_ids = set(requested), {item['case_id'] for item in blocked}
    counts = Counter(row['case_id'] for row in measurements)
    duplicates = sorted(key for key, count in counts.items() if count != 1)
    unknown = sorted(set(counts) - expected)
    valid = [row for row in measurements if row.get('valid') is True and counts[row['case_id']] == 1]
    invalid = [row for row in measurements if row.get('valid') is not True]
    missing = sorted(expected - set(counts) - blocked_ids)
    bad_ids = blocked_ids | set(missing) | {row['case_id'] for row in invalid} | set(duplicates)
    bad_workloads = {case_id.split('/')[0] for case_id in bad_ids}
    weighted = defaultdict(float)
    for row in valid:
        if row['workload'] not in bad_workloads:
            weighted[row['workload']] += row['multiplier'] * row['cycles']
    passed = bool(expected) and not (blocked or missing or invalid or duplicates or unknown)
    return {'status': 'PASS' if passed else 'FAIL', 'requested': len(requested),
            'completed': len(valid), 'blocked': len(blocked), 'blocked_cases': blocked,
            'missing': missing, 'invalid': invalid, 'duplicates': duplicates, 'unknown': unknown,
            'weighted_checkpoint_cycles': dict(weighted), 'incomplete_workloads': sorted(bad_workloads),
            'measurements': measurements, 'performance_accuracy_validated': False,
            'numeric_correctness_validated': False,
            'meaning': 'W/S/E receipts and differential checking only; no full-ROI or numeric oracle comparison.'}


def full_image_preflight(profile, output, nemu, manifest=None, emu=None):
    output = Path(output)
    stage = 'pre-run' if manifest else 'intent'
    # The shared CLI requires sliced-checkpoint JSON for these stages.
    # Its contract API supports direct images without relabeling boot firmware as checkpoints.
    name = 'looppoint_common_core_check'
    spec = importlib.util.spec_from_file_location(name, CORE_CHECK)
    core = importlib.util.module_from_spec(spec)
    sys.modules[name] = core
    spec.loader.exec_module(core)
    requests = []
    for case in profile['cases']:
        directory = output / 'core-images' / case['workload']
        requests.append(dict(stage=stage, spec_dir=str(directory),
                             manifest=str(manifest or directory / 'build-validation.json'),
                             emu=str(emu or directory / 'emu-gsim'), nemu_so=str(nemu),
                             nemu_capability='multi-core' if not manifest else None,
                             expected_cores=2, expected_case_count=1, checkpoint_json=None,
                             checkpoint_image=case['image']['path'],
                             checkpoint_home=str(Path(case['image']['path']).parent),
                             profile_registry=profile['registry']['path']))
    write(output / 'preflight-api.json', {'checker': {'path': str(CORE_CHECK), 'sha256': digest(CORE_CHECK)},
                                         'function': 'check_contract', 'requests': requests})
    reports, logs = [], []
    for request in requests:
        data = core.check_contract(argparse.Namespace(**request))
        report, _ = core.write_reports(Path(request['spec_dir']), stage, data)
        logs.append(request['checkpoint_image'] + ': ' + data['status'])
        (output / 'preflight.log').write_text('\n'.join(logs) + '\n')
        if (data.get('status') != 'PASS' or data.get('expected_cores') != 2
                or data.get('resolved_images') != [str(Path(request['checkpoint_image']).resolve())]):
            raise ValueError('original-image common preflight failed; see ' + str(report))
        reports.append((data, {'path': str(report), 'sha256': digest(report)}))
    combined = dict(reports[0][0])
    combined.update(image_kind='original_boot_firmware',
                    resolved_images=[case['image']['path'] for case in profile['cases']],
                    case_count=len(reports), image_reports=[artifact for _, artifact in reports])
    target = output / 'workflow-preflight' / ('core-contract-' + stage + '.json')
    target.parent.mkdir(parents=True, exist_ok=True)
    write(target, combined)
    return target


def backend(spec, profile, output, no_diff=False):
    spec, output = Path(spec).resolve(), Path(output).resolve()
    manifest_path = spec / 'build-validation.json'
    manifest = read(manifest_path)
    if (manifest.get('schema_version') != 2 or manifest.get('num_cores') != 2
            or manifest.get('emulator') != 'gsim' or manifest.get('status') != 'static_validated'
            or (not no_diff and manifest.get('nemu', {}).get('capability') != 'multi-core')):
        raise ValueError('a validated two-core GSIM build is required' if no_diff else
                         'a validated two-core GSIM/NEMU build is required')
    pgo = manifest.get('pgo_validation', {})
    if (pgo.get('status') != 'passed' or pgo.get('method') != 'BOLT'
            or pgo.get('emu_sha256') != manifest['emu_sha256'] or pgo.get('active_harts') != [0, 1]):
        raise ValueError('missing per-hart BOLT build validation')
    emu, nemu = spec / 'emu-gsim', spec / 'riscv64-nemu-interpreter-so'
    verify({'path': str(emu), 'sha256': manifest['emu_sha256']}, set())
    if not no_diff:
        verify({'path': str(nemu), 'sha256': manifest['nemu']['sha256']}, set())
    if not os.access(emu, os.X_OK):
        raise ValueError('EMU is not executable')
    if no_diff:
        nodiff_tools().validate_build(spec)
        roi, _ = load_tools(profile)
        admission = nodiff_tools().preflight(profile, output, roi.artifact(emu), roi.artifact(manifest_path))
        return {'kind': 'emu', 'harts': 2, 'interval': roi.INTERVAL, 'frequency_hz': None,
                'checking_mode': 'no-diff', 'differential_checking': False,
                'emu': roi.artifact(emu), 'restorer': profile['restorer'],
                'target_config': roi.artifact(manifest_path), 'preflight': roi.artifact(admission)}
    if profile.get('mode') == 'full_roi':
        admission = full_image_preflight(profile, output, nemu, manifest_path, emu)
    else:
        command = [sys.executable, str(CORE_CHECK), '--stage', 'pre-run', '--spec-dir', str(output),
                   '--manifest', str(manifest_path), '--emu', str(emu), '--nemu-so', str(nemu),
                   '--checkpoint-home', profile['checkpoint_home'], '--checkpoint-json', profile['checkpoint_list']['path'],
                   '--profile-registry', profile['registry']['path'], '--expected-cores', '2',
                   '--expected-case-count', str(profile['expected_unique_checkpoints'])]
        write(output / 'preflight-command.json', command)
        result = subprocess.run(command, text=True, capture_output=True)
        (output / 'preflight.log').write_text(result.stdout + result.stderr)
        if result.returncode:
            raise ValueError('common core/checkpoint/NEMU preflight failed; see preflight.log')
        admission = output / 'workflow-preflight/core-contract-pre-run.json'
    roi, _ = load_tools(profile)
    return {'kind': 'emu', 'harts': 2, 'interval': roi.INTERVAL, 'frequency_hz': None,
            'emu': roi.artifact(emu), 'nemu': roi.artifact(nemu), 'restorer': profile['restorer'],
            'target_config': roi.artifact(manifest_path),
            'preflight': roi.artifact(admission)}


def worker_capacity(workers, tasks, available_memory, host_threads=1):
    if workers != -1 and workers <= 0:
        raise ValueError('workers must be -1 (all tasks) or a positive integer')
    if not tasks:
        return 0
    host_threads = positive(host_threads)
    requested = tasks if workers == -1 else workers
    capacity = min(requested, tasks, host_core_limit() // host_threads,
                   max(0, (available_memory - 16 * 2**30) // (2 * 2**30)))
    if capacity < 1:
        raise ValueError('insufficient memory for even one EMU with the reserve')
    return capacity


def run(profile, spec, output, workers, max_cycles, workloads=None, cst_file=None, dump_db=False,
        no_diff=False, gsim_threads=8):
    gsim_threads = positive(gsim_threads)
    validate_gsim_threads(spec, gsim_threads)
    if workers != -1 and workers <= 0:
        raise ValueError('workers must be -1 (all tasks) or a positive integer')
    if not 0 < max_cycles < 2**64:
        raise ValueError('cycle safety limit must fit a positive uint64')
    if max_cycles != 2**64-1 and max_cycles > 2**63-1:
        raise ValueError('explicit EMU cycle limit must fit a signed 64-bit integer')
    plan, roi, runner = (build_plan(profile, output, workloads, no_diff=True) if no_diff else
                         build_plan(profile, output, workloads))
    output = Path(output).resolve()
    print('BATCH_PREPARED ' + json.dumps({'profile': profile['id'],
          'selected': len(plan['requested_case_ids']), 'runnable': len(plan['cases']),
          'blocked': len(plan['blocked_cases']), 'output': str(output)}, allow_nan=False), flush=True)
    target = backend(spec, profile, output, no_diff=True) if no_diff else backend(spec, profile, output)
    full = profile.get('mode') == 'full_roi'
    memory = available_memory()
    capacity = worker_capacity(workers, len(plan['cases']), memory, gsim_threads)
    os.environ['LP_EMU_SLOT_DIR'] = str(output / 'execution-slots')
    os.environ['LP_EMU_SLOTS'] = str(capacity)
    write(output / 'concurrency.json', {'requested': workers, 'effective': capacity,
                                        'mode': 'all_selected_tasks' if workers == -1 else 'resource_bounded',
                                        'ready_tasks': len(plan['cases']), 'available_memory': memory,
                                        'host_threads_per_emu': gsim_threads})
    checking_args = ['--no-diff'] if no_diff else ['--diff', '{nemu}']
    launch = {'backend': target,
              'argv': [sys.executable, str(Path(__file__).with_name('gsim_ci_runtime.py').resolve()),
                       'run', '--threads', str(gsim_threads), '--spec-dir', str(Path(spec).resolve()),
                       '--receipt', '{case_dir}/host-placement.json', '--',
                       '{emu}', '-i', '{image}', *checking_args, '--ram-size=512MB',
                       '--dramsim3-ini=' + str(DRAM_CONFIG),
                       '--dramsim3-outdir={case_dir}/dramsim3'],
              'checkpoint_args': ['-r', '{restorer}', '--overwrite-auto=1'],
              'environment': {'LP_QEMU_CONTROL': 'keep-timers', 'GSIM_THREADS': str(gsim_threads)}}
    if max_cycles != 2**64-1:
        launch['argv'] += ['-C', str(max_cycles)]
    runtime = {'build': target['target_config'],
               'max_cycles_safety_limit': None if max_cycles == 2**64-1 else max_cycles,
               'normal_stop': 'representative E marker', 'dump_db': dump_db,
               'host_threads': gsim_threads, 'placement': 'contiguous-physical-cores-one-NUMA'}
    if no_diff:
        runtime.update(checking_mode='no-diff', differential_checking=False)
    plan['artifacts'].append(target['target_config'])
    if cst_file:
        cst = roi.artifact(cst_file)
        plan['artifacts'].append(cst)
        launch['argv'] += ['--cst-file', cst['path']]
        runtime['constantin'] = cst
    if dump_db:
        launch['argv'].append('--dump-db')
    plan['artifacts'].append(roi.artifact(DRAM_CONFIG))
    plan['artifacts'].append(roi.artifact(Path(__file__).with_name('gsim_ci_runtime.py').resolve()))
    write(output / 'runtime-config.json', runtime)
    target['target_config'] = roi.artifact(output / 'runtime-config.json')
    for case in plan['cases']:
        (Path(case['config']['path']).parent / 'dramsim3').mkdir()
    progress_path = Path(__file__).with_name('roi_ci_progress.py')
    progress_spec = importlib.util.spec_from_file_location('roi_ci_progress', progress_path)
    progress_module = importlib.util.module_from_spec(progress_spec)
    progress_spec.loader.exec_module(progress_module)
    progress = progress_module.ProgressReporter(plan, output, workers, capacity)
    progress.start()
    records = []
    try:
        if plan['cases']:
            records = (nodiff_tools().run_suite(plan, launch, output / 'execution', roi, workers=capacity)
                       if no_diff else runner.run_suite(plan, launch, output / 'execution', workers=capacity))
    except BaseException as error:
        progress.finish(records, error=error)
        raise
    else:
        progress.finish(records)
    by_id = {case['case_id']: case for case in plan['cases']}
    measurements = []
    for record in records:
        case = by_id[record['case_id']]
        row = {key: case[key] for key in ['case_id', 'workload', 'representative', 'multiplier']}
        try:
            if record['returncode'] != 0 or 'receipt' not in record:
                raise ValueError('nonzero exit or missing E receipt')
            if record['receipt']['path'] != case['expected_receipt']:
                raise ValueError('unexpected E receipt path')
            roi.check_artifact(record['receipt'])
            receipt = read(record['receipt']['path'])
            validated = (nodiff_tools().validate_receipt(receipt, case, 2, roi, mode='no-diff')
                         if no_diff else roi.validate_receipt(receipt, case, 2))
            if not no_diff and receipt.get('differential_checking') is False:
                raise ValueError('DUT-only receipt cannot pass differential validation')
            row.update(validated, valid=True, receipt=record['receipt']['path'])
            if full:
                hs = receipt['measurement_harts']
                if any(h['measured_retired_application_range'] <= 0 for h in hs):
                    raise ValueError('full ROI lacks application commits from every hart')
                row['measurement_harts'] = [dict(h, ipc=h['measured_retired_all']/row['cycles']) for h in hs]
                row['aggregate_ipc'] = row['retired_instructions']['all']/row['cycles']
                row['effective_work_diagnostics'] = receipt.get('effective_work_diagnostics')
        except (ValueError, KeyError, OSError) as error:
            row.update(valid=False, error=str(error))
        measurements.append(row)
    summary = summarize(plan['requested_case_ids'], plan['blocked_cases'], measurements)
    if full:
        summary.pop('weighted_checkpoint_cycles')
        summary.update(full_roi_metrics={r['workload']: r for r in measurements
                                        if r.get('valid') and r['case_id'] in plan['requested_case_ids']
                                        and r['case_id'] not in summary['duplicates']},
                       program_exit_validated=False, measurement_mode='full_roi',
                       meaning='Original image to complete ROI end retirement group; not program exit or numeric oracle validation.')
    if no_diff:
        summary.update(checking_mode='no-diff', differential_checking=False,
                       differential_correctness_validated=False,
                       instruction_source=nodiff_tools().INSTRUCTION_SOURCE,
                       effective_work_diagnostics_status='PARTIAL_UNKNOWN_PRIVILEGE',
                       effective_work_filtering_complete=False,
                       meaning='DUT architectural PC/count W/S/E receipts only; no differential checking, '
                               'full-ROI accuracy or numeric oracle comparison.')
    summary['profile'] = profile['_manifest']
    summary['result_directory'] = str(output)
    write(output / 'summary.json', summary)
    progress.results(summary, measurements)
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--benchmark-type', choices=sorted(PROFILES), default='splash2-looppoint-multi')
    parser.add_argument('--profile', type=Path)
    parser.add_argument('--profile-sha256')
    parser.add_argument('--check', action='store_true')
    parser.add_argument('--intent', action='store_true')
    parser.add_argument('--nemu-so', type=Path)
    parser.add_argument('--no-diff', action='store_true',
                        help='DUT-only PC/count W/S/E; no runtime reference library or differential claim')
    parser.add_argument('--require-source', type=Path)
    parser.add_argument('--prepare-only', action='store_true')
    parser.add_argument('--spec-dir', type=Path)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--workers', type=int, default=-1,
                        help='-1: queue all selected tasks; live EMUs are CPU/memory bounded')
    parser.add_argument('--gsim-threads', type=int, default=8)
    parser.add_argument('--max-cycles', type=int)
    parser.add_argument('--workloads', default='')
    parser.add_argument('--cst-file', type=Path)
    parser.add_argument('--dump-db', action='store_true')
    args = parser.parse_args()
    try:
        profile = load_profile(*select_profile(args.benchmark_type, args.profile, args.profile_sha256))
        if args.require_source:
            for path in ['src/test/csrc/common/looppoint.cpp', 'src/test/csrc/common/qemu-control.cpp']:
                if not (args.require_source / path).is_file():
                    raise ValueError('selected test revision lacks LoopPoint or QEMU notification support: ' + path)
        workloads = [item.strip() for item in args.workloads.split(',') if item.strip()] or None
        if args.no_diff and (args.check or args.intent):
            nodiff_tools().image_evidence(profile)
            if args.spec_dir:
                nodiff_tools().validate_build(args.spec_dir)
        if args.intent and args.no_diff:
            if args.output is None:
                raise ValueError('--intent --no-diff requires --output')
            args.output.mkdir(parents=True, exist_ok=False)
            if args.spec_dir:
                backend(args.spec_dir, profile, args.output, no_diff=True)
            else:
                nodiff_tools().preflight(profile, args.output)
            print(json.dumps({'status': 'PASS', 'checking_mode': 'no-diff',
                              'differential_checking': False, 'expected_cores': 2,
                              'programs': len({c['workload'] for c in profile['cases']})}))
            return 0
        if args.intent:
            if profile.get('mode') != 'full_roi' or args.output is None or args.nemu_so is None:
                raise ValueError('--intent requires full-ROI profile, --output and --nemu-so')
            args.output.mkdir(parents=True, exist_ok=False)
            full_image_preflight(profile, args.output, args.nemu_so)
            print(json.dumps({'status': 'PASS', 'programs': len(profile['cases']), 'mode': 'full_roi'}))
            return 0
        if args.check:
            ready, blocked = classify(profile, workloads)
            if profile.get('mode') == 'full_roi':
                print(json.dumps({'status': 'READY', 'mode': 'full_roi', 'profile_id': profile['id'],
                                  'checking_mode': 'no-diff' if args.no_diff else 'diff',
                                  'programs': len(ready), 'workloads': sorted(c['workload'] for c, _ in ready),
                                  'blocked': []}, indent=2))
                return 0
            print(json.dumps({'status': 'READY_WITH_BLOCKED_CASES' if blocked else 'READY',
                              'representatives': len(ready) + len(blocked), 'ready': len(ready),
                              'blocked': blocked, 'unique_checkpoints': profile['expected_unique_checkpoints'],
                              'checking_mode': 'no-diff' if args.no_diff else 'diff',
                              'profile_id': profile['id'], 'checkpoint_home': profile['checkpoint_home'],
                              'checkpoint_json': profile['checkpoint_list']['path'],
                              'profile_registry': profile['registry']['path']}, indent=2))
            return 0
        if args.output is None:
            raise ValueError('--output is required')
        if args.prepare_only:
            plan, _, _ = build_plan(profile, args.output, workloads, no_diff=args.no_diff)
            print(json.dumps({'status': plan['status'], 'requested': len(plan['requested_case_ids']),
                              'ready': len(plan['cases']), 'blocked': plan['blocked_cases']}, indent=2))
            return 0
        if args.spec_dir is None:
            raise ValueError('--spec-dir is required')
        max_cycles = args.max_cycles if args.max_cycles is not None else (
            2**64-1 if profile.get('mode') == 'full_roi' else 2000000000)
        result = run(profile, args.spec_dir, args.output, args.workers, max_cycles, workloads,
                     cst_file=args.cst_file, dump_db=args.dump_db, no_diff=args.no_diff,
                     gsim_threads=args.gsim_threads)
        summary_file = os.environ.get('GITHUB_STEP_SUMMARY')
        if summary_file:
            with Path(summary_file).open('a') as stream:
                stream.write(f"## {profile['id']}: {result['status']}\n\nRequested: {result['requested']}; "
                             f"valid E receipts: {result['completed']}; blocked: {result['blocked']}.\n\n"
                             f"Results: `{args.output}`\n\nNo sampling-accuracy, program-exit or numeric-oracle claim.\n")
                if args.no_diff:
                    stream.write('\nDUT-only PC/count receipts; differential correctness was not validated.\n')
                if result.get('measurement_mode') == 'full_roi':
                    stream.write('\n| Program | ROI cycles | Instructions | Hart0 IPC | Hart1 IPC | Aggregate IPC |\n|---|---:|---:|---:|---:|---:|\n')
                    for w, m in sorted(result['full_roi_metrics'].items()):
                        ipcs = {h['hart']: h['ipc'] for h in m['measurement_harts']}
                        stream.write(f"| {w} | {m['cycles']} | {m['retired_instructions']['all']} | "
                                     f"{ipcs[0]:.6f} | {ipcs[1]:.6f} | {m['aggregate_ipc']:.6f} |\n")
        return 0 if result['status'] == 'PASS' else 1
    except (ValueError, KeyError, OSError, subprocess.SubprocessError) as error:
        print('LOOPPOINT_CI_ERROR: ' + str(error), file=sys.stderr)
        return 2


if __name__ == '__main__':
    raise SystemExit(main())

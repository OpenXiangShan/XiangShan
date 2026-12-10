#!/usr/bin/env python3
"""Run a frozen LoopPoint checkpoint profile through the existing ROIperf runner."""
import argparse
from collections import Counter, defaultdict
import hashlib
import importlib
import json
import math
import os
from pathlib import Path
import subprocess
import sys

DEFAULT_PROFILE = Path('/nfs/home/zhengzhongqiang/WorkL3Prefetch/looppoint-experiments/20261210-multi-merged-ci-v1/profile.json')
DEFAULT_PROFILE_SHA256 = 'bf3a4a7998cb8e367b2d78899321816e4892e474f71219f68fe43ecf2b1b130e'
PROFILES = {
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
    config = {'version': 3, 'region': int(case['representative']),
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


def load_profile(path, expected_sha=None):
    path = Path(path).resolve()
    if expected_sha and digest(path) != expected_sha:
        raise ValueError('profile manifest hash mismatch')
    profile = read(path)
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


def build_plan(profile, output, workloads=None):
    roi, runner = load_tools(profile)
    ready, blocked = classify(profile, workloads)
    output = Path(output).resolve()
    output.mkdir(parents=True, exist_ok=False)
    cases, artifacts = [], [profile['_manifest'], *profile['tools'], profile['restorer']]
    for original, counts in ready:
        directory = output / 'cases' / original['case_id']
        directory.mkdir(parents=True)
        config_path = directory / 'region.cfg'
        config = region_config(original, counts, directory / 'region-end.json')
        config_path.write_text(''.join(f'{key} {value}\n' for key, value in config.items()))
        cases.append({'case_id': original['case_id'], 'arm': 'checkpoint',
                      'workload': original['workload'], 'representative': original['representative'],
                      'multiplier': original['multiplier'], 'repetition': 0,
                      'W': point(original['W']), 'S': point(original['S']), 'E': point(original['E']),
                      'image': original['checkpoint']['path'], 'config': roi.artifact(config_path),
                      'expected_receipt': config['output'], 'launch_mode': 'restore_checkpoint'})
        for key in ['checkpoint', 'marker_snapshot', 'exclusions', 'generation', 'restore', 'metadata']:
            artifacts.append(original[key])
    # Shared W images remain shared, but each representative has its own config and execution.
    artifacts = list({(item['path'], item['sha256']): item for item in artifacts}.values())
    requested = [case['case_id'] for case, _ in ready] + [case['case_id'] for case in blocked]
    plan = {'schema_version': 1, 'workload': profile['id'], 'harts': 2, 'frequency_hz': None,
            'interval': roi.INTERVAL, 'artifacts': artifacts, 'cases': cases,
            'requested_case_ids': requested, 'blocked_cases': blocked,
            'status': 'PREPARED_NOT_MEASURED', 'numeric_correctness_validated': False,
            'performance_accuracy_validated': False}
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


def backend(spec, profile, output):
    spec, output = Path(spec).resolve(), Path(output).resolve()
    manifest_path = spec / 'build-validation.json'
    manifest = read(manifest_path)
    if (manifest.get('schema_version') != 2 or manifest.get('num_cores') != 2
            or manifest.get('emulator') != 'gsim' or manifest.get('status') != 'static_validated'
            or manifest.get('nemu', {}).get('capability') != 'multi-core'):
        raise ValueError('a validated two-core GSIM/NEMU build is required')
    pgo = manifest.get('pgo_validation', {})
    if (pgo.get('status') != 'passed' or pgo.get('method') != 'BOLT'
            or pgo.get('emu_sha256') != manifest['emu_sha256'] or pgo.get('active_harts') != [0, 1]):
        raise ValueError('missing per-hart BOLT build validation')
    emu, nemu = spec / 'emu-gsim', spec / 'riscv64-nemu-interpreter-so'
    verify({'path': str(emu), 'sha256': manifest['emu_sha256']}, set())
    verify({'path': str(nemu), 'sha256': manifest['nemu']['sha256']}, set())
    if not os.access(emu, os.X_OK):
        raise ValueError('EMU is not executable')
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
    roi, _ = load_tools(profile)
    return {'kind': 'emu', 'harts': 2, 'interval': roi.INTERVAL, 'frequency_hz': None,
            'emu': roi.artifact(emu), 'nemu': roi.artifact(nemu), 'restorer': profile['restorer'],
            'target_config': roi.artifact(manifest_path),
            'preflight': roi.artifact(output / 'workflow-preflight/core-contract-pre-run.json')}


def run(profile, spec, output, workers, max_cycles, workloads=None, cst_file=None, dump_db=False):
    if workers <= 0 or max_cycles <= 0:
        raise ValueError('workers and cycle safety limit must be positive')
    plan, roi, runner = build_plan(profile, output, workloads)
    output = Path(output).resolve()
    target = backend(spec, profile, output)
    memory = int(next(line.split()[1] for line in Path('/proc/meminfo').read_text().splitlines()
                      if line.startswith('MemAvailable:'))) * 1024
    capacity = min(workers, os.cpu_count() or 1, max(0, (memory - 16 * 2**30) // (2 * 2**30)))
    if capacity < 1:
        raise ValueError('insufficient memory for even one EMU with the reserve')
    os.environ['LP_EMU_SLOT_DIR'] = str(output / 'execution-slots')
    os.environ['LP_EMU_SLOTS'] = str(capacity)
    write(output / 'concurrency.json', {'requested': workers, 'effective': capacity, 'available_memory': memory})
    launch = {'backend': target,
              'argv': ['{emu}', '-i', '{image}', '--diff', '{nemu}', '--ram-size=512MB',
                       '-C', str(max_cycles), '--dramsim3-ini=' + str(DRAM_CONFIG),
                       '--dramsim3-outdir={case_dir}/dramsim3'],
              'checkpoint_args': ['-r', '{restorer}', '--overwrite-auto=1'],
              'environment': {'LP_QEMU_CONTROL': 'keep-timers'}}
    runtime = {'build': target['target_config'], 'max_cycles_safety_limit': max_cycles,
               'normal_stop': 'representative E marker', 'dump_db': dump_db}
    plan['artifacts'].append(target['target_config'])
    if cst_file:
        cst = roi.artifact(cst_file)
        plan['artifacts'].append(cst)
        launch['argv'] += ['--cst-file', cst['path']]
        runtime['constantin'] = cst
    if dump_db:
        launch['argv'].append('--dump-db')
    plan['artifacts'].append(roi.artifact(DRAM_CONFIG))
    write(output / 'runtime-config.json', runtime)
    target['target_config'] = roi.artifact(output / 'runtime-config.json')
    for case in plan['cases']:
        (Path(case['config']['path']).parent / 'dramsim3').mkdir()
    records = runner.run_suite(plan, launch, output / 'execution', workers=capacity) if plan['cases'] else []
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
            row.update(roi.validate_receipt(read(record['receipt']['path']), case, 2), valid=True,
                       receipt=record['receipt']['path'])
        except (ValueError, KeyError, OSError) as error:
            row.update(valid=False, error=str(error))
        measurements.append(row)
    summary = summarize(plan['requested_case_ids'], plan['blocked_cases'], measurements)
    summary['profile'] = profile['_manifest']
    summary['result_directory'] = str(output)
    write(output / 'summary.json', summary)
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--benchmark-type', choices=sorted(PROFILES), default='splash2-looppoint-multi')
    parser.add_argument('--profile', type=Path)
    parser.add_argument('--profile-sha256')
    parser.add_argument('--check', action='store_true')
    parser.add_argument('--require-source', type=Path)
    parser.add_argument('--prepare-only', action='store_true')
    parser.add_argument('--spec-dir', type=Path)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--workers', type=int, default=40)
    parser.add_argument('--max-cycles', type=int, default=2000000000)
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
        if args.check:
            ready, blocked = classify(profile, workloads)
            print(json.dumps({'status': 'READY_WITH_BLOCKED_CASES' if blocked else 'READY',
                              'representatives': len(ready) + len(blocked), 'ready': len(ready),
                              'blocked': blocked, 'unique_checkpoints': profile['expected_unique_checkpoints'],
                              'profile_id': profile['id'], 'checkpoint_home': profile['checkpoint_home'],
                              'checkpoint_json': profile['checkpoint_list']['path'],
                              'profile_registry': profile['registry']['path']}, indent=2))
            return 0
        if args.output is None:
            raise ValueError('--output is required')
        if args.prepare_only:
            plan, _, _ = build_plan(profile, args.output, workloads)
            print(json.dumps({'status': plan['status'], 'requested': len(plan['requested_case_ids']),
                              'ready': len(plan['cases']), 'blocked': plan['blocked_cases']}, indent=2))
            return 0
        if args.spec_dir is None:
            raise ValueError('--spec-dir is required')
        result = run(profile, args.spec_dir, args.output, args.workers, args.max_cycles, workloads,
                     cst_file=args.cst_file, dump_db=args.dump_db)
        summary_file = os.environ.get('GITHUB_STEP_SUMMARY')
        if summary_file:
            with Path(summary_file).open('a') as stream:
                stream.write(f"## LoopPoint: {result['status']}\n\nRequested: {result['requested']}; "
                             f"valid E receipts: {result['completed']}; blocked: {result['blocked']}.\n\n"
                             f"Results: `{args.output}`\n\nNo full-ROI accuracy or numeric-oracle claim.\n")
        return 0 if result['status'] == 'PASS' else 1
    except (ValueError, KeyError, OSError, subprocess.SubprocessError) as error:
        print('LOOPPOINT_CI_ERROR: ' + str(error), file=sys.stderr)
        return 2


if __name__ == '__main__':
    raise SystemExit(main())

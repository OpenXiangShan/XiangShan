#!/usr/bin/env python3
"""Repository-owned DUT-only admission, execution and v3 receipt validation.

The execution journal follows the frozen ROIperf runner protocol without changing
its NEMU admission or allowing DUT-only receipts to imply differential success.
"""
from concurrent.futures import ThreadPoolExecutor, as_completed
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import time

INSTRUCTION_SOURCE = 'DUT architectural commits; fused application PCs expanded from pinned instruction layout'


def artifact(path):
    path = Path(path).resolve()
    h = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b''):
            h.update(block)
    return {'path': str(path), 'sha256': h.hexdigest()}


def verify(item):
    if artifact(item['path'])['sha256'] != item['sha256']:
        raise ValueError('artifact changed: ' + item['path'])


def read(path):
    return json.loads(Path(path).read_text())


def write(path, value):
    with Path(path).open('x') as stream:
        json.dump(value, stream, indent=2, allow_nan=False)
        stream.write('\n')


def instruction_layout(profile, case, directory):
    """Disassemble the pinned static ELF; retain instruction words, not labels."""
    full = profile.get('mode') == 'full_roi'
    identity_path = (Path(case['identity']['path']) if full else
                     Path(case['exclusions']['path']).parent.parent / 'identity.json')
    identity = read(identity_path)
    binary = dict(case['binary']) if full else {
        'path': str(Path(identity['binary']).resolve()),
        'sha256': profile['sources'][case['workload']]['binary_sha256']}
    if identity.get('binary_sha256') != binary['sha256'] or identity.get('harts') != 2:
        raise ValueError('canonical ELF identity mismatch: ' + case['workload'])
    verify(binary)
    disassembler = shutil.which('riscv64-linux-gnu-objdump')
    if disassembler is None:
        raise ValueError('riscv64-linux-gnu-objdump is required for instruction layouts')
    tool = artifact(disassembler)
    begin, end = (int(case[key], 0) for key in ['app_begin', 'app_end'])
    if not 0 < begin < end:
        raise ValueError('invalid instruction layout range')
    command = [disassembler, '-d', '-z', '--start-address=' + hex(begin),
               '--stop-address=' + hex(end), binary['path']]
    result = subprocess.run(command, check=True, text=True, capture_output=True)
    rows = {}
    for line in result.stdout.splitlines():
        match = re.match(r'^\s*([0-9a-fA-F]+):\s+([0-9a-fA-F]+)(?:\s|$)', line)
        if not match:
            continue
        pc, word = int(match[1], 16), match[2].lower()
        size = len(word) // 2
        if (size not in (2, 4) or len(word) != size * 2 or pc % 2
                or not begin <= pc < pc + size <= end or pc in rows):
            raise ValueError('invalid or duplicate objdump instruction: ' + line)
        rows[pc] = (size, word)
    if not rows or any(int(case[label]['pc'], 0) not in rows for label in ['S', 'E']):
        raise ValueError('instruction layout missing application or S/E instructions')
    ordered = sorted(rows)
    if any(pc + rows[pc][0] > nxt for pc, nxt in zip(ordered, ordered[1:])):
        raise ValueError('overlapping objdump instructions')
    # Catch changes while objdump was reading rather than binding a stale hash.
    verify(binary)
    verify(tool)
    directory = Path(directory)
    directory.mkdir(parents=True, exist_ok=False)
    layout = directory / 'instruction-layout.tsv'
    with layout.open('x') as stream:
        for pc in ordered:
            size, word = rows[pc]
            stream.write(f'{hex(pc)}\t{size}\t0x{word}\n')
    binding = {'binary': binary, 'identity': artifact(identity_path),
               'instruction_layout': artifact(layout), 'disassembler': tool,
               'app_begin': hex(begin), 'app_end': hex(end), 'argv': command}
    write(directory / 'layout-binding.json', binding)
    return binding, artifact(directory / 'layout-binding.json')


def image_evidence(profile):
    """Require explicit, pinned dual-hart image evidence without a REF library."""
    verify(profile['registry'])
    registry = read(profile['registry']['path'])
    roots = {str(Path(r['checkpoint_home']).resolve()): r for r in registry['profiles']}
    full = profile.get('mode') == 'full_roi'
    images = set()
    for case in profile['cases']:
        image = case['image' if full else 'checkpoint']
        verify(image)
        proof = case['image_metadata' if full else 'generation']
        verify(proof)
        data = read(proof['path'])
        root = Path(image['path']).resolve().parent if full else Path(profile['checkpoint_home']).resolve()
        registered = roots.get(str(root), {})
        if (registered.get('num_harts') != 2 or data.get('harts') != 2
                or data.get('status') != 'PASS'):
            raise ValueError('image lacks explicit dual-hart evidence: ' + case['case_id'])
        key, hash_key = ('firmware', 'firmware_sha256') if full else ('checkpoint', 'checkpoint_sha256')
        if (data.get(hash_key) != image['sha256']
                or Path(data[key]).resolve() != Path(image['path']).resolve()):
            raise ValueError('dual-hart evidence image binding mismatch: ' + case['case_id'])
        if full and (registered.get('image_sha256') != image['sha256']
                     or registered.get('evidence') != proof['path']):
            raise ValueError('registered original image binding mismatch')
        images.add(str(Path(image['path']).resolve()))
    expected = profile['expected_unique_images' if full else 'expected_unique_checkpoints']
    if len(images) != expected:
        raise ValueError('dual-hart image population mismatch')
    return sorted(images)


def preflight(profile, output, emu=None, manifest=None):
    images = image_evidence(profile)
    report = {'schema_version': 1, 'status': 'PASS', 'checking_mode': 'no-diff',
              'differential_checking': False, 'differential_correctness_validated': False,
              'expected_cores': 2, 'resolved_images': images, 'case_count': len(images),
              'profile': profile['_manifest'], 'artifacts': {}}
    if manifest is not None:
        report.update(emu_cores=2)
        report['artifacts'] = {'emu_sha256': emu['sha256'], 'build_manifest': manifest}
    path = Path(output) / 'workflow-preflight' / ('core-contract-pre-run.json' if manifest else 'core-contract-intent.json')
    path.parent.mkdir(parents=True, exist_ok=True)
    write(path, report)
    return path


def validate_full_basic_evidence(proof, emu_sha256):
    if (proof.get('status') != 'verified' or proof.get('emu_sha256') != emu_sha256
            or proof.get('num_cores') != 2):
        raise ValueError('verified FULL_BASIC_DIFF build evidence is required')
    for key in ['generated_header', 'compile_log', 'build_log']:
        if not isinstance(proof.get(key), dict) or not {'path', 'sha256'} <= proof[key].keys():
            raise ValueError('missing full-basic build artifact: ' + key)
        verify(proof[key])
    support = proof.get('source_support', {})
    if set(support) != {'xiangshan_makefile', 'difftest_makefile', 'arg_parser', 'rob'}:
        raise ValueError('missing full-basic source support evidence')
    for item in support.values():
        verify(item)
    makefile = Path(support['xiangshan_makefile']['path']).read_text()
    if any(not re.search(r'^.*' + key + r'\s*\+=\s*--full-basicdiff\s*$', makefile, re.M)
           for key in ['DEBUG_ARGS', 'RELEASE_ARGS']):
        raise ValueError('full-basic support missing from debug/release elaboration paths')
    if '-DFULL_BASIC_DIFF' not in Path(support['difftest_makefile']['path']).read_text():
        raise ValueError('DiffTest Makefile lacks full-basic C++ support')
    header = Path(proof['generated_header']['path']).read_text()
    match = re.search(r'typedef\s+struct\s*\{([^{}]*)\}\s*DifftestInstrCommit\s*;', header, re.S)
    fields = {'pc': 'uint64_t', 'instr': 'uint32_t', 'isRVC': 'uint8_t', 'nFused': 'uint8_t'}
    if (not re.search(r'^\s*#define\s+NUM_CORES\s+2\s*$', header, re.M) or not match
            or any(not re.search(r'\b' + kind + r'\s+' + name + r'\s*;', match[1])
                   for name, kind in fields.items())):
        raise ValueError('generated dual-core commit header lacks PC/instruction/fusion fields')
    build_log = Path(proof['build_log']['path']).read_text()
    if not re.search(r'(?<!\S)--full-basicdiff(?!\S)', build_log):
        raise ValueError('elaboration log does not retain --full-basicdiff')
    sources = set()
    for line in Path(proof['compile_log']['path']).read_text().splitlines():
        if not line.strip():
            continue
        record = json.loads(line)
        argv = record.get('argv', [])
        if (not isinstance(argv, list) or not all(isinstance(a, str) for a in argv)
                or record.get('returncode') != 0):
            raise ValueError('invalid or failed recorded C++ compilation')
        if '-c' not in argv or not any(a.endswith('.cpp') for a in argv):
            continue
        if (not any(a in ('-DFULL_BASIC_DIFF', '-DFULL_BASIC_DIFF=1') for a in argv)
                or '-DNUM_CORES=2' not in argv
                or any(a.startswith('-DBASIC_DIFFTEST_ONLY') for a in argv)):
            raise ValueError('C++ compilation did not preserve FULL_BASIC_DIFF')
        sources.update(Path(a).name for a in argv if a.endswith('.cpp'))
    if not {'looppoint.cpp', 'difftest.cpp'} <= sources:
        raise ValueError('missing full-basic DiffTest/LoopPoint compilation evidence')
    return proof


def validate_build(spec):
    spec = Path(spec).resolve()
    manifest = read(spec / 'build-validation.json')
    if (manifest.get('schema_version') != 2 or manifest.get('num_cores') != 2
            or manifest.get('emulator') != 'gsim' or manifest.get('status') != 'static_validated'):
        raise ValueError('a validated two-core GSIM build is required')
    emu = artifact(spec / 'emu-gsim')
    if manifest.get('emu_sha256') != emu['sha256'] or not os.access(emu['path'], os.X_OK):
        raise ValueError('EMU hash/executable mismatch')
    pgo = manifest.get('pgo_validation', {})
    if (pgo.get('status') != 'passed' or pgo.get('method') != 'BOLT'
            or pgo.get('emu_sha256') != emu['sha256'] or pgo.get('active_harts') != [0, 1]):
        raise ValueError('missing per-hart BOLT build validation')
    return validate_full_basic_evidence(manifest.get('full_basic_diff', {}), emu['sha256'])


def stamp_build(spec, source):
    """Copy durable generated evidence and bind it to the already validated EMU."""
    spec, source = Path(spec).resolve(), Path(source).resolve()
    manifest_path = spec / 'build-validation.json'
    manifest = read(manifest_path)
    emu = artifact(spec / 'emu-gsim')
    if (manifest.get('emu_sha256') != emu['sha256'] or manifest.get('num_cores') != 2
            or manifest.get('emulator') != 'gsim' or manifest.get('status') != 'static_validated'):
        raise ValueError('full-basic stamp requires the validated dual-core GSIM artifact')
    directory = spec / 'nodiff-build-evidence'
    directory.mkdir(exist_ok=False)
    inputs = {'generated_header': source / 'build/generated-src/difftest-state.h',
              'compile_log': spec / 'gsim-compile.jsonl', 'build_log': spec / 'gsim-build.log'}
    proof = {'status': 'verified', 'num_cores': 2, 'emu_sha256': emu['sha256']}
    for key, path in inputs.items():
        destination = directory / path.name
        shutil.copyfile(path, destination)
        proof[key] = artifact(destination)
    support = {'xiangshan_makefile': source / 'Makefile',
               'difftest_makefile': source / 'difftest/Makefile',
               'arg_parser': source / 'src/main/scala/top/ArgParser.scala',
               'rob': source / 'src/main/scala/xiangshan/backend/rob/Rob.scala'}
    proof['source_support'] = {}
    for key, path in support.items():
        destination = directory / (key + path.suffix)
        shutil.copyfile(path, destination)
        proof['source_support'][key] = artifact(destination)
    validate_full_basic_evidence(proof, emu['sha256'])
    manifest['full_basic_diff'] = proof
    temporary = manifest_path.with_suffix('.nodiff.tmp')
    write(temporary, manifest)
    temporary.replace(manifest_path)
    return proof


def generate_build(generator, arguments):
    """Bridge one Make variable absent from the frozen native CLI allowlist.

    Native xiangshan.py forwards the environment to Make. Keep its BOLT build
    path and translate only FULL_BASIC_DIFF; generated evidence must prove the
    elaboration and C++ flags before this build can be admitted at runtime.
    """
    forwarded, retained = [], 0
    index = 0
    while index < len(arguments):
        word = arguments[index]
        if word == '--make-var' and index + 1 < len(arguments):
            value = arguments[index + 1]
            if value.split('=', 1)[0] == 'FULL_BASIC_DIFF':
                if value != 'FULL_BASIC_DIFF=1':
                    raise ValueError('no-diff builds require FULL_BASIC_DIFF=1')
                retained += 1
                index += 2
                continue
        elif word.startswith('--make-var=FULL_BASIC_DIFF='):
            if word != '--make-var=FULL_BASIC_DIFF=1':
                raise ValueError('no-diff builds require FULL_BASIC_DIFF=1')
            retained += 1
            index += 1
            continue
        forwarded.append(word)
        index += 1
    if retained != 1:
        raise ValueError('exactly one --make-var FULL_BASIC_DIFF=1 is required')
    return subprocess.run([sys.executable, str(generator), *forwarded],
                          env={**os.environ, 'FULL_BASIC_DIFF': '1'}).returncode


def validate_receipt(receipt, case, harts, roi, *, mode):
    if mode == 'diff':
        if receipt.get('differential_checking') is False:
            raise ValueError('DUT-only receipt cannot pass differential validation')
        return roi.validate_receipt(receipt, case, harts)
    if mode != 'no-diff':
        raise ValueError('unknown receipt checking mode')
    if (receipt.get('schema_version') != 3 or receipt.get('status') != 'REGION_END_REACHED'
            or receipt.get('differential_checking') is not False
            or receipt.get('final_group_difftest_passed') is not False
            or receipt.get('instruction_source') != INSTRUCTION_SOURCE
            or receipt.get('instruction_interval') != roi.INTERVAL):
        raise ValueError('invalid DUT-only v3 receipt or boundary provenance')

    def integer(value):
        if type(value) is not int or value < 0:
            raise ValueError('receipt counts and cycles must be nonnegative integers')
        return value

    for label, prefix in [('S', 'start'), ('E', 'end')]:
        observed = {'pc': receipt[prefix + '_pc'],
                    'count': str(integer(receipt[prefix + '_count'])), 'kind': 'pc'}
        if roi.marker(observed) != roi.marker(case[label]):
            raise ValueError(label + ' marker mismatch')
    cycles, start, end, warmup, origin = (integer(receipt[key]) for key in [
        'measured_cycles', 'measurement_start_cycle', 'end_cycle', 'warmup_cycles',
        'restore_first_application_cycle'])
    if cycles <= 0 or end - start != cycles or start - origin != warmup:
        raise ValueError('shared cycle subtraction mismatch')
    hs = receipt.get('measurement_harts', [])
    if (not isinstance(hs, list) or len(hs) != harts
            or any(not isinstance(h, dict) or type(h.get('hart')) is not int for h in hs)
            or {h['hart'] for h in hs} != set(range(harts))):
        raise ValueError('missing or duplicate hart snapshots')
    totals = {'all': 0, 'application_range': 0}
    for hart in hs:
        for kind, snapshot in [('all', 'all'), ('application_range', 'application')]:
            a = integer(hart[f'start_{snapshot}_snapshot'])
            b = integer(hart[f'end_{snapshot}_snapshot'])
            measured = integer(hart['measured_retired_' + kind])
            if b - a != measured:
                raise ValueError('hart snapshot subtraction mismatch')
            totals[kind] += measured
        if hart['measured_retired_application_range'] > hart['measured_retired_all']:
            raise ValueError('application instructions exceed all instructions')
    for kind, total in totals.items():
        if integer(receipt['measured_retired_instructions_' + kind]) != total:
            raise ValueError('hart/global instruction sum mismatch')
    return {'cycles': cycles, 'warmup_cycles': warmup, 'retired_instructions': totals,
            'differential_checking': False, 'differential_correctness_validated': False,
            'instruction_source': INSTRUCTION_SOURCE,
            'effective_work_diagnostics_status': 'PARTIAL_UNKNOWN_PRIVILEGE',
            'effective_work_filtering_complete': False}


def run_suite(plan, launch, out, roi, *, workers):
    """Run the frozen journal/progress protocol with explicit DUT-only admission."""
    from batch_resources import capacity_slot

    backend, cases = launch['backend'], plan['cases']
    if type(workers) is not int or workers <= 0 or not cases:
        raise ValueError('positive worker count and runnable cases required')
    if (plan.get('checking_mode') != 'no-diff' or backend.get('checking_mode') != 'no-diff'
            or backend.get('differential_checking') is not False or 'nemu' in backend
            or backend.get('kind') != 'emu' or backend.get('harts') != plan['harts']
            or backend.get('interval') != roi.INTERVAL
            or backend.get('frequency_hz') != plan['frequency_hz']):
        raise ValueError('DUT-only backend contract mismatch')
    verified = set()
    for item in [*plan['artifacts'], *(backend[k] for k in ['emu', 'restorer', 'target_config', 'preflight'])]:
        roi.check_artifact(item, verified)
    admission = read(backend['preflight']['path'])
    if (admission.get('status') != 'PASS' or admission.get('checking_mode') != 'no-diff'
            or admission.get('differential_checking') is not False
            or admission.get('expected_cores') != plan['harts']
            or admission.get('emu_cores') != plan['harts']
            or admission.get('artifacts', {}).get('emu_sha256') != backend['emu']['sha256']):
        raise ValueError('DUT-only core/image admission failed')
    argv, extra, environment = launch['argv'], launch['checkpoint_args'], launch.get('environment', {})
    if (not isinstance(argv, list) or not argv or not isinstance(extra, list)
            or not all(isinstance(s, str) for s in argv + extra)
            or not isinstance(environment, dict)
            or not all(isinstance(k, str) and isinstance(v, str) for k, v in environment.items())):
        raise ValueError('launch argv/environment must be structured strings')
    artifacts = {(a['path'], a['sha256']) for a in plan['artifacts']}
    commands = {}
    for case in cases:
        roi.check_artifact(case['config'], verified)
        image = artifact(case['image'])
        if ((image['path'], image['sha256']) not in artifacts
                or image['path'] not in admission['resolved_images']):
            raise ValueError('image not bound to plan and dual-hart admission')
        directory = Path(case['config']['path']).parent
        if any((directory / name).exists() for name in [
                'command.json', 'environment.json', 'stdout.log', 'stderr.log', 'region-end.json']):
            raise FileExistsError('case has prior execution evidence: ' + str(directory))
        substitutions = {k: backend[k]['path'] for k in ['emu', 'restorer', 'target_config']}
        substitutions.update(image=case['image'], config=case['config']['path'], case_dir=str(directory))
        command = [word.format_map(substitutions) for word in argv]
        if case['arm'] == 'checkpoint':
            command += [word.format_map(substitutions) for word in extra]
        required = [backend['emu']['path'], case['image']]
        if case['arm'] == 'checkpoint':
            required.append(backend['restorer']['path'])
        if (not all(item in command for item in required) or command.count('--no-diff') != 1
                or any(word == '--diff' or word.startswith('--diff=') for word in command)):
            raise ValueError('launch must bind EMU/image/restorer and --no-diff without --diff')
        commands[case['case_id']] = command
    out = Path(out).resolve()
    out.mkdir(parents=True, exist_ok=False)
    write(out / 'launch.json', launch)
    write(out / 'plan.json', plan)
    results = []

    def one(case):
        directory = Path(case['config']['path']).parent
        command = commands[case['case_id']]
        actual_environment = {**environment, 'LP_REGION_CONFIG': case['config']['path']}
        write(directory / 'command.json', command)
        write(directory / 'environment.json', actual_environment)
        child_error = None
        with capacity_slot(os.environ.get('LP_EMU_SLOT_DIR'), int(os.environ.get('LP_EMU_SLOTS', '1'))):
            started = time.time()
            with (directory / 'stdout.log').open('x') as stdout, (directory / 'stderr.log').open('x') as stderr:
                try:
                    child = subprocess.Popen(command, cwd=directory, env={**os.environ, **actual_environment},
                                             stdout=stdout, stderr=stderr, start_new_session=True)
                    (directory / 'target.pid').write_text(str(child.pid) + '\n')
                    returncode = child.wait()
                except OSError as error:
                    returncode, child_error = -1, str(error)
                    stderr.write(child_error + '\n')
        record = {'case_id': case['case_id'], 'backend': backend, 'returncode': returncode,
                  'host_wall_seconds': time.time() - started, 'host_wall_time_is_target_time': False,
                  'launch_error': child_error}
        for key, filename in [('command', 'command.json'), ('environment', 'environment.json'),
                              ('stdout', 'stdout.log'), ('stderr', 'stderr.log')]:
            record[key] = artifact(directory / filename)
        if Path(case['expected_receipt']).is_file():
            record['receipt'] = artifact(case['expected_receipt'])
        else:
            record['measurement_error'] = 'target did not emit the planned v3 receipt'
        write(directory / 'execution.json', record)
        return record

    with (out / 'runs.jsonl').open('x') as journal:
        with ThreadPoolExecutor(max_workers=workers) as pool:
            futures = {pool.submit(one, case): case['case_id'] for case in cases}
            for future in as_completed(futures):
                try:
                    record = future.result()
                except Exception as error:
                    record = {'case_id': futures[future], 'returncode': -1, 'launch_error': repr(error)}
                results.append(record)
                journal.write(json.dumps(record, allow_nan=False) + '\n')
                journal.flush()
                print(json.dumps({'case_id': record['case_id'], 'returncode': record['returncode']}), flush=True)
    write(out / 'runs.json', sorted(results, key=lambda r: r['case_id']))
    return results


if __name__ == '__main__':
    import argparse
    parser = argparse.ArgumentParser(description=__doc__)
    actions = parser.add_mutually_exclusive_group(required=True)
    actions.add_argument('--stamp-build', action='store_true')
    actions.add_argument('--generate-build', action='store_true')
    parser.add_argument('--spec-dir', type=Path)
    parser.add_argument('--source', type=Path)
    parser.add_argument('--build-generator', type=Path)
    parser.add_argument('build_args', nargs=argparse.REMAINDER)
    args = parser.parse_args()
    try:
        if args.generate_build:
            if args.build_generator is None:
                parser.error('--generate-build requires --build-generator')
            arguments = args.build_args[1:] if args.build_args[:1] == ['--'] else args.build_args
            raise SystemExit(generate_build(args.build_generator, arguments))
        if args.spec_dir is None or args.source is None or args.build_args:
            parser.error('--stamp-build requires --spec-dir and --source')
        stamp_build(args.spec_dir, args.source)
    except (OSError, ValueError, KeyError) as error:
        parser.exit(2, 'FULL_BASIC_DIFF_EVIDENCE_ERROR: ' + str(error) + '\n')
    print('FULL_BASIC_DIFF_EVIDENCE_VERIFIED')

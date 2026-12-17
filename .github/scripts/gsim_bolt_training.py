#!/usr/bin/env python3
"""Native Make BOLT hook: isolated per-hart processes, real profiles, no linking."""
import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import hashlib
import json
import os
from pathlib import Path
import re
import signal
import shutil
import struct
import subprocess
import sys
import threading
import time
from gsim_ci_runtime import blocks, positive, topology, group_placement_evidence, block_combinations


def sha(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as f:
        for b in iter(lambda: f.read(2**20), b''):
            h.update(b)
    return h.hexdigest()


def save(path, data):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    pending = path.with_suffix('.pending')
    pending.write_text(json.dumps(data, indent=2) + '\n')
    pending.replace(path)


def fresh_training_output(output):
    output = Path(os.path.abspath(output))
    if output.is_symlink():
        raise ValueError(f'Refusing to clear symlinked BOLT output directory: {output}')
    if output.exists():
        shutil.rmtree(output)
    output.mkdir(parents=True)
    return output


def boot(hart):
    if hart not in (0, 1):
        raise ValueError('Only validated one/two-hart training is supported')
    return struct.pack('<11I', 0x74446073, 0x0010029b, 0x02a29313, 0x30033073,
                       0x01f29293, 0xf1402373, 0x00000393 | (hart << 20),
                       0x00731463, 0x00028067, 0x10500073, 0xffdff06f)


def tool(value):
    path = shutil.which(value)
    if not path:
        raise ValueError('Missing BOLT tool: ' + value)
    invoked = Path(path).absolute()
    # BOLT locates its runtime relative to argv[0]; perf2bolt also uses that name.
    installed = invoked.resolve().parent / invoked.name
    return str(installed if installed.is_file() else invoked)


def conversion_environment(output):
    temporary = Path(output) / 'tmp'
    temporary.mkdir(parents=True, exist_ok=True)
    env = os.environ.copy()
    env['TMPDIR'] = str(temporary.resolve())
    return env


def validate_training(out, err, hart, cores, returncode):
    text = out.read_text(errors='replace')
    error = err.read_text(errors='replace')
    if returncode or re.search(r'Assertion.*failed|BAD TRAP|\bABORT\b|Segmentation fault', text + error, re.I):
        raise ValueError('BOLT training EMU failed; inspect ' + str(out))
    counts = {int(h): int(n.replace(',', '')) for h, n in
              re.findall(r'Core-(\d+) instrCnt\s*=\s*([\d,]+)', text)}
    if counts.get(hart, 0) < 1000:
        raise ValueError('Active hart did not execute training instructions')
    if cores == 2 and ((1 - hart) not in counts or counts[1 - hart] > 64):
        raise ValueError('Parked-hart contract failed')
    if 'EXCEEDING CYCLE/INSTR LIMIT' not in text and 'HIT GOOD TRAP' not in text:
        raise ValueError('Training has no successful terminal marker')
    return counts


def training_cpu_groups(model_threads, jobs, allowed=None, info=None, reserved_groups=None):
    """Use admitted per-process groups exactly; never merge them into one interval."""
    model_threads = positive(model_threads)
    if jobs < 1:
        raise ValueError('Training jobs must be positive')
    allowed = set(os.sched_getaffinity(0) if allowed is None else allowed)
    info = topology(allowed) if info is None else info
    if reserved_groups is not None:
        if not isinstance(reserved_groups, list) or not 1 <= len(reserved_groups) <= jobs:
            raise ValueError('Invalid reserved training group count')
        if any(not isinstance(group, list) or any(type(c) is not int for c in group)
               for group in reserved_groups):
            raise ValueError('Invalid reserved training CPU groups')
        cpus = [c for group in reserved_groups for c in group]
        if any(len(group) != model_threads for group in reserved_groups) or not set(cpus) <= allowed:
            raise ValueError('Reserved training groups do not match inherited affinity/worker width')
        group_placement_evidence(cpus, info, model_threads, len(reserved_groups))
        return reserved_groups
    candidates = blocks(allowed, info, model_threads)
    for count in range(jobs, 0, -1):
        selected = next(block_combinations(candidates, info, count), None)
        if selected:
            return selected
    raise ValueError('No contiguous physical-core block for threaded BOLT training')


class InstrumentedModel:
    """Create one read-only instrumented ELF; workers use separate working directories."""
    def __init__(self, output, emu, bolt, runtime_instrumentation_lib):
        self.output, self.emu, self.bolt = output, emu, bolt
        self.runtime_instrumentation_lib = runtime_instrumentation_lib
        self.lock = threading.Lock()
        self.path = None
        self.error = None

    def get(self):
        with self.lock:
            if self.error:
                raise ValueError(self.error)
            if self.path is None:
                path = self.output / 'emu.instrumented'
                # Relative raw profile paths are resolved in each worker's private cwd.
                cmd = [self.bolt, str(self.emu), '-instrument',
                       '--instrumentation-file=instrumented.fdata',
                       '--instrumentation-file-append-pid',
                       '--runtime-instrumentation-lib=' + self.runtime_instrumentation_lib,
                       '-o', str(path)]
                q = subprocess.run(cmd, capture_output=True, text=True,
                                   env=conversion_environment(self.output))
                (self.output / 'instrument.log').write_text(q.stdout + q.stderr)
                if q.returncode:
                    self.error = 'BOLT instrumentation failed'
                    raise ValueError(self.error)
                self.path = path
            return self.path


def run_training_command(a, command, cwd, out, err):
    if a._abort_event.is_set():
        raise ValueError('Training cancelled because a peer failed')
    process = subprocess.Popen(command, cwd=cwd, stdout=out, stderr=err,
                               start_new_session=True)
    with a._process_lock:
        a._processes.add(process)
    started = time.monotonic()
    try:
        while True:
            try:
                return process.wait(timeout=0.2)
            except subprocess.TimeoutExpired:
                if a._abort_event.is_set():
                    raise ValueError('Training cancelled because a peer failed')
                if time.monotonic() - started >= a.training_timeout:
                    raise ValueError(f'Training timeout after {a.training_timeout} seconds')
    finally:
        if process.poll() is None:
            try:
                os.killpg(process.pid, signal.SIGTERM)
                process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                os.killpg(process.pid, signal.SIGKILL)
                process.wait()
            except ProcessLookupError:
                pass
        with a._process_lock:
            a._processes.discard(process)


def guarded_train_hart(a, hart, *args):
    try:
        return train_hart(a, hart, *args)
    except Exception as error:
        save(Path(args[1]) / f'hart{hart}' / 'failure.json',
             {'status': 'failed', 'error': str(error), 'time': time.time()})
        a._abort_event.set()
        raise


def train_hart(a, hart, cpu, output, emu, tools, binding, instrumented):
    phase = output / f'hart{hart}'
    phase.mkdir(exist_ok=False)
    out, err = phase / 'stdout.log', phase / 'stderr.log'
    dram = phase / 'dramsim3'
    dram.mkdir()
    args = ['-i', binding['workload'], f'--max-cycles={a.max_cycles}',
            '--no-diff', '--ram-size', a.ram_size, '-b', '0', '-e', '0', '--dramsim3-outdir', str(dram)]
    if a.cores == 2:
        flash = phase / 'boot.bin'
        flash.write_bytes(boot(hart))
        args += ['--flash', str(flash)]
    if a.cst_file:
        args += ['--cst-file', binding['cst_file']]
    data, fdata = phase / 'perf.data', phase / 'perf.fdata'
    prefix = [tools['taskset'], '-c', str(cpu)]
    started, method, sampling_error, sampled = time.time(), 'sampling', '', False
    perf = shutil.which('perf')
    if perf:
        cmd = prefix + [perf, 'record', '-j', 'any,u', '-o', str(data), '--', str(emu), *args]
        with out.open('w') as o, err.open('w') as e:
            code = run_training_command(a, cmd, phase, o, e)
        try:
            counts = validate_training(out, err, hart, a.cores, code)
            if not data.exists() or not data.stat().st_size:
                raise ValueError('Empty perf sampling data')
            q = subprocess.run(prefix + [tools['perf2bolt'], '-p=' + str(data),
                                        '-o=' + str(fdata), str(emu)],
                               cwd=phase, capture_output=True, text=True,
                               env=conversion_environment(phase))
            (phase / 'perf2bolt.log').write_text(q.stdout + q.stderr)
            sampled = q.returncode == 0 and fdata.is_file() and fdata.stat().st_size > 0
            if not sampled:
                sampling_error = 'perf2bolt did not produce valid data'
        except ValueError as ex:
            sampling_error = str(ex)
    if not sampled:
        method = 'instrumentation'
        for f in [out, err]:
            if f.exists():
                f.rename(f.with_name('sampling-' + f.name))
        model = instrumented.get()
        before = set(phase.glob('instrumented.fdata*'))
        with out.open('w') as o, err.open('w') as e:
            code = run_training_command(a, prefix + [str(model), *args], phase, o, e)
        counts = validate_training(out, err, hart, a.cores, code)
        generated = [f for f in set(phase.glob('instrumented.fdata*')) - before
                     if f.is_file() and f.stat().st_size]
        if len(generated) != 1:
            raise ValueError('Expected one fresh private BOLT profile per active hart')
        shutil.copy2(generated[0], fdata)
    if sha(emu) != binding['emu_sha256']:
        raise ValueError('EMU changed during training')
    info = {'active_hart': hart, 'parked_hart': 1 - hart if a.cores == 2 else None,
            'instructions': counts, 'method': method, 'sampling_error': sampling_error,
            'host_cpu': cpu, 'started': started, 'finished': time.time(),
            'profile': str(fdata), 'profile_sha256': sha(fdata),
            'stdout': str(out), 'stdout_sha256': sha(out),
            'stderr': str(err), 'stderr_sha256': sha(err)}
    save(phase / 'receipt.json', info)
    return info


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--preflight', action='store_true')
    p.add_argument('--xiangshan-dir', type=Path, required=True)
    p.add_argument('--output-dir', type=Path, required=True)
    p.add_argument('--bolt-bin', default='llvm-bolt')
    p.add_argument('--perf2bolt', default='perf2bolt')
    p.add_argument('--merge-fdata', default='merge-fdata')
    p.add_argument('--workload', type=Path)
    p.add_argument('--cst-file', type=Path)
    p.add_argument('--cores', type=int, choices=[1, 2], required=True)
    p.add_argument('--max-cycles', type=int, default=100000)
    p.add_argument('--training-jobs', type=int, choices=[1, 2], default=2)
    p.add_argument('--model-threads', type=int, default=1)
    p.add_argument('--training-timeout', type=float, default=float('inf'),
                   help='Training wall-clock limit in seconds; default: no limit.')
    p.add_argument('--ram-size', default='256MB')
    p.add_argument('--runtime-instrumentation-lib', default='llvm-19/lib/libbolt_rt_instr.a')
    a = p.parse_args()
    if a.training_timeout <= 0:
        p.error("training-timeout must be positive")
    if a.preflight:
        return run(a)
    try:
        a.output_dir = fresh_training_output(a.output_dir)
    except Exception as ex:
        print('BOLT output preparation failed: ' + str(ex), file=sys.stderr)
        return 1
    return run(a)


def run(a):
    a._abort_event = threading.Event()
    a._process_lock = threading.Lock()
    a._processes = set()
    root, output = a.xiangshan_dir.resolve(), a.output_dir.resolve()
    output.mkdir(parents=True, exist_ok=True)
    status = None
    try:
        tools = {k: tool(getattr(a, k)) for k in ['bolt_bin', 'perf2bolt', 'merge_fdata']}
        for v in tools.values():
            q = subprocess.run([v, '--version'], capture_output=True, text=True, check=True, timeout=15)
            if not re.search(r'(?:LLVM|version).*19\.', q.stdout + q.stderr, re.I):
                raise ValueError('BOLT pipeline currently requires matching LLVM 19 tools: ' + v)
        tools['taskset'] = tool('taskset')
        reserved = os.environ.get('GSIM_CI_CPU_GROUPS')
        groups = training_cpu_groups(a.model_threads, min(a.training_jobs, a.cores),
                                     reserved_groups=json.loads(reserved) if reserved else None)
        cpus = [','.join(map(str, group)) for group in groups]
        mk = (root / 'difftest/pgo.mk').read_text()
        if '$(PGO_BOLT_TRAIN_COMMAND)' not in mk or 'PGO_BOLT_STRICT' not in mk:
            raise ValueError('Checkout lacks native BOLT training/strict hooks')
        save(output / 'tool-preflight.json', {
            'status': 'PASS', 'tools': {k: {'path': v, 'sha256': sha(v)} for k, v in tools.items()},
            'cores': a.cores, 'requested_training_jobs': a.training_jobs,
            'training_jobs': len(cpus), 'host_cpus': cpus, 'model_threads': a.model_threads,
            'fallback_reason': 'insufficient_distinct_allowed_cores' if len(cpus) < min(a.training_jobs, a.cores) else None})
        if a.preflight:
            return 0
        if not a.workload or not a.workload.is_file() or a.max_cycles <= 0:
            raise ValueError('Valid workload and positive max-cycles required')
        model = root / 'build/gsim-compile'
        emu, profile = model / 'emu.pre-bolt', model / 'pgo'
        profile.mkdir(exist_ok=True)
        binding = {'emu': str(emu), 'emu_sha256': sha(emu),
                   'workload': str(a.workload.resolve()), 'workload_sha256': sha(a.workload)}
        if a.cst_file:
            binding.update(cst_file=str(a.cst_file.resolve()),
                           cst_file_sha256=sha(a.cst_file), cst_sha256=sha(a.cst_file))
        status = {'status': 'running', 'binding': binding, 'cores': a.cores,
                  'max_cycles_per_hart': a.max_cycles, 'phases': [], 'started': time.time(),
                  'requested_training_jobs': a.training_jobs, 'training_jobs': len(cpus),
                  'host_cpus': cpus, 'parallelism_scope': 'independent EMU processes; one active guest hart each'}
        save(output / 'training.json', status)
        instrumented = InstrumentedModel(output, emu, tools['bolt_bin'], a.runtime_instrumentation_lib)
        with ThreadPoolExecutor(max_workers=len(cpus)) as pool:
            futures = [pool.submit(guarded_train_hart, a, h, cpus[h % len(cpus)], output,
                                   emu, tools, binding, instrumented) for h in range(a.cores)]
            for future in as_completed(futures):
                info = future.result()
                status['phases'].append(info)
                status['phases'].sort(key=lambda x: x['active_hart'])
                save(output / 'training.json', status)
                print(f"BOLT training hart {info['active_hart']} PASS ({info['method']})", flush=True)
        merged = profile / 'perf.fdata'
        with merged.open('w') as f:
            q = subprocess.run([tools['merge_fdata'], *[x['profile'] for x in status['phases']]],
                               stdout=f, stderr=subprocess.PIPE, text=True)
        if q.returncode or not merged.stat().st_size:
            raise ValueError('Cannot merge BOLT profiles: ' + q.stderr)
        if not any(x.strip() and not x.startswith('no_lbr') for x in merged.read_text().splitlines()):
            raise ValueError('BOLT profile has no records')
        status.update(status='passed', finished=time.time(), profile=str(merged), profile_sha256=sha(merged))
        save(output / 'training.json', status)
        return 0
    except Exception as ex:
        if status is not None:
            status.update(status='failed', finished=time.time(), error=str(ex))
            save(output / 'training.json', status)
        save(output / 'failure.json', {'status': 'failed', 'error': str(ex), 'time': time.time()})
        print('BOLT training/preflight failed: ' + str(ex), file=sys.stderr)
        return 1


if __name__ == '__main__':
    raise SystemExit(main())

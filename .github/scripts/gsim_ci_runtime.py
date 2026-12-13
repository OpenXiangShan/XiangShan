#!/usr/bin/env python3
"""GSIM host-thread contract and contiguous physical-core admission (not guest harts)."""
import argparse
import contextlib
import fcntl
import hashlib
import json
import os
from pathlib import Path
import signal
import socket
import subprocess
import sys
import time


def positive(value):
    n = int(value)
    if str(n) != str(value) or not 1 <= n <= 128:
        raise ValueError('GSIM threads must be an integer in [1, 128]')
    return n


def topology(cpus, root=Path('/sys/devices/system/cpu')):
    result = {}
    for c in cpus:
        base = root / f'cpu{c}'
        package = (base / 'topology/physical_package_id').read_text().strip()
        core = (base / 'topology/core_id').read_text().strip()
        nodes = sorted(p.name for p in base.glob('node[0-9]*'))
        caches = []
        for cache in (base / 'cache').glob('index*'):
            if (cache / 'level').read_text().strip() == '3':
                caches.append((cache / 'shared_cpu_list').read_text().strip())
        result[c] = {'physical': (package, core), 'numa': tuple(nodes), 'l3': tuple(caches)}
    return result


def blocks(allowed, info, width, occupied=(), busy=None):
    """Consecutive Linux CPU IDs, unique physical cores, one NUMA; prefer one L3."""
    occupied = set(occupied)
    busy = busy or {}
    candidates = []
    for start in sorted(allowed):
        cpus = list(range(start, start + width))
        if not set(cpus).issubset(allowed):
            continue
        physical = {info[c]['physical'] for c in cpus}
        if len(physical) != width or physical & occupied:
            continue
        if len({info[c]['numa'] for c in cpus}) != 1:
            continue
        if any(busy.get(c, 0) > 20 for c in cpus):
            continue
        candidates.append(cpus)
    return sorted(candidates, key=lambda cs: (len({info[c]['l3'] for c in cs}),
                                             sum(busy.get(c, 0) for c in cs), cs[0]))


def validate(spec, threads):
    threads = positive(threads)
    spec = Path(spec).resolve()
    m = json.loads((spec / 'build-validation.json').read_text())
    if (m.get('status') != 'static_validated' or m.get('emulator') != 'gsim'
            or m.get('emu_threads') != threads):
        raise ValueError('validated EMU host-thread count does not match request')
    emu = spec / 'emu-gsim'
    if hashlib.sha256(emu.read_bytes()).hexdigest() != m['emu_sha256']:
        raise ValueError('EMU hash changed')
    contract = json.loads((spec / 'gsim-thread-contract.json').read_text())
    if contract.get('threads') != threads or contract.get('emu_sha256') != m['emu_sha256']:
        raise ValueError('missing or stale GSIM generated/runtime thread contract')
    return m


def host_core_limit():
    count = len({tuple(x['physical']) for x in topology(os.sched_getaffinity(0)).values()})
    try:
        quota, period = Path('/sys/fs/cgroup/cpu.max').read_text().split()
        if quota != 'max':
            count = min(count, int(quota) // int(period))
    except (OSError, ValueError):
        pass
    return count


def available_memory():
    import psutil
    memory = psutil.virtual_memory().available
    try:
        limit = Path('/sys/fs/cgroup/memory.max').read_text().strip()
        used = int(Path('/sys/fs/cgroup/memory.current').read_text())
        if limit != 'max':
            memory = min(memory, max(0, int(limit) - used))
    except (OSError, ValueError):
        pass
    return memory


def occupied_physical(info, psutil, ignored_pids=()):
    occupied = set()
    for proc in psutil.process_iter():
        try:
            if proc.pid == os.getpid() or proc.pid in ignored_pids or not proc.cmdline():
                continue  # Kernel housekeeping affinity is not a user reservation.
            # An MT process pins workers separately; the leader's mask alone misses them.
            for thread in proc.threads():
                try:
                    affinity = os.sched_getaffinity(thread.id)
                except ProcessLookupError:
                    continue
                if len(affinity) < len(info):
                    occupied.update(info[c]['physical'] for c in affinity if c in info)
        except (psutil.Error, ProcessLookupError):
            pass
    return occupied


@contextlib.contextmanager
def lease(width, within=False, wait=600):
    import psutil
    allowed = set(os.sched_getaffinity(0))
    all_info = topology(range(os.cpu_count() or 1))
    if within and (len(allowed) != width or not blocks(allowed, all_info, width)):
        raise ValueError('scheduler must bind exactly N consecutive physical CPUs in one NUMA domain')
    lockdir = Path('/tmp') / f'gsim-ci-core-locks-{os.getuid()}'
    lockdir.mkdir(mode=0o700, exist_ok=True)
    deadline = time.monotonic() + wait
    while True:
        if available_memory() < 2 * 2**30 + 16 * 2**30 or host_core_limit() < width:
            candidates = []
        else:
            busy = dict(enumerate(psutil.cpu_percent(interval=0.25, percpu=True)))
            # Exclude only our own parents, never other tasks sharing the same window.
            parents = {p.pid for p in psutil.Process().parents()}
            occupied = occupied_physical(all_info, psutil, parents)
            candidates = blocks(allowed, all_info, width, occupied, busy)
        for cpus in candidates:
            held = []
            try:
                for cpu in cpus:
                    package, core = all_info[cpu]['physical']
                    fd = (lockdir / f'{package}-{core}.lock').open('a')
                    try:
                        fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    except BaseException:
                        fd.close()
                        raise
                    held.append(fd)
            except BlockingIOError:
                for fd in held:
                    fd.close()
                continue
            try:
                yield cpus, all_info
            finally:
                for fd in held:
                    fd.close()
            return
        if time.monotonic() >= deadline:
            raise ValueError('no free contiguous physical-core block; refusing oversubscription')
        time.sleep(1)


def run(args):
    threads = positive(args.threads)
    if args.spec_dir:
        validate(args.spec_dir, threads)
    command = args.command[1:] if args.command[:1] == ['--'] else args.command
    if not command:
        raise ValueError('missing child command')
    with lease(threads * args.blocks, args.within_affinity, args.wait_seconds) as (cpus, info):
        env = dict(os.environ, GSIM_THREADS=str(threads))
        if threads > 1:
            env.update(GSIM_MT_EXECUTOR='dense', GSIM_MT_CPU_AFFINITY='auto')
        receipt = {'threads': threads, 'blocks': args.blocks, 'cpus': cpus,
                   'numa': info[cpus[0]]['numa'], 'l3': sorted({info[c]['l3'] for c in cpus}),
                   'host': socket.gethostname(), 'started': time.time(), 'argv': command}
        path = Path(args.receipt) if args.receipt else Path(args.receipt_dir) / f'{socket.gethostname()}-{os.getpid()}.json'
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps(receipt, indent=2) + '\n')
        child = subprocess.Popen(['taskset', '-c', ','.join(map(str, cpus)), *command],
                                 env=env, start_new_session=True)
        def stop(signum, frame):
            try:
                os.killpg(child.pid, signum)
            except ProcessLookupError:
                pass
        for sig in (signal.SIGTERM, signal.SIGINT):
            signal.signal(sig, stop)
        try:
            rc = child.wait()
        finally:
            if child.poll() is None:
                stop(signal.SIGTERM, None)
                try:
                    child.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    os.killpg(child.pid, signal.SIGKILL)
                    child.wait()
        receipt.update(returncode=rc, finished=time.time())
        path.write_text(json.dumps(receipt, indent=2) + '\n')
        return rc if rc >= 0 else 128 - rc


def main():
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest='action', required=True)
    v = sub.add_parser('validate'); v.add_argument('--spec-dir', required=True); v.add_argument('--threads', required=True)
    r = sub.add_parser('run'); r.add_argument('--threads', required=True); r.add_argument('--blocks', type=int, default=1)
    r.add_argument('--spec-dir'); r.add_argument('--within-affinity', action='store_true')
    group = r.add_mutually_exclusive_group(required=True); group.add_argument('--receipt'); group.add_argument('--receipt-dir')
    r.add_argument('--wait-seconds', type=int, default=600); r.add_argument('command', nargs=argparse.REMAINDER)
    a = p.parse_args()
    try:
        if a.action == 'validate':
            print(json.dumps(validate(a.spec_dir, a.threads))); return 0
        if a.blocks < 1 or a.wait_seconds < 0:
            raise ValueError('invalid allocation parameters')
        return run(a)
    except (ValueError, OSError, KeyError) as error:
        print('GSIM CI admission failed: ' + str(error), file=sys.stderr); return 1


if __name__ == '__main__':
    raise SystemExit(main())

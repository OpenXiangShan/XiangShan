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


class AdmissionUnavailable(ValueError):
    """No core lease was granted; callers may safely try another host."""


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


def placement_evidence(cpus, info, width):
    """Verify Linux CPU adjacency AND physical/socket/NUMA identity."""
    cpus = list(cpus)
    if width < 1 or len(cpus) != width or cpus != list(range(cpus[0], cpus[0] + width)):
        raise ValueError('expected exactly N consecutive CPU IDs, not scattered CPUs')
    if any(c not in info for c in cpus):
        raise ValueError('CPU topology missing for requested block')
    physical = {info[c]['physical'] for c in cpus}
    if len(physical) != width:
        raise ValueError('SMT siblings cannot substitute for distinct physical cores')
    if len({info[c]['physical'][0] for c in cpus}) != 1:
        raise ValueError('core block crosses CPU sockets')
    if len({info[c]['numa'] for c in cpus}) != 1 or not info[cpus[0]]['numa']:
        raise ValueError('core block must be within one known NUMA domain')
    return {'contiguous_cpu_ids': True, 'cpu_range': f'{cpus[0]}-{cpus[-1]}',
            'socket': info[cpus[0]]['physical'][0], 'physical_core_count': len(physical),
            'physical_cores': [list(info[c]['physical']) for c in cpus],
            'numa': info[cpus[0]]['numa'],
            'l3_domains': sorted({info[c]['l3'] for c in cpus}),
            'os_exclusive_reservation': False}


def blocks(allowed, info, width, occupied=(), busy=None):
    """Consecutive physical cores in one socket/NUMA; minimize L3 domains.

    A 32-worker EMU may need four eight-core L3 domains. Never replace a
    missing contiguous block with scattered cores or SMT siblings.
    """
    occupied = set(occupied)
    busy = busy or {}
    busy_physical = {info[c]['physical'] for c, usage in busy.items()
                     if usage > 20 and c in info}
    candidates = []
    if width < 1:
        return candidates
    allowed = set(allowed)
    for start in sorted(allowed):
        cpus = list(range(start, start + width))
        if not set(cpus).issubset(allowed):
            continue
        try:
            placement_evidence(cpus, info, width)
        except ValueError:
            continue
        physical = {info[c]['physical'] for c in cpus}
        if physical & (occupied | busy_physical):
            continue
        candidates.append(cpus)
    return sorted(candidates, key=lambda cs: (len({info[c]['l3'] for c in cs}),
                                             sum(busy.get(c, 0) for c in cs), cs[0]))


def block_combinations(candidates, info, count):
    """Choose independent blocks, without requiring adjacency between processes."""
    physical = [{info[c]['physical'] for c in group} for group in candidates]

    def choose(start, selected, used):
        if len(selected) == count:
            yield selected
            return
        for i in range(start, len(candidates) - (count - len(selected)) + 1):
            if not used.intersection(physical[i]):
                yield from choose(i + 1, selected + [candidates[i]], used | physical[i])

    if count > 0:
        yield from choose(0, [], set())


def group_placement_evidence(cpus, info, width, count):
    if count < 1 or len(cpus) != width * count:
        raise ValueError('CPU group count/width mismatch')
    groups = [cpus[i * width:(i + 1) * width] for i in range(count)]
    proofs = [placement_evidence(group, info, width) for group in groups]
    if len({info[c]['physical'] for c in cpus}) != width * count:
        raise ValueError('independent groups must not share physical cores or SMT siblings')
    if count == 1:
        return proofs[0]  # Preserve the existing single-EMU receipt schema.
    return {'group_count': count, 'workers_per_group': width,
            'physical_core_count': width * count, 'groups': proofs,
            'os_exclusive_reservation': False}


def worker_affinity(pid, cpus, proc_root=Path('/proc')):
    """Verify actual worker masks, rather than only the parent's taskset."""
    expected = set(cpus)
    workers = []
    for thread in sorted((Path(proc_root) / str(pid) / 'task').glob('*')):
        text = (thread / 'status').read_text()
        masks = [line.split(':', 1)[1].strip() for line in text.splitlines()
                 if line.startswith('Cpus_allowed_list:')]
        if len(masks) != 1 or not masks[0].isdigit():
            raise ValueError('GSIM worker has not pinned itself to one CPU yet')
        workers.append({'tid': int(thread.name), 'cpu': int(masks[0])})
    actual = [w['cpu'] for w in workers]
    if len(workers) != len(cpus) or set(actual) != expected or len(set(actual)) != len(actual):
        raise ValueError('actual GSIM workers do not cover the leased core block exactly once')
    return {'status': 'PASS', 'workers': workers}


def wait_worker_affinity(child, cpus, timeout=60):
    deadline = time.monotonic() + timeout
    last = 'GSIM worker startup pending'
    while child.poll() is None and time.monotonic() < deadline:
        try:
            return worker_affinity(child.pid, cpus)
        except (ValueError, OSError) as exc:
            last = str(exc)
        time.sleep(0.05)
    if child.poll() is not None:
        raise ValueError('EMU exited before worker affinity verification')
    raise ValueError('GSIM worker affinity verification failed: ' + last)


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
def lease(width, within=False, wait=600, count=1):
    import psutil
    allowed = set(os.sched_getaffinity(0))
    all_info = topology(range(os.cpu_count() or 1))
    if width < 1 or count < 1:
        raise ValueError('core group count and width must be positive')
    structural = blocks(allowed, all_info, width)
    if within and (len(allowed) != width * count or
                   next(block_combinations(structural, all_info, count), None) is None):
        raise ValueError('scheduler must bind disjoint N-core blocks; each contiguous in one socket/NUMA')
    lockdir = Path('/tmp') / f'gsim-ci-core-locks-{os.getuid()}'
    lockdir.mkdir(mode=0o700, exist_ok=True)
    deadline = time.monotonic() + wait
    next_diagnostic = 0
    while True:
        memory, core_limit = available_memory(), host_core_limit()
        # Exclude only our own parents, never other tasks sharing the same window.
        parents = {p.pid for p in psutil.Process().parents()}
        occupied = occupied_physical(all_info, psutil, parents)
        busy = dict(enumerate(psutil.cpu_percent(interval=0.25, percpu=True)))
        unoccupied = blocks(allowed, all_info, width, occupied)
        idle = blocks(allowed, all_info, width, occupied, busy)
        candidates = idle if memory >= 18 * 2**30 and core_limit >= width * count else []
        diagnostic = {
            'host': socket.gethostname(), 'requested_physical_cores': width * count,
            'requested_groups': count, 'workers_per_group': width,
            'allowed_logical_cpus': len(allowed), 'host_core_limit': core_limit,
            'available_memory_gib': round(memory / 2**30, 2), 'required_memory_gib': 18,
            'topology_candidates': len(structural),
            'occupied_physical_cores': len(occupied),
            'unoccupied_candidates': len(unoccupied), 'idle_candidates': len(idle),
            'eligible_candidates': len(candidates), 'lock_conflicts': 0,
        }
        for groups in block_combinations(candidates, all_info, count):
            cpus = [c for group in groups for c in group]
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
                diagnostic['lock_conflicts'] += 1
                for fd in held:
                    fd.close()
                continue
            try:
                yield cpus, all_info
            finally:
                for fd in held:
                    fd.close()
            return
        now = time.monotonic()
        if now >= next_diagnostic:
            print('GSIM CI waiting for cores: ' + json.dumps(diagnostic, sort_keys=True),
                  file=sys.stderr, flush=True)
            next_diagnostic = now + 30
        if now >= deadline:
            raise AdmissionUnavailable('no free disjoint contiguous physical-core groups; refusing oversubscription; '
                             + json.dumps(diagnostic, sort_keys=True))
        time.sleep(1)


def run(args):
    threads = positive(args.threads)
    if args.spec_dir:
        validate(args.spec_dir, threads)
    command = args.command[1:] if args.command[:1] == ['--'] else args.command
    if not command:
        raise ValueError('missing child command')
    if args.blocks < 1:
        raise ValueError('core-block count must be positive')
    with lease(threads, args.within_affinity, args.wait_seconds, count=args.blocks) as (cpus, info):
        groups = [cpus[i * threads:(i + 1) * threads] for i in range(args.blocks)]
        env = dict(os.environ, GSIM_THREADS=str(threads), GSIM_CI_CPU_GROUPS=json.dumps(groups))
        if threads > 1:
            env.update(GSIM_MT_EXECUTOR='dense', GSIM_MT_CPU_AFFINITY='auto')
        receipt = {'threads': threads, 'blocks': args.blocks, 'cpus': cpus, 'cpu_groups': groups,
                   'numa': sorted({n for c in cpus for n in info[c]['numa']}),
                   'l3': sorted({info[c]['l3'] for c in cpus}),
                   'host': socket.gethostname(), 'started': time.time(), 'argv': command}
        receipt['placement'] = group_placement_evidence(cpus, info, threads, args.blocks)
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
            if args.spec_dir and args.blocks == 1:
                try:
                    receipt['worker_affinity'] = wait_worker_affinity(child, cpus)
                    path.write_text(json.dumps(receipt, indent=2) + '\n')
                except ValueError as exc:
                    receipt['worker_affinity'] = {'status': 'FAIL', 'error': str(exc)}
                    path.write_text(json.dumps(receipt, indent=2) + '\n')
                    raise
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
    r = sub.add_parser('run'); r.add_argument('--threads', required=True, help='Compiled worker count; e.g. 32 leases 32 consecutive physical cores'); r.add_argument('--blocks', type=int, default=1, help='Independent disjoint groups; only each group must be contiguous')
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

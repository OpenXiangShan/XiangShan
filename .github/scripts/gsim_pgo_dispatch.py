#!/usr/bin/env python3
"""PGO-only SSH candidate dispatch; admitted training retains its node-local lease."""
import argparse
import contextlib
from argparse import Namespace
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import select
import shlex
import signal
import socket
import subprocess
import sys
import threading
import time
import uuid
import gsim_ci_runtime as runtime


def parse_nodes(value):
    nodes = [node.strip() for node in value.split(',')]
    if not nodes or any(not re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9.-]*', n) for n in nodes):
        raise ValueError('candidate nodes must be comma-separated hostnames, without users or SSH options')
    if len(nodes) > 32:
        raise ValueError('at most 32 candidate nodes are supported')
    return list(dict.fromkeys(nodes))


def digest(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as f:
        for block in iter(lambda: f.read(2**20), b''):
            h.update(block)
    return h.hexdigest()


def save(path, data):
    path = Path(path)
    pending = path.with_suffix('.pending')
    pending.write_text(json.dumps(data, indent=2) + '\n')
    pending.replace(path)


def cpu_flags():
    # Conservative superset check also covers executables built with -march=native.
    sets = [set(line.split(':', 1)[1].split()) for line in Path('/proc/cpuinfo').read_text().splitlines()
            if line.startswith(('flags\t', 'Features\t'))]
    return sorted(set.intersection(*sets)) if sets else []


def check_request(request):
    if not Path(request['cwd']).is_dir():
        raise ValueError('shared working directory is unavailable')
    for path, expected in request['files'].items():
        if not Path(path).is_file() or digest(path) != expected:
            raise ValueError('shared file identity mismatch: ' + path)
    if platform.machine() != request['architecture'] or not set(request['cpu_flags']) <= set(cpu_flags()):
        raise ValueError('candidate CPU architecture/features do not cover the build host CPU ISA')


def make_request(command, threads, count):
    if (len(command) < 2 or not Path(command[0]).is_absolute()
            or Path(command[1]).name != 'gsim_bolt_training.py' or '--preflight' in command):
        raise ValueError('candidate dispatch is restricted to the real absolute-path BOLT training hook')
    def argument(flag):
        return command[command.index(flag) + 1]
    source = Path(argument('--xiangshan-dir')).resolve()
    binary = source / 'build/gsim-compile/emu.pre-bolt'
    files = [Path(__file__).resolve(), Path(runtime.__file__).resolve(), Path(command[1]).resolve(),
             binary, Path(argument('--workload')).resolve()]
    if '--cst-file' in command:
        files.append(Path(argument('--cst-file')).resolve())
    if int(argument('--model-threads')) != threads:
        raise ValueError('dispatcher and compiled training model worker widths differ')
    return {'threads': threads, 'blocks': count, 'command': command, 'cwd': str(Path.cwd()),
            'binary': str(binary), 'files': {str(p): digest(p) for p in files},
            'architecture': platform.machine(), 'cpu_flags': cpu_flags(),
            'environment': {k: os.environ[k] for k in ('PATH', 'LD_LIBRARY_PATH') if k in os.environ}}


def ssh_command(node, command):
    if parse_nodes(node) != [node]:
        raise ValueError('one explicit candidate hostname required')
    return ['ssh', '-T', '-o', 'BatchMode=yes', '-o', 'ConnectTimeout=5',
            '-o', 'ServerAliveInterval=15', '-o', 'ServerAliveCountMax=2', node, shlex.join(command)]


def remote_attempt(request_path, directory):
    """Return unavailable ONLY when no training process was launched."""
    request = json.loads(Path(request_path).read_text())
    directory = Path(directory)
    terminal = directory / 'attempt.json'
    result = {'status': 'checking', 'host': socket.gethostname(), 'started': time.time()}
    save(terminal, result)
    placement = directory / 'placement.json'
    try:
        check_request(request)
        env = dict(os.environ, **request['environment'])
        # Never inherit an unrelated allocation from the SSH login environment.
        env.pop('GSIM_CI_CPU_GROUPS', None)
        os.environ.update(env)
        os.environ.pop('GSIM_CI_CPU_GROUPS', None)
        os.chdir(request['cwd'])
        # Check shared executable's dynamic dependencies without launching it.
        linked = subprocess.run(['ldd', request['binary']], capture_output=True, text=True, timeout=20)
        (directory / 'ldd.log').write_text(linked.stdout + linked.stderr)
        if 'not found' in linked.stdout + linked.stderr or (linked.returncode and
                'not a dynamic executable' not in linked.stdout + linked.stderr):
            raise ValueError('candidate cannot resolve the shared training executable dependencies')
        # Validate remote LLVM tools and topology; this preflight launches no EMU.
        probe = request['command'][:]
        probe[probe.index('--output-dir') + 1] = str(directory / 'preflight')
        probe.append('--preflight')
        with (directory / 'preflight.log').open('w') as log:
            checked = subprocess.run(probe, stdout=log, stderr=subprocess.STDOUT, timeout=90)
        if checked.returncode:
            raise ValueError('candidate BOLT/tool preflight failed; inspect preflight.log')
        info = runtime.topology(os.sched_getaffinity(0))
        candidates = runtime.blocks(set(info), info, request['threads'])
        if (runtime.host_core_limit() < request['threads'] * request['blocks'] or
                next(runtime.block_combinations(candidates, info, request['blocks']), None) is None):
            raise ValueError('candidate topology/quota cannot fit the requested independent core groups')
        args = Namespace(threads=str(request['threads']), blocks=request['blocks'], spec_dir=None,
                         command=request['command'], within_affinity=False, wait_seconds=0,
                         receipt=str(placement), receipt_dir=None)
        rc = runtime.run(args)
        result.update(status='completed', returncode=rc)
    except runtime.AdmissionUnavailable as exc:
        result.update(status='unavailable', error=str(exc))
    except Exception as exc:
        result.update(status='failed' if placement.exists() else 'incompatible', error=str(exc))
    result['finished'] = time.time()
    save(terminal, result)
    return result


def ssh_attempt(node, request_path, directory):
    directory = Path(directory)
    directory.mkdir()
    # Connectivity probing never runs a training command, so failure is safe to skip.
    try:
        probe_code = ('import sys, os, psutil; from pathlib import Path; '
                      'assert sys.version_info >= (3, 9); '
                      'assert all(Path(p).is_file() and os.access(p, os.R_OK) for p in sys.argv[1:3]); '
                      'assert Path(sys.argv[3]).is_dir() and os.access(sys.argv[3], os.W_OK)')
        probe = subprocess.run(ssh_command(node, [sys.executable, '-c', probe_code,
            str(request_path), str(Path(__file__).resolve()), str(directory)]),
            capture_output=True, text=True, timeout=15)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {'status': 'unreachable', 'error': str(exc)}
    (directory / 'connect.log').write_text(probe.stdout + probe.stderr)
    if probe.returncode:
        return {'status': 'unreachable' if probe.returncode == 255 else 'incompatible',
                'error': 'SSH/Python/shared-path preflight failed; inspect connect.log'}
    command = [sys.executable, str(Path(__file__).resolve()), '--remote', str(request_path),
               '--attempt-dir', str(directory)]
    with (directory / 'ssh.log').open('w') as log:
        child = subprocess.Popen(ssh_command(node, command), stdin=subprocess.PIPE, stdout=log,
                                 stderr=subprocess.STDOUT, start_new_session=True)
        previous = {}
        def cancel(signum, frame):
            # EOF tells the remote wrapper to terminate its training process group.
            child.stdin.close()
            raise SystemExit(128 + signum)
        for sig in (signal.SIGTERM, signal.SIGINT):
            previous[sig] = signal.signal(sig, cancel)
        try:
            while True:
                try:
                    rc = child.wait(timeout=30)
                    break
                except subprocess.TimeoutExpired:
                    state = 'admitted' if (directory / 'placement.json').exists() else 'checking'
                    print(f'PGO candidate {node}: {state}; logs in {directory}', flush=True)
        finally:
            child.stdin.close()
            try:
                child.wait(timeout=30)
            except subprocess.TimeoutExpired:
                os.killpg(child.pid, signal.SIGTERM)
                child.wait(timeout=10)
            for sig, handler in previous.items():
                signal.signal(sig, handler)
    terminal = directory / 'attempt.json'
    if not terminal.exists():
        return {'status': 'uncertain', 'error': f'SSH exited {rc} without a terminal receipt; no fallback allowed'}
    result = json.loads(terminal.read_text())
    if result['status'] not in ('unavailable', 'incompatible', 'failed', 'completed'):
        return {'status': 'uncertain', 'error': 'SSH lost before remote attempt reached a terminal state'}
    if rc and result['status'] == 'completed' and result.get('returncode') == 0:
        return {'status': 'uncertain', 'error': 'SSH failure conflicts with completed receipt'}
    return result


def schedule(nodes, request, directory, wait_seconds=7200, retry_seconds=30):
    directory = Path(directory)
    deadline = time.monotonic() + wait_seconds
    record = {'status': 'scanning', 'candidates': nodes, 'started': time.time(),
              'wait_seconds': wait_seconds, 'attempts': []}
    excluded = set()
    try:
        while True:
            for node in nodes:
                if node in excluded:
                    continue
                path = directory / f'attempt-{len(record["attempts"]):04d}-{node}'
                print(f'PGO trying {node}; attempt directory: {path}', flush=True)
                record.update(current_node=node, current_attempt=str(path))
                save(directory / 'dispatch.json', record)
                result = ssh_attempt(node, request, path)
                record['attempts'].append({'node': node, 'directory': str(path), **result})
                print(f'PGO candidate {node}: {result["status"]}; {result.get("error", "")}', flush=True)
                save(directory / 'dispatch.json', record)
                if result['status'] == 'completed':
                    record.update(status='completed' if result['returncode'] == 0 else 'failed',
                                  selected_node=node, returncode=result['returncode'])
                    return result['returncode']
                if result['status'] in ('failed', 'uncertain'):
                    record.update(status='failed', selected_node=node, error=result.get('error'))
                    return 1
                if result['status'] == 'incompatible':
                    excluded.add(node)
                elif result['status'] not in ('unavailable', 'unreachable'):
                    record.update(status='failed', error='unrecognized remote attempt result')
                    return 1
            remaining = deadline - time.monotonic()
            if len(excluded) == len(nodes) or remaining <= 0:
                record.update(status='failed', error='no compatible candidate admitted the PGO training')
                return 1
            print(f'PGO candidates unavailable; retry in {min(retry_seconds, remaining):.1f}s', flush=True)
            time.sleep(min(retry_seconds, remaining))
    except BaseException:
        record['status'] = 'interrupted'
        raise
    finally:
        record['finished'] = time.time()
        save(directory / 'dispatch.json', record)


@contextlib.contextmanager
def watch_connection(fd):
    """Use raw fd reads and join the watcher; buffered daemon reads break Python shutdown."""
    done = threading.Event()
    def disconnected():
        while not done.is_set():
            readable, _, _ = select.select([fd], [], [], 0.1)
            if readable and not os.read(fd, 1):
                if not done.is_set():
                    os.kill(os.getpid(), signal.SIGTERM)
                return
    thread = threading.Thread(target=disconnected, daemon=True)
    thread.start()
    try:
        yield thread
    finally:
        done.set()
        thread.join(timeout=2)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--remote', type=Path); p.add_argument('--attempt-dir', type=Path)
    p.add_argument('--nodes'); p.add_argument('--threads'); p.add_argument('--blocks', type=int, default=1)
    p.add_argument('--wait-seconds', type=int, default=7200)
    p.add_argument('--retry-seconds', type=int, default=30)
    p.add_argument('--receipt-dir', type=Path)
    p.add_argument('command', nargs=argparse.REMAINDER)
    a = p.parse_args()
    if a.remote:
        if not a.attempt_dir or not a.attempt_dir.is_dir():
            p.error('remote attempt requires an existing shared attempt directory')
        # Parent keeps SSH stdin open. Disconnect/cancel sends EOF and stops training.
        with watch_connection(sys.stdin.fileno()):
            result = remote_attempt(a.remote, a.attempt_dir)
        return result.get('returncode', 0 if result['status'] in ('unavailable', 'incompatible') else 1)
    if not a.nodes or not a.receipt_dir or a.blocks not in (1, 2) or a.wait_seconds < 0 or a.retry_seconds < 1:
        p.error('explicit nodes, receipt directory and valid wait/group parameters required')
    nodes = parse_nodes(a.nodes)
    threads = runtime.positive(a.threads)
    command = a.command[1:] if a.command[:1] == ['--'] else a.command
    request = make_request(command, threads, a.blocks)
    root = a.receipt_dir.resolve() / ('dispatch-' + uuid.uuid4().hex)
    root.mkdir(parents=True)
    save(root / 'request.json', request)
    print('PGO candidate dispatch receipts: ' + str(root), flush=True)
    return schedule(nodes, root / 'request.json', root, a.wait_seconds, a.retry_seconds)


if __name__ == '__main__':
    raise SystemExit(main())

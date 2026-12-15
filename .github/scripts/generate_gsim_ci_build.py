#!/usr/bin/env python3
"""Run the shared native generator, adapt only its per-hart MT training hook, keep its validators."""
import argparse
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
from gsim_ci_runtime import positive


def adapt(text, tools, threads, blocks, spec, nodes='', wait_seconds=7200):
    tools, spec = Path(tools), Path(spec)
    if wait_seconds < 0:
        raise ValueError('PGO admission wait must be nonnegative')
    helper = tools / 'gsim_bolt_training.py'
    wrapper = tools / 'gsim_ci_runtime.py'
    if nodes:
        from gsim_pgo_dispatch import parse_nodes
        nodes = ','.join(parse_nodes(nodes))
        wrapper = tools / 'gsim_pgo_dispatch.py'
    # Preserve quoting of the native hook rather than inserting shell text into its quotes.
    prefix = [sys.executable, str(wrapper), *([] if nodes else ['run']), '--threads', str(threads), '--blocks', str(blocks),
              '--wait-seconds', str(wait_seconds),
              *(['--nodes', nodes] if nodes else []),
              '--receipt-dir', str(spec / 'pgo-placement'), '--', sys.executable, str(helper)]
    changed = 0
    output = []
    for line in text.splitlines():
        hook = line.startswith('export PGO_BOLT_TRAIN_COMMAND=')
        if '/bolt_pgo.py' not in line:
            output.append(line)
            continue
        command_text = shlex.split(line.partition('=')[2])[0] if hook else line
        command = shlex.split(command_text)
        if len(command) < 2 or not command[1].endswith('/bolt_pgo.py') or '--merge-fdata' not in command:
            raise ValueError('unrecognized native BOLT helper invocation')
        # Tool/structural preflight starts no EMU: do not reserve training cores.
        # Keep the admission wrapper on the real Make training hook only.
        invocation = [sys.executable, str(helper)] if '--preflight' in command else prefix
        command = invocation + command[2:] + ['--model-threads', str(threads),
                   '--runtime-instrumentation-lib', 'libbolt_rt_instr.a', '--training-timeout', '1800']
        rendered = shlex.join(command)
        output.append('export PGO_BOLT_TRAIN_COMMAND=' + shlex.quote(rendered) if hook else rendered)
        changed += 1
    if changed != 2:
        raise ValueError('unrecognized native BOLT generator; expected two training helper invocations')
    return '\n'.join(output) + '\n'


def main():
    if os.environ.get('GSIM_CI_GENERATOR'):
        sys.argv[1:1] = ['--generator', os.environ['GSIM_CI_GENERATOR'],
                         '--threads', os.environ['GSIM_THREADS'],
                         '--spec-dir', os.environ['SPEC_DIR'], '--']
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--generator', required=True); p.add_argument('--threads', required=True)
    p.add_argument('--spec-dir', type=Path, required=True); p.add_argument('arguments', nargs=argparse.REMAINDER)
    a = p.parse_args(); threads = positive(a.threads)
    argv = a.arguments[1:] if a.arguments[:1] == ['--'] else a.arguments
    if '--run' in argv:
        raise ValueError('CI adapter owns execution; remove --run')
    result = subprocess.run([sys.executable, a.generator, *argv], text=True, capture_output=True)
    print(result.stdout, end=''); print(result.stderr, end='', file=sys.stderr)
    if result.returncode:
        return result.returncode
    match = re.search(r'^Generated shell script: (.+)$', result.stdout, re.M)
    if not match:
        raise ValueError('native generator did not identify its saved script')
    script = Path(match[1]); config = json.loads(script.with_name('config.json').read_text())
    if config['emu_threads'] != threads or Path(config['spec_dir']).resolve() != a.spec_dir.resolve():
        raise ValueError('generated configuration mismatch')
    blocks = min(config['num_cores'], config.get('pgo_training_jobs', 2))
    target = script.with_name('build-ci-mt.sh')
    text = adapt(script.read_text(), Path(__file__).parent.resolve(), threads, blocks, a.spec_dir.resolve(),
                 nodes=os.environ.get('GSIM_PGO_NODES', ''),
                 wait_seconds=int(os.environ.get('GSIM_PGO_WAIT_SECONDS', '7200')))
    target.write_text(text); target.chmod(0o755)
    print('GSIM CI adapted build: ' + str(target), flush=True)
    env = dict(os.environ, GSIM_MT_MODE='on' if threads > 1 else 'off', GSIM_THREADS=str(threads))
    return subprocess.run(['bash', str(target)], env=env).returncode


if __name__ == '__main__':
    raise SystemExit(main())

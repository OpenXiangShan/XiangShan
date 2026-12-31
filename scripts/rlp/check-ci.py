#!/usr/bin/env python3
"""Exercise upstream perf-build arguments without compiling a full emulator."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

root = Path(__file__).resolve().parents[2]
shared = ['--dramsim3', '/nfs/home/share/ci-workloads/DRAMsim3', '--with-dramsim3']
with tempfile.TemporaryDirectory() as tmp:
    home = Path(tmp)
    (home / 'scripts/rlp').mkdir(parents=True)
    (home / 'build').mkdir()
    # Stop at the make boundary. A build claiming success must still fail the
    # linked-binary check if there is no valid backend in the output.
    stub = home / 'make'
    stub.write_text('#!/bin/sh\nprintf "%s\\n" "$@" > "$NOOP_HOME/args"\n')
    stub.chmod(0o755)
    env = dict(os.environ, NOOP_HOME=tmp, GITHUB_ACTIONS='true', PATH=tmp + ':' + os.environ['PATH'])
    env.pop('XS_RLP_QOS', None)
    for mode in ('0', '1'):
        (home / 'scripts/rlp/experiment.mode').write_text(mode + '\n')
        (home / 'build/emu').write_bytes(b'not an emulator')
        for config, options, expect in [
            ('DefaultConfig', ['--llc', 'ZhuJiang', '--with-yuquan'], True),
            ('DefaultConfig', shared, True), ('DefaultConfig', [], True),
            ('DefaultConfig', shared + ['--respect-memory-args'], False),
            ('DefaultConfig', ['--dramsim3', '/custom', '--with-dramsim3'], False),
            ('BackendV2Config', shared, False),
        ]:
            cmd = [sys.executable, str(root / 'scripts/xiangshan.py'), '--build', '--config', config,
                   '--emulator', 'grhsim', '--threads', '1', '--trace-fst', *options]
            result = subprocess.run(cmd, cwd=root, env=env, capture_output=True, text=True)
            args = (home / 'args').read_text().splitlines()
            if expect:
                assert result.returncode and 'refusing to stage EMU' in result.stderr, result
                assert {'WITH_YUQUAN=1', 'LLC=ZhuJiang', 'XS_RLP_QOS=' + mode,
                        'XS_RLP_EXPECT=' + mode}.issubset(args), args
                assert 'WITH_DRAMSIM3=1' not in args, args
            else:
                assert not result.returncode and 'WITH_DRAMSIM3=1' in args, result
                assert 'WITH_YUQUAN=1' not in args, args
        print('PASS upstream and branch CI arguments, custom backend and invalid EMU; mode=' + mode)

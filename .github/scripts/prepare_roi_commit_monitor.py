#!/usr/bin/env python3
"""Apply the pinned ROI commit observer to the private CI DiffTest checkout."""
import argparse
import base64
import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile

RUNTIME_FILES = (
    'src/test/csrc/common/looppoint.cpp',
    'src/test/csrc/common/looppoint.h',
    'src/test/csrc/difftest/checkers/instructions.cpp',
    'src/test/csrc/difftest/checkers/traps.cpp',
)


def digest(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def git(repo, *args):
    return subprocess.run(['git', '-C', str(repo), *args], text=True,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE)


def prepare(source, output, patch):
    source, output, patch = Path(source).resolve(), Path(output).resolve(), Path(patch).resolve()
    child = source / 'difftest'
    if not patch.is_file():
        raise ValueError(f'ROI monitor patch is missing: {patch}')
    head = git(child, 'rev-parse', 'HEAD')
    if head.returncode:
        raise ValueError('DiffTest submodule is not initialized')
    try:
        raw_patch = base64.b64decode(patch.read_bytes().strip(), validate=True)
    except Exception as exc:
        raise ValueError(f'ROI patch asset is not valid base64: {exc}') from exc
    with tempfile.TemporaryDirectory(prefix='roi-monitor-') as temp_dir:
        patch_arg = Path(temp_dir) / 'monitor.patch'
        patch_arg.write_bytes(raw_patch)
        forward = git(child, 'apply', '--check', str(patch_arg))
        if forward.returncode == 0:
            # Never replace unrelated edits to the touched runtime files.
            dirty = git(child, 'diff', 'HEAD', '--', *RUNTIME_FILES)
            if dirty.returncode or dirty.stdout:
                raise ValueError('ROI observer runtime files already have unrelated edits')
            result = git(child, 'apply', str(patch_arg))
            if result.returncode:
                raise ValueError(result.stderr)
            state = 'APPLIED'
        elif git(child, 'apply', '--reverse', '--check', str(patch_arg)).returncode == 0:
            state = 'ALREADY_APPLIED'
        else:
            raise ValueError('Pinned ROI patch does not match this DiffTest revision:\n' + forward.stderr)
    record = {
        'schema_version': 1, 'status': state,
        'source': str(source), 'difftest_base_commit': head.stdout.strip(),
        'patch_sha256': hashlib.sha256(raw_patch).hexdigest(),
        'files': {name: digest(child / name) for name in RUNTIME_FILES},
        'measurement_interval': '(complete S retirement group, complete E retirement group]',
        'cycle_scope': 'unique global cycles with outside-range commits across both harts',
        'architectural_events': 'ROI-bounded exceptions/interrupts by named cause, hart, event PC, instruction and fault CSRs',
        'semantics': 'commit occupancy, not causal cost; hidden fused PCs are not invented',
        'build_configuration_changed': False,
    }
    output.mkdir(parents=True, exist_ok=True)
    (output / 'prepare.json').write_text(json.dumps(record, indent=2) + '\n')
    return record


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--source', type=Path, required=True)
    parser.add_argument('--output-dir', type=Path, required=True)
    parser.add_argument('--patch', type=Path, default=Path(__file__).with_name('roi-commit-monitor.patch.b64'))
    args = parser.parse_args()
    try:
        print(json.dumps(prepare(args.source, args.output_dir, args.patch)))
        return 0
    except (ValueError, OSError) as exc:
        print('ROI commit monitor preparation failed: ' + str(exc), file=sys.stderr)
        return 1


if __name__ == '__main__':
    raise SystemExit(main())

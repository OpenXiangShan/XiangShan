#!/usr/bin/env python3
"""Prepare runner-compatible, six-decimal views of verified dual-hart SPEC images."""
from __future__ import annotations

import argparse
from decimal import Decimal, ROUND_HALF_UP
import hashlib
import json
import os
from pathlib import Path
import struct
import subprocess
import sys


DATA_ROOT = Path('/nfs/home/zhengzhongqiang/WorkL3Prefetch/xs-env_v3_zj/spec-results')
RECOVERED = 'spec06-gcc16-2harts-recovered-0.3c'
PARK = 'spec06-gcc16-2harts-park-hart1-0.3c'
RECOVERY_ROOT = DATA_ROOT / 'ckpt-spec06-dual-recovered-20261027'
PARK_ROOT = DATA_ROOT / 'ckpt-2harts-park-hart1'
PAD_OFFSET = 0x88970
NORMAL_PAD = bytes.fromhex('83328102033301030331010113000000')
PARK_PAD = bytes.fromhex('73104030737004306f000000') + NORMAL_PAD[12:]


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def round_weight(value: str) -> str:
    original = Decimal(str(value))
    if not original.is_finite() or not 0 < original <= 1:
        raise ValueError(f'invalid checkpoint weight: {value}')
    rounded = original.quantize(Decimal('0.000001'), rounding=ROUND_HALF_UP)
    if rounded <= 0:
        raise ValueError(f'checkpoint weight rounds to zero: {value}')
    return format(rounded, '.6f')


def checked_name(value: str) -> str:
    if not isinstance(value, str) or not value or Path(value).name != value or value in ('.', '..'):
        raise ValueError(f'invalid checkpoint path component: {value!r}')
    return value


def find_image(home: Path, benchmark: str, point: str, weight: str) -> Path:
    folder = home / benchmark / point
    matches = []
    for image in folder.glob(f'_{point}_*.zstd'):
        text = image.name[len(point) + 2:-5].removesuffix('_memory_')
        try:
            same_weight = Decimal(text) == Decimal(str(weight))
        except ArithmeticError:
            same_weight = False
        if same_weight and image.is_file() and os.access(image, os.R_OK):
            matches.append(image)
    if len(matches) != 1:
        raise ValueError(f'expected one readable checkpoint image in {folder}, found {len(matches)}')
    return matches[0].resolve()


def verify_header(image: Path, case: dict, parked: bool) -> dict:
    first, second = case['hart0_state_offset'], case['hart1_state_offset']
    if not isinstance(first, int) or not isinstance(second, int):
        raise ValueError('invalid hart state offsets in recovery evidence')
    if first < 0 or second - first != 0x100000 or second + 24 > 16 << 20:
        raise ValueError('recovery evidence has invalid two-hart layout')
    size = max(second + 24, PAD_OFFSET + 16)
    # Read only the bounded header prefix, never the full 8GB decompressed image.
    with subprocess.Popen(['zstd', '-q', '-d', '-c', str(image)], stdout=subprocess.PIPE,
                          stderr=subprocess.DEVNULL) as process:
        try:
            header = process.stdout.read(size)
        finally:
            process.stdout.close()
            if process.poll() is None:
                process.terminate()
            process.wait()
    if len(header) != size:
        raise ValueError(f'truncated checkpoint header: {image}')
    for offset in (first, second):
        if struct.unpack_from('<Q', header, offset)[0] != 0xBEEF:
            raise ValueError(f'checkpoint does not contain the expected two hart states: {image}')
    pc, mode = struct.unpack_from('<QQ', header, second + 8)
    expected = (0x80088970, 3) if parked else (case['hart1_original_pc'], case['hart1_original_mode'])
    if (pc, mode) != expected:
        raise ValueError(f'hart1 park/restore state mismatch: {image}: {(pc, mode)} != {expected}')
    if header[PAD_OFFSET:PAD_OFFSET + 16] != (PARK_PAD if parked else NORMAL_PAD):
        raise ValueError(f'checkpoint park/restore entry mismatch: {image}')
    return {'num_harts': 2, 'hart1_pc': pc, 'hart1_mode': mode,
            'header_bytes_checked': size, 'header_sha256': hashlib.sha256(header).hexdigest()}


def write_json(path: Path, data: dict) -> None:
    pending = path.with_suffix('.pending')
    pending.write_text(json.dumps(data, indent=2) + '\n')
    pending.replace(path)


def prepare(source: Path, source_json: Path, evidence: Path, output: Path, *,
            parked: bool, expected_cases: int = 143) -> dict:
    source, source_json, evidence, output = [p.expanduser().resolve()
                                            for p in (source, source_json, evidence, output)]
    if source == output or source in output.parents or output in source.parents:
        raise ValueError('output view must be separate from original checkpoints')
    metadata = json.loads(evidence.read_text())
    if metadata.get('status') != 'verified_recovery' or metadata.get('num_harts') != 2:
        raise ValueError('verified two-hart recovery evidence is required')
    cases = {(case['benchmark'], str(case['point'])): case for case in metadata['cases']}
    if len(cases) != expected_cases or metadata.get('case_count') != expected_cases:
        raise ValueError('recovery manifest case count does not match the profile')
    data = json.loads(source_json.read_text())
    rows = []
    for benchmark, entry in data.items():
        checked_name(benchmark)
        if not isinstance(entry, dict) or not isinstance(entry.get('points'), dict):
            raise ValueError(f'invalid checkpoint JSON entry: {benchmark}')
        for point, weight in entry['points'].items():
            checked_name(point)
            case = cases.get((benchmark, point))
            if not case or case.get('status') != 'verified':
                raise ValueError(f'checkpoint lacks recovery evidence: {benchmark}/{point}')
            image = find_image(source, benchmark, point, weight)
            if not parked and image != Path(case['recovered_image']).resolve():
                raise ValueError(f'checkpoint differs from recovered manifest: {image}')
            rounded = round_weight(weight)
            header = verify_header(image, case, parked)
            rows.append({'benchmark': benchmark, 'point': point, 'source': str(image),
                         'original_weight': str(weight), 'weight': rounded,
                         'weight_delta': str(Decimal(rounded) - Decimal(str(weight))),
                         **header})
    if len(rows) != expected_cases or set(cases) != {(r['benchmark'], r['point']) for r in rows}:
        raise ValueError('checkpoint JSON and recovery evidence do not cover the same cases')
    output.mkdir(parents=True, exist_ok=True)
    for row in rows:
        folder = output / 'checkpoint' / row['benchmark'] / row['point']
        folder.mkdir(parents=True, exist_ok=True)
        link = folder / f"_{row['point']}_{row['weight']}_memory_.zstd"
        if link.is_symlink():
            if link.resolve() != Path(row['source']):
                raise ValueError(f'view contains a conflicting checkpoint link: {link}')
        elif link.exists():
            raise ValueError(f'refusing to overwrite a non-link checkpoint: {link}')
        else:
            link.symlink_to(row['source'])
        data[row['benchmark']]['points'][row['point']] = row['weight']
    write_json(output / 'checkpoints_cov0.3.json', data)
    audit = {
        'profile': PARK if parked else RECOVERED, 'case_count': len(rows), 'num_harts': 2,
        'active_harts': [0] if parked else [0, 1], 'source_home': str(source),
        'source_json': str(source_json), 'source_json_sha256': sha256(source_json),
        'recovery_manifest': str(evidence), 'recovery_manifest_sha256': sha256(evidence),
        'checkpoint_home': str(output / 'checkpoint'),
        'checkpoint_json': str(output / 'checkpoints_cov0.3.json'),
        'checkpoint_json_sha256': sha256(output / 'checkpoints_cov0.3.json'),
        'rounding': 'ROUND_HALF_UP to six decimal places; no renormalization',
        'max_absolute_weight_delta': str(max(abs(Decimal(row['weight_delta'])) for row in rows)),
        'cases': rows,
    }
    write_json(output / 'profile-audit.json', audit)
    write_json(output / 'profile-registry.json', {'schema_version': 1, 'profiles': [{
        'id': audit['profile'], 'checkpoint_home': audit['checkpoint_home'], 'num_harts': 2,
        'evidence': str(output / 'profile-audit.json'),
    }]})
    return audit


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--profile', choices=(RECOVERED, PARK), required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    try:
        audit = prepare(
            (PARK_ROOT if args.profile == PARK else RECOVERY_ROOT) / 'checkpoint',
            RECOVERY_ROOT / 'checkpoints_cov0.3.json', RECOVERY_ROOT / 'recovery-manifest.json',
            args.output, parked=args.profile == PARK,
        )
    except (OSError, ValueError, KeyError, TypeError, ArithmeticError) as exc:
        print(f'Checkpoint profile preparation failed: {exc}', file=sys.stderr)
        return 1
    print(f"PASS: {args.profile}: {audit['case_count']} verified two-hart checkpoint links")
    print(f"Checkpoint home: {audit['checkpoint_home']}")
    print(f"Checkpoint JSON: {audit['checkpoint_json']}")
    print(f"Maximum weight rounding delta: {audit['max_absolute_weight_delta']}")
    return 0


if __name__ == '__main__':
    raise SystemExit(main())

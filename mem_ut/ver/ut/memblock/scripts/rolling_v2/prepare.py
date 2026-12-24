"""Freeze an isolated checkout. Never start a simulation or open a campaign ledger."""
import argparse
import os
import subprocess
from pool import BASE, MOD, GATES, Path, baseline, json, manifest, require, sys, HERE

sys.path.insert(0, str(HERE.parent))
from freeze_eda_run_identity import sha


def save_or_check(path, obj, check):
    data = json.dumps(obj, indent=2, ensure_ascii=False) + '\n'
    if check or path.exists():
        require(not path.is_symlink() and path.read_text() == data, f'changed input: {path}')
    else:
        with path.open('x') as out:
            out.write(data)


def prepare(check):
    repo = BASE/'XiangShan'
    module = BASE/MOD
    require(HERE == module/'scripts/rolling_v2', 'checkout name must be XiangShan')
    rtl = Path(os.environ['MEMBLOCK_RTL_HOME']).resolve(strict=True)/'build/rtl'
    require((rtl/'filelist.f').is_file() and (rtl/'MemBlock.sv').is_file(), 'missing V2 RTL')
    baseline()
    paths = subprocess.check_output(['git', '-C', repo, 'ls-files', '-z', '--', 'mem_ut']).decode()
    sources = {repo/name for name in paths.split('\0') if name}
    require(HERE/'pool.py' in sources and HERE/'prepare.py' in sources, 'untracked rolling scripts')
    sources.update(path for path in rtl.rglob('*') if path.is_file())
    for name, template in [('user_cfg.local.sv', 'user_cfg.local.default.sv'),
                           ('user_compile_cfg.local.svh', 'user_compile_cfg.local.default.svh')]:
        path, default = module/'cfg'/name, module/'cfg'/template
        if not check and not path.exists():
            with path.open('xb') as output:
                if default.exists():
                    output.write(default.read_bytes())
        sources.add(path)
    records = [dict(path=str(path), sha256=sha(path)[0]) for path in sorted(sources)]
    save_or_check(BASE/'rolling.sources.json', records, check)
    for seed in sorted(GATES):
        save_or_check(BASE/f'gate_{seed}.json', manifest(BASE, {seed}), check)
    print(f'Verified {len(records)} inputs in {BASE}')


if __name__ == '__main__':
    os.umask(0o077)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--check', action='store_true', help='only verify existing inputs')
    prepare(parser.parse_args().check)

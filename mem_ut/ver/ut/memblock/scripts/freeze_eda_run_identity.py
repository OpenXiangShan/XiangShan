#!/usr/bin/env python3
"""在首个seed启动前校验输入与编译指纹，冻结可审计运行身份。"""
import argparse
import errno
import hashlib
import json
import os
from pathlib import Path
import re
import stat
import sys
import tempfile
import time


def require(ok, message):
    if not ok:
        raise ValueError(message)


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, 'JSON重复字段: ' + key)
        result[key] = value
    return result


def regular(path):
    require(path.is_absolute() and path.resolve() == path and not path.is_symlink(), '路径不规范或为symlink: ' + str(path))
    info = path.stat()
    require(stat.S_ISREG(info.st_mode), '非普通文件: ' + str(path))
    return info


def sha(path):
    before = regular(path)
    value = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(4 * 1024 * 1024), b''):
            value.update(block)
    after = regular(path)
    require((before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns, before.st_ctime_ns) ==
            (after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns, after.st_ctime_ns), '读取期间文件改变')
    return value.hexdigest(), after


def no_seed(output):
    """拒绝为已经开始的批次补造运行身份，允许启动前的PENDING状态文件。"""
    status = output/'status'
    require(not status.is_symlink(), 'status不能是symlink')
    if status.exists():
        require(not any(p.name.startswith('seed_') and p.suffix in ('.ack', '.rc', '.finalized')
                        for p in status.iterdir()), 'seed已经启动，不允许事后冻结身份')


def remove_staging_directory(directory):
    # NFS 可能暂时保留已关闭文件的 .nfs 目录项。只处理本次私有目录，
    # 等待该目录项由客户端释放；持久失败仍拒绝启动种子。
    deadline = time.monotonic() + 5
    while True:
        try:
            directory.rmdir()
            return
        except OSError as exc:
            if exc.errno != errno.ENOTEMPTY or time.monotonic() >= deadline:
                raise
            time.sleep(0.1)


def freeze(source_manifest, sim, output, mode):
    """校验外层提供的完整源码清单和现有simv，将原字节清单及身份一次新建。"""
    require(re.fullmatch(r'[A-Za-z0-9_.-]+', mode) and mode not in ('.', '..'), 'mode不合法')
    require(sim.is_dir() and sim.resolve() == sim and output.is_dir() and output.resolve() == output, 'sim/output必须是规范目录')
    no_seed(output)
    source_target = output/'run_source_manifest.json'; target = output/'run_identity.json'
    require(not any(p.exists() or p.is_symlink() for p in (source_target, target)), '运行身份或源码副本已经存在')
    regular(source_manifest)
    raw = source_manifest.read_bytes()
    sources = json.loads(raw, object_pairs_hook=unique_object)
    require(isinstance(sources, list) and sources, '源码清单须为非空数组')
    seen = set()
    for item in sources:
        require(isinstance(item, dict) and set(item) == {'path', 'sha256'}, '源码项字段不符')
        require(isinstance(item['path'], str) and isinstance(item['sha256'], str) and
                re.fullmatch(r'[0-9a-f]{64}', item['sha256']), '源码路径或摘要类型不符')
        path = Path(item['path'])
        require(item['path'] == str(path.resolve(strict=True)), '源码路径原字符串不规范')
        require(str(path) not in seen, '源码路径重复')
        seen.add(str(path))
        actual, _ = sha(path)
        require(actual == item['sha256'], '源码已改变: ' + str(path))
    simv = sim/mode/'exec/simv'; binary_hash, binary_info = sha(simv)
    require(os.access(simv, os.X_OK) and binary_info.st_mode & 0o111, 'simv不可执行')
    fingerprint = simv.with_name('.eda_compile_fingerprint')
    regular(fingerprint)
    rows = [line.split('=', 1) for line in fingerprint.read_text().splitlines() if '=' in line]
    require(len(dict(rows)) == len(rows), '编译指纹字段重复')
    fp = dict(rows)
    # NFS的st_dev由挂载节点决定，远端fingerprint与本地只比较inode/size/时间及内容hash。
    identity = '{}:{}:{}:{}:{}'.format(binary_info.st_dev, binary_info.st_ino, binary_info.st_size,
                                      binary_info.st_mtime_ns//1000000000, binary_info.st_ctime_ns//1000000000)
    require(fp.get('mode') == mode and fp.get('simv') == str(simv) and
            fp.get('sha256') == binary_hash and
            re.fullmatch(r'[0-9]+:[0-9]+:[0-9]+:[0-9]+:[0-9]+', fp.get('identity', '')) and
            fp['identity'].split(':')[1:] == identity.split(':')[1:], 'simv与原编译指纹不匹配')
    value = dict(schema_version=1, sim_dir=str(sim), output_dir=str(output), mode=mode,
                 source_manifest_sha256=hashlib.sha256(raw).hexdigest(), simv_sha256=binary_hash,
                 frozen_epoch_ns=time.time_ns())
    encoded = (json.dumps(value, ensure_ascii=False, indent=2)+'\n').encode()
    published = []
    directory = Path(tempfile.mkdtemp(prefix='.run_identity.', dir=output))
    records = (('run_source_manifest.json', raw), ('run_identity.json', encoded))
    try:
        try:
            for name, content in records:
                staged = directory/name
                with staged.open('xb') as stream:
                    stream.write(content)
                    stream.flush()
                    os.fsync(stream.fileno())
                staged.chmod(0o444)
            # 即将发布时再拒绝已启动seed；正式调用方还须持有controller的mode锁。
            no_seed(output)
            for name, _ in records:
                os.link(directory/name, output/name)
                published.append(output/name)
        finally:
            for name, _ in records:
                (directory/name).unlink(missing_ok=True)
            remove_staging_directory(directory)
    except Exception:
        for path in reversed(published):
            path.unlink()
        raise
    return hashlib.sha256(encoded).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('source-manifest', 'sim-dir', 'output-dir'):
        parser.add_argument('--'+name, required=True, type=Path)
    parser.add_argument('--mode', required=True)
    args = parser.parse_args()
    try:
        result = freeze(args.source_manifest.resolve(strict=True), args.sim_dir.resolve(strict=True),
                        args.output_dir.resolve(strict=True), args.mode)
        print('run_identity_sha256='+result)
    except (ValueError, OSError, TypeError, KeyError) as exc:
        print('run identity refused: '+str(exc), file=sys.stderr)
        return 2
    return 0


if __name__ == '__main__':
    sys.exit(main())

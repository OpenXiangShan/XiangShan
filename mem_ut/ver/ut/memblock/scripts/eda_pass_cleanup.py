#!/usr/bin/env python3
"""为已收敛全局池生成PASS证书；仅凭独立受审清单清理三类过程文件。"""
import argparse
from contextlib import contextmanager
import csv
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import stat
import sys
import tempfile
import time


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for chunk in iter(lambda: stream.read(4 * 1024 * 1024), b''):
            h.update(chunk)
    return h.hexdigest()


def load(path):
    return json.loads(Path(path).read_text())


def keys(path):
    return dict(line.split('=', 1) for line in Path(path).read_text().splitlines() if '=' in line)


def ordinary(path):
    path = Path(path)
    require(path.is_absolute() and path.resolve() == path and not path.is_symlink(), '非规范普通路径: ' + str(path))
    info = path.lstat()
    require(stat.S_ISREG(info.st_mode) and info.st_nlink == 1, '非独立普通文件: ' + str(path))
    return info


def identity(path):
    info = ordinary(path)
    result = dict(path=str(path), inode=info.st_ino, size=info.st_size,
                  mtime_ns=info.st_mtime_ns, sha256=digest(path))
    end = ordinary(path)
    require((info.st_ino, info.st_size, info.st_mtime_ns) ==
            (end.st_ino, end.st_size, end.st_mtime_ns), '读取期间文件改变')
    return result


def same(item):
    require(identity(Path(item['path'])) == item, '证据或候选文件已改变: ' + item['path'])


def publish(path, value):
    """新审计文件不得覆盖；在同目录完成写入后发布。"""
    path = Path(path)
    require(not path.exists() and not path.is_symlink(), '审计文件已存在: ' + str(path))
    temporary = path.with_name(path.name + '.new.' + str(os.getpid()))
    with temporary.open('x') as stream:
        json.dump(value, stream, ensure_ascii=False, indent=2)
        stream.write('\n'); stream.flush(); os.fsync(stream.fileno())
    # 使用link避免覆盖并发创建的目标。
    try:
        os.link(str(temporary), str(path))
    finally:
        temporary.unlink()


def context(release_path, historical=False):
    """确认所绑定的新mode、源码与仿真产物，返回只读清理上下文。"""
    release = load(release_path)
    require(set(release) == {'schema_version', 'output_dir', 'sim_dir', 'mode', 'source_manifest',
                            'source_manifest_sha256', 'simv_sha256', 'protected_seeds', 'protected_paths'}, 'release字段不符')
    require(type(release['schema_version']) is int and release['schema_version'] == 1, 'release版本不符')
    require(re.fullmatch(r'[A-Za-z0-9_.-]+', release['mode']) and release['mode'] not in ('.', '..'), 'mode不合法')
    for key in ('output_dir', 'sim_dir', 'source_manifest'):
        path = Path(release[key]); require(path.is_absolute() and path.resolve() == path, 'release路径不规范')
    require(isinstance(release['protected_seeds'], list) and
            all(type(s) is int and 1 <= s <= 2147483646 for s in release['protected_seeds']), '保护seed不合法')
    require(isinstance(release['protected_paths'], list) and all(isinstance(p, str) and Path(p).is_absolute()
            and str(Path(p).resolve()) == p for p in release['protected_paths']), '保护路径不合法')
    require(digest(Path(release['source_manifest'])) == release['source_manifest_sha256'], 'source清单改变')
    sources = load(Path(release['source_manifest']))
    require(isinstance(sources, list) and sources, 'source清单为空')
    for item in sources:
        require(set(item) == {'path', 'sha256'} and Path(item['path']).is_absolute(), 'source项不合法')
        if not historical:
            require(digest(Path(item['path'])) == item['sha256'], '源码已改变: ' + item['path'])
    sim = Path(release['sim_dir']); output = Path(release['output_dir'])
    config = keys(output/'config.txt')
    require(config['mode'] == release['mode'] and config.get('sim_dir') == str(sim), '原运行sim/mode不匹配')
    # 仅支持启动前由运行入口冻结并绑定的身份；旧批次不得事后补造源码证明。
    run_path = output/'run_identity.json'
    ordinary(run_path)
    require(config.get('run_identity_sha256') == digest(run_path), '缺少原运行冻结身份或摘要不符')
    run = load(run_path)
    require(set(run) == {'schema_version', 'sim_dir', 'output_dir', 'mode', 'source_manifest_sha256',
                         'simv_sha256', 'frozen_epoch_ns'}, '原运行身份字段不符')
    require(type(run['schema_version']) is int and run['schema_version'] == 1 and
            type(run['frozen_epoch_ns']) is int and run['frozen_epoch_ns'] > 0, '原运行冻结身份无效')
    require(run['sim_dir'] == str(sim) and run['output_dir'] == str(output) and run['mode'] == release['mode'] and
            run['source_manifest_sha256'] == release['source_manifest_sha256'] and
            run['simv_sha256'] == release['simv_sha256'], 'release与原运行构建身份不匹配')
    if not historical:
        require(digest(sim/release['mode']/'exec/simv') == release['simv_sha256'], 'simv已改变')
    return release, output, sim


@contextmanager
def locked(release, sim):
    """与controller持有同一mode锁，清理期间不能启动新批次。"""
    root = sim/'.eda_regression/locks'; mode = release['mode']
    with (root/(mode+'.lock')).open('a+') as stream:
        fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        inactive(release, sim)
        yield


def inactive(release, sim):
    """每项删除前重查远端责任事实，发现新owner立即保留剩余现场。"""
    root = sim/'.eda_regression/locks'; mode = release['mode']
    for suffix in ('.owner', '.owners.tsv', '.quarantine.tsv'):
        path = root/(mode+suffix)
        require(not path.is_symlink(), 'owner事实为symlink')
        if suffix == '.owner':
            require(not path.exists(), 'controller owner仍存在')
        elif path.exists():
            lines = path.read_text().splitlines()
            if lines and lines[0].startswith('job_id\t'):
                lines = lines[1:]
            require(not any(l.strip() for l in lines), '存在活动或未知owner')


def stable(output):
    """只接收整批严格PASS；任何首错、未发或未知状态保留现场。"""
    summary = keys(output/'summary.log')
    require(summary.get('result') == 'PASS', '全局非PASS，禁止清理')
    for key in ('fail', 'infra', 'incomplete', 'aborted', 'pending', 'remote_unknown_jobs',
                'remaining', 'not_run', 'record_infra_failure', 'simv_changed'):
        require(summary.get(key) == '0', '全局状态未安全收敛: ' + key)
    for name in ('monitor_failure.committed', 'monitor_failure.uncommitted', 'dispatch_closed'):
        require(not (output/name).exists(), '全局停止现场需保护')
    monitor = output/'monitor'
    require(not monitor.is_symlink(), 'monitor目录为symlink')
    if monitor.exists():
        require(not any(p.name.endswith('.trigger') for p in monitor.iterdir()), '存在错误trigger，与严格PASS矛盾')
    return summary


def facts(output, release):
    """收集每个真实PASS的协议与结束检查，并限定其三类过程文件。"""
    stable(output)
    config = keys(output/'config.txt'); certificates = []; entries = []
    pool = load(output/'task_manifest.json')
    require(pool.get('schema_version') == 1 and pool.get('tasks'), 'pool清单无效')
    tasks = {t['task_id']:t for t in pool['tasks']}
    require(len(tasks) == len(pool['tasks']), 'pool任务重复')
    planned = [(t['task_id'], str(seed)) for t in pool['tasks'] for seed in t['seeds']]
    require(len({seed for _,seed in planned}) == len(planned), 'pool seed重复')
    with (output/'results.tsv').open(newline='') as stream:
        rows = list(csv.DictReader(stream, delimiter='\t'))
    require(rows and len({r['seed'] for r in rows}) == len(rows), 'seed表为空或重复')
    require([(r['task_id'],r['seed']) for r in rows] == planned and
            keys(output/'summary.log').get('planned') == str(len(planned)) and
            keys(output/'summary.log').get('pass') == str(len(planned)), 'results/pool/summary归属不一致')
    for row in rows:
        require(all(row.get(k) == v for k, v in [('result_state', 'PASS'), ('remote_phase', 'EXIT_CONFIRMED'),
                                                ('rc', '0'), ('uvm_count', '0')]), '非严格PASS')
        seed = row['seed']; require(re.fullmatch(r'[1-9][0-9]*', seed), 'seed格式不合法')
        if int(seed) in release['protected_seeds']:
            continue
        task = row['task_id']; require(re.fullmatch(r'[A-Za-z0-9_.-]+', task) and task not in ('.', '..'), 'task不合法')
        taskdir = output/'tasks'/task; cfg = keys(taskdir/'config.txt')
        frozen_task = tasks[task]
        require((taskdir/'seeds.txt').read_text().splitlines() == [str(s) for s in frozen_task['seeds']], 'task seeds不匹配')
        require((taskdir/'user_plusargs.txt').read_text().splitlines() == frozen_task['plusargs'], 'task覆盖参数不匹配')
        require((taskdir/'effective_plusargs.txt').read_text().strip() == cfg.get('effective_plusargs'), 'effective与config不一致')
        require(' '.join(frozen_task['plusargs']) == cfg.get('user_plusargs'), 'user参数与config不一致')
        require(cfg.get('mode') == release['mode'] and cfg.get('task_id') == task and
                all(cfg[k] == frozen_task[k] for k in ('tc','ts','cfg')), 'pool/task config不匹配')
        expected_cfg = taskdir/'frozen_plus_cfg'/(cfg['cfg']+'.cfg')
        require(cfg['frozen_cfg'] == str(expected_cfg) and digest(expected_cfg) == cfg['cfg_sha256'], '冻结cfg摘要不匹配')
        final = output/'status'/('seed_'+seed+'.final.log')
        require(str(final) == row['log'], 'final路径不符')
        ack = keys(output/'status'/('seed_'+seed+'.ack'))
        rc = keys(output/'status'/('seed_'+seed+'.rc'))
        end = keys(output/'status'/('seed_'+seed+'.finalized'))
        state = keys(output/'status'/(seed+'.state'))
        require(end.get('result_state') == 'PASS' and end.get('remote_phase') == 'EXIT_CONFIRMED' and
                end.get('job_id') == 'seed:'+seed and state.get('state') == 'PASS', 'finalized/state不匹配')
        for key in ('protocol', 'job_id', 'token', 'pgid'):
            require(ack.get(key) and ack[key] == rc.get(key), 'ACK/RC身份不匹配')
        require(ack['protocol'] == 'EDA_REGRESSION_JOB_V1' and ack['job_id'] == 'seed:'+seed and
                ack.get('end') == 'ACK_END' and ack.get('pid') == ack['pgid'] == ack.get('sid') and rc.get('end') == 'RC_END' and rc.get('rc') == '0' and
                int(ack['pgid']) > 1 and int(rc['ended_epoch_ns']) >= int(ack['started_epoch_ns']), '协议未正常完成')
        run = load(output/'run_identity.json')
        require(run['frozen_epoch_ns'] <= int(ack['started_epoch_ns']) and
                (output/'run_identity.json').stat().st_mtime_ns <= (output/'status'/('seed_'+seed+'.ack')).stat().st_mtime_ns,
                '运行身份晚于首次执行，不支持事后补造')
        text = final.read_text(errors='replace')
        reports = re.findall(r'^\s*UVM_(?:ERROR|FATAL)\s*:\s*(\d+)\s*$', text, re.M)
        require(reports and all(int(n) == 0 for n in reports), '摘要包含非零错误')
        checks = re.findall(r'^.*END_CHECK([^\n]*)$', text, re.M)
        if checks:
            require(all(re.fullmatch(r'\s+PASS\s*', c) for c in checks), '必要结束检查未明确成功')
        else:
            # 此vseq仅在end_test_check返回后输出该UVM_LOW标记；无需改SV增加重复标志。
            require(cfg['tc'] == 'basicTest' and cfg['ts'] == 'memblock_dispatch_real_smoke_vseq' and
                    re.search(r'^UVM_INFO[^\n]*\[memblock_dispatch_real_smoke_vseq\] real dispatch smoke virtual sequence completed\s*$', text, re.M), '缺少真实结束审计成功证据')
        require(('TEST CASE PASSED' in text or 'TEST_PASS' in text) and '$finish' in text and
                re.search(r'^\s*UVM_ERROR\s*:\s*0\s*$', text, re.M) and
                re.search(r'^\s*UVM_FATAL\s*:\s*0\s*$', text, re.M) and
                not re.search(r'^\s*UVM_(ERROR|FATAL)\s+@', text, re.M), '完整结束检查失败')
        retained = [output/'status'/('seed_'+seed+ext) for ext in ('.ack', '.rc', '.finalized')]
        retained += [output/'status'/(seed+'.state'), taskdir/'config.txt', taskdir/'effective_plusargs.txt',
                     taskdir/'user_plusargs.txt', taskdir/'seeds.txt', Path(cfg['frozen_cfg'])]
        certificate = dict(seed=seed, task_id=task, job_id=ack['job_id'], token=ack['token'], pgid=ack['pgid'],
                           final=identity(final), retained=[identity(p) for p in retained],
                           end_checks=[l for l in text.splitlines() if re.search('TEST_PASS|TEST CASE PASSED|\\$finish|UVM_ERROR\\s*:|UVM_FATAL\\s*:|END_CHECK|real dispatch smoke virtual sequence completed', l)])
        certificates.append(certificate)
        for key in ('tc', 'ts', 'cfg'):
            require(row[key] == cfg[key] and re.fullmatch(r'[A-Za-z0-9_.-]+', cfg[key]), 'task配置不匹配')
        require(re.fullmatch(r'[A-Za-z0-9_.-]+', config['note']), 'note不合法')
        raw = Path(release['sim_dir'])/release['mode']/'log'/('tc={tc}_ts={ts}_cfg={cfg}_seed={seed}_rtl_{note}.log'.format(seed=seed, note=config['note'], **{k:cfg[k] for k in ('tc','ts','cfg')}))
        raw_fact = identity(raw)
        require(raw_fact['size'] == certificate['final']['size'] and raw_fact['sha256'] == certificate['final']['sha256'], 'raw/final矛盾，保留现场')
        for p in (raw, final, output/'launcher'/('seed_'+seed+'.log')):
            if any(p == Path(q) or Path(q) in p.parents for q in release['protected_paths']):
                raise ValueError('候选命中保护路径: '+str(p))
            entries.append(dict(identity(p), seed=seed, task_id=task))
    require(len({e['path'] for e in entries}) == len(entries), '候选重复')
    return certificates, entries


def prepare(release_path, manifest):
    release, output, sim = context(release_path)
    with locked(release, sim):
        release, output, sim = context(release_path)
        certificates, entries = facts(output, release)
        publish(manifest, dict(schema_version=1, release=identity(release_path), helper_sha256=digest(Path(__file__).resolve()),
                               global_facts=[identity(output/p) for p in ('summary.log', 'results.tsv', 'config.txt', 'task_manifest.json', 'run_identity.json')],
                               certificates=certificates, entries=entries))


def approved(manifest, review):
    ordinary(manifest)
    raw = manifest.read_bytes()
    data = json.loads(raw); same(data['release'])
    require(data['helper_sha256'] == digest(Path(__file__).resolve()), 'helper版本已改变')
    approval = load(review)
    require(approval.get('result') == 'CLEANUP_REVIEW_PASS' and approval.get('reviewer') and
            approval.get('manifest_sha256') == hashlib.sha256(raw).hexdigest() and
            approval.get('helper_sha256') == data['helper_sha256'] and
            approval.get('release_sha256') == data['release']['sha256'], '未取得绑定的独立清单审核')
    data['_approved_manifest_sha256'] = hashlib.sha256(raw).hexdigest()
    return data


def unlink_verified(item):
    """同目录隔离原路径后再次核对；路径被替换时保留替换文件。"""
    path = Path(item['path'])
    ordinary(path)
    holding = Path(tempfile.mkdtemp(prefix='.reviewed_pass.', dir=str(path.parent)))
    moved = holding/'candidate'
    try:
        os.rename(str(path), str(moved))
        current = identity(moved)
        require(all(current[k] == item[k] for k in ('inode','size','mtime_ns','sha256')), '隔离时身份已改变，保留现场')
        moved.unlink()
    except Exception:
        if moved.exists() or moved.is_symlink():
            # 硬链接发布不覆盖同时出现的新原路径；恢复失败则保留隔离现场。
            try:
                os.link(str(moved), str(path), follow_symlinks=False)
                moved.unlink()
            except OSError:
                pass
        raise
    finally:
        if not any(holding.iterdir()):
            holding.rmdir()


def apply(manifest, review, receipt):
    data = approved(manifest, review)
    release, output, sim = context(Path(data['release']['path']))
    with locked(release, sim):
        same(data['release'])
        release, output, sim = context(Path(data['release']['path']))
        same(data['release'])
        certs, entries = facts(output, release)
        require(entries == data['entries'] and certs == data['certificates'], '当前候选与受审清单不一致')
        for item in data['global_facts']:
            same(item)
        # 先保留全部长期证明；逐项receipt在每次删除后同步写出。
        require(not receipt.exists() and not receipt.is_symlink(), 'receipt已存在，禁止覆盖或猜测续删')
        with receipt.open('x') as stream:
            header = dict(type='HEADER', manifest_sha256=data['_approved_manifest_sha256'], review_sha256=digest(review),
                          planned=len(entries), started_epoch_ns=time.time_ns())
            stream.write(json.dumps(header)+'\n'); stream.flush(); os.fsync(stream.fileno())
            for entry in entries:
                stable(output)
                inactive(release, sim)
                item = {k:entry[k] for k in ('path','inode','size','mtime_ns','sha256')}; same(item)
                # 锁阻止新controller；所有候选由当前事实重新构造，禁止通配符/目录删除。
                unlink_verified(item)
                stream.write(json.dumps(dict(type='DELETED', **entry, deleted_epoch_ns=time.time_ns()))+'\n')
                stream.flush(); os.fsync(stream.fileno())
            stream.write(json.dumps(dict(type='COMPLETE', deleted=len(entries), ended_epoch_ns=time.time_ns()))+'\n')
            stream.flush(); os.fsync(stream.fileno())


def verify(manifest, review, receipt):
    """核验缺失日志有精确删除凭据；部分receipt只认证已记载条目。"""
    data = approved(manifest, review)
    release, output, sim = context(Path(data['release']['path']), historical=True)
    records = [json.loads(l) for l in receipt.read_text().splitlines()]
    require(records and records[0].get('type') == 'HEADER' and
            records[0].get('manifest_sha256') == data['_approved_manifest_sha256'] and records[0].get('review_sha256') == digest(review), 'receipt绑定错误')
    deleted = {r['path']:r for r in records if r.get('type') == 'DELETED'}
    require(len(deleted) == sum(r.get('type') == 'DELETED' for r in records), '重复receipt')
    expected = {e['path']:e for e in data['entries']}
    require(set(deleted) <= set(expected), 'receipt含未审路径')
    stable(output)
    for item in data['global_facts']:
        same(item)
    for cert in data['certificates']:
        for item in cert['retained']:
            same(item)
    for path, entry in expected.items():
        if path in deleted:
            require(all(deleted[path][k] == v for k,v in entry.items()) and not Path(path).exists() and
                    not Path(path).is_symlink(), '删除凭据不匹配')
        else:
            same({k:entry[k] for k in ('path','inode','size','mtime_ns','sha256')})
    complete = records[-1].get('type') == 'COMPLETE'
    if complete:
        require(records[-1]['deleted'] == len(expected) == len(deleted), '部分删除不得认证完成')
    return dict(status='COMPLETE' if complete else 'PARTIAL', deleted=len(deleted), planned=len(expected))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('action', choices=('prepare','apply','verify'))
    parser.add_argument('--release', type=Path)
    parser.add_argument('--manifest', required=True, type=Path)
    parser.add_argument('--review', type=Path)
    parser.add_argument('--receipt', type=Path)
    args = parser.parse_args()
    try:
        if args.action == 'prepare':
            require(args.release is not None, '缺少release'); prepare(args.release.resolve(strict=True), args.manifest)
        else:
            require(args.review is not None and args.receipt is not None, '缺少review/receipt')
            if args.action == 'apply':
                apply(args.manifest, args.review, args.receipt)
            else:
                print(json.dumps(verify(args.manifest, args.review, args.receipt)))
    except (ValueError, OSError, KeyError, TypeError) as exc:
        print('cleanup refused: '+str(exc), file=sys.stderr); return 2
    return 0


if __name__ == '__main__':
    sys.exit(main())

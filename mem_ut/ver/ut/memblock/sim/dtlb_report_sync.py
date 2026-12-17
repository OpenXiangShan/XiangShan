#!/usr/bin/env python3
"""在真实仿真结束后归档逐例覆盖并重建专业报告；错误保留为待重试记录。"""
from __future__ import annotations
import argparse
from contextlib import contextmanager
from datetime import datetime, timezone
import fcntl
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import time
import uuid

HERE = Path(__file__).resolve().parent


def read_json(path):
    return json.loads(Path(path).read_text())


def atomic_json(path, value):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name('.' + path.name + '.' + uuid.uuid4().hex)
    temporary.write_text(json.dumps(value, ensure_ascii=False, indent=2) + '\n')
    os.replace(temporary, path)


def digest_file(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def load_config(path=None):
    config_path = Path(path) if path is not None else HERE / 'dtlb_report_sync.json'
    # 个人发布路径留在 ignored 配置中；新检出环境没有配置时默认关闭发布。
    if path is None and not config_path.exists():
        config = {'enabled': False, 'env_root': str(HERE.parents[4]), 'profile': 'V2'}
    else:
        config = read_json(config_path)
    config['sim_dir'] = str(HERE)
    config['state_dir'] = str(HERE / '.dtlb_report_sync')
    if Path(config['env_root']).resolve() != HERE.parents[4]:
        raise ValueError('自动发布配置不属于当前 worktree，拒绝跨工程归档')
    return config


def tracker_for(config):
    tools = Path(config['archive_dir']) / 'tools'
    if str(tools) not in sys.path:
        sys.path.insert(0, str(tools))
    import dtlb_regression
    return dtlb_regression


@contextmanager
def publication_lock(config):
    path = Path(config['state_dir']) / 'publication.lock'
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open('a') as stream:
        fcntl.flock(stream, fcntl.LOCK_EX)
        yield


def rebuild(config):
    """已完成归档的唯一静态发布入口；报告构建器自行保护并发写入。"""
    root = Path(config['report_dir'])
    spec = importlib.util.spec_from_file_location('dtlb_professional_report', root / 'build_report.py')
    module = importlib.util.module_from_spec(spec)
    sys.path.insert(0, str(root))
    spec.loader.exec_module(module)
    return module.build(Path(config['archive_dir']) / '回归历史')


def record_compile(config, mode, fcov, executable=None):
    """编译成功后冻结模型来源，后续不能把不同源码冒充为本次可执行文件。"""
    if fcov != 'on' or not config['enabled']:
        return {'state': 'skipped', 'reason': '本次没有开启功能覆盖'}
    tracker = tracker_for(config)
    branch = subprocess.check_output(['git','symbolic-ref','--short','HEAD'], cwd=config['env_root'], universal_newlines=True).strip()
    if branch != 'mem_ut_uvm_v2' or config['profile'] != 'V2':
        raise ValueError('当前自动发布来源适配仅支持已验证的mem_ut_uvm_v2，拒绝猜测V3来源')
    provenance = tracker.capture_provenance(Path(config['env_root']))
    stamp = dict(schema_version=1, created_at=tracker.now(), provenance=provenance,
                 executable_path=str(Path(executable or (Path(mode)/'exec/simv')).resolve()),
                 executable_sha256=digest_file(executable or (Path(mode)/'exec/simv')))
    atomic_json(Path(mode) / '.dtlb_compile.json', stamp)
    return {'state': 'compile_recorded', 'mode': str(mode)}


def classify(text, returncode):
    """通过标志、正常结束及 UVM 汇总共同判定 PASS，返回0本身不代表通过。"""
    errors = re.findall(r'^UVM_ERROR\s*:\s*(\d+)\s*$', text, re.M)
    fatals = re.findall(r'^UVM_FATAL\s*:\s*(\d+)\s*$', text, re.M)
    passed = returncode == 0 and errors == ['0'] and fatals == ['0'] and (
        'TEST CASE PASSED' in text or 'TEST_PASS' in text)
    timeout = bool(re.search(r'\[PH_TIMEOUT\]|UVM_FATAL.*timeout|UVM_TIMEOUT.*timed out', text, re.I))
    return 'PASS' if passed else 'TIMEOUT' if timeout else 'FAIL'


def catalog_for(tracker, config, bins, provenance):
    """优先复用同一指纹已有目录，保留原报告编号与逐仓说明。"""
    fp = tracker.model_fingerprint(bins, provenance)
    path = Path(config['archive_dir']) / '回归历史/series' / fp / 'catalog.json.gz'
    if path.is_file():
        catalog = tracker.read_json(path)
        if tracker.shape(catalog['bins']) != tracker.shape(bins):
            raise ValueError('相同指纹的物理仓定义不一致')
        return catalog
    # 为新来源保存与hash一致的模型正文，报告只解释该series的真实源码。
    source_dir = path.parent / 'model_sources'
    source_dir.mkdir(parents=True, exist_ok=True)
    for name, expected in provenance['models'].items():
        source = Path(config['env_root']) / name
        if digest_file(source) != expected:
            raise ValueError('模型正文已偏离编译来源：' + name)
        target = source_dir / source.name
        if target.exists() and digest_file(target) != expected:
            raise ValueError('已归档模型正文hash冲突：' + str(target))
        if not target.exists():
            shutil.copy2(source, target)
    return tracker.make_catalog(bins, provenance)


def publish_receipt(config, receipt_path):
    tracker = tracker_for(config)
    receipt_path = Path(receipt_path)
    receipt = read_json(receipt_path)
    if receipt.get('state') == 'published':
        return receipt
    try:
        if not receipt.get('payload'):
            mode = Path(receipt['mode'])
            stamp = receipt['prepare']['stamp']
            provenance = stamp['provenance']
            if digest_file(stamp.get('executable_path', str(mode/'exec/simv'))) != stamp['executable_sha256']:
                raise ValueError('执行文件已偏离本次编译记录')
            if tracker.capture_provenance(config['env_root']) != provenance:
                raise ValueError('源码已偏离本次编译指纹，禁止混合版本覆盖')
            log = Path(receipt['log'])
            if file_state(log) == receipt['prepare']['before'][str(log)]:
                raise ValueError('日志没有在本次运行更新，拒绝使用残留日志')
            testdir = mode / 'cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb/snps/coverage/db/testdata' / receipt['test_name']
            if any(file_state(testdir/n) is None or file_state(testdir/n)==receipt['prepare']['before'][str(testdir/n)] for n in ['testbench.cumulative.xml','testbench.inst.xml']):
                raise ValueError('本次运行没有完整更新覆盖数据库')
            archived = receipt_path.parent / receipt['id']
            archived.mkdir(exist_ok=True)
            shutil.copy2(log, archived / 'simulation.log')
            xml_dir = archived / 'vdb_testdata'
            shutil.copytree(testdir, xml_dir, dirs_exist_ok=True)
            points = tracker.read_json(tracker.ORIGIN / 'data/points.json')
            bins, counts = tracker.parse_vcs_test(xml_dir, {p['id']: p for p in points})
            if any(not b['bin_definition'] for b in bins):
                raise ValueError('缺少bin范围；运行必须带-covg_dump_range，禁止猜测模型指纹')
            catalog = catalog_for(tracker, config, bins, provenance)
            status = classify(log.read_text(errors='replace'), receipt['returncode'])
            diagnostic = any(v > 0 and ('mismatch' in k.lower() or 'unknown' in k.lower()) for k, v in counts.items())
            if status == 'PASS' and diagnostic:
                status = 'FAIL'
            run = dict(id=receipt['id'], tc=receipt['tc'], ts=receipt['ts'], cfg=receipt['cfg'],
                       seed=receipt['seed'], status=status, available=True, diagnostic=diagnostic,
                       counts={k: v for k, v in counts.items() if v}, log=str(log),
                       archived_log=str(archived / 'simulation.log'), vdb_test=str(xml_dir),
                       mode=str(mode), returncode=receipt['returncode'])
            batch = dict(schema_version=1, id=receipt['id'], label='自动回归 · ' + receipt['cfg'],
                         created_at=receipt['created_at'], state='complete', source=str(archived),
                         provenance=provenance, runs=[run])
            tracker.write_json(archived / 'catalog.json.gz', catalog)
            tracker.write_json(archived / 'batch.json', batch)
            # 先固定本次内容，发布失败重试时不再读取可能已被下轮覆盖的日志/VDB。
            receipt['payload'] = str(archived)
            atomic_json(receipt_path, receipt)
        archived = Path(receipt['payload'])
        catalog = tracker.read_json(archived / 'catalog.json.gz')
        batch = tracker.read_json(archived / 'batch.json')
        with publication_lock(config):
            tracker.store_batch(config['archive_dir'], catalog, batch)
            result = rebuild(config)
        receipt.update(state='published', published_at=tracker.now(), report=result['output'])
        receipt.pop('error', None)
        atomic_json(receipt_path, receipt)
        atomic_json(Path(config['state_dir']) / 'latest.json', receipt)
        return receipt
    except Exception as exc:
        receipt.update(state='pending' if receipt.get('payload') else 'rejected', error=str(exc), retry_at=tracker.now())
        atomic_json(receipt_path, receipt)
        raise


def file_state(path):
    path=Path(path)
    if not path.exists():return None
    info=path.stat()
    return [info.st_mtime_ns, info.st_size, info.st_ino]


def prepare_run(config, args):
    """在运行前记录共享文件状态，用实际文件替换判定新鲜度，不比较双节点时钟。"""
    if not config['enabled'] or args.fcov!='on' or args.defer:return 'skipped'
    words=shlex.split(args.coverage_name)
    if len(words)!=2 or words[0]!='-cm_name':raise ValueError('无法确定本次VDB名字')
    mode=Path(args.mode).resolve()
    stamp=read_json(mode/'.dtlb_compile.json')
    directory=mode/'cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb/snps/coverage/db/testdata'/words[1]
    files=[Path(args.log).resolve(),directory/'testbench.cumulative.xml',directory/'testbench.inst.xml']
    token=Path(config['state_dir'])/'prepares'/(uuid.uuid4().hex+'.json')
    atomic_json(token,dict(before={str(p):file_state(p) for p in files},stamp=stamp))
    return str(token)


def run_finished(config, args):
    if not config['enabled'] or args.fcov != 'on':
        return {'state': 'skipped', 'reason': '未开启功能覆盖'}
    if args.defer:
        return {'state': 'deferred', 'reason': '整批回归发布器统一归档'}
    tracker = tracker_for(config)
    preparation = read_json(args.prepared)
    words = shlex.split(args.coverage_name)
    if len(words) != 2 or words[0] != '-cm_name':
        raise ValueError('无法确定当前运行的VDB命名测试')
    ident = datetime.now(timezone.utc).strftime('auto_%Y%m%dT%H%M%S_') + uuid.uuid4().hex[:12]
    receipt = dict(schema_version=1, id=ident, state='pending', created_at=tracker.now(),
                   mode=str(Path(args.mode).resolve()), log=str(Path(args.log).resolve()),
                   test_name=words[1], tc=args.tc, ts=args.ts, cfg=args.cfg, seed=args.seed,
                   returncode=args.returncode, started_epoch=args.started_epoch, prepare=preparation)
    path = Path(config['state_dir']) / 'receipts' / (ident + '.json')
    atomic_json(path, receipt)
    return publish_receipt(config, path)



def _import_batch(config, catalog_path, batch_path, batch_id):
    """把控制台已完成批次转换到专业报告的同一模型系列，避免另建指纹系列。"""
    tracker = tracker_for(config)
    source_catalog = tracker.read_json(catalog_path)
    source_batch = tracker.read_json(batch_path)
    history = Path(config['archive_dir']) / '回归历史'
    source_provenance=source_catalog.get('provenance',{})
    source_rtl={Path(k).name:v for k,v in source_provenance.get('rtl',{}).items()}
    def compatible(prov):
        return source_provenance.get('models')==prov.get('models') and all(source_rtl.get(Path(k).name)==v for k,v in prov.get('rtl',{}).items())
    official_catalog=None
    index=history/'index.json'
    if index.is_file():
        seen=set()
        for e in tracker.read_json(index)['batches']:
            if e['fingerprint'] in seen:continue
            seen.add(e['fingerprint'])
            candidate=tracker.read_json(history/e['catalog'])
            if compatible(candidate.get('provenance',{})) and tracker.shape(source_catalog['bins'])==tracker.shape(candidate['bins']):
                official_catalog=candidate;break
    if official_catalog is None:
        prov=tracker.capture_provenance(config['env_root'])
        if not compatible(prov):raise ValueError('控制台模型/RTL来源不一致，拒绝跨版本累计')
        official_catalog=catalog_for(tracker,config,source_catalog['bins'],prov)
    batch = dict(source_batch)
    batch['id'] = batch_id
    batch['label'] = source_batch.get('label', batch_id) + ' · 自动同步'
    batch['fingerprint'] = official_catalog['fingerprint']
    batch['provenance'] = official_catalog.get('provenance', {})
    batch['runs'] = []
    for run in source_batch.get('runs', []):
        item = dict(run)
        item['counts'] = dict(run.get('counts', {}))
        if item.get('status') == 'PASS' and item.get('diagnostic'):
            item['status'] = 'FAIL'
        batch['runs'].append(item)
    batch['state'] = 'complete' if source_batch.get('state') == 'complete' else source_batch.get('state', 'failed')
    with publication_lock(config):
        tracker.store_batch(config['archive_dir'], official_catalog, batch)
        return rebuild(config)

def import_batch(config,catalog_path,batch_path,batch_id):
    token=hashlib.sha256((str(catalog_path)+'|'+str(batch_path)+'|'+batch_id).encode()).hexdigest()
    path=Path(config['state_dir'])/'batch_jobs'/(token+'.json')
    job=read_json(path) if path.exists() else dict(state='pending',catalog=str(catalog_path),batch=str(batch_path),id=batch_id)
    atomic_json(path,job)
    try:
        result=_import_batch(config,catalog_path,batch_path,batch_id)
        job.update(state='published');job.pop('error',None);atomic_json(path,job)
        return result
    except Exception as exc:
        job.update(state='pending',error=str(exc));atomic_json(path,job);raise


def retry_pending(config, rebuild_report=False):
    result = []
    for path in sorted((Path(config['state_dir']) / 'receipts').glob('*.json')):
        if read_json(path).get('state') == 'pending':
            try:
                result.append(publish_receipt(config, path))
            except Exception as exc:
                print('DTLB报告待重试：' + str(exc), file=sys.stderr)
    for path in sorted((Path(config['state_dir'])/'batch_jobs').glob('*.json')):
        job=read_json(path)
        if job['state']=='pending':
            try:result.append(import_batch(config,job['catalog'],job['batch'],job['id']))
            except Exception as exc:print('控制台报告同步待重试：'+str(exc),file=sys.stderr)
    if rebuild_report:
        rebuild(config)
    return result


def import_manifest(config, manifest, batch_id):
    """把已有最终验收的真实XML补入正式历史；相同内容重复导入幂等。"""
    tracker = tracker_for(config)
    records = read_json(manifest)
    records = [r for r in records if r['round'] == 'verified']
    if not records:
        raise ValueError('manifest没有最终验收记录')
    points = tracker.read_json(tracker.ORIGIN / 'data/points.json')
    lookup = {p['id']: p for p in points}
    provenance = tracker.capture_provenance(config['env_root'])
    fingerprint_audit = read_json(Path(manifest).parent / 'model_fingerprint_audit.json')
    if fingerprint_audit['provenance'] != provenance:
        raise ValueError('历史验收来源与当前模型来源不一致')
    catalog = None
    runs = []
    for r in records:
        bins, counts = tracker.parse_vcs_test(r['vdb_test_archive'], lookup)
        current = catalog_for(tracker, config, bins, provenance)
        if current['fingerprint'] != fingerprint_audit['verified_runs'][r['id']]:
            raise ValueError('验收XML的模型指纹发生变化')
        if catalog and catalog['fingerprint'] != current['fingerprint']:
            raise ValueError('同批验收存在多个模型')
        catalog = current
        status = classify(Path(r['log']).read_text(errors='replace'), r['returncode'])
        if status != r['status']:
            raise ValueError('manifest结果与实际日志不一致')
        runs.append(dict(id=r['id'], tc='basicTest', ts='memblock_dtlb_0101_' + r['case'] + '_vseq',
                         cfg='dtlb_0101_' + r['case'], seed=r['seed'], status=status, available=True,
                         diagnostic=any(v > 0 and ('mismatch' in k or 'unknown' in k) for k, v in counts.items()),
                         counts={k: v for k, v in counts.items() if v}, log=r['log'],
                         vdb_test=r['vdb_test_archive']))
    batch = dict(schema_version=1, id=batch_id, label='DTLB 01.01 · 6场景双seed验收',
                 created_at=max(r['started_at'] for r in records), state='complete',
                 source=str(Path(manifest).parent), provenance=provenance, runs=runs)
    with publication_lock(config):
        tracker.store_batch(config['archive_dir'], catalog, batch)
        return rebuild(config)


def group_task(config,manifest,task_id,label):
    """校验任务全部逐例VDB，保存任务归档和分组声明；原单例历史保持不可变。"""
    tracker=tracker_for(config)
    if not re.fullmatch(r'[A-Za-z0-9_.-]+',task_id):raise ValueError('任务ID格式无效')
    records=read_json(manifest)
    if not isinstance(records,list) or len(records)<2:raise ValueError('任务清单必须有至少两次运行')
    history=Path(config['archive_dir'])/'回归历史'
    points={p['id']:p for p in tracker.read_json(tracker.ORIGIN/'data/points.json')}
    with publication_lock(config):
        with tracker.history_lock(config['archive_dir']):
            index=tracker.read_json(history/'index.json');entries={e['id']:e for e in index['batches']}
            chosen=set();task_runs=[];members=[];fingerprint=None;catalog=None;source_manifest={}
            for record in records:
                receipt=read_json(record['publication_receipt'])
                if receipt.get('state')!='published':raise ValueError('任务中存在未发布运行：'+record['id'])
                entry=entries.get(receipt['id'])
                if entry is None or entry['id'] in chosen:raise ValueError('任务成员缺失或重复：'+record['id'])
                batch=tracker.read_json(history/entry['file'])
                if tracker.digest({k:v for k,v in batch.items() if k!='imported_at'})!=entry['content_hash']:raise ValueError('原始批次内容hash变化')
                if len(batch['runs'])!=1:raise ValueError('当前分组入口要求每条任务记录对应独立单例批次')
                run=batch['runs'][0]
                bins,counts=tracker.parse_vcs_test(record['vdb_test_archive'],points)
                actual=tracker.model_fingerprint(bins,batch['provenance'])
                if actual!=entry['fingerprint'] or (fingerprint is not None and fingerprint!=actual):raise ValueError('任务混入不同覆盖模型版本')
                fingerprint=actual
                if run['counts']!={key:n for key,n in counts.items() if n}:raise ValueError('原始批次与逐例VDB计数不一致')
                status=classify(Path(record['log']).read_text(errors='replace'),record['returncode'])
                if status=='PASS' and run.get('diagnostic'):status='FAIL'
                if run['status']!=status or record['status']!=status:raise ValueError('任务日志和归档PASS/FAIL不一致')
                chosen.add(entry['id']);task_runs.append(dict(run,source_batch=entry['id'],task_run_id=record['id']))
                source_manifest[entry['id']]=dict(task_run_id=record['id'],log=record['log'],vdb_test=record['vdb_test_archive'])
                if catalog is None:catalog=tracker.read_json(history/entry['catalog'])
            ordered=[(i,e) for i,e in enumerate(index['batches']) if e['id'] in chosen]
            positions=[i for i,e in ordered]
            if positions!=list(range(positions[0],positions[0]+len(positions))):raise ValueError('任务跨越其它回归，不允许改写历史先后关系')
            members=[dict(id=e['id'],content_hash=e['content_hash']) for i,e in ordered]
            run_by_batch={r['source_batch']:r for r in task_runs};task_runs=[run_by_batch[m['id']] for m in members]
            if len({r['id'] for r in task_runs})!=len(task_runs):raise ValueError('任务运行ID重复')
            last=tracker.read_json(history/ordered[-1][1]['file'])
            group=dict(id=task_id,label=label,fingerprint=fingerprint,created_at=last['created_at'],members=members)
            registry_path=history/'task_groups.json'
            registry=tracker.read_json(registry_path) if registry_path.exists() else dict(schema_version=1,groups=[])
            existing=next((g for g in registry['groups'] if g['id']==task_id),None)
            if existing is not None and existing!=group:raise ValueError('同ID任务分组内容改变')
            if existing is None:
                occupied={m['id'] for g in registry['groups'] for m in g['members']}
                if chosen & occupied:raise ValueError('运行已归入其它任务，拒绝重复计数')
                registry['groups'].append(group)
            archive=history/'tasks'/task_id
            batch=dict(schema_version=1,id=task_id,label=label,created_at=group['created_at'],state='complete',fingerprint=fingerprint,provenance=catalog['provenance'],source_batches=members,runs=task_runs)
            summary=tracker.summarize(catalog,task_runs)
            batch['summary']={k:v for k,v in summary.items() if k not in ['pass_counts','all_counts']}
            tracker.write_json(archive/'batch.json.gz',batch)
            tracker.write_json(archive/'members.json',dict(group=group,runs=source_manifest,manifest=str(Path(manifest).resolve()),manifest_sha256=digest_file(manifest)))
            tracker.write_json(registry_path,registry)
        result=rebuild(config)
    return dict(state='grouped',id=task_id,member_batches=len(members),runs=len(task_runs),status=dict(__import__('collections').Counter(r['status'] for r in task_runs)),archive=str(archive),report=result['output'])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--config', type=Path)
    commands = parser.add_subparsers(dest='command', required=True)
    p = commands.add_parser('compile')
    p.add_argument('--mode', required=True)
    p.add_argument('--fcov', required=True)
    p.add_argument('--executable')
    p = commands.add_parser('prepare')
    for name in ['mode','log','coverage-name','fcov']:
        p.add_argument('--'+name,required=True)
    p.add_argument('--defer',type=int,default=0)
    p = commands.add_parser('run')
    p.add_argument('--prepared', required=True)
    for name in ['mode', 'log', 'coverage-name', 'tc', 'ts', 'cfg', 'fcov']:
        p.add_argument('--' + name, required=True)
    p.add_argument('--seed', required=True)
    p.add_argument('--returncode', type=int, required=True)
    p.add_argument('--started-epoch', type=float, required=True)
    p.add_argument('--defer', type=int, default=0)
    commands.add_parser('retry')
    commands.add_parser('rebuild')
    p = commands.add_parser('import-manifest')
    p.add_argument('--manifest', required=True)
    p.add_argument('--batch-id', required=True)
    p = commands.add_parser('import-batch')
    p.add_argument('--catalog', required=True)
    p.add_argument('--batch', required=True)
    p.add_argument('--batch-id', required=True)
    p = commands.add_parser('group-task')
    p.add_argument('--manifest',required=True)
    p.add_argument('--task-id',required=True)
    p.add_argument('--label',required=True)
    args = parser.parse_args()
    try:
        config = load_config(args.config)
        if args.command == 'prepare':
            print(prepare_run(config,args))
            return 0
        if args.command == 'compile':
            result = record_compile(config, args.mode, args.fcov, args.executable)
        elif args.command == 'run':
            result = run_finished(config, args)
        elif args.command == 'import-manifest':
            result = import_manifest(config, args.manifest, args.batch_id)
        elif args.command == 'import-batch':
            result = import_batch(config, args.catalog, args.batch, args.batch_id)
        elif args.command == 'group-task':
            result=group_task(config,args.manifest,args.task_id,args.label)
        elif args.command == 'rebuild':
            result = rebuild(config)
        else:
            result = retry_pending(config, rebuild_report=True)
        if isinstance(result,dict) and result.get('state')=='published':
            result={k:result[k] for k in ['id','state','report']}
        print(json.dumps(result, ensure_ascii=False, separators=(',', ':')))
        return 0
    except Exception as exc:
        print('DTLB自动发布失败，保留已有报告和失败记录；已固化结果会自动重试：' + str(exc), file=sys.stderr)
        return 2


if __name__ == '__main__':
    sys.exit(main())

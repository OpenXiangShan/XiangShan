#!/usr/bin/env python3
"""使用本地假远端验证全局任务池，不连接EDA。"""
import copy
import csv
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

SCRIPTS = Path(__file__).resolve().parents[1]
SIM = SCRIPTS.parent / 'sim'
FIX = SCRIPTS / 'tests/fixtures'
ROOT = Path(tempfile.mkdtemp(prefix='task_pool_test.', dir=str(Path.home()/'.tmp')))
print('evidence:', ROOT, flush=True)
BIN = ROOT/'bin'; BIN.mkdir()
# The real RPC code executes locally, preserving process identity checks.
(BIN/'ssh').write_text('''#!/usr/bin/env bash
while [[ "$1" == -o ]]; do shift 2; done
shift
exec bash -c "$*"
''')
(BIN/'ssh').chmod(0o755)
# Inject local publication failures while preserving the normal remote protocol.
(BIN/'mv').write_text('''#!/usr/bin/env bash
set -euo pipefail
case "${POOL_TEST_CASE:-}" in
    owner_publish)
        if [[ "${*: -1}" == *.owners.tsv ]] && grep -q $'seed:1001\\t[^\\t]*\\tUNKNOWN\\tLAUNCHING' "${*: -2:1}" 2>/dev/null; then
            exit 1
        fi
        ;;
    commit_publish)
        if [[ "${*: -1}" == */monitor_failure.committed ]]; then exit 1; fi
        ;;
    finalized_publish)
        if [[ "${*: -1}" == */seed_1001.finalized ]]; then exit 1; fi
        ;;
esac
exec /usr/bin/mv "$@"
''')
(BIN/'mv').chmod(0o755)
# Only intercept the controller disk-stat subprocess; all other Python runs use the real interpreter.
import sys
(BIN/'python3').write_text("""#!/usr/bin/env python3_REAL
import os,sys,subprocess
from pathlib import Path
if len(sys.argv)==4 and sys.argv[1]=='-' and sys.argv[2]==os.environ.get('FAKE_SIM_DIR'):
    text=sys.stdin.read();scenario=os.environ.get('POOL_TEST_CASE')
    if scenario=='disk_query':sys.exit(1)
    if scenario=='disk_drain':
        marker=Path(os.environ['FAKE_EDA_STATE_DIR'])/'disk.first'
        if marker.exists():print(1)
        else:marker.write_text('1');print(10**15)
        sys.exit(0)
    result=subprocess.run([REAL,*sys.argv[1:]],input=text,text=True);sys.exit(result.returncode)
os.execv(REAL,[REAL,*sys.argv[1:]])
""".replace('/usr/bin/env python3_REAL',sys.executable).replace('REAL',repr(sys.executable)))
(BIN/'python3').chmod(0o755)
CFG = SCRIPTS.parent/'seq/plus_cfg'


def task(name, seeds, plus=()):
    return dict(task_id=name, tc='basicTest', ts='virtual_base_sequence', cfg='default',
                plus_file=str(CFG), seeds=seeds, plusargs=list(plus))


def keys(path):
    return dict(line.split('=',1) for line in path.read_text().splitlines() if '=' in line)


def run(name, tasks, jobs=2, case='pass', expected=0, extra=()):
    directory=ROOT/name; directory.mkdir(); state=directory/'state'; state.mkdir()
    manifest=directory/'input.json'; manifest.write_text(json.dumps(dict(schema_version=1,tasks=tasks)))
    output=directory/'out'; mode='fake_pool_{}_{}'.format(os.getpid(),name)
    env=dict(os.environ, PATH=str(BIN)+':'+os.environ['PATH'],
             TMPDIR=str(Path.home()/'.tmp'), EDA_REGRESSION_REMOTE_BOOTSTRAP=':',
             EDA_REGRESSION_REMOTE_ENTRY=str(FIX/'fake_pool_remote_entry.sh'),
             FAKE_EDA_SCENARIO='pool', FAKE_EDA_STATE_DIR=str(state),
             FAKE_EDA_OUTPUT_DIR=str(output), FAKE_SIM_DIR=str(SIM),
             POOL_TEST_CASE=case, POOL_LIMIT=str(jobs))
    cmd=[str(SCRIPTS/'run_eda_regression.sh'),'--task-manifest',str(manifest),
         '--mode',mode,'--output-dir',str(output),'--remote-host','fakehost',
         '--compile','--jobs',str(jobs),'--poll-interval','1','--probe-interval','1']+list(extra)
    with (directory/'controller.log').open('w') as log:
        result=subprocess.run(cmd,env=env,stdout=log,stderr=subprocess.STDOUT,timeout=240)
    assert result.returncode==expected,(name,result.returncode,directory/'controller.log')
    summary=keys(output/'summary.log')
    assert summary['remote_unknown_jobs']==('1' if case=='owner_publish' else '0'),(name,summary)
    with (output/'results.tsv').open() as f: rows=list(csv.DictReader(f,delimiter='\t'))
    assert len(rows)==sum(len(t['seeds']) for t in tasks)
    assert int(summary['peak_live'])<=jobs,(name,summary)
    print('PASS',name,summary,flush=True)
    return output,rows,state


# Refill B while A long tail is still active, with distinct overrides.
mixed=task('B',[1003,1004],['+MEMBLOCK_MAIN_TRANS_NUM=22'])
mixed['cfg']='tc_dispatch_real_smoke'
custom=ROOT/'custom_cfg';custom.mkdir()
(custom/'tc_dispatch_real_smoke.cfg').write_bytes((CFG/'tc_dispatch_real_smoke.cfg').read_bytes())
mixed['plus_file']=str(custom)
out,rows,state=run('fill',[task('A',[1001,1002],['+MEMBLOCK_MAIN_TRANS_NUM=11']),mixed],case='fill')
a=keys(out/'status/seed_1001.rc');b=keys(out/'status/seed_1003.ack')
assert int(b['started_epoch_ns'])<int(a['ended_epoch_ns'])
trace=list(csv.reader((state/'pool.trace').open(),delimiter='\t'))
assert all(('+MEMBLOCK_MAIN_TRANS_NUM=11' if r[0] in ('1001','1002') else '+MEMBLOCK_MAIN_TRANS_NUM=22') in r[4] for r in trace)
assert keys(out/'tasks/A/summary.log')['parent_result']=='PASS'
assert all(r[3]==('default' if r[0] in ('1001','1002') else 'tc_dispatch_real_smoke') for r in trace)
assert keys(out/'tasks/B/config.txt')['source_plus_file']==str(custom)

out,rows,state=run('stop',[task('A',[1001]),task('B',[1002]),task('C',[1003])],case='stop',expected=1)
assert rows[-1]['result_state']=='PENDING'
commit=keys(out/'monitor_failure.committed');term=keys(out/'signal_term.sent')
assert commit['task_id']=='A' and int(commit['committed_epoch_ns'])<int(term['sent_epoch_ns'])

out,rows,state=run('final',[task('A',[1001]),task('B',[1002])],jobs=1,case='final',expected=1)
assert rows[0]['result_state']=='FAIL' and rows[1]['result_state']=='PENDING'
assert (out/'monitor_failure.committed').exists()

out,rows,state=run('disk',[task('A',[1001,1002])],expected=1,extra=['--min-free-gib','1000000'])
assert all(r['result_state']=='PENDING' for r in rows)
assert keys(out/'dispatch_closed')['reason']=='DISK_LOW'
assert not (state/'pool.trace').exists()

out,rows,state=run('disk_query',[task('A',[1001,1002])],case='disk_query',expected=1,extra=['--min-free-gib','1'])
assert keys(out/'dispatch_closed')['reason']=='SPACE_QUERY_FAILED'
assert not (state/'pool.trace').exists()
out,rows,state=run('disk_drain',[task('A',[1001]),task('B',[1002]),task('C',[1003])],case='disk_drain',expected=1,extra=['--min-free-gib','1'])
assert [r['result_state'] for r in rows]==['PASS','PASS','PENDING']
assert not (out/'signal_term.sent').exists()

out,rows,state=run('two_errors',[task('A',[1001]),task('B',[1002]),task('C',[1003])],case='two_errors',expected=1)
assert rows[-1]['result_state']=='PENDING'
commit=keys(out/'monitor_failure.committed');term=keys(out/'signal_term.sent')
assert int(commit['committed_epoch_ns'])<int(term['sent_epoch_ns'])
assert commit['first_error_job'] in ('seed:1001','seed:1002')


for limit in (20,50):
    out,rows,state=run('barrier'+str(limit),[task('A',list(range(1001,1001+limit//2))),
                    task('B',list(range(1001+limit//2,1001+limit)))],jobs=limit,case='barrier')
    assert keys(out/'summary.log')['peak_live']==str(limit)
    assert all(r['result_state']=='PASS' for r in rows)
out,rows,state=run('owner_publish',[task('A',[1001]),task('B',[1002])],jobs=1,case='owner_publish',expected=1)
assert not (state/'pool.trace').exists()
assert rows[1]['result_state']=='PENDING'
assert keys(out/'summary.log')['record_infra_failure']=='1'
assert keys(out/'summary.log')['remote_unknown_jobs']=='1'

out,rows,state=run('finalized_publish',[task('A',[1001]),task('B',[1002])],jobs=1,case='finalized_publish',expected=1)
assert rows[1]['result_state']=='PENDING'
assert keys(out/'summary.log')['record_infra_failure']=='1'
assert not (out/'status/seed_1002.ack').exists()
out,rows,state=run('commit_publish',[task('A',[1001]),task('B',[1002])],jobs=1,case='commit_publish',expected=1)
assert rows[1]['result_state']=='PENDING'
assert keys(out/'summary.log')['record_infra_failure']=='1'
assert keys(out/'summary.log')['monitor_commit']=='FAILED'
assert not (out/'monitor_failure.committed').exists()
assert (out/'monitor_failure.uncommitted').exists()
mode=keys(out/'config.txt')['mode']
assert 'seed:1001' in (SIM/'.eda_regression/locks'/(mode+'.owners.tsv')).read_text()
print('ALL_POOL_TESTS_PASS',ROOT,flush=True)

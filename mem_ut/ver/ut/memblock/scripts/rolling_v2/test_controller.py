"""在临时目录用假 SSH、文件回执和 sleep 运行控制器，不调用 EDA 或真实编译器。"""
from pool import *
import shutil
import tempfile
import subprocess

def stub(path,text):
    path.write_text('#!/bin/bash\nset -eu\n'+text)
    path.chmod(0o700)

def exercise(case):
    with tempfile.TemporaryDirectory(prefix='mb-roll-fixture-',dir='/tmp') as td:
        tmp=Path(td)
        src=HERE.parents[1]
        module=tmp/MOD
        sim=module/'sim'
        scripts=module/'scripts'
        cfg=module/'seq/plus_cfg'
        for folder in (sim,scripts,cfg,tmp/'bin'):
            folder.mkdir(parents=True)
        for name in ['run_eda_regression.sh','freeze_eda_run_identity.py','prepare_eda_task_manifest.py','project_eda_task_results.py']:
            shutil.copy2(src/'scripts'/name,scripts/name)
        for name in ['tc_wave_learning4.cfg','default.cfg']:
            shutil.copy2(src/'seq/plus_cfg'/name,cfg/name)
        (module/"cfg").mkdir()
        mk=(src/'sim/Makefile').read_text()
        (sim/'Makefile').write_text(mk[mk.index('EFFECTIVE_PLUSARGS ='):mk.index('include ../cfg/verif/project_cfg.mk')]+mk[mk.index('eda_print_effective_plusargs:'):].split('\n\n')[0]+'\n')
        stub(tmp/'bin/ssh','''while [[ "$1" == -o ]]; do shift 2; done
[[ "$1" == fixture ]] || exit 100
shift
exec bash -c "$*"
''')
        stub(scripts/'eda01_entry.sh','exit 99\n')
        stub(tmp/'fixture.sh','''if [[ "$1" == compile ]]; then exec "$FAKE_COMPILE" "$@"; fi
shift
declare -A p=()
for kv in "$@"; do p["${kv%%=*}"]="${kv#*=}"; done
s=${p[seed]}
dir=$FAKE_SIM_DIR/${p[mode]}/log
mkdir -p "$dir"
log="$dir/tc=${p[tc]}_ts=${p[ts]}_cfg=${p[cfg]}_seed=${s}_rtl_${p[note]}.log"
echo start "$s" >> "$HOME/trace"
echo running > "$log"
if [[ "$s" == "$BAD" ]]; then
    sleep 1
    if [[ "$CASE" == final ]]; then
        echo "UVM_ERROR : 1" >> "$log"; exit 0
    fi
    echo "UVM_ERROR @ 1: [CHECK] dependency=vr stage=2" >> "$log"
    sleep 25
    exit 1
fi
if [[ "$s" == "$SLOW" ]]; then sleep 10; else sleep 0.3; fi
echo end "$s" >> "$HOME/trace"
printf 'TEST CASE PASSED\\nUVM Report Summary\\nUVM_ERROR : 0\\nUVM_FATAL : 0\\n' >> "$log"
''')
        rows=baseline()
        keys=[s for s in rows if group(rows[s])=='Q' and s not in GATES][:4]
        db=tmp/'ledger.sqlite'
        c=connect(db,True)
        init(c,{s:rows[s] for s in keys},time.time())
        (tmp/'tasks.json').write_text(json.dumps(manifest(tmp,set(keys))))
        (tmp/'sources.json').write_text(json.dumps([dict(path=str(p),sha256=digest(p)) for p in [scripts/'run_eda_regression.sh',HERE/'pool.py']]))
        out=tmp/'out'
        env=dict(HOME=str(tmp),PATH=str(tmp/'bin')+':/usr/bin:/bin',TMPDIR=str(tmp),LC_ALL='C',
            FAKE_EDA_STATE_DIR=str(tmp),FAKE_SIM_DIR=str(sim),CASE=case,FAKE_COMPILE=str(src/'scripts/tests/fixtures/fake_remote_entry.sh'),
            EDA_REGRESSION_REMOTE_BOOTSTRAP=':',EDA_REGRESSION_REMOTE_ENTRY=str(tmp/'fixture.sh'),BAD=keys[0],SLOW=keys[1],
            MB_ROLL_TOOL=str(HERE/'pool.py'),MB_ROLL_DB=str(db),MB_ROLL_ROLE='pool')
        mode='rm_dev_20261202_roll_fixture'
        if case=='legacy':
            mode='fixture_legacy'
            del env['MB_ROLL_DB']
        cmd=[str(scripts/'run_eda_regression.sh'),'--mode',mode,'--task-manifest',str(tmp/'tasks.json'),
            '--source-manifest',str(tmp/'sources.json'),'--output-dir',str(out),'--remote-host','fixture',
            '--jobs','2','--compile','--no-wave','--no-coverage','--no-fcov','--verbosity','UVM_NONE',
            '--monitor','--record','--poll-interval','1','--probe-interval','1','--min-free-gib','50']
        assert shutil.which('ssh',path=env['PATH'])==str(tmp/'bin/ssh')
        proc=subprocess.Popen(cmd,env=env,cwd=sim,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True)
        if case=='global':
            for _ in range(300):
                if proc.poll()!=None or (tmp/'trace').exists() and (tmp/'trace').read_text().count('start')>=2:
                    break
                time.sleep(.05)
            command(c,'stop',['RTL_REVIEW'],100*GIB)
        log=proc.communicate(timeout=75)[0]
        try:
            assert proc.returncode==1,proc.returncode
            summary=kv(out/'summary.log')
            trace=(tmp/'trace').read_text().splitlines()
            assert summary['remote_unknown_jobs']=='0' and int(summary['peak_active'])<=2,summary
            if case in ('global','legacy'):
                assert len(trace)==2 and summary['pending']=='2' and int(summary['aborted'])>=1,trace
            else:
                assert summary['pass']=='3' and summary['fail']=='1' and summary['aborted']=='0',summary
                assert trace.index('start '+keys[2])<trace.index('end '+keys[1]),trace
                assert sum(counts(c,'CHECK').values())==3 and sum(counts(c,'FAIL').values())==1
                assert (out/'monitor_failure.committed').exists()
                if case=='live':
                    sent=(out/'signal_term.sent').read_text()
                    assert 'seed:'+keys[0] in sent and keys[1] not in sent
            assert not counts(c,'RUN')
            if case!='legacy':
                from audit import audit
                from settle import settle
                (tmp/'out.controller.rc').write_text(str(proc.returncode))
                audit(c)
                # 模拟日志没有真实双 RM，必须拒绝信用。
                assert sum(counts(c,'REVIEW').values())==int(summary['pass'])
                checked=settle(c,out)
                assert checked['campaign']['cumulative_pass']==0
            print('PASS',case,[(k,summary[k]) for k in ['pass','fail','aborted','pending','peak_active']],trace,flush=True)
        except Exception:
            print(log[-2500:],flush=True)
            raise
        finally:
            c.close()

if __name__=='__main__':
    for name in sys.argv[1:] or ['live','final','global','legacy']:
        exercise(name)

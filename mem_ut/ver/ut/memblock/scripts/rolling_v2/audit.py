"""通过原始回执、参数和双 RM 结果核账。耗时的逐元素分析不持有调度锁。"""
from pool import (BASE,HERE,GATES,Path,Counter,connect,require,digest,read,kv,record,
                  runrow,receipt,identity,catalog,argument_hashes,json,sys,time,os,put)
from functools import lru_cache

sys.path.insert(0,str(HERE.parent))
EXPECTED=argument_hashes()
from summarize_dual_rm import analyze
from vector_element_feedback import report as element_report
BOOK=catalog()

@lru_cache(maxsize=8)
def verified(out):
    cfg,ident=identity(out)
    binary=Path(ident['sim_dir'])/ident['mode']/'exec/simv'
    require(digest(binary)==ident['simv_sha256'],'binary changed')
    return cfg,ident,binary

def inspect(out,seed):
    cfg,ident,binary=verified(out)
    row=BOOK[seed]
    run=cfg['run_id']
    state,dt,token=receipt(out,run,seed)
    require(state=='PASS','not a pass')
    rel=Path('tasks')/row['任务']/'effective_plusargs.txt'
    actual=out/rel if (out/rel).exists() else out/'effective_plusargs.txt'
    require(digest(actual)==EXPECTED[row['任务']],'parameters changed')
    args=actual.read_text().split()
    log=out/'status'/f'seed_{seed}.final.log'
    body=log.read_text()
    cmd=body.splitlines()[0].split()
    require(Path(cmd[1])==binary and '+ntb_random_seed='+seed in cmd and '+TEST_MODE='+cfg['mode'] in cmd
            and '+UVM_TIMEOUT=100000000' in cmd and '+UVM_VERBOSITY=UVM_NONE' in cmd,'command mismatch')
    require(Counter(a for a in cmd if a.startswith('+MEMBLOCK_'))==Counter(a for a in args if a.startswith('+MEMBLOCK_'))
            and set(args)<=set(cmd),'runtime overrides')
    info=analyze(body,int(row['主事务']),bool(int(row['检查点'])))
    data=dict(vector=int(info['scalar']['vector_consumed']),log_sha256=digest(log),element='OFF',
              seconds=dt,token=token,main=int(row['主事务']),args_sha256=digest(actual))
    if int(row['逐元素采样']):
        events=Path(ident['sim_dir'])/f'common_{seed}.events'
        data['element']='INCOMPLETE'
        try:
            with events.open('rb') as f:
                require(f.readline().split()[:3]==[b'V',b'1',seed.encode()],'trace identity')
                f.seek(max(0,events.stat().st_size-200))
                last=f.read().splitlines()[-1]
                require(last.startswith((b'END ',b'TRUNCATED ')),'trace footer')
            answer=element_report(events,log)
            require(answer['log_sha256']==data['log_sha256'],'event/log mismatch')
            data.update(element='INVALID' if last.startswith(b'TRUNCATED ') else answer['result'],
                        reason=answer.get('reason',''),footer=last.decode(),event_bytes=events.stat().st_size)
            archive=out/'rolling_elements'
            archive.mkdir(exist_ok=True)
            temp=archive/f'{seed}.{os.getpid()}.tmp'
            temp.write_text(json.dumps(answer,ensure_ascii=False)+'\n')
            temp.replace(archive/f'{seed}.json')
        except Exception as exc:
            data.update(element='INCOMPLETE',reason=repr(exc))
    return data

def credit(c,run,seed,result,gate=False):
    row=c.execute('SELECT * FROM job WHERE seed=?',(seed,)).fetchone()
    require(row and not row['invalid'] and result['main']==row['n'] and 0<=result['vector']<=row['n'],'volume')
    require((gate and row['state']=='GATE' and seed in GATES) or
            (not gate and row['state']=='CHECK' and row['run']==run),'duplicate or stale credit')
    require(c.execute("UPDATE job SET state='PASS',run=?,seconds=?,vec=?,first_done=1,completed=? WHERE seed=?",
                      (run,None if gate else result['seconds'],result['vector'],time.time(),seed)).rowcount==1,'credit')
    record(c,'CREDIT',run,seed,**result)
    if result['element'] not in ('OFF','CHECKED'):
        record(c,'SAMPLE_REVIEW',run,seed,element=result['element'])

def gate(c,seed,out,review):
    require(seed in GATES and review.strip() and 'diag' not in out.name and not out.parent.name.startswith('diag'),'original confirmation only')
    cfg,ident,_=verified(out)
    summary=kv(out/'summary.log')
    require((out.parent/(out.name+'.controller.rc')).read_text().strip()=='0' and summary['result']=='PASS'
            and summary['run_id']==cfg['run_id'] and summary['pass']==summary['planned']=='1'
            and all(summary[k]=='0' for k in ['infra','fail','incomplete','aborted','remote_unknown_jobs',
                                              'simv_changed','record_infra_failure','pending']),'confirmation incomplete')
    result=inspect(out,seed)
    run=cfg['run_id']
    c.execute('BEGIN IMMEDIATE')
    c.execute('INSERT INTO runs VALUES(?,?,?,?,?,0)',(run,str(out),ident['source_manifest_sha256'],cfg['run_identity_sha256'],'gate'))
    credit(c,run,seed,result,True)
    record(c,'GATE_REVIEW',run,seed,review=review)
    c.commit()

def audit(c):
    rows=c.execute("""SELECT job.seed,job.run,runs.output,runs.identity FROM job JOIN runs ON runs.id=job.run
                   WHERE job.state='CHECK' ORDER BY job.seq""").fetchall()
    for row in rows:
        out=Path(row['output'])
        run,seed=row['run'],row['seed']
        try:
            require(digest(out/'run_identity.json')==row['identity'] and kv(out/'config.txt')['run_id']==run,'run changed')
            result=inspect(out,seed)
        except Exception as exc:
            c.execute('BEGIN IMMEDIATE')
            if c.execute("UPDATE job SET state='REVIEW' WHERE seed=? AND run=? AND state='CHECK'",(seed,run)).rowcount:
                record(c,'AUDIT_REVIEW',run,seed,reason=repr(exc))
            c.commit()
            continue
        c.execute('BEGIN IMMEDIATE')
        if c.execute("SELECT 1 FROM job WHERE seed=? AND state='CHECK' AND run=?",(seed,run)).fetchone():
            credit(c,run,seed,result)
        c.commit()
    return len(rows)

if __name__=='__main__':
    os.umask(0o077)
    db,op,*args=sys.argv[1:]
    c=connect(db)
    if op=='gate':
        gate(c,args[0],Path(args[1]).resolve(),args[2])
    elif op=='once':
        print(audit(c))
    elif op=='watch':
        while True:
            audit(c)
            time.sleep(10)
    else:
        raise ValueError(op)

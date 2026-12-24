"""逐版本结算。部分退出时保留通过证据和未投放清单，绝不把失败批次计为整体通过。"""
from pool import (Path,kv,runrow,connect,receipt,report,identity,digest,require,
                  Counter,csv,json,sys,read)

def settle(c,out):
    cfg,ident=identity(out)
    run=cfg['run_id']
    r=runrow(c,run)
    summary=kv(out/'summary.log')
    rc=int(Path(str(out)+'.controller.rc').read_text())
    require(summary['run_id']==run and (rc==0)==(summary['result']=='PASS'),'result identity')
    require(r['identity']==digest(out/'run_identity.json') and r['output']==str(out),'run mismatch')
    require(digest(Path(ident['sim_dir'])/cfg['mode']/'exec/simv')==ident['simv_sha256'],'simv changed')
    require(all(summary[k]=='0' for k in ('simv_changed','record_infra_failure','remote_unknown_jobs')),'unsettled controller')
    require(max(int(summary[k]) for k in ('peak_live','peak_active'))<=int(cfg['jobs'])<=50,'slots')
    eligible={r[0] for r in c.execute('SELECT seed FROM eligible WHERE run=?',(run,))}
    history={(r['seed'],r['event']):json.loads(r['info']) for r in c.execute('SELECT * FROM history WHERE run=?',(run,))}
    with (out/'results.tsv').open() as f:
        rows=list(csv.DictReader(f,delimiter='\t'))
    tasks={str(s):t for t in read(out/'task_manifest.json')['tasks'] for s in t['seeds']}
    require(len(rows)==len(eligible) and {r['seed'] for r in rows}==eligible==set(tasks),'manifest mismatch')
    states=Counter()
    for row in rows:
        seed=row['seed']
        require(all(row[k]==tasks[seed][k] for k in ('task_id','tc','ts','cfg')),'wrong task')
        state=row['result_state']
        states[state]+=1
        if state=='PENDING':
            require((seed,'CLAIM') not in history,'unresolved claim')
            continue
        actual,_,token=receipt(out,run,seed)
        require(state==actual and history[seed,'FINISH']['token']==token,'wrong receipt')
        if state=='PASS' and (seed,'CREDIT') in history:
            require(row['rc']==row['uvm_count']=='0' and digest(out/'status'/f'seed_{seed}.final.log')==history[seed,'CREDIT']['log_sha256'],'credit mismatch')
        elif state=='PASS':
            require((seed,'AUDIT_REVIEW') in history or history[seed,'FINISH']['state']=='REVIEW'
                    or (seed,'INVALIDATE') in history,'unaudited pass')
    require(all(states[k]==int(summary[k.lower()]) for k in ['PASS','FAIL','INFRA','ABORTED','INCOMPLETE','PENDING']),'summary mismatch')
    result=dict(run_id=run,controller_rc=rc,counts=states,campaign=report(c))
    return result

if __name__=='__main__':
    out=Path(sys.argv[2]).resolve()
    obj=settle(connect(sys.argv[1]),out)
    (out/'rolling.settlement.json').write_text(json.dumps(obj,indent=2,ensure_ascii=False)+'\n')
    print(obj['run_id'],obj['counts'],'remaining',obj['campaign']['remaining'])

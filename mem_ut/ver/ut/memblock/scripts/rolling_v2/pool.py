"""亿级回归共用台账。所有变更在短事务内完成，仿真和日志分析均在事务外。"""
import csv
import hashlib
import json
import os
import re
import sqlite3
import sys
import time
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
BASE = HERE.parents[6]
PLAN = HERE/'plan'
MOD = Path('XiangShan/mem_ut/ver/ut/memblock')
TARGET = ['队列压力','地址复用','向量形式','重叠与掩码','翻译故障']
INITIAL = dict(zip(['Q','A','V','M','F','T','R','C','L','U'], [10,6,6,6,6,4,4,4,2,2]))
GATES = {'450170355','1018005333'}
GIB = 1 << 30

def require(ok, msg):
    if not ok:
        raise ValueError(msg)

def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def read(path):
    return json.loads(path.read_text())

def kv(path):
    return dict(line.split('=',1) for line in path.read_text().splitlines() if '=' in line)

def group(row):
    kind = row['分组']
    return 'QAVMF'[TARGET.index(row['目标'])] if kind.startswith('V') else kind

def catalog():
    require(digest(PLAN/'seeds13575.csv') == 'f56353c32d59631bca29b4d306d73030d3efeb6590e0a7eb96491c1744495a78', 'seed book changed')
    require(digest(PLAN/'tasks.json') == '53ff0a23c238d78cc8b326113146aa4e74f458bb327b73c977a01c0855e60a32', 'task book changed')
    with (PLAN/'seeds13575.csv').open(encoding='utf-8-sig') as f:
        return {r['seed']:r for r in csv.DictReader(f)}

def baseline():
    book = catalog()
    require(len(book) == 13575 and GATES <= book.keys(), 'seed conservation')
    require(sum(int(row['主事务']) for row in book.values()) == 100000000, 'volume')
    return book

def argument_hashes():
    path = PLAN/'effective_sha256.json'
    require(digest(path) == "2deee0d31d5a34a96ca84477777a553d6de482bea7d28f9b51c6e7b1da3362c6", 'argument reference changed')
    return read(path)

def manifest(root, seeds):
    selected = []
    for task in read(PLAN/'tasks.json')['tasks']:
        task['seeds'] = [s for s in task['seeds'] if str(s) in seeds]
        if task['seeds']:
            task['plus_file'] = str(root/MOD/'seq/plus_cfg')
            selected.append(task)
    require(sum(len(t['seeds']) for t in selected)==len(seeds)>0, 'manifest membership')
    return dict(schema_version=1,tasks=selected)

def connect(db, new=False):
    db = Path(db).resolve()
    require(new or db.is_file(), 'missing ledger')
    if new:
        db.touch(exist_ok=False, mode=0o600)
    c = sqlite3.connect(db,timeout=30,isolation_level=None)
    c.row_factory = sqlite3.Row
    c.execute('pragma synchronous=FULL')
    return c

def init(c, rows, now):
    c.executescript("""
    CREATE TABLE job(seed TEXT PRIMARY KEY,seq INT UNIQUE,g TEXT,task TEXT,cfg TEXT,n INT,sample INT,
                     state TEXT,run TEXT,seconds REAL,vec INT,completed REAL,first_done INT DEFAULT 0,invalid INT DEFAULT 0);
    CREATE INDEX dispatch ON job(state,g,seq);
    CREATE TABLE runs(id TEXT PRIMARY KEY,output TEXT UNIQUE,version TEXT,identity TEXT,role TEXT,open INT);
    CREATE TABLE eligible(run TEXT,seed TEXT,PRIMARY KEY(run,seed));
    CREATE TABLE history(t REAL,event TEXT,run TEXT,seed TEXT,info TEXT);
    CREATE TABLE holds(version TEXT,cfg TEXT,PRIMARY KEY(version,cfg));
    CREATE TABLE faults(version TEXT,sig TEXT,seed TEXT,cfg TEXT,PRIMARY KEY(version,sig,seed));
    CREATE TABLE quota(g TEXT PRIMARY KEY,n INT);
    CREATE TABLE ctl(k TEXT PRIMARY KEY,v TEXT);
    BEGIN IMMEDIATE;
    """)
    c.executemany('INSERT INTO job(seed,seq,g,task,cfg,n,sample,state) VALUES(?,?,?,?,?,?,?,?)',
        [(s,int(r['顺序']),group(r),r['任务'],r['配置'],int(r['主事务']),int(r['逐元素采样']),
          'GATE' if s in GATES else 'READY') for s,r in rows.items()])
    c.executemany('INSERT INTO quota VALUES(?,?)',INITIAL.items())
    for k,v in dict(stop='',hour=now,window=now,count=0,fails=0,blind='',reserve=0).items():
        put(c,k,v)
    put(c,'prior',json.dumps(dict(cumulative_pass=0,main=0,vector=0)))
    c.commit()

def get(c,k):
    return c.execute('SELECT v FROM ctl WHERE k=?',(k,)).fetchone()[0]

def put(c,k,v):
    c.execute('INSERT OR REPLACE INTO ctl VALUES(?,?)',(k,str(v)))

def record(c,event,run='',seed='',**info):
    c.execute('INSERT INTO history VALUES(?,?,?,?,?)',(time.time(),event,run,seed,json.dumps(info,ensure_ascii=False)))

def counts(c,state):
    return Counter(dict(c.execute('SELECT g,count(*) FROM job WHERE state=? GROUP BY g',(state,))))

def report(c):
    states = [dict(r) for r in c.execute("""SELECT g,state,count(*) cases,sum(n) main,sum(vec) vector,
        round(sum(seconds)/3600,3) slot_hours FROM job GROUP BY g,state ORDER BY g,state""")]
    total=c.execute("SELECT count(*),coalesce(sum(n),0),coalesce(sum(vec),0) FROM job WHERE state='PASS'").fetchone()
    return dict(cumulative_pass=total[0],remaining=c.execute('SELECT count(*) FROM job').fetchone()[0]-total[0],main=total[1],vector=total[2],
        prior_pass=0,prior_main=0,prior_vector=0,states=states,
        quota=dict(c.execute('SELECT * FROM quota')),holds=[list(r) for r in c.execute('SELECT * FROM holds')],
        control=dict(c.execute('SELECT * FROM ctl')),active=sum(counts(c,'RUN').values()))

def adjust(c):
    """按剩余槽小时分配，缺样本时保留原目标。只变更后续补位。"""
    old = dict(c.execute('SELECT * FROM quota'))
    left = counts(c,'READY') + counts(c,'RUN')
    weights = {}
    for g in old:
        sample = [r[0] for r in c.execute("""SELECT seconds FROM job WHERE state='PASS' AND g=?
            AND seconds>0 ORDER BY completed DESC LIMIT 50""",(g,))]
        if len(sample)>=5 and left[g]:
            weights[g] = left[g]*sum(sample)/len(sample)
    if not weights:
        return
    q = old.copy()
    # 每次配对转移一个槽，保证总数不变，保留小组的投放机会。
    while True:
        moves = [(weights[b]/(q[b]+1)-weights[a]/q[a],a,b)
                 for a in weights for b in weights if a!=b and q[a]>max(1,old[a]-5)
                 and q[b]<old[b]+5 and (b!='Q' or q[b]<40)
                 and not (a in ('T','R') and b not in ('T','R') and q['T']+q['R']<=4)]
        if not moves or max(moves)[0]<=0:
            break
        _,a,b = max(moves)
        q[a]-=1
        q[b]+=1
    c.executemany('UPDATE quota SET n=? WHERE g=?',[(v,k) for k,v in q.items()])
    record(c,'QUOTA',before=old,after=q,work_seconds=weights)

def tick(c,now,free):
    if free<50*GIB and not get(c,'stop'):
        put(c,'stop','DISK_LOW')
        record(c,'GLOBAL_STOP',free=free)
    if now-float(get(c,'hour'))>=3600:
        adjust(c)
        snap=report(c)
        totals={k:snap[k] for k in ('cumulative_pass','main','vector')}
        last=json.loads(get(c,'prior'))
        record(c,'HOURLY',snapshot=snap,free=free,delta={k:v-last[k] for k,v in totals.items()})
        put(c,'prior',json.dumps(totals))
        put(c,'hour',now)
    if int(get(c,'count'))>=200 or now-float(get(c,'window'))>=3600:
        record(c,'REVIEW',cases=int(get(c,'count')),failures=int(get(c,'fails')),snapshot=report(c))
        put(c,'window',now)
        put(c,'count',0)
        put(c,'fails',0)

def runrow(c,run):
    r=c.execute('SELECT * FROM runs WHERE id=?',(run,)).fetchone()
    require(r is not None,'unregistered controller')
    return r

def choose(c,run,free):
    r=runrow(c,run)
    if get(c,'stop'):
        return 'STOP'
    if not r['open']:
        return 'DRAIN'
    live = counts(c,'RUN')
    reserve=int(get(c,'reserve'))
    repairs=c.execute("SELECT count(*) FROM job JOIN runs ON job.run=runs.id WHERE state='RUN' AND role='repair'").fetchone()[0]
    if sum(live.values())>=50 or (r['role']=='pool' and sum(live.values())-repairs>=50-reserve):
        return 'WAIT'
    # 预留当前采样写入和日志余量，硬下限另由控制器检查。
    if free < 50*GIB + (sum(live.values())+1)*(GIB//4):
        return 'WAIT'
    q=dict(c.execute('SELECT * FROM quota'))
    if r['role']=='repair':
        if repairs>=4:
            return 'WAIT'
        q=dict.fromkeys(q,1)
        q['B']=1
    if r['role']=='blind':
        if get(c,'blind')!=r['version']:
            return 'DRAIN'
        q={'B':20}
    source='RETRY' if r['role']=='repair' else 'READY'
    ready={}
    for g in q:
        first=c.execute("""SELECT seed,seq FROM job j WHERE state=? AND g=?
            AND EXISTS(SELECT 1 FROM eligible WHERE run=? AND seed=j.seed)
            AND NOT EXISTS(SELECT 1 FROM holds WHERE version=? AND cfg=j.cfg)
            ORDER BY seq LIMIT 1""",(source,g,run,r['version'])).fetchone()
        if first:
            ready[g]=first
    if not ready:
        return 'DRAIN'
    if 'Q' in ready and len(ready)>1 and live['Q']>=40:
        del ready['Q']
    if r['role']=='pool' and live['T']+live['R']<4 and {'T','R'}&ready.keys() and sum(live.values())>=46:
        ready={k:v for k,v in ready.items() if k in ('T','R')}
    g=min(ready,key=lambda k:(live[k]/q[k],ready[k]['seq']))
    seed=ready[g]['seed']
    require(c.execute("UPDATE job SET state='RUN',run=?,seconds=NULL,invalid=0 WHERE seed=? AND state=?",(run,seed,source)).rowcount==1,'duplicate')
    record(c,'CLAIM',run,seed,group=g,active=sum(live.values())+1)
    return seed

def fault(c,run,seed,sig):
    job=c.execute('SELECT * FROM job WHERE run=? AND seed=?',(run,seed)).fetchone()
    require(job and job['state'] in ('RUN','FAIL','REVIEW'), 'unknown fault')
    version=runrow(c,run)['version']
    record(c,'FAULT',run,seed,signature=sig)
    if not sig:
        return
    c.execute('INSERT OR IGNORE INTO faults VALUES(?,?,?,?)',(version,sig,seed,job['cfg']))
    rows=c.execute('SELECT cfg FROM faults WHERE version=? AND sig=?',(version,sig)).fetchall()
    if len(rows)>=3:
        for cfg in set(r[0] for r in rows):
            if c.execute('INSERT OR IGNORE INTO holds VALUES(?,?)',(version,cfg)).rowcount:
                record(c,'ISOLATE',run,seed,signature=sig,cfg=cfg)

def signature(line):
    """只自动合并有明确检查点和依赖字段的错误。纯超时交给人工补证。"""
    tag=re.search(r'\[([A-Za-z0-9_:.-]+)\]',line)
    fields=re.findall(r'\b(lane|channel|stage|dependency|check|cause|path|op|stop2|type|reason)=([A-Za-z0-9_.:-]+)',line)
    keys=dict(fields)
    if not tag or not keys.keys() & {'dependency','cause','path','reason'}:
        return ''
    msg=line[tag.end():].strip().split('=',1)[0][:100]
    return json.dumps([tag[1],msg,sorted(fields)],ensure_ascii=False)

def finish(c,run,seed,state,seconds,**details):
    row=c.execute("SELECT * FROM job WHERE run=? AND seed=? AND state='RUN'",(run,seed)).fetchone()
    require(row and state in ('CHECK','FAIL','INFRA','ABORTED','INCOMPLETE'), 'unknown or duplicate receipt')
    if row['invalid']:
        state='REVIEW'
    if state in ('CHECK','FAIL') and not row['first_done']:
        put(c,'count',int(get(c,'count'))+1)
        if state=='FAIL':
            put(c,'fails',int(get(c,'fails'))+1)
            if get(c,'fails')=='5':
                record(c,'REVIEW_EARLY',run,seed)
    c.execute("UPDATE job SET state=?,seconds=?,first_done=max(first_done,?) WHERE seed=?",
              (state,seconds,int(state in ('CHECK','FAIL')),seed))
    record(c,'FINISH',run,seed,state=state,seconds=seconds,**details)
    if state in ('INFRA','INCOMPLETE'):
        c.execute("UPDATE runs SET open=0 WHERE id=?",(run,))

def identity(out):
    cfg=kv(out/'config.txt')
    ident=read(out/'run_identity.json')
    require(digest(out/'run_identity.json')==cfg['run_identity_sha256'] and
            ident['source_manifest_sha256']==digest(out/'run_source_manifest.json') and
            ident['mode']==cfg['mode'] and ident['sim_dir']==cfg['sim_dir'] and
            ident['output_dir']==str(out),'run identity')
    settings=dict(wave='0',coverage='0',fcov='off',monitor='1',record='1',verbosity='UVM_NONE',
                  error_limit='1',timeout_ns='100000000',min_free_gib='50')
    require(all(cfg[k]==v for k,v in settings.items()),'settings')
    return cfg,ident

def attach(c,run,out,role):
    catalog()
    require(not get(c,'stop') and role in ('pool','repair','blind'),'blocked or invalid role')
    require(not c.execute("SELECT 1 FROM job WHERE state='GATE' LIMIT 1").fetchone(),'two original confirmations required')
    cfg,ident=identity(out)
    require(cfg['run_id']==run and cfg['mode'].startswith('rm_dev_20261202_roll_') and
            0<int(cfg['jobs'])<= (4 if role=='repair' else 50),'run settings')
    root=Path(cfg['sim_dir']).parents[5]
    require(root/MOD/'sim'==Path(cfg['sim_dir']),'simulation root')
    tasks=read(out/'task_manifest.json')
    seeds=[str(s) for t in tasks['tasks'] for s in t['seeds']]
    require(len(seeds)==len(set(seeds)) and tasks==manifest(root,set(seeds)),'original task mismatch')
    expected=argument_hashes()
    for t in tasks['tasks']:
        rel=Path('tasks')/t['task_id']/'effective_plusargs.txt'
        require(digest(out/rel)==expected[t['task_id']],'frozen arguments changed')
    version=ident['source_manifest_sha256']
    if role=='blind':
        require(get(c,'blind')==version and not c.execute("SELECT 1 FROM job WHERE g!='B' AND state!='PASS'").fetchone(),'blind lock')
    if role=='repair':
        require(not c.execute("SELECT 1 FROM runs WHERE open=1 AND role='repair'").fetchone(),'drain prior repair controller')
    if role=='pool':
        require(not c.execute("SELECT 1 FROM runs WHERE open=1 AND role='pool'").fetchone(),'drain prior pool first')
    for t in tasks['tasks']:
        for seed in t['seeds']:
            if '+vec_element_trace=1' in t['plusargs']:
                require(not (Path(cfg['sim_dir'])/f'common_{seed}.events').exists(),'archive prior events before reuse')
    c.execute('INSERT INTO runs VALUES(?,?,?,?,?,1)',(run,str(out),version,cfg['run_identity_sha256'],role))
    c.executemany('INSERT INTO eligible VALUES(?,?)',[(run,s) for s in seeds])
    n=c.execute("""SELECT count(*) FROM eligible e JOIN job j ON j.seed=e.seed
        WHERE e.run=? AND j.state=? AND (?='repair' OR (j.g='B')=?)""",(run,'RETRY' if role=='repair' else 'READY',role,role=='blind')).fetchone()[0]
    require(n==len(seeds),'manifest contains reserved, failed, passed or sealed seed')
    record(c,'ATTACH',run,version=version,binary=ident['simv_sha256'],manifest=digest(out/'task_manifest.json'),role=role)

def receipt(out,run,seed):
    prefix=out/'status'/('seed_'+seed)
    meta,ack,rc=[kv(prefix.with_suffix('.'+suffix)) for suffix in ('finalized','ack','rc')]
    require(meta['remote_phase']=='EXIT_CONFIRMED' and meta['job_id']==ack['job_id']==rc['job_id']=='seed:'+seed and
            ack['token']==rc['token'] and rc['token'].startswith(run+'_seed_'+seed+'_') and
            ack['pgid']==rc['pgid']==ack['sid']==ack['pid'] and ack['end']=='ACK_END' and rc['end']=='RC_END' and
            ack['protocol']==rc['protocol']=='EDA_REGRESSION_JOB_V1','exit ownership')
    dt=(int(rc['ended_epoch_ns'])-int(ack['started_epoch_ns']))/1e9
    require(dt>=0 and (meta['result_state']!='PASS' or rc['rc']=='0'),'exit result')
    return meta['result_state'],dt,rc['token']

def plan(c,root,role):
    require(not get(c,'stop') and not counts(c,'GATE'),'pending confirmations or global stop')
    require(role in ('pool','repair','blind'),'role')
    if role=='blind':
        require(get(c,'blind') and not c.execute("SELECT 1 FROM job WHERE g!='B' AND state!='PASS'").fetchone(),'sealed')
    eligible={r[0] for r in c.execute("SELECT seed FROM job WHERE state=? AND (?='repair' OR (g='B')=?)",
              ('RETRY' if role=='repair' else 'READY',role,role=='blind'))}
    return manifest(root,eligible)

def command(c,op,args,free):
    now=time.time()
    if op=='status':
        return json.dumps(report(c),ensure_ascii=False,indent=2)
    if op=='events':
        return '\n'.join(json.dumps(dict(r),ensure_ascii=False) for r in c.execute('SELECT rowid,* FROM history WHERE rowid>? ORDER BY rowid',(int(args[0]),)))
    if op=='plan':
        root,role,target=args
        data=plan(c,Path(root).resolve(),role)
        with Path(target).open('x') as f:
            json.dump(data,f,ensure_ascii=False,indent=2)
        return str(sum(len(t['seeds']) for t in data['tasks']))
    if op=='attach':
        run,out,role=args
        attach(c,run,Path(out).resolve(),role)
    elif op in ('next','tick'):
        run=args[0]
        tick(c,now,free)
        if get(c,'stop'):
            return 'STOP'
        if op=='next':
            return choose(c,run,free)
        return 'OK' if runrow(c,run)['open'] else 'DRAIN'
    elif op=='finish':
        run,seed=args
        out=Path(runrow(c,run)['output'])
        state,dt,token=receipt(out,run,seed)
        finish(c,run,seed,'CHECK' if state=='PASS' else state,dt,token=token)
        tick(c,now,free)
    elif op=='trigger':
        run,seed,line=args
        fault(c,run,seed,signature(line))
    elif op=='classify':
        run,seed,reason=args
        require(len(reason.strip())>=8,'include checkpoint and dependency')
        fault(c,run,seed,reason)
    elif op=='drain':
        runrow(c,args[0])
        c.execute("UPDATE runs SET open=0 WHERE id=?",(args[0],))
        record(c,'DRAIN',args[0])
    elif op=='stop':
        require(args[0].strip(),'reason')
        put(c,'stop',args[0])
        record(c,'GLOBAL_STOP',reason=args[0])
    elif op=='resume':
        require(get(c,'stop') and args[0].strip() and not counts(c,'RUN') and free>=50*GIB,'unresolved stop')
        require(not c.execute("SELECT 1 FROM runs WHERE open=1").fetchone(),'controllers still open')
        record(c,'RESUME',previous=get(c,'stop'),review=args[0])
        put(c,'stop','')
    elif op=='reserve':
        require(0<=int(args[0])<=4,'reserve limit')
        put(c,'reserve',int(args[0]))
        record(c,'RESERVE',slots=int(args[0]))
    elif op=='seal':
        require(re.fullmatch('[0-9a-f]{64}',args[0]) and not c.execute("SELECT 1 FROM job WHERE g!='B' AND state!='PASS'").fetchone(),'unfinished normal cases')
        put(c,'blind',args[0])
        record(c,'SEAL',version=args[0])
    elif op in ('retry','invalidate'):
        reason,*seeds=args
        require(reason.strip() and seeds,'document impact and seeds')
        for seed in seeds:
            job=c.execute('SELECT * FROM job WHERE seed=?',(seed,)).fetchone()
            require(job and job['state']!='GATE','unknown or gated seed')
            if op=='invalidate':
                require(job['state'] in ('PASS','CHECK','RUN'),'not creditable')
                c.execute("UPDATE job SET invalid=1,vec=NULL,state=CASE WHEN state='RUN' THEN state ELSE 'REVIEW' END WHERE seed=?",(seed,))
                put(c,'blind','')
            else:
                require(job['state'] in ('FAIL','ABORTED','REVIEW','INCOMPLETE','INFRA'),'retry not allowed')
                c.execute("UPDATE job SET state='RETRY' WHERE seed=?",(seed,))
            record(c,op.upper(),job['run'],seed,reason=reason)
    else:
        raise ValueError('unknown command')
    return 'OK'

def main():
    os.umask(0o077)
    db,op,*args=sys.argv[1:]
    c=connect(db,new=op=='init')
    if op=='init':
        init(c,baseline(),time.time())
        return
    free=os.statvfs(Path(db).resolve().parent)
    c.execute('BEGIN IMMEDIATE')
    result=command(c,op,args,free.f_bavail*free.f_frsize)
    c.commit()
    print(result)

if __name__=='__main__':
    main()

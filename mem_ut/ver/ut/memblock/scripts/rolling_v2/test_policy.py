"""真实清单、临时台账、合成回执，绝不调用启动入口。"""
import tempfile
import unittest
import concurrent.futures
from pool import *
from audit import credit,inspect,gate

FREE=500*GIB
ROWS=baseline()
ROOT=BASE

class Policy(unittest.TestCase):
    def setUp(self):
        temp=tempfile.TemporaryDirectory(dir='/tmp')
        self.addCleanup(temp.cleanup)
        self.db=Path(temp.name)/'pool'
        self.c=connect(self.db,True)
        self.addCleanup(self.c.close)
        init(self.c,ROWS,100)
        self.c.execute('BEGIN IMMEDIATE')

    def add(self,run='v1',role='pool',group_list=None):
        c=self.c
        c.execute('INSERT INTO runs VALUES(?,?,?,?,?,1)',(run,run,run,run,role))
        c.executemany('INSERT INTO eligible VALUES(?,?)',((run,s) for s,r in ROWS.items()
            if group(r) in (group_list or INITIAL)))
    def pick(self,run='v1'):
        return choose(self.c,run,FREE)

    def test_seed_conservation_and_gates(self):
        c=self.c
        self.assertEqual(report(c)['remaining'],13575)
        self.assertEqual(sum(counts(c,'GATE').values()),2)
        with self.assertRaises(ValueError):
            plan(c,ROOT,'pool')
        with self.assertRaises((ValueError,FileNotFoundError)):
            gate(c,'450170355',self.db.parent/'missing','reject failing pair')
        for s in GATES:
            credit(c,'fake',s,dict(main=10000,seconds=1,vector=5000,element='OFF'),True)
        with self.assertRaises(ValueError):
            plan(c,ROOT,'blind')
        jobs=plan(c,ROOT,'pool')
        seeds=[str(s) for t in jobs['tasks'] for s in t['seeds']]
        self.assertEqual(len(set(seeds)),13553)
        self.assertEqual(sum(int(ROWS[s]['主事务']) for s in seeds),99580000)
        self.assertFalse(set(seeds)&GATES)
        c.execute("UPDATE job SET state='PASS' WHERE g!='B'")
        command(c,'seal',['a'*64],FREE)
        self.assertEqual([str(s) for t in plan(c,ROOT,'blind')['tasks'] for s in t['seeds']],list(ROWS)[-20:])
        self.add('blind','blind',['B'])
        self.assertEqual(self.pick('blind'),'DRAIN')
        c.execute("UPDATE runs SET version=? WHERE id='blind'",('a'*64,))
        self.assertEqual([self.pick('blind') for _ in range(20)],list(ROWS)[-20:])

    def test_full_pool_refill(self):
        self.add()
        seeds=[self.pick() for _ in range(50)]
        self.assertEqual(counts(self.c,'RUN'),INITIAL)
        self.assertEqual(self.pick(),'WAIT')
        finish(self.c,'v1',seeds[0],'FAIL',100)
        self.assertNotIn(self.pick(),seeds)
        self.assertEqual(counts(self.c,'RUN'),INITIAL)
        with self.assertRaises(ValueError):
            finish(self.c,'v1',seeds[0],'FAIL',1)

    def test_concurrent_restart(self):
        self.add()
        self.c.commit()
        def reserve(_):
            c=connect(self.db)
            try:
                c.execute('BEGIN IMMEDIATE')
                s=choose(c,'v1',FREE)
                c.commit()
                return s
            finally:
                c.close()
        with concurrent.futures.ThreadPoolExecutor(10) as workers:
            picked=list(workers.map(reserve,range(65)))
        self.assertEqual(picked.count('WAIT'),15)
        self.assertEqual(len(set(picked)),51)
        self.assertEqual(self.pick(),'WAIT')
        command(self.c,'drain',['v1'],FREE)
        self.add('v2')
        self.assertEqual(self.pick('v1'),'DRAIN')
        self.assertEqual(self.pick('v2'),'WAIT')
        finish(self.c,'v1',next(s for s in picked if s!='WAIT'),'FAIL',10)
        self.assertNotIn(self.pick('v2'),picked)

    def test_isolation_and_windows(self):
        c=self.c
        self.add(group_list=['Q','T'])
        self.assertEqual(signature('[VEC] lane=1 ready timeout'),'')
        signature1=signature('[VEC] lane=1 dependency=store cause=wait')
        self.assertTrue(signature1)
        for _ in range(5):
            s=self.pick()
            fault(c,'v1',s,signature1)
            fault(c,'v1',s,signature1)
            finish(c,'v1',s,'FAIL',30)
        self.assertEqual(c.execute("SELECT count(*) FROM history WHERE event='REVIEW_EARLY'").fetchone()[0],1)
        self.assertEqual(c.execute('SELECT count(*) FROM faults').fetchone()[0],5)
        holds={r[0] for r in c.execute('SELECT cfg FROM holds')}
        self.assertTrue(holds)
        self.assertNotIn(ROWS[self.pick()]['配置'],holds)
        tick(c,3700,FREE)
        self.assertEqual(get(c,'count'),'0')
        self.assertEqual(get(c,'fails'),'0')
        self.assertEqual(c.execute("SELECT count(*) FROM history WHERE event='HOURLY'").fetchone()[0],1)

    def test_200_and_adaptive(self):
        c=self.c
        self.add()
        for i in range(200):
            s=self.pick()
            dt=9000 if group(ROWS[s])=='Q' else 500
            finish(c,'v1',s,'CHECK',dt)
            credit(c,'v1',s,dict(main=int(ROWS[s]['主事务']),vector=50,seconds=dt,element='OFF'))
            tick(c,101+i,FREE)
        self.assertEqual(get(c,'count'),'0')
        self.assertEqual(c.execute("SELECT count(*) FROM history WHERE event='REVIEW'").fetchone()[0],1)
        tick(c,3701,FREE)
        updated=dict(c.execute('SELECT * FROM quota'))
        self.assertEqual(updated['Q'],15)
        self.assertEqual(sum(updated.values()),50)
        self.assertTrue(all(abs(v-INITIAL[k])<=5 for k,v in updated.items()))
        self.assertEqual(report(c)['cumulative_pass'],200)

    def test_repair_count_and_credit(self):
        c=self.c
        self.add()
        failed=[self.pick() for _ in range(5)]
        for s in failed:
            finish(c,'v1',s,'FAIL',100)
        command(c,'retry',['fixed',*failed],FREE)
        command(c,'reserve',['4'],FREE)
        self.add('v2','repair')
        for _ in range(46):
            self.assertNotIn(self.pick(),failed)
        self.assertEqual(self.pick(),'WAIT')
        repairs=[self.pick('v2') for _ in range(4)]
        self.assertEqual(len(set(repairs)&set(failed)),4)
        self.assertEqual(self.pick('v2'),'WAIT')
        s=repairs[0]
        finish(c,'v2',s,'CHECK',100)
        item=dict(vector=1,main=int(ROWS[s]['主事务']),seconds=100,element='INVALID')
        credit(c,'v2',s,item)
        with self.assertRaises(ValueError):
            credit(c,'v2',s,item)
        self.assertEqual(get(c,'count'),'5')
        self.assertEqual(report(c)['cumulative_pass'],1)
        command(c,'invalidate',['changed checker',s,repairs[1]],FREE)
        finish(c,'v2',repairs[1],'CHECK',10)
        self.assertEqual(report(c)['cumulative_pass'],0)
        self.assertEqual(sum(counts(c,'REVIEW').values()),2)

    def test_disk_and_manual_stop(self):
        self.add()
        self.assertEqual(choose(self.c,'v1',50*GIB),'WAIT')
        tick(self.c,102,49*GIB)
        self.assertEqual(self.pick(),'STOP')
        with self.assertRaises(ValueError):
            command(self.c,'resume',['no review'],FREE)
        command(self.c,'drain',['v1'],FREE)
        command(self.c,'resume',['safe'],FREE)
        self.assertEqual(get(self.c,'stop'),'')
        command(self.c,'stop',['RTL_REVIEW'],FREE)
        self.assertEqual(self.pick(),'STOP')

    def test_frozen_arguments(self):
        refs=argument_hashes()
        tasks=manifest(ROOT,set(ROWS))['tasks']
        self.assertEqual(len(tasks),558)
        self.assertEqual(set(refs),{t['task_id'] for t in tasks})
        for t in tasks:
            override={x.split('=')[0] for x in t['plusargs'] if '=' in x}
            cfg=HERE.parents[1]/'seq/plus_cfg'/(t['cfg']+'.cfg')
            args=[x.split()[0] for x in cfg.read_text().splitlines()
                  if re.match(r'^\s*\+[A-Za-z0-9_]+=',x) and x.split('=')[0].strip() not in override]
            raw=' '.join(args+t['plusargs'])+'\n'
            self.assertEqual(hashlib.sha256(raw.encode()).hexdigest(),refs[t['task_id']])

    def test_missing_and_wrong_rc(self):
        out=self.db.parent
        (out/'status').mkdir()
        p=out/'status/seed_42'
        with self.assertRaises(FileNotFoundError):
            receipt(out,'x','42')
        for k in ('finalized','ack','rc'):
            p.with_suffix('.'+k).write_text('job_id=seed:42\nremote_phase=EXIT_CONFIRMED\ntoken=wrong\n')
        with self.assertRaises(ValueError):
            receipt(out,'x','42')

if __name__=='__main__':
    unittest.main(verbosity=2)

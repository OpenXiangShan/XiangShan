#!/usr/bin/env python3
"""使用独立临时fixture验证PASS认证与删除拒绝边界，不接触真实仿真。"""
import csv
import importlib.util
import json
import os
from pathlib import Path
import tempfile
import time
import unittest

spec=importlib.util.spec_from_file_location('cleanup',Path(__file__).resolve().parents[1]/'eda_pass_cleanup.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)


class CleanupTest(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory(prefix='pass_cleanup_test.',dir=str(Path.home()/'.tmp'))
        self.root=Path(self.tmp.name);self.sim=self.root/'sim';self.out=self.root/'out';self.mode='new_pool_mode'
        self.lock=self.sim/'.eda_regression/locks';self.lock.mkdir(parents=True)
        (self.lock/(self.mode+'.owners.tsv')).write_text('job_id\ttoken\tpgid\n')
        self.task=self.out/'tasks/A';self.task.mkdir(parents=True)
        for folder in ('status','launcher'):(self.out/folder).mkdir()
        (self.sim/self.mode/'log').mkdir(parents=True);(self.sim/self.mode/'exec').mkdir()
        self.bin=self.sim/self.mode/'exec/simv';self.bin.write_text('fake-simv')
        self.source=self.root/'source';self.source.write_text('frozen source')
        self.sources=self.root/'sources.json';self.sources.write_text(json.dumps([dict(path=str(self.source),sha256=m.digest(self.source))]))
        (self.out/'config.txt').write_text('mode='+self.mode+'\nnote=unit\n')
        summary=dict(result='PASS',planned='1',**{'pass':'1'},**{k:'0' for k in ('fail','infra','incomplete','aborted','pending','remote_unknown_jobs','remaining','not_run','record_infra_failure','simv_changed')})
        (self.out/'summary.log').write_text(''.join(k+'='+v+'\n' for k,v in summary.items()))
        self.final=self.out/'status/seed_1.final.log';self.final.write_text('TEST_PASS\nUVM_ERROR : 0\nUVM_FATAL : 0\n$finish\nEND_CHECK PASS\n')
        for name,text in {'seed_1.ack':'protocol=EDA_REGRESSION_JOB_V1\njob_id=seed:1\ntoken=unit\npid=123\nsid=123\npgid=123\nstarted_epoch_ns=1\nend=ACK_END\n',
            'seed_1.rc':'protocol=EDA_REGRESSION_JOB_V1\njob_id=seed:1\ntoken=unit\npgid=123\nended_epoch_ns=2\nrc=0\nend=RC_END\n',
            'seed_1.finalized':'result_state=PASS\nremote_phase=EXIT_CONFIRMED\njob_id=seed:1\n','1.state':'state=PASS\n'}.items():
            (self.out/'status'/name).write_text(text)
        self.raw=self.sim/self.mode/'log/tc=basicTest_ts=vseq_cfg=default_seed=1_rtl_unit.log';self.raw.write_bytes(self.final.read_bytes())
        (self.out/'launcher/seed_1.log').write_text('launcher')
        (self.task/'frozen_plus_cfg').mkdir();frozen=self.task/'frozen_plus_cfg/default.cfg';frozen.write_text('+X=1')
        (self.task/'config.txt').write_text('task_id=A\nmode='+self.mode+'\ntc=basicTest\nts=vseq\ncfg=default\ncfg_sha256='+m.digest(frozen)+'\nfrozen_cfg='+str(frozen)+'\neffective_plusargs=1\nuser_plusargs=\n')
        for name in ('seeds.txt','effective_plusargs.txt'):(self.task/name).write_text('1\n')
        (self.task/'user_plusargs.txt').write_text('')
        (self.out/'task_manifest.json').write_text(json.dumps(dict(schema_version=1,tasks=[dict(task_id='A',tc='basicTest',ts='vseq',cfg='default',seeds=[1],plusargs=[])])))
        with (self.out/'results.tsv').open('w') as f:
            fields=['seed','result_state','remote_phase','rc','uvm_count','log','reason','task_id','tc','ts','cfg']
            w=csv.DictWriter(f,fieldnames=fields,delimiter='\t');w.writeheader();w.writerow(dict(zip(fields,['1','PASS','EXIT_CONFIRMED','0','0',str(self.final),'','A','basicTest','vseq','default'])))
        self.release=self.root/'release.json';self.manifest=self.root/'cleanup.json';self.review=self.root/'review.json';self.receipt=self.root/'receipt.jsonl'
        self.data=dict(schema_version=1,output_dir=str(self.out),sim_dir=str(self.sim),mode=self.mode,
            source_manifest=str(self.sources),source_manifest_sha256=m.digest(self.sources),simv_sha256=m.digest(self.bin),protected_seeds=[],protected_paths=[])
        self.run_identity=self.out/'run_identity.json'
        self.run_identity.write_text(json.dumps(dict(schema_version=1,sim_dir=str(self.sim),output_dir=str(self.out),mode=self.mode,
            source_manifest_sha256=m.digest(self.sources),simv_sha256=m.digest(self.bin),frozen_epoch_ns=time.time_ns())))
        with (self.out/'config.txt').open('a') as f:
            f.write('sim_dir='+str(self.sim)+'\nrun_identity_sha256='+m.digest(self.run_identity)+'\n')
        started=time.time_ns()+10000000000
        ack=self.out/'status/seed_1.ack';ack.write_text(ack.read_text().replace('started_epoch_ns=1','started_epoch_ns='+str(started)))
        rc=self.out/'status/seed_1.rc';rc.write_text(rc.read_text().replace('ended_epoch_ns=2','ended_epoch_ns='+str(started+1)))
        os.utime(self.run_identity,ns=(ack.stat().st_atime_ns,ack.stat().st_mtime_ns-1))
        self.save_release()

    def save_release(self):self.release.write_text(json.dumps(self.data))
    def tearDown(self):self.tmp.cleanup()
    def prepare(self):m.prepare(self.release,self.manifest)
    def approve(self):
        self.review.write_text(json.dumps(dict(result='CLEANUP_REVIEW_PASS',reviewer='independent-unit-fixture',manifest_sha256=m.digest(self.manifest),helper_sha256=m.digest(Path(m.__file__)),release_sha256=m.digest(self.release))))

    def test_exact_three_and_verify(self):
        self.prepare();self.assertEqual(len(m.load(self.manifest)['entries']),3);self.approve()
        m.apply(self.manifest,self.review,self.receipt);self.assertFalse(self.final.exists())
        self.assertEqual(m.verify(self.manifest,self.review,self.receipt)['status'],'COMPLETE')
        self.source.write_text('later coding');self.bin.write_text('later compile')
        self.assertEqual(m.verify(self.manifest,self.review,self.receipt)['status'],'COMPLETE')
        self.assertTrue((self.out/'status/seed_1.ack').exists())

    def test_raw_final_conflict(self):
        self.raw.write_text('UVM_ERROR @ 2: raw fault\n')
        with self.assertRaises(ValueError):self.prepare()

    def test_ack_frame_identity(self):
        p=self.out/'status/seed_1.ack';p.write_text(p.read_text().replace('pid=123','pid=999'))
        with self.assertRaises(ValueError):self.prepare()

    def test_manifest_seed_cfg_and_endcheck(self):
        for path, replacement in [(self.task/'seeds.txt','2\n'),(self.out/'task_manifest.json','{}'),
                                  (self.task/'config.txt','bad'),(self.final,'TEST_PASS\nUVM_ERROR : 0\nUVM_FATAL : 0\n$finish\nEND_CHECK FAIL\n')]:
            original=path.read_text();path.write_text(replacement)
            with self.assertRaises((ValueError,KeyError)):self.prepare()
            path.write_text(original)

    def test_replace_before_rename_preserves_file(self):
        original=m.os.rename
        def replace(source,target):
            Path(source).unlink();Path(source).write_text('unreviewed replacement')
            original(source,target)
        item=m.identity(self.raw)
        from unittest.mock import patch
        with patch.object(m.os,'rename',replace):
            with self.assertRaises(ValueError):m.unlink_verified(item)
        self.assertEqual(self.raw.read_text(),'unreviewed replacement')

    def test_missing_incomplete_audit_and_effective(self):
        for marker in ('','END_CHECK INCOMPLETE\n'):
            original=self.final.read_text();self.final.write_text(original.replace('END_CHECK PASS\n',marker));self.raw.write_bytes(self.final.read_bytes())
            with self.assertRaises(ValueError):self.prepare()
            self.final.write_text(original);self.raw.write_bytes(self.final.read_bytes())
        (self.task/'effective_plusargs.txt').write_text('different')
        with self.assertRaises(ValueError):self.prepare()

    def test_review_required(self):
        self.prepare();self.review.write_text('{}')
        with self.assertRaises(ValueError):m.apply(self.manifest,self.review,self.receipt)
        self.assertTrue(self.final.exists())

    def test_trigger_rejects_pass(self):
        monitor=self.out/'monitor';monitor.mkdir()
        (monitor/'1.trigger').write_text('seed=1\ntoken=unit\ncount=1\n')
        with self.assertRaises(ValueError):self.prepare()

    def test_wrong_sim_directory_and_new_build(self):
        original=self.data.copy()
        self.data['sim_dir']=str(self.root/'other_sim');self.save_release()
        with self.assertRaises(ValueError):self.prepare()
        self.data=original;self.source.write_text('new source');self.bin.write_text('new binary')
        self.sources.write_text(json.dumps([dict(path=str(self.source),sha256=m.digest(self.source))]))
        self.data['source_manifest_sha256']=m.digest(self.sources);self.data['simv_sha256']=m.digest(self.bin);self.save_release()
        with self.assertRaises(ValueError):self.prepare()

    def test_old_run_without_identity_rejected(self):
        self.run_identity.unlink()
        with self.assertRaises((ValueError,OSError)):self.prepare()

    def test_identity_created_after_ack_rejected(self):
        ack=self.out/'status/seed_1.ack'
        os.utime(self.run_identity,ns=(ack.stat().st_atime_ns,ack.stat().st_mtime_ns+1))
        with self.assertRaises(ValueError):self.prepare()

    def rebind_run(self, **values):
        """修改人工身份并重绑原config，保留同NFS域的mtime边界。"""
        stamp=self.run_identity.stat().st_mtime_ns
        run=m.load(self.run_identity);run.update(values)
        self.run_identity.write_text(json.dumps(run))
        cfg=self.out/'config.txt';data=m.keys(cfg);data['run_identity_sha256']=m.digest(self.run_identity)
        cfg.write_text(''.join(k+'='+v+'\n' for k,v in data.items()))
        os.utime(self.run_identity,ns=(stamp,stamp))

    def test_local_frozen_before_remote_ack(self):
        start=int(m.keys(self.out/'status/seed_1.ack')['started_epoch_ns'])
        self.rebind_run(frozen_epoch_ns=start-600_000_000_000)
        self.prepare();self.assertEqual(len(m.load(self.manifest)['certificates']),1)

    def test_local_frozen_after_remote_ack(self):
        start=int(m.keys(self.out/'status/seed_1.ack')['started_epoch_ns'])
        self.rebind_run(frozen_epoch_ns=start+600_000_000_000)
        self.prepare();self.assertEqual(len(m.load(self.manifest)['certificates']),1)

    def test_frozen_invalid_values(self):
        for value in (None,False,True,'1',1.0,[],{},0,-1):
            with self.subTest(frozen=value):
                self.rebind_run(frozen_epoch_ns=value)
                with self.assertRaisesRegex(ValueError,'原运行冻结身份无效'):self.prepare()

    def test_nfs_identity_before_ack_1ns(self):
        stamp=(self.out/'status/seed_1.ack').stat().st_mtime_ns-1
        os.utime(self.run_identity,ns=(stamp,stamp))
        self.prepare();self.assertEqual(len(m.load(self.manifest)['certificates']),1)

    def test_nfs_identity_equal_ack(self):
        stamp=(self.out/'status/seed_1.ack').stat().st_mtime_ns
        os.utime(self.run_identity,ns=(stamp,stamp))
        self.prepare();self.assertEqual(len(m.load(self.manifest)['certificates']),1)

    def test_remote_rc_equal_ack(self):
        ack=m.keys(self.out/'status/seed_1.ack');rc=self.out/'status/seed_1.rc'
        rc.write_text(rc.read_text().replace('ended_epoch_ns='+m.keys(rc)['ended_epoch_ns'],
                                           'ended_epoch_ns='+ack['started_epoch_ns']))
        self.prepare();self.assertEqual(len(m.load(self.manifest)['certificates']),1)

    def test_remote_rc_before_ack_1ns(self):
        start=int(m.keys(self.out/'status/seed_1.ack')['started_epoch_ns']);rc=self.out/'status/seed_1.rc'
        rc.write_text(rc.read_text().replace('ended_epoch_ns='+m.keys(rc)['ended_epoch_ns'],
                                           'ended_epoch_ns='+str(start-1)))
        with self.assertRaisesRegex(ValueError,'协议未正常完成'):self.prepare()

    def test_protocol_truncation_matrix(self):
        for suffix,terminal,field in (('.ack','ACK_END','started_epoch_ns'),('.rc','RC_END','ended_epoch_ns')):
            path=self.out/('status/seed_1'+suffix);original=path.read_text()
            variants=dict(missing_end=original.replace('end='+terminal+'\n',''),partial_end=original[:-5],
                          missing_time=''.join(l+'\n' for l in original.splitlines() if not l.startswith(field+'=')))
            for kind,text in variants.items():
                with self.subTest(frame=suffix,kind=kind):
                    path.write_text(text)
                    with self.assertRaises((ValueError,KeyError)):self.prepare()
                    path.write_text(original)

    def test_protocol_identity_mismatch_matrix(self):
        for suffix,field,value in (('.rc','protocol','wrong'),('.rc','job_id','seed:2'),
                                   ('.rc','token','wrong'),('.rc','pgid','124'),
                                   ('.ack','pid','124'),('.ack','sid','124')):
            with self.subTest(frame=suffix,field=field):
                path=self.out/('status/seed_1'+suffix);original=path.read_text()
                path.write_text(original.replace(field+'='+m.keys(path)[field]+'\n',field+'='+value+'\n'))
                with self.assertRaisesRegex(ValueError,'ACK/RC身份不匹配|协议未正常完成'):self.prepare()
                path.write_text(original)

    def test_run_identity_binding_mismatch_matrix(self):
        original=m.load(self.run_identity)
        for field,value in (('mode','wrong'),('sim_dir',str(self.root/'wrong_sim')),
                             ('output_dir',str(self.root/'wrong_out')),
                             ('source_manifest_sha256','0'*64),('simv_sha256','0'*64)):
            with self.subTest(field=field):
                self.rebind_run(**dict(original,**{field:value}))
                with self.assertRaisesRegex(ValueError,'release与原运行构建身份不匹配'):self.prepare()

    def test_config_identity_sha_mismatch(self):
        cfg=self.out/'config.txt';cfg.write_text(cfg.read_text().replace(m.digest(self.run_identity),'0'*64))
        with self.assertRaisesRegex(ValueError,'缺少原运行冻结身份或摘要不符'):self.prepare()

    def test_real_vseq_completion_retained(self):
        ts='memblock_dispatch_real_smoke_vseq'
        pool=m.load(self.out/'task_manifest.json');pool['tasks'][0]['ts']=ts
        (self.out/'task_manifest.json').write_text(json.dumps(pool))
        cfg=self.task/'config.txt';cfg.write_text(cfg.read_text().replace('ts=vseq','ts='+ts))
        results=self.out/'results.tsv';results.write_text(results.read_text().replace('\tvseq\t','\t'+ts+'\t'))
        marker='UVM_INFO fixture.sv(1) @ 1: fixture ['+ts+'] real dispatch smoke virtual sequence completed'
        self.final.write_text(self.final.read_text().replace('END_CHECK PASS',marker))
        raw=self.raw.with_name(self.raw.name.replace('ts=vseq','ts='+ts));self.raw.rename(raw);self.raw=raw
        self.raw.write_bytes(self.final.read_bytes())
        self.prepare()
        self.assertIn(marker,m.load(self.manifest)['certificates'][0]['end_checks'])

    def test_new_unknown_owner_stops_partial_delete(self):
        self.prepare();self.approve()
        original=m.unlink_verified;calls=[]
        def remove(item):
            original(item);calls.append(item['path'])
            (self.lock/(self.mode+'.quarantine.tsv')).write_text('new unknown owner\n')
        from unittest.mock import patch
        with patch.object(m,'unlink_verified',remove):
            with self.assertRaises(ValueError):m.apply(self.manifest,self.review,self.receipt)
        self.assertEqual(len(calls),1)
        records=[json.loads(l) for l in self.receipt.read_text().splitlines()]
        self.assertEqual(records[-1]['type'],'DELETED')
        self.assertTrue(self.final.exists())

    def test_changed_file(self):
        self.prepare();self.approve();self.raw.write_text('changed')
        with self.assertRaises(ValueError):m.apply(self.manifest,self.review,self.receipt)
        self.assertTrue(self.final.exists())

    def test_nonpass_global(self):
        for state in ('FAIL','ABORTED','INFRA','INCOMPLETE','PENDING'):
            with self.subTest(state=state):
                p=self.out/'results.tsv';s=p.read_text();p.write_text(s.replace('\tPASS\t','\t'+state+'\t'))
                with self.assertRaises(ValueError):self.prepare()
                p.write_text(s)

    def test_active_unknown(self):
        p=self.lock/(self.mode+'.owners.tsv');p.write_text('job_id\ttoken\nseed:1\tunit\n')
        with self.assertRaises(ValueError):self.prepare()

    def test_symlink(self):
        other=self.root/'other';self.raw.rename(other);self.raw.symlink_to(other)
        with self.assertRaises(ValueError):self.prepare()

    def test_protected_seed_and_path(self):
        self.data['protected_seeds']=[1];self.save_release();self.prepare()
        self.assertEqual(m.load(self.manifest)['entries'],[])
        self.manifest.unlink();self.data['protected_seeds']=[];self.data['protected_paths']=[str(self.raw.parent)];self.save_release()
        with self.assertRaises(ValueError):self.prepare()

    def test_source_mode_and_stop(self):
        self.source.write_text('changed')
        with self.assertRaises(ValueError):self.prepare()
        self.source.write_text('frozen source');self.data['mode']='other';self.save_release()
        with self.assertRaises((ValueError,OSError)):self.prepare()
        self.data['mode']=self.mode;self.save_release();self.prepare();self.approve()
        (self.out/'monitor_failure.committed').write_text('new failure')
        with self.assertRaises(ValueError):m.apply(self.manifest,self.review,self.receipt)
        self.assertTrue(self.final.exists())

    def test_missing_without_receipt_and_partial(self):
        self.prepare();self.approve();data=m.load(self.manifest)
        # Valid partial receipt only claims the exact one removed path.
        entry=data['entries'][0];Path(entry['path']).unlink()
        self.receipt.write_text(json.dumps(dict(type='HEADER',manifest_sha256=m.digest(self.manifest),review_sha256=m.digest(self.review)))+'\n'+json.dumps(dict(type='DELETED',**entry))+'\n')
        self.assertEqual(m.verify(self.manifest,self.review,self.receipt)['status'],'PARTIAL')
        self.final.unlink()
        with self.assertRaises((ValueError,OSError)):m.verify(self.manifest,self.review,self.receipt)
        with self.receipt.open('a') as f:f.write(json.dumps(dict(type='COMPLETE',deleted=1))+'\n')
        with self.assertRaises((ValueError,OSError)):m.verify(self.manifest,self.review,self.receipt)


if __name__=='__main__':unittest.main()

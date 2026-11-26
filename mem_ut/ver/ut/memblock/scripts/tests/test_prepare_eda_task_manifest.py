#!/usr/bin/env python3
"""验证输入拒绝发生在远端操作及规范输出发布之前。"""
import copy
import importlib.util
import json
from pathlib import Path
import tempfile
import unittest

spec = importlib.util.spec_from_file_location('manifest', Path(__file__).resolve().parents[1]/'prepare_eda_task_manifest.py')
m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)


class ManifestTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='manifest_test.', dir=str(Path.home()/'.tmp'))
        self.root = Path(self.tmp.name)
        (self.root/'cfg').mkdir()
        self.data = {'schema_version':1,'tasks':[{'task_id':'A','tc':'basicTest','ts':'virtual_base_sequence',
            'cfg':'default','plus_file':'cfg','seeds':[1,2],'plusargs':['+VALUE=1']}]}
        self.source = self.root/'input.json'; self.output = self.root/'out'

    def tearDown(self):
        self.tmp.cleanup()

    def reject(self, data):
        self.source.write_text(json.dumps(data))
        with self.assertRaises((ValueError, OSError)):
            m.prepare(self.source, self.output)
        self.assertFalse((self.output/'tasks').exists())
        self.assertFalse((self.output/'tasks.tsv').exists())
        self.assertFalse((self.output/'task_manifest.json').exists())

    def test_valid_and_relative_path(self):
        self.source.write_text(json.dumps(self.data)); m.prepare(self.source,self.output)
        actual=json.loads((self.output/'task_manifest.json').read_text())
        self.assertEqual(actual['tasks'][0]['plus_file'],str(self.root/'cfg'))
        self.assertEqual((self.output/'tasks/A/seeds.txt').read_text(),'1\n2\n')
        with self.assertRaises(ValueError):m.prepare(self.source,self.output)

    def test_bad_seed(self):
        for seed in (True, False, 1.0, 0, -1, 2147483647, '1'):
            with self.subTest(seed=seed):
                d=copy.deepcopy(self.data);d['tasks'][0]['seeds']=[seed];self.reject(d)

    def test_duplicate_global_seed(self):
        d=copy.deepcopy(self.data);d['tasks'].append(copy.deepcopy(d['tasks'][0]));d['tasks'][1]['task_id']='B';self.reject(d)

    def test_duplicate_seed_local(self):
        d=copy.deepcopy(self.data);d['tasks'][0]['seeds']=[1,1];self.reject(d)

    def test_bad_shapes(self):
        for data in ([],{}, {'schema_version':True,'tasks':[]},{'schema_version':1,'tasks':[]}):
            with self.subTest(data=data):self.reject(data)
        for field in ('task_id','plusargs','seeds'):
            d=copy.deepcopy(self.data);del d['tasks'][0][field];self.reject(d)
        d=copy.deepcopy(self.data);d['tasks'][0]['extra']=1;self.reject(d)

    def test_names_paths(self):
        for key, value in (('task_id','.'),('task_id','..'),('task_id','../x'),('tc','a\tb'),
                           ('plus_file','cfg\n'),('plus_file','missing')):
            d=copy.deepcopy(self.data);d['tasks'][0][key]=value;self.reject(d)
        d=copy.deepcopy(self.data);d['tasks'].append(copy.deepcopy(d['tasks'][0]));d['tasks'][1]['seeds']=[3];self.reject(d)

    def test_plusarg(self):
        for args in (['+VALUE=1','+VALUE=2'],['+UVM_TESTNAME=x'],['+X=$(id)'],['+X=a=b'],['+X='],[True]):
            d=copy.deepcopy(self.data);d['tasks'][0]['plusargs']=args;self.reject(d)

    def test_duplicate_json_key(self):
        self.source.write_text('{"schema_version":1,"schema_version":1,"tasks":[]}')
        with self.assertRaises(ValueError):m.prepare(self.source,self.output)
        self.assertFalse(self.output.exists())

    def test_no_shell_execution(self):
        directory=self.root/'cfg$(touch MALICIOUS)';directory.mkdir()
        d=copy.deepcopy(self.data);d['tasks'][0]['plus_file']=str(directory)
        self.source.write_text(json.dumps(d));m.prepare(self.source,self.output)
        self.assertFalse((self.root/'MALICIOUS').exists())


if __name__=='__main__':unittest.main()

#!/usr/bin/env python3
"""运行身份冻结的软件边界测试，不连接EDA或修改真实产物。"""
import errno
import hashlib
import importlib.util
import json
from pathlib import Path
import tempfile
import unittest
from unittest import mock

spec = importlib.util.spec_from_file_location('freeze_identity', Path(__file__).resolve().parents[1]/'freeze_eda_run_identity.py')
m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)


class FreezeIdentityTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='run_identity_test.', dir=str(Path.home()/'.tmp'))
        self.root = Path(self.tmp.name); self.sim = self.root/'sim'; self.output = self.root/'out'; self.output.mkdir()
        self.mode = 'unit'; self.binary = self.sim/self.mode/'exec/simv'; self.binary.parent.mkdir(parents=True)
        self.binary.write_text('#!/bin/sh\nexit 0\n'); self.binary.chmod(0o755)
        self.source = self.root/'source.sv'; self.source.write_text('module test; endmodule\n')
        self.manifest = self.root/'source.json'
        self.manifest.write_text(json.dumps([dict(path=str(self.source), sha256=m.sha(self.source)[0])]))
        self.fingerprint = self.binary.with_name('.eda_compile_fingerprint'); self.save_fingerprint()

    def tearDown(self):
        self.tmp.cleanup()

    def save_fingerprint(self):
        digest, info = m.sha(self.binary)
        value = '{}:{}:{}:{}:{}'.format(info.st_dev, info.st_ino, info.st_size, info.st_mtime_ns//10**9, info.st_ctime_ns//10**9)
        self.fingerprint.write_text('mode='+self.mode+'\nsimv='+str(self.binary)+'\nsha256='+digest+'\nidentity='+value+'\n')

    def freeze(self):
        return m.freeze(self.manifest, self.sim, self.output, self.mode)

    def test_normal_exact_binding(self):
        result = self.freeze(); identity = self.output/'run_identity.json'
        self.assertEqual(result, hashlib.sha256(identity.read_bytes()).hexdigest())
        data = json.loads(identity.read_bytes())
        self.assertEqual(data['source_manifest_sha256'], hashlib.sha256(self.manifest.read_bytes()).hexdigest())
        self.assertEqual(data['simv_sha256'], m.sha(self.binary)[0])
        self.assertEqual((self.output/'run_source_manifest.json').read_bytes(), self.manifest.read_bytes())
        self.assertEqual(identity.stat().st_nlink, 1)
        with self.assertRaises(ValueError): self.freeze()

    def test_remote_nfs_device_number_differs(self):
        text = self.fingerprint.read_text()
        prefix, value = text.rsplit('identity=', 1)
        fields = value.strip().split(':'); fields[0] = str(int(fields[0])+123)
        self.fingerprint.write_text(prefix+'identity='+':'.join(fields)+'\n')
        self.freeze()

    def test_nfs_staging_cleanup_retries(self):
        remove = Path.rmdir
        attempts = 0

        def retry_once(path):
            nonlocal attempts
            attempts += 1
            if attempts == 1:
                raise OSError(errno.ENOTEMPTY, "NFS staging directory busy")
            return remove(path)

        with mock.patch.object(Path, "rmdir", retry_once):
            self.freeze()
        self.assertEqual(attempts, 2)
        self.assertEqual((self.output/'run_identity.json').stat().st_nlink, 1)

    def test_failed_staging_cleanup_rolls_back_identity(self):
        with mock.patch.object(Path, "rmdir", side_effect=OSError(errno.ENOTEMPTY, "NFS staging directory busy")), \
             mock.patch.object(m.time, "monotonic", side_effect=[1, 7]):
            with self.assertRaises(OSError):
                self.freeze()
        self.assertFalse((self.output/'run_identity.json').exists())
        self.assertFalse((self.output/'run_source_manifest.json').exists())

    def test_wrong_inode_rejected(self):
        text = self.fingerprint.read_text()
        prefix, value = text.rsplit('identity=', 1)
        fields = value.strip().split(':'); fields[1] = str(int(fields[1])+1)
        self.fingerprint.write_text(prefix+'identity='+':'.join(fields)+'\n')
        with self.assertRaises(ValueError): self.freeze()

    def test_noncanonical_raw_path_rejected(self):
        valid = json.loads(self.manifest.read_text())
        for extra in ('/./', '//'):
            value = [dict(valid[0], path=str(self.source.parent)+extra+self.source.name)]
            self.manifest.write_text(json.dumps(value))
            with self.assertRaises(ValueError): self.freeze()

    def test_source_change(self):
        self.source.write_text('changed')
        with self.assertRaises(ValueError): self.freeze()
        self.assertFalse((self.output/'run_identity.json').exists())

    def test_simv_and_fingerprint_mismatch(self):
        self.binary.write_text('changed')
        with self.assertRaises(ValueError): self.freeze()
        self.save_fingerprint(); self.binary.chmod(0o644)
        with self.assertRaises(ValueError): self.freeze()

    def test_started_seed_rejected(self):
        status = self.output/'status'; status.mkdir()
        for suffix in ('.ack', '.rc', '.finalized'):
            path = status/('seed_1'+suffix); path.write_text('present')
            with self.assertRaises(ValueError): self.freeze()
            path.unlink()

    def test_invalid_manifest(self):
        valid = json.loads(self.manifest.read_text())
        for value in ([], {}, valid*2, [dict(path='relative',sha256='a'*64)], [dict(path=str(self.source),sha256='bad')]):
            self.manifest.write_text(json.dumps(value))
            with self.assertRaises((ValueError,OSError)): self.freeze()
        self.manifest.write_text('[{"path":"a","path":"b","sha256":"x"}]')
        with self.assertRaises(ValueError): self.freeze()

    def test_symlink_source_and_existing_identity(self):
        real = self.root/'real'; self.source.rename(real); self.source.symlink_to(real)
        with self.assertRaises(ValueError): self.freeze()
        self.source.unlink(); real.rename(self.source)
        (self.output/'run_identity.json').write_text('old')
        with self.assertRaises(ValueError): self.freeze()
        self.assertEqual((self.output/'run_identity.json').read_text(), 'old')


if __name__ == '__main__':
    unittest.main()

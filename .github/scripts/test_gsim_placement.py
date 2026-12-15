#!/usr/bin/env python3
"""Synthetic topology regressions; no EMU build, affinity changes, or CPU leases."""
import contextlib
import hashlib
import json
import io
import shlex
from argparse import Namespace
import tempfile
from pathlib import Path
import unittest
from unittest.mock import patch
import gsim_ci_runtime as runtime
import gsim_bolt_training as training
from generate_gsim_ci_build import adapt
from prepare_gsim_mt import prepare as prepare_mt


def machine(cores=64, l3_width=8):
    info={}
    for cpu in range(cores*2):
        physical=cpu%cores
        info[cpu]={'physical':('0',str(physical)), 'numa':('node0',),
                   'l3':(f'LLC{physical//l3_width}',)}
    return info


class PlacementTests(unittest.TestCase):
    def test_32_workers_get_32_consecutive_physical_cores(self):
        info=machine(); blocks=runtime.blocks(set(range(64)),info,32)
        self.assertIn(list(range(32)),blocks)
        evidence=runtime.placement_evidence(list(range(32)),info,32)
        self.assertEqual(evidence['physical_core_count'],32)
        self.assertEqual(len(evidence['l3_domains']),4)
        self.assertTrue(evidence['contiguous_cpu_ids'])
        self.assertFalse(evidence['os_exclusive_reservation'])

    def test_existing_8_and_16_thread_modes_remain_contiguous(self):
        info=machine()
        for width in (1,8,16,32,64):
            with self.subTest(width=width):
                chosen=runtime.blocks(set(range(64)),info,width)[0]
                self.assertEqual(len(chosen),width)
                self.assertEqual(chosen,list(range(min(chosen),min(chosen)+width)))
                self.assertEqual(runtime.placement_evidence(chosen,info,width)['physical_core_count'],width)

    def test_width_validation_and_no_zero_block(self):
        self.assertEqual(runtime.positive('32'),32)
        for value in ('0','-1','129','32.0'):
            with self.subTest(value=value), self.assertRaises(ValueError):
                runtime.positive(value)
        self.assertEqual(runtime.blocks(set(range(64)),machine(),0),[])

    def test_occupied_first_32_forces_second_disjoint_block(self):
        info=machine();occupied={info[c]['physical'] for c in range(32)}
        self.assertEqual(runtime.blocks(set(range(64)),info,32,occupied),[list(range(32,64))])

    def test_busy_smt_sibling_is_not_a_free_physical_core(self):
        info=machine()
        self.assertEqual(runtime.blocks(set(range(32)),info,32,busy={64:99.0}),[])

    def test_cross_socket_and_smt_duplicate_are_rejected(self):
        info=machine()
        for c in range(16,32):info[c]['physical']=('1',str(c))
        self.assertEqual(runtime.blocks(set(range(32)),info,32),[])
        with self.assertRaises(ValueError):
            runtime.placement_evidence(list(range(16))+list(range(64,80)),machine(),32)

    def test_cross_numa_even_in_same_socket_is_rejected(self):
        info=machine()
        for c in range(16,32):info[c]['numa']=('node1',)
        self.assertEqual(runtime.blocks(set(range(32)),info,32),[])

    def test_training_with_only_32_cores_never_builds_partial_second_emu(self):
        groups=training.training_cpu_groups(32,2,allowed=set(range(32)),info=machine())
        self.assertEqual(groups,[list(range(32))])

    def test_fragmented_allowed_set_has_no_fallback(self):
        info=machine()
        with self.assertRaises(ValueError):
            training.training_cpu_groups(32,1,allowed=set(range(0,64,2)),info=info)

    def test_32_worker_training_two_jobs_reserve_64_distinct_cores(self):
        info=machine();groups=training.training_cpu_groups(32,2,allowed=set(range(64)),info=info)
        self.assertEqual(len(groups),2)
        self.assertEqual(set(groups[0]).intersection(groups[1]),set())
        for group in groups:
            self.assertEqual(group,list(range(min(group),min(group)+32)))
            self.assertEqual(len({info[c]['physical'] for c in group}),32)

    def test_model_preparation_accepts_32_without_disabling_mt(self):
        with tempfile.TemporaryDirectory() as td:
            source=Path(td)/'source';runtime_dir=source/'difftest/src/test/csrc/gsim'
            runtime_dir.mkdir(parents=True)
            (runtime_dir/'gsim.cpp').write_text('#include "simulator.h"\nGsimSim::GsimSim() : dut(new SSimTop) {}\n')
            (source/'difftest/gsim.mk').write_text(
                'GSIM_FLAGS = --supernode-max-size=15 --cpp-max-size-KB=8192 --sep-mod=__DOT__ --sep-aggr=__DOT__\n'
                'GSIM_CXXFLAGS += $(EMU_OPTIMIZE) -fbracket-depth=2048 -Wno-parentheses-equality $(PGO_CFLAGS)\n')
            report=prepare_mt(source,Path(td)/'proof','32')
            self.assertEqual(report['threads'],32)
            self.assertEqual(report['gsim_mt_mode'],'on')
            self.assertIn('export GSIM_THREADS := $(EMU_THREADS)',(source/'difftest/gsim.mk').read_text())
            self.assertIn('SSimTop::kMtWorkerCount == EMU_THREAD',(runtime_dir/'gsim.cpp').read_text())

    def test_generated_pgo_hook_propagates_32(self):
        native="python3 /native/bolt_pgo.py --merge-fdata merge-fdata\nexport PGO_BOLT_TRAIN_COMMAND='python3 /native/bolt_pgo.py --merge-fdata merge-fdata'\n"
        result=adapt(native,Path('/tools'),32,2,Path('/spec'))
        self.assertEqual(result.count('--model-threads 32'),2)
        self.assertEqual(result.count('--threads 32 --blocks 2'),2)

    def test_preflight_checks_tools_without_acquiring_training_cores(self):
        native = ("python3 /native/bolt_pgo.py --merge-fdata merge-fdata --preflight\n"
                  "export PGO_BOLT_TRAIN_COMMAND='python3 /native/bolt_pgo.py --merge-fdata merge-fdata'\n")
        result = adapt(native, Path('/tools'), 32, 2, Path('/spec'))
        preflight, hook = result.splitlines()
        command = shlex.split(preflight)
        self.assertEqual(command[1], '/tools/gsim_bolt_training.py')
        self.assertIn('--preflight', command)
        self.assertNotIn('gsim_ci_runtime.py', preflight)
        self.assertIn('--model-threads 32', preflight)
        self.assertIn('--threads 32 --blocks 2', hook)
        self.assertNotIn('--preflight', hook)

    def test_admission_timeout_explains_resource_rejection(self):
        # Busy masks can describe a shared host, without allocating or changing CPUs.
        import psutil
        info = machine()
        occupied = {info[c]['physical'] for c in range(64)}
        with patch.object(runtime.os, 'sched_getaffinity', return_value=set(range(64))), \
             patch.object(runtime, 'topology', return_value=info), \
             patch.object(runtime, 'available_memory', return_value=100 * 2**30), \
             patch.object(runtime, 'host_core_limit', return_value=64), \
             patch.object(runtime, 'occupied_physical', return_value=occupied), \
             patch.object(psutil, 'cpu_percent', return_value=[0] * 128), \
             contextlib.redirect_stderr(io.StringIO()) as diagnostics:
            with self.assertRaises(ValueError) as error:
                with runtime.lease(64, wait=0):
                    self.fail('must not lease occupied cores')
        self.assertIn('requested_physical_cores', str(error.exception))
        self.assertIn('"requested_physical_cores": 64', diagnostics.getvalue())
        self.assertIn('"topology_candidates":', diagnostics.getvalue())
        self.assertIn('"unoccupied_candidates": 0', diagnostics.getvalue())

    def test_two_separate_32_core_blocks_are_not_a_64_core_interval(self):
        info = machine(128)
        allowed = set(range(32)) | set(range(96, 128))
        for cpu in range(96, 128):
            info[cpu]['physical'] = ('1', str(cpu))
            info[cpu]['numa'] = ('node1',)
        self.assertEqual(runtime.blocks(allowed, info, 64), [])
        candidates = runtime.blocks(allowed, info, 32)
        groups = next(runtime.block_combinations(candidates, info, 2))
        self.assertEqual(groups, [list(range(32)), list(range(96, 128))])
        proof = runtime.group_placement_evidence(sum(groups, []), info, 32, 2)
        self.assertEqual(proof['physical_core_count'], 64)
        self.assertEqual([g['physical_core_count'] for g in proof['groups']], [32, 32])

    def test_group_search_backtracks_instead_of_getting_stuck_on_middle_block(self):
        info = machine()
        candidates = [list(range(16, 48)), list(range(32)), list(range(32, 64))]
        self.assertEqual(next(runtime.block_combinations(candidates, info, 2)),
                         [list(range(32)), list(range(32, 64))])

    def test_two_groups_cannot_reuse_smt_sibling_cores(self):
        info = machine()
        candidates = [list(range(32)), list(range(64, 96))]
        self.assertEqual(list(runtime.block_combinations(candidates, info, 2)), [])
        with self.assertRaises(ValueError):
            runtime.group_placement_evidence(sum(candidates, []), info, 32, 2)

    def test_preflight_group_search_does_not_strand_the_second_group(self):
        info = machine()
        for cpu in range(16, 48): info[cpu]['l3'] = ('preferred-middle',)
        groups = training.training_cpu_groups(32, 2, allowed=set(range(64)), info=info)
        self.assertEqual(groups, [list(range(32)), list(range(32, 64))])

    def test_training_preserves_the_leased_group_assignment(self):
        # Re-selecting greedily could pick 16..47 and strand the other group.
        info = machine(); groups = [list(range(32)), list(range(32, 64))]
        for cpu in range(16, 48): info[cpu]['l3'] = ('preferred-middle',)
        self.assertEqual(training.training_cpu_groups(
            32, 2, allowed=set(range(64)), info=info, reserved_groups=groups), groups)
        with self.assertRaises(ValueError):
            training.training_cpu_groups(32, 2, allowed=set(range(32)),
                                         info=info, reserved_groups=groups)

    def test_lease_accepts_two_disjoint_32_core_groups(self):
        import psutil
        info = machine(128); groups = [list(range(32)), list(range(96, 128))]
        allowed = set(sum(groups, []))
        with tempfile.TemporaryDirectory() as td, \
             patch.object(runtime.os, 'sched_getaffinity', return_value=allowed), \
             patch.object(runtime, 'topology', return_value=info), \
             patch.object(runtime, 'available_memory', return_value=100 * 2**30), \
             patch.object(runtime, 'host_core_limit', return_value=64), \
             patch.object(runtime, 'occupied_physical', return_value=set()), \
             patch.object(runtime.os, 'getuid', return_value='test-' + Path(td).name), \
             patch.object(psutil, 'cpu_percent', return_value=[0] * 256):
            with runtime.lease(32, within=True, wait=0, count=2) as (cpus, _):
                self.assertEqual(cpus, sum(groups, []))

    def test_group_lock_conflict_releases_partial_lease_and_tries_another_pair(self):
        import psutil
        info = machine(128)
        allowed = set(range(32)) | set(range(64, 128))
        original_flock = runtime.fcntl.flock
        def conflict(fd, flags):
            if Path(fd.name).name == '0-64.lock':
                raise BlockingIOError('another CI job holds this group')
            return original_flock(fd, flags)
        with tempfile.TemporaryDirectory() as td, \
             patch.object(runtime.os, 'sched_getaffinity', return_value=allowed), \
             patch.object(runtime, 'topology', return_value=info), \
             patch.object(runtime, 'available_memory', return_value=100 * 2**30), \
             patch.object(runtime, 'host_core_limit', return_value=96), \
             patch.object(runtime, 'occupied_physical', return_value=set()), \
             patch.object(runtime.os, 'getuid', return_value='test-' + Path(td).name), \
             patch.object(runtime.fcntl, 'flock', side_effect=conflict), \
             patch.object(psutil, 'cpu_percent', return_value=[0] * 256):
            with runtime.lease(32, wait=0, count=2) as (cpus, _):
                self.assertEqual(cpus, list(range(32)) + list(range(72, 104)))
            # After context exit every lock from both partial and successful sets is free.
            for cpu in cpus:
                path = Path('/tmp') / ('gsim-ci-core-locks-test-' + Path(td).name) / f'0-{cpu}.lock'
                with path.open('a') as fd:
                    original_flock(fd, runtime.fcntl.LOCK_EX | runtime.fcntl.LOCK_NB)

    def test_pgo_launcher_receipt_and_environment_preserve_two_groups(self):
        groups = [list(range(32)), list(range(96, 128))]; cpus = sum(groups, [])
        info = machine(128)
        @contextlib.contextmanager
        def fake_lease(width, within, wait, count=1):
            self.assertEqual((width, count), (32, 2))
            yield cpus, info
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / 'placement.json'
            args = Namespace(threads='32', blocks=2, spec_dir=None, command=['--', 'training'],
                             within_affinity=False, wait_seconds=0, receipt=str(path), receipt_dir=None)
            with patch.object(runtime, 'lease', fake_lease), \
                 patch.object(runtime.subprocess, 'Popen') as launch, \
                 patch.object(runtime.signal, 'signal'):
                launch.return_value.wait.return_value = 0
                launch.return_value.poll.return_value = 0
                self.assertEqual(runtime.run(args), 0)
                env = launch.call_args.kwargs['env']
                self.assertEqual(json.loads(env['GSIM_CI_CPU_GROUPS']), groups)
                receipt = json.loads(path.read_text())
                self.assertEqual(receipt['cpu_groups'], groups)
                self.assertEqual(receipt['placement']['physical_core_count'], 64)
                self.assertEqual(len(receipt['placement']['groups']), 2)

    def test_worker_actual_affinity_receipt_and_mismatch(self):
        with tempfile.TemporaryDirectory() as td:
            proc=Path(td)
            for i in range(32):
                d=proc/'101/task'/str(101+i);d.mkdir(parents=True)
                (d/'status').write_text(f'Cpus_allowed_list:\t{i}\n')
            evidence=runtime.worker_affinity(101,list(range(32)),proc)
            self.assertEqual(evidence['status'],'PASS')
            self.assertEqual(len(evidence['workers']),32)
            (proc/'101/task/132/status').write_text('Cpus_allowed_list:\t0\n')
            with self.assertRaises(ValueError):runtime.worker_affinity(101,list(range(32)),proc)
    def test_runtime_rejects_32_request_for_an_8_worker_binary(self):
        with tempfile.TemporaryDirectory() as td:
            spec=Path(td);emu=spec/'emu-gsim';emu.write_bytes(b'fixture')
            digest=hashlib.sha256(emu.read_bytes()).hexdigest()
            (spec/'build-validation.json').write_text(json.dumps({
                'status':'static_validated','emulator':'gsim','emu_threads':8,'emu_sha256':digest}))
            (spec/'gsim-thread-contract.json').write_text(json.dumps({'threads':8,'emu_sha256':digest}))
            with self.assertRaises(ValueError):runtime.validate(spec,32)

    def test_launch_uses_32_core_block_and_publishes_worker_proof(self):
        cpus=list(range(32));info=machine()
        @contextlib.contextmanager
        def lease(*args, **kwargs):yield cpus,info
        with tempfile.TemporaryDirectory() as td:
            path=Path(td)/'placement.json'
            args=Namespace(threads='32',blocks=1,spec_dir='/fixture',command=['--','/fixture/emu-gsim'],
                           within_affinity=False,wait_seconds=1,receipt=str(path),receipt_dir=None)
            with patch.object(runtime,'validate'), patch.object(runtime,'lease',lease), \
                 patch.object(runtime.subprocess,'Popen') as launch, \
                 patch.object(runtime,'wait_worker_affinity',return_value={'status':'PASS','workers':[]}), \
                 patch.object(runtime.signal,'signal'):
                launch.return_value.wait.return_value=0
                launch.return_value.poll.return_value=0
                self.assertEqual(runtime.run(args),0)
                self.assertEqual(launch.call_args.args[0][:3],['taskset','-c',','.join(map(str,cpus))])
                self.assertEqual(launch.call_args.kwargs['env']['GSIM_THREADS'],'32')
                result=json.loads(path.read_text())
                self.assertEqual(result['placement']['physical_core_count'],32)
                self.assertEqual(result['worker_affinity']['status'],'PASS')
                self.assertEqual(result['returncode'],0)

    def test_worker_mask_not_single_cpu_is_rejected(self):
        with tempfile.TemporaryDirectory() as td:
            task=Path(td)/'101/task/101';task.mkdir(parents=True)
            (task/'status').write_text('Cpus_allowed_list:\t0-31\n')
            with self.assertRaises(ValueError):runtime.worker_affinity(101,list(range(32)),Path(td))

    def test_smt_sibling_occupancy_blocks_primary_cpu(self):
        info=machine();occupied={info[c]['physical'] for c in range(64,96)}
        self.assertEqual(runtime.blocks(set(range(32)),info,32,occupied),[])



if __name__=='__main__':unittest.main()

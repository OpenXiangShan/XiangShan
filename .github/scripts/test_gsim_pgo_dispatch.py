#!/usr/bin/env python3
"""PGO-only candidate-node dispatch; tests never launch a real EMU."""
import json
from pathlib import Path
import shlex
import tempfile
import subprocess
import os
import signal
import threading
from argparse import Namespace
import unittest
from unittest.mock import patch
from generate_gsim_ci_build import adapt
try:
    import gsim_pgo_dispatch as dispatch
except ImportError:
    dispatch = None


class DispatchTests(unittest.TestCase):
    def setUp(self):
        self.assertIsNotNone(dispatch, 'PGO candidate-node dispatcher is missing')

    def test_connection_watcher_stops_cleanly_on_normal_exit(self):
        reader, writer = os.pipe()
        try:
            with dispatch.watch_connection(reader) as thread:
                self.assertTrue(thread.is_alive())
            self.assertFalse(thread.is_alive())
        finally:
            os.close(reader); os.close(writer)

    def test_connection_eof_requests_remote_training_cancellation(self):
        reader, writer = os.pipe(); stopped = threading.Event()
        try:
            with patch.object(dispatch.os, 'kill', side_effect=lambda *args: stopped.set()) as kill:
                with dispatch.watch_connection(reader):
                    os.close(writer); writer = None
                    self.assertTrue(stopped.wait(2))
                kill.assert_called_once_with(os.getpid(), signal.SIGTERM)
        finally:
            os.close(reader)
            if writer is not None: os.close(writer)

    def test_nodes_are_explicit_deduplicated_and_shell_safe(self):
        self.assertEqual(dispatch.parse_nodes('node007, node029,node007'), ['node007', 'node029'])
        for value in ('-oProxyCommand=x', 'user@node007', 'node007;true', 'node007,,node029'):
            with self.subTest(value=value), self.assertRaises(ValueError):
                dispatch.parse_nodes(value)

    def test_busy_node_does_not_block_trying_the_next_node(self):
        with tempfile.TemporaryDirectory() as td, \
             patch.object(dispatch, 'ssh_attempt', side_effect=[
                 {'status': 'unavailable', 'error': 'no two disjoint groups'},
                 {'status': 'completed', 'returncode': 0}]) as attempt:
            root = Path(td)
            self.assertEqual(dispatch.schedule(['node007', 'node029'], root/'request.json',
                                              root, wait_seconds=0, retry_seconds=30), 0)
            self.assertEqual([x.args[0] for x in attempt.call_args_list], ['node007', 'node029'])
            record = json.loads((root/'dispatch.json').read_text())
            self.assertEqual(record['selected_node'], 'node029')
            self.assertEqual(record['status'], 'completed')

    def test_training_failure_is_not_retried_on_another_node(self):
        with tempfile.TemporaryDirectory() as td, \
             patch.object(dispatch, 'ssh_attempt', return_value={'status': 'completed', 'returncode': 75}) as attempt:
            root = Path(td)
            self.assertEqual(dispatch.schedule(['node007', 'node029'], root/'request.json',
                                              root, wait_seconds=0, retry_seconds=30), 75)
            self.assertEqual(attempt.call_count, 1)

    def test_uncertain_transport_failure_never_launches_a_duplicate(self):
        with tempfile.TemporaryDirectory() as td, \
             patch.object(dispatch, 'ssh_attempt', return_value={'status': 'uncertain', 'error': 'lost SSH'}) as attempt:
            root = Path(td)
            self.assertNotEqual(dispatch.schedule(['node007', 'node029'], root/'request.json',
                                                 root, wait_seconds=0, retry_seconds=30), 0)
            self.assertEqual(attempt.call_count, 1)

    def test_all_busy_waits_and_rescans_all_candidates(self):
        with tempfile.TemporaryDirectory() as td, \
             patch.object(dispatch, 'ssh_attempt', side_effect=[
                 {'status': 'unavailable'}, {'status': 'unreachable'},
                 {'status': 'completed', 'returncode': 0}]) as attempt, \
             patch.object(dispatch.time, 'sleep') as sleep:
            root = Path(td)
            self.assertEqual(dispatch.schedule(['node007', 'node029'], root/'request.json',
                                              root, wait_seconds=100, retry_seconds=30), 0)
            sleep.assert_called_once()
            self.assertEqual([x.args[0] for x in attempt.call_args_list], ['node007','node029','node007'])

    def test_all_incompatible_nodes_fail_without_waiting(self):
        with tempfile.TemporaryDirectory() as td, \
             patch.object(dispatch, 'ssh_attempt', return_value={'status': 'incompatible', 'error': 'CPU ISA'}), \
             patch.object(dispatch.time, 'sleep') as sleep:
            root = Path(td)
            self.assertNotEqual(dispatch.schedule(['node007', 'node029'], root/'request.json',
                                                 root, wait_seconds=100, retry_seconds=30), 0)
            sleep.assert_not_called()

    def test_shared_file_change_refuses_launch(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td); binary = root/'emu'; binary.write_bytes(b'original')
            request = {'cwd':td, 'files':{str(binary):dispatch.digest(binary)},
                       'architecture':dispatch.platform.machine(), 'cpu_flags':[]}
            dispatch.check_request(request)
            binary.write_bytes(b'changed')
            with self.assertRaisesRegex(ValueError, 'identity'):
                dispatch.check_request(request)

    def test_cpu_isa_mismatch_refuses_launch(self):
        request = {'cwd':'/tmp', 'files':{}, 'architecture':dispatch.platform.machine(),
                   'cpu_flags':['required-missing-feature']}
        with patch.object(dispatch, 'cpu_flags', return_value=[]), self.assertRaisesRegex(ValueError, 'CPU'):
            dispatch.check_request(request)

    def test_ssh_uses_batch_mode_and_quoted_shared_paths(self):
        command = dispatch.ssh_command('node029', ['/shared/python', '/shared/a b.py', '--remote'])
        self.assertIn('BatchMode=yes', command)
        self.assertIn('node029', command)
        self.assertEqual(shlex.split(command[-1]), ['/shared/python','/shared/a b.py','--remote'])

    def test_generator_routes_only_actual_training_and_keeps_preflight_local(self):
        native = ("python3 /native/bolt_pgo.py --merge-fdata merge-fdata --preflight\n"
                  "export PGO_BOLT_TRAIN_COMMAND='python3 /native/bolt_pgo.py --merge-fdata merge-fdata'\n")
        result = adapt(native, Path('/tools'), 32, 2, Path('/spec'),
                       nodes='node007,node029', wait_seconds=7200)
        preflight, hook = result.splitlines()
        self.assertNotIn('gsim_pgo_dispatch', preflight)
        self.assertIn('gsim_pgo_dispatch.py', hook)
        self.assertIn('--nodes node007,node029', hook)
        self.assertIn('--wait-seconds 7200', hook)
        self.assertIn('--model-threads 32', hook)
        self.assertIn('--blocks 2', hook)

    def test_empty_candidates_preserve_local_training(self):
        native = ("python3 /native/bolt_pgo.py --merge-fdata merge-fdata --preflight\n"
                  "export PGO_BOLT_TRAIN_COMMAND='python3 /native/bolt_pgo.py --merge-fdata merge-fdata'\n")
        result = adapt(native, Path('/tools'), 32, 2, Path('/spec'), nodes='', wait_seconds=7200)
        self.assertIn('gsim_ci_runtime.py run', result)
        self.assertNotIn('gsim_pgo_dispatch.py', result)
        self.assertIn('--wait-seconds 7200', result)


class RemoteAttemptTests(unittest.TestCase):
    def setUp(self):
        self.assertIsNotNone(dispatch, 'dispatcher is missing')
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.attempt = self.root/'attempt'; self.attempt.mkdir()
        self.request = self.root/'request.json'
        self.request.write_text(json.dumps({
            'cwd':str(Path.cwd()), 'environment':{}, 'binary':'/fixture/emu',
            'command':['/python', '/helper', '--output-dir', '/output'], 'threads':32,'blocks':2}))
        self.info = {c:{'physical':('0',str(c)), 'numa':('node0',), 'l3':('shared',)} for c in range(64)}

    def execute(self, behavior):
        with patch.object(dispatch, 'check_request'), \
             patch.object(dispatch.subprocess, 'run', return_value=Namespace(returncode=0,stdout='',stderr='')), \
             patch.object(dispatch.runtime, 'topology', return_value=self.info), \
             patch.object(dispatch.runtime, 'host_core_limit', return_value=64), \
             patch.object(dispatch.runtime, 'run', side_effect=behavior):
            return dispatch.remote_attempt(self.request, self.attempt)

    def test_only_admission_rejection_is_retryable(self):
        result = self.execute(dispatch.runtime.AdmissionUnavailable('busy'))
        self.assertEqual(result['status'], 'unavailable')
        self.assertFalse((self.attempt/'placement.json').exists())

    def test_child_exit_75_is_not_a_resource_rejection(self):
        def child(args):
            Path(args.receipt).write_text('{}')
            return 75
        result = self.execute(child)
        self.assertEqual((result['status'], result['returncode']), ('completed',75))

    def test_exception_after_admission_is_fatal(self):
        def child(args):
            Path(args.receipt).write_text('{}')
            raise ValueError('training failed')
        self.assertEqual(self.execute(child)['status'], 'failed')

    def test_identity_rejection_never_calls_runtime(self):
        with patch.object(dispatch, 'check_request', side_effect=ValueError('identity mismatch')), \
             patch.object(dispatch.runtime, 'run') as launch:
            self.assertEqual(dispatch.remote_attempt(self.request,self.attempt)['status'],'incompatible')
            launch.assert_not_called()

    def test_ssh_unreachable_is_safe_to_skip_without_attempting_training(self):
        target = self.root/'unreachable'
        with patch.object(dispatch.subprocess, 'run', return_value=Namespace(returncode=255, stdout='',stderr='refused')), \
             patch.object(dispatch.subprocess, 'Popen') as launch:
            self.assertEqual(dispatch.ssh_attempt('node007', self.request, target)['status'],'unreachable')
            launch.assert_not_called()

    def test_missing_terminal_receipt_after_ssh_execution_is_uncertain(self):
        with patch.object(dispatch.subprocess, 'run', return_value=Namespace(returncode=0, stdout='',stderr='')), \
             patch.object(dispatch.subprocess, 'Popen') as launch:
            launch.return_value.wait.return_value=255
            result = dispatch.ssh_attempt('node007', self.request, self.root/'uncertain')
            self.assertEqual(result['status'],'uncertain')
            launch.return_value.stdin.close.assert_called()


class WorkflowTests(unittest.TestCase):
    def test_candidate_inputs_reach_the_build_and_version_pinned_tools(self):
        import yaml
        snapshots=Path(__file__).resolve().parent/'workflow-fixtures'
        workflows=snapshots if snapshots.is_dir() else Path(__file__).resolve().parents[2]/'.github/workflows'
        trigger=yaml.load((workflows/'perf-trigger.yml').read_text(),Loader=yaml.BaseLoader)
        build=yaml.load((workflows/'perf-build.yml').read_text(),Loader=yaml.BaseLoader)
        inputs=trigger['on']['workflow_dispatch']['inputs']
        for key in ('gsim_pgo_nodes','gsim_pgo_wait_seconds'):
            self.assertIn(key,inputs)
            self.assertIn(key,build['on']['workflow_call']['inputs'])
            self.assertIn(key,trigger['jobs']['build']['with'])
        steps=build['jobs']['build']['steps']
        prepare=next(s for s in steps if s['name']=='Prepare GSIM model/runtime thread integration')
        self.assertIn('gsim_pgo_dispatch.py',prepare['run'])
        self.assertIn('test_gsim_pgo_dispatch.py',prepare['run'])
        step=next(s for s in steps if s['name']=='Build EMU & stage files')
        self.assertEqual(step['env']['GSIM_PGO_NODES'],'${{ inputs.gsim_pgo_nodes }}')
        self.assertEqual(step['env']['GSIM_PGO_WAIT_SECONDS'],'${{ inputs.gsim_pgo_wait_seconds }}')


if __name__ == '__main__':
    unittest.main()

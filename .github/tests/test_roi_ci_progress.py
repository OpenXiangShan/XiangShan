import importlib.util
import io
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

MODULE = Path(__file__).resolve().parents[1] / 'scripts/roi_ci_progress.py'
spec = importlib.util.spec_from_file_location('roi_ci_progress', MODULE)
progress = importlib.util.module_from_spec(spec)
spec.loader.exec_module(progress)


class ProgressDisplayTests(unittest.TestCase):
    def reporter(self, root):
        plan = {'workload': 'test', 'requested_case_ids': ['a', 'b'], 'blocked_cases': [],
                'cases': [{'case_id': key, 'image': '/private/image', 'S': {}, 'E': {},
                           'config': {'path': str(root / key / 'config.json')}} for key in ['a', 'b']]}
        stream = io.StringIO()
        reporter = progress.ProgressReporter(plan, root, 2, 2, stream=stream)
        reporter.node = 'node-test'
        return reporter, stream

    def test_queued_details_stay_in_journal_not_console(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reporter, stream = self.reporter(root)
            reporter.journal = (root / 'progress.jsonl').open('x')
            try:
                reporter.emit('EMU_QUEUED', case='a', image='/private/image', config='/private/config')
                self.assertEqual(stream.getvalue(), '')
                row = json.loads((root / 'progress.jsonl').read_text())
                self.assertEqual(row['config'], '/private/config')
            finally:
                reporter.journal.close()

    def test_launch_and_finish_show_only_compact_counts_and_node(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reporter, stream = self.reporter(root)
            reporter.started['a'] = 123
            reporter.emit('EMU_STARTED', case='a', node='node-test', pid=123,
                          config='/private/config', evidence='verbose internal evidence')
            reporter._complete({'case_id': 'a', 'returncode': 1, 'launch_error': 'details', 'host_wall_seconds': 62.8})
            text = stream.getvalue()
            self.assertIn('[派发] 节点=node-test 总数=2 已派发=1 完成=0 失败=0 用例=a', text)
            self.assertIn('[完成·待校验] 节点=node-test 总数=2 已派发=1 完成=1 失败=1 用例=a 耗时=00:01:02', text)
            for verbose in ['pid=', '/private/', 'evidence=', 'receipt=', 'launch_error=']:
                self.assertNotIn(verbose, text)

    def test_final_uses_validated_failures_and_elapsed_time(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reporter, stream = self.reporter(root)
            reporter.started = {'a': 1, 'b': 2}
            reporter.finished = {key: {'returncode': 0} for key in ['a', 'b']}
            reporter.origin = 100
            summary = {'status': 'FAIL', 'requested': 2, 'completed': 1, 'blocked': 0,
                       'invalid': [{'case_id': 'b'}], 'duplicates': [], 'missing': []}
            with patch.object(progress.time, 'monotonic', return_value=165):
                reporter.results(summary, [{'case_id': 'a', 'valid': True}, {'case_id': 'b', 'valid': False}])
            self.assertEqual(stream.getvalue().strip(),
                             '[结束 FAIL] 节点=node-test 总数=2 已派发=2 完成=2 失败=1 耗时=00:01:05')
            rows = [json.loads(line) for line in (root / 'progress.jsonl').read_text().splitlines()]
            self.assertEqual([r['event'] for r in rows], ['ROI_VALIDATED', 'ROI_VALIDATED', 'BATCH_FINISHED'])

    def test_missing_or_blocked_cases_are_not_hidden_as_success(self):
        with tempfile.TemporaryDirectory() as tmp:
            reporter, stream = self.reporter(Path(tmp))
            reporter.emit('BATCH_FINISHED', status='FAIL', requested=2, valid=0, blocked=1,
                          failed=0, missing=1, elapsed_seconds=0)
            self.assertIn('阻塞=1 未完成=1', stream.getvalue())
            self.assertNotIn('结束 PASS', stream.getvalue())


if __name__ == '__main__':
    unittest.main()

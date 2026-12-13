"""Observe ROIperf launch evidence without changing its frozen execution tools."""
from datetime import datetime, timezone
import json
import math
from pathlib import Path
import socket
import sys
import threading
import time


class ProgressReporter:
    def __init__(self, plan, output, workers, capacity, stream=None, heartbeat=60, poll=0.5):
        self.plan = plan
        self.output = Path(output)
        self.workers, self.capacity = workers, capacity
        self.stream = stream if stream is not None else sys.stdout
        self.heartbeat, self.poll = heartbeat, poll
        self.cases = {case['case_id']: case for case in plan['cases']}
        self.started, self.finished = {}, {}
        self.node = socket.gethostname()
        self.stop = threading.Event()
        self.lock = threading.RLock()
        self.thread = None
        self.journal = None
        self.origin = time.monotonic()
        self.warned = set()
        self.runner_journal_offset = 0

    def emit(self, event, **fields):
        with self.lock:
            row = dict(event=event, timestamp=datetime.now(timezone.utc).isoformat(), **fields)
            if self.journal is not None:
                try:
                    self.journal.write(json.dumps(row, allow_nan=False) + '\n')
                    self.journal.flush()
                except OSError as error:
                    self.journal.close()
                    self.journal = None
                    print('MONITOR_WARNING journal_write_error=' + repr(str(error)),
                          file=self.stream, flush=True)
            text = self.console_line(event, fields)
            if text is not None:
                print(text, file=self.stream, flush=True)

    @staticmethod
    def duration(seconds):
        if not isinstance(seconds, (int, float)) or not math.isfinite(seconds) or seconds < 0:
            return '未知'
        minutes, seconds = divmod(int(seconds), 60)
        hours, minutes = divmod(minutes, 60)
        return f'{hours:02d}:{minutes:02d}:{seconds:02d}'

    def console_line(self, event, fields):
        # Keep forensic detail in progress.jsonl, not in each user-facing update.
        labels = {'BATCH_START': '开始', 'EMU_STARTED': '派发', 'EMU_FINISHED': '完成·待校验',
                  'PROGRESS': '进度', 'BATCH_ERROR': '异常', 'MONITOR_WARNING': '监控警告',
                  'BATCH_FINISHED': '结束 ' + str(fields.get('status', 'UNKNOWN'))}
        if event not in labels:
            return None
        failed = fields.get('failed', sum(row.get('returncode') != 0 for row in self.finished.values()))
        text = (f'[{labels[event]}] 节点={self.node} 总数={len(self.plan["requested_case_ids"])} '
                f'已派发={len(self.started)} 完成={len(self.finished)} 失败={failed}')
        if event in ('EMU_STARTED', 'EMU_FINISHED'):
            text += ' 用例=' + str(fields['case'])
        if event == 'EMU_FINISHED':
            text += ' 耗时=' + self.duration(fields.get('host_wall_seconds'))
        if event == 'BATCH_FINISHED':
            blocked = fields.get('blocked', 0)
            missing = fields.get('missing', 0)
            if blocked:
                text += f' 阻塞={blocked}'
            if missing:
                text += f' 未完成={missing}'
            text += ' 耗时=' + self.duration(fields.get('elapsed_seconds'))
        elif event in ('BATCH_START', 'PROGRESS') and self.plan['blocked_cases']:
            text += f' 阻塞={len(self.plan["blocked_cases"])}'
        if event in ('BATCH_ERROR', 'MONITOR_WARNING'):
            text += '（详情见 progress.jsonl）'
        return text

    def start(self):
        try:
            self.journal = (self.output / 'progress.jsonl').open('x')
        except OSError as error:
            self.emit('MONITOR_WARNING', journal_open_error=str(error))
        self.emit('BATCH_START', profile=self.plan['workload'], node=self.node,
                  selected=len(self.plan['requested_case_ids']), runnable=len(self.cases),
                  blocked=len(self.plan['blocked_cases']), workers=self.workers, effective=self.capacity,
                  progress_interval_seconds=self.heartbeat,
                  running_definition='PID recorded; execution result not yet reported; not a health check')
        for row in self.plan['blocked_cases']:
            self.emit('EMU_BLOCKED', case=row['case_id'], errors=row['errors'])
        for case in self.cases.values():
            directory = Path(case['config']['path']).parent
            self.emit('EMU_QUEUED', case=case['case_id'], image=case['image'],
                      config=case['config']['path'], stdout=str(directory / 'stdout.log'),
                      stderr=str(directory / 'stderr.log'), S=case['S'], E=case['E'])
        self.scan()
        self.thread = threading.Thread(target=self._watch, name='roi-progress', daemon=True)
        self.thread.start()

    def _complete(self, record):
        case_id = record.get('case_id')
        if case_id not in self.cases or case_id in self.finished:
            return
        self.finished[case_id] = record
        receipt = record.get('receipt', {}).get('path')
        self.emit('EMU_FINISHED', case=case_id, node=self.node, pid=self.started.get(case_id),
                  returncode=record.get('returncode'), launch_error=record.get('launch_error'),
                  host_wall_seconds=record.get('host_wall_seconds'),
                  receipt_present=bool(receipt and Path(receipt).is_file()), receipt=receipt,
                  validation='pending batch receipt validation')

    def scan(self):
        with self.lock:
            for case_id, case in self.cases.items():
                directory = Path(case['config']['path']).parent
                if case_id not in self.started:
                    try:
                        pid = int((directory / 'target.pid').read_text().strip())
                        if pid <= 0:
                            continue
                        self.started[case_id] = pid
                        self.emit('EMU_STARTED', case=case_id, node=self.node, pid=pid,
                                  evidence='target.pid written after Popen; observed asynchronously',
                                  image=case['image'], config=case['config']['path'],
                                  stdout=str(directory / 'stdout.log'), stderr=str(directory / 'stderr.log'))
                    except (OSError, ValueError):
                        pass
                if case_id not in self.finished:
                    try:
                        record = json.loads((directory / 'execution.json').read_text())
                        if isinstance(record, dict) and record.get('case_id') == case_id:
                            self._complete(record)
                    except (OSError, ValueError):
                        pass
            self._runner_results()

    def _runner_results(self):
        try:
            with (self.output / 'execution/runs.jsonl').open() as stream:
                stream.seek(self.runner_journal_offset)
                while True:
                    line = stream.readline()
                    if not line.endswith('\n'):
                        break
                    self.runner_journal_offset = stream.tell()
                    try:
                        record = json.loads(line)
                        if isinstance(record, dict):
                            self._complete(record)
                    except ValueError:
                        pass
        except OSError:
            pass

    def progress(self):
        with self.lock:
            running = sorted(set(self.started) - set(self.finished))
            queued = sorted(set(self.cases) - set(self.started) - set(self.finished))
            self.emit('PROGRESS', selected=len(self.plan['requested_case_ids']),
                      launched=len(self.started), running=len(running), queued=len(queued),
                      finished=len(self.finished),
                      nonzero_exit=sum(row.get('returncode') != 0 for row in self.finished.values()),
                      blocked=len(self.plan['blocked_cases']), running_cases=running, queued_cases=queued,
                      elapsed_seconds=round(time.monotonic() - self.origin, 1))

    def _watch(self):
        deadline = time.monotonic() + self.heartbeat
        while not self.stop.wait(self.poll):
            try:
                self.scan()
                if time.monotonic() >= deadline:
                    self.progress()
                    deadline = time.monotonic() + self.heartbeat
            except Exception as error:
                key = str(error)
                if key not in self.warned:
                    self.warned.add(key)
                    self.emit('MONITOR_WARNING', error=key)

    def finish(self, records, error=None):
        self.stop.set()
        if self.thread is not None:
            self.thread.join()
        self.scan()
        for record in records:
            self._complete(record)
        self.progress()
        if error is not None:
            self.emit('BATCH_ERROR', error=str(error))
        self.emit('EXECUTION_FINISHED', reported=len(self.finished),
                  unreported=sorted(set(self.cases) - set(self.finished)),
                  validation='pending batch receipt validation')
        if self.journal is not None:
            self.journal.close()
            self.journal = None

    def results(self, summary, measurements):
        # Execution has finished; append the authoritative receipt-validation results.
        try:
            self.journal = (self.output / 'progress.jsonl').open('a')
        except OSError as error:
            self.emit('MONITOR_WARNING', journal_open_error=str(error))
        try:
            for row in measurements:
                self.emit('ROI_VALIDATED', **{key: row.get(key) for key in
                          ['case_id', 'valid', 'cycles', 'aggregate_ipc', 'error', 'receipt']})
            failed_ids = ({row['case_id'] for row in summary.get('invalid', [])}
                          | set(summary.get('duplicates', [])))
            self.emit('BATCH_FINISHED', status=summary['status'], requested=summary['requested'],
                      valid=summary['completed'], blocked=summary['blocked'], failed=len(failed_ids),
                      missing=len(summary.get('missing', [])),
                      elapsed_seconds=round(time.monotonic() - self.origin, 1),
                      summary=str(self.output / 'summary.json'))
        finally:
            if self.journal is not None:
                self.journal.close()
                self.journal = None

#!/usr/bin/env python3
"""全局稳定收尾时，一次按task分发结果；不承担调度和结果判定。"""
import csv
import io
import os
from pathlib import Path
import sys
from collections import Counter


def atomic(path, text):
    temporary = path.with_name(path.name + '.tmp.' + str(os.getpid()))
    temporary.write_text(text)
    os.replace(str(temporary), str(path))


def main(root):
    summary = dict(line.split('=', 1) for line in (root / 'summary.log').read_text().splitlines() if '=' in line)
    task_ids = [line.split('\t')[0] for line in (root / 'tasks.tsv').read_text().splitlines()]
    grouped = {task: [] for task in task_ids}
    with (root / 'results.tsv').open(newline='') as handle:
        reader = csv.DictReader(handle, delimiter='\t')
        fields = reader.fieldnames[:7]
        for row in reader:
            grouped[row['task_id']].append({k: row[k] for k in fields})
    for task, rows in grouped.items():
        directory = root / 'tasks' / task
        output = io.StringIO(newline='')
        writer = csv.DictWriter(output, fieldnames=fields, delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
        atomic(directory / 'results.tsv', output.getvalue())
        counts = Counter(row['result_state'] for row in rows)
        result = 'PASS' if counts['PASS'] == len(rows) else 'FAIL'
        text = 'result={}\nparent_result={}\nparent_rc={}\nglobal_stop={}\nplanned={}\n'.format(
            result, summary['result'], 0 if summary['result'] == 'PASS' else 1, summary['stop_reason'], len(rows))
        for state in ('PASS', 'FAIL', 'INFRA', 'INCOMPLETE', 'ABORTED', 'PENDING'):
            text += '{}={}\n'.format(state.lower(), counts[state])
        atomic(directory / 'summary.log', text)


if __name__ == '__main__':
    main(Path(sys.argv[1]))

#!/usr/bin/env python3
"""Check CI configuration and export the last post-warmup XSPerf dump per point."""
import argparse
import csv
from pathlib import Path
import re
import sys

reads = ['ddr_read_' + k for k in ('total', 'unknown', 'l3_pf', 'l1_l2_pf', 'demand')]
station = ['rlp_station_' + k for k in ('total', 'demand', 'pf')]
outcomes = ['rlp_' + k for k in ('same_row_override', 'closed_row_override', 'locality_reject',
                                  'dependency_reject', 'bypass_cap_reject', 'conflict_reject', 'open_row_reject')]
axi = ['ddr_read_' + k for k in ('return_total', 'backpressure_cpu_clk', 'return_blocked_cpu_clk',
                                  'busy_cpu_clk', 'outstanding_cpu_clk')]
mc = ['yuquan_mc_' + k for k in (
    'readStationEnqueues', 'readStationBlocked', 'readStationFullBlocked', 'readStationNoGrant',
    'readBankOutputBlocked', 'readContendedDispatch', 'readStationSamples', 'readStationCycles',
    'readBankSamples', 'readBankCycles', 'readRowHit', 'readRowClosed', 'readRowConflict',
    'readNeedAct', 'readNeedPre', 'cycles', 'idleChannelCycles', 'busyChannelCycles',
    'unsafeChannelCycles', 'bothIdleCycles', 'schedulerEmptyCycles', 'writeStationSamples',
    'writeStationCycles', 'writeBankSamples', 'writeBankCycles', 'writeRowHit', 'writeRowClosed',
    'writeRowConflict')]
physical = ['yuquan_prefetch_physical' + k + 'Commands' for k in
            ('Read', 'Write', 'Activate', 'Precharge', 'Refresh')]
keys = reads + axi + mc + physical + station + ['rlp_candidate'] + outcomes
pattern = re.compile(r'\[PERF *\]\[time= *(\d+)\] .*?: (\w+),\s*(\d+)\s*$')


def inspect(point, mode):
    stdout = (point / 'simulator_out.txt').read_text(errors='replace')
    if ('DRAMSIM3 config:' in stdout or f'[RLP] verified ZhuJiang YuQuan mode={mode}' not in stdout
            or f'[MEMORY-CONFIG] LLC=ZhuJiang DDR_BACKEND=YuQuan XS_RLP_QOS={mode}' not in stdout):
        raise ValueError('wrong or unverified memory profile')
    if 'ABORT' in stdout or 'EXCEEDING CYCLE/INSTR LIMIT' not in stdout:
        raise ValueError('aborted or incomplete')
    dumps = {}
    with (point / 'simulator_err.txt').open(errors='replace') as log:
        for line in log:
            if not any(k in line for k in ('rlp_', 'ddr_read_', 'yuquan_mc_', 'yuquan_prefetch_physical', 'commitInstr,')):
                continue
            match = pattern.search(line)
            if match and match[2] in keys + ['commitInstr']:
                dumps.setdefault(int(match[1]), {})[match[2]] = int(match[3])
    if len(dumps) < 2:
        raise ValueError('expected warmup and measurement dumps')
    d = dumps[max(dumps)]
    if not d.get('commitInstr') or any(k not in d for k in keys):
        raise ValueError('incomplete final counter dump')
    if d[reads[0]] != sum(d[k] for k in reads[1:]) or d[station[0]] < sum(d[k] for k in station[1:]):
        raise ValueError('origin counts inconsistent')
    if d['rlp_candidate'] != sum(d[k] for k in outcomes) or (mode == '0' and d['rlp_candidate']):
        raise ValueError('arbitration counts inconsistent')
    if (d[station[0]] != d['yuquan_mc_readStationEnqueues']
            or d['yuquan_mc_readStationFullBlocked'] > d['yuquan_mc_readStationBlocked']
            or not d['rlp_candidate'] <= d['yuquan_mc_readContendedDispatch'] <= d['yuquan_mc_readStationSamples']
            or d['ddr_read_busy_cpu_clk'] > d['ddr_read_outstanding_cpu_clk']):
        raise ValueError('inconsistent queue or occupancy counts')
    if mode == '0' and (d[reads[0]] != d[reads[1]] or any(d[k] for k in station[1:])):
        raise ValueError('unexpected source tags on untagged baseline')
    return d


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('mode', choices=['0', '1'])
    args = parser.parse_args()
    logs = sorted(args.root.glob('*/simulator_out.txt'))
    if not logs:
        parser.error('no simulator_out.txt files')
    writer = csv.DictWriter(sys.stdout, ['point', 'commitInstr'] + keys)
    writer.writeheader()
    failed = 0
    for log in logs:
        try:
            writer.writerow(dict(point=log.parent.name, **inspect(log.parent, args.mode)))
        except (OSError, ValueError) as err:
            print(log.parent.name, err, file=sys.stderr)
            failed += 1
    print(f'valid={len(logs)-failed}/{len(logs)} observed logs', file=sys.stderr)
    sys.exit(int(failed != 0))

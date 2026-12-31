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
switch_keys = ['rlp_switch_candidate', 'rlp_switch_row_override', 'rlp_base_row_reject']
late_keys = ['rlp_' + k for k in (
    'pf_need_act', 'pf_need_pre', 'pf_dispatch_to_act_cycles', 'late_demand_before_pre',
    'late_demand_after_pre', 'late_demand_no_pre', 'late_demand_same_row', 'late_demand_other_row',
    'late_demand_eligible', 'late_act_opportunity', 'early_act_opportunity',
    'late_demand_wait_cycles', 'late_demand_wait_samples')]
ratios = ['late_act_opportunity_pct', 'late_winner_per_station_demand_pct',
          'pf_dispatch_to_act_mean_mc_clk', 'late_demand_wait_mean_mc_clk']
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


def inspect(point, mode, legacy=False):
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
            if match and match[2] in keys + switch_keys + late_keys + ['commitInstr']:
                dumps.setdefault(int(match[1]), {})[match[2]] = int(match[3])
    if len(dumps) < 2:
        raise ValueError('expected warmup and measurement dumps')
    d = dumps[max(dumps)]
    if not d.get('commitInstr') or any(k not in d for k in keys):
        raise ValueError('incomplete final counter dump')
    if d[reads[0]] != sum(d[k] for k in reads[1:]) or d[station[0]] < sum(d[k] for k in station[1:]):
        raise ValueError('origin counts inconsistent')
    # The original public baseline has no row-switch counters. Do not silently
    # accept an old feature binary as the new policy, or a partial counter dump.
    present = [k in d for k in switch_keys]
    if any(present) != all(present) or (mode == '1' and all(present) == legacy):
        raise ValueError('row-switch counter schema mismatch; use --legacy for the original RLP build')
    late = [k in d for k in late_keys]
    if any(late) != all(late) or all(late) != all(present):
        raise ValueError('missing or unexpected late ACT counters')
    if all(late):
        arrivals = sum(d['rlp_late_demand_' + k] for k in ('before_pre', 'after_pre', 'no_pre'))
        act = d['rlp_pf_need_act']
        won = d['rlp_late_act_opportunity']
        if (arrivals != d['rlp_late_demand_same_row'] + d['rlp_late_demand_other_row']
                or not won <= d['rlp_late_demand_eligible'] <= d['rlp_late_demand_other_row']
                or won + d['rlp_early_act_opportunity'] > act
                or act > d['yuquan_mc_readNeedAct'] or d['rlp_pf_need_pre'] > d['yuquan_mc_readNeedPre']
                or d['rlp_late_demand_wait_samples'] > d['yuquan_mc_readBankSamples']
                or (mode == '0' and any(d[k] for k in late_keys))):
            raise ValueError('inconsistent late ACT counters')
        # Denominators start and finish in different windows near ROI boundaries.
        def ratio(n, den):
            return n / den if den else None
        d[ratios[0]] = ratio(100 * won, act)
        d[ratios[1]] = ratio(100 * won, d['rlp_station_demand'])
        d[ratios[2]] = ratio(d['rlp_pf_dispatch_to_act_cycles'], act)
        d[ratios[3]] = ratio(d['rlp_late_demand_wait_cycles'], d['rlp_late_demand_wait_samples'])
    total = sum(d[k] for k in outcomes)
    if all(present):
        total += d['rlp_switch_row_override'] + d['rlp_base_row_reject']
        if not d['rlp_switch_row_override'] <= d['rlp_switch_candidate'] <= d['rlp_candidate']:
            raise ValueError('inconsistent row-switch counts')
    if d['rlp_candidate'] != total or (mode == '0' and d['rlp_candidate']):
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
    parser.add_argument('--legacy', action='store_true', help='read original RLP logs without row-switch events')
    args = parser.parse_args()
    logs = sorted(args.root.glob('*/simulator_out.txt'))
    if not logs:
        parser.error('no simulator_out.txt files')
    writer = csv.DictWriter(sys.stdout, ['point', 'commitInstr'] + keys + switch_keys + late_keys + ratios)
    writer.writeheader()
    failed = 0
    for log in logs:
        try:
            writer.writerow(dict(point=log.parent.name, **inspect(log.parent, args.mode, args.legacy)))
        except (OSError, ValueError) as err:
            print(log.parent.name, err, file=sys.stderr)
            failed += 1
    print(f'valid={len(logs)-failed}/{len(logs)} observed logs', file=sys.stderr)
    sys.exit(int(failed != 0))

# ZhuJiang + YuQuan read scheduling counters

Run `python3 scripts/rlp/check-results.py REPORT_DIR 0 > base.csv` on the baseline and use `1` for `feat-rlp-qos`. The input is a directory of single-core point directories with `simulator_{out,err}.txt`. Use the CI perf build with `DefaultConfig` and verbose counters. The parser rejects a wrong backend, mismatched mode, missing warmup/final dumps and inconsistent counts. It checks only existing logs; compare the point set against the workload manifest separately. The output is the last dump, not a subtraction of warmup.

- `ddr_read_total` counts AXI AR handshakes, `return_total` counts accepted RLASTs. `backpressure_cpu_clk` and `return_blocked_cpu_clk` count valid without ready on AR and R, respectively, not necessarily a full controller. `busy_cpu_clk` counts cycles with outstanding reads; `outstanding_cpu_clk` integrates outstanding transactions. Divide the latter by returns for a latency **estimate** in CPU clocks (ROI boundaries truncate lifetimes). No per-request latency or ROB attribution is implied.
- `yuquan_mc_readStationBlocked` counts blocked station inputs in bank-group × MC clocks; `readStationFullBlocked` is the full subset. `readStationNoGrant` counts nonempty station cycles without a read grant. `readBankOutputBlocked` counts stalled outputs in bank × MC clocks. These can overlap and exceed elapsed MC cycles. Both channels are summed on trained MC edges.
- `readContendedDispatch / readStationSamples` measures the share of successful read dispatches with multiple queued requests for the bank, **not** necessarily multiple legal winners. `readStationCycles / readStationSamples` and `readBankCycles / readBankSamples` are separate residence means in MC clocks. Use `readRowHit / (readRowHit + readRowClosed + readRowConflict)` for row-hit rate. DFI `yuquan_prefetch_physical*` counts all physical commands.
- Mode 0 has no source tags: all AXI reads are `unknown`; the source-specific station and RLP decision fields are zero placeholders, not measured absence of prefetching. Mode 1 classifies the original request (not a later demand merge); demand includes instruction and PTW sources. AXI and station totals need not match due to splitting and interval boundaries.
- Mode 1 `rlp_candidate` counts bank dispatches with a prefetch baseline and a demand of the relevant row class. A baseline **hit** needs a demand on the same row. A closed bank or a baseline **miss** needs a demand on another row. This differs from the original RLP definition. Use `--legacy` for old mode 1 logs. Missing switch fields in baseline/legacy CSVs are blank, not zero.
- `rlp_switch_candidate` is the subset with an open bank and a baseline miss, before interlocks. For this path, keep the original selection if a queued read or write can hit the open row, or the bank is blocked by refresh or in a transition (`rlp_open_row_reject`). For both new-row paths, protect baseline rows with a demand or a bypass-capped entry (`rlp_base_row_reject`). Conflict, bypass limit, dependency and locality guards still apply.
- Successful overrides are `rlp_same_row_override` (hit), `rlp_closed_row_override` (already closed) and `rlp_switch_row_override` (open, baseline miss). Each candidate has one success or rejection outcome. Divide switch overrides by switch candidates for switch acceptance; divide all three overrides combined by read dispatches for total scheduling impact. Use N/A for zero denominators. These are station handshakes, not physical ACT commands or proof of faster retirement. SCG still owns PRE/ACT timing; requests arriving after dispatch cannot retarget an in-flight PRE.

## Passive late-demand observation (V2 mode 1)

The probe does **not** change the winner. Per bank, a dispatched prefetch owns the
single CommandGen slot until RD. Observe its first read PRE (`rlp_pf_need_pre`)
and first ACT (`rlp_pf_need_act`), not idle/refresh PREs or repeated ACTs after
refresh. `rlp_pf_dispatch_to_act_cycles` sums dispatch-to-ACT MC clocks at ACT.
A page hit without ACT contributes nothing. The probe uses the actual read
command acknowledgements, not command requests or CPU clock samples.

At ACT, sample live same-bank demand slots admitted **strictly after** the PF
station dispatch and **strictly before** ACT. Arrival means read-station enqueue,
not AXI acceptance or demand merged into an upstream MSHR. Count slots once,
not per waiting cycle. Two partitions of the same population:

- `rlp_late_demand_before_pre` (through the PRE edge), `rlp_late_demand_after_pre`
  (strictly after PRE), `rlp_late_demand_no_pre` (no observed PF PRE).
- `rlp_late_demand_same_row` and `rlp_late_demand_other_row` compare to the PF target.

`rlp_late_demand_eligible` counts all late alternate-row slots passing the shadow
closed-bank dependency, conflict, baseline row, bypass and locality guards. The
removed PF counts toward its own row. Apply V2's oldest-ready selection across
**all** other-row demands before the locality test, without retrying a loser.
`rlp_late_act_opportunity` and `rlp_early_act_opportunity` split successful shadow
winners into late and already present (including dispatch edge), at most one per
ACT. This assumes a read can retarget on that ACT; it does not reserve a port,
model a new arbitration pipeline or imply that the demand would retire earlier.

For a late winner only, carry its slot marker through dispatch and measure from
missed ACT to its actual RD issue (`rlp_late_demand_wait_cycles`,
`rlp_late_demand_wait_samples`). This is observed residual wait, **not** saved
cycles or full memory latency. Durations use 32-bit modular MC timestamps;
intervals must be shorter than 2^32 MC clocks. Counters sum both channels.
State survives ROI clean; arrivals are attributed at ACT, waits at RD. Thus a
sample can cross warmup and counts at different endpoints need not be equal.

`check-results.py` exports opportunity / PF ACT and late winners / station demand
as percentages, plus both mean intervals in MC clocks. The second percentage is
a windowed coverage estimate. Blank means missing legacy counters or zero divisor.
Use mode `0` for the public Base, `1 --legacy` for V1, `1` for V2 with this probe.

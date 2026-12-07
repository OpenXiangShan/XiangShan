# Time-Proportional Instruction Profiling (TIP) Attribution Design

This document proposes an attribution core for connecting Time-Proportional Instruction Profiling (TIP) to ChiselMap in XiangShan. The proposed attribution core is a standalone Chisel module. Connecting it to the V3 ROB and exposing it through CSRs, a PMU, or Linux `perf` are future work. The current [ChiselMap report](../README.md) uses the ROB metrics described below.

## 1. Goals and data flow

TIP accounts for execution time by distributing a fixed amount of weight per cycle across instructions. By comparison, instruction latency measures the elapsed time between events such as entering the pipeline and committing. The measured intervals of several instructions can overlap.

```text
ROB, commit, and exception events
  -> Event adapter provides precise PCs and ownership
  -> TipCounter classifies cycles and computes weights
  -> ChiselMap accumulates by (hart, pc, category)
  -> CSV/TXT export and offline symbolization
```

The TIP core classifies each cycle, selects the PC, and computes the increment. ChiselMap aggregates those increments by key.

### Comparison with the current ROB metrics

| Aspect           | Current ROB ChiselMap                                                                                                                                   | TIP proposal                                                                                                                 |
| ---------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------- |
| When it records  | Representative slot commits trigger counts and latency updates. Each cycle that the head waits for writeback contributes to the blockage tables.        | Classifies every cycle in the region of interest (ROI). Each cycle's weight is attributed or tracked as unassigned.          |
| What it counts   | `PC` and `PCRobHead` count events. `PCLatency` sums stage timestamp differences at commit. The blockage tables count cycles waiting for head writeback. | The cycle weight assigned to Computing, Stalled, Flushed, and Drained.                                                       |
| Which PC it uses | Commit and latency use the compressed slot's representative PC. Blockage uses the representative PC of the ROB head entry.                              | Uses an architectural instruction PC from a commit lane, the oldest valid in-flight instruction, or the precise flush owner. |
| How to read it   | Latency intervals can overlap. Head blockage measures one specific wait condition.                                                                      | The attributed and unassigned weights together account for every cycle in the ROI.                                           |

In V3, `PCRobBlock` and `PCRobUopBlock` both check for incomplete writeback and count the same cycles. TIP's Flushed and Stalled categories have their own conditions. Likewise, `PCLatency` measures cumulative residency from timestamp differences, so overlapping intervals can contribute more than one cycle of residency per elapsed cycle.

ChiselMap provides aggregation and the existing ROB metrics provide a point of comparison. TIP also needs a classifier and an adapter that supplies the exact commit set, the oldest instruction PC, the flush owner, and collection boundaries. Integration must establish that the compressed V3 ROB can supply the required information for each architectural instruction.

## 2. Event interface

The candidate module is `TipCounter(width, pcWidth, hartWidth, tableName)`. The adapter must supply the following inputs:

| Input            | Required meaning                                                                                                  | What to verify in V3                                                                                                                           |
| ---------------- | ----------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------- |
| `hart`           | The hart ID.                                                                                                      | `in.hartId`.                                                                                                                                   |
| `commit(i)`      | The PC of an architectural instruction that commits this cycle. Valid lanes are in program order.                 | `commitSlotValid` and `commitDebugUop` describe compressed representative slots. Verify how to recover the exact set of architectural commits. |
| `head`           | The PC of the oldest valid in-flight instruction when the ROB is nonempty, including the valid head after refill. | Check `deqPtr`, `debug_microOp`, compressed halves, and validity.                                                                              |
| `empty`          | The ROB is logically empty, excluding invalid entries left over during recovery.                                  | Check the empty condition together with the recovery state.                                                                                    |
| `commitFlush(i)` | A flag on a committing instruction that actually causes the ROB to drain.                                         | Preserve and retrieve flush metadata using the full ROB identity.                                                                              |
| `exceptionOwner` | The PC of the precise exception instruction this cycle.                                                           | Derive it from the precise exception position. A redirect alone does not identify the owner.                                                   |
| `clear`          | A collection boundary that clears both the hardware attribution state and the host aggregates.                    | Define how the emulator coordinates warmup and ROI boundaries.                                                                                 |

A younger branch can discover a misprediction while older instructions are still doing useful work. Charging all cycles after that redirect to the branch would overestimate the penalty. Track the full ROB identity, including pointer wrap, the compressed half, and validity, so slot reuse cannot attribute cycles to a stale PC.

## 3. Cycle classification and attribution

Classify each cycle using the first matching row:

| Category  | Condition                                                                 | Attribution                                                                  |
| --------- | ------------------------------------------------------------------------- | ---------------------------------------------------------------------------- |
| Computing | At least one instruction commits.                                         | Divide one cycle's weight equally among the committing instructions.         |
| Stalled   | No instruction commits and the ROB is nonempty.                           | Assign one cycle to the oldest valid in-flight instruction.                  |
| Flushed   | No instruction commits, the ROB is empty, and a valid flush owner exists. | Assign one cycle to the flush owner.                                         |
| Drained   | No instruction commits, the ROB is empty, and there is no flush owner.    | Defer the weight until the first instruction after refill identifies the PC. |

### 3.1 Exact integer weights for Computing

Let `W` be the maximum commit width and define `S = lcm(1, 2, ..., W)`. If `n` instructions commit in a cycle, each receives `S / n` units of `cycleUnits`. The total increment is always `S`, with no floating-point arithmetic or rounding.

For `W = 4`, `S = 12`. Two commits receive six units each, and three commits receive four units each. Consumers divide `cycleUnits` by `S` to convert to cycles. Provide `S` from the active configuration alongside the results.

### 3.2 Stalled

When nothing commits and the ROB is nonempty, charge the full weight `S` to the oldest valid in-flight instruction. This identifies the instruction holding up commit. Distinguishing cache misses, TLB misses, dependencies, or serialization requires reliable events for those causes. The instruction type alone cannot identify a cache miss.

### 3.3 Flushed and the OIR

The attribution core keeps the most recent commit or precise exception owner in an Outstanding Instruction Record (OIR). On an ordinary commit cycle, the youngest valid commit lane updates the OIR and its flush flag. A precise exception takes priority when updating the OIR, even if older instructions commit in the same cycle. Those commits still receive the Computing weight for that cycle. Later Flushed cycles are charged to the precise exception instruction. The exception owner can bypass the OIR register and be used in the same cycle.

The proposal uses one Flushed category for branch recovery, exceptions, and other flushes. Separating these causes requires reliable signals from the event adapter.

### 3.4 Drained and deferred attribution

When the ROB is empty and there is no flush owner, the frontend gap has no known PC. The core counts those cycles in `pending`. When a valid head reappears, the core assigns `pending * S` to that PC's Drained category and clears `pending`. The refill cycle can also contribute to Stalled or Computing, so settling Drained needs a separate output lane.

If simulation ends before refill, report the pending weight as Unassigned. Keeping it separate preserves accounting without inventing a PC.

## 4. Candidate hardware

The module takes commit events through `Vec[Valid[PC]]`, as well as the head, empty, flush and exception ownership, and clear signals. It holds the OIR and pending count across cycles and can send multiple ChiselMap updates in a cycle:

- Lanes `0` through `width - 1` emit one Computing update per valid commit.
- Lane `width` emits the Stalled or Flushed update.
- Lane `width + 1` settles pending Drained cycles on refill.

Each output lane drives its own key, validity, and value. ChiselMap groups by `(hart, pc, category)` and sorts by `cycleUnits`. A cycle with `clear` emits no increments and resets the OIR and pending count. The host C++ maps must reset at the same boundary. A change to the runtime collection switch alone leaves the attribution registers intact.

The candidate asserts that the pending counter and its conversion to weighted units fit their widths. It also checks that a nonempty cycle with no commits has a valid head PC. The adapter still needs separate checks that each PC identifies the correct instruction.

## 5. V3 integration limits

A compressed ROB half in V3 can represent several architectural instructions, and the current debug metadata does not retain every original PC. Exact architectural attribution requires at least one of these integration paths:

1. Disable ROB compression and relevant fusion in a validation configuration and verify that each event lane represents one architectural instruction.
2. Extend the metadata path to recover the exact commit set, original PCs, and program order.

Using the current representative slots alone yields a slot-based TIP-style profile. Label it as such even if the cycle accounting balances.

The adapter must also choose the oldest half that is still valid and in flight. If the former half has finished or committed while the latter remains in flight, choose the latter. Verify `entries.valid`, writeback state, and the full ROB pointer identity during recovery.

## 6. Validation and acceptance

Before integrating the candidate with V3, verify the following:

- Two, three, and four simultaneous commits receive the correct weights, including when several lanes share a PC.
- Every cycle of a nonempty stall is assigned to the actual oldest valid instruction.
- Older useful work that overlaps branch recovery does not add Flushed weight.
- Empty ROB cycles after a flush go to the correct OIR owner. Check same-cycle exception bypass and priority when an exception and older commits occur together.
- A refill settles the pending drain exactly once and can coincide with commits.
- Redirects, exceptions, half transitions, ROB pointer wrap, and slot reuse do not attribute weight to stale PCs.
- Reset, ROI clear, warmup, runtime collection gating, and stopping with pending drain are handled correctly.
- For each hart, `Computing + Stalled + Flushed + Drained + Unassigned = S * ROI cycles`.

Validate the core first. Then run small programs with both the candidate and a trusted event reference or trace, and compare individual attributions. A balanced total is necessary, and each cycle's weight must also reach the correct PC. Consider enabling the candidate by default only after validating both, together with the event contract.

A standalone directed RTL/DPI/C++ harness exercised nine cycles and 108 weighted units during development. It covered all four categories, simultaneous exception and commit events, and the clear boundary. Reproduction requires publishing the harness and its dependencies as independently reviewable test material. ROB adaptation and warmup integration still require validation.

## 7. Extensions

Aggregate by `(hart, pc, category)` first, then symbolize PCs offline and roll the results up by function. Call-stack flame graphs require dynamic call and return information or reliable stack traces in addition to PC hotspots. A sampled design also needs a weighting rule, a sampling policy, handling for pending drain and overflow, and evaluation of a CSR, PMU, or Linux `perf` interface.

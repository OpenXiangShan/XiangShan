# Frontend Functional Coverage Code

Use the SystemVerilog covergroups in `sv/` and their bindings in
`sv/zz_frontend_funcov_bind.sv` for Frontend functional coverage. Use the
corresponding VCS `Frontend.vdb` for coverage analysis and HIT audits.
Exclude legacy Toffee results from reporting, merging and sign-off.

## SV coverpoint authoring rules

- Every coverpoint must observe a meaningful scenario from the testpoint table;
  do not add placeholder points merely to match a target count.
- Write a readable predicate directly, or reference a condition with an explicit
  semantic name consistent with the existing module style.
- Do not hide coverpoint meaning behind numbered scenario bits such as
  `boundary_scenario[0]`, anonymous event codes, or generic hit flags. Renaming
  a flag alone does not establish that its predicate matches the testpoint.
- Keep necessary transaction history, but express its completed scenario through
  a meaningful condition name rather than exporting a numbered hit vector.

## Implementation map

`sv/address_translation_permission_funcov.sv` extends the existing
`frontend_atp_funcov_cg` with 19 address-boundary points. Its `boundary_*`
inputs pass through the existing hub/bind in `zz_frontend_funcov_bind.sv`.
Sampling uses the ITLB's delayed CSR context and request PC plus full FTQ
pointer; legal paths also observe PTE/PMP permissions. The last legal
halfword uses C.NOP as a known legal RVC witness. Saved-half and backpressure
scenarios retain transaction identity across cycles and cancel on flush or
context invalidation. Fault classification and GPA correctness remain checker
requirements. Coverage model status is maintained in the canonical testpoint
table.

SV temporal sampling follows the generated DUT's transaction boundaries:

- PTW history is retained per VPN, translation stage, ASID and VMID, and matched
  against response tags and page size. A retry preserves CSR/SFENCE history;
  another request cannot inherit it. Sector invalid-lane sampling also observes
  later accesses to invalid lanes of a previously returned sector.
- Attribute transitions use IFU S1 metadata and the request's full FTQ pointer,
  PC and invalidation epoch. Live PMA writes cannot rewrite a completed fetch's
  saved attribute. Only a new request in the SFENCE epoch, or to the redirect
  target in its epoch, consumes the corresponding pending event.
- A page-tail uncache redirect records its half PC/data; the half-state points
  sample the matching saved half when it reaches IFU S2. Cross-page exception
  delivery correlates that half with the adjacent page and its output FTQ owner.
- `NC_flush_with_response_cp` observes InstrUncache's entry response at the
  canceled IFU transaction; flush can suppress IfuUncacheUnit's later response.
  `NC_single_outstanding_backpressure_cp` observes busy plus input not ready:
  this producer suppresses a second valid while the first request is pending.
  First-page NC permission faults are observed before uncache acceptance;
  they do not require an outstanding entry or an entry's stale request address.
- InstrUncacheEntry has no IFU flush input. The MMIO flush points retain the
  canceled single entry through bus completion and sample its eventual idle
  state. They do not require the entry to become idle on the next cycle.
- RFR keeps raw uncache responses for tracking old outstanding requests, and
  associates their saved address/resend fields with registered `uncacheFinish`
  for normal writeback redirects. Recovery ends when the target is observed and
  old requests drain, or when another backend redirect supersedes it.
- IBuffer bypass PC offsets sample the registered cfVec following a real
  `useBypass` input handshake; they do not require another input handshake in
  the output cycle. Flush cancels that pending bypass observation.

## Retained Python and Toffee implementation

- `recorder.py`: `FrontendFuncovSampleHub` loads the legacy Toffee registry,
  coordinates event/cycle sampling, keeps shared snapshot/state, and forwards
  hits to an attached Toffee sink.
- `runtime_context.py`: stable public imports for `FrontendFuncovSampleHub`,
  registry definitions and provenance helpers.
- `toffee_bridge.py`: maps the legacy registry to Toffee `CovGroup`s and, when
  `TB_ENABLE_FUNCTIONAL_COVERAGE=1` (off by default), writes one native `funcov/toffee.funcov.json`
  at pytest session finish.
- `__init__.py`: shared registration and common predicate entry points.
- `py/`: Python predicate and native Toffee packages, organized by observation
  domain.

`py/icache/icache_data_ecc_ibuffer_funcov.py` observes the four Data-bank
injection leaves as request-owned input scenarios. Their four point mappings
own 47 bank-set distribution bins (BIN-1140–1186). Real refill and parity-only
SRAM readback must match physical reads and returned data/code; flush, other
exception and saved-half exclusions are tracked through IBuffer handoff.
Corrupt/Hwe delivery correctness remains in `env/checkers/icache_data_ecc_checker.py`.
The native adapter joins the same Toffee runtime and shared post-drive snapshot;
the directed testcase's JSON is diagnostic/checker evidence, not a second
coverage ledger.

`py/icache/icache_missunit_funcov.py` also tracks adjacent TileLink refill
transactions in `icache_missunit_refill/refill_exception_isolation`. One
testpoint owns six distribution bins (BIN-1187–1192): corrupt or denied on
beat 0, beat 1, or both, followed immediately by a clean refill on another
source/address. Native A/D inputs, MSHR keys and reset/flush controls establish
the condition in the shared post-drive snapshot. DUT exception isolation and
SRAM writes remain testcase assertions. A DUT checkpoint failure does not
invalidate a fully observed input condition: an independently verified SV HIT may coexist with a
failed testcase. Such a testpoint is not CLOSED.

Use
`src/test/python/Frontend/docs/03_funcov_model/skills.md` for testpoint,
sampling, report and HIT-evidence rules; use `src/test/python/Frontend/README.md`
for setup, artifact layout and script entrypoints.

## IFU maintenance checks

Add new SV mappings to the [testpoint table](../../docs/02_testpoint/Frontend_testpoint_v1.0.csv).
Run `test_canonical_sv_references_resolve_to_bound_covergroups` to check explicit
`sv-point:` references against bound SV definitions. This static check does
not establish a runtime HIT.

Keep [the pilot CSV](../../docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv)
at its original path for Toffee, historical audits and replay contracts that pin
its hash. New SV points need no pilot row.
The pilot uses the canonical testpoint table's `TP_ID`. Several bins can share
one testpoint when it owns a whole coverpoint. Identify each bin by
`(Coverage_Group, Coverpoint, Bin_Name)`. Historical rows without a coverpoint
leave `TP_ID` empty. `Legacy_Bin_ID` preserves each Toffee identifier for old
reports and markers. `Previous_Bin_ID` records four earlier aliases that were
reassigned, so it is only for historical reference.
Design constraints and unresolved testpoint premises live in section 2.3 of
the [verification plan](../../docs/01_testplan/Frontend_BT_验证方案.md), not in a
second status table or registry. Use the following implementation and executable checks for maintenance.

| Concern | Implementation / executable check |
| --- | --- |
| Legacy Toffee mappings | [pilot schema tests](../../tests/py/jiabowen/test_functional_coverage_pilot_schema.py) |
| Aggregate response, S1 index/stitch, registered S2 payload | [cacheable pipeline sampler](py/ifu/cacheable_pipeline_funcov.py) and [tests](../../tests/py/jiabowen/test_ifu_cacheable_pipeline_functional_coverage.py); retain missing-index/predecode, transaction-mismatch and flush negatives. |
| Raw selector versus effective cross-block owner | [two-fetch tests](../../tests/py/jiabowen/test_two_fetch_functional_coverage.py) and [compact sampler tests](../../tests/py/jiabowen/test_ifu_compact_functional_coverage.py); reject defaulted cross flags and ownerized raw selectors. |
| BIN-874 first-owner clipping | [DUT checker](../../tests/py/jiabowen/test_ifu_first_owner_clip_v3_dut.py) preserves trained preceding blocks and changes only the first owner's JAL in a late dual-fetch pair. Require valid preclip raw block-one slots, complete first-owner output and zero second-owner enqueue bits, then check held payload, first FTQ redirect, PC/instruction/predecode/offset and sequential recovery. [Negative contracts](../../tests/py/jiabowen/test_ifu_first_owner_clip_contract.py) reject partial owner observability, second-slot enqueue leakage, invalid metadata and duplicate marks. The legacy PredChecker node calls the same scenario. Generic monitor observations are valid presentations, not accepted transfers under backpressure: the independent recovery checker samples physical pre-drive decodeCanAccept, requires resumingVType=0, and checks every accepted lane against the fixed program sequence. Resolve actual IBuffer consumption controls against the selected build contract. |
| BIN-814 mutually exclusive IFU observations | [BPU S3 flush contract](../../tests/py/jiabowen/test_ifu_bpu_s3_flush_v3_contract.py) checks source RTL, generated RTL and inventory; this does not count as a DUT HIT. |
| BIN-940 causal half-RVI recovery | [delivery negative/contract tests](../../tests/py/jiabowen/test_ifu_invalid_taken_half_delivery_funcov.py) and [DUT recovery test](../../tests/py/jiabowen/test_ifu_predchecker_v3_dut.py): checked invalidTaken writeback → S0 acceptance → S1 saved-half stitch/predecode → fired S2/IBuffer payload. Require continuous sampling and cancellation handling before the backend skip guard. Recovery endOffset is fetch-relative zero, not the original redirect offset. Generated S1 instruction.isRvc is the source of S2 pdInfo.isRVC; record actual paths, never synthesize missing pdInfo wires. |
| BIN-973 taken-form candidates | [compact sampler](py/ifu/compact_funcov.py): distinguish raw taken forms from same-transaction no-fault candidates; accumulate required JALR/CALL/RET forms within one run. Architectural execution alone is not a predicted-taken witness. |
| BIN-954 exception metadata | [Component/negative tests](../../tests/py/jiabowen/test_ifu_exception_metadata_funcov.py) and [DUT tests](../../tests/py/jiabowen/test_ifu_exception_metadata_v3_dut.py): normal satpFlush delivery must not require an exception; GPF address writes require actual GPF, matching FTQ/address/nonleaf metadata; cross-page proof requires a page-tail RVI half and the adjacent page. Store completed per-component transaction witnesses in `sampler_diagnostics.exception_metadata`, including actual paths and missing-probe diagnostics. All five components must occur in one run; independent component PASS artifacts cannot be combined into a HIT. The one-run regression requires hardware/software reset synchronization, guarded monitor clearing and separate phase checker results. |
| Backend reset epoch | [Reset unit/negative tests](../../tests/py/environment/test_backend_hardware_reset_contract.py) and [DUT reset canary](../../tests/py/jiabowen/test_backend_reset_epoch_v3_dut.py) exercise stale FTQ/PC and queued-action invalidation, new-epoch stale guards, preserved errors/config/RNG/trace cursor and cumulative statistics. Reset must not erase completed coverage witnesses, but must invalidate in-flight transaction state. FTQ commit must reference a fresh post-reset entry. |
| FrontendTrigger capability versus closure | [Probe-gap negatives](../../tests/py/jiabowen/test_ifu_frontend_trigger_probe_gaps.py) cover all config fields/slots, absent versus unreadable handles, history cancellation and persistence beyond the 128-entry risk tail. Unknown timing remains `None`: the five real fields can support BIN-927/928,996–999,1001–1003, but BIN-1000 still requires observed timing. `sampler_diagnostics.frontend_trigger_config_gap` records missing fields, actual affected bins and attempted paths. [Directed tests](../../tests/py/jiabowen/test_ifu_frontend_trigger_v3_dut.py) separately declare the current PC contract and legacy timing contract, with independent config/lane/action/flush checkers. The [ABI canary](../../tests/py/jiabowen/test_ifu_frontend_trigger_capability_v3_dut.py) remains untargeted diagnostic evidence, never backannotation. |
| Trigger redirect sampling | The backend cfVec recovery guard must not hide held S2 trigger flush. Use registered S2 PC plus the real output foldpc and FTQ identity. Check actual full-PC output availability against the selected build inventory. `test_frontend_trigger_sampler_requires_held_pc_ftq_identity_at_redirect_flush` rejects wrong PC/foldpc/FTQ and exercises the guarded dispatcher with/without timing. Reset clears temporal Trigger state. Check new-path instruction/action delivery after the actual DUT flush, not merely after queuing an injected backend event. |
| TL-A user bits and late old responses | [InstrUncache producer tests](../../tests/py/jiabowen/test_ifu_instr_uncache_owner_functional_coverage.py) retain missing/changing user-field and stale-response negatives; [attribute DUT test](../../tests/py/jiabowen/test_ifu_instr_uncache_attribute_stability_v3_dut.py) must use actual exposed fields. |
| BPU and shared depth negative scenarios | [DUT canaries](../../tests/py/jiabowen/test_bpu_v3_negative_dut.py) cover all-not-taken, PrefetchDepth full/wrap/flush, mBTB compareBits and BTB lower-target semantics. Their presence is not a passing-run claim. |

For each build, resolve and record the actual semantic-port/flat-alias/fallback
path and sampling phase. A name in a source file or inventory alone does not
prove that a fallback has the same runtime meaning. Keep diagnostic events
out of primary HIT evidence; preserve exact target, current provenance and
the run's checker/monitor results when replaying a candidate.

#include "VStreamHistoryTestTop.h"
#include "verilated.h"
#include <array>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <stdexcept>
#include <string>

static VStreamHistoryTestTop dut;
static uint64_t cycle = 0;
static void edge() {
  dut.clock = 1; dut.eval();
  dut.clock = 0; dut.eval();
  ++cycle;
}
static void check(uint64_t got, uint64_t want, const char *field) {
  if (got != want) throw std::runtime_error("cycle " + std::to_string(cycle) + " " + field +
    " got " + std::to_string(got) + " expected " + std::to_string(want));
}
static void reset() {
  dut.io_train_valid = 0; dut.io_nativeTrain = 0; dut.io_flush = 0;
  dut.io_singleTrain_valid = 0; dut.io_singleCandidate_valid = 0;
  dut.io_candidates_0_valid = dut.io_candidates_1_valid = dut.io_candidates_2_valid = 0;
  dut.io_dense_flush = dut.io_dense_pcReset_valid = dut.io_dense_history_valid = 0;
  dut.io_dense_alloc = dut.io_dense_freshUpdate = dut.io_dense_nativeAfter = 0;
  dut.reset = 1; for (int i = 0; i < 4; ++i) edge(); dut.reset = 0; dut.eval();
}
// Drive S0 and S2 independently, as they can refer to different PCs in one cycle.
static void singleHistoryChecks() {
  reset();
  const uint64_t pc = 0x408ba;
  auto source = [&](uint64_t pcId, unsigned region) {
    dut.io_singleTrain_valid = 1;
    dut.io_singleTrain_bits_pc = pcId;
    dut.io_singleTrain_bits_region = region & 32767;
  };
  auto candidate = [&](uint64_t pcId, unsigned region) {
    dut.io_singleCandidate_valid = 1;
    dut.io_singleCandidate_bits_pc = pcId;
    dut.io_singleCandidate_bits_region = region & 32767;
    dut.io_singleCandidate_bits_targets_0 = (region + 40) & 32767;
    dut.io_singleCandidate_bits_targets_1 = (region + 60) & 32767;
    dut.io_singleCandidate_bits_bitmaps_0 = dut.io_singleCandidate_bits_bitmaps_1 = 3;
    dut.io_singleCandidate_bits_decreasing = 0;
  };
  auto advance = [&]() {
    edge();
    dut.io_singleTrain_valid = dut.io_singleCandidate_valid = 0;
    dut.eval();
  };
  auto visit = [&](unsigned r) { source(pc, r); advance(); };
  auto state = [&](unsigned span, unsigned pred, unsigned conf, unsigned over) {
    check(dut.io_singleState_span, span, "inclusive span");
    check(dut.io_singleState_length, pred, "prediction");
    check(dut.io_singleState_confidence, conf, "confidence");
    check(dut.io_singleState_overruns, over, "overruns");
  };

  candidate(pc, 32765); dut.io_singleCandidate_valid = 0;
  visit(32765); check(dut.io_singleHit, 0, "ordinary training cannot allocate");
  candidate(pc, 32765); advance();
  visit(32767); visit(0); state(4, 0, 0, 0);
  visit(20); visit(30); state(1, 0, 0, 0); // discard partial first segment and singleton
  visit(31); visit(32); visit(31); state(3, 0, 0, 0); // allow one-region lag
  visit(32767); state(1, 3, 1, 0);
  candidate(pc, 32767);
  dut.io_singleCandidate_bits_targets_0 = 1; // distance 2 across wrap
  dut.io_singleCandidate_bits_targets_1 = 2; // exclusive end
  dut.eval(); check(dut.io_singleAllow_0, 1, "wrapped target inside");
  check(dut.io_singleAllow_1, 0, "wrapped target outside");
  advance();
  visit(32766); visit(32765);
  candidate(pc, 32765); dut.io_singleCandidate_bits_decreasing = 1;
  dut.io_singleCandidate_bits_targets_0 = 32765; dut.io_singleCandidate_bits_targets_1 = 0;
  dut.eval(); check(dut.io_singleAllow_0, 1, "reverse target inside");
  check(dut.io_singleAllow_1, 0, "reverse target behind start"); advance();
  visit(32764); state(4, 3, 1, 0); visit(32763); state(5, 5, 0, 1);
  for (int r = 32762; r >= 32757; --r) visit(r);
  candidate(pc,32757); dut.eval(); state(11, 11, 0, 1);
  check(dut.io_singleAllow_0 && dut.io_singleAllow_1, 1, "growing segment passes both levels");
  advance(); visit(200); state(1, 11, 1, 1);
  for (int j = 0; j < 4; ++j) {
    int base = 200 + 100 * j;
    visit(base + 1); visit(base + 2);
    if (j & 1) visit(base + 3);
    visit(base + 100);
    state(1, j == 3 ? 4 : 11, 1, 1);
  }
  for (int r = 601; r <= 607; ++r) visit(r);
  state(8, 8, 0, 2);
  visit(900); visit(901); visit(1000); state(1, 8, 1, 2);
  check(dut.io_singleState_confirmations, 0, "bimodal guard rejects short shrink");
  dut.io_flush = 1; source(pc, 1001); candidate(pc + 2, 1010); advance();
  dut.io_flush = 0; dut.eval(); check(dut.io_singleHit, 0, "no admission on flush");
  candidate(pc, 1010); dut.eval(); check(dut.io_singleHit, 1, "history survives flush");
  check(dut.io_singleState_open, 0, "flush closed frontier");
  check(dut.io_singleState_length, 8, "flush retained prediction");
  check(dut.io_singleAllow_0 && dut.io_singleAllow_1, 1, "closed frontier bypass");
  advance();

  reset(); candidate(pc, 0); advance();
  for (int r = 1; r <= 1021; ++r) visit(r);
  state(1022, 0, 0, 0);
  visit(1023); state(1023, 1023, 0, 0); // +2 saturates without wrapping
  visit(1024); check(dut.io_singleState_head, 1024, "head still advances at INF");
  check(dut.io_singleAllow_0 && dut.io_singleAllow_1, 1, "INF passes both levels");

  // With four full ways the old tree points to way zero. S0 touches that
  // way in the same cycle as a distinct S2 miss; the new victim is way two.
  reset();
  for (int i = 0; i < 4; ++i) { candidate(0x202 + 512*i, i); advance(); }
  source(0x202,1); candidate(0xa02,30); advance();
  for (int i = 0; i <= 4; ++i) {
    candidate(0x202 + 512*i, 0); dut.io_singleCandidate_valid = 0; dut.eval();
    check(dut.io_singleHit, i != 2, "same-set S0 touch before S2 allocation");
  }
  std::cout << "S3 single-64 boundary and PLRU checks PASS\n";
}
// Drive the native pre-write count, exactly as S1 presents it to the credit policy.
static void denseCreditChecks() {
  reset();
  const unsigned k = dut.io_confirmBlocks;
  if (k != 3 && k != 4) throw std::runtime_error("unexpected confirmation threshold");
  const unsigned pc = 9;
  dut.io_dense_history_valid = 1;
  dut.io_dense_history_bits = pc;
  auto alloc = [&](unsigned slot, unsigned first, unsigned victimCount) {
    dut.io_dense_index = slot;
    dut.io_dense_block = first;
    dut.io_dense_oldCount = victimCount;
    dut.io_dense_alloc = 1;
    dut.io_dense_freshUpdate = 0;
    dut.eval(); check(dut.io_dense_send, 0, "no L1 at allocation");
    edge(); dut.io_dense_alloc = 0;
  };
  auto update = [&](unsigned block, unsigned count, bool fresh, bool native, bool send, bool down = false) {
    dut.io_dense_block = block;
    dut.io_dense_oldCount = count;
    dut.io_dense_freshUpdate = fresh;
    dut.io_dense_nativeAfter = native;
    dut.eval(); check(dut.io_dense_send, send, "credit gate");
    if (send) check(dut.io_dense_decreasing, down, "confirmed direction");
    edge(); dut.io_dense_freshUpdate = dut.io_dense_nativeAfter = 0;
  };
  auto confirm = [&](unsigned first, int dir, bool send) {
    for (unsigned j = 1; j < k; ++j)
      update(first + dir * int(j), j, true, false, send && j == k - 1, dir < 0);
  };

  alloc(0, 15, 0);
  update(15, 1, false, false, false); // duplicate does not advance
  confirm(15, -1, true);
  dut.io_dense_history_bits = pc + 1;
  update(15 - k, k, true, false, false); // same region, different PC
  dut.io_dense_history_bits = pc;
  update(14 - k, k + 1, true, false, true, true);
  update(8, 7, true, true, false); // native takeover still earns the one reward
  alloc(0, 0, 8);
  confirm(0, 1, true);
  alloc(0, 0, k); // sparse eviction, 3 -> 2
  confirm(0, 1, true);
  alloc(0, 0, k); // sparse eviction, 2 -> 1
  confirm(0, 1, false);
  update(7, 7, true, false, false); // denied region cannot restore its owner
  alloc(0, 0, 8);
  confirm(0, 1, false);

  // Replacing a PC resets its score and cancels every pending Region it owned.
  dut.io_dense_pcReset_valid = 1; dut.io_dense_pcReset_bits = pc; edge();
  dut.io_dense_pcReset_valid = 0;
  alloc(0, 0, k); confirm(0, 1, true);
  alloc(1, 0, 0); confirm(0, 1, true);
  dut.io_dense_pcReset_valid = 1;
  alloc(1, 0, k); // cancellation wins over a same-owner penalty
  dut.io_dense_pcReset_valid = 0;
  dut.io_dense_index = 0; update(k, k, true, false, false);
  alloc(0, 0, k + 1); confirm(0, 1, true);
  dut.io_dense_flush = 1; alloc(0, 0, k);
  dut.io_dense_flush = 0; confirm(0, 1, false); // cannot claim a pre-flush Region
  alloc(0, 0, k); confirm(0, 1, true); // flush did not debit
  alloc(0, 0, 6); confirm(0, 1, true); // 6..7 neutral
  alloc(0, 15, 8);
  update(0, k-1, true, false, false); // block offsets are signed, not modulo 16
  update(14, k, true, false, false);  // missed K, no late confirmation
  alloc(0, 0, k+1);
  update(1, k-1, true, true, false); // native inheritance wins on the confirming access
  std::cout << "Dense K=" << k << " credit, direction, ownership and flush checks PASS" << std::endl;
}
int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  if (argc != 2) return 2;
  try {
    denseCreditChecks();
    singleHistoryChecks();
    reset(); cycle = 0;
    std::ifstream input(argv[1]);
    if (!input) throw std::runtime_error("cannot open vectors");
    std::array<uint64_t, 27> v{};
    while (input >> v[0]) {
      for (size_t i = 1; i < v.size(); ++i) if (!(input >> v[i])) throw std::runtime_error("short vector");
      dut.io_train_valid = v[0]; dut.io_train_bits_eligible = v[1];
      dut.io_train_bits_pc = v[2]; dut.io_train_bits_vaddr = v[3] << 6;
      dut.io_flush = v[4];
#define CAND(L, OFF) dut.io_candidates_##L##_valid = 1; dut.io_candidates_##L##_region = v[OFF] >> 4; dut.io_candidates_##L##_bitmap = v[OFF+1];
      CAND(0, 5); CAND(1, 8); CAND(2, 11);
      dut.eval();
      check(dut.io_allow_0, v[7], "allow L1");
      check(dut.io_allow_1, v[10], "allow L2");
      check(dut.io_allow_2, v[13], "allow L3");
#define STATE(NAME, I) check(dut.io_inspect_##NAME, v[I], #NAME)
      STATE(valid, 14);
      if (v[14]) {
      STATE(frontier, 15); STATE(span, 16); STATE(offset, 17);
      STATE(streamDirection, 18); STATE(censored, 19); STATE(overflow, 20); STATE(epoch, 21); STATE(length, 22);
#if HISTORY_POLICY != 1
      STATE(second, 23);
#endif
      STATE(historyDecr, 24); STATE(confidence, 25); STATE(tag, 26);
      }
      edge();
    }
    std::cout << "Policy " << HISTORY_POLICY << ": " << cycle << " differential cycles PASS\n";
    reset();
    std::array<uint64_t, 3> original{}, filtered{}, blocked{};
    unsigned forwardEarly = 0, backwardEarly = 0;
    auto observe = [&]() {
      if (dut.io_filteredEarly) {
        check(dut.io_filtered_0_valid, 1, "early marker aligned with L1");
        check(dut.io_original_0_valid, 0, "only inactive native groups can issue early");
        auto va = dut.io_filtered_0_bits_trigger_va;
        bool down = dut.io_filtered_0_bits_trigger_pc == 0x80001004ULL;
        int64_t block = (va >> 6) + (down ? -64 : 64);
        unsigned bit = block & 15;
        unsigned mask = down ? ((1u << bit) | ((1u << bit) >> 1)) : ((3u << bit) & 0xffff);
        check(dut.io_filtered_0_bits_region, block >> 4, "early L1 fixed 4 KiB");
        check(dut.io_filtered_0_bits_bit_vec, mask, "early L1 direction and width");
        ++(down ? backwardEarly : forwardEarly);
      }
#define OBS(L) if (dut.io_original_##L##_valid) ++original[L]; \
      if (dut.io_filtered_##L##_valid) { \
        check(dut.io_original_##L##_valid, 1, "no extra native candidates"); \
        check(dut.io_filtered_##L##_bits_region, dut.io_original_##L##_bits_region, "native target preserved"); \
        check(dut.io_filtered_##L##_bits_bit_vec, dut.io_original_##L##_bits_bit_vec, "native bitmap preserved"); \
        ++filtered[L]; \
      } else if (dut.io_original_##L##_valid) ++blocked[L];
      if (!dut.io_filteredEarly) { OBS(0); }
      OBS(1); OBS(2);
    };
    auto tick = [&]() { dut.eval(); observe(); edge(); };
    for (int phase = 0; phase < 3; ++phase) {
      for (int segment = 0; segment < 12; ++segment) {
        int length = phase == 2 ? 96 : 8;
        int sign = phase == 1 ? -1 : 1;
        uint64_t base = 0x80000000ULL + phase * 0x10000000ULL + segment * 0x100000ULL;
        for (int b = 0; b < length * 16; ++b) {
          dut.io_nativeTrain = 1; dut.io_nativePC = 0x80001000ULL + phase * 4;
          dut.io_nativeVA = base + sign * int64_t(b * 64);
          dut.eval();
          int guard = 0;
          while (!dut.io_nativeReady) { tick(); if (++guard > 20) throw std::runtime_error("native deadlock"); }
          tick();
          dut.io_nativeTrain = 0; tick(); tick();
        }
      }
    }
    dut.io_nativeTrain = 0; for (int i = 0; i < 10; ++i) tick();
    for (int l = 0; l < 3; ++l) {
      if (l == 0) check(filtered[l], original[l], "L1 always passes");
      if (!original[l] || !filtered[l] || (l > 0 && !blocked[l])) throw std::runtime_error("unexercised native level " + std::to_string(l+1));
      std::cout << "L" << l+1 << " native=" << original[l] << " allowed=" << filtered[l] << " blocked=" << blocked[l] << '\n';
    }
    if (!forwardEarly || !backwardEarly) throw std::runtime_error("missing early direction");
    check(filtered[1], 12366, "unchanged S3 L2 history decisions");
    check(filtered[2], 9166, "unchanged S3 L3 history decisions");
    std::cout << "Additional early L1 groups: forward=" << forwardEarly << " backward=" << backwardEarly << '\n';
    std::cout << "Stream integration PASS\n";
  } catch (const std::exception &e) { std::cerr << e.what() << '\n'; return 1; }
  dut.final();
}

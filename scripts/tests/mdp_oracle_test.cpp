/***************************************************************************************
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2025-2026 Beijing Institute of Open Source Chip
*
* DiffTest is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

// Build after MdpOracleConfig elaboration; see docs/mdp-oracle.md.
#include "../../src/main/resources/mdp_oracle/mdp_oracle.cpp"

// Use the generated ABI and real pinned NEMU, without constructing an RTL model.
const char *difftest_ref_so = nullptr;
uint64_t PMEM_BASE = 0x80000000, FIRST_INST_ADDRESS = 0x80000000;
flash_device_t flash_dev{};
SimMemory *simMemory = nullptr;
SimMemory::~SimMemory() = default;
class TestMemory : public SimMemory {
public:
  TestMemory() : SimMemory(16UL << 20) {}
  uint64_t get_img_size() override { return 0; }
  void clone(std::function<void(void *, size_t)>, bool) override {}
  uint64_t &at(uint64_t) override { static uint64_t unused; return unused; }
};

AbstractRefProxy::AbstractRefProxy(int, size_t size, const char *, const char *)
    : handler(dlopen(difftest_ref_so, RTLD_NOW | RTLD_DEEPBIND)) {
  assert(handler);
#define LOAD_TEST(this_func, ref_func, ret, ...) \
  this_func = reinterpret_cast<decltype(this_func)>(dlsym(handler, #ref_func));
  REF_ALL(LOAD_TEST)
  REF_OPTIONAL(LOAD_TEST)
#undef LOAD_TEST
  assert(ref_init_v2 && ref_set_ramsize);
  ref_set_ramsize(size);
  ref_init_v2(sizeof(ref_state_t));
}
AbstractRefProxy::~AbstractRefProxy() { dlclose(handler); }
RefProxy::~RefProxy() = default;

static void window_tests() {
  Oracle o;
  o.initialized = true;
  auto &load = o.insts[1];
  load.annotated = true;
  load.truth.kind = 1;
  load.truth.known = true;
  uint64_t cases = 0;
  for (unsigned head = 0; head < 256; ++head) {
    for (unsigned length = 0; length <= 128; ++length) {
      for (unsigned pattern = 0; pattern < 4; ++pattern) {
        o.head = head;
        load.truth.pa = 0x1007;
        load.truth.bytes = 8;
        uint64_t expected = 1;
        for (unsigned i = 0; i < length; ++i) {
          unsigned ptr = (head + i) % 256;
          auto &s = o.stores[ptr];
          s.seq = 1000 + i;
          s.scalar = true;
          s.saved.kind = 2;
          s.saved.known = true;
          s.saved.bytes = 1U << (i % 4);
          s.saved.pa = 0x1000 + (i * 3 + pattern) % 48;
          bool overlap = false;
          for (unsigned a = 0; a < 8; ++a) {
            for (unsigned b = 0; b < s.saved.bytes; ++b) overlap |= 0x1007 + a == s.saved.pa + b;
          }
          if (overlap) expected = 3 | (ptr << 8);
        }
        if (pattern == 3 && length) { o.stores[head].saved.known = false; expected = 0; }
        assert(o.query(0, 1, (head + length) % 256) == expected);
        ++cases;
      }
    }
  }
  o.head = 4;
  assert(o.query(0, 1, 3) == 1); // all older stores have dequeued
  load.truth.known = false;
  assert(o.query(0, 1, 4) == 0);
  o.initialized = false;
  o.insts.clear();
  for (uint64_t sn = 10; sn < 13; ++sn) o.insts[sn].pc = 0x80000000 + (sn - 10) * 4;
  // Three architecture instructions: two in the former half, one in the latter.
  o.apply({1, 2, 0, {10, 3, 254, 255, 6, 3, 2}});
  o.apply({1, 2, 1, {12, 2, 255, 0, 6, 3, 2}});
  assert(o.insts[10].rob == 3 && o.insts[11].rob == 3 && o.insts[12].rob == 2);
  assert(o.stores[254].seq == 10 && o.stores[255].seq == 12);
  o.apply({2, 0, 0, {3, 0}}); // keep former; squash latter
  assert(o.insts.count(10) && o.insts.count(11) && !o.insts.count(12));
  assert(o.stores[254].seq == 10 && !o.stores[255].seq);
  o.apply({3, 0, 0, {3, 1}}); // replay former
  assert(o.insts.empty() && !o.stores[254].seq);
  assert(after_rob(1, (159 << 1) | 1 | 512)); // ROB wrap
  assert(!after_rob((159 << 1) | 1 | 512, 1));
  o.insts[20].bound = true;
  o.insts[20].pc = 0x80001234;
  o.arch_event(0x80001234, false);
  assert(o.insts[20].retired && o.resync);
  printf("PASS %lu full-SQ/byte-overlap/unknown cases, compressed ROB squash and wrap\n", cases);
}

static void partial_overlap_tests() {
  Oracle o;
  o.mode = 3;
  o.initialized = true;
  o.head = 10;
  auto &load = o.insts[50];
  load.annotated = true;
  load.truth.kind = 1;
  load.truth.known = true;
  load.truth.pa = 0x1000;
  load.truth.bytes = 8;
  o.stores[10] = {48, true, {0, 0, 0x1000, 0, 8, 2, true, false}};
  o.stores[11] = {49, true, {0, 0, 0x1004, 0, 4, 2, true, false}};
  assert(o.query(0, 50, 12) == (3 | (11 << 8)));
  printf("PASS partial-overlap wait selects youngest store and leaves older overlap for RAW recovery\n");
}

static void bind_one(Oracle &o, uint64_t seq, uint16_t rob, uint64_t pc) {
  o.apply({1, 1, 0, {seq, pc}});
  o.apply({2, 2, 0, {seq, rob, 0, 0, 1, 1, 0}});
}

static void interrupt_lifecycle_tests(RefProxy &main) {
  uint32_t code[] = {0x0020b023, 0x0000b183}; // sd x2,0(x1); ld x3,0(x1)
  uint32_t handler[] = {0x00100313, 0x30200073}; // addi x6, x0, 1; mret
  uint64_t data = 0;
  main.ref_memcpy(PMEM_BASE, code, sizeof(code), DUT_TO_REF);
  main.ref_memcpy(PMEM_BASE + 0x11c, handler, sizeof(handler), DUT_TO_REF);
  main.ref_memcpy(PMEM_BASE + 4096, &data, sizeof(data), DUT_TO_REF);
  ref_state_t state{};
  ref_state_t after{};
  main.ref_regcpy(&state, REF_TO_DUT, false);
  state.pc = PMEM_BASE;
  state.csr.privilegeMode = 3;
  state.csr.mtvec = PMEM_BASE + 0x101; // vectored machine-timer entry is base + 7*4
  state.csr.mstatus = 1UL << 3;
  state.csr.mie = 1UL << 7;
  state.xrf.value[1] = PMEM_BASE + 4096;
  state.xrf.value[2] = 42;
  state.xrf.value[5] = 0x5555;
  state.xrf.value[7] = 0x7777;
  main.ref_regcpy(&state, DUT_TO_REF, true);
  main.ref_exec(1); // retire the older store; leave its following load in flight

  Oracle o;
  o.mode = 3;
  o.initialized = true;
  o.ref.start(main);
  bind_one(o, 10, 3, PMEM_BASE + 4);
  assert(o.insts[10].annotated && o.insts[10].truth.kind == 1);
  o.arch_event(PMEM_BASE + 4, true);
  main.ref_regcpy(&state, REF_TO_DUT, false);
  state.pc = PMEM_BASE + 0x11c;
  state.csr.mepc = PMEM_BASE + 4;
  state.csr.mcause = (1UL << 63) | 7;
  state.csr.mstatus &= ~(1UL << 3);
  main.ref_regcpy(&state, DUT_TO_REF, true);
  main.ref_regcpy(&after, REF_TO_DUT, false);
  assert(after.pc == PMEM_BASE + 0x11c);
  assert(after.csr.mepc == PMEM_BASE + 4);
  assert(after.xrf.value[5] == 0x5555 && after.xrf.value[7] == 0x7777);
  o.sync(main);

  bind_one(o, 11, 5, PMEM_BASE + 0x11c);
  o.retire(main);
  main.ref_exec(1);
  main.ref_regcpy(&after, REF_TO_DUT, false);
  assert(after.xrf.value[6] == 1);
  bind_one(o, 12, 7, PMEM_BASE + 0x120);
  o.retire(main);
  main.ref_exec(1); // mret returns to the interrupted load
  o.sync(main);
  main.ref_regcpy(&after, REF_TO_DUT, false);
  assert(after.pc == PMEM_BASE + 4);
  assert(after.xrf.value[5] == 0x5555 && after.xrf.value[7] == 0x7777);
  printf("PASS vectored timer entry, live-register preservation, handler progress and mret retry\n");
}

static void atomic_resync_tests(RefProxy &main) {
  uint32_t code[] = {0x100532af, 0x18b5332f, 0x00b533af}; // lr.d; sc.d; amoadd.d
  uint64_t data = 7;
  main.ref_memcpy(PMEM_BASE, code, sizeof(code), DUT_TO_REF);
  main.ref_memcpy(PMEM_BASE + 4096, &data, sizeof(data), DUT_TO_REF);
  ref_state_t state{};
  main.ref_regcpy(&state, REF_TO_DUT, false);
  state.pc = PMEM_BASE;
  state.csr.privilegeMode = 3;
  state.xrf.value[10] = PMEM_BASE + 4096;
  state.xrf.value[11] = 8;
  main.ref_regcpy(&state, DUT_TO_REF, true);

  Oracle o;
  o.mode = 3;
  o.initialized = true;
  o.ref.start(main);
  for (unsigned i = 0; i < 3; ++i) {
    uint64_t seq = 20 + i;
    bind_one(o, seq, 2 * i + 3, PMEM_BASE + i * 4);
    assert(o.insts[seq].annotated && o.insts[seq].truth.barrier);
    o.retire(main);
    assert(o.resync);
    main.ref_exec(1);
    o.sync(main);
  }
  uint64_t result;
  main.ref_memcpy(PMEM_BASE + 4096, &result, sizeof(result), REF_TO_DUT);
  main.ref_regcpy(&state, REF_TO_DUT, false);
  assert(result == 16 && state.xrf.value[5] == 7 && state.xrf.value[6] == 0 && state.xrf.value[7] == 8);
  assert(o.resets == 3);
  printf("PASS LR/SC and AMO trigger reference resynchronization\n");
}

static void nemu_tests(const char *so) {
  difftest_ref_so = so;
  TestMemory memory;
  simMemory = &memory;
  RefProxy main(0, memory.get_size());
  ref_state_t state{};
  main.ref_regcpy(&state, REF_TO_DUT, false);
  state.pc = PMEM_BASE;
  state.csr.privilegeMode = 3;
  state.xrf.value[1] = PMEM_BASE + 4096;
  state.xrf.value[2] = 0x123456789abcdef0;
  main.ref_regcpy(&state, DUT_TO_REF, true);
  uint32_t code[] = {0x0020b023, 0x0000b183, 0x30001073}; // sd; ld; CSR barrier
  main.ref_memcpy(PMEM_BASE, code, sizeof(code), DUT_TO_REF);
  uint64_t zero = 0;
  main.ref_memcpy(PMEM_BASE + 4096, &zero, 8, DUT_TO_REF);
  check_private_ram();
  Lookahead child;
  child.start(main);
  auto batch = child.read();
  assert(batch.count == 3 && batch.records[2].barrier);
  assert(batch.records[0].kind == 2 && batch.records[0].known && batch.records[0].pa == PMEM_BASE + 4096);
  assert(batch.records[1].kind == 1 && batch.records[1].known && batch.records[1].pa == PMEM_BASE + 4096);
  ref_state_t after{};
  main.ref_regcpy(&after, REF_TO_DUT, false);
  assert(!memcmp(&state, &after, sizeof(state)));
  uint64_t data;
  main.ref_memcpy(PMEM_BASE + 4096, &data, 8, REF_TO_DUT);
  assert(data == 0);
  child.stop();
  main.ref_exec(1);
  main.ref_exec(1);
  main.ref_regcpy(&after, REF_TO_DUT, false);
  main.ref_memcpy(PMEM_BASE + 4096, &data, 8, REF_TO_DUT);
  assert(data == state.xrf.value[2] && after.xrf.value[3] == data);

  main.ref_regcpy(&state, DUT_TO_REF, true);
  main.ref_memcpy(PMEM_BASE + 4096, &zero, 8, DUT_TO_REF);
  {
    Oracle o;
    o.initialized = true;
    o.ref.start(main);
    o.apply({1, 1, 0, {1, PMEM_BASE}});
    o.apply({1, 1, 1, {2, PMEM_BASE + 4}});
    o.apply({2, 2, 0, {1, 1, 0, 1, 1, 1, 2}});
    o.apply({2, 2, 1, {2, 3, 1, 1, 1, 1, 1}});
    assert(o.query(3, 2, 1) == 3);
    o.apply({3, 0, 0, {1, 0}}); // squash the speculative load
    assert(!o.insts.count(2) && o.cursor == 1);
    o.apply({4, 1, 0, {4, PMEM_BASE + 4}});
    o.apply({5, 2, 0, {4, 3, 1, 1, 1, 1, 1}});
    assert(o.query(6, 4, 1) == 3 && o.insts[4].trace == 1);
    o.apply({6, 3, 0, {1, PMEM_BASE + 4096, 8, 1}});
    o.apply({6, 3, 1, {4, PMEM_BASE + 4096, 8, 0}});
    o.retire(main);
    main.ref_exec(1);
    o.retire(main);
    main.ref_exec(1);
    o.sync(main);
    assert(o.checked_ref == 2 && o.checked_dut == 2 && o.insts.empty());
    assert(o.stores[0].saved.known);
  }
  printf("PASS real REF event binding, cached future after squash and retirement PA checks\n");

  // Exceed the REF store-check queue capacity without consuming parent stores.
  main.ref_regcpy(&state, DUT_TO_REF, true);
  uint32_t loop[] = {0x10000193, 0x0020b023, 0x0000b203, 0xfff18193, 0xfe019ae3, 0x30001073};
  main.ref_memcpy(PMEM_BASE, loop, sizeof(loop), DUT_TO_REF);
  child.start(main);
  unsigned future = 0;
  bool barrier = false;
  while (!barrier) {
    auto more = child.read();
    assert(more.count);
    future += more.count;
    barrier = more.records[more.count - 1].barrier;
  }
  assert(future == 1026);
  child.stop();
  printf("PASS 256-store functional future without REF store-queue overflow\n");

  // S-immediates must remain signed when the split low field is combined.
  state.pc = PMEM_BASE;
  state.xrf.value[1] = PMEM_BASE + 4104;
  main.ref_regcpy(&state, DUT_TO_REF, true);
  uint32_t negative_store = 0xfe20bc23; // sd x2, -8(x1)
  main.ref_memcpy(PMEM_BASE, &negative_store, 4, DUT_TO_REF);
  auto negative = inspect(main);
  assert(negative.known && negative.kind == 2 && negative.pa == PMEM_BASE + 4096);

  // Sv39 4K and 2M translations, canonical VA and superpage alignment.
  state.csr.privilegeMode = 1;
  state.csr.satp = (8UL << 60) | ((PMEM_BASE + 8192) >> 12);
  uint64_t va = 0x12345000, pa;
  auto write_pte = [&](uint64_t addr, uint64_t target, uint64_t flags) {
    uint64_t pte = ((target >> 12) << 10) | flags;
    main.ref_memcpy(addr, &pte, 8, DUT_TO_REF);
  };
  write_pte(PMEM_BASE + 8192, PMEM_BASE + 12288, 1);
  write_pte(PMEM_BASE + 12288 + ((va >> 21) & 511) * 8, PMEM_BASE + 16384, 1);
  write_pte(PMEM_BASE + 16384 + ((va >> 12) & 511) * 8, PMEM_BASE + 4096, 0xcf);
  assert(translate(main, state, va + 23, pa, false) && pa == PMEM_BASE + 4096 + 23);
  assert(!translate(main, state, 1UL << 40, pa, false));
  write_pte(PMEM_BASE + 12288 + ((va >> 21) & 511) * 8, PMEM_BASE, 0xcf);
  assert(translate(main, state, va, pa, false) && pa == PMEM_BASE + (va & ((1UL << 21) - 1)));
  write_pte(PMEM_BASE + 12288 + ((va >> 21) & 511) * 8, PMEM_BASE + 4096, 0xcf);
  assert(!translate(main, state, va, pa, false));
  interrupt_lifecycle_tests(main);
  atomic_resync_tests(main);
  printf("PASS pinned NEMU fork isolation, real store/load lookahead, CSR barrier and Sv39\n");
  simMemory = nullptr;
}

int main(int argc, char **argv) {
  assert(argc == 2);
  window_tests();
  partial_overlap_tests();
  nemu_tests(argv[1]);
  mdp_oracle_event(0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0);
  assert(!oracle().initialized && oracle().events.empty());
  printf("PASS off mode performs no lookahead\n");
}

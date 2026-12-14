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

#include "mdp_oracle.h"
#include "args.h"
#include "flash.h"
#include "ram.h"
#include "refproxy.h"
#include <algorithm>
#include <array>
#include <cerrno>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <map>
#include <sys/prctl.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <unistd.h>
#include <vector>

extern "C" uint64_t MdpOracleMode_constantin_read() __attribute__((weak));

// This simulation model supports the single-core DefaultConfig SQ geometry.
static_assert(NUM_CORES == 1, "MDP oracle requires a single core");

namespace {
uint64_t effective_mode(uint64_t rtl_mode) {
  // GSIM folds the Constantin initial value into the model, so use the value loaded by --cst-file.
  if (!MdpOracleMode_constantin_read) return rtl_mode;
  static const uint64_t configured_mode = MdpOracleMode_constantin_read();
  return configured_mode;
}

[[noreturn]] void fail(const char *what, uint64_t pc = 0, uint64_t seq = 0) {
  fprintf(stderr, "MDP_ORACLE ERROR: %s pc=%016lx seq=%lu\n", what, pc, seq);
  abort();
}

struct Record {
  uint64_t pc = 0, va = 0, pa = 0;
  uint32_t instr = 0;
  uint8_t bytes = 0, kind = 0; // 0: other, 1: scalar load, 2: scalar store, 3: unsupported memory
  bool known = false, barrier = false;
};

bool ram_range(uint64_t pa, size_t bytes) {
  return pa >= PMEM_BASE && pa - PMEM_BASE < simMemory->get_size() &&
         bytes <= simMemory->get_size() - (pa - PMEM_BASE);
}

bool read_memory(RefProxy &ref, uint64_t pa, void *out, size_t bytes) {
  if (ram_range(pa, bytes)) {
    ref.ref_memcpy(pa, out, bytes, REF_TO_DUT);
    return true;
  }
  constexpr uint64_t flash_base = 0x10000000;
  if (flash_dev.base && pa >= flash_base && pa - flash_base < flash_dev.size &&
      bytes <= flash_dev.size - (pa - flash_base)) {
    memcpy(out, reinterpret_cast<uint8_t *>(flash_dev.base) + pa - flash_base, bytes);
    return true;
  }
  return false;
}

// Only annotate ordinary, aligned RAM accesses. Unsupported translations are unknown.
bool translate(RefProxy &ref, const ref_state_t &s, uint64_t va, uint64_t &pa, bool fetch) {
#ifdef CONFIG_DIFFTEST_HCSRSTATE
  if (s.hcsr.virtMode) return false;
#endif
  unsigned priv = s.csr.privilegeMode;
  if (!fetch && priv == 3 && (s.csr.mstatus & (1UL << 17))) priv = (s.csr.mstatus >> 11) & 3;
  unsigned mode = s.csr.satp >> 60;
  if (priv == 3 || mode == 0) {
    pa = va;
    return true;
  }
  if (mode != 8 && mode != 9) return false;
  unsigned levels = mode == 8 ? 3 : 4;
  unsigned va_bits = 12 + 9 * levels;
  if (static_cast<int64_t>(va << (64 - va_bits)) >> (64 - va_bits) != static_cast<int64_t>(va)) return false;
  uint64_t table = (s.csr.satp & ((1UL << 44) - 1)) << 12;
  for (int level = levels - 1; level >= 0; --level) {
    uint64_t pte = 0;
    uint64_t index = (va >> (12 + 9 * level)) & 511;
    if (!read_memory(ref, table + index * 8, &pte, 8) || !(pte & 1) || ((pte & 6) == 4)) return false;
    if (pte & 0xe) {
      // NAPOT and reserved encodings require a different address calculation.
      if (pte >> 63 || (pte & (0x7fUL << 54))) return false;
      uint64_t low_mask = (1UL << (12 + 9 * level)) - 1;
      uint64_t ppn = (pte >> 10) & ((1UL << 44) - 1);
      if ((ppn << 12) & (low_mask & ~0xfffUL)) return false;
      pa = (ppn << 12) | (va & low_mask);
      return true;
    }
    table = ((pte >> 10) & ((1UL << 44) - 1)) << 12;
  }
  return false;
}

Record inspect(RefProxy &ref) {
  ref_state_t s{};
  ref.ref_regcpy(&s, REF_TO_DUT, false);
  Record r;
  r.pc = s.pc;
  uint64_t ip;
  uint16_t half = 0;
  if (!translate(ref, s, s.pc, ip, true) || !read_memory(ref, ip, &half, 2)) {
    r.barrier = true;
    return r;
  }
  r.instr = half;
  unsigned rs1 = 0;
  int64_t imm = 0;
  if ((half & 3) == 3) {
    if ((s.pc & 4095) == 4094 || !read_memory(ref, ip, &r.instr, 4)) {
      r.barrier = true;
      return r;
    }
    unsigned op = r.instr & 127, f3 = (r.instr >> 12) & 7;
    rs1 = (r.instr >> 15) & 31;
    if ((op == 3 && f3 < 7) || (op == 7 && (f3 == 2 || f3 == 3))) {
      r.kind = 1;
      r.bytes = 1 << (f3 & 3);
      imm = static_cast<int32_t>(r.instr) >> 20;
    } else if ((op == 0x23 && f3 < 4) || (op == 0x27 && (f3 == 2 || f3 == 3))) {
      r.kind = 2;
      r.bytes = 1 << f3;
      imm = static_cast<int64_t>(static_cast<int32_t>(r.instr) >> 25) * 32 + ((r.instr >> 7) & 31);
    } else if (op == 7 || op == 0x27 || op == 0x2f) {
      r.kind = 3;
      r.barrier = true;
    }
    // CSR/device/trap behavior is synchronized from the normal committed REF.
    if (op == 0x73 || op == 0x6b) r.barrier = true;
  } else {
    unsigned q = half & 3, f3 = half >> 13;
    if (q == 0 && (f3 == 1 || f3 == 2 || f3 == 3 || f3 == 5 || f3 == 6 || f3 == 7)) {
      rs1 = 8 + ((half >> 7) & 7);
      r.kind = f3 < 4 ? 1 : 2;
      r.bytes = (f3 == 2 || f3 == 6) ? 4 : 8;
      imm = r.bytes == 4 ? (((half >> 6) & 1) << 2) | (((half >> 10) & 7) << 3) | (((half >> 5) & 1) << 6)
                         : (((half >> 10) & 7) << 3) | (((half >> 5) & 3) << 6);
    } else if (q == 2 && (f3 == 1 || f3 == 2 || f3 == 3 || f3 == 5 || f3 == 6 || f3 == 7)) {
      rs1 = 2;
      r.kind = f3 < 4 ? 1 : 2;
      r.bytes = (f3 == 2 || f3 == 6) ? 4 : 8;
      if (f3 == 2) imm = (((half >> 4) & 7) << 2) | (((half >> 12) & 1) << 5) | (((half >> 2) & 3) << 6);
      else if (f3 < 4) imm = (((half >> 5) & 3) << 3) | (((half >> 12) & 1) << 5) | (((half >> 2) & 7) << 6);
      else if (f3 == 6) imm = (((half >> 9) & 15) << 2) | (((half >> 7) & 3) << 6);
      else imm = (((half >> 10) & 7) << 3) | (((half >> 7) & 7) << 6);
    } else if (half == 0x9002) r.barrier = true; // c.ebreak
  }
  if (r.bytes) {
    r.va = s.xrf.value[rs1] + imm;
    r.known = !(r.va & (r.bytes - 1)) && translate(ref, s, r.va, r.pa, false) && ram_range(r.pa, r.bytes);
    if (!r.known) r.barrier = true;
  }
  return r;
}

bool transfer(int fd, void *data, size_t size, bool sending) {
  auto p = static_cast<uint8_t *>(data);
  while (size) {
    ssize_t n = sending ? send(fd, p, size, MSG_NOSIGNAL) : recv(fd, p, size, 0);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) return false;
    p += n;
    size -= n;
  }
  return true;
}

struct Batch { unsigned count = 0; std::array<Record, 128> records; };

class Lookahead {
  int fd = -1;
  pid_t pid = -1;
public:
  ~Lookahead() { stop(); }
  void stop() {
    if (fd >= 0) close(fd);
    fd = -1;
    if (pid > 0) {
      kill(pid, SIGKILL);
      while (waitpid(pid, nullptr, 0) < 0 && errno == EINTR) {}
    }
    pid = -1;
  }
  void start(RefProxy &ref) {
    stop();
    int sockets[2];
    if (socketpair(AF_UNIX, SOCK_STREAM, 0, sockets)) fail("socketpair");
    fflush(nullptr);
    pid = fork();
    if (pid < 0) fail("fork");
    if (pid == 0) {
      close(sockets[0]);
      prctl(PR_SET_PDEATHSIG, SIGKILL);
      void *handle = dlopen(difftest_ref_so, RTLD_LAZY | RTLD_NOLOAD);
      auto reset_stores = reinterpret_cast<void (*)()>(dlsym(handle, "store_queue_reset"));
      if (!reset_stores) _exit(1);
      bool blocked = false;
      uint8_t request;
      while (transfer(sockets[1], &request, 1, false)) {
        Batch batch{};
        while (!blocked && batch.count < batch.records.size()) {
          auto &r = batch.records[batch.count++];
          r = inspect(ref);
          blocked = r.barrier;
          if (!blocked) {
            reset_stores();
            ref.ref_exec(1);
          }
        }
        if (!transfer(sockets[1], &batch, sizeof(batch), true)) break;
      }
      _exit(0);
    }
    close(sockets[1]);
    fd = sockets[0];
  }
  Batch read() {
    Batch batch{};
    uint8_t request = 1;
    if (fd < 0 || !transfer(fd, &request, 1, true) || !transfer(fd, &batch, sizeof(batch), false)) {
      fail("functional REF subprocess terminated");
    }
    return batch;
  }
};

struct Inst {
  uint64_t pc = 0, trace = 0;
  uint16_t rob = 0;
  bool bound = false, annotated = false, retired = false;
  Record truth;
};
struct Group { uint64_t first; unsigned total, former; uint16_t rob; };
struct Store { uint64_t seq = 0; bool scalar = false; Record saved; };
struct Actual { uint64_t pa; unsigned bytes, kind; };
struct Event { uint64_t cycle, kind, lane; std::array<uint64_t, 7> p; };
struct TraceRecord { Record record; };

unsigned instr_count(unsigned encoded) {
  for (unsigned n = 1, end = 2; n <= 8; ++n, end += n + 1) {
    if (encoded && encoded <= end) return n;
  }
  fail("invalid ROB instruction count");
}

bool after_rob(uint16_t a, uint16_t b) {
  bool flag = ((a ^ b) & 512) != 0;
  unsigned av = (a >> 1) & 255, bv = (b >> 1) & 255;
  return (flag ^ (av > bv)) || ((a >> 1) == (b >> 1) && !(a & 1) && (b & 1));
}

class Oracle {
public:
  uint64_t mode = 0;
  bool initialized = false, resync = false;
  Lookahead ref;
  std::vector<Event> events;
  std::map<uint64_t, Inst> insts;
  std::map<uint16_t, Group> groups;
  std::map<uint64_t, Actual> actual;
  std::array<Store, 256> stores{};
  std::deque<TraceRecord> trace;
  uint64_t base = 0, cursor = 0, committed = 0, bind_seq = 0;
  uint8_t head = 0;
  uint64_t queries = 0, known = 0, deps = 0, removed = 0, added = 0;
  uint64_t checked_ref = 0, checked_dut = 0, resets = 0, pc_unknown = 0;

  ~Oracle() {
    ref.stop();
    fprintf(stderr, "MDP_ORACLE mode=%lu queries=%lu known=%lu dependencies=%lu removed=%lu added=%lu "
                    "checked_ref=%lu checked_dut=%lu resyncs=%lu pc_unknown=%lu\n",
            mode, queries, known, deps, removed, added, checked_ref, checked_dut, resets, pc_unknown);
  }

  TraceRecord *at(uint64_t pos) {
    if (pos < base) fail("rewind before retirement");
    while (pos >= base + trace.size()) {
      auto batch = ref.read();
      if (!batch.count) return nullptr;
      for (unsigned i = 0; i < batch.count; ++i) trace.push_back({batch.records[i]});
    }
    return &trace[pos - base];
  }

  void bind() {
    if (!initialized || resync) return;
    for (auto it = insts.lower_bound(bind_seq); it != insts.end(); ++it) {
      auto &[sn, inst] = *it;
      if (!inst.bound || inst.retired || inst.annotated) continue;
      auto t = at(cursor);
      if (!t || t->record.pc != inst.pc) { ++pc_unknown; return; }
      inst.truth = t->record;
      inst.trace = cursor++;
      inst.annotated = true;
      bind_seq = sn + 1;
    }
  }

  Inst *memory_inst(uint64_t sn, unsigned kind) {
    auto it = insts.find(sn);
    if (it == insts.end() || !it->second.annotated) return nullptr;
    if (it->second.truth.kind == kind) return &it->second;
    // A fused representative retains the first architectural instruction ID.
    auto next = insts.find(sn + 1);
    if (it->second.truth.kind == 0 && next != insts.end() && next->second.rob == it->second.rob &&
        next->second.annotated && next->second.truth.kind == kind) return &next->second;
    return nullptr;
  }

  void apply(const Event &e) {
    const auto &p = e.p;
    if (e.kind == 0) {
      uint16_t rob = p[0];
      auto g = groups.find(rob >> 1);
      uint64_t cutoff = 0;
      if (g != groups.end()) {
        const auto &v = g->second;
        cutoff = v.first + ((rob & 1) ? (p[1] ? 0 : v.former) : (p[1] ? v.former : v.total));
      }
      uint64_t rewind = committed;
      for (auto it = insts.begin(); it != insts.end();) {
        auto &[sn, inst] = *it;
        bool kill = inst.bound && (after_rob(inst.rob, rob) || (p[1] && inst.rob == rob));
        if ((cutoff && sn >= cutoff) || kill) {
          actual.erase(sn);
          it = insts.erase(it);
        } else {
          if (inst.annotated && !inst.retired) rewind = std::max(rewind, inst.trace + 1);
          ++it;
        }
      }
      for (auto &s : stores) if (s.seq && !insts.count(s.seq) && !s.saved.known) s = {};
      for (auto it = groups.begin(); it != groups.end();) {
        if ((cutoff && it->second.first >= cutoff) || after_rob(it->second.rob, rob)) it = groups.erase(it);
        else ++it;
      }
      cursor = rewind;
      bind_seq = 0;
      // Cached functional future is reused; only speculative bindings are discarded.
      bind();
    } else if (e.kind == 1) {
      insts[p[0]].pc = p[1];
    } else if (e.kind == 2) {
      uint64_t sn = p[0];
      uint16_t rob = p[1];
      auto it = groups.find(rob >> 1);
      if (it == groups.end() || sn < it->second.first || sn >= it->second.first + it->second.total) {
        unsigned total = instr_count(p[4]), former = instr_count(p[5]);
        uint64_t first = sn - ((rob & 1) ? 0 : former);
        Group g{first, total, former, static_cast<uint16_t>((rob & ~1U) | 1)};
        groups[rob >> 1] = g;
        for (unsigned i = 0; i < total; ++i) {
          auto drive = insts.find(first + i);
          if (drive == insts.end()) fail("missing IBuffer instruction", 0, first + i);
          drive->second.rob = (rob & ~1U) | (i < former);
          drive->second.bound = true;
        }
      }
      bind();
      if (p[6] == 2) {
        unsigned count = (p[3] - p[2]) & 255;
        if (count > 128) fail("invalid SQ allocation", 0, sn);
        for (unsigned i = 0; i < count; ++i) stores[(p[2] + i) & 255] = {sn, count == 1, {}};
      }
      // Decode may accept an old path while a frontend redirect is in flight.
      for (auto old = insts.begin(); old != insts.end() && old->first < sn;) {
        if (!old->second.bound) old = insts.erase(old);
        else ++old;
      }
    } else if (e.kind == 3) {
      if (insts.count(p[0])) actual[p[0]] = {p[1], static_cast<unsigned>(p[2]), static_cast<unsigned>(p[3] + 1)};
    } else if (e.kind == 4) {
      unsigned count = (p[0] - head) & 255;
      if (count > 128) fail("SQ dequeue moved backwards");
      for (unsigned i = 0; i < count; ++i) stores[(head + i) & 255] = {};
      head = p[0];
    } else if (e.kind == 5) {
      ++queries;
      known += p[1] & 1;
      deps += (p[1] >> 1) & 1;
      removed += p[2] && !p[3];
      added += !p[2] && p[3];
    }
  }

  void drain(uint64_t before = UINT64_MAX) {
    std::stable_sort(events.begin(), events.end(), [](const Event &a, const Event &b) {
      if (a.cycle != b.cycle) return a.cycle < b.cycle;
      if (a.kind != b.kind) return a.kind < b.kind;
      return a.lane < b.lane;
    });
    size_t n = 0;
    while (n < events.size() && events[n].cycle < before) apply(events[n++]);
    events.erase(events.begin(), events.begin() + n);
  }

  uint64_t query(uint64_t cycle, uint64_t sn, uint8_t sq) {
    drain(cycle);
    if (!initialized || resync) return 0;
    auto load = memory_inst(sn, 1);
    if (!load || !load->truth.known) return 0;
    const auto &l = load->truth;
    unsigned count = (sq - head) & 255;
    if (count > 128) count = 0; // SQ head has passed this replaying load's tail.
    uint64_t answer = 1;
    for (unsigned i = 0; i < count; ++i) {
      unsigned ptr = (head + i) & 255;
      const auto &store = stores[ptr];
      auto inst = memory_inst(store.seq, 2);
      const auto &s = inst ? inst->truth : store.saved;
      if (!store.scalar || !s.known) return 0;
      if (s.pa < l.pa + l.bytes && l.pa < s.pa + s.bytes) answer = 3 | (ptr << 8);
    }
    return answer;
  }

  void retire(RefProxy &main) {
    drain();
    if (!initialized) return;
    auto next = std::find_if(insts.begin(), insts.end(), [](const auto &v) { return v.second.bound && !v.second.retired; });
    if (next == insts.end()) fail("commit without dispatched instruction");
    uint64_t sn = next->first;
    auto &inst = next->second;
    Record r = inspect(main);
    if (inst.pc != r.pc) fail("retired PC binding mismatch", r.pc, sn);
    if (!resync && inst.annotated) {
      const auto &t = inst.truth;
      if (inst.trace != committed || t.pc != r.pc) fail("functional retirement order", r.pc, sn);
      if (t.known) {
        if (!r.known || t.kind != r.kind || t.pa != r.pa || t.bytes != r.bytes) fail("functional address mismatch", r.pc, sn);
        ++checked_ref;
        auto a = actual.find(sn);
        if (a == actual.end() && sn > 1 && memory_inst(sn - 1, t.kind) == &inst) a = actual.find(sn - 1);
        if (a == actual.end()) fail("missing DUT address at retirement", r.pc, sn);
        if (a->second.pa != t.pa || a->second.bytes != t.bytes || a->second.kind != t.kind) fail("DUT address mismatch", r.pc, sn);
        ++checked_dut;
      }
      ++committed;
      if (t.barrier) resync = true;
      while (base < committed && !trace.empty()) { trace.pop_front(); ++base; }
    } else resync = true;
    inst.retired = true;
    for (auto &s : stores) {
      if (auto mem = memory_inst(s.seq, 2); mem == &inst && inst.truth.known) s.saved = inst.truth;
    }
  }

  void sync(RefProxy &main) {
    drain();
    for (auto it = insts.begin(); it != insts.end();) {
      if (it->second.retired) { actual.erase(it->first); it = insts.erase(it); }
      else ++it;
    }
    if (!resync) return;
    ++resets;
    trace.clear();
    base = cursor = committed = bind_seq = 0;
    for (auto &[sn, inst] : insts) { inst.annotated = false; inst.truth = {}; }
    ref.start(main);
    resync = false;
    bind();
  }

  void arch_event(uint64_t pc, bool interrupt) {
    drain();
    if (interrupt) {
      for (auto it = insts.begin(); it != insts.end();) {
        if (!it->second.retired) {
          uint64_t seq = it->first;
          actual.erase(seq);
          for (auto &s : stores) if (s.seq == seq) s = {};
          it = insts.erase(it);
        } else {
          ++it;
        }
      }
      groups.clear();
      bind_seq = 0;
    } else {
      auto next = std::find_if(insts.begin(), insts.end(), [](const auto &v) { return v.second.bound && !v.second.retired; });
      // The RTL redirect may have removed the faulting instruction already.
      if (next != insts.end() && next->second.pc == pc) next->second.retired = true;
    }
    resync = true;
  }
};

Oracle &oracle() { static Oracle instance; return instance; }

// RefProxy uses dlopen in the single-core build. Verify that fork really isolates its RAM.
void check_private_ram() {
  void *h = dlopen(difftest_ref_so, RTLD_LAZY | RTLD_NOLOAD);
  if (!h) fail("reference library handle");
  auto guest_to_host = reinterpret_cast<void *(*)(uint64_t)>(dlsym(h, "guest_to_host"));
  if (!guest_to_host) fail("NEMU guest_to_host is required");
  uintptr_t first = reinterpret_cast<uintptr_t>(guest_to_host(PMEM_BASE));
  uintptr_t last = reinterpret_cast<uintptr_t>(guest_to_host(PMEM_BASE + simMemory->get_size() - 1));
  FILE *maps = fopen("/proc/self/maps", "r");
  if (!maps) fail("cannot check reference RAM isolation");
  char line[1024], perms[8];
  unsigned long begin, end;
  bool found = false;
  while (fgets(line, sizeof(line), maps)) {
    if (sscanf(line, "%lx-%lx %7s", &begin, &end, perms) == 3 && first >= begin && last < end) {
      found = perms[3] == 'p';
      break;
    }
  }
  fclose(maps);
  dlclose(h);
  if (!found) fail("reference RAM must be a private mapping");
}
} // namespace

extern "C" void mdp_oracle_event(uint64_t cycle, uint64_t mode, uint64_t kind, uint64_t lane,
                                 uint64_t p0, uint64_t p1, uint64_t p2, uint64_t p3, uint64_t p4, uint64_t p5, uint64_t p6) {
  auto &o = oracle();
  mode = effective_mode(mode);
  if (mode > 3) fail("mode must be 0/off, 1/no_mdp, 2/filter or 3/wait");
  o.mode = mode;
  if (mode < 2) return;
  o.events.push_back({cycle, kind, lane, {p0, p1, p2, p3, p4, p5, p6}});
}

extern "C" uint64_t mdp_oracle_query(uint64_t cycle, uint64_t mode, uint64_t seq, uint64_t sq) {
  auto &o = oracle();
  mode = effective_mode(mode);
  if (mode > 3) fail("mode must be 0/off, 1/no_mdp, 2/filter or 3/wait");
  o.mode = mode;
  if (mode < 2) return 0;
  return o.query(cycle, seq, sq);
}

void mdp_oracle_ref_init(RefProxy *main) {
  auto &o = oracle();
  o.mode = effective_mode(o.mode);
  if (o.mode < 2) return;
  check_private_ram();
  o.ref.start(*main);
  o.initialized = true;
  o.drain();
  o.bind();
}

void mdp_oracle_ref_retire(RefProxy *main) {
  if (oracle().mode >= 2) oracle().retire(*main);
}
void mdp_oracle_ref_invalidate() {
  if (oracle().mode >= 2) oracle().resync = true;
}
void mdp_oracle_ref_event(uint64_t pc, bool interrupt) {
  if (oracle().mode >= 2) oracle().arch_event(pc, interrupt);
}
void mdp_oracle_ref_sync(RefProxy *main) {
  if (oracle().mode >= 2) oracle().sync(*main);
}

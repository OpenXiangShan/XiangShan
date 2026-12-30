#include "VRlpDpiSmoke.h"
#include <cstdio>
#include <cstdint>
#include <vector>
void dramsim3_init(const char *, const char *);
void dramsim3_step();
void dramsim3_finish();
extern "C" uint64_t memory_response(bool);

int main(int argc, char **argv) {
    if (argc != 3) return 2;
    dramsim3_init(argv[1], argv[2]);
    VRlpDpiSmoke top;
    const unsigned reads = 1024, n = reads + 64;
    std::vector<bool> done(n);
    unsigned next = 0, returned = 0;
    uint64_t trace = 0;
    for (unsigned t=0; t<200000; ++t) {
        top.reset = t < 2;
        top.valid = !top.reset && next < n;
        top.id = next;
        top.addr = 0x80000000ull + (next / 64) * 0x40000ull + (next % 64) * 256;
        top.wr = next >= reads;
        const unsigned tags[] = {2,1,3,3,14,2,3,0};
        top.qos = tags[next % 8];
        top.clock = 1; top.eval(); top.clock = 0; top.eval();
        if (top.valid && top.ready) ++next;
        dramsim3_step();
        for (bool wr : {false,true}) {
            auto r = memory_response(wr);
            if (!(r >> 32)) continue;
            unsigned id = uint32_t(r);
            if (id >= next || done[id] || wr != (id >= reads)) return 3;
            done[id] = true;
            trace = trace * 1000003 + (uint64_t(t)<<32) + id;
            ++returned;
        }
    }
    dramsim3_finish();
    if (returned != n) return 4;
    std::printf("PASS DPI accepted=%u returned=%u trace=%llu\n",next,returned,(unsigned long long)trace);
}

#include "looppoint.h"
#include <cassert>
#include <cstring>
int main(int argc,char **argv){
  const char *mode=argc>1?argv[1]:"diff";
  looppoint::initialize(std::strcmp(mode,"nodiff")!=0);
  auto marker=[&](uint64_t pc,uint64_t cycle){looppoint::observe(0,pc,0,cycle,0);};
  // Markers delimit complete retirement groups: S=100, E=200.
  marker(0x1000,100);assert(looppoint::finish_cycle()==0);
  // Pre-S and S-cycle architectural events must not be attributed to ROI.
  looppoint::record_arch_event(0,0,1,0x80000000,0x73,99,0,0);
  looppoint::record_arch_event(0,0,1,0x80000004,0x73,100,0,0);
  marker(0x80001000,120);
  looppoint::record_arch_event(0,0,13,0x80001004,0x00003003,120,0xdead0000,0);
  looppoint::record_arch_event(0,0,13,0x80001004,0x00003003,121,0xdead0000,0);
  looppoint::record_arch_event(1,1,5,0x80002000,0x00000013,120,0,0);
  assert(looppoint::finish_cycle()==0);
  // Include an application exception event: triggering PC is in the app ELF range.
  marker(0x1004,150);
  looppoint::record_arch_event(0,0,8,0x1004,0x00000073,150,0,0);
  assert(looppoint::finish_cycle()==0);
  marker(0x1010,200);assert(looppoint::finish_cycle()==1);
  // After E, events must not enter the completed ROI receipt.
  looppoint::record_arch_event(0,0,13,0x1004,0x3003,201,0xbeef,0);
  assert(looppoint::finish_cycle()==1);
}

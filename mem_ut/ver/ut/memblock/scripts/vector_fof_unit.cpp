// VfofBuffer 单元级优先级检查。合并输入由试验台提供，输出来自冻结 RTL。
#include "VVfofBuffer.h"
#include <cstdio>
#include <stdexcept>

static void check(bool condition, const char *reason) {
    if (!condition) throw std::runtime_error(reason);
}

static void run(int scenario, int port) {
    VVfofBuffer d;
    d.io_in_0_bits_uop_fuOpType=0x90;
    d.io_in_0_bits_uop_vpu_isVleff=1;
    d.io_in_0_bits_uop_robIdx_value=17;
    d.io_in_0_bits_src_4[0]=16;
    d.io_in_0_bits_uop_pdest=57;
    d.io_mergeUopWriteback_0_bits_robidx_value=17;
    d.io_mergeUopWriteback_1_bits_robidx_value=17;
    d.io_redirect_bits_level=1;
    d.io_redirect_bits_robIdx_value=17;
    int expected=scenario==0?16:scenario==1?6:scenario==2?3:scenario==3?16:scenario==4?16:scenario==5?6:0;
    int tails=0;
    for(int cycle=-2;cycle<14;cycle++){
        d.reset=cycle<0;
        d.io_in_0_valid=cycle==0 || cycle==8;
        d.io_in_0_bits_uop_vpu_lastUop=cycle==8;
        d.io_in_0_bits_uop_vlWen=cycle==8;
        bool early=cycle==2 && scenario!=0;
        bool late=cycle==4 && scenario>=2;
        bool fault=late && (scenario==3 || scenario==4);
        bool collision=late && scenario==4;
        d.io_mergeUopWriteback_0_valid=(!port && early) || (port && late) || collision;
        d.io_mergeUopWriteback_1_valid=(port && early) || (!port && late) || collision;
        d.io_mergeUopWriteback_0_bits_vl=early?6:(port && fault?16:3);
        d.io_mergeUopWriteback_1_bits_vl=early?6:(!port && fault?16:3);
        d.io_mergeUopWriteback_0_bits_exceptionVec_13=port && fault;
        d.io_mergeUopWriteback_1_bits_exceptionVec_13=!port && fault;
        d.io_mergeUopWriteback_0_bits_robidx_value=d.io_mergeUopWriteback_1_bits_robidx_value=
            late && scenario==5?18:17;
        d.io_redirect_valid=cycle==9 && scenario==6;
        d.clock=0;d.eval();
        if(cycle==3 && early==false && scenario!=0)
            check(d.io_uopWriteback_bits_uop_vpu_vl==6,"first reduction not visible");
        if(d.io_uopWriteback_valid){
            tails++;
            check(cycle==9 && d.io_uopWriteback_bits_uop_vlWen &&
                  d.io_uopWriteback_bits_uop_pdest==57 &&
                  d.io_uopWriteback_bits_uop_robIdx_value==17,"tail identity");
            check(d.io_uopWriteback_bits_uop_vpu_vl==expected &&
                  d.io_uopWriteback_bits_data[0]==unsigned(expected),"final VL");
        }
        d.clock=1;d.eval();
    }
    d.final();
    check(tails==(scenario!=6),"tail count");
    std::printf("OK scenario=%d first_port=%d tails=%d expected_vl=%d\n",scenario,port,tails,expected);
}

int main(int argc,char **argv){
    Verilated::commandArgs(argc,argv);
    try {
        for(int i=0;i<=6;i++) for(int port=0;port<2;port++) run(i,port);
    } catch(const std::exception &e) {std::fprintf(stderr,"FAIL %s\n",e.what());return 1;}
}

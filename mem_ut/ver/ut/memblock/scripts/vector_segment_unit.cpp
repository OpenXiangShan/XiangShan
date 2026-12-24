// 独立驱动冻结段单元，主存按物理地址生成字节，所有有效输出均由 RTL 产生。
#include "VVSegmentUnit.h"
#include <cstdio>
#include <cstdlib>
#include <stdexcept>
#include <string>
#include <cstdint>

static constexpr unsigned base = 0x80001000, delta = 0x200000;
static unsigned value(unsigned p) { return (p*17+29)&255; }
static void check(bool cond, const std::string &what) {
    if (!cond) throw std::runtime_error(what);
}
static void exercise(int fields, bool store, bool fof, int fault, int length) {
    check(2<=fields && fields<=8 && !(store && fof) && fault>=-1 &&
          fault<fields*length, "invalid segment configuration");
    VVSegmentUnit d;
    d.io_flush_sbuffer_empty=1;
    d.io_rdcache_req_ready=1;
    d.io_in_bits_uop_fuType=1ULL<<(store?34:33);
    d.io_in_bits_uop_fuOpType=store?0x100:fof?0x90:0x80;
    d.io_in_bits_uop_vpu_nf=fields-1;
    d.io_in_bits_uop_vpu_vm=1;
    d.io_in_bits_src_0[0]=base;
    d.io_in_bits_src_4[0]=length;
    d.io_in_bits_uop_robIdx_value=37;
    for(int i=0;i<4;i++) d.io_in_bits_src_3[i]=~0U;
    int trans=0, effects=0, wb=0, tails=0, traps=0, info=0, fb=0;
    int stop=fault<0?fields*length:fault;
    int good=stop/fields;
    bool trap=fault>=0 && (!fof || good==0);
    int vl=fault>=0 && fof && good>0?good:length;
    unsigned va=0, cache=0;
    bool tlb=false,resp=false;
    for(int cycle=-4;cycle<600;cycle++){
        d.reset=cycle<0;
        d.io_in_valid=cycle>=0 && cycle<fields+fof;
        bool tail=fof && cycle==fields;
        d.io_in_bits_uop_vpu_lastUop=cycle==fields+fof-1;
        d.io_in_bits_uop_vpu_vuopIdx=d.io_in_valid?cycle:0;
        d.io_in_bits_uop_pdest=1+d.io_in_bits_uop_vpu_vuopIdx;
        d.io_in_bits_uop_vlWen=tail;
        d.io_in_bits_uop_vecWen=!store && !tail;
        for(int w=0;w<4;w++) {
            d.io_in_bits_src_2[w]=0;
            for(int b=0;b<4;b++) d.io_in_bits_src_2[w]|=(store?value(base+delta+(4*w+b)*fields+cycle):0x55U)<<(8*b);
            d.io_rdcache_resp_bits_data_delayed[w]=0;
            for(int b=0;b<4;b++) d.io_rdcache_resp_bits_data_delayed[w]|=value((cache&~15U)+delta+w*4+b)<<(8*b);
        }
        d.io_sbuffer_ready=cycle%5!=2;
        d.io_dtlb_resp_valid=tlb;
        d.io_dtlb_resp_bits_paddr_0=va+delta;
        d.io_dtlb_resp_bits_fullva=va;
        d.io_dtlb_resp_bits_triggerVa=va;
        bool pf=tlb && fault>=0 && va==base+fault;
        d.io_dtlb_resp_bits_excp_0_pf_ld=pf&&!store;
        d.io_dtlb_resp_bits_excp_0_pf_st=pf&&store;
        d.io_rdcache_resp_valid=resp;
        d.clock=0;d.eval();
        tlb=d.io_dtlb_req_valid;
        resp=d.io_rdcache_req_valid && d.io_rdcache_req_ready;
        if(tlb){
            va=d.io_dtlb_req_bits_vaddr;
            // 仅在校准模式交换已采到的字段标签，不改变驱动或响应。
            const int observed = (std::getenv("SEG_SWAP_COPY") && trans<2) ? 1-trans : trans;
            check(va==base+observed && d.io_dtlb_req_bits_cmd==store,"DTLB field address or direction");
            trans++;
        }
        if(resp){
            cache=d.io_rdcache_req_bits_vaddr;
            check(!store && cache==base+effects && d.io_rdcache_s1_paddr_dup_lsu==cache+delta,"DCache VA/PA");
            effects++;
        }
        if(d.io_sbuffer_valid && d.io_sbuffer_ready){
            unsigned pa=base+delta+effects;
            int lane=pa&15;
            check(store && d.io_sbuffer_bits_vecValid && d.io_sbuffer_bits_vaddr==base+effects &&
                  d.io_sbuffer_bits_addr==pa && d.io_sbuffer_bits_mask==(1U<<lane) &&
                  ((d.io_sbuffer_bits_data[lane/4]>>(8*(lane%4)))&255)==value(pa),"SBuffer field, mask or data");
            effects++;
        }
        fb+=d.io_feedback_valid;
        if(d.io_exceptionInfo_valid){
            info++;
            check(trap && d.io_exceptionInfo_bits_vaddr==base+fault,"exception VA");
        }
        if(d.io_uopwriteback_valid){
            int f=d.io_uopwriteback_bits_uop_pdest-1;
            bool exc=store ? d.io_uopwriteback_bits_uop_exceptionVec_15 : d.io_uopwriteback_bits_uop_exceptionVec_13;
            check(!(store ? d.io_uopwriteback_bits_uop_exceptionVec_13 : d.io_uopwriteback_bits_uop_exceptionVec_15) &&
                  !d.io_uopwriteback_bits_uop_exceptionVec_3 && !d.io_uopwriteback_bits_uop_exceptionVec_5 &&
                  !d.io_uopwriteback_bits_uop_exceptionVec_7 && !d.io_uopwriteback_bits_uop_exceptionVec_19 &&
                  !d.io_uopwriteback_bits_uop_exceptionVec_21 && !d.io_uopwriteback_bits_uop_exceptionVec_23,
                  "unexpected exception class");
            if(std::getenv("SEG_DEBUG"))
                std::printf("t=%d field=%d wb=%x vl=%d trap=%d start=%d tail=%d effects=%d info=%d\n",cycle,f,d.io_uopwriteback_bits_data[0],d.io_uopwriteback_bits_uop_vpu_vl,exc,d.io_uopwriteback_bits_uop_vpu_vstart,d.io_uopwriteback_bits_uop_vlWen,effects,info);
            check(d.io_uopwriteback_bits_uop_robIdx_value==37,"ROB");
            if(d.io_uopwriteback_bits_uop_vlWen){
                check(fof && f==fields && d.io_uopwriteback_bits_data[0]==unsigned(vl) &&
                    d.io_uopwriteback_bits_uop_vpu_vl==vl,"FOF tail VL");
                tails++;
            }else{
                check(f==wb && wb<fields,"WB field");
                if(exc) {
                    check(trap && d.io_uopwriteback_bits_uop_vpu_vstart==good,"trap start");
                    traps++;
                }
                if(!store) for(int e=0;e<good;e++)
                    check(((d.io_uopwriteback_bits_data[e/4]>>(8*(e%4)))&255)==value(base+delta+e*fields+f),"WB prefix");
                wb++;
            }
        }
        d.clock=1;d.eval();
    }
    d.final();
    if(std::getenv("SEG_DEBUG"))
        std::printf("trans=%d effects=%d wb=%d tails=%d traps=%d info=%d fb=%d\n",trans,effects,wb,tails,traps,info,fb);
    check(trans==stop+(fault>=0) && effects==stop,"missing or extra effect");
    check(wb==fields && tails==fof && traps==(trap?fields:0) && info==(trap?fields:0) && fb==fields,"WB/TAIL/exception count");
    std::printf("OK fields=%d store=%d fof=%d fault=%d vl=%d dtlb=%d effects=%d wb=%d tail=%d trap=%d info=%d feedback=%d\n",
        fields,store,fof,fault,vl,trans,effects,wb,tails,traps,info,fb);
}
int main(int argc,char **argv){
    Verilated::commandArgs(argc,argv);
    try {
        if(argc==5) exercise(atoi(argv[1]),atoi(argv[2]),atoi(argv[3]),atoi(argv[4]),4);
        else for(int fields=2;fields<=8;fields++) for(int mode=0;mode<3;mode++)
            for(int pos:{-1,1,2*fields+1}) exercise(fields,mode==1,mode==2,pos,4);
    } catch(const std::exception &e) {std::fprintf(stderr,"FAIL %s\n",e.what());return 1;}
}

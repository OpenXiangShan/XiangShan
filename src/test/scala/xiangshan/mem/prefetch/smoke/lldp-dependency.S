    .option norvc
    .option nopic
    .section .text
    .globl _start
_start:
    la      t0, fail
    csrw    mtvec, t0
#if defined(FP_PRODUCER)
    li      t0, 0x6000
    csrs    mstatus, t0
#endif
    la      s0, producer
    la      s1, consumer
    li      s2, 0x4000
    li      s3, 16
    li      s4, 0x5a5a
    li      s5, -16

    mv      t0, s0
    mv      t1, s1
    mv      t2, s3
initialize:
    addi    t3, t1, 16
    sd      t3, 8(t0)
#if defined(TWO_SOURCES_BOTH)
    sd      s5, 0(t0)
#endif
    sd      s4, 0(t1)
    add     t0, t0, s2
    add     t1, t1, s2
    addi    t2, t2, -1
    bnez    t2, initialize
    fence   rw, rw

    li      s6, 16
round:
    mv      s7, s0
    mv      s8, s3
#if defined(INDEPENDENT_REUSE)
    addi    s9, s1, 16
#endif
dependence:
#if defined(FP_PRODUCER)
    fld     ft0, 8(s7)
    fmv.x.d t0, ft0
#else
    ld      t0, 8(s7)
#endif
#if defined(TWO_STEPS)
    addi    t0, t0, -8
    addi    t0, t0, -8
#elif defined(LONG_CHAIN)
    addi    t0, t0, 1
    addi    t0, t0, 2
    addi    t0, t0, -19
#elif defined(TWO_SOURCES)
    add     t0, t0, s5
#elif defined(TWO_SOURCES_RIGHT)
    add     t0, s5, t0
#elif defined(TWO_SOURCES_BOTH)
    ld      t2, 0(s7)
    add     t0, t0, t2
#elif defined(INDEPENDENT_REUSE)
    addi    t0, s9, -16
#elif !defined(DIRECT)
    addi    t0, t0, -16
#endif
dependent_load:
#if defined(DIRECT)
    ld      t1, -16(t0)
#else
    ld      t1, 0(t0)
#endif
    bne     t1, s4, fail
    add     s7, s7, s2
#if defined(INDEPENDENT_REUSE)
    add     s9, s9, s2
#endif
    addi    s8, s8, -1
    bnez    s8, dependence
    addi    s6, s6, -1
    bnez    s6, round

    li      a0, 0
    .word   0x0000006b
    j       .

    .balign 4
fail:
    li      a0, 1
    .word   0x0000006b
    j       .

    .section .bss
    .balign 16384
producer:
    .skip   262144
consumer:
    .skip   262144

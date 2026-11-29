    .option norvc
    .option nopic
    .section .text
    .globl _start
_start:
    la      t0, fail
    csrw    mtvec, t0
    la      s0, data
    li      s1, STEP
    li      s2, 512

scan:
    ld      t0, 0(s0)
    bnez    t0, fail
    add     s0, s0, s1
    addi    s2, s2, -1
    bnez    s2, scan

    li      a0, 0
    .word   0x0000006b
    j       .

fail:
    li      a0, 1
    .word   0x0000006b
    j       .

    .section .bss
    .balign 4096
data:
    .skip   512 * STEP

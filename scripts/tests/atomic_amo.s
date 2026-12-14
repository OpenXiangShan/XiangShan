.option norvc
.section .text
.globl _start
_start:
  la t0, data
  li t1, 7
  sd t1, 0(t0)
  lr.d t2, (t0)
  addi t3, t2, 1
  li t4, 8
  sc.d t4, t4, (t0)
  bnez t4, fail
  amoadd.d t5, t1, (t0)
  li t6, 8
  bne t5, t6, fail
  ld t6, 0(t0)
  li t3, 15
  bne t6, t3, fail
  li a0, 0
  .word 0x0000006b
fail:
  li a0, 1
  .word 0x0000006b

.section .data
.balign 8
data:
  .dword 0

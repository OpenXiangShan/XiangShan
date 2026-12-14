.option norvc
.section .text
.globl _start
_start:
  la t0, data
  li t1, 0x11111111
  li t2, 0x22222222
  li t3, 0x2222222211111111
  li t4, 64
loop:
  sd t1, 0(t0)
  sw t2, 4(t0)
  ld t5, 0(t0)
  bne t5, t3, fail
  addi t4, t4, -1
  bnez t4, loop
  li a0, 0
pass_trap:
  .word 0x0005006b
fail:
  li a0, 1
  .word 0x0005006b

.section .data
.balign 8
data:
  .dword 0

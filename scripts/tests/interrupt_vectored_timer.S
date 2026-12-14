.option norvc
.section .text
.globl _start
_start:
  la t0, save_area
  csrw mscratch, t0
  la t0, vectors
  ori t0, t0, 1
  csrw mtvec, t0

  li t0, 0x38004000
  li t1, 100
  sd t1, 0(t0)
  li t0, 0x80
  csrw mie, t0

  li s0, 0x12345678
  li s1, 0x13579bdf
  li s2, 50000
  la t3, data
  la t6, progress
  csrsi mstatus, 8
loop:
  sd s0, 0(t3)
  ld t4, 0(t3)
  bne t4, s0, fail
  sd s2, 0(t6)
  addi s2, s2, -1
  bnez s2, loop

  li t0, 8
  csrc mstatus, t0
  la t0, handler_count
  ld t1, 0(t0)
  li t2, 1
  bne t1, t2, fail
  la t0, interrupted_at
  ld t1, 0(t0)
  beqz t1, fail
  li t2, 50000
  bgeu t1, t2, fail
  li t0, 0x12345678
  bne s0, t0, fail
  li t0, 0x13579bdf
  bne s1, t0, fail
  li a0, 0
pass_trap:
  .word 0x0005006b

fail:
  li a0, 1
  .word 0x0005006b

.balign 128
vectors:
  j fail
  .rept 6
  j fail
  .endr
  j timer_handler

timer_handler:
  csrrw t0, mscratch, t0
  sd t1, 0(t0)
  sd t2, 8(t0)
  li t1, 0x38004000
  li t2, -1
  sd t2, 0(t1)
  la t1, progress
  ld t2, 0(t1)
  la t1, interrupted_at
  sd t2, 0(t1)
  ld t1, 16(t0)
  addi t1, t1, 1
  sd t1, 16(t0)
  ld t1, 0(t0)
  ld t2, 8(t0)
  csrrw t0, mscratch, t0
  mret

.section .data
.balign 16
data:
  .dword 0
progress:
  .dword 0
interrupted_at:
  .dword 0
save_area:
  .dword 0, 0
handler_count:
  .dword 0

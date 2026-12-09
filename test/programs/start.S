/* Start-up for the test programs: a stack, main, then exit through the
   virt machine's test device with main's result (0 becomes 0x5555, pass). */
  .section .text.start
  .globl _start
_start:
  la sp, _stack_top
  call main
  li t0, 0x100000
  li t1, 0x5555
  beqz a0, 1f
  slli a0, a0, 16
  li t2, 0x3333       /* fail, with the code in the upper half */
  or t1, a0, t2
1:
  sw t1, 0(t0)
2: j 2b

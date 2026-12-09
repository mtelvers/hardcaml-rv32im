/* A bare environment for the official riscv-tests (rv32ui, rv32um): no CSRs
   or traps, just QEMU virt's test device. Pass writes 0x5555; fail writes
   the failing test's number (in gp) in the upper half, with 0x3333. */
#ifndef ZINC_RISCV_TEST_H
#define ZINC_RISCV_TEST_H

#define RVTEST_RV32U
#define RVTEST_RV64U
#define RVTEST_RV32M
#define RVTEST_RV64M
#define TESTNUM gp

#define RVTEST_CODE_BEGIN \
  .section .text.start; \
  .globl _start; \
_start: \
  li TESTNUM, 0;

#define RVTEST_CODE_END unimp

#define RVTEST_PASS \
  li t0, 0x100000; \
  li t1, 0x5555; \
  sw t1, 0(t0); \
1: j 1b;

#define RVTEST_FAIL \
  li t0, 0x100000; \
  slli t1, TESTNUM, 16; \
  li t2, 0x3333; \
  or t1, t1, t2; \
  sw t1, 0(t0); \
1: j 1b;

#define RVTEST_DATA_BEGIN .data; .align 4;
#define RVTEST_DATA_END .align 4;

#endif

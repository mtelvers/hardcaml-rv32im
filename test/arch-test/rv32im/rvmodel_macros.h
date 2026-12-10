# rvmodel_macros.h
# riscv-arch-test (ACT4) DUT macros for the hardcaml-rv32im RV32IM core: the system
# of src/system.ml with QEMU virt's devices (test/programs, the board).
# After config/sail/sail-RVI20U32/rvmodel_macros.h (BSD-3-Clause).
# SPDX-License-Identifier: BSD-3-Clause

#ifndef _RVMODEL_MACROS_H
#define _RVMODEL_MACROS_H

#define CLINT_BASE_ADDRESS 0x02000000
#define DOOM_FPGA_UART 0x10000000
#define DOOM_FPGA_TEST 0x00100000

#define RVMODEL_DATA_SECTION

#define STANDARD_SM_SUPPORTED

##### STARTUP #####

#define RVMODEL_BOOT

##### TERMINATION #####

# QEMU virt's test device: 0x5555 passes, 0x3333 (code in the upper half)
# fails; both QEMU and our system stop there.
#define RVMODEL_HALT_PASS  \
  li t0, DOOM_FPGA_TEST   ;\
  li t1, 0x5555           ;\
  sw t1, 0(t0)            ;\
  halt_pass_loop:         ;\
    j halt_pass_loop      ;

#define RVMODEL_HALT_FAIL \
  li t0, DOOM_FPGA_TEST   ;\
  li t1, 0x13333          ;\
  sw t1, 0(t0)            ;\
  halt_fail_loop:         ;\
    j halt_fail_loop      ;

##### IO #####

#define RVMODEL_IO_INIT(_R1, _R2, _R3)

# A 16550-style UART: wait for room (line status bit 5), then write.
#define RVMODEL_IO_WRITE_STR(_R1, _R2, _R3, _STR_PTR) \
  li _R2, DOOM_FPGA_UART       ;                   \
1:                             ;                   \
  lbu _R1, 0(_STR_PTR)         ;                   \
  beqz _R1, 3f                 ;                   \
2:                             ;                   \
  lbu _R3, 5(_R2)              ;                   \
  andi _R3, _R3, 0x20          ;                   \
  beqz _R3, 2b                 ;                   \
  sb _R1, 0(_R2)               ;                   \
  addi _STR_PTR, _STR_PTR, 1   ;                   \
  j 1b                         ;                   \
3:

##### Access Fault #####

#define RVMODEL_ACCESS_FAULT_ADDRESS 0x00000000

##### Machine Timer (CLINT) #####

#define RVMODEL_MTIMECMP_ADDRESS  0x02004000
#define RVMODEL_MTIME_ADDRESS  0x0200BFF8

##### Machine Interrupts #####

#define RVMODEL_INTERRUPT_LATENCY 10
#define RVMODEL_TIMER_INT_SOON_DELAY 5000

/* Only the timer interrupt is implemented: these are never used (the
   configuration says there are no external or software interrupts). */
#define RVMODEL_SET_MEXT_INT(_R1, _R2)
#define RVMODEL_CLR_MEXT_INT(_R1, _R2)
#define RVMODEL_SET_MSW_INT(_R1, _R2)
#define RVMODEL_CLR_MSW_INT(_R1, _R2)
#define RVMODEL_SET_SEXT_INT(_R1, _R2)
#define RVMODEL_CLR_SEXT_INT(_R1, _R2)
#define RVMODEL_SET_SSW_INT(_R1, _R2)
#define RVMODEL_CLR_SSW_INT(_R1, _R2)

#endif // _RVMODEL_MACROS_H

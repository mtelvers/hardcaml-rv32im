# An RV32IM core in Hardcaml

A RISC-V core written in [Hardcaml](https://github.com/janestreet/hardcaml)
(OCaml), verified instruction by instruction against QEMU and by the
official RISC-V architecture tests, and running on a Digilent Nexys A7
(Artix-7 100T) at 75 MHz. As a demonstration of what it can do, it plays
Doom: the shareware version, from DDR2, at 33 frames per second (its own limit is 35).

## The core

[`src/cpu.ml`](src/cpu.ml) implements

- **RV32I** and **M** (multiply and divide), with **Zicsr**, **Zicntr**,
  **Zihpm** (counters 3-31 read as zero) and **Zifencei**;
- **machine mode** (Sm 1.13): mstatus, misa, mie/mip, mtvec (direct and
  vectored), mscratch, mepc, mcause, mtval, mcycle, minstret, the ID
  registers; traps for illegal instructions, ECALL, EBREAK, misaligned
  jumps, loads and stores, and access faults; the machine timer interrupt
  (a CLINT at the usual address).

It is a four-stage pipeline (fetch, decode, execute, memory and commit)
with forwarding: a taken branch or jump costs one cycle, a load used by the
next instruction one more, multiplication two cycles and division 34.
Nothing stalls the whole pipeline: a fetch that misses is a bubble, and a
load or store that misses is replayed (everything younger cancelled, the
instruction run again once its line is in), with whatever holds or cancels
a stage coming straight from a register.

Not implemented (all optional): supervisor and user modes, PMP, compressed
instructions, misaligned accesses in hardware (they trap), external and
software interrupts.

## Verification

- **[riscv-arch-test](https://github.com/riscv-non-isa/riscv-arch-test)**
  (ACT4), generated for this core's configuration with the Sail reference
  model ([`test/arch-test`](test/arch-test)): **107 of 107** pass, in
  simulation and on the board: I 39, M 8, Zmmul 4, Zicsr 6, Zicntr 2,
  Zihpm 2, Zifencei 1, Sm 29, exceptions 4, interrupts 12.
- **[riscv-tests](https://github.com/riscv-software-src/riscv-tests)**
  rv32ui, rv32um and rv32mi in their standard environment: 65 of 67 pass;
  the other two need optional features this core doesn't have (PMP,
  misaligned accesses in hardware).
- **Lockstep with QEMU**: each test program, picolibc's test, and 58 of the
  riscv-tests run in simulation with the program counter and all 32
  registers compared against QEMU's before every instruction
  ([`sim/lockstep.ml`](sim/lockstep.ml)). The same programs run again
  through a deliberately tiny cache with random memory latency.
- **Randomised tests** of the cache and of the DDR2 bridge against
  reference models.

## Performance

Doom's `-timedemo demo1` (5026 tics) on the board:

| | clock | frames per second |
|---|---|---|
| first multi-cycle core | 50 MHz | 10.3 |
| pipelined | 50 MHz | 18.3 |
| pipelined | 75 MHz | 24.5 |
| line-wide 128 KiB cache | 75 MHz | 31.9 |
| one clock domain with the DDR2 controller | 75 MHz | 33.1 |
| with sound effects and machine mode | 75 MHz | 32.8 |

1.37 cycles per instruction on Doom (8.4 billion instructions in 154 s):
of all cycles, 11.6% wait for memory, 8.2% are taken branches, 4.8%
load-use bubbles and 2.3% multiply/divide.
The whole design (core, cache, DDR2 controller, video, sound, UART) uses
7.4K LUTs, 5.2K flip-flops and 86 block RAM tiles (of the 100T's 63K, 127K and 135).

## The system

- **Memory**: a 128 KiB write-back cache ([`src/cache.ml`](src/cache.ml))
  shared by instruction and data ports (so stores are seen by fetches), in
  front of the board's 128 MiB DDR2 through LiteDRAM
  ([`ddr/`](ddr), [`src/dram_bridge.ml`](src/dram_bridge.ml)). A line moves
  in or out of the cache in one cycle.
- **Devices** at QEMU virt's addresses, so the same programs run in both:
  a 16550-style UART, the test device that ends a program, and the CLINT;
  and for Doom, a 320x200 256-colour framebuffer on the VGA port, a PS/2
  keyboard (a USB keyboard on the board's host port) and sound
  ([`src/board.ml`](src/board.ml)).
- **The host link**: programs are loaded over the USB-UART at 2 Mbaud and
  the link becomes their terminal ([`bin/rv.ml`](bin/rv.ml)).

## Doom

[doomgeneric](https://github.com/ozkl/doomgeneric) (a submodule) with a
platform layer in [`doom/`](doom): the WAD stays where it was loaded and
Doom reads it in place; frames go straight to the framebuffer; eight sound
channels are mixed in software; no music. Built with picolibc for RV32IM.
The shareware `doom1.wad` isn't in the repository.

## Building and running

The OCaml builds with dune (or day10):

    dune build @runtest            # the simulations and tests

The test programs, QEMU's traces of them, and the architecture tests are
built by scripts in `test/` (needing `riscv64-unknown-elf-gcc`, picolibc,
`qemu-system-riscv32`, and for the architecture tests Docker); the
bitstream by `fpga/build.sh board_ddr` (Vivado). `tools/pi.sh` loads and
runs programs on a board attached to another machine:

    tools/pi.sh load fpga/build/board_ddr/top.bit
    tools/pi.sh run doom/out/doom.elf doom1.wad@0x87000000

## Open-source FPGA tools

The design also builds with [openXC7](https://github.com/openXC7) (Yosys,
nextpnr-xilinx, Project X-Ray) instead of Vivado: `fpga/openxc7.sh board`
(block RAM) or `fpga/openxc7.sh board_ddr` (DDR2), in two to four minutes,
at the same 75 MHz. On the board it passes the same 172 of 174 tests as the
Vivado build, and Doom's timedemo runs at **32.7 fps** (Vivado's: 32.8).
Two things nextpnr doesn't do are done by the script:

- Project X-Ray has no SSTL18 (DDR2's I/O standard), so the DDR2 pins are
  configured as SSTL15, whose inputs are the same comparator against the
  reference voltage, in a bank still at 1.8 V;
- nextpnr ignores `INTERNAL_VREF`, so `fpga/internal_vref.py` adds the
  bank's 0.9 V reference to the bitstream directly.

The core is built for this: nothing holds or cancels the pipeline but
registers (see [`src/cpu.ml`](src/cpu.ml)). An earlier version froze the
whole pipeline on a cache miss with a signal from the tag comparison;
Vivado coped by replicating that net, nextpnr doesn't, and it made 61 MHz.

## Future work

- **Branch prediction.** Taken branches and jumps cost a cycle each, 8% of
  Doom's cycles. They are also the remaining timing limit in both
  toolchains: a taken branch's target goes from the execute stage straight
  to the instruction cache's RAM addresses in one cycle. A branch target
  buffer with two-bit counters in fetch would recover most of those cycles
  and take that path off the critical list.
- **A faster clock.** The core runs on the DDR2 controller's 75 MHz user
  clock. Beyond that needs both the item above and either LiteDRAM
  regenerated for a faster system clock (`ddr/generate.sh`) or the core
  back on its own clock (`Dram_bridge` still supports crossing clock
  domains).
- **Optional extensions.** Compressed instructions (C: denser code, fewer
  instruction-cache misses), user mode and PMP, external and software
  interrupts, misaligned accesses in hardware (they trap now).
- **Upstream.** nextpnr-xilinx accepts SSTL18 silently and builds pins with
  no input buffer, and ignores `INTERNAL_VREF` though Project X-Ray knows
  its bits (see `fpga/openxc7.sh` and `fpga/internal_vref.py`).

The design history, measurements and the reasons behind decisions are in
the git log.

## Licences

This project is MIT-licensed ([`LICENSE`](LICENSE)). doomgeneric is GPL-2.0 (a submodule, built separately); LiteDRAM's generated
controller BSD-2-Clause; the riscv-tests environment in
`test/riscv-tests/env-p` BSD-3-Clause.

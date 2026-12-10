#!/bin/bash
# Build the test programs (RV32IM, bare metal) and record QEMU's trace of
# each: out/NAME.elf and out/NAME.trace (the pc and register lines of QEMU's
# per-instruction log). Run on the host: the RISC-V compiler and QEMU aren't
# in the day10 container.
#
#   test/programs/build.sh [NAME...]     default: every *.c here except rt.c
#
# Programs named board_* wait for input on the UART, so they have no trace.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p out
names=("$@")
if [ ${#names[@]} -eq 0 ]; then
  for c in *.c; do [ "$c" = rt.c ] || names+=("${c%.c}"); done
fi
for n in "${names[@]}"; do
  riscv64-unknown-elf-gcc -march=rv32im -mabi=ilp32 -O2 -nostdlib -ffreestanding \
    -fno-builtin -Wl,--no-warn-rwx-segments -T link.ld start.S rt.c "$n.c" -lgcc -o "out/$n.elf"
  if [[ $n == board_* ]]; then echo "$n: built (no trace)"; continue; fi
  timeout 60 qemu-system-riscv32 -M virt -cpu "$(cat ../qemu-cpu)" -bios none -kernel "out/$n.elf" -nographic \
    -accel tcg,one-insn-per-tb=on -d cpu,nochain -D "out/$n.log" > "out/$n.expected" < /dev/null
  grep -E '^ (pc|x[0-9])' "out/$n.log" > "out/$n.trace"
  rm "out/$n.log"
  echo "$n: $(grep -c '^ pc' "out/$n.trace") instructions; output $(head -c 60 "out/$n.expected" | tr '\n' ' ')"
done

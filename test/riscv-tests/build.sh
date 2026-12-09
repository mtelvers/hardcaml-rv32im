#!/bin/bash
# Build the official riscv-tests for RV32I and RV32M with our bare
# environment (riscv_test.h), and record QEMU's trace of each, as
# test/programs/build.sh does: test/programs/out/rv32u{i,m}-NAME.{elf,trace}.
#
#   test/riscv-tests/build.sh PATH-TO-riscv-tests-CHECKOUT
#
# (https://github.com/riscv-software-src/riscv-tests; not vendored here.)
# ma_data is left out: it tests misaligned accesses, which need traps.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
src=${1:?usage: $0 PATH-TO-riscv-tests}
out=$here/../programs/out
mkdir -p "$out"
for suite in rv32ui rv32um; do
  for s in "$src"/isa/$suite/*.S; do
    n=$(basename "$s" .S)
    [ "$n" = ma_data ] && continue
    name=$suite-$n
    riscv64-unknown-elf-gcc -march=rv32im_zifencei -mabi=ilp32 -nostdlib -nostartfiles \
      -Wl,--no-warn-rwx-segments -T "$here/../programs/link.ld" \
      -I "$here" -I "$src/isa/macros/scalar" "$s" -o "$out/$name.elf"
    timeout 60 qemu-system-riscv32 -M virt -bios none -kernel "$out/$name.elf" -nographic \
      -accel tcg,one-insn-per-tb=on -d cpu,nochain -D "$out/$name.log" > /dev/null < /dev/null
    grep -E '^ (pc|x[0-9])' "$out/$name.log" > "$out/$name.trace"
    rm "$out/$name.log"
    printf '%s ' "$name"
  done
done
echo

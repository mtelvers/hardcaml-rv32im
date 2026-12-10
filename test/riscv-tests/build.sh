#!/bin/bash
# Build the official riscv-tests for RV32I, RV32M and machine mode (rv32ui,
# rv32um, rv32mi) with the standard "p" environment (env-p/riscv_test.h: the
# official one, reporting to QEMU's test device), and record QEMU's trace of
# each, as test/programs/build.sh does:
# test/programs/out/rv32u{i,m}-NAME.{elf,trace}, rv32mi-NAME.{elf,trace}.
#
#   test/riscv-tests/build.sh PATH-TO-riscv-tests-CHECKOUT
#
# (https://github.com/riscv-software-src/riscv-tests, with its env submodule;
# not vendored here.)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
src=${1:?usage: $0 PATH-TO-riscv-tests}
out=$here/../programs/out
mkdir -p "$out"
for suite in rv32ui rv32um rv32mi; do
  for s in "$src"/isa/$suite/*.S; do
    n=$(basename "$s" .S)
    name=$suite-$n
    riscv64-unknown-elf-gcc -march=rv32im_zicsr_zifencei -mabi=ilp32 -nostdlib -nostartfiles \
      -Wl,--no-warn-rwx-segments -T "$src/env/p/link.ld" \
      -I "$here/env-p" -I "$src/env" -I "$src/isa/macros/scalar" "$s" -o "$out/$name.elf"
    timeout 20 qemu-system-riscv32 -M virt -cpu "$(cat "$here/../qemu-cpu")" -bios none -kernel "$out/$name.elf" -nographic \
      -accel tcg,one-insn-per-tb=on -d cpu,nochain -D "$out/$name.log" > /dev/null < /dev/null || echo "($name: QEMU timed out)"
    grep -E '^ (pc|x[0-9])' "$out/$name.log" > "$out/$name.trace"
    rm "$out/$name.log"
    printf '%s ' "$name"
  done
done
echo

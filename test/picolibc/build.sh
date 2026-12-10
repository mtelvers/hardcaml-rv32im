#!/bin/bash
# Build the picolibc test program and record QEMU's trace, as
# test/programs/build.sh does: test/programs/out/libc_test.{elf,trace,expected}.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
out=$here/../programs/out
mkdir -p "$out"
n=libc_test
# --crt0=hosted: start-up that calls exit(main()). Code and data inside the simulation's 256 KiB of RAM.
riscv64-unknown-elf-gcc --specs=picolibc.specs --crt0=hosted -march=rv32im -mabi=ilp32 -O2 \
  -Wl,--defsym=__flash=0x80000000 -Wl,--defsym=__flash_size=0x20000 \
  -Wl,--defsym=__ram=0x80020000 -Wl,--defsym=__ram_size=0x20000 \
  -Wl,--no-warn-rwx-segments \
  "$here/platform.c" "$here/$n.c" -o "$out/$n.elf"
timeout 60 qemu-system-riscv32 -M virt -cpu "$(cat "$(dirname "$0")/../qemu-cpu")" -bios none -kernel "$out/$n.elf" -nographic \
  -accel tcg,one-insn-per-tb=on -d cpu,nochain -D "$out/$n.log" > "$out/$n.expected" < /dev/null
grep -E '^ (pc|x[0-9])' "$out/$n.log" > "$out/$n.trace"
rm "$out/$n.log"
echo "$n: $(grep -c '^ pc' "$out/$n.trace") instructions"
cat "$out/$n.expected"

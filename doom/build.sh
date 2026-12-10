#!/bin/bash
# Build doomgeneric for RV32IM with picolibc: out/doom.elf for the board,
# out/doom-qemu.elf for qemu-system-riscv32 -M virt (no video device or
# keyboard; see platform.c).
#
#   doom/build.sh
set -euo pipefail
cd "$(dirname "$0")"
src=../third_party/doomgeneric/doomgeneric
mkdir -p out
# The stock sources, less the other platforms and the stdio WAD reader.
sources=$(cd "$src" && ls *.c | grep -v -E '^(doomgeneric_.*|w_file_stdc|i_sdlmusic|i_sdlsound|i_allegromusic|i_allegrosound)\.c$')
flags=(--specs=picolibc.specs --crt0=hosted -march=rv32im -mabi=ilp32 -O2
  -DCMAP256 -DDOOMGENERIC_RESX=320 -DDOOMGENERIC_RESY=200 -DNORMALUNIX -D_DEFAULT_SOURCE
  -DFEATURE_SOUND -I include -I "$src" -w -ffunction-sections -fdata-sections -Wl,--gc-sections
  -Wl,--defsym=__flash=0x80000000 -Wl,--defsym=__flash_size=0x200000
  -Wl,--defsym=__ram=0x80200000 -Wl,--defsym=__ram_size=0x6DFF000
  -Wl,--no-warn-rwx-segments)
build() {
  local out=$1; shift
  riscv64-unknown-elf-gcc "${flags[@]}" "$@" platform.c sound.c w_file_mem.c \
    $(for f in $sources; do echo "$src/$f"; done) -lm -o "out/$out"
  riscv64-unknown-elf-size "out/$out"
}
build doom.elf
build doom-qemu.elf -DRV_QEMU

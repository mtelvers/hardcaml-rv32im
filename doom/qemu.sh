#!/bin/bash
# Run out/doom-qemu.elf under QEMU with the WAD and a command line loaded
# where platform.c expects them.
#   doom/qemu.sh WAD [DOOM ARGS...]      e.g. doom/qemu.sh scratch/wad/doom1.wad -timedemo demo1
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
wad=$(realpath "$1"); shift
args=$(mktemp)
trap 'rm -f "$args"' EXIT
{ printf 'ARGS'; printf '%s\0' -iwad "$(basename "$wad")" "$@"; printf '\0'; } > "$args"
exec qemu-system-riscv32 -M virt -cpu "$(cat "$here/../test/qemu-cpu")" -m 128M -bios none -nographic ${QEMU_FLAGS:-} \
  -kernel "$here/out/doom-qemu.elf" \
  -device loader,file="$args",addr=0x86FFF000,force-raw=on \
  -device loader,file="$wad",addr=0x87000000,force-raw=on

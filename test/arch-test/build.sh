#!/bin/bash
# Build riscv-arch-test (ACT4) for this core: the configuration in rv32im/
# (from make-config.py), self-checking ELFs generated in the framework's
# Docker image (ghcr.io/riscv/act4-build, with Sail as the reference model),
# copied to test/programs/out/arch-SUITE-NAME.elf for the tests and the board.
#
#   test/arch-test/build.sh PATH-TO-riscv-arch-test
#
# (https://github.com/riscv-non-isa/riscv-arch-test; not vendored here.)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
src=$(cd "${1:?usage: $0 PATH-TO-riscv-arch-test}" && pwd)
out=$here/../programs/out
python3 "$here/make-config.py" "$src"
rm -rf "$src/work/rv32im"
docker run --rm -v "$src:/act4" -v "$here/rv32im:/act4/config/cores/doom/rv32im:ro" \
  ghcr.io/riscv/act4-build:latest bash -lc \
  'cd /act4 && (mise trust >/dev/null 2>&1; true) && CONFIG_FILES=config/cores/doom/rv32im/test_config.yaml make -j16' \
  | grep -E "✓|✗" || true
mkdir -p "$out"
rm -f "$out"/arch-*.elf
find "$src/work/rv32im/elfs" -name "*.elf" | while read -r f; do
  cp "$f" "$out/arch-$(basename "$(dirname "$f")")-$(basename "$f")"
done
ls "$out"/arch-*.elf | wc -l

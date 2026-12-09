#!/bin/bash
# Hardcaml -> Verilog -> Vivado bitstream -> board (via the Raspberry Pi).
#
#   fpga/build.sh DESIGN            generate, build and program
#   fpga/build.sh DESIGN --no-load  generate and build only
#
# DESIGN is board; constraints come from fpga/DESIGN.xdc.
# If fpga/DESIGN.sources exists, it lists more Verilog files (one per line,
# relative to the repository) to build with the generated top.v.
#
# Bitstreams are loaded into the FPGA's configuration SRAM, which is lost at
# power-off. The factory demo in QSPI flash is left untouched.

set -eu

here=$(cd "$(dirname "$0")" && pwd)
design=${1:?usage: $0 DESIGN [--no-load]}
shift
root=$(dirname "$here")
out=$here/build/$design
# shellcheck disable=SC1091
. "$root/tools/pi.conf"
pi_ssh="ssh -p $PI_PORT $PI_HOST"
pi_scp="scp -P $PI_PORT"

: "${VIVADO_SETTINGS:=$HOME/Xilinx/2026.1/Vivado/settings64.sh}"

mkdir -p "$out"

echo "== Generating Verilog"
(cd "$root" && day10 exec . -- dune exec --no-print-directory -- bin/generate.exe "$design") \
  > "$out/top.v"

extra=""
if [ -f "$here/$design.sources" ]; then
  extra=$(sed "s|^|$root/|" "$here/$design.sources" | tr '\n' ' ')
fi

echo "== Vivado"
# shellcheck disable=SC1090
. "$VIVADO_SETTINGS"
(cd "$out" && vivado -mode batch -nojournal -log vivado.log \
  -source "$here/build.tcl" -tclargs "$out/top.v" "$here/$design.xdc" "$out" "$extra")

if [ "${1:-}" = "--no-load" ]; then
  exit 0
fi

echo "== Programming the board"
$pi_scp "$out/top.bit" "$PI_HOST:/tmp/top.bit"
$pi_ssh openFPGALoader -b nexys_a7_100 /tmp/top.bit

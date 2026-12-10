#!/bin/bash
# Hardcaml -> Verilog -> openXC7 (Yosys + nextpnr + fpga-as) -> board via the Pi.
#
#   fpga/openxc7.sh DESIGN            generate, build and program
#   fpga/openxc7.sh DESIGN --no-load  generate and build only
#
# DESIGN is board or board_ddr; constraints come from fpga/DESIGN.xdc,
# extra Verilog from fpga/DESIGN.sources (as for build.sh).
#
# Same Verilog and constraints as build.sh (Vivado), so results can be compared.
# Commands follow openXC7/demo-projects' openXC7.mk.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
design=${1:?usage: $0 DESIGN [--no-load]}
shift
root=$(dirname "$here")
out=$here/build-openxc7/$design
part=xc7a100tcsg324-1

: "${OPENXC7:=$HOME/opt/openxc7}"
# shellcheck disable=SC1091
source "$OPENXC7/export.sh"
chipdb=$OPENXC7/chipdb/xc7a100tcsg324.bin

if [ ! -f "$chipdb" ]; then
  echo "== Generating chip database (one-off, ~2 min)"
  mkdir -p "$(dirname "$chipdb")"
  python3 "$NEXTPNR_XILINX_DIR/share/nextpnr/himbaechel/uarch/xilinx/gen/xilinx_gen.py" \
    --xray "$PRJXRAY_DB_DIR/artix7" --device xc7a100t --bba "$chipdb.bba"
  bbasm -l "$chipdb.bba" "$chipdb"
  rm -f "$chipdb.bba"
fi

mkdir -p "$out"

echo "== Generating Verilog"
(cd "$root" && day10 exec . -- dune exec --no-print-directory -- bin/generate.exe "$design") \
  > "$out/top.v"

extra=()
if [ -f "$here/$design.sources" ]; then
  while read -r f; do extra+=("$root/$f"); done < "$here/$design.sources"
fi

echo "== Yosys"
yosys -q -l "$out/yosys.log" \
  -p "synth_xilinx -flatten -abc9 -arch xc7 -top top; stat; write_json $out/top.json" \
  "$out/top.v" "${extra[@]}"

echo "== nextpnr"
# nextpnr's XDC parser is stricter than Vivado's about two things in Digilent's
# files:
#  - it splits "{ SW[0] }" on the spaces and then asserts
#    (xdc.cc: str.back() == '}'), so tighten "{ name }" to "{name}";
#  - it strips "# comment" but not the ";" before it, which then sticks to
#    "[get_ports ...]" and fails as "failed to parse target".
# It also has no timing exceptions, so LiteDRAM's set_false_path and
# set_max_delay lines are dropped, and set_clock_groups (over several lines).
# Project X-Ray doesn't know SSTL18 (DDR2's I/O standard), only SSTL15 and
# SSTL135, and nextpnr quietly makes SSTL18 pins LVCMOS outputs with no
# input buffer. SSTL15's input is the same comparator against VREF, so the
# DDR2 pins are configured as SSTL15; the bank still runs at the 1.8 V the
# board supplies, with internal_vref.py setting its 0.9 V reference.
sed -E -e 's/\{ *([^ {}]+) *\}/{\1}/g' -e 's/; *(#.*)?$//' \
  -e '/^set_(false_path|max_delay)/d' -e '/^set_clock_groups/,/[^\\]$/d' \
  -e 's/IOSTANDARD (DIFF_)?SSTL18_II/IOSTANDARD \1SSTL15/' \
  "$here/$design.xdc" > "$out/$design.xdc"
nextpnr-xilinx --chipdb "$chipdb" --xdc "$out/$design.xdc" \
  --json "$out/top.json" --fasm "$out/top.fasm" \
  --log "$out/nextpnr.log"

# nextpnr ignores INTERNAL_VREF; set the banks' reference voltages directly.
python3 "$here/internal_vref.py" "$here/$design.xdc" "$PRJXRAY_DB_DIR/artix7" "$part" >> "$out/top.fasm"

echo "== fpga-as"
# Write to a temporary file: a failure part-way must not leave a truncated
# top.bit behind (see the comment on .DELETE_ON_ERROR in openXC7.mk).
fpga-as --prjxray_db_path="$PRJXRAY_DB_DIR/artix7" --part "$part" \
  "$out/top.fasm" > "$out/top.bit.tmp"
mv "$out/top.bit.tmp" "$out/top.bit"

if [ "${1:-}" = "--no-load" ]; then
  exit 0
fi

echo "== Programming the board"
"$root/tools/pi.sh" load "$out/top.bit"

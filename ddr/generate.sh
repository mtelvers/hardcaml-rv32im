#!/bin/bash
# Regenerate the LiteDRAM DDR2 controller (ddr/build) from nexys_a7_ddr2.yml.
# Needs LiteX: python3 -m venv ~/opt/litex/venv &&
#   ~/opt/litex/venv/bin/pip install migen litex litedram
# (built with litex/litedram 2024.12). The output is committed, so building
# the bitstream doesn't need LiteX. LiteDRAM is BSD-2-Clause (Enjoy-Digital).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here"
"${LITEX_VENV:-$HOME/opt/litex/venv}/bin/litedram_gen" nexys_a7_ddr2.yml --output-dir build

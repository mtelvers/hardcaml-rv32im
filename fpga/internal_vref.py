#!/usr/bin/env python3
"""FASM lines for the XDC's INTERNAL_VREF settings, which nextpnr ignores
("INTERNAL_VREF isn't supported"): Project X-Ray knows the bits, as
HCLK_IOI3.VREF.V_<mV>_MV on each bank's HCLK_IOI3 tile. Without them, inputs
like the DDR2's SSTL18 have no reference voltage.

    internal_vref.py XDC PRJXRAY_ARTIX7_DB PART   (prints FASM lines)
"""
import csv, json, re, sys
from pathlib import Path

xdc, db, part = sys.argv[1], Path(sys.argv[2]), sys.argv[3]
device = re.match(r"(xc7a\d+t)", part).group(1)
grid = json.loads((db / device / "tilegrid.json").read_text())
pins = list(csv.DictReader(open(db / part / "package_pins.csv")))
hclks = [(n, t) for n, t in grid.items() if t["type"] == "HCLK_IOI3"]
for m in re.finditer(r"INTERNAL_VREF\s+([0-9.]+)\s+\[get_iobanks\s+(\d+)\]", Path(xdc).read_text()):
    millivolts, bank = round(float(m.group(1)) * 1000), m.group(2)
    tiles = [grid[p["tile"]] for p in pins if p["bank"] == bank and p["tile"] in grid]
    if not tiles:
        sys.exit(f"bank {bank}: no pins found")
    x = tiles[0]["grid_x"]
    y = sum(t["grid_y"] for t in tiles) / len(tiles)
    # The bank's HCLK_IOI3: on its side of the chip, nearest its middle.
    name, _ = min(hclks, key=lambda nt: (abs(nt[1]["grid_x"] - x), abs(nt[1]["grid_y"] - y)))
    print(f"{name}.VREF.V_{millivolts}_MV")

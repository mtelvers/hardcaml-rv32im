#!/usr/bin/env python3
"""Set the XDC's INTERNAL_VREF voltages in nextpnr's FASM, which nextpnr
ignores ("INTERNAL_VREF isn't supported"): Project X-Ray knows the bits, as
HCLK_IOI3.VREF.V_<mV>_MV on each bank's HCLK_IOI3 tile. Without them, inputs
like the DDR2's have no reference voltage. nextpnr may set a VREF of its own
for the bank (0.675 V for SSTL15 pins): that is replaced, not added to (the
two settings' bits would mix).

    internal_vref.py XDC PRJXRAY_ARTIX7_DB PART FASM   (edits FASM in place)
"""
import csv, json, re, sys
from pathlib import Path

xdc, db, part, fasm = sys.argv[1], Path(sys.argv[2]), sys.argv[3], Path(sys.argv[4])
device = re.match(r"(xc7a\d+t)", part).group(1)
grid = json.loads((db / device / "tilegrid.json").read_text())
pins = list(csv.DictReader(open(db / part / "package_pins.csv")))
hclks = [(n, t) for n, t in grid.items() if t["type"] == "HCLK_IOI3"]
settings = {}
for m in re.finditer(r"INTERNAL_VREF\s+([0-9.]+)\s+\[get_iobanks\s+(\d+)\]", Path(xdc).read_text()):
    millivolts, bank = round(float(m.group(1)) * 1000), m.group(2)
    tiles = [grid[p["tile"]] for p in pins if p["bank"] == bank and p["tile"] in grid]
    if not tiles:
        sys.exit(f"bank {bank}: no pins found")
    x = tiles[0]["grid_x"]
    y = sum(t["grid_y"] for t in tiles) / len(tiles)
    # The bank's HCLK_IOI3: on its side of the chip, nearest its middle.
    name, _ = min(hclks, key=lambda nt: (abs(nt[1]["grid_x"] - x), abs(nt[1]["grid_y"] - y)))
    settings[name] = f"{name}.VREF.V_{millivolts}_MV"
lines = [l for l in fasm.read_text().splitlines()
         if not any(l.startswith(f"{name}.VREF.") for name in settings)]
fasm.write_text("\n".join(lines + list(settings.values())) + "\n")
for line in settings.values():
    print(line)

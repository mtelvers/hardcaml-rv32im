#!/usr/bin/env python3
"""Turn a frame printed by platform.c's -rvshot (from stdin) into a PNG,
doubled to 640x400 as the board shows it.

    doom/qemu.sh WAD -timedemo demo1 -rvshot 1000 | doom/frame.py out.png
"""
import sys
from PIL import Image

lines = iter(sys.stdin.read().splitlines())
for line in lines:
    if line.startswith("#FRAME"):
        break
else:
    sys.exit("no frame in the input")
palette = [tuple(bytes.fromhex(next(lines))) for _ in range(256)]
image = Image.new("RGB", (320, 200))
for y in range(200):
    row = bytes.fromhex(next(lines))
    for x in range(320):
        image.putpixel((x, y), palette[row[x]])
image.resize((640, 400), Image.NEAREST).save(sys.argv[1])

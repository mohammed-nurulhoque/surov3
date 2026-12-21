"""Decode the SPI testbench capture into a 2x2 contact sheet (portable graymap)."""
from pathlib import Path
import sys

frames = Path(sys.argv[1]).read_bytes()
assert len(frames) == 92 * 1024, "incomplete simulation"
out = sys.stdout.buffer
out.write(b"P5\n268 140\n255\n")
for y in range(140):
    row = bytearray([36] * 268)
    for i, frame in enumerate((30, 59, 75, 91)):
        v = y - 4 - (i // 2) * 68
        if 0 <= v < 64:
            start = frame * 1024 + (v // 8) * 128
            for x, byte in enumerate(frames[start:start + 128]):
                row[4 + (i % 2) * 132 + x] = 255 if byte & (1 << (v % 8)) else 0
    out.write(row)

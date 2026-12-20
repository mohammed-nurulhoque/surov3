#!/usr/bin/env python3
"""Restrict a Verilator SAIF to the traced window, optionally retiming it.

Verilator's SAIF DURATION starts at time 0 even when $dumpvars is called later, and
the untraced prefix is accounted as T0. Given the window length, drop that prefix so
toggle densities (TC / DURATION) reflect the window only.

--scale S multiplies every duration by S while keeping toggle counts, which is what a
cycle-based simulation at a clock period S times longer would record.

usage: saif_window.py in.saif out.saif WINDOW_PS [--scale S]
"""
import re
import sys

src, dst, window = sys.argv[1], sys.argv[2], int(sys.argv[3])
scale = float(sys.argv[sys.argv.index("--scale") + 1]) if "--scale" in sys.argv else 1.0

text = open(src).read()
duration = int(re.search(r"\(DURATION (\d+)\)", text).group(1))
prefix = duration - window
assert prefix >= 0, "window longer than the dump"
text = text.replace(f"(DURATION {duration})", f"(DURATION {round(window * scale)})", 1)
text = re.sub(r"\(T0 (\d+)\)", lambda m: f"(T0 {round(max(0, int(m.group(1)) - prefix) * scale)})", text)
if scale != 1.0:
    text = re.sub(r"\((T1|TZ|TX|TB) (\d+)\)", lambda m: f"({m.group(1)} {round(int(m.group(2)) * scale)})", text)
open(dst, "w").write(text)

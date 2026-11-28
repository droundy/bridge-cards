#!/usr/bin/env python3
"""average.py OUT FILE... : averages snapshot files (one weight a line) into OUT."""
import sys
out, files = sys.argv[1], sys.argv[2:]
total = None
for f in files:
    w = [float(x) for x in open(f).read().split()]
    total = w if total is None else [a + b for a, b in zip(total, w)]
with open(out, "w") as o:
    o.write("".join(f"{x / len(files)!r}\n" for x in total))

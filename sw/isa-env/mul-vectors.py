"""Emit an independent table of inputs and Zmmul answers for mul-check.S."""
import itertools
import random
import sys


def signed(x, bits):
    sign = 1 << (bits - 1)
    return (x ^ sign) - sign


def vectors(w):
    # Booth digits, signed checkpoint boundaries, unsigned correction, MULW.
    mask = (1 << w) - 1
    half = 1 << (w // 2 - 1)
    top = 1 << (w - 1)
    edge = [0, 1, 2, 3, -1, -2, -3, half - 1, half, half + 1,
            -half - 1, -half, -half + 1, 2 * half - 1, 2 * half,
            top - 1, top, top + 1, mask // 3, 2 * (mask // 3)]
    yield from itertools.product(edge, repeat=2)
    rng = random.Random(0x5A17)
    for _ in range(200):
        a, b = rng.getrandbits(w), rng.getrandbits(w)
        yield a, b
        yield rng.randrange(-half, half), b
        yield a, rng.randrange(-half, half)


w = int(sys.argv[1])
mask = (1 << w) - 1
for a, b in vectors(w):
    a, b = a & mask, b & mask
    x, y = signed(a, w), signed(b, w)
    row = [a, b, a * b, (x * y) >> w, (x * b) >> w, (a * b) >> w]
    if w == 64:
        row.append(signed((a * b) & 0xffffffff, 32))
    print(".dword" if w == 64 else ".word", ", ".join(hex(n & mask) for n in row))

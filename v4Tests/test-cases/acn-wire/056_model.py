#!/usr/bin/env python3
"""Rows of acn-wire/056 for its C and Ada drivers: a i u, then q q2 r as mantissa and exponent (exact), then the presence of
x0 .. x13 as a bit mask (x0 = bit 0). The expressions of 056.acn in double precision, an INTEGER side rounded to it."""
import struct


def f32(x):
    return struct.unpack(">f", struct.pack(">f", x))[0]


def exact(x):
    """x = m * 2 ** e, m odd"""
    if x == 0:
        return 0, 0
    n, d = x.as_integer_ratio()
    e = -(d.bit_length() - 1)
    while n % 2 == 0:
        n, e = n // 2, e + 1
    return n, e


BIG = 1 << 24
rows = [(a, i, u, q, 0.0, r) for a, q in [(0, 0.0), (1, 0.1), (2, 2.0), (2, 3.0), (2, 3.5), (3, -0.1), (4, 0.5), (4, 1.0), (10, -7.0), (10, 6.5), (10, 11.5)]
        for i, u, r in [(0, 0, 0.0), (3, 3, 2.5), (-7, 2, 2.6)]]
# a REAL field of 32 bits and an INTEGER that needs more than its 24 bits
rows += [(0, i, u, q, q2, r) for i, u, q, q2, r in [
    (BIG + 1, BIG + 1, float(BIG), 0.0, float(BIG)), (BIG, BIG, float(BIG), 0.0, float(BIG)), (BIG - 1, BIG - 1, float(BIG), 0.0, float(BIG)),
    (-BIG - 1, BIG + 3, float(-BIG), 0.0, float(-BIG)), (-BIG, BIG + 3, float(-BIG), 0.0, float(BIG + 3)),
    (BIG, 1, float(BIG), 1.0, 1.0), (BIG + 1, 1, float(BIG), 1.0, 0.5), (BIG, 1, float(BIG), 0.5, 1.5), (0, 0, float(BIG), float(-BIG), 0.0)]]
# more than the 53 bits of the REAL type: rounded
P53 = 1 << 53
rows += [(0, i, u, q, 0.0, r) for i, u, q, r in [
    (P53 + 1, P53 + 1, 9007199254740992.0, 9007199254740992.0), (P53 + 3, P53 + 3, 9007199254740992.0, 9007199254740994.0),
    ((1 << 63) - 1, (1 << 64) - 1, 9223372036854775808.0, 9223372036854775808.0), (-(1 << 63) + 1, 1 << 63, -9223372036854775808.0, 9223372036854775808.0),
    ((1 << 63) - 1, (1 << 64) - 1, 18446744073709551616.0, 18446744073709551616.0)]]
rows += [(1, 0, 0, 2.6, 0.0, 2.6), (1, 0, 0, 2.5, 0.1, 2.5), (1, -5, 5, -2.5, 0.0, -2.5), (1, -5, 5, -2.75, 0.25, 2.0)]
# with -slim 4.9.249.0 added / compared these in 32 bits: q + q2 rounds up beyond 0.3 (C, Ada), 0.3 is no longer less than q (Ada)
rows += [(0, 0, 0, 0.234929785, 0.0650702119, 0.0), (0, 0, 0, 0.3, 0.0, 0.0)]

for a, i, u, q, q2, r in rows:
    q, q2 = f32(q), f32(q2)
    fi, fu = float(i), float(u)
    xs = [a > 1.5, q > 0.0, a + 1.0 < q, q >= fi, q < fi, fu <= r, r > fi, a - 3.0 > q, q + q2 > fi, not (q * 2.0 > -5.0) and r < 2.6,
          q < 2.6, fu > q, q + q2 > 0.3, q > 0.3]
    mask = sum(1 << k for k, x in enumerate(xs) if x)
    print(a, i, u, *exact(q), *exact(q2), *exact(r), mask)

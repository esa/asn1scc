#!/usr/bin/env python3
"""Cycle pw2 (Issues 422 / 423 / 424 / 444) wire oracle of acn-wire/048 (word size 8) and 048b (argument 4: word size 4):
the types, their present-when expressions, the value tuples and the exact model of each expression (Python integers,
C truncating division and remainder: '%' is the C remainder in every backend, Ada prints 'rem'). Prints one line per
value tuple, "TYPE values presence" (presence 1 = x present), the table the C and Ada drivers (048_wire_test.c / .adb,
generated from this table, cycle folder pw2/wire/gen048.py) print. HOSTILE lists, per type, received values outside the
field's type range (inside its ACN encoding) that the decoders must reject without undefined behaviour (C) or an
exception (Ada): one type per branch of the judge's received-message pass (H1 stays signed, H2 is evaluated unsigned,
H3 is unsigned with a divisor)."""
import itertools
import math
import sys

WS4 = len(sys.argv) > 1 and sys.argv[1] == "4"
U64 = 2**32 - 1 if WS4 else 2**64 - 1        # UIntMax of the word size
S63 = 2**31 - 1 if WS4 else 2**63 - 1        # SIntMax
SMIN = -S63 - 1
WBITS = 32 if WS4 else 64                    # an ACN encoding as wide as the word


def tdiv(a, b):
    q = abs(a) // abs(b)
    return q if (a >= 0) == (b > 0) else -q


def trem(a, b):
    return a - b * tdiv(a, b)


S20 = list(range(-20, 21))
SQ = math.isqrt(S63)
B = [0, 1, 2, 6, 7, 10, 13, S63, S63 + 1, U64 - 3, U64 - 2, U64 - 1, U64]
W = [0, 3, 10, 20]
ZV = [SMIN, SMIN + 1, -7, -6, -1, 0, 1, 6, 11, 12, 13, S63]
UMAX = "INTEGER (0..%d)" % U64

# name, fields [(name, ASN.1 type, ACN properties, values)], expression, model
T = [
    ("R1", [("s", "INTEGER (-20..20)", "", S20)], "s % 3 == 2", lambda s: trem(s, 3) == 2),
    ("R2", [("s", "INTEGER (-20..20)", "", S20)], "s % -3 == -1", lambda s: trem(s, -3) == -1),
    ("R3", [("s", "INTEGER (-20..20)", "", S20), ("t", "INTEGER (-7..-1)", "", list(range(-7, 0)))],
     "(s % t) * 2 + s / t > 1", lambda s, t: trem(s, t) * 2 + tdiv(s, t) > 1),
    ("R4", [("s", "INTEGER (-20..20)", "", S20)], "(s - 5) / 4 == -2", lambda s: tdiv(s - 5, 4) == -2),
    ("N1", [("s", "INTEGER (-20..20)", "", S20)], "-s % 4 == 3", lambda s: trem(-s, 4) == 3),
    ("M2", [("u", "INTEGER (0..10)", "", list(range(0, 11)))], "(u - 5) % 3 == -2", lambda u: trem(u - 5, 3) == -2),
    ("U1", [("b", UMAX, "", B)], "b / 3 > %d" % (U64 // 3 - 1), lambda b: b // 3 > U64 // 3 - 1),
    ("U2", [("b", UMAX, "", B), ("w", "INTEGER (0..20)", "", W)], "b % 7 + w > 10", lambda b, w: b % 7 + w > 10),
    ("U3", [("b", UMAX, "", B), ("w", "INTEGER (0..20)", "", W)], "b > w", lambda b, w: b > w),
    ("G1", [("s", "INTEGER (-%d..%d)" % (S63, S63), "", [-S63, -1, 0, 1, 2, S63])], "s - 1 < 0", lambda s: s - 1 < 0),
    ("G2", [("s", "INTEGER (-%d..%d)" % (SQ, SQ), "", [-SQ, -SQ + 1, -1, 0, SQ - 1, SQ])], "s * s > %d" % (SQ * SQ - 1),
     lambda s: s * s > SQ * SQ - 1),
    ("K1", [("d", "INTEGER (0..10)", "", list(range(0, 11)))], "d + 50000 * 50000 > 2500000005",
     lambda d: d + 2500000000 > 2500000005),
    ("A1", [("d", "INTEGER (0..15)", "", list(range(0, 16))), ("f", "BOOLEAN", "", [0, 1])], "(d > 3 and f) or d == 0",
     lambda d, f: (d > 3 and f == 1) or d == 0),
    # Fable pw2 F2: each comparison has its own type (u unsigned, s signed); the text is master's
    ("P1", [("u", UMAX, "", [0, 5, 6, S63, S63 + 1, U64]), ("s", "INTEGER (-5..5)", "", [-5, -1, 0, 5])],
     "u > 5 and s < 0", lambda u, s: u > 5 and s < 0),
    # Fable pw2 F7: '%' and '/' on a plain INTEGER are accepted when exact
    ("Z1", [("z", "INTEGER", "", ZV)], "z % 3 == 0", lambda z: trem(z, 3) == 0),
    ("Z2", [("z", "INTEGER", "", ZV)], "z / 2 > 5", lambda z: tdiv(z, 2) > 5),
    # Fable pw2 F4: the received-message pass. H1: signed (the encoding's values fit the signed type); H2: unsigned
    # (an encoding as wide as the word); H3: unsigned (b), a divisor whose sub-tree cannot wrap
    ("H1", [("n", "INTEGER (0..1000)", "encoding pos-int, size %d" % (16 if WS4 else 32), [0, 1, 4, 5, 1000])],
     "n - 4 > 0", lambda n: n - 4 > 0),
    ("H2", [("w", "INTEGER (0..20)", "encoding pos-int, size %d" % WBITS, [0, 1, 2, 20])], "w * w * w > 5",
     lambda w: w * w * w > 5),
    ("H3", [("w", "INTEGER (0..20)", "encoding pos-int, size 8", [0, 3, 20]), ("b", UMAX, "", [0, 3, 4, 100, S63 + 1, U64])],
     "b / (w + 1) > 3", lambda w, b: b // (w + 1) > 3),
    # Fable pw2 r1 R2: a signed-class field (its base type ZZ is an unconstrained INTEGER) with a non-negative range in
    # unsigned comparisons: converted to the unsigned type (C cast, Ada Asn1UInt)
    ("ZU", [("b", UMAX, "", [0, 3, 4, 5, 15, 16, S63 + 1, U64]), ("q", "ZZ (1..5)", "", [1, 2, 5])],
     "b / q > 3 and b > q", lambda b, q: b // q > 3 and b > q),
]
# type assignments the fields above refer to
EXTRA_TYPES = ["ZZ ::= INTEGER"]

# type -> (field octets of the first field, received values outside its type range)
HOSTILE = {
    "H1": (2 if WS4 else 4, [1001, (2**16 if WS4 else 2**32) - 1]),
    "H2": (4 if WS4 else 8, [2**20, 2**31, 2**32 - 1] if WS4 else [2**40, 2**63, 2**64 - 1]),
    "H3": (1, [21, 255]),
}


def rows():
    for n, fs, _, m in T:
        for vs in itertools.product(*[v for _, _, _, v in fs]):
            yield n, vs, 1 if m(*vs) else 0


if __name__ == "__main__":
    for n, vs, p in rows():
        print("%s %s %d" % (n, " ".join(map(str, vs)), p))

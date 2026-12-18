# Model of the present-when expressions of 040.acn (run by v4Tests/scripts/runWireTests.sh): for every value of d, kk
# (0..15), f, g, prints "d kk f g <x1 .. x17 presence>" (1 = present), each expression written with explicit
# parentheses in Python's own syntax (KK = 3, NEG = -2). The C, Ada and Python wire tests print the presence their
# encoders accept, in the same format.
KK, NEG = 3, -2
EXPRESSIONS = [
    lambda d, kk, f, g: (d < 2) == f,
    lambda d, kk, f, g: not f,
    lambda d, kk, f, g: (not f) == g,
    lambda d, kk, f, g: g == (not f),
    lambda d, kk, f, g: (not f) != g,
    lambda d, kk, f, g: (d < 2) != (kk > 3),
    lambda d, kk, f, g: f == (d >= kk),
    lambda d, kk, f, g: ((not f) and g) or f,
    lambda d, kk, f, g: not (d < kk),
    lambda d, kk, f, g: (f and g) == g,
    lambda d, kk, f, g: (d == kk) == f,
    lambda d, kk, f, g: (kk - KK) > -1,
    lambda d, kk, f, g: d == (KK + NEG),
    lambda d, kk, f, g: (-NEG) == d,
    lambda d, kk, f, g: (NEG * d) < (-KK),
    lambda d, kk, f, g: not (not f),
    lambda d, kk, f, g: kk == KK,
]
for d in range(16):
    for kk in range(16):
        for f in (False, True):
            for g in (False, True):
                bits = "".join("1" if e(d, kk, f, g) else "0" for e in EXPRESSIONS)
                print(d, kk, int(f), int(g), bits)

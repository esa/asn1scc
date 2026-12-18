# Model of the present-when expressions of 040.acn (run by v4Tests/scripts/runWireTests.sh): for every value of d, u
# (0..15), f, g, prints "d u f g <x1 .. x16 presence>" (1 = present), each expression written with explicit
# parentheses in Python's own syntax (KK = 3, NEG = -2). The C, Ada and Python wire tests print the presence their
# encoders accept, in the same format.
KK, NEG = 3, -2
EXPRESSIONS = [
    lambda d, u, f, g: (d < 2) == f,
    lambda d, u, f, g: not f,
    lambda d, u, f, g: (not f) == g,
    lambda d, u, f, g: g == (not f),
    lambda d, u, f, g: (not f) != g,
    lambda d, u, f, g: (d < 2) != (u > 3),
    lambda d, u, f, g: f == (d >= u),
    lambda d, u, f, g: ((not f) and g) or f,
    lambda d, u, f, g: not (d < u),
    lambda d, u, f, g: (f and g) == g,
    lambda d, u, f, g: (d == u) == f,
    lambda d, u, f, g: (u - KK) > -1,
    lambda d, u, f, g: d == (KK + NEG),
    lambda d, u, f, g: (-NEG) == d,
    lambda d, u, f, g: (NEG * d) < (-KK),
    lambda d, u, f, g: not (not f),
]
for d in range(16):
    for u in range(16):
        for f in (False, True):
            for g in (False, True):
                bits = "".join("1" if e(d, u, f, g) else "0" for e in EXPRESSIONS)
                print(d, u, int(f), int(g), bits)

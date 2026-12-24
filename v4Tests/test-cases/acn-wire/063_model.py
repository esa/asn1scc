#!/usr/bin/env python3
"""acn-wire/063 (cycle dp1, q/issues.md Issue 470): rows of the wire test and their expected bytes.

usage: 063_model.py input ws8|ws4                 -> the rows the drivers read on stdin
       063_model.py check ws8|ws4 [gnata] < output -> checks the encode rows and the hostile decode rows of a driver

Input rows: "E <type> <a> <b> <c>" encodes the value (a, b, c) of the type (see fields) from bit 0 and bit 3, then decodes
the bytes, and them with each of the first 24 octets changed in 24 ways; "D <type> <octets in hex> <bit offset>" decodes.
Output rows: "E <type> <a> <b> <c> +<offset> <end bit> <first 24 octets>#<sum of all octets>" or "... FAILED" (Ada -gnata:
"... PRE", a precondition failure), "D <type> <hex> <offset> 0|1 ..."; every other row (the decodes) is only compared with the
output of the legacy C build (runWireTests.sh)."""
import sys


def u(v, n):
    assert 0 <= v < 1 << n
    return format(v, "0%db" % n)


def bcd(v, digits):
    return "".join(u(int(d), 4) for d in "%0*d" % (digits, v)) if 0 <= v < 10 ** digits else None


def asc(v, chars):
    return "".join(u(ord(c), 8) for c in "%0*d" % (chars, v)) if 0 <= v < 10 ** chars else None


def sasc(v, chars):
    return ("%s" % u(ord("-" if v < 0 else "+"), 8)) + asc(abs(v), chars - 1) if abs(v) < 10 ** (chars - 1) else None


def le(v, bits):
    assert -(1 << (bits - 1)) <= v < 1 << (bits - 1)
    b = u(v % (1 << bits), bits)
    return "".join(b[i:i + 8] for i in range(bits - 8, -1, -8))


# one hand-written value of every encoding
HAND = [(bcd(5, 1), "0101"), (bcd(42, 2), "01000010"), (bcd(120, 3), "000100100000"), (bcd(7, 19), "0" * 72 + "0111"),
        (bcd(900000000, 9), "1001" + "0" * 32), (asc(42, 2), "0011010000110010"), (asc(3, 19), "00110000" * 18 + "00110011"),
        (sasc(-42, 3), "001011010011010000110010"), (sasc(7, 3), "001010110011000000110111"), (sasc(-9, 2), "0010110100111001"),
        (le(-300, 16), "1101010011111110"), (le(258, 16), "0000001000000001"),
        (le(-70000, 32), "10010000" "11101110" "11111110" "11111111"), (le(-5, 64), "11111011" + "1" * 56),
        (le(-70000, 64), "10010000" "11101110" "11111110" + "1" * 40)]
for got, want in HAND:
    assert got == want, (got, want)


def octets(n):
    return "".join(u((0xA0 + k * 7) & 255, 8) for k in range(n))


def alt(k, bits_a=4):    # the CHOICEs { INTEGER (0..15), INTEGER (0..255), NULL } and { INTEGER (0..255) x 3 } of 8 bits
    return ["1001", "11000101", ""][k] if bits_a == 4 else "11000101"


MAP3 = [-42, 7, 99]
WIDE = ("OB76", "OB80", "OU19", "OU20", "PS20", "NB68", "NU10")
X, Z = "101", "10101"
ENC = {s + e: f for s in "SA" for e, f in (("B12", lambda v: bcd(v, 3)), ("U2", lambda v: asc(v, 2)), ("S3", lambda v: sasc(v, 3)),
                                           ("L32", lambda v: le(v, 32)))}


def frame(det, body):    # the field, its consumer; None: the encoding cannot hold the field's value
    return None if det is None else X + det + body + Z


def fields(t, a, b, c):
    """The bits of the value (a, b, c) of type t; None: the encoder must fail."""
    if t == "OB8":
        return frame(bcd(a, 2), octets(a))
    if t == "QU2":
        return frame(asc(a, 2), "".join(u(k & 15, 4) for k in range(a)))
    if t == "IL16":
        return frame(le(a, 16), "".join(u(65 + k % 26, 7) for k in range(a)))
    if t == "TS3":
        return frame(sasc(a, 3), "".join("1" if k % 3 else "0" for k in range(a)))
    if t == "CB12":     # an OCTET STRING of a octets with its uPER length of 7 bits, padded to whole octets
        return frame(bcd(a + 1, 3), u(a, 7) + octets(a) + "0")
    if t == "OL16":
        return frame(le(a, 16), octets(a))
    if t == "PS3":
        return frame(sasc(MAP3[a], 3), alt(a))
    if t == "PL32":
        return frame(le([-70000, 7, 300][a], 32), alt(a))
    if t == "PL64":
        return frame(le([-70000, 7, 300][a], 64), alt(a))
    if t in ENC:        # S: two references that disagree on their field; A: b: h (with the field) present, c: the consumer
        enc = ENC[t]    # present; the field without its consumer is 0
        if t[0] == "S":
            return frame(enc(a), octets(a) + octets(b)) if a == b else None
        return X + u(b, 1) + u(c, 1) + (enc(a if c else 0) + "011" if b else "") + (octets(a) if c else "") + Z
    if t in ("FB1", "FS2", "FL16"):     # b = 0: absent, the field holds the value nearest 0 of its range
        g = "1" if b else "0"
        if t == "FB1":
            return X + g + (bcd(a, 1) + octets(a) if b else bcd(5, 1)) + Z
        vals, enc = ([-9, -5, -6], lambda v: sasc(v, 2)) if t == "FS2" else ([-300, -7, -8], lambda v: le(v, 16))
        return X + g + (enc(vals[a]) + alt(a) if b else enc([-5, -7][t == "FL16"])) + Z
    if t == "EL64":     # three elements of a, b and c octets
        return X + "10" + "".join(le(n, 64) + octets(n) for n in (a, b, c)) + Z
    if t == "MB8":
        return frame(bcd(a * 10, 2), octets(a))
    if t == "MS3":
        return frame(sasc(a * -8, 3), octets(a))
    if t == "NL16":
        return frame(le(-5, 16), alt(0, 8))
    if t == "NS3":
        return frame(sasc(-37, 3), alt(0, 8))
    if t == "NL64":
        return frame(le([-5, 30000, -300][a], 64), alt(a, 8))
    if t == "NB36":
        return frame(bcd([42, 7, 900000000][a], 9), alt(a, 8))
    if t in ("OB76", "OB80"):
        return frame(bcd(a, 19 if t == "OB76" else 20), octets(a))
    if t in ("OU19", "OU20"):
        return frame(asc(a, 19 if t == "OU19" else 20), octets(a))
    if t == "PS20":
        return frame(sasc([-9999999999, 7, 1234567890][a], 20), alt(a))
    if t == "NB68":
        return frame(bcd([42, 7, 12345678901234567][a], 17), alt(a, 8))
    if t == "NU10":
        return frame(asc([42, 7, 900000000][a], 10), alt(a, 8))
    raise KeyError(t)


def rows(ws):
    r = []
    for t in ("OB8", "QU2", "IL16", "TS3") + (WIDE[:4] if ws == "ws8" else ()):
        r += [(t, n, 0, 0) for n in (0, 1, 7, 10, 99)]
    r += [("CB12", n, 0, 0) for n in (0, 1, 9, 98)]
    r += [("OL16", n, 0, 0) for n in (0, 7, 258, 32767)]
    for t in ("PS3", "PL32", "PL64", "NL64", "NB36") + (WIDE[4:] if ws == "ws8" else ()):
        r += [(t, k, 0, 0) for k in range(3)]
    for t in ENC:
        r += [(t, a, b, 0) for a, b in ((0, 0), (99, 99), (7, 8), (0, 1))] if t[0] == "S" else \
             [(t, 0, 0, 0), (t, 0, 1, 0), (t, 12, 1, 1), (t, 99, 1, 1)]
    r += [("FB1", 5, 0, 0), ("FB1", 5, 1, 0), ("FB1", 9, 1, 0)]
    for t in ("FS2", "FL16"):
        r += [(t, 0, 0, 0)] + [(t, k, 1, 0) for k in range(3)]
    r += [("EL64", 3, 0, 5), ("EL64", 99, 99, 99)]
    r += [("MB8", n, 0, 0) for n in (0, 1, 9, 10, 99)] + [("MS3", n, 0, 0) for n in (0, 1, 12, 13, 99)]
    r += [("NL16", 0, 0, 0), ("NS3", 0, 0, 0)]
    return r


def hexed(bits):
    bits += "0" * (-len(bits) % 8)
    return "".join("%02X" % int(bits[i:i + 8], 2) for i in range(0, len(bits), 8))


# hostile streams (type, bits): a size field holding a negative number (FF FF = -1, 00 80 = -32768), a number above its size
HOSTILE = [("OL16", X + "1" * 16 + "0" * 64), ("OL16", X + "00000000" "10000000" + "0" * 64), ("IL16", X + "1" * 16 + "0" * 64),
           ("IL16", X + le(100, 16) + "0" * 64), ("TS3", X + sasc(-1, 3) + "0" * 64), ("EL64", X + "00" + "1" * 64 + "0" * 64),
           ("OB8", X + "10100000" + "0" * 64), ("PL64", X + le(-70000 + (1 << 32), 64) + "0" * 8)]


def main():
    ws = sys.argv[2]
    enc = rows(ws)
    hostile = [(t, hexed("1" * off + bits), off) for t, bits in HOSTILE for off in (0, 3)]
    if sys.argv[1] == "input":
        for r in enc:
            print("E %s %d %d %d" % r)
        for r in hostile:
            print("D %s %s %d" % r)
        return
    expected = []
    for t, a, b, c in enc:
        for off in (0, 3):
            bits = fields(t, a, b, c)
            line = "E %s %d %d %d +%d " % (t, a, b, c, off)
            if "gnata" in sys.argv[3:] and t in ("OB80", "OU20"):
                line += "PRE"
            elif bits is None:
                line += "FAILED"
            else:
                h = hexed("1" * off + bits)
                line += "%d %s#%d" % (off + len(bits), h[:48], sum(bytes.fromhex(h)))
            expected.append(line)
    expected += ["D %s %s %d 0" % r for r in hostile]
    got = [" ".join(ln.split()[:5]) if ln[0] == "D" else ln for ln in sys.stdin.read().splitlines() if ln[:2] in ("E ", "D ")]
    if got != expected:
        for g, e in zip(got + ["(none)"] * len(expected), expected):
            if g != e:
                print("expected", e, "\n     got", g)
        sys.exit("063: %d rows of the driver, %d expected" % (len(got), len(expected)))


main()

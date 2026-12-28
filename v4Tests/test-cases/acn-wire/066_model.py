#!/usr/bin/env python3
"""acn-wire/066 and 009: the bytes of the values of 066.asn1 / 009.asn1, written by hand as bit strings (no compiler involved).

usage: 066_model.py c|ada PREFIX GRAMMAR   -> the rows of 066_wire_test.c / .adb for one type prefix
       066_model.py expect GRAMMAR         -> what the drivers must print
GRAMMAR: 066 or 009_<name> (009.asn1 with 009_<name>.acn)
"""
import sys


def u(value, width):
    return format(value, "0%db" % width) if width else ""


def pad(bits):
    return bits + "0" * (-len(bits) % 8)


def octets(contents, more=0):
    """a size field with the number of octets, the contents padded to octets (more: a region longer than its contents)"""
    contents = pad(contents) + "0" * (8 * more)
    return u(len(contents) // 8, 8) + contents


def bits(contents):
    return u(len(contents), 8) + contents


def listOf(values, width, countWidth):
    return u(len(values), countWidth) + "".join(u(v, width) for v in values)


def text(s, width=8):
    return "".join(u(ord(c), width) for c in s)


def tt(a, b=None):
    return ("0" if b is None else "1") + u(a, 8) + ("" if b is None else u(b, 16))


def embedded(contents, countWidth, smallest):
    """a string without a size field: its number of octets, then the padded contents"""
    return u(len(pad(contents)) // 8 - smallest, countWidth) + pad(contents)



def te(a, b=None):
    """Te with the bits of a as the site writes them"""
    return ("0" if b is None else "1") + a + ("" if b is None else u(b, 8))


Z = u(165, 8)
LITTLE = lambda v: u(v % 256, 8) + u(v // 256, 8)
MAX5 = [65535, 0, 65535, 1, 65535]
IN1 = u(1, 3) + embedded(tt(1), 2, 2) + u(5, 3)
IN2 = u(1, 3) + embedded(tt(1, 2), 2, 2) + u(5, 3)

# type, value, bits
VALUES = {
    "066": [
        ("LstOct", "vLstOct0", octets(listOf([], 16, 3)) + Z),
        ("LstOct", "vLstOct3", octets(listOf([1, 2, 3], 16, 3)) + Z),
        ("LstOct", "vLstOct5", octets(listOf(MAX5, 16, 3)) + Z),
        ("LstMin", "vLstMin1", octets(u(0, 3) + u(1, 16)) + Z),
        ("LstBit", "vLstBit0", bits(listOf([], 16, 3)) + Z),
        ("LstBit", "vLstBit1", bits(listOf([513], 16, 3)) + Z),
        ("LstBit", "vLstBit5", bits(listOf(MAX5, 16, 3)) + Z),
        ("LstAlias", "vLstAlias2", octets(listOf([1, 2], 16, 3)) + Z),
        ("FixOct", "vFixOct", octets(u(1, 16) + u(2, 16)) + Z),
        ("FixConst", "vFixConst", u(1, 16) + u(2, 16) + Z),
        ("FixCBit", "vFixCBit", u(1, 16) + u(2, 16) + Z),
        ("LstVar", "vLstVar0", octets(u(0, 3)) + Z),
        ("LstVar", "vLstVar2", octets(u(2, 3) + "0" + u(1, 3) + "1" + u(2, 3) + u(3, 4)) + Z),
        ("LstDed", "vLstDed2", octets(u(1, 16) + u(2, 16)) + Z),
        ("LstPar", "vLstPar2", u(2, 8) + octets(u(1, 16) + u(2, 16)) + Z),
        ("IntConst", "vIntConst", u(7, 16) + Z),
        ("IntField", "vIntField", octets(u(7, 10)) + Z),
        ("BoxBox", "vBoxBox1", octets(embedded(tt(1), 2, 2)) + Z),
        ("BoxBox", "vBoxBox2", octets(embedded(tt(1, 2), 2, 2)) + Z),
        ("BoxIn", "vBoxIn1", octets(IN1) + Z),
        ("BoxIn", "vBoxIn2", octets(IN2) + Z),
        ("BoxInB", "vBoxInB1", octets(u(9, 6) + u(0, 5) + tt(1)) + Z),
        ("BoxInB", "vBoxInB2", octets(u(9, 6) + u(16, 5) + tt(1, 2)) + Z),
        ("StrBit", "vStrBit0", bits(u(0, 3)) + Z),
        ("StrBit", "vStrBit2", bits(u(2, 3) + text("AB")) + Z),
        ("StrUper", "vStrUper2", octets(u(2, 4) + text("AB", 7)) + Z),
        ("StrUper", "vStrUper9", octets(u(9, 4) + text("ABCDEFGHI", 7)) + Z),
        ("StrNull", "vStrNull2", octets(text("AB") + u(0, 8)) + Z),
        ("Lst7", "vLst73", octets(listOf([1, 2, 3], 7, 4)) + Z),
        ("LstAlign", "vLstAlign2", u(1, 3) + octets(pad(u(2, 3)) + u(1, 8) + u(2, 8)) + Z),
        # the bytes of asn1scc 4.9.264.0 without 'size deduced' (and with CONTAINING for BitPlain)
        ("StrDed", "vStrDed0", octets("") + Z),
        ("StrDed", "vStrDed2", octets(text("AB")) + Z),
        ("Lst8Ded", "vLst8Ded3", octets(u(1, 8) + u(2, 8) + u(255, 8)) + Z),
        ("OctDed", "vOctDed2", octets(u(1, 8) + u(2, 8)) + Z),
        ("BitPlain", "vBitPlain", bits("101") + Z),
        ("StrSeq", "vStrSeq2", octets(u(2, 3) + text("AB")) + Z),
        ("BitSeq", "vBitSeq3", bits(u(3 - 1, 5) + "101") + Z),
        ("EndPlain", "vEndPlain", LITTLE(7) + Z),
        ("EndConst", "vEndConst", LITTLE(7) + Z),
        ("EndCBit", "vEndCBit", LITTLE(7) + Z),
        ("EndField", "vEndField", octets(LITTLE(7)) + Z),
    ],
}
for t, number, minOctets, minBits in [("ChEnd", LITTLE, 3, 17), ("ChBig", lambda v: u(v, 40), 6, 41), ("ChSmall", lambda v: u(v, 10), 2, 11)]:
    X = [te(number(7)), te(number(1000), 2)]        # {a 7} and {a 1000, b 2}
    PLAIN = [embedded(c, 1, minOctets) for c in X], [u(len(c) - minBits, 4) + c for c in X]
    VALUES["066"] += [(t, "v%s1" % t, PLAIN[0][0] + PLAIN[1][1] + Z), (t, "v%s2" % t, PLAIN[0][1] + PLAIN[1][0] + Z)]
    for i in 0, 1:
        VALUES["066"] += [(t + "O", "v%sO%d" % (t, i + 1), octets(X[i]) + Z), (t + "B", "v%sB%d" % (t, i + 1), bits(X[i]) + Z)]

# through BxO / BxB: b before a; the OCTET / BIT STRING of the type assignment has a length of its own
R = ["0" + u(7, 16), "1" + u(2, 8) + u(1000, 16)]
INNER = {"O": [embedded(c, 1, 3) for c in R], "B": [u(len(c) - 17, 4) + c for c in R]}
for outer, inner in "OO", "OB", "BO":
    for i in 0, 1:
        c = INNER[inner][i]
        plain = embedded(c, 1, len(pad(INNER[inner][0])) // 8) if outer == "O" else u(len(c) - len(INNER[inner][0]), 4) + c
        VALUES["066"] += [("Thr" + outer + inner, "vThr%s%s%d" % (outer, inner, i + 1), plain + Z),
                          ("Thr" + outer + inner + "F", "vThr%s%sF%d" % (outer, inner, i + 1), (octets if outer == "O" else bits)(c) + Z)]
VALUES["066"] += [("StrFix", "vStrFix", octets(text("ABCD")) + Z),
                  ("OutField", "vOutField3", u(4, 8) + u(3, 8) + pad(u(3, 3) + u(1, 8) + u(2, 8) + u(3, 8)) + Z)]


def t9(width):
    """{a 3, b TRUE} and {a 255} of T, a in width bits: 1 bit for b, a, b"""
    return ["1" + u(3, width) + "1", "0" + u(255, width)]


SIZE8 = [("Emb", "vEmb", pad(t9(8)[0]) + "1"), ("Emb", "vEmb0", pad(t9(8)[1]) + "1"), ("Fix", "vFix", u(3, 8) + u(4, 8) + "1"),
         ("Bits", "vBits", "1" + t9(8)[0] + "1"), ("Bits", "vBits0", "0" + t9(8)[1] + "1")]
VALUES.update({
    "009_emb": [("Emb", "vEmb", pad(t9(32)[0]) + "1"), ("Emb", "vEmb0", pad(t9(32)[1]) + "1")],     # 33 .. 34 bits: always 5 octets
    "009_fix": [("Fix", "vFix", u(3, 32) + u(4, 8) + "1")],
    "009_bits": [("Bits", "vBits", "1" + t9(32)[0] + "1"), ("Bits", "vBits0", "0" + t9(32)[1] + "1")],
    "009_bits12": [("Bits", "vBits", "1" + t9(12)[0] + "1"), ("Bits", "vBits0", "0" + t9(12)[1] + "1")],
    "009_emb6": [("Emb6", "vEmb6", embedded("1" + u(3, 9) + u(4, 7) + u(5, 10), 1, 3) + "1"),
                 ("Emb6", "vEmb60", embedded("0" + u(3, 9) + u(4, 7), 1, 3) + "1")],
    "009_narrow": [("Bits13", "vBits13", "1" + t9(8)[0] + "1"), ("Bits13", "vBits130", "0" + t9(8)[1] + "1")],
    "009_ext": [("Bits", "vBits", bits(t9(32)[0]) + "1"), ("Bits", "vBits0", bits(t9(32)[1]) + "1")],
    "009_ext_same": [("Bits", "vBits", bits(t9(8)[0]) + "1"), ("Bits", "vBits0", bits(t9(8)[1]) + "1")],
    "009_same": SIZE8,
})
# type, bits of a received message, bits that the encoder writes for the decoded value (None: refused)
L3 = listOf([1, 2, 3], 16, 3)
RECEIVED = {
    "066": [
        # a region longer than its contents is accepted, as for every other contents; a shorter one is refused
        ("LstOct", octets(L3, 1) + Z, octets(L3) + Z),
        ("LstOct", u(6, 8) + pad(L3) + Z, None),
        ("LstOct", u(0, 8) + Z, None),
        ("LstBit", u(50, 8) + L3 + Z, None),
        # the bytes of asn1scc 4.9.262.0 for 3 elements: 6 octets, no count
        ("LstOct", u(6, 8) + u(1, 16) + u(2, 16) + u(3, 16) + Z, octets(listOf([], 16, 3)) + Z),
        ("IntField", octets(u(1001, 10)) + Z, None),
    ],
}


def octetString(b):
    b = pad(b)
    return "".join("%02X" % int(b[i:i + 8], 2) for i in range(0, len(b), 8))


def main():
    grammar = sys.argv[-1]
    types = list(dict.fromkeys(t for t, _, _ in VALUES[grammar]))
    if sys.argv[1] == "expect":
        for t, value, b in VALUES[grammar]:
            print(t, value, octetString(b), "ok")
        for t, b, again in RECEIVED.get(grammar, []):
            print(t, octetString(b), "fail" if again is None else octetString(again))
        return
    prefix = sys.argv[2]
    if sys.argv[1] == "c":
        for t, value, _ in VALUES[grammar]:
            print('VALUE(%s, "%s", %s)' % (prefix + t, t, value))
        for t, b, _ in RECEIVED.get(grammar, []):
            print('RECEIVED(%s, "%s", "%s")' % (prefix + t, t, octetString(b)))
        return
    for t in types:
        n = prefix + t
        print("   package Test_%s is new Test (%s, \"%s\", %s_REQUIRED_BYTES_FOR_ACN_ENCODING, %s_ACN_Encode, %s_ACN_Decode, %s_Equal);"
              % (t, n, t, n, n, n, n))
    print("begin")
    for t, value, _ in VALUES[grammar]:
        print('   Test_%s.Value ("%s", %s);' % (t, value, value))
    for t, b, _ in RECEIVED.get(grammar, []):
        print('   Test_%s.Received ("%s");' % (t, octetString(b)))
    print("end Wire_Test;")


main()

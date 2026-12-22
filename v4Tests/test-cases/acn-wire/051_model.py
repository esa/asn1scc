#!/usr/bin/env python3
"""acn-wire/051 (cycle ad1, q/issues.md Issues 460, 311, 472): rows of the wire test and the expected output.

usage: 051_model.py input [msp430]          -> the rows the drivers read on stdin
       051_model.py expect [ada] [msp430]   -> the lines the drivers must print (C legacy / --acn-v2, word size 8 / 4;
                                               ada: every Ada leg)
Ada legs also with -t allboards (built for x86: the null-terminated BCD bound of the 20-digit boards, ad1 code review
R1). msp430: without the TN row of the 10-digit value 4294967295 (the msp430 Ada runtime reads and writes at most 9
null-terminated BCD digits, Max_Int_Digits - 1; q/issues.md Issue 483).
Input rows: "E <type> <case>" (encode the value number <case> of 051_wire_test.c / .adb), "D <type> <label> <hex>"
(decode). Output rows: "E <type> <case> <hex>" / "E <type> <case> FAILED", "D <type> <label> 1 <bit position>
<value>" / "D <type> <label> 0 <code> <bit position>". Every encode row is decoded again (label c<case>).
The bits: two's complement big-endian of the ENUMERATED item numbers (-2 = FE, -300 = FED4, 5-bit -3 = 11101), a
uPER-encoded signed INTEGER as its offset from the minimum, BCD / ASCII digits."""
import sys


def tc(v, n):
    return format(v & ((1 << n) - 1), "0%db" % n)


def u(v, n):
    return format(v, "0%db" % n)


def bcd(digits):
    return "".join(u(int(d), 4) for d in digits)


def asc(text):
    return "".join(u(ord(ch), 8) for ch in text)


BIG = -2147483647
C4 = [("m2", -2), ("m1", -1), ("zr", 0), ("p1", 1)]

# type -> list of (case, bits or None for an encoder rejection, decoded value)
ROWS = {
    "D8": [(c, tc(C4[c - 1][1], 8) + u(c + 2, 8), "%s:%d" % (C4[c - 1][0], c + 2)) for c in range(1, 5)],
    "P8": [(c, tc(C4[c - 1][1], 8) + u(c + 2, 8), "%s:%d" % (C4[c - 1][0], c + 2)) for c in range(1, 5)],
    "S8": [(1, tc(-2, 8) + u(1, 8) + u(2, 8), "m2:1,m2:2"), (2, tc(-1, 8) + u(1, 8) + u(2, 8), "m1:1,m1:2"),
           (3, None, None)],
    # F8: the presence bit, k, the CHOICE, z; absent: the fallback writes the first item (-2)
    "F8": [(1, "0" + tc(-2, 8) + u(7, 8), "-,7"), (2, "1" + tc(1, 8) + u(9, 8) + u(7, 8), "p1:9,7"),
           (3, "1" + tc(-2, 8) + u(9, 8) + u(7, 8), "m2:9,7")],
    "P16": [(1, tc(-300, 16) + u(3, 8), "n300:3"), (2, tc(5, 16) + u(4, 8), "f5:4")],
    "D5": [(1, tc(-3, 5) + u(3, 8) + u(5, 3), "e1:3,5"), (2, tc(2, 5) + u(4, 8) + u(1, 3), "e2:4,1")],
    "P5": [(1, tc(-3, 5) + u(3, 8) + u(5, 3), "e1:3,5"), (2, tc(2, 5) + u(4, 8) + u(1, 3), "e2:4,1")],
    "SO": [(1, tc(-4, 8) + u(1, 8) + u(2, 8), "eo:1,eo:2")],
    "SP": [(1, tc(-3, 8) + u(5, 8), "pa:5"), (2, tc(4, 8) + u(6, 8), "pb:6")],
    "S10": [(1, tc(-3, 8) + u(5, 8), "pa:5"), (2, tc(4, 8) + u(6, 8), "pb:6")],
    # SM: the mapped field (dec1: wire = v - 1)
    "SM": [(1, tc(-3 - 1, 8) + u(5, 8), "pa:5"), (2, tc(4 - 1, 8) + u(6, 8), "pb:6")],
    "SB": [(1, tc(BIG, 32) + u(7, 8), "ba:7"), (2, tc(0, 32) + u(8, 8), "bb:8")],
    # S12: b, v NegI, ch present when b; absent: v takes its default -1 (rule R2), as legacy
    "S12": [(1, "0" + tc(-1, 8), "-"), (2, "1" + tc(-3, 8) + u(5, 8), "qa:5"), (3, "1" + tc(-1, 8) + u(6, 8), "qb:6")],
    # S13: MixI (-10..10) uPER, 5 bits from -10
    "S13": [(1, u(-3 + 10, 5) + u(5, 8), "ra:5"), (2, u(4 + 10, 5) + u(6, 8), "rb:6")],
    # NC: n Lneg (-5..2) uPER, 3 bits from -5: one octet; Box; z (0..3) 2 bits
    "NC": [(1, u(1 + 5, 3) + u(0x41, 8) + u(2, 2), "65,2")],
    "NB": [(1, bcd("02") + u(0x41, 8) + u(0x42, 8), "2:4142"), (2, bcd("20") + u(0x5A, 8) * 20, "20:" + "5A" * 20)],
    "T9": [(1, asc("7") + u(1, 8), "7,1"), (2, asc("0") + u(2, 8), "0,2"), (3, asc("9") + u(3, 8), "9,3")],
    "TN": [(1, bcd("4294967295") + "1111" + u(1, 8), "4294967295,1"), (2, bcd("12") + "1111" + u(3, 8), "12,3")],
    # TM: mapped (plus3: the wire value is a - 3)
    "TM": [(1, bcd("12") + "1111" + u(5, 8), "15,5"), (2, bcd("997") + "1111" + u(6, 8), "1000,6")],
}

# decode rows of hand-written bytes: (type, label, hex, expected tail after "D <type> <label> ")
REJECTS = [
    ("D8", "k02", "0203", "0 ERR_ACN_DECODE_D8_K 8"),
    ("P8", "k02", "0203", "0 ERR_ACN_DECODE_P8_K 8"),
    ("P8", "kFD", "FD03", "0 ERR_ACN_DECODE_P8_K 8"),
    ("S8", "k80", "800102", "0 ERR_ACN_DECODE_S8_K 8"),
    ("P16", "k0001", "000103", "0 ERR_ACN_DECODE_P16_K 16"),
    ("D5", "k0", "0000", "0 ERR_ACN_DECODE_D5_K 5"),
    ("P5", "k1F", "F800", "0 ERR_ACN_DECODE_P5_K 5"),
    ("SO", "dFD", "FD0102", "0 ERR_ACN_DECODE_SO_D 8"),
    # a field value no alternative is present for (the CHOICE's code is named per mode)
    ("SP", "v05", "0505", "0 OTHER 8"),
    ("S10", "v05", "0505", "0 OTHER 8"),
    ("SB", "v01", "0000000108", "0 OTHER 32"),
    ("S13", "v0", "0028", "0 OTHER 5"),
    # S12 with ch absent: a value of NegI decodes
    ("S12", "vm5", "7D80", "1 9 -"),
    # the same with v = 0, outside NegI: a documented difference (Issue 484, Docs/ACN_V4.txt), a pair (C, Ada)
    ("S12", "v0", "0000", ("1 9 -", "0 ERR_ACN_DECODE_S12_V 9")),
    # digit reads that fail: a BCD nibble above 9, a non-digit ASCII octet (the position where the read stopped)
    ("NB", "n4A", "4A4142", "0 ERR_ACN_DECODE_NB_N 8"),
    ("T9", "a3A", "3A01", "0 ERR_ACN_DECODE_U9 8"),
    ("T9", "a2F", "2F01", "0 ERR_ACN_DECODE_U9 8"),
    ("TN", "a1A", "1AF010", "0 ERR_ACN_DECODE_TN_A 8"),
    ("TM", "a1A", "1AF050", "0 ERR_ACN_DECODE_TM_A 8"),
]


def hexof(bits):
    bits = bits + "0" * (-len(bits) % 8)
    return "".join("%02X" % int(bits[i:i + 8], 2) for i in range(0, len(bits), 8))


def main():
    mode = sys.argv[1]
    msp430 = "msp430" in sys.argv[2:]
    ada = "ada" in sys.argv[2:]
    for t, rows in ROWS.items():
        for (c, bits, val) in rows:
            if msp430 and t == "TN" and c == 1:
                continue
            if mode == "input":
                print("E %s %d" % (t, c))
            elif bits is None:
                print("E %s %d FAILED" % (t, c))
            else:
                print("E %s %d %s" % (t, c, hexof(bits)))
            if bits is not None:
                if mode == "input":
                    print("D %s c%d %s" % (t, c, hexof(bits)))
                else:
                    print("D %s c%d 1 %d %s" % (t, c, len(bits), val))
    for (t, label, h, tail) in REJECTS:
        if isinstance(tail, tuple):
            tail = tail[1 if ada else 0]
        print(("D %s %s %s" % (t, label, h)) if mode == "input" else ("D %s %s %s" % (t, label, tail)))


main()

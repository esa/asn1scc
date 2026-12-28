#!/usr/bin/env python3
"""acn-wire/067 (GitHub #444): rows of the wire test and the expected output.

usage: 067_model.py input ws8|ws4   -> "<type> <octets>", the rows the drivers read on stdin
       067_model.py expect ws8|ws4  -> "<row> ok <value> <octets written by the encoder for the value>" or "<row> fail"
"""
import random
import sys

WS = 8 if sys.argv[2] == "ws8" else 4
N = 20 if WS == 8 else 10                       # digits of the largest integer
NS = 19 if WS == 8 else 10                      # of the largest signed integer
UMAX = 2 ** (8 * WS) - 1
SMAX = 2 ** (8 * WS - 1) - 1
# type: encoding, characters without the sign (None: null-terminated), smallest and largest value of the type
TYPES = {"BcdAll": ("bcd", N, 0, UMAX), "BcdLow": ("bcd", N, 0, 100), "BcdEnd": ("bcd", None, 0, UMAX),
         "BcdEndLo": ("bcd", None, 0, 100), "AscAll": ("asc", N, 0, UMAX), "AscMore": ("asc", N + 1, 0, UMAX),
         "AscLow": ("asc", N, 0, 100), "AscSgn": ("sgn", NS, -SMAX - 1, SMAX), "AscSgnLo": ("sgn", NS, -100, 100),
         "AscEnd": ("asc", None, 0, UMAX), "AscSgnEn": ("sgn", None, -SMAX - 1, SMAX),
         "DetBcd": ("bcd", N, 0, 9), "DetAsc": ("sgn", NS, 0, 9)}


def wire(t, text):
    """the octets of a field with these characters (digits, a sign first for sgn)"""
    enc, width, _, _ = TYPES[t]
    if enc == "bcd":
        h = text + ("" if width else "F")
        return h + "0" * (len(h) % 2)
    return "".join("%02X" % ord(c) for c in text) + ("" if width else "00")


def text_of(t, v):
    enc, width, _, _ = TYPES[t]
    digits = str(abs(v)).rjust(width or 0, "0")
    return ("-" if v < 0 else "+") + digits if enc == "sgn" else digits


def rows():
    rnd = random.Random(444)
    for t, (enc, width, lo, hi) in TYPES.items():
        limit = 10 ** (width or N)
        values = [0, 1, 9, 10, 99, 100, 101, SMAX - 1, SMAX, SMAX + 1, SMAX + 2, UMAX - 1, UMAX, limit - 1, limit // 10,
                  limit // 10 - 1]
        values += [k * (UMAX + 1) + r for k in (1, 2, 5, 10, 50) for r in (0, 1, 4, 5, 99, 100, 101)]
        values += [rnd.randrange(limit) for _ in range(20)] + [rnd.randrange(UMAX) for _ in range(20)]
        for v in values:
            for s in ((v, -v) if enc == "sgn" and v else (v,)):
                if abs(s) < limit:
                    octets = [rnd.randrange(256) for _ in range(s)] if t[:3] == "Det" and s <= hi else []
                    tail = "".join("%02X" % x for x in octets)
                    ok = lo <= s <= hi
                    shown = str(s) + (":" + tail if t[:3] == "Det" else "")
                    yield t, wire(t, text_of(t, s)) + tail, (shown, wire(t, text_of(t, s)) + tail) if ok else None
        # a character that is no digit, at the first and the last place
        for bad in "AE" if enc == "bcd" else ":/":
            digits = "0" * ((width or N) - 1)
            for text in (bad + digits, digits + bad):
                yield t, wire(t, ("+" if enc == "sgn" else "") + text), None
        if t == "BcdEnd":                           # all digits, and no terminator after them
            yield t, "0" * N + "10", None
        if enc == "sgn":
            yield t, wire(t, "0" + "0" * (width or N)), None
            yield t, wire(t, "-" + "0" * (width or 1)), ("0:" if t[:3] == "Det" else "0", wire(t, text_of(t, 0)))


for t, octets, result in rows():
    line = "%s %s" % (t, octets)
    if sys.argv[1] == "expect":
        line += " fail" if result is None else " ok %s %s" % result
    print(line)

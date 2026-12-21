#!/usr/bin/env python3
"""acn-wire/049 (cycle pw5, q/issues.md Issues 436 / 103): rows of the mapped-INTEGER wire test, expected output.

usage: 049_model.py input WS                  -> the rows the drivers read on stdin
       049_model.py expect WS INPLACE [GNATA] -> the lines the drivers must print
WS 8 (049.asn1) or 4 (049b.asn1). INPLACE 1 = C without -slim (the field has the RTL type and is decoded and mapped in
place: a mapped value outside the field's type is rejected at the end by the type's validator, a size field by its
consumer); 0 = C with -slim and Ada (read into a temporary of the RTL type, mapped, rejected at the field with
ERR_ACN_DECODE_<T>_<F>, position after the field). The codes of a consumer (a size field's user, a CONTAINING region)
depend on the mode (--acn-v2 names them differently): the drivers print them as OTHER. GNATA 1 drops the TC / TD
decode rows (Ada -gnata: the mapped ASCII / BCD reads fail the RTL precondition for every value, q/issues.md
Issue 472).
Input rows: "D <type> <wire value> <hex bytes>" (decode), "E <type> <field value>" (encode). Output rows:
"D <type> <wire> 1 - <bit position> <value>" / "D <type> <wire> 0 <code> <bit position> -", "E <type> <value> <hex>"."""
import sys


def bcd(w):
    return ((w // 10) << 4) | (w % 10)


def be(w, n):
    return [(w >> (8 * (n - 1 - i))) & 0xFF for i in range(n)]


def types(ws):
    mod = 2 ** (8 * ws)
    wmax = 4294967296 if ws == 8 else 4294967295
    wbytes = 8 if ws == 8 else 4
    tw_dom = ([0, 1, wmax - 100, wmax - 99, 4294967296, mod - 101, mod - 100, mod - 91, mod - 90, mod - 1] if ws == 8
              else [0, 1, mod - 101, mod - 100, mod - 91, mod - 90, mod - 1])
    tw_dom = sorted(set(w for w in tw_dom if w < mod))
    # type, field, field range (None = unconstrained), wire values, wire bytes, decode mapping, bits of the field,
    # validator code of the type (C in place)
    return [
        ("TA", "a", (0, 400), list(range(0, 256)), lambda w: [w], lambda w: w + 200, 8, "ERR_K400"),
        ("TS", "s", (-100, 100), list(range(-128, 128)), lambda w: [w & 0xFF], lambda w: -w, 8, "ERR_S100"),
        ("TB", "b", (0, 100), list(range(0, 1101)) + [2550, 2559, 2560, 2569, 2570, 2999, 3000, 3449, 3450, 65535],
         lambda w: be(w, 2), lambda w: w // 10, 16, "ERR_K100"),
        ("TC", "c", (0, 400), list(range(0, 1000)), lambda w: [ord(c) for c in "%03d" % w], lambda w: w + 200, 24,
         "ERR_K400"),
        ("TD", "e", (0, 10), list(range(0, 100)), lambda w: [bcd(w)], lambda w: w - 5 if w >= 5 else 1000, 8,
         "ERR_K10"),
        ("TZ", "z", None, [-32768, -32767, -101, -100, -1, 0, 1, 100, 101, 32767], lambda w: be(w & 0xFFFF, 2),
         lambda w: -w, 16, None),
        # minus10 wraps (modulo the RTL type) below 10; P300 has a lower bound above 0
        ("TP", "p", (5, 300), list(range(0, 401)) + [65535], lambda w: be(w, 2), lambda w: (w - 10) % mod, 16,
         "ERR_P300"),
        ("TW", "w", (10, wmax), tw_dom, lambda w: be(w, wbytes), lambda w: (w + 100) % mod, 8 * wbytes, "ERR_WB"),
        # a type assignment with its own mapped encoding (decoded as a whole), a signed field narrower than its wire
        ("KM", None, (0, 400), [0, 1, 199, 200, 201, 255], lambda w: [w], lambda w: w + 200, 8, "ERR_KM"),
        ("TS2", "s", (-100, 100), [-32768, -32767, -101, -100, -1, 0, 1, 100, 101, 32767], lambda w: be(w & 0xFFFF, 2),
         lambda w: -w, 16, "ERR_S100"),
    ]


# the wire read of the temporary fails (a non-digit ASCII octet, a minus sign on an unsigned field, BCD nibbles above
# 9): the same line in every configuration (code of the field, position where the read stopped)
READ_FAILURES = [("TC", "bad", "3A3030", 8), ("TC", "bad2", "303041", 24), ("TC", "neg", "2D3031", 8),
                 ("TD", "bad", "A0", 4), ("TD", "bad2", "0F", 8)]
READ_FAILURE_CODE = {"TC": "ERR_ACN_DECODE_TC_C", "TD": "ERR_ACN_DECODE_TD_E"}


def sub5(w):
    return w - 5 if w >= 5 else 1000


SIZE_DOMAIN = list(range(0, 21))


def inputs(ws):
    out = []
    for (t, f, rng, dom, wb, mp, bits, vcode) in types(ws):
        for w in dom:
            out.append("D %s %d %s" % (t, w, "".join("%02X" % x for x in wb(w))))
    for (t, label, h, _) in READ_FAILURES:
        out.append("D %s %s %s" % (t, label, h))
    for w in SIZE_DOMAIN:
        out.append("D TN %d %02X%s" % (w, w, "AB" * 10))
    for w in SIZE_DOMAIN:
        out.append("D TG %d %02X7B" % (w, w))
    for w in SIZE_DOMAIN:
        out.append("D TI %d %02X%s" % (w, w, "AB" * 10))
    for t, vals in enc_values(ws):
        for v in vals:
            out.append("E %s %d" % (t, v))
    return out


def enc_values(ws):
    wmax = 4294967296 if ws == 8 else 4294967295
    return [("TA", range(200, 401)), ("TS", range(-100, 101)), ("TB", range(0, 101)), ("TC", range(200, 401)),
            ("TD", range(0, 11)), ("TZ", [-32767, -100, -1, 0, 1, 100, 32767, 32768]), ("TN", range(0, 11)),
            ("TP", range(5, 301)), ("TW", [100, 1000, wmax]), ("TG", [0, 1, 123, 255]), ("TI", range(0, 11)),
            ("KM", [200, 300, 400]), ("TS2", [-100, 0, 100])]


def expect(ws, inplace, gnata):
    out = []
    wbytes = 8 if ws == 8 else 4
    for (t, f, rng, dom, wb, mp, bits, vcode) in types(ws):
        if gnata and t in ("TC", "TD"):
            continue
        for w in dom:
            m = mp(w)
            if rng is None or rng[0] <= m <= rng[1]:
                out.append("D %s %d 1 - %d %d" % (t, w, bits, m))
            else:
                fcode = "ERR_ACN_DECODE_%s" % t if f is None else "ERR_ACN_DECODE_%s_%s" % (t, f.upper())
                code = vcode if inplace else fcode
                out.append("D %s %d 0 %s %d -" % (t, w, code, bits))
    for (t, label, _, pos) in READ_FAILURES:
        if not (gnata and t in ("TC", "TD")):
            out.append("D %s %s 0 %s %d -" % (t, label, READ_FAILURE_CODE[t], pos))
    # TN: n K10 sizes d; without -slim C the consumer d rejects a size above 10 (another code)
    for w in SIZE_DOMAIN:
        m = sub5(w)
        if m <= 10:
            out.append("D TN %d 1 - %d %d" % (w, 8 + 8 * m, m))
        else:
            out.append("D TN %d 0 %s 8 -" % (w, "OTHER" if inplace else "ERR_ACN_DECODE_TN_N"))
    # TG: len K10 sizes the CONTAINING region of c (Inner: one octet, here 0x7B = 123); a size outside K10 is rejected at
    # len (C -slim, Ada) or as a region larger than Inner (C without -slim); a region of 2..10 octets is larger than Inner;
    # an empty region has no room for v
    for w in SIZE_DOMAIN:
        m = sub5(w)
        if m > 10 and not inplace:
            out.append("D TG %d 0 ERR_ACN_DECODE_TG_LEN 8 -" % w)
        elif m == 1:
            out.append("D TG %d 1 - 16 123" % w)
        else:
            out.append("D TG %d 0 OTHER 8 -" % w)
    # TI: a plain INTEGER field (no range of its own): the consumer d rejects a size above 10 in every configuration
    for w in SIZE_DOMAIN:
        m = sub5(w)
        if m <= 10:
            out.append("D TI %d 1 - %d %d" % (w, 8 + 8 * m, m))
        else:
            out.append("D TI %d 0 OTHER 8 -" % w)
    for t, vals in enc_values(ws):
        for v in vals:
            if t in ("TA", "TC"):
                h = "%02X" % (v - 200) if t == "TA" else "".join("%02X" % ord(c) for c in "%03d" % (v - 200))
            elif t == "TS":
                h = "%02X" % ((-v) & 0xFF)
            elif t == "KM":
                h = "%02X" % (v - 200)
            elif t == "TS2":
                h = "%04X" % ((-v) & 0xFFFF)
            elif t == "TB":
                h = "%04X" % (v * 10)
            elif t == "TD":
                h = "%02X" % bcd(v + 5)
            elif t == "TZ":
                h = "%04X" % ((-v) & 0xFFFF)
            elif t in ("TN", "TI"):
                h = "%02X%s" % (v + 5, "5A" * v)
            elif t == "TP":
                h = "%04X" % (v + 10)
            elif t == "TW":
                h = "".join("%02X" % x for x in be(v - 100, wbytes))
            else:  # TG: len = 1 octet (Inner), wire 1 + 5
                h = "06%02X" % v
            out.append("E %s %d %s" % (t, v, h))
    return out


if __name__ == "__main__":
    if sys.argv[1] == "input":
        print("\n".join(inputs(int(sys.argv[2]))))
    else:
        print("\n".join(expect(int(sys.argv[2]), sys.argv[3] == "1", len(sys.argv) > 4 and sys.argv[4] == "1")))

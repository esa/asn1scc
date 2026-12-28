#!/usr/bin/env python3
"""acn-wire/050 (cycle pw6, q/issues.md Issue 475): rows and expected output of 050_wire_test.c / .adb.

  050_model.py input  WS MODE   the rows ("E <type> <offset> <a> <b>")
  050_model.py expect WS MODE   the lines the driver prints

WS = 8 (050.asn1) or 4 (050b.asn1: the 64-bit types are 32 bits wide), MODE = legacy or v2 (--acn-v2: also the shapes of
050v2.asn1; a patched field is checked when it is patched, after the parts encoded before). The mapping functions add
the offset (enc_mappers.c): the encoder must write the mapped value only when the field's encoding can hold it, else
fail with the field's ACN encode error code without writing the field."""
import sys

WS = int(sys.argv[2])
MODE = sys.argv[3]
V2 = MODE == 'v2'
NB = WS * 8
UMOD = 1 << NB


def umap(a, off):
    return (a + off) % UMOD


def smap(a, off):
    w = (a + off) % UMOD
    return w - UMOD if w >= UMOD // 2 else w


class Bits:
    def __init__(self):
        self.b = []

    def put(self, v, n):
        for i in range(n - 1, -1, -1):
            self.b.append((v >> i) & 1)

    def octets(self, bs):
        for x in bs:
            self.put(x, 8)

    def hex(self):
        bits = self.b + [0] * (-len(self.b) % 8)
        return ''.join('%02X' % int(''.join(map(str, bits[i:i + 8])), 2) for i in range(0, len(bits), 8))


# (lo, hi) of the values a class writes; None: no check (the RTL type, or no fixed limit)
def urange(n):
    return (0, (1 << n) - 1) if n < NB else None


def srange(n):
    return (-(1 << (n - 1)), (1 << (n - 1)) - 1) if n < NB else None


def le(v, n):
    return [(v >> (8 * i)) & 0xFF for i in range(n // 8)]


W64 = 64 if WS == 8 else 32
# x field classes: type -> (signed, range, writer(bits, w))
CLASSES = {
    'TU8': (False, urange(8), lambda b, w: b.put(w, 8)),
    'TU16B': (False, urange(16), lambda b, w: b.put(w, 16)),
    'TU16L': (False, urange(16), lambda b, w: b.octets(le(w, 16))),
    'TU32B': (False, urange(32), lambda b, w: b.put(w, 32)),
    'TU32L': (False, urange(32), lambda b, w: b.octets(le(w, 32))),
    'TU64B': (False, urange(W64), lambda b, w: b.put(w, W64)),
    'TU64L': (False, urange(W64), lambda b, w: b.octets(le(w, W64))),
    'TU12': (False, urange(12), lambda b, w: b.put(w, 12)),
    'TS8': (True, srange(8), lambda b, w: b.put(w % 256, 8)),
    'TS16B': (True, srange(16), lambda b, w: b.put(w % (1 << 16), 16)),
    'TS16L': (True, srange(16), lambda b, w: b.octets(le(w % (1 << 16), 16))),
    'TS32B': (True, srange(32), lambda b, w: b.put(w % (1 << 32), 32)),
    'TS32L': (True, srange(32), lambda b, w: b.octets(le(w % (1 << 32), 32))),
    'TS64B': (True, srange(W64), lambda b, w: b.put(w % (1 << W64), W64)),
    'TS64L': (True, srange(W64), lambda b, w: b.octets(le(w % (1 << W64), W64))),
    'TS12': (True, srange(12), lambda b, w: b.put(w % (1 << 12), 12)),
    # ASCII of 3 characters: 3 digits / a sign and 2 digits (Issue 360: -100 needs 3 digits)
    'TAU': (False, (0, 999), lambda b, w: b.octets(('%03d' % w).encode())),
    'TAS': (True, (-99, 99), lambda b, w: b.octets((('+' if w >= 0 else '-') + '%02d' % abs(w)).encode())),
    'TANU': (False, None, lambda b, w: b.octets(str(w).encode() + b'\0')),
    'TANS': (True, None, lambda b, w: b.octets((('+' if w >= 0 else '-') + str(abs(w))).encode() + b'\0')),
    'TBCD': (False, (0, 99), lambda b, w: [b.put(int(c), 4) for c in '%02d' % w]),
    'TBCDN': (False, None, lambda b, w: ([b.put(int(c), 4) for c in str(w)], b.put(15, 4))),
    'TKM': (False, urange(8), lambda b, w: b.put(w, 8)),
}


def inside(rng, w):
    return rng is None or rng[0] <= w <= rng[1]


def code(t):
    return 'ERR_ACN_ENCODE_KM' if t == 'TKM' else 'ERR_ACN_ENCODE_%s_X' % t


def rows():
    r = []
    for t, (signed, rng, _) in CLASSES.items():
        a = 3
        if rng is None:
            # no check: the widest values (64 / 32 bits: every bit pattern), or a value of many digits
            if t in ('TANU', 'TBCDN'):
                offs = [123456 - a]
            elif t == 'TANS':
                offs = [123456 - a, -123456 - a]
            elif signed:
                offs = [UMOD // 2 - 1 - a, -UMOD // 2 - a]
            else:
                offs = [UMOD - 1 - a]
        else:
            lo, hi = rng
            # max, max + 1, min, min - 1 (unsigned: wraps to the largest value of the RTL type)
            offs = [hi - a, hi + 1 - a, lo - a, lo - 1 - a]
            if t == 'TAS':
                offs += [-100 - a, -1000 - a]
            if t == 'TU8':
                offs += [UMOD // 2 - a]
        for off in offs:
            r.append((t, off, a, 0))
    # a length of 0 bits: no check, nothing written
    r += [('TZ0', 100, 3, 0), ('TZ0', UMOD - 1 - 3, 3, 0)]
    # length fields of 4 / 8 bits, a CONTAINING length, the default of an absent consumer's field
    r += [('TN4', 12, 3, 0), ('TN4', 13, 3, 0), ('TN4', 15, 0, 0), ('TN4', 16, 0, 0)]
    r += [('TN8', 252, 3, 0), ('TN8', 253, 3, 0)]
    r += [('TG', 14, 0x42, 0), ('TG', 15, 0x42, 0)]
    r += [('TF', 15, -1, 0), ('TF', 16, -1, 0), ('TF', 13, 2, 0), ('TF', 14, 2, 0)]
    # a CHOICE determinant (twos-complement 8): in the SEQUENCE (TQ), through a parameter (TQ2); -4 = a negative
    # mapped value inside the range (Ada --acn-v2: no Constraint_Error)
    for t in ('TQ', 'TQ2'):
        r += [(t, 126, 1, 0), (t, 127, 1, 0), (t, -130, 2, 0), (t, -131, 2, 0), (t, -5, 1, 0), (t, -6, 2, 0)]
    # a signed determinant as wide as the runtime type: no check; --acn-v2 patches the negative mapped value -4 and the
    # minimum (Ada: To_UInt, no Constraint_Error)
    r += [('TQ3', -5, 1, 0), ('TQ3', -6, 2, 0), ('TQ3', -UMOD // 2 - 1, 1, 0)]
    # the field n of PB patched by the function of its child d (--acn-v2), k patched after e
    r += [('TB1', 12, 3, 1), ('TB1', 13, 3, 1), ('TB1', 15, 0, 1)]
    # two consumers of n: the second one's mapped length is outside before it is inconsistent; inconsistent lengths
    # that both fit (legacy: the consumers' update code before the field; --acn-v2: the second patch's consistency code)
    r += [('TT', 12, 3, 3), ('TT', 13, 3, 3), ('TT', 12, 3, 4), ('TT', 11, 3, 4)]
    # SEQUENCE OF elements 0, a, 10: the third / the second one outside
    r += [('TL', 245, 5, 0), ('TL', 246, 5, 0), ('TL', 251, 5, 0)]
    # the type assignment KM in a CHOICE alternative and an OPTIONAL component
    r += [('TKC', 252, 3, -1), ('TKC', 253, 3, -1), ('TKC', 252, -1, 3), ('TKC', 253, -1, 3)]
    if V2:
        # hd absent: its field is not in the stream, its default mapped outside the range is not checked; hd absent and
        # d present (a = -2, 3 octets): rejected before d by the holder check (Issue 108), whatever the mapped length.
        # The codes of TE: the field's code is declared in the .c file only (OTHER), so is the holder check's
        r += [('TE', 20, -1, 0), ('TE', 12, 3, 0), ('TE', 13, 3, 0), ('TE', 20, -2, 0)]
        # the CONTAINING region of a CHOICE: alternative a (2 octets with the index), b (3 octets)
        r += [('TR', 13, 1, 0), ('TR', 14, 1, 0), ('TR', 12, 2, 0), ('TR', 13, 2, 0)]
    return r


def data(b, n):
    b.octets([0x5A] * n)


def expect(t, off, a, bb):
    """(True, bits) or (False, code, position)"""
    b = Bits()
    if t in CLASSES:
        signed, rng, wr = CLASSES[t]
        w = smap(a, off) if signed else umap(a, off)
        b.put(0xA5, 8)
        if not inside(rng, w):
            return False, code(t), 8
        wr(b, w)
        return True, b
    if t == 'TZ0':
        b.put(0xA5, 8)
        data(b, a)
        return True, b
    if t in ('TN4', 'TN8'):
        n = 4 if t == 'TN4' else 8
        w = umap(a, off)
        b.put(0xA5, 8)
        if w >= 1 << n:
            return False, 'ERR_ACN_ENCODE_%s_N' % t, 8 + n + 8 * a if V2 else 8
        b.put(w, n)
        data(b, a)
        return True, b
    if t == 'TG':
        w = umap(1, off)
        b.put(0xA5, 8)
        if w >= 16:
            return False, 'ERR_ACN_ENCODE_TG_LEN', 20 if V2 else 8
        b.put(w, 4)
        b.put(a, 8)
        return True, b
    if t == 'TF':
        present = a >= 0
        w = umap(a if present else 0, off)
        b.put(1 if present else 0, 1)
        b.put(0xA5, 8)
        if w >= 16:
            return False, 'ERR_ACN_ENCODE_TF_N', (13 + (8 * a if present else 0)) if V2 else 9
        b.put(w, 4)
        if present:
            data(b, a)
        return True, b
    if t == 'TQ3':
        w = smap(a, off)
        b.put(0xA5, 8)
        b.put(w % (1 << W64), W64)
        if a == 1:
            b.put(1, 1)
        return True, b
    if t in ('TQ', 'TQ2'):
        w = smap(a, off)
        b.put(0xA5, 8)
        alt_bits = 1 if a == 1 else 0
        if not -128 <= w <= 127:
            return False, 'ERR_ACN_ENCODE_%s_K' % t, 16 + alt_bits if V2 and t == 'TQ2' else 8
        b.put(w % 256, 8)
        if a == 1:
            b.put(1, 1)
        return True, b
    if t == 'TB1':
        wn, wk = umap(a, off), umap(bb, off)
        b.put(0xA5, 8)
        if V2:
            if wn >= 16:
                return False, 'OTHER', 16 + 8 * a
            if wk >= 16:
                return False, 'ERR_ACN_ENCODE_TB1_K', 16 + 8 * a + 8 * bb
        else:
            if wk >= 16:
                return False, 'ERR_ACN_ENCODE_TB1_K', 8
            if wn >= 16:
                # the code of n, a field of the inline PB (legacy declares it in the header; --acn-v2 in the .c file of
                # the specialised function only: OTHER there)
                return False, 'ERR_ACN_ENCODE_TB1_I_N', 12
        b.put(wk, 4)
        b.put(wn, 4)
        data(b, a)
        data(b, bb)
        return True, b
    if t == 'TT':
        wd, we = umap(a, off), umap(bb, off)
        b.put(0xA5, 8)
        if V2:
            if wd >= 16:
                return False, 'ERR_ACN_ENCODE_TT_N', 12 + 8 * a
            if we >= 16:
                return False, 'ERR_ACN_ENCODE_TT_N', 12 + 8 * a + 8 * bb
            if wd != we:
                return False, 'ERR_ACN_DET_CONSISTENCY_MISMATCH', 12 + 8 * a + 8 * bb
        else:
            # legacy: the consumers must agree before the field is mapped and written (a consumer's code)
            if a != bb:
                return False, 'ERR_ACN_ENCODE_UPDATE_TT_N', 8
            if wd >= 16:
                return False, 'ERR_ACN_ENCODE_TT_N', 8
        b.put(wd, 4)
        data(b, a)
        data(b, bb)
        return True, b
    if t == 'TL':
        # the length (1..3) in 2 bits: 3 elements
        b.put(0xA5, 8)
        b.put(2, 2)
        for i, e in enumerate((0, a, 10)):
            w = umap(e, off)
            if w > 255:
                return False, 'ERR_ACN_ENCODE_TL_L_ELM', 10 + 8 * i
            b.put(w, 8)
        return True, b
    if t == 'TKC':
        b.put(1 if bb >= 0 else 0, 1)
        b.put(0xA5, 8)
        if a >= 0:
            b.put(0, 1)
            w = umap(a, off)
            if w > 255:
                return False, 'ERR_ACN_ENCODE_KM', 10
            b.put(w, 8)
        else:
            b.put(1, 1)
            b.put(1, 1)
        if bb >= 0:
            w = umap(bb, off)
            if w > 255:
                return False, 'ERR_ACN_ENCODE_KM', len(b.b)
            b.put(w, 8)
        return True, b
    if t == 'TE':
        if a == -2:
            b.put(1, 2)
            b.put(0xA5, 8)
            return False, 'OTHER', 10
        if a < 0:
            b.put(0, 2)
            b.put(0xA5, 8)
            return True, b
        w = umap(a, off)
        b.put(3, 2)
        b.put(0xA5, 8)
        if w >= 16:
            return False, 'OTHER', 2 + 8 + 4 + 8 + 8 * a
        b.put(w, 4)
        b.put(0x33, 8)
        data(b, a)
        return True, b
    if t == 'TR':
        octs = 2 if a == 1 else 3
        w = umap(octs, off)
        b.put(0xA5, 8)
        if w >= 16:
            return False, 'ERR_ACN_ENCODE_TR_LEN', 12 + 8 * octs
        b.put(w, 4)
        if a == 1:
            b.put(0, 1)
            b.put(0x42, 8)
            b.put(0, 7)
        else:
            b.put(1, 1)
            b.put(0x4243, 16)
            b.put(0, 7)
        return True, b
    raise SystemExit('unknown type ' + t)


def norm(off):
    """the offset in the signed range of the word (the drivers parse it as a signed integer of that width)"""
    return (off + UMOD // 2) % UMOD - UMOD // 2


def main():
    for t, off, a, bb in rows():
        off = norm(off)
        row = '%s %d %d %d' % (t, off, a, bb)
        if sys.argv[1] == 'input':
            print('E ' + row)
            continue
        res = expect(t, off, a, bb)
        if res[0]:
            print('E %s 1 %d %s' % (row, len(res[1].b), res[1].hex()))
        else:
            print('E %s 0 %s %d' % (row, res[1], res[2]))


main()

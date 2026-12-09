#!/usr/bin/env python3
"""Generator of 033_wire_test.c and 033_wire_test.adb (acn-wire 033, q/issues.md Issue 352).

The expected streams come from the reference model below, written from X.691 (unaligned PER strings, constrained
whole numbers) and the ACN rules of 033.acn (present-when CHOICEs carry no index; a CHOICE without determinant has the
uPER index), not from asn1scc:
  IA5String SIZE(4), full alphabet:   4 x 7-bit character codes, no length
  IA5String SIZE(1..4):                length - 1 in 2 bits, then 7-bit codes
  FROM ("ABCDEFGH"):                   3-bit index in the sorted alphabet
  IA5String SIZE(3) FROM ("ABCDEFGH"): 3 x 3-bit index, no length
  SEQUENCE (SIZE(lo..hi)) OF:          count - lo in ceil(log2(hi - lo + 1)) bits
  INTEGER (0..255) 8 bits, (0..7) 3 bits, BOOLEAN 1 bit
Each valid row: the value (C / Ada statements), its stream and bit length; each rejection row: a stream whose
determinant string matches no present-when literal, the error code of the CHOICE and the bit position after the string.
usage (in v4Tests/test-cases/acn-wire): `python3 033_gen.py .` writes 033_wire_test.c and 033_wire_test.adb;
`python3 033_gen.py --rows` prints the rows (stream, bit length, rejection code and position).
"""
import sys


class Reject(Exception):
    def __init__(self, err, pos):
        super().__init__(err)
        self.err, self.pos = err, pos


class W:
    def __init__(self):
        self.b = ''

    def u(self, v, n):
        assert 0 <= v < (1 << n) if n else v == 0
        self.b += format(v, '0%db' % n) if n else ''

    def octets(self):
        b = self.b + '0' * (-len(self.b) % 8)
        return [int(b[i:i + 8], 2) for i in range(0, len(b), 8)]


def full(w, s):
    for c in s:
        w.u(ord(c), 7)


def frm(w, s):
    for c in s:
        w.u('ABCDEFGH'.index(c), 3)


def tg(w, s):
    assert len(s) == 4
    full(w, s)


def tgv(w, s):
    assert 1 <= len(s) <= 4
    w.u(len(s) - 1, 2)
    full(w, s)


def tgf(w, s):
    assert len(s) == 4
    frm(w, s)


def tgfv(w, s):
    assert 1 <= len(s) <= 4
    w.u(len(s) - 1, 2)
    frm(w, s)


def tgf3(w, s):
    assert len(s) == 3
    frm(w, s)


class Ctx:
    def __init__(self):
        self.w = W()
        self.cset, self.cchk, self.aset, self.achk = [], [], [], []


def cbool(v):
    return 'TRUE' if v else 'FALSE'


def abool(v):
    return 'True' if v else 'False'


def choice2(x, it, enc, lits, cp, ap, cenum, err, alts=('a', 'b')):
    """CHOICE { <alts[0]> INTEGER (0..255), <alts[1]> BOOLEAN } selected by the determinant string enc(lits[k])."""
    k, v = it
    if k == 'bad':
        enc(x.w, v)
        raise Reject(err, len(x.w.b))
    enc(x.w, lits[alts.index(k)])
    if k == alts[0]:
        x.w.u(v, 8)
        cval, aval = str(v), str(v)
    else:
        x.w.u(1 if v else 0, 1)
        cval, aval = cbool(v), abool(v)
    x.cset += ['%s.kind = %s%s_PRESENT;' % (cp, cenum, k), '%s.u.%s = %s;' % (cp, k, cval)]
    x.aset += ['%s := (kind => %s_PRESENT, %s => %s);' % (ap, k, k, aval)]
    x.cchk += ['%s.kind == %s%s_PRESENT' % (cp, cenum, k), '%s.u.%s == %s' % (cp, k, cval)]
    x.achk += ['%s.kind = %s_PRESENT and then %s.%s = %s' % (ap, k, ap, k, aval)]


def seqof(x, xs, nbits, lo, cp, ap, f):
    x.w.u(len(xs) - lo, nbits)
    x.cset.append('%s.nCount = %d;' % (cp, len(xs)))
    x.aset.append('%s.Length := %d;' % (ap, len(xs)))
    x.cchk.append('%s.nCount == %d' % (cp, len(xs)))
    x.achk.append('%s.Length = %d' % (ap, len(xs)))
    for i, e in enumerate(xs):
        f(e, '%s.arr[%d]' % (cp, i), '%s.Data (%d)' % (ap, i + 1))


ABCD = ('ABCD', 'EFGH')
AB = ('AB', 'EFG')


def L1(x, v):
    seqof(x, v, 2, 1, 'v', 'V', lambda e, c, a: choice2(x, e, tg, ABCD, c + '.item', a + '.item', 'L1_elm_item_', 'ERR_ACN_DECODE_L1_ELM_ITEM'))


def L2(x, v):
    seqof(x, v, 2, 1, 'v', 'V', lambda e, c, a: choice2(x, e, tgv, AB, c + '.item', a + '.item', 'L2_elm_item_', 'ERR_ACN_DECODE_L2_ELM_ITEM'))


def L3(x, v):
    seqof(x, v, 1, 1, 'v', 'V', lambda xs, c, a: seqof(x, xs, 1, 1, c, a, lambda e, c2, a2: choice2(
        x, e, tgf, ABCD, c2 + '.item', a2 + '.item', 'L3_elm_item_', 'ERR_ACN_DECODE_L3_ELM_ELM_ITEM')))


def L4e(x, e, c, a):
    if e[0] == 'x':
        x.w.u(0, 1)
        x.cset.append('%s.kind = x_PRESENT;' % c)
        x.aset.append('%s := (kind => x_PRESENT, x => L4_elem_x_Init);' % a)
        x.cchk.append('%s.kind == x_PRESENT' % c)
        x.achk.append('%s.kind = x_PRESENT' % a)
        choice2(x, e[1], tgfv, ('AB', 'HGF'), c + '.u.x.item', a + '.x.item', 'x_item_', 'ERR_ACN_DECODE_L4_ELM_X_ITEM')
    else:
        x.w.u(1, 1)
        x.w.u(1 if e[1] else 0, 1)
        x.cset += ['%s.kind = y_PRESENT;' % c, '%s.u.y = %s;' % (c, cbool(e[1]))]
        x.aset.append('%s := (kind => y_PRESENT, y => %s);' % (a, abool(e[1])))
        x.cchk += ['%s.kind == y_PRESENT' % c, '%s.u.y == %s' % (c, cbool(e[1]))]
        x.achk.append('%s.kind = y_PRESENT and then %s.y = %s' % (a, a, abool(e[1])))


def L4(x, v):
    seqof(x, v, 2, 1, 'v', 'V', lambda e, c, a: L4e(x, e, c, a))


def L5(x, v):
    seqof(x, v, 2, 1, 'v', 'V', lambda e, c, a: choice2(x, e, tg, ABCD, c + '.bd.item', a + '.bd.item', 'Inner_item_', 'ERR_ACN_DECODE_L5_ELM_BD_ITEM'))


def L6e(x, e, c, a):
    k, xs = e
    x.w.u(k, 1)
    x.cset.append('%s.k = %s;' % (c, cbool(k)))
    x.aset.append('%s.k := %s;' % (a, abool(k)))
    x.cchk.append('%s.k == %s' % (c, cbool(k)))
    x.achk.append('%s.k = %s' % (a, abool(k)))
    seqof(x, xs, 1, 1, c + '.inl', a + '.inl', lambda it, c2, a2: choice2(
        x, it, tgv, AB, c2 + '.item', a2 + '.item', 'inl_elm_item_', 'ERR_ACN_DECODE_L6_ELM_INL_ELM_ITEM'))


def L6(x, v):
    seqof(x, v, 1, 1, 'v', 'V', lambda e, c, a: L6e(x, e, c, a))


def L7(x, v):
    seqof(x, v, 1, 1, 'v', 'V', lambda m, c, a: seqof(x, m, 1, 1, c, a, lambda n, c2, a2: seqof(
        x, n, 1, 1, c2, a2, lambda e, c3, a3: choice2(x, e, tgv, AB, c3 + '.item', a3 + '.item', 'L7_elm_item_',
                                                      'ERR_ACN_DECODE_L7_ELM_ELM_ELM_ITEM'))))


def L8e(x, e, c, a):
    it, nums, it2 = e
    choice2(x, it, tg, ABCD, c + '.item', a + '.item', 'L8_elm_item_', 'ERR_ACN_DECODE_L8_ELM_ITEM')

    def num(n, c2, a2):
        x.w.u(n, 3)
        x.cset.append('%s = %d;' % (c2, n))
        x.aset.append('%s := %d;' % (a2, n))
        x.cchk.append('%s == %d' % (c2, n))
        x.achk.append('%s = %d' % (a2, n))
    seqof(x, nums, 2, 1, c + '.nums', a + '.nums', num)
    choice2(x, it2, tgf3, ('ABC', 'FGH'), c + '.item2', a + '.item2', '', 'ERR_ACN_DECODE_L8_ELM_ITEM2', alts=('c', 'd'))


def L8(x, v):
    seqof(x, v, 2, 1, 'v', 'V', lambda e, c, a: L8e(x, e, c, a))


A = lambda n: ('a', n)
B = lambda t: ('b', t)
C = lambda n: ('c', n)
D = lambda t: ('d', t)
BAD = lambda s: ('bad', s)

# (type, row name, value); a value with a BAD determinant is a rejection row
ROWS = [
    ('L1', '[a84]', [A(84)]),
    ('L1', '[b1,a7,b0]', [B(True), A(7), B(False)]),
    ('L2', '[a200,b1]', [A(200), B(True)]),
    ('L2', '[b0,b1,a255]', [B(False), B(True), A(255)]),
    ('L3', '[[a1],[b1,a2]]', [[A(1)], [B(True), A(2)]]),
    ('L3', '[[b0,b1],[a9,a10]]', [[B(False), B(True)], [A(9), A(10)]]),
    ('L4', '[x a3,y1,x b1]', [('x', A(3)), ('y', True), ('x', B(True))]),
    ('L4', '[y0] (no string: control row)', [('y', False)]),
    ('L5', '[a84]', [A(84)]),
    ('L5', '[b1,a66,a67]', [B(True), A(66), A(67)]),
    ('L6', '[k1[a5,b1],k0[b0]]', [(1, [A(5), B(True)]), (0, [B(False)])]),
    ('L6', '[k0[a17]]', [(0, [A(17)])]),
    ('L7', '[[[a1]]]', [[[A(1)]]]),
    ('L7', '[[[b1,a2],[a3]],[[b0]]]', [[[B(True), A(2)], [A(3)]], [[B(False)]]]),
    ('L7', '[[[a1,a2],[b1,b0]],[[a5,b1],[a7,a8]]] (all sizes at max)',
     [[[A(1), A(2)], [B(True), B(False)]], [[A(5), B(True)], [A(7), A(8)]]]),
    ('L8', '[(a84,[1],c5)]', [(A(84), [1], C(5))]),
    ('L8', '[(b1,[7,0,3],d1),(a2,[5],c255),(b0,[1,2],d0)] (all sizes at max)',
     [(B(True), [7, 0, 3], D(True)), (A(2), [5], C(255)), (B(False), [1, 2], D(False))]),
    # rejections: the determinant of the last element matches no literal
    ('L1', '[a84,"ABCE"]', [A(84), BAD('ABCE')]),
    ('L2', '[b1,"EF"]', [B(True), BAD('EF')]),
    ('L3', '[[a1],[b1,"ABCE"]]', [[A(1)], [B(True), BAD('ABCE')]]),
    ('L4', '[x a3,y1,x "HG"]', [('x', A(3)), ('y', True), ('x', BAD('HG'))]),
    ('L5', '[a84,"ABCE"]', [A(84), BAD('ABCE')]),
    ('L6', '[k1[a5],k0[b1,"A"]]', [(1, [A(5)]), (0, [B(True), BAD('A')])]),
    ('L7', '[[[a1]],[[b1],[a2,"EFGH"]]]', [[[A(1)]], [[B(True)], [A(2), BAD('EFGH')]]]),
    ('L8', '[(a84,[1],c5),("ABCE",..)]', [(A(84), [1], C(5)), (BAD('ABCE'), [], None)]),
    ('L8', '[(a84,[1,2],"FGA")]', [(A(84), [1, 2], BAD('FGA'))]),
]


def evaluate():
    out = []
    for t, name, v in ROWS:
        x = Ctx()
        try:
            globals()[t](x, v)
            out.append((t, name, 'row', x, None))
        except Reject as r:
            out.append((t, name, 'reject', x, r))
    return out


def bits_comment(b):
    return ' '.join(b[i:i + 8] for i in range(0, len(b), 8))


def hexes(x):
    return ', '.join('0x%02X' % o for o in x.w.octets())


C_HEAD = r'''/* Checks of 033.asn1 / 033.acn (run by v4Tests/scripts/runWireTests.sh; legacy and --acn-v2; built with -DNDEBUG and
   ASan / UBSan; q/issues.md Issue 352). ACN-inserted uPER-class strings (a character loop) inside SEQUENCE OF elements,
   used as present-when determinants: level 1 (L1, L2, L4: in a CHOICE alternative of the element), level 2 (L3, L6),
   level 3 (L7), passed as an argument to a referenced type (L5; --acn-v2 decodes it through the deferred redirect),
   two strings around an inner SEQUENCE OF (L8). Master gave the string the loop index of the enclosing SEQUENCE OF.
   The expected bytes come from the reference model of 033_gen.py (X.691 / ACN, not the compiler). Each row is encoded
   from start bits 0 and 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end
   bit and bytes pinned, nothing after the end; then decoded from the written octets only (TRUE, error code 0, Equal,
   end bit) and the decoded value is compared field by field. A rejection row (a determinant that matches no literal)
   is decoded from a buffer of exactly REQUIRED_BYTES: FALSE, the CHOICE's error code, the position after the string.
   Argument N: run row N only (1-based; the mutant checks run one process per row). Generated by 033_gen.py (edit the
   generator, not this file). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "033.h"

/* --acn-v2 declares the error codes of the specialised decoder of L5's element (L5_elm_bd) in 033.c: the same value
   as legacy's 033.h */
#ifndef ERR_ACN_DECODE_L5_ELM_BD_ITEM
#define ERR_ACN_DECODE_L5_ELM_BD_ITEM 42
#endif

static const char* cur_name = "";
static int cur_off = -1;

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            abort();                                                                      \
        }                                                                                 \
    } while (0)

static void shifted(const byte* in, int nBits, int off, byte* out, int nOut)
{
    memset(out, 0, (size_t)nOut);
    for (int i = 0; i < nBits; i++) {
        if (in[i / 8] & (0x80 >> (i % 8))) {
            const int j = i + off;
            out[j / 8] |= (byte)(0x80 >> (j % 8));
        }
    }
}

#define DEFINE_CHECK(T)                                                                   \
    static void check_##T(const char* name, const T* v, const byte* bytes, int nBits, T* dec) \
    {                                                                                     \
        static const int offs[2] = {0, 3};                                                \
        cur_name = name;                                                                  \
        for (int r = 0; r < 2; r++) {                                                     \
            const int off = offs[r];                                                      \
            const int size = (off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;          \
            const int end = off + nBits;                                                  \
            const int used = (end + 7) / 8;                                               \
            byte exp[64];                                                                 \
            byte* buf = calloc((size_t)size, 1);                                          \
            BitStream s;                                                                  \
            int e = 77;                                                                   \
            cur_off = off;                                                                \
            CHECK(buf != NULL);                                                           \
            CHECK(used <= size && used <= (int)sizeof exp);                               \
            shifted(bytes, nBits, off, exp, used);                                        \
            BitStream_Init(&s, buf, size);                                                \
            s.currentByte = off / 8;                                                      \
            s.currentBit = off % 8;                                                       \
            CHECK(T##_ACN_Encode(v, &s, &e, TRUE));                                       \
            CHECK(e == 0);                                                                \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            CHECK(memcmp(buf, exp, (size_t)used) == 0);                                   \
            for (int k = used; k < size; k++) {                                           \
                CHECK(buf[k] == 0);                                                       \
            }                                                                             \
            BitStream_AttachBuffer(&s, buf, used);                                        \
            s.currentByte = off / 8;                                                      \
            s.currentBit = off % 8;                                                       \
            memset(dec, 0, sizeof *dec);                                                  \
            e = 77;                                                                       \
            CHECK(T##_ACN_Decode(dec, &s, &e));                                           \
            CHECK(e == 0);                                                                \
            CHECK(T##_Equal(v, dec));                                                     \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            free(buf);                                                                    \
        }                                                                                 \
        cur_off = 3;                                                                      \
    }

#define DEFINE_REJECT(T)                                                                  \
    static void reject_##T(const char* name, const byte* bytes, int nBytes, int err, int pos) \
    {                                                                                     \
        static T dec;                                                                     \
        byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                    \
        BitStream s;                                                                      \
        int e = 0;                                                                        \
        cur_name = name;                                                                  \
        cur_off = 0;                                                                      \
        CHECK(nBytes <= (int)sizeof buf);                                                 \
        memset(buf, 0, sizeof buf);                                                       \
        memcpy(buf, bytes, (size_t)nBytes);                                               \
        BitStream_AttachBuffer(&s, buf, (long)sizeof buf);                                \
        memset(&dec, 0, sizeof dec);                                                      \
        CHECK(!T##_ACN_Decode(&dec, &s, &e));                                             \
        CHECK(e == err);                                                                  \
        CHECK(s.currentByte * 8 + s.currentBit == pos);                                   \
    }

'''

ADA_HEAD = r'''--  Checks of 033.asn1 / 033.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; q/issues.md Issue 352): the rows of 033_wire_test.c (expected bytes from the reference model of 033_gen.py).
--  Each row is encoded from bits 0 and 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end
--  bit and bytes pinned, nothing after the end; decoded from the written octets only (Equal, end bit), and the decoded
--  value is compared field by field. A rejection row is decoded from a stream of exactly REQUIRED_BYTES: failure, the
--  CHOICE's error code, the position after the string. Argument N: run row N only. Generated by 033_gen.py (edit the
--  generator, not this file).
with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_string_in_seqof; use acn_wire_string_in_seqof;
procedure Wire_Test is

   use type adaasn1rtl.Asn1UInt;

   --  --acn-v2 declares the error codes of the specialised decoder of L5's element (L5_elm_bd) in the package body:
   --  the value of ERR_ACN_DECODE_L5_ELM_BD_ITEM, the same in both modes
   ERR_L5_ELM_BD_ITEM : constant Integer := 42;

   Selected : constant Natural :=
     (if Ada.Command_Line.Argument_Count > 0 then Natural'Value (Ada.Command_Line.Argument (1)) else 0);

   Any_Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Any_Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   procedure Expect (Name : String; Cond : Boolean; What : String) is
   begin
      if not Cond then
         Fail (Name & ": decoded value: " & What);
      end if;
   end Expect;

   function Shifted (B : OctetBuffer; N_Bits : Natural; Off : Natural) return OctetBuffer is
      R : OctetBuffer (1 .. (Off + N_Bits + 7) / 8) := (others => 0);
   begin
      for I in 0 .. N_Bits - 1 loop
         if (B (B'First + I / 8) and Interfaces.Shift_Right (16#80#, I mod 8)) /= 0 then
            R (1 + (I + Off) / 8) := R (1 + (I + Off) / 8) or Interfaces.Shift_Right (16#80#, (I + Off) mod 8);
         end if;
      end loop;
      return R;
   end Shifted;

   generic
      type T is private;
      Required_Bits : Natural;
      with procedure Encode
        (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
      with function Init return T;
   package Rows is
      --  D: the value decoded from bit 0 (Ok: the decode succeeded)
      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural; D : out T; Ok : out Boolean);
      procedure Reject (Name : String; Bytes : OctetBuffer; Err : Integer; Pos : Natural);
   end Rows;

   package body Rows is

      procedure Row1 (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural;
                      D : out T; Ok : out Boolean) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         R : ASN1_RESULT;
         Ctx : constant String := Name & " from bit" & Natural'Image (Off);
      begin
         D := Init;
         Ok := False;
         if Expected'Length /= (End_Bit + 7) / 8 or else End_Bit > Off + Required_Bits then
            Fail (Ctx & ": row");
            return;
         end if;
         S.Current_Bit_Pos := Off;
         Encode (V, S, R);
         if not R.Success or else R.ErrorCode /= 0 then
            Fail (Ctx & ": encode");
            return;
         end if;
         if S.Current_Bit_Pos /= End_Bit or else S.Buffer (1 .. Expected'Length) /= Expected then
            Fail (Ctx & ": encoded bytes, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if (for some K in Expected'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Ctx & ": octets after the end");
         end if;
         S.Buffer := (others => 0);
         S.Buffer (1 .. Expected'Length) := Expected;
         S.Current_Bit_Pos := Off;
         Decode (D, S, R);
         --  the _aux decoders set ErrorCode before a step that may fail and leave it on success: only Success counts
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= End_Bit then
            Fail (Ctx & ": decode, success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode)
                  & ", end" & Natural'Image (S.Current_Bit_Pos));
            return;
         end if;
         Ok := True;
      exception
         when E : others =>
            Fail (Ctx & ": exception " & Ada.Exceptions.Exception_Information (E));
      end Row1;

      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural; D : out T; Ok : out Boolean) is
         Ok3 : Boolean;
      begin
         Row1 (Name, V, 3, Shifted (Bytes, N_Bits, 3), N_Bits + 3, D, Ok3);
         Row1 (Name, V, 0, Bytes, N_Bits, D, Ok);
         Ok := Ok and Ok3;
      end Row;

      procedure Reject (Name : String; Bytes : OctetBuffer; Err : Integer; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8);
         R : ASN1_RESULT;
         D : T := Init;
      begin
         if Bytes'Length > S.Buffer'Length then
            Fail (Name & ": row");
            return;
         end if;
         S.Buffer (1 .. Bytes'Length) := Bytes;
         Decode (D, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when E : others =>
            Fail (Name & ": exception " & Ada.Exceptions.Exception_Information (E));
      end Reject;

   end Rows;

'''


def gen_c(rows):
    types = sorted({t for t, _, _, _, _ in rows})
    out = [C_HEAD]
    for t in types:
        if any(k == 'row' and tt == t for tt, _, k, _, _ in rows):
            out.append('DEFINE_CHECK(%s)\n' % t)
        if any(k == 'reject' and tt == t for tt, _, k, _, _ in rows):
            out.append('DEFINE_REJECT(%s)\n' % t)
    out.append('\n')
    for n, (t, name, kind, x, r) in enumerate(rows, 1):
        title = '%s %s' % (t, name)
        out.append('/* row %d: %s */\n' % (n, title))
        out.append('static void row_%d(void)\n{\n' % n)
        out.append('    /* %s */\n' % bits_comment(x.w.b))
        out.append('    static const byte bytes[] = {%s};\n' % hexes(x))
        if kind == 'row':
            out.append('    static %s v;\n    static %s d;\n' % (t, t))
            out.append('    memset(&v, 0, sizeof v);\n')
            for s in x.cset:
                out.append('    %s\n' % s)
            out.append('    check_%s("%s", &v, bytes, %d, &d);\n' % (t, title.replace('"', '\\"'), len(x.w.b)))
            out.append('    /* the value decoded from bit 3, field by field */\n')
            for c in x.cchk:
                out.append('    CHECK(%s);\n' % c.replace('v.', 'd.', 1) if c.startswith('v.') else '    CHECK(%s);\n' % c)
        else:
            out.append('    reject_%s("%s", bytes, (int)sizeof bytes, %s, %d);\n'
                       % (t, title.replace('"', '\\"'), r.err, r.pos))
        out.append('}\n\n')
    out.append('int main(int argc, char** argv)\n{\n')
    out.append('    static void (*const rows[])(void) = {%s};\n' % ', '.join('row_%d' % n for n in range(1, len(rows) + 1)))
    out.append('    const int n = (int)(sizeof rows / sizeof rows[0]);\n')
    out.append('    const int sel = argc > 1 ? atoi(argv[1]) : 0;\n')
    out.append('    if (sel < 0 || sel > n) {\n        fprintf(stderr, "row %d: no such row\\n", sel);\n        return 2;\n    }\n')
    out.append('    for (int k = 1; k <= n; k++) {\n        if (sel == 0 || sel == k) {\n            rows[k - 1]();\n        }\n    }\n')
    out.append('    printf("acn-wire 033: %s passed\\n", sel == 0 ? "all rows" : "the row");\n    return 0;\n}\n')
    return ''.join(out)


def ada_octets(x):
    o = x.w.octets()
    if len(o) == 1:
        return '(1 => 16#%02X#)' % o[0]
    return '(' + ', '.join('16#%02X#' % b for b in o) + ')'


def gen_ada(rows):
    types = sorted({t for t, _, _, _, _ in rows})
    out = [ADA_HEAD]
    for t in types:
        out.append('   procedure Dec_%s (V : in out %s; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is\n'
                   '   begin\n      %s_ACN_Decode_aux (V, S, R);\n   end Dec_%s;\n' % (t, t, t, t))
        out.append('   package P_%s is new Rows (%s, %s_REQUIRED_BITS_FOR_ACN_ENCODING, %s_ACN_Encode_aux, Dec_%s, %s_Equal, %s_Init);\n\n'
                   % (t, t, t, t, t, t, t))
    for n, (t, name, kind, x, r) in enumerate(rows, 1):
        title = '%s %s' % (t, name)
        aname = title.replace('"', '""')
        out.append('   --  row %d: %s\n' % (n, title))
        out.append('   procedure Row_%d is\n' % n)
        out.append('      --  %s\n' % bits_comment(x.w.b))
        out.append('      Bytes : constant OctetBuffer := %s;\n' % ada_octets(x))
        if kind == 'row':
            out.append('      V : %s := %s_Init;\n      D : %s;\n      Ok : Boolean;\n' % (t, t, t))
            out.append('      Name : constant String := "%s";\n' % aname)
            out.append('   begin\n')
            for s in x.aset:
                out.append('      %s\n' % s)
            out.append('      P_%s.Row (Name, V, Bytes, %d, D, Ok);\n' % (t, len(x.w.b)))
            out.append('      if Ok then\n')
            for c in x.achk:
                cc = ('D' + c[1:]) if c.startswith('V') else c
                cc = cc.replace(' V.', ' D.')
                out.append('         Expect (Name, %s, "%s");\n' % (cc, cc.replace('"', '""')))
            out.append('      end if;\n')
            out.append('   exception\n      when E : others =>\n         Fail (Name & ": exception " & Ada.Exceptions.Exception_Information (E));\n')
        else:
            out.append('   begin\n')
            aerr = 'ERR_L5_ELM_BD_ITEM' if r.err == 'ERR_ACN_DECODE_L5_ELM_BD_ITEM' else r.err
            out.append('      P_%s.Reject ("%s", Bytes, %s, %d);\n' % (t, aname, aerr, r.pos))
        out.append('   end Row_%d;\n\n' % n)
    out.append('begin\n')
    for n in range(1, len(rows) + 1):
        out.append('   if Selected = 0 or else Selected = %d then\n      Row_%d;\n   end if;\n' % (n, n))
    out.append('   if Selected > %d then\n      Fail ("no such row");\n   end if;\n' % len(rows))
    out.append('   if not Any_Failed then\n'
               '      Ada.Text_IO.Put_Line ("acn-wire 033 (Ada): rows passed");\n   end if;\n')
    out.append('end Wire_Test;\n')
    return ''.join(out)


def main():
    rows = evaluate()
    if sys.argv[1:] == ['--rows']:
        for n, (t, name, kind, x, r) in enumerate(rows, 1):
            hx = ' '.join('%02X' % o for o in x.w.octets())
            extra = '' if kind == 'row' else '  reject %s at bit %d' % (r.err, r.pos)
            print('%2d %s\t%s\t%s (%d bits)%s' % (n, t, name, hx, len(x.w.b), extra))
        return
    d = sys.argv[1]
    open(d + '/033_wire_test.c', 'w').write(gen_c(rows))
    open(d + '/033_wire_test.adb', 'w').write(gen_ada(rows))


if __name__ == '__main__':
    main()

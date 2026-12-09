#!/usr/bin/env python3
"""Generator of 034_wire_test.c and 034_wire_test.adb (acn-wire 034, q/issues.md Issue 353).

The expected streams come from the reference model below, written from X.691 (unaligned PER strings, constrained
whole numbers) and the ACN rules of 034.acn (present-when CHOICEs carry no index; the ACN-inserted fields are written
where they are declared), not from asn1scc:
  IA5String SIZE(n), full alphabet:   n x 7-bit character codes, no length
  IA5String SIZE(n), encoding ASCII:  n x 8-bit character codes, no length
  INTEGER [size 8, encoding pos-int]: 8 bits
  SEQUENCE (SIZE(1..3)) OF:           count - 1 in 2 bits
  INTEGER (0..255) 8 bits, BOOLEAN 1 bit (also the ACN BOOLEAN o of W6)
An alternative is selected when all its conditions hold. Each valid row: the value (C / Ada statements), its stream
and bit length. Each rejection row: the determinants of one alternative with exactly one condition's determinant
taken from the other, so no alternative matches: the error code of the CHOICE and the bit position after the
determinants (every condition of alternative a; for the three-condition shapes W3 / W7 also every condition of
alternative b, and both W5 rows). A decoder that reads another condition's determinant (or drops a condition of
either alternative) fails a rejection row even when every round trip passes.
usage (in v4Tests/test-cases/acn-wire): `python3 034_gen.py .` writes 034_wire_test.c and 034_wire_test.adb;
`python3 034_gen.py --rows` prints the rows (stream, bit length, rejection code and position).
"""
import sys


class W:
    def __init__(self):
        self.b = ''

    def u(self, v, n):
        assert 0 <= v < (1 << n)
        self.b += format(v, '0%db' % n)

    def octets(self):
        b = self.b + '0' * (-len(self.b) % 8)
        return [int(b[i:i + 8], 2) for i in range(0, len(b), 8)]


def ia5(n):
    def enc(w, s):
        assert len(s) == n
        for c in s:
            w.u(ord(c), 7)
    return enc


def ascii_(n):
    def enc(w, s):
        assert len(s) == n
        for c in s:
            w.u(ord(c), 8)
    return enc


def int8(w, v):
    w.u(v, 8)


# shape: determinant fields in declaration order (name, encoder), the conditions of alternative a in grammar order,
# the determinant values of each alternative, C / Ada access to the CHOICE, C enum prefix, error code (C, Ada, and
# the Ada value under --acn-v2 when it differs)
SHAPES = {
    'W1': dict(fields=[('k', int8), ('f', ia5(4))], conds='kf',
               vals={'a': dict(k=1, f='ABCD'), 'b': dict(k=2, f='EFGH')},
               cp='item', ap='item', cenum='W1_item_', err='ERR_ACN_DECODE_W1_ITEM'),
    'W2': dict(fields=[('f', ia5(4)), ('g', ia5(2))], conds='fg',
               vals={'a': dict(f='ABCD', g='ab'), 'b': dict(f='EFGH', g='cd')},
               cp='item', ap='item', cenum='W2_item_', err='ERR_ACN_DECODE_W2_ITEM'),
    'W3': dict(fields=[('j', int8), ('f', ia5(4)), ('k', int8)], conds='kfj',
               vals={'a': dict(k=1, f='ABCD', j=3), 'b': dict(k=2, f='EFGH', j=4)},
               cp='item', ap='item', cenum='W3_item_', err='ERR_ACN_DECODE_W3_ITEM'),
    'W4': dict(fields=[('k', int8), ('f', ia5(4))], conds='kf',
               vals={'a': dict(k=1, f='ABCD'), 'b': dict(k=2, f='EFGH')},
               cp='item', ap='item', cenum='Ch_', err='ERR_ACN_DECODE_W4_ITEM', aerr='ERR_W4_ITEM'),
    'W6': dict(fields=[('o', None), ('k', int8), ('f', ia5(4))], conds='kf',
               vals={'a': dict(k=1, f='ABCD'), 'b': dict(k=2, f='EFGH')},
               cp='item', ap='item', cenum='W6_item_', err='ERR_ACN_DECODE_W6_ITEM'),
    'W7': dict(fields=[('f', ascii_(4)), ('g', ascii_(2)), ('k', int8)], conds='kfg',
               vals={'a': dict(k=1, f='ABCD', g='ab'), 'b': dict(k=2, f='EFGH', g='cd')},
               cp='item', ap='item', cenum='W7_item_', err='ERR_ACN_DECODE_W7_ITEM'),
    'W8': dict(fields=[('k', int8), ('f', ia5(4))], conds='kf',
               vals={'a': dict(k=1, f='ABCD'), 'b': dict(k=2, f='EFGH')},
               cp='mid.item', ap='mid.item', cenum='Ch8_', err='ERR_ACN_DECODE_W8_MID_ITEM',
               aerr='ERR_W8_MID_ITEM', aerr2='ERR_W8_MID_ITEM_V2'),
    'W9': dict(fields=[('f', ia5(4)), ('g', ia5(8))], conds='fg',
               vals={'a': dict(f='ABCD', g='abcdefgh'), 'b': dict(f='EFGH', g='ijklmnop')},
               cp='item', ap='item', cenum='W9_item_', err='ERR_ACN_DECODE_W9_ITEM'),
}


class Row:
    def __init__(self, t, name):
        self.t, self.name = t, name
        self.w = W()
        self.cset, self.cchk, self.aset, self.achk = [], [], [], []
        self.reject = None   # (C error, Ada error, Ada error under --acn-v2, bit position)


def cbool(v):
    return 'TRUE' if v else 'FALSE'


def abool(v):
    return 'True' if v else 'False'


def determinants(x, sh, d):
    for name, enc in sh['fields']:
        if name == 'o':
            x.w.u(1, 1)       # the CHOICE is present
        else:
            enc(x.w, d[name])


def alternative(x, alt, v, cp, ap, cenum):
    if alt == 'a':
        x.w.u(v, 8)
        cval, aval = str(v), str(v)
    else:
        x.w.u(1 if v else 0, 1)
        cval, aval = cbool(v), abool(v)
    x.cset += ['%s.kind = %s%s_PRESENT;' % (cp, cenum, alt), '%s.u.%s = %s;' % (cp, alt, cval)]
    x.aset += ['%s := (kind => %s_PRESENT, %s => %s);' % (ap, alt, alt, aval)]
    x.cchk += ['%s.kind == %s%s_PRESENT' % (cp, cenum, alt), '%s.u.%s == %s' % (cp, alt, cval)]
    x.achk += ['%s.kind = %s_PRESENT and then %s.%s = %s' % (ap, alt, ap, alt, aval)]


def boolfield(x, c, a, v):
    x.w.u(1 if v else 0, 1)
    x.cset.append('%s = %s;' % (c, cbool(v)))
    x.aset.append('%s := %s;' % (a, abool(v)))
    x.cchk.append('%s == %s' % (c, cbool(v)))
    x.achk.append('%s = %s' % (a, abool(v)))


def valid(t, alt, v, tv):
    sh = SHAPES[t]
    x = Row(t, '%s %s, t %d' % (alt, v, tv))
    determinants(x, sh, sh['vals'][alt])
    if t == 'W6':
        x.cset.append('v.exist.item = 1;')
        x.aset.append('V.Exist.item := 1;')
        x.cchk.append('v.exist.item == 1')
        x.achk.append('V.Exist.item = 1')
    alternative(x, alt, v, 'v.' + sh['cp'], 'V.' + sh['ap'], sh['cenum'])
    boolfield(x, 'v.t', 'V.t', tv)
    return x


def reject(t, wrong, base='a'):
    """base's determinants with the one of condition `wrong` taken from the other alternative; with base 'b' the
    row also fails a decoder that drops (or always passes) one condition of alternative b when there are three"""
    sh = SHAPES[t]
    other = 'b' if base == 'a' else 'a'
    d = dict(sh['vals'][base])
    d[wrong] = sh['vals'][other][wrong]
    x = Row(t, 'alternative %s but %s = %r (no alternative matches)' % (base, wrong, d[wrong]))
    determinants(x, sh, d)
    pos = len(x.w.b)
    x.w.u(5, 8)
    x.w.u(1, 1)
    aerr = sh.get('aerr', sh['err'])
    x.reject = (sh['err'], aerr, sh.get('aerr2', aerr), pos)
    return x


W5_VALS = SHAPES['W1']['vals']


def w5(name, elems, bad_last=None):
    """W5 ::= SEQUENCE (SIZE(1..3)) OF { k, f, item, t }; bad_last: determinants of an extra last element that match
    no alternative (a rejection row)."""
    x = Row('W5', name)
    n = len(elems) + (1 if bad_last else 0)
    x.w.u(n - 1, 2)
    x.cset.append('v.nCount = %d;' % n)
    x.aset.append('V.Length := %d;' % n)
    x.cchk.append('v.nCount == %d' % n)
    x.achk.append('V.Length = %d' % n)
    for i, (alt, v, tv) in enumerate(elems):
        d = W5_VALS[alt]
        int8(x.w, d['k'])
        ia5(4)(x.w, d['f'])
        alternative(x, alt, v, 'v.arr[%d].item' % i, 'V.Data (%d).item' % (i + 1), 'elm_item_')
        boolfield(x, 'v.arr[%d].t' % i, 'V.Data (%d).t' % (i + 1), tv)
    if bad_last:
        int8(x.w, bad_last['k'])
        ia5(4)(x.w, bad_last['f'])
        pos = len(x.w.b)
        x.w.u(1, 1)
        x.w.u(1, 1)
        x.reject = ('ERR_ACN_DECODE_W5_ELM_ITEM', 'ERR_ACN_DECODE_W5_ELM_ITEM', 'ERR_ACN_DECODE_W5_ELM_ITEM', pos)
    return x


def evaluate():
    rows = []
    for t in ['W1', 'W2', 'W3', 'W4', 'W6']:
        rows += [valid(t, 'a', 5, 1), valid(t, 'b', True, 0), valid(t, 'a', 200, 0)]
    for t in ['W7', 'W8', 'W9']:
        rows += [valid(t, 'a', 84, 1), valid(t, 'b', False, 1)]
    rows += [w5('[a7 t1]', [('a', 7, 1)]),
             w5('[b1 t1, a9 t0, b0 t1] (size at max)', [('b', True, 1), ('a', 9, 0), ('b', False, 1)])]
    for t in ['W1', 'W2', 'W3', 'W4', 'W6', 'W7', 'W8', 'W9']:
        rows += [reject(t, c) for c in SHAPES[t]['conds']]
    rows.append(w5('[a1 t0, (k 1, f "EFGH")]', [('a', 1, 0)], bad_last=dict(k=1, f='EFGH')))
    # round 2: the mirrored rows (alternative b's determinants with one value from a) for the three-condition shapes,
    # and the second W5 row; appended so that the numbers of rows 1-42 stay
    for t in ['W3', 'W7']:
        rows += [reject(t, c, base='b') for c in SHAPES[t]['conds']]
    rows.append(w5('[a1 t0, (k 2, f "ABCD")]', [('a', 1, 0)], bad_last=dict(k=2, f='ABCD')))
    return rows


def bits_comment(b):
    return ' '.join(b[i:i + 8] for i in range(0, len(b), 8))


def hexes(x):
    return ', '.join('0x%02X' % o for o in x.w.octets())


C_HEAD = r'''/* Checks of 034.asn1 / 034.acn (run by v4Tests/scripts/runWireTests.sh; legacy and --acn-v2; built with -DNDEBUG and
   ASan / UBSan; q/issues.md Issue 353). CHOICE alternatives selected by several present-when conditions, one or more
   on an IA5String field: INTEGER then string (W1), two strings (W2), three conditions with the string in the middle and
   the fields declared in another order (W3), a CHOICE type assignment with ACN parameters (W4), inside SEQUENCE OF
   elements (W5), an OPTIONAL CHOICE with a BOOLEAN present-when (W6), ASCII strings (W7), two levels of parameters
   with other names (W8), a later string longer than the earlier one (W9). Master's decoders read, for a condition
   followed by a string condition, that string's field.
   The expected bytes come from the reference model of 034_gen.py (X.691 / ACN, not the compiler). Each row is encoded
   from start bits 0 and 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end
   bit and bytes pinned, nothing after the end; then decoded from the written octets only (TRUE, error code 0, Equal,
   end bit) and the decoded value is compared field by field. A rejection row (one alternative's determinants with one
   condition's value taken from the other) is decoded from a buffer of exactly REQUIRED_BYTES: FALSE, the
   CHOICE's error code, the position after the determinants.
   Argument N: run row N only (1-based; the mutant checks run one process per row). Generated by 034_gen.py (edit the
   generator, not this file). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "034.h"

/* --acn-v2 declares the error codes of the specialised decoders of W4's and W8's CHOICE in 034.c (legacy: 034.h);
   W4's has the same value in both modes, W8's has 111 in legacy and 117 in --acn-v2 */
#ifndef ERR_ACN_DECODE_W4_ITEM
#define ERR_ACN_DECODE_W4_ITEM 39
#endif
#ifndef ERR_ACN_DECODE_W8_MID_ITEM
#define ERR_ACN_DECODE_W8_MID_ITEM 117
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

ADA_HEAD = r'''--  Checks of 034.asn1 / 034.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; q/issues.md Issue 353): the rows of 034_wire_test.c (expected bytes from the reference model of 034_gen.py).
--  Each row is encoded from bits 0 and 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end
--  bit and bytes pinned, nothing after the end; decoded from the written octets only (Equal, end bit), and the decoded
--  value is compared field by field. A rejection row is decoded from a stream of exactly REQUIRED_BYTES: failure, the
--  CHOICE's error code, the position after the determinants. Argument N: run row N only. Generated by 034_gen.py
--  (edit the generator, not this file).
with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_present_when_conds; use acn_wire_present_when_conds;
procedure Wire_Test is

   use type adaasn1rtl.Asn1UInt;

   --  --acn-v2 declares the error codes of the specialised decoders of W4's and W8's CHOICE in the package body
   --  (legacy: in the spec): W4's has the same value in both modes, W8's has 111 in legacy and 117 in --acn-v2
   ERR_W4_ITEM : constant Integer := 39;
   ERR_W8_MID_ITEM : constant Integer := 111;
   ERR_W8_MID_ITEM_V2 : constant Integer := 117;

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
      --  Err_V2: the error code under --acn-v2 (the same as Err except for W8)
      procedure Reject (Name : String; Bytes : OctetBuffer; Err, Err_V2 : Integer; Pos : Natural);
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

      procedure Reject (Name : String; Bytes : OctetBuffer; Err, Err_V2 : Integer; Pos : Natural) is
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
         if R.Success or else (R.ErrorCode /= Err and then R.ErrorCode /= Err_V2) or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when E : others =>
            Fail (Name & ": exception " & Ada.Exceptions.Exception_Information (E));
      end Reject;

   end Rows;

'''


def gen_c(rows):
    types = sorted({x.t for x in rows})
    out = [C_HEAD]
    for t in types:
        if any(x.reject is None and x.t == t for x in rows):
            out.append('DEFINE_CHECK(%s)\n' % t)
        if any(x.reject is not None and x.t == t for x in rows):
            out.append('DEFINE_REJECT(%s)\n' % t)
    out.append('\n')
    for n, x in enumerate(rows, 1):
        title = '%s %s' % (x.t, x.name)
        ctitle = title.replace('\\', '\\\\').replace('"', '\\"')
        out.append('/* row %d: %s */\n' % (n, title))
        out.append('static void row_%d(void)\n{\n' % n)
        out.append('    /* %s */\n' % bits_comment(x.w.b))
        out.append('    static const byte bytes[] = {%s};\n' % hexes(x))
        if x.reject is None:
            out.append('    static %s v;\n    static %s d;\n' % (x.t, x.t))
            out.append('    memset(&v, 0, sizeof v);\n')
            for s in x.cset:
                out.append('    %s\n' % s)
            out.append('    check_%s("%s", &v, bytes, %d, &d);\n' % (x.t, ctitle, len(x.w.b)))
            out.append('    /* the value decoded from bit 3, field by field */\n')
            for c in x.cchk:
                out.append('    CHECK(%s);\n' % (c.replace('v.', 'd.', 1) if c.startswith('v.') else c))
        else:
            err, _, _, pos = x.reject
            out.append('    reject_%s("%s", bytes, (int)sizeof bytes, %s, %d);\n' % (x.t, ctitle, err, pos))
        out.append('}\n\n')
    out.append('int main(int argc, char** argv)\n{\n')
    out.append('    static void (*const rows[])(void) = {%s};\n' % ', '.join('row_%d' % n for n in range(1, len(rows) + 1)))
    out.append('    const int n = (int)(sizeof rows / sizeof rows[0]);\n')
    out.append('    const int sel = argc > 1 ? atoi(argv[1]) : 0;\n')
    out.append('    if (sel < 0 || sel > n) {\n        fprintf(stderr, "row %d: no such row\\n", sel);\n        return 2;\n    }\n')
    out.append('    for (int k = 1; k <= n; k++) {\n        if (sel == 0 || sel == k) {\n            rows[k - 1]();\n        }\n    }\n')
    out.append('    printf("acn-wire 034: %s passed\\n", sel == 0 ? "all rows" : "the row");\n    return 0;\n}\n')
    return ''.join(out)


def ada_octets(x):
    o = x.w.octets()
    if len(o) == 1:
        return '(1 => 16#%02X#)' % o[0]
    return '(' + ', '.join('16#%02X#' % b for b in o) + ')'


def gen_ada(rows):
    types = sorted({x.t for x in rows})
    out = [ADA_HEAD]
    for t in types:
        out.append('   procedure Dec_%s (V : in out %s; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is\n'
                   '   begin\n      %s_ACN_Decode_aux (V, S, R);\n   end Dec_%s;\n' % (t, t, t, t))
        out.append('   package P_%s is new Rows (%s, %s_REQUIRED_BITS_FOR_ACN_ENCODING, %s_ACN_Encode_aux, Dec_%s, %s_Equal, %s_Init);\n\n'
                   % (t, t, t, t, t, t, t))
    for n, x in enumerate(rows, 1):
        title = '%s %s' % (x.t, x.name)
        aname = title.replace('"', '""')
        out.append('   --  row %d: %s\n' % (n, title))
        out.append('   procedure Row_%d is\n' % n)
        out.append('      --  %s\n' % bits_comment(x.w.b))
        out.append('      Bytes : constant OctetBuffer := %s;\n' % ada_octets(x))
        if x.reject is None:
            out.append('      V : %s := %s_Init;\n      D : %s;\n      Ok : Boolean;\n' % (x.t, x.t, x.t))
            out.append('      Name : constant String := "%s";\n' % aname)
            out.append('   begin\n')
            for s in x.aset:
                out.append('      %s\n' % s)
            out.append('      P_%s.Row (Name, V, Bytes, %d, D, Ok);\n' % (x.t, len(x.w.b)))
            out.append('      if Ok then\n')
            for c in x.achk:
                cc = ('D' + c[1:]) if c.startswith('V') else c
                cc = cc.replace(' V.', ' D.')
                out.append('         Expect (Name, %s, "%s");\n' % (cc, cc.replace('"', '""')))
            out.append('      end if;\n')
            out.append('   exception\n      when E : others =>\n         Fail (Name & ": exception " & Ada.Exceptions.Exception_Information (E));\n')
        else:
            _, aerr, aerr2, pos = x.reject
            out.append('   begin\n')
            out.append('      P_%s.Reject ("%s", Bytes, %s, %s, %d);\n' % (x.t, aname, aerr, aerr2, pos))
        out.append('   end Row_%d;\n\n' % n)
    out.append('begin\n')
    for n in range(1, len(rows) + 1):
        out.append('   if Selected = 0 or else Selected = %d then\n      Row_%d;\n   end if;\n' % (n, n))
    out.append('   if Selected > %d then\n      Fail ("no such row");\n   end if;\n' % len(rows))
    out.append('   if not Any_Failed then\n'
               '      Ada.Text_IO.Put_Line ("acn-wire 034 (Ada): rows passed");\n   end if;\n')
    out.append('end Wire_Test;\n')
    return ''.join(out)


def main():
    rows = evaluate()
    if sys.argv[1:] == ['--rows']:
        for n, x in enumerate(rows, 1):
            hx = ' '.join('%02X' % o for o in x.w.octets())
            extra = '' if x.reject is None else '  reject %s at bit %d' % (x.reject[0], x.reject[3])
            print('%2d %s\t%s\t%s (%d bits)%s' % (n, x.t, x.name, hx, len(x.w.b), extra))
        return
    d = sys.argv[1]
    open(d + '/034_wire_test.c', 'w').write(gen_c(rows))
    open(d + '/034_wire_test.adb', 'w').write(gen_ada(rows))


if __name__ == '__main__':
    main()

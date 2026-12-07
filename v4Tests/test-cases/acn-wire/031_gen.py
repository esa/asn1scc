#!/usr/bin/env python3
"""031_gen.py OUTDIR : writes acn-wire/031 (Issue 306): the grammars 031 (local fields; legacy and --acn-v2) and 031_exp
(fields exposed by a referenced header; --acn-v2 only) with their C / Ada drivers. The expected bytes come from the
reference model of the ACN IA5String class encodings below (`enc`; it reproduces the legacy C streams of the uPER,
uPER FROM, ASCII fixed / variable and null-terminated classes), not from the compiler under test. Run from
v4Tests/test-cases/acn-wire: `python3 031_gen.py .`"""
import os, sys

def nbits(n):  # GetNumberOfBitsForNonNegativeInteger
    return 0 if n <= 0 else n.bit_length()

def enc(cls, lit, mn, mx, alphabet=None, term=b'\x00'):
    out = ''
    if cls in ('uper', 'uperFrom'):
        if mn != mx: out += format(len(lit) - mn, '0%db' % nbits(mx - mn)) if nbits(mx - mn) else ''
        for ch in lit:
            out += format(ord(ch), '07b') if cls == 'uper' else format(alphabet.index(ch), '0%db' % nbits(len(alphabet) - 1))
    elif cls == 'ascii':
        if mn != mx: out += format(len(lit) - mn, '0%db' % nbits(mx - mn)) if nbits(mx - mn) else ''
        for ch in lit: out += format(ord(ch), '08b')
    elif cls == 'nullterm':
        for ch in lit: out += format(ord(ch), '08b')
        for b in term: out += format(b, '08b')
    return out

def ib(v, n): return format(v, '0%db' % n) if n else ''

# class id: (string type, field ACN properties, literal of s1, literal of s2, model class, min, max, alphabet, terminator, note)
CLASSES = [
    ("F",  'IA5String (SIZE(2)) (FROM ("abcd"))', "", "ab", "cd", "uperFrom", 2, 2, "abcd", None,
     "uPER fixed size, FROM: 2-bit indexes, W = 4 (not a multiple of 8; master's InitDet wrote 14 bits into a 2-octet buffer)"),
    ("A",  "IA5String (SIZE(2))", "encoding ASCII", "ab", "cd", "ascii", 2, 2, None, None, "ASCII fixed size: 8 bits per character"),
    ("V",  "IA5String (SIZE(1..3))", "", "ab", "cd", "uper", 1, 3, None, None, "uPER variable size: length (2 bits) + 7-bit codes"),
    ("VF", 'IA5String (SIZE(1..3)) (FROM ("abcde"))', "", "ab", "ed", "uperFrom", 1, 3, "abcde", None,
     "uPER variable size, FROM: length + 3-bit indexes"),
    ("AV", "IA5String (SIZE(1..3))", "encoding ASCII", "ab", "cd", "ascii", 1, 3, None, None, "ASCII variable size: internal length + octets"),
    ("N1", "IA5String (SIZE(1..3))", "encoding ASCII, size null-terminated", "ab", "cd", "nullterm", 1, 3, None, b"\x00",
     "null-terminated, one terminator octet 00"),
    ("N2", 'IA5String (SIZE(1..3)) (FROM ("abcde"))', "encoding ASCII, size null-terminated, termination-pattern '0D0A'H", "abc", "cde",
     "nullterm", 1, 3, None, b"\x0d\x0a", "null-terminated, two terminator octets 0D 0A"),
    ("S",  "IA5String (SIZE(2))", "", "ab", "cd", "uper", 2, 2, None, None,
     "uPER fixed size, full alphabet: 7-bit codes (master's path, bytes unchanged)"),
]

def field_bits(c, lit):
    _, _, _, _, _, mcls, mn, mx, alph, term, _ = c
    return enc(mcls, lit, mn, mx, sorted(alph) if alph else None, term or b'\x00')

def to_bytes(bits):
    bits = bits + '0' * (-len(bits) % 8)
    return [int(bits[i:i + 8], 2) for i in range(0, len(bits), 8)]

def cbytes(bs): return "(const byte[]){" + ", ".join("0x%02X" % b for b in bs) + "}"
def abytes(bs): return "(1 => 16#%02X#)" % bs[0] if len(bs) == 1 else "(" + ", ".join("16#%02X#" % b for b in bs) + ")"

# ---------------------------------------------------------------------------------------------------------- grammars
def grammar031():
    asn = ["ACN-WIRE-STRING-CLASSES DEFINITIONS AUTOMATIC TAGS ::= BEGIN"]
    acn = ["ACN-WIRE-STRING-CLASSES DEFINITIONS ::= BEGIN"]
    for c in CLASSES:
        x, styp, props, l1, l2 = c[:5]
        asn += ["    -- %s" % c[10],
                "    Str%s ::= %s" % (x, styp),
                "    Ch%s ::= CHOICE { s1 NULL, s2 INTEGER (0..3) }" % x,
                "    Top%s ::= SEQUENCE { b INTEGER (0..7), cs Ch%s, z INTEGER (0..3) }" % (x, x)]
        acn += ['    Ch%s <Str%s:s> [] { s1 [present-when s=="%s"], s2 [present-when s=="%s"] }' % (x, x, l1, l2),
                "    Top%s [] { b [], t Str%s [%s], cs <t> [], z [] }" % (x, x, props)]
    asn += ["    -- two consumers of one uPER variable-size field (--acn-v2 rows: the fallback = the first value of the first",
            "    -- consumer in declaration order, \"cd\", whose tag is 1; two consumers that disagree: 203)",
            "    StrQ ::= IA5String (SIZE(1..3))",
            "    ChQ1 ::= CHOICE { s1 NULL, s2 INTEGER (0..3) }",
            "    ChQ2 ::= CHOICE { s1 NULL, s2 INTEGER (0..3) }",
            "    TopQ ::= SEQUENCE { b INTEGER (0..7), c1 ChQ1 OPTIONAL, c2 ChQ2 OPTIONAL, z INTEGER (0..3) }",
            "END"]
    acn += ['    ChQ1 <StrQ:s> [] { s1 [present-when s=="cd"], s2 [present-when s=="ab"] }',
            '    ChQ2 <StrQ:s> [] { s1 [present-when s=="ab"], s2 [present-when s=="cd"] }',
            "    TopQ [] { b [], t StrQ [], c1 <t> [], c2 <t> [], z [] }",
            "END"]
    return "\n".join(asn) + "\n", "\n".join(acn) + "\n"

EXP = [  # (x, class index in CLASSES, choice payload widths (s1, s2), has z)
    ("E", "V", (0, 2), True),
    ("T", "S", (2, 3), False),
    ("N", "N2", (0, 2), True),
]

def cls_of(x): return next(c for c in CLASSES if c[0] == x)

def grammar031exp():
    asn = ["ACN-WIRE-STRING-EXPOSED DEFINITIONS AUTOMATIC TAGS ::= BEGIN"]
    acn = ["ACN-WIRE-STRING-EXPOSED DEFINITIONS ::= BEGIN"]
    for x, cx, (w1, w2), hasz in EXP:
        c = cls_of(cx)
        s1 = "NULL" if w1 == 0 else "INTEGER (0..%d)" % (2 ** w1 - 1)
        s2 = "INTEGER (0..%d)" % (2 ** w2 - 1)
        asn += ["    -- the field of Hd%s (%s) exposed to Top%s, its consumer OPTIONAL" % (x, c[10], x),
                "    Str%s ::= %s" % (x, c[1]),
                "    Hd%s ::= SEQUENCE { a INTEGER (0..7) }" % x,
                "    Ch%s ::= CHOICE { s1 %s, s2 %s }" % (x, s1, s2),
                "    Top%s ::= SEQUENCE { head Hd%s, cs Ch%s OPTIONAL%s }" % (x, x, x, ", z INTEGER (0..3)" if hasz else "")]
        acn += ["    Hd%s [] { a [], t Str%s [%s] }" % (x, x, c[2]),
                '    Ch%s <Str%s:s> [] { s1 [present-when s=="%s"], s2 [present-when s=="%s"] }' % (x, x, c[3], c[4]),
                "    Top%s [] { head [], cs <head.t> []%s }" % (x, ", z []" if hasz else "")]
    asn.append("END"); acn.append("END")
    return "\n".join(asn) + "\n", "\n".join(acn) + "\n"

# ---------------------------------------------------------------------------------------------------------- rows
def rows031():
    # a CHOICE selected by present-when has no index on the wire: only the alternative
    """[(type, name, v2only, c_setter, ada_setter, bits)] and rejections [(type, name, c_setter, ada_setter, pos, bits)]"""
    rows, rejects = [], []
    for c in CLASSES:
        x, l1, l2 = c[0], c[3], c[4]
        rows.append(("Top" + x, "Top%s cs s1 (\"%s\")" % (x, l1), False,
                     "v.b = 5; v.cs.kind = Ch%s_s1_PRESENT; v.z = 2;" % x,
                     "V.b := 5; V.cs := Ch%s'(kind => s1_PRESENT, s1 => 0); V.z := 2;" % x,
                     ib(5, 3) + field_bits(c, l1) + ib(2, 2)))
        rows.append(("Top" + x, "Top%s cs s2 (\"%s\")" % (x, l2), False,
                     "v.b = 6; v.cs.kind = Ch%s_s2_PRESENT; v.cs.u.s2 = 3; v.z = 1;" % x,
                     "V.b := 6; V.cs := Ch%s'(kind => s2_PRESENT, s2 => 3); V.z := 1;" % x,
                     ib(6, 3) + field_bits(c, l2) + ib(3, 2) + ib(1, 2)))
    q = cls_of("V")
    fq = lambda lit: field_bits(q, lit)
    rows.append(("TopQ", "TopQ both absent (fallback \"cd\")", True, "v.b = 5; v.z = 3;", "V.b := 5; V.Exist.c1 := 0; V.Exist.c2 := 0; V.z := 3;",
                 "00" + ib(5, 3) + fq("cd") + ib(3, 2)))
    rows.append(("TopQ", "TopQ c2 s1 (\"ab\"), c1 absent", True,
                 "v.b = 5; v.exist.c2 = 1; v.c2.kind = ChQ2_s1_PRESENT; v.z = 3;",
                 "V.b := 5; V.Exist.c1 := 0; V.Exist.c2 := 1; V.c2 := ChQ2'(kind => s1_PRESENT, s1 => 0); V.z := 3;",
                 "01" + ib(5, 3) + fq("ab") + ib(3, 2)))
    rows.append(("TopQ", "TopQ c1 s1 and c2 s2 (both \"cd\")", True,
                 "v.b = 5; v.exist.c1 = 1; v.c1.kind = ChQ1_s1_PRESENT; v.exist.c2 = 1; v.c2.kind = ChQ2_s2_PRESENT; v.c2.u.s2 = 2; v.z = 3;",
                 "V.b := 5; V.Exist.c1 := 1; V.c1 := ChQ1'(kind => s1_PRESENT, s1 => 0); V.Exist.c2 := 1; V.c2 := ChQ2'(kind => s2_PRESENT, s2 => 2); V.z := 3;",
                 "11" + ib(5, 3) + fq("cd") + ib(2, 2) + ib(3, 2)))
    # c1 s1 writes "cd" (first patch, in c1's encoder), c2 s1 wants "ab": the second patch fails after c2's body
    rejects.append(("TopQ", "TopQ c1 \"cd\" vs c2 \"ab\"",
                    "v.b = 5; v.exist.c1 = 1; v.c1.kind = ChQ1_s1_PRESENT; v.exist.c2 = 1; v.c2.kind = ChQ2_s1_PRESENT; v.z = 3;",
                    "V.b := 5; V.Exist.c1 := 1; V.c1 := ChQ1'(kind => s1_PRESENT, s1 => 0); V.Exist.c2 := 1; V.c2 := ChQ2'(kind => s1_PRESENT, s1 => 0); V.z := 3;",
                    "11" + ib(5, 3) + fq("cd")))
    return rows, rejects

def rows031exp():
    rows = []
    for x, cx, (w1, w2), hasz in EXP:
        c = cls_of(cx)
        l1, l2 = c[3], c[4]
        zc, za, zb = ("v.z = 2;", "V.z := 2;", ib(2, 2)) if hasz else ("", "", "")
        s1c = "" if w1 == 0 else "v.cs.u.s1 = 1;"
        s1a = "s1 => %s" % ("0" if w1 == 0 else "1")
        s1b = "" if w1 == 0 else ib(1, w1)
        # absent: the fallback, the first value of the (only) consumer; the fixed-size 7-bit class: spaces (C's RTL pad)
        fb = field_bits(c, "  ") if cx == "S" else field_bits(c, l1)
        rows.append(("Top" + x, "Top%s cs absent (fallback)" % x, True, "v.head.a = 5; " + zc,
                     "V.head.a := 5; V.Exist.cs := 0; " + za, "0" + ib(5, 3) + fb + zb))
        rows.append(("Top" + x, "Top%s cs s1 (\"%s\")" % (x, l1), True,
                      "v.head.a = 5; v.exist.cs = 1; v.cs.kind = Ch%s_s1_PRESENT; %s %s" % (x, s1c, zc),
                      "V.head.a := 5; V.Exist.cs := 1; V.cs := Ch%s'(kind => s1_PRESENT, %s); %s" % (x, s1a, za),
                      "1" + ib(5, 3) + field_bits(c, l1) + s1b + zb))
        rows.append(("Top" + x, "Top%s cs s2 (\"%s\")" % (x, l2), True,
                     "v.head.a = 6; v.exist.cs = 1; v.cs.kind = Ch%s_s2_PRESENT; v.cs.u.s2 = 1; %s" % (x, zc),
                     "V.head.a := 6; V.Exist.cs := 1; V.cs := Ch%s'(kind => s2_PRESENT, s2 => 1); %s" % (x, za),
                     "1" + ib(6, 3) + field_bits(c, l2) + ib(1, w2) + zb))
    return rows, []

# ---------------------------------------------------------------------------------------------------------- drivers
C_HEAD = r'''/* Checks of %(stem)s.asn1 / %(stem)s.acn (run by v4Tests/scripts/runWireTests.sh; %(modes)s; built with -DNDEBUG and
   ASan / UBSan; Issue 306). %(what)s
   The expected bytes come from a reference model of the ACN IA5String classes (not from the compiler). Each row is
   encoded from start bits 0 and 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code
   0, end bit and bytes pinned, nothing after the end; then decoded from the written octets only (TRUE, Equal, end
   bit). A rejection row: FALSE, error code 203, the stream position and every octet of the buffer pinned.
   -DWIRE_LEGACY (legacy mode) skips the --acn-v2 rows (fallback, consistency). The Ada twin %(stem)s_wire_test.adb
   checks the same rows. Generated by 031_gen.py (edit the generator, not this file). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "%(stem)s.h"

static const char* cur_name = "";
static int cur_off = -1;
static int n_failed = 0;

#ifdef WIRE_CONTINUE
#define FAIL_ROW() do { n_failed++; return; } while (0)
#else
#define FAIL_ROW() abort()
#endif

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%%s:%%d: %%s from bit %%d: check failed: %%s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            FAIL_ROW();                                                                   \
        }                                                                                 \
    } while (0)

static void shifted(const byte* in, int nBits, int off, byte* out, int nOut)
{
    memset(out, 0, (size_t)nOut);
    for (int i = 0; i < nBits; i++) {
        if (in[i / 8] & (0x80 >> (i %% 8))) {
            const int j = i + off;
            out[j / 8] |= (byte)(0x80 >> (j %% 8));
        }
    }
}

#define DEFINE_CHECK(T)                                                                   \
    static void check_##T(const char* name, const T* v, const byte* bytes, int nBits)     \
    {                                                                                     \
        static T dec;                                                                     \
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
            s.currentBit = off %% 8;                                                       \
            CHECK(T##_ACN_Encode(v, &s, &e, TRUE));                                       \
            CHECK(e == 0);                                                                \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            CHECK(memcmp(buf, exp, (size_t)used) == 0);                                   \
            for (int k = used; k < size; k++) {                                           \
                CHECK(buf[k] == 0);                                                       \
            }                                                                             \
            BitStream_AttachBuffer(&s, buf, used);                                        \
            s.currentByte = off / 8;                                                      \
            s.currentBit = off %% 8;                                                       \
            memset(&dec, 0, sizeof dec);                                                  \
            e = 77;                                                                       \
            CHECK(T##_ACN_Decode(&dec, &s, &e));                                          \
            CHECK(e == 0);                                                                \
            CHECK(T##_Equal(v, &dec));                                                    \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            free(buf);                                                                    \
        }                                                                                 \
    }

#define DEFINE_REJECT(T)                                                                  \
    static void reject_##T(const char* name, const T* v, const byte* bytes, int pos)      \
    {                                                                                     \
        byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                    \
        byte exp[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                    \
        BitStream s;                                                                      \
        int e = 0;                                                                        \
        cur_name = name;                                                                  \
        cur_off = 0;                                                                      \
        memset(buf, 0, sizeof buf);                                                       \
        shifted(bytes, pos, 0, exp, (int)sizeof exp);                                     \
        BitStream_Init(&s, buf, (long)sizeof buf);                                        \
        CHECK(!T##_ACN_Encode(v, &s, &e, TRUE));                                          \
        CHECK(e == ERR_ACN_DET_CONSISTENCY_MISMATCH);                                     \
        CHECK(s.currentByte * 8 + s.currentBit == pos);                                   \
        CHECK(memcmp(buf, exp, sizeof buf) == 0);                                         \
    }

'''

def c_driver(stem, modes, what, rows, rejects):
    types = []
    for r in rows + rejects:
        if r[0] not in types: types.append(r[0])
    out = [C_HEAD % {"stem": stem, "modes": modes, "what": what}]
    for t in types:
        allv2 = all(r[2] for r in rows if r[0] == t)
        if allv2: out.append("#ifndef WIRE_LEGACY\n")
        if any(r[0] == t for r in rows): out.append("DEFINE_CHECK(%s)\n" % t)
        if any(r[0] == t for r in rejects): out.append("DEFINE_REJECT(%s)\n" % t)
        if allv2: out.append("#endif\n")
    out.append("\nint main(void)\n{\n")
    for t in types:
        allv2 = all(r[2] for r in rows if r[0] == t)
        if allv2: out.append("#ifndef WIRE_LEGACY\n")
        out.append("    {\n        static %s v;\n" % t)
        for r in rows:
            if r[0] != t: continue
            _, name, v2only, cset, _, bits = r
            bs = to_bytes(bits)
            if v2only: out.append("#ifndef WIRE_LEGACY\n")
            out.append("        memset(&v, 0, sizeof v);\n        %s\n" % cset)
            out.append("        /* %s */\n" % " ".join(bits[i:i + 8] for i in range(0, len(bits), 8)))
            out.append('        check_%s("%s", &v, %s, %d);\n' % (t, name.replace('"', '\\"'), cbytes(bs), len(bits)))
            if v2only: out.append("#endif\n")
        for r in rejects:
            if r[0] != t: continue
            _, name, cset, _, bits = r
            out.append("#ifndef WIRE_LEGACY\n        memset(&v, 0, sizeof v);\n        %s\n" % cset)
            out.append("        /* %s */\n" % " ".join(bits[i:i + 8] for i in range(0, len(bits), 8)))
            out.append('        reject_%s("%s", &v, %s, %d);\n#endif\n' % (t, name.replace('"', '\\"'), cbytes(to_bytes(bits)), len(bits)))
        out.append("    }\n")
        if allv2: out.append("#endif\n")
    out.append('    if (n_failed != 0) {\n        printf("acn-wire %s: %%d rows failed\\n", n_failed);\n        return 1;\n    }\n' % stem)
    out.append('    printf("acn-wire %s: all rows passed\\n");\n    return 0;\n}\n' % stem)
    return "".join(out)

ADA_HEAD = '''--  Checks of %(stem)s.asn1 / %(stem)s.acn in Ada (run by v4Tests/scripts/runWireTests.sh, with and without -gnata;
--  Issue 306): the rows of %(stem)s_wire_test.c (expected bytes from a reference model of the ACN IA5String classes).
--  Each row is encoded from bits 0 and 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end
--  bit and bytes pinned, nothing after the end; decoded from the written octets only (Equal, end bit). A rejection
--  row: failure, error code 203, the stream position and every octet. Argument "legacy": the --acn-v2 rows are skipped.
--  Generated by 031_gen.py (edit the generator, not this file).
with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with %(pkg)s; use %(pkg)s;
procedure Wire_Test is

   Legacy : constant Boolean :=
     Ada.Command_Line.Argument_Count > 0 and then Ada.Command_Line.Argument (1) = "legacy";

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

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
      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural);
      procedure Reject (Name : String; V : T; Bytes : OctetBuffer; Pos : Natural);
   end Rows;

   package body Rows is

      procedure Row1 (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         D : T := Init;
         R : ASN1_RESULT;
         Ctx : constant String := Name & " from bit" & Natural'Image (Off);
      begin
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
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= End_Bit then
            Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when E : others =>
            Fail (Ctx & ": exception " & Ada.Exceptions.Exception_Information (E));
      end Row1;

      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural) is
      begin
         Row1 (Name, V, 0, Bytes, N_Bits);
         Row1 (Name, V, 3, Shifted (Bytes, N_Bits, 3), N_Bits + 3);
      end Row;

      procedure Reject (Name : String; V : T; Bytes : OctetBuffer; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8);
         R : ASN1_RESULT;
         E : constant OctetBuffer := Shifted (Bytes, Pos, 0);
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= ERR_ACN_DET_CONSISTENCY_MISMATCH or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if S.Buffer (1 .. E'Length) /= E or else (for some K in E'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Name & ": bytes written before the rejection");
         end if;
      exception
         when E : others =>
            Fail (Name & ": exception " & Ada.Exceptions.Exception_Information (E));
      end Reject;

   end Rows;

'''

def ada_driver(stem, pkg, rows, rejects):
    types = []
    for r in rows + rejects:
        if r[0] not in types: types.append(r[0])
    out = [ADA_HEAD % {"stem": stem, "pkg": pkg}]
    for t in types:
        out.append("   procedure Dec_%s (V : in out %s; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is\n"
                   "   begin\n      %s_ACN_Decode_aux (V, S, R);\n   end Dec_%s;\n" % (t, t, t, t))
        out.append("   package P_%s is new Rows (%s, %s_REQUIRED_BITS_FOR_ACN_ENCODING, %s_ACN_Encode_aux, Dec_%s, %s_Equal, %s_Init);\n\n"
                   % (t, t, t, t, t, t, t))
    for t in types:
        out.append("   procedure Check_%s is\n      V : %s;\n   begin\n" % (t, t))
        for r in rows:
            if r[0] != t: continue
            _, name, v2only, _, aset, bits = r
            ind = "      "
            if v2only: out.append("      if not Legacy then\n"); ind = "         "
            out.append("%sV := %s_Init;\n%s%s\n" % (ind, t, ind, aset))
            out.append('%sP_%s.Row ("%s", V, %s, %d);\n' % (ind, t, name.replace('"', '""'), abytes(to_bytes(bits)), len(bits)))
            if v2only: out.append("      end if;\n")
        for r in rejects:
            if r[0] != t: continue
            _, name, _, aset, bits = r
            out.append("      if not Legacy then\n         V := %s_Init;\n         %s\n" % (t, aset))
            out.append('         P_%s.Reject ("%s", V, %s, %d);\n      end if;\n' % (t, name.replace('"', '""'), abytes(to_bytes(bits)), len(bits)))
        out.append("   end Check_%s;\n\n" % t)
    out.append("begin\n")
    for t in types:
        out.append("   Check_%s;\n" % t)
    out.append('   Ada.Text_IO.Put_Line ("acn-wire %s (Ada) done");\nend Wire_Test;\n' % stem)
    return "".join(out)

def main():
    o = sys.argv[1]
    a, b = grammar031()
    open(os.path.join(o, "031.asn1"), "w").write(
        "-- Issue 306 (acn-wire 031, runWireTests.sh): --acn-v2 IA5String determinants of every encoding class, written\n"
        "-- from the encodings of their values. Generated by 031_gen.py (rows from a reference model of the classes).\n" + a)
    open(os.path.join(o, "031.acn"), "w").write(b)
    a, b = grammar031exp()
    open(os.path.join(o, "031_exp.asn1"), "w").write(
        "-- Issue 306 (acn-wire 031, --acn-v2 only: legacy rejects a field that determines a component outside its type):\n"
        "-- IA5String fields exposed by a referenced header; with the consumer absent the fallback writes the first value of\n"
        "-- the first consumer (the uPER fixed-size class with the full alphabet: spaces, as C always wrote).\n" + a)
    open(os.path.join(o, "031_exp.acn"), "w").write(b)
    r, j = rows031()
    open(os.path.join(o, "031_wire_test.c"), "w").write(c_driver("031", "legacy and --acn-v2",
        "Every encoding class of an IA5String ACN field used as a present-when determinant (TopF ... TopS: one class per type,\n"
        "   the field starting mid-byte), and two consumers of one field (TopQ, --acn-v2 rows: with both absent the field\n"
        "   takes the first value of the first consumer in declaration order; two consumers that disagree: 203).", r, j))
    open(os.path.join(o, "031_wire_test.adb"), "w").write(ada_driver("031", "acn_wire_string_classes", r, j))
    r, j = rows031exp()
    open(os.path.join(o, "031_exp_wire_test.c"), "w").write(c_driver("031_exp", "--acn-v2 only",
        "IA5String fields exposed by a referenced header (TopE uPER variable size, TopT uPER fixed size with the full\n"
        "   alphabet, TopN null-terminated with two terminator octets), each consumer OPTIONAL: with the consumer absent the\n"
        "   field takes its fallback.", r, j))
    open(os.path.join(o, "031_exp_wire_test.adb"), "w").write(ada_driver("031_exp", "acn_wire_string_exposed", r, j))
    print("written")

if __name__ == "__main__":
    main()

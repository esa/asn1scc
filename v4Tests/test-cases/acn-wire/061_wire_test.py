# The rows of 061_wire_test.c for the Python backend, uPER and legacy ACN (cycle py1; run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 061_wire_test.py <output directory of asn1scc -python> <061_expected.txt>. Standard library only.
# The bytes are decoded, compared with the value of 061_values.asn1 and encoded again. Then: a component built with the class of the
# base type is encoded like the site's; which components are a call of their class and which are encoded in place.
import inspect
import sys
from enum import Enum

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_PY_SITES as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder, Asn1Exception, UPERDecoder, UPEREncoder  # noqa: E402

CODEC = {"UPER": (UPERDecoder, UPEREncoder, "decode_uper", "encode_uper", "REQUIRED_BYTES_FOR_ENCODING"),
         "ACN": (ACNDecoder, ACNEncoder, "decode_acn", "encode_acn", "REQUIRED_BYTES_FOR_ACN_ENCODING")}

# value -> its type and its leaves (OCTET / BIT / IA5 strings as hexadecimal octets, no leaf for a NULL)
LEAVES = {
    "s1a": ("S1", [2, True]),
    "s2a": ("S2", ["AABB", "A0", "616263", 1, 2, 3, True]),
    "s2b": ("S2", ["", "80", "61", True]),
    "s3a": ("S3", ["e2", 2, True, 3, True]),
    "s3b": ("S3", ["e1", 1, True, True]),
    "s4a": ("S4", [2, "AABB", True]),
    "s5a": ("S5", [9, 10, 2, 5, True, "AABB", 7, True]),
    "a1a": ("A1", [9, 10, "e4", 5, True]),
    "a1b": ("A1", [9, 10, "e1", True]),
    "a2a": ("A2", [9, True, 5, "6162", True]),
    "a2b": ("A2", [9, True, "616263", True]),
    "a3a": ("A3", [1.5, True, True]),
    "a4a": ("A4", ["e2", "e5", 9, True, 1, 9, True, True]),
    "a5a": ("A5", ["e4"]),
    "a5b": ("A5", [9, True]),
    "a5c": ("A5", [9]),
    "a5d": ("A5", [2]),
    "w1a": ("W1", [9, True, 5, 2, True]),
    "w2a": ("W2", [True, "6162", 1, 2, True]),
    "w2b": ("W2", [True, "63", 3, True]),
    "x1a": ("X1", ["AABB", 1, 2, 3, True]),
    "x2a": ("X2", [7, True]),
    "x2b": ("X2", [True, True]),
    "x3a": ("X3", [7, True]),
    "x3b": ("X3", [True, True]),
    "c1a": ("C1", [9, True, 5, True]),
    "c2a": ("C2", [9, 1, True, 2, 3, True]),
    "c3a": ("C3", [9, True, True]),
    "i1a": ("I1", ["l3", "AABB", "616263", 1, 2, 9, "l2", True]),
    "i2a": ("I2", ["l2", 9, True, True, "6162", "A0", True]),
    "ex1": ("E1x", [9, True]),
    "ex2": ("E1x", [20, True]),
    "n1a": ("N1", [9, 1, True, True]),
    "n2a": ("N2", [1, True, 9, True]),
    "n2b": ("N2", [1, 9, False, True]),
    "n3a": ("N3", ["AA", "BBCC", "DDEEFF"]),
    "n4a": ("N4", [9, 1, 2, True]),
    "n4b": ("N4", [9, 1, 3, True]),
    "n5a": ("N5", ["AABB", 1, "CCDDEE"]),
    "n6a": ("N6", [1, 2, "AA"]),
    "n6b": ("N6", [1, "BB", 3]),
    "h1a": ("H", ["AABB", 1]),
    "t1a": ("Two", ["AA"]),
    "n7a": ("N7", [1, True, True]),
    "c4a": ("C4", ["AABB", True]),
    "n8a": ("N8", [1, 2, "AA", 3, True]),
    "n9a": ("N9", [9, True]),
    "x4a": ("X4", ["AABB", 1, True]),
    "a6a": ("A6", ["6162", "6364", "656667", "68", True]),
    "a7a": ("A7", [2, True]),
    "a8a": ("A8", [2, True]),
    "x6a": ("X6", [True, True]),
    "x6b": ("X6", [7, 3, True]),
    "s6a": ("S6", ["AABB", "A5", 1, 2, True]),
    "s7a": ("S7", ["4142", True]),
    "s8a": ("S8", ["AABB", "A0", True, False, True, "616263", True]),
    "s9a": ("S9", [5, 5, 5, True]),
    "x7a": ("X7", ["AABB", 3, True]),
    "x8a": ("X8", [3, "AABB", "CC", True]),
    "x9a": ("X9", [7, True]),
    "x9b": ("X9", [True, True]),
    "q1a": ("N10", ["e2", 3, 4, "AABB", 5, True]),
    "q1b": ("N10", ["e4", 1, True, "", True]),
    "x5a": ("X5", ["AABB", 1, True]),
}
OCTETS = {"ASN1SCC_Bo", "ASN1SCC_Bb2", "ASN1SCC_Bis", "ASN1SCC_Al", "ASN1SCC_Fs", "ASN1SCC_Os", "ASN1SCC_Bs", "ASN1SCC_Is", "ASN1SCC_LOs", "ASN1SCC_LBs", "ASN1SCC_LIs"}


def leaves(v):
    names = [c.__name__ for c in type(v).__mro__]
    if v is None or "NullType" in names:
        return []
    if isinstance(v, bool) or "Asn1Boolean" in names:
        return [bool(v)]
    if isinstance(v, (int, float)):
        return [v]
    if isinstance(getattr(v, "kind", None), Enum):
        return leaves(v.data)
    if isinstance(getattr(v, "val", None), Enum):
        return [v.val.name]
    if isinstance(getattr(v, "arr", None), (list, bytes, bytearray)):
        count = getattr(v, "n_count", len(v.arr))
        if len(v.arr) not in (count, (count + 7) // 8):     # (a BIT STRING counts bits)
            return ["n_count", count]
        if OCTETS & set(names) or type(v).__name__.endswith(("_o", "_c", "_s")):
            return [bytes(v.arr).rstrip(b"\0").hex().upper()]
        return [leaf for x in v.arr for leaf in leaves(x)]
    return [leaf for f in v.__dataclass_fields__ for leaf in leaves(getattr(v, f))]


failures = 0


def fail(*what):
    global failures
    failures += 1
    print("FAILED", *what)


def encoded(value, enc):
    _, encoder, _, method, size = CODEC[enc]
    codec = encoder.of_size(getattr(type(value).EncodeConstants, size))
    getattr(value, method)(codec)
    return codec.bit_index, codec.get_bitstream_buffer()[:(codec.bit_index + 7) // 8].hex().upper()


rows = [line.split() for line in open(sys.argv[2], encoding="ascii")]
if sorted({r[0] for r in rows}) != sorted(LEAVES) or len(rows) != 2 * len(LEAVES):
    fail("the rows of", sys.argv[2])
for name, enc, bits, octets in rows:
    typ, want = LEAVES[name]
    try:
        codec = CODEC[enc][0].from_buffer(bytearray(bytes.fromhex(octets)))
        value = getattr(getattr(T, "ASN1SCC_" + typ), CODEC[enc][2])(codec)
        if leaves(value) != want or codec.bit_index != int(bits):
            fail(name, enc, "decoded", leaves(value), codec.bit_index, "bits, expected", want, bits)
        if encoded(value, enc) != (int(bits), octets):
            fail(name, enc, "encoded", encoded(value, enc), "expected", bits, octets)
        if len(octets) > 2:                 # one octet less: an error of the decoder, whatever class the body is printed in
            try:
                getattr(getattr(T, "ASN1SCC_" + typ), CODEC[enc][2])(CODEC[enc][0].from_buffer(bytearray(bytes.fromhex(octets[:-2]))))
                fail(name, enc, "accepted without its last octet")
            except Asn1Exception:
                pass
    except Exception as ex:  # report every row, then fail
        fail(name, enc, type(ex).__name__, ex)

# the class of the site decides the encoding, not the class of the value
want = {(r[0], r[1]): (int(r[2]), r[3]) for r in rows}
for name, value in (("s1a", T.ASN1SCC_S1(T.ASN1SCC_Base(2), True)),
                    ("a7a", T.ASN1SCC_A7(T.ASN1SCC_Base(2), True)),
                    ("a8a", T.ASN1SCC_A8(T.ASN1SCC_Base(2), True)),
                    ("s4a", T.ASN1SCC_S4(T.ASN1SCC_Base(2), T.ASN1SCC_Os(2, [0xAA, 0xBB]), True))):
    for enc in CODEC:
        if encoded(value, enc) != want[name, enc]:
            fail(name, enc, "built with the base class:", encoded(value, enc), "expected", want[name, enc])

# <type>.<component>: "call" = a call of the method of its class, "body" = encoded in place (uPER, ACN): the arms of
# LangGeneric_python.isEncodedInPlace. A call where the class is right keeps the methods small (F4 of the review of py1).
HOW = {
    "S5.a": ("call", "call"),       # the type itself
    "S5.b": ("call", "call"),       # an alias that adds nothing (its body is a call, as in C)
    "S5.c": ("call", "call"),       # the class of the named type has the constraint
    "S5.d": ("call", "call"),
    "S5.e": ("call", "body"),       # with ACN arguments
    "X7.p": ("call", "body"),       # with ACN arguments and an ACN specification
    "S4.c": ("call", "call"),       # a class of its own
    "C2.l": ("call", "call"),
    "S1.c": ("call", "call"),       # a constrained use of an alias: a class of its own
    "S3.q": ("call", "body"),       # (the constraint is not visible in uPER: the body is a call, as in C)
    "A1.a": ("call", "body"),       # an ACN specification at the site
    "A1.b": ("call", "body"),       # an ACN specification on the alias
    "A2.q": ("call", "body"),
    "N1.a": ("call", "body"),       # a constraint at the site
    "C1.c": ("body", "body"),       # CONTAINING
    "C2.c": ("call", "call"),       # the method of Box, not the one of the contents
    "X1.h": ("call", "body"),       # reads a field of the enclosing type
}
for site, expected in HOW.items():
    typ, comp = site.split(".")
    for enc, how in zip(("UPER", "ACN"), expected):
        _, _, decode, encode, _ = CODEC[enc]
        cls = getattr(T, "ASN1SCC_" + typ)
        call = (f".{encode}(self.{comp}, codec" in inspect.getsource(getattr(cls, encode)),
                f"instance_{typ}_{comp}_ = " in inspect.getsource(getattr(cls, decode))
                and any(f"instance_{typ}_{comp}_ = " in line and f".{decode}(codec" in line
                        for line in inspect.getsource(getattr(cls, decode)).splitlines()))
        if call != (how == "call",) * 2:
            fail(site, enc, "is not a", how, call)
if failures:
    sys.exit(1)
print("061 wire rows (Python) OK")

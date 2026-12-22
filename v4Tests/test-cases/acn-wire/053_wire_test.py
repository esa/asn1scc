# The rows of 053_wire_test.c for the Python backend, legacy ACN (cycle ch1, code review r1, R1; run by
# v4Tests/scripts/runWireTests.sh). Usage: python3 -I 053_wire_test.py <output directory of asn1scc -python>
# An ACN-inserted field whose type is imported from another module is encoded like a component of the type (the classes of the
# imported string and ENUMERATED types are named with their module). The rows with an OCTET STRING in a SEQUENCE of its own
# (PA) and Y3 (the component of an alias with a size of its own is encoded with the size of the next type) are left out, see
# 052_wire_test.py for these older defects; of the ENUMERATED rows only the field and the component are compared (a CHOICE type
# with a determinant and no parameter is encoded with an index and its decoder does not declare its argument, an older
# defect of this backend). Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_IMPORTED_FIELD as T, ACN_WIRE_IMP_TYPES as B  # noqa: E402
from asn1pylib.asn1python import ACNEncoder  # noqa: E402

OCT = "10101010 "


def p(name):
    return getattr(T, "ASN1SCC_" + name)


def b(name):
    return getattr(B, "ASN1SCC_" + name)


def data(typ, comp, bits):
    codec = p(typ)
    return codec(pre=True, c=codec.__dataclass_fields__["c"].default_factory(comp), data=p("Oct")(2, [0xAA] * 2)), bits + 2 * OCT


def alt(typ, comp, sel, which, bits):
    kind = getattr(p(sel + "InUse"), sel + "_" + which)
    return p(typ)(pre=True, c=comp, alt=p(sel)(kind=kind, data=p(sel + "_" + which)(0xAA))), bits + OCT


ROWS = [
    data("U", 2, "1 0000000 00000010 00000010"),
    data("V", 2, "1 00000010 00000010"),
    data("Y", 2, "1 0000000 00000010 00000010"),
    data("Y2", 2, "1 00000010 00000010"),
    data("G", 2, "1 00000010 00000010"),
    data("KA", 2, "1 10 10"),
    data("F", 2, "1 00000010 00000010"),
    alt("EA", b("E")(b("E_Enum").e2), "Sel", "e2", "1 00000111 00000111"),
    alt("EO", b("E")(b("E_Enum").e2), "Sel", "e2", "1 0000000 00000111 00000111"),
    alt("SA", b("S")([0x62, 0x62]), "SelS", "cb", "1 01100010 01100010 01100010 01100010"),
    alt("NA", b("N")([0x32, 0x32]), "SelS", "cb", "1 0011 0011 0011 0011"),
]
failures = 0
for v, bits in ROWS:
    want = bits.replace(" ", "")
    enc = ACNEncoder.of_size(type(v).EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING)
    v.encode_acn(enc)
    n = enc.bit_index
    got = "".join(f"{o:08b}" for o in enc.get_bitstream_buffer())[:n]
    if type(v).__name__ in ("ASN1SCC_EA", "ASN1SCC_EO"):
        if not got.startswith(want[:-8]):
            failures += 1
            print(f"FAILED {type(v).__name__}: {got}, expected {want[:-8]} ...")
        continue
    back = type(v).decode_acn(enc.get_decoder())
    if got != want or n > type(v).EncodeConstants.REQUIRED_BITS_FOR_ACN_ENCODING or back != v:
        failures += 1
        print(f"FAILED {type(v).__name__}: {got}, expected {want}; decoded {back}")
if failures:
    sys.exit(1)
print("053 wire rows (Python) OK")

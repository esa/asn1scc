# The rows of 052_wire_test.c for the Python backend, legacy ACN (q/issues.md Issues 190 / 356, cycle ch1; run by
# v4Tests/scripts/runWireTests.sh). Usage: python3 -I 052_wire_test.py <output directory of asn1scc -python>
# An ACN-inserted field is encoded with the constraints of its whole reference chain, a string field too (before, the
# codec of the class of the chain's last type encoded it, whatever the field's own SIZE and ACN properties): the value is
# encoded into a buffer of REQUIRED_BYTES_FOR_ACN_ENCODING, the bits compared with the hand-written ones, and decoded
# back. Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_CHAIN_CONS as T  # noqa: E402
from asn1pylib.asn1python import ACNEncoder  # noqa: E402

OCT = "10101010 "
# type, component c, the component with the size / CHOICE, number of octets AA / alternative (= AA), bits
ROWS = [
    ("A1", 3, "data", 2, "10 11" + OCT + OCT),
    ("A1", 1, "data", 0, "00 01"),
    ("A1", 0, "data", 3, "11 00" + OCT + OCT + OCT),
    ("A2", 2, "data", 1, "0 1" + OCT),
    ("A2", 1, "data", 2, "1 0" + OCT + OCT),
    ("A3", 3, "data", 2, "10 11" + OCT + OCT),
    ("A4", 3, "data", 2, "00000010 00000011" + OCT + OCT),
    ("A5", 3, "data", 2, "00000010 00000011" + OCT + OCT),
    ("A6", 3, "data", 2, "00000010 00000011" + OCT + OCT),
    ("A7", 3, "data", 2, "10 11" + OCT + OCT),
    ("A8", 3, "data", 2, "0 10 0 11" + OCT + OCT),
    ("AB", 3, "data", 2, "10 11" + OCT + OCT),
    ("AC", 3, "data", 2, "10 11" + OCT + OCT),
    ("AX", 3, "data", 2, "0 10 0 11" + OCT + OCT),
    ("AX", 3, "data", 7, "1 00000001 00000111 0 11" + 7 * OCT),
    ("AG", 1, "data", 6, "110 001" + OCT + OCT + OCT + OCT + OCT + OCT),
    ("AH", 3, "data", 9, "1001 0011" + 9 * OCT),
    ("AI", 3, "data", 2, "0001 0010" + 2 * OCT),
    ("L1", 2, "data", 3, "1 0" + OCT + OCT + OCT),
    ("L2", 0, "data", 1, "1 0" + OCT),
    ("S1", "bb", "alt", "cb", "1100010 1100010 1100010 1100010" + OCT),
    ("S1", "xy", "alt", "ca", "1100001 1100001 1111000 1111001" + OCT),
    ("S2", "bb", "alt", "cb", "01100010 01100010 01100010 01100010" + OCT),
    ("S3", "22", "alt", "cb", "0011 0011 0011 0011" + OCT),
    ("S3", " 9", "alt", "ca", "0010 0010 0000 1010" + OCT),
    ("S4", "bbb", "alt", "cb", "010 1100010 1100010 1100010 010 1100010 1100010 1100010" + OCT),
    ("S4", "z", "alt", "ca", "010 1100001 1100001 1100001 000 1111010" + OCT),
    ("S5", "z", "alt", "cb", "01100010 01100010 01100010 00000000 01111010 00000000" + OCT),
    ("S6", "22", "alt", "cb", "0011 0011 0011 0011" + OCT),
    ("D1", 3, "h.data", 2, "10 11" + OCT + OCT),
    ("D2", 3, "h.data", 2, "10 11" + OCT + OCT),
    ("D3", 3, "h.data", 2, "00000010 00000011" + OCT + OCT),
    ("D6", "bb", "h.alt", "cb", "1100010 1100010 1100010 1100010" + OCT),
    ("D7", "22", "h.alt", "cb", "0011 0011 0011 0011" + OCT),
]


def new(name, *args, **kw):
    return getattr(T, "ASN1SCC_" + name)(*args, **kw)


def value(typ, c, path, what):
    names = path.split(".")
    holder = {"D1": "H03", "D2": "H03", "D3": "H0255", "D6": "HS", "D7": "HS"}.get(typ, typ)
    if isinstance(what, int):
        data = "Pl" if typ == "AB" else holder + "_data"
        inner = new(data, what, [0xAA] * what)
    else:
        inner = new("Sel", kind=getattr(T.ASN1SCC_SelInUse, "Sel_" + what), data=new("Sel_" + what, 0xAA))
    if len(names) == 2:
        inner = new(holder, **{names[1]: inner})
    codec = getattr(T, "ASN1SCC_" + typ)
    ctype = codec.__dataclass_fields__["c"].default_factory
    return codec(**{"c": ctype([ord(x) for x in c]) if isinstance(c, str) else ctype(c), names[0]: inner})


failures = 0
for typ, c, path, what, bits in ROWS:
    want = bits.replace(" ", "")
    v = value(typ, c, path, what)
    enc = ACNEncoder.of_size(type(v).EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING)
    v.encode_acn(enc)
    n = enc.bit_index
    got = "".join(f"{b:08b}" for b in enc.get_bitstream_buffer())[:n]
    back = type(v).decode_acn(enc.get_decoder())
    if got != want or n > type(v).EncodeConstants.REQUIRED_BITS_FOR_ACN_ENCODING or back != v:
        failures += 1
        print(f"FAILED {typ} {c!r} {what!r}: {got}, expected {want}; decoded {back}")
if failures:
    sys.exit(1)
print("052 wire rows (Python) OK")

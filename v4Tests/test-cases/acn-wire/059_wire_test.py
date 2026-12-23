# Rows of 059_wire_test.c for the Python backend, legacy ACN (run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 059_wire_test.py <output directory of asn1scc -python>. Standard library only.
# Without A9 and B6 (the Python backend ignores the ACN of a component whose type is a type assignment, for an ordinary type too)
# and D4 (it writes the constraint (TRUE) as `== true`).
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_PARAMS as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder  # noqa: E402

# type, largest encoding, bits, bytes, one component and its value: the bytes are decoded and encoded again
ROWS = [
    ("A1", 16, 16, "0500", "v", 5),
    ("A2", 16, 16, "0500", "v", 5),
    ("A5", 10, 10, "82C0", "v.a", 5),
    ("A6", 17, 17, "050080", "x", 5),
    ("A7", 16, 16, "0500", "v", 5),
    ("A8", 16, 16, "0500", "t", 5),
    ("B1", 32, 32, "05000000", "v", 5),
    ("B2", 5, 4, "30", "v.a", 3),
    ("B4", 8, 8, "05", "v", 5),
    ("B5", 23, 19, "030080", "w.arr", [True, False, False]),
    ("C1", 16, 16, "0300", "v", 3),
    ("C3", 16, 16, "0300", "v", 3),
    ("C4", 16, 16, "0300", "v", 3),
    ("C5", 8, 8, "03", "v", 3),
    ("C6", 15, 11, "0380", "w.arr", [True, False, False]),
    ("D2", 32, 32, "05000000", "v", 5),
    ("D3", 33, 33, "0500000080", "x", 5),
    ("D5", 18, 18, "828040", "v", 5),
    ("F2", 16, 16, "0500", "c.v", 5),
]

failures = 0
for typ, largest, bits, hexa, path, value in ROWS:
    cls = getattr(T, "ASN1SCC_" + typ)
    dec = ACNDecoder.from_buffer(bytearray(bytes.fromhex(hexa)))
    back = cls.decode_acn(dec)
    got = back
    for name in path.split("."):
        got = getattr(got, name)
    enc = ACNEncoder.of_size(cls.EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING)
    back.encode_acn(enc)
    again = enc.get_bitstream_buffer()[:(enc.bit_index + 7) // 8].hex().upper()
    if (got != value or again != hexa or enc.bit_index != bits or dec.bit_index != bits
            or cls.EncodeConstants.REQUIRED_BITS_FOR_ACN_ENCODING != largest):
        failures += 1
        print(f"FAILED {typ} {hexa}: {got}, {again}, {enc.bit_index} / {dec.bit_index} bits, "
              f"largest {cls.EncodeConstants.REQUIRED_BITS_FOR_ACN_ENCODING}")
if failures:
    sys.exit(1)
print("059 wire rows (Python) OK")

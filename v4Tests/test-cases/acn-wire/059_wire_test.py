# The rows of 059_wire_test.c for the Python backend, legacy ACN (run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 059_wire_test.py <output directory of asn1scc -python>. Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_PARAMS as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder  # noqa: E402

# type, largest encoding, bits, bytes, one component and its value: the bytes are decoded and encoded again
ROWS = [
    ("A1", 16, 16, "0500", "v", 5),
    ("A2", 16, 16, "0500", "v", 5),
    ("A3", 32, 32, "05000600", "arr", [5, 6]),
    ("A4", 17, 17, "028000", "data", 5),
    ("A5", 10, 10, "82C0", "v.a", 5),
    ("A6", 17, 17, "050080", "x", 5),
    ("A7", 16, 16, "0500", "v", 5),
    ("A8", 16, 16, "0500", "t", 5),
    ("A9", 16, 16, "0005", "v.t", 5),
    ("B1", 32, 32, "05000000", "v", 5),
    ("B2", 5, 4, "30", "v.a", 3),
    ("B3", 8, 8, "07", "v.val", 7),
    ("B4", 8, 8, "05", "v", 5),
    ("B5", 23, 19, "030080", "w.arr", [True, False, False]),
    ("B6", 32, 32, "05000000", "v", 5),
    ("B7", 39, 35, "0300000080", "w.arr", [True, False, False]),
    ("C1", 16, 16, "0300", "v", 3),
    ("C2", 16, 16, "0300", "real", 3),
    ("C3", 16, 16, "0300", "v", 3),
    ("C4", 16, 16, "0300", "v", 3),
    ("C5", 8, 8, "03", "v", 3),
    ("C6", 15, 11, "0380", "w.arr", [True, False, False]),
    ("C7", 5, 4, "30", "v.a", 3),
    ("C8", 16, 16, "0003", "v", 3),
    ("C9", 16, 16, "0003", "v", 3),
    ("D1", 32, 32, "05000000", "real", 5),
    ("D2", 32, 32, "05000000", "v", 5),
    ("D3", 33, 33, "0500000080", "x", 5),
    ("D4", 17, 17, "050080", "v.x", 5),
    ("D5", 18, 18, "828040", "v", 5),
    ("D6", 5, 4, "30", "r.a", 3),
    ("D7", 64, 64, "0500000006000000", "arr", [5, 6]),
    ("D8", 33, 33, "0280000000", "data", 5),
    ("D9", 16, 16, "0300", "v.v", 3),
    ("D10", 32, 32, "03000200", "v.arr", [3, 2]),
    ("D11", 32, 32, "03000200", "v.arr", [3, 2]),
    ("F1", 16, 16, "0500", "c", 5),
    ("F2", 16, 16, "0500", "c.v", 5),
    ("F4", 2417, 33, "0100817F80", "c.v.arr", [1, 2]),
    ("F5", 4, 4, "B0", "b", True),
    ("F6", 64, 24, "02AABB", "q.arr", [0xAA, 0xBB]),
    ("F7", 64, 64, "3F8000003F800000", "r2", 1.0),
    ("F8", 72, 32, "0280AABB", "q.arr", [0xAA, 0xBB]),
    ("G1", 11, 11, "00A0", "p.v.data", 5),
    ("G2", 19, 17, "000180", "s.v.data", True),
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

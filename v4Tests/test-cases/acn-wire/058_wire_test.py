# The rows of 058_wire_test.c for the Python backend, legacy ACN (run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 058_wire_test.py <output directory of asn1scc -python>
# Without the rows of the size field (TO). Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_BCD_ZERO as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder  # noqa: E402

# type, a, bits, bytes, encoded too (else: decoded only, the value 0 without a digit)
ROWS = [
    ("TN", 0, 16, "0FAB", True),
    ("TN", 1, 16, "1FAB", True),
    ("TN", 9, 16, "9FAB", True),
    ("TN", 10, 20, "10FAB0", True),
    ("TZ", 0, 16, "0FAB", True),
    ("TE", 0, 16, "0FAB", True),
    ("TE", 1, 16, "1FAB", True),
    ("TE", 10, 20, "10FAB0", True),
    ("TU", 0, 24, "3000AB", True),
    ("TS", 0, 32, "2B3000AB", True),
    ("TN", 0, 12, "FAB0", False),
    ("TZ", 0, 12, "FAB0", False),
    ("TE", 0, 12, "FAB0", False),
]

failures = 0
for typ, a, bits, hexa, encoded in ROWS:
    cls = getattr(T, "ASN1SCC_" + typ)
    ctype = cls.__dataclass_fields__["a"].default_factory
    v = cls(a=ctype(T.ASN1SCC_Eb_Enum(a) if typ == "TE" else a), z=T.ASN1SCC_TN_z(0xAB))
    got, n = hexa, bits
    if encoded:
        enc = ACNEncoder.of_size(cls.EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING)
        v.encode_acn(enc)
        n = enc.bit_index
        got = enc.get_bitstream_buffer()[:(n + 7) // 8].hex().upper()
    dec = ACNDecoder.from_buffer(bytearray(bytes.fromhex(hexa)))
    back = cls.decode_acn(dec)
    if got != hexa or n != bits or back != v or dec.bit_index != bits:
        failures += 1
        print(f"FAILED {typ} {a} {hexa}: {got}, {n} bits; decoded {back}, {dec.bit_index} bits")
if failures:
    sys.exit(1)
print("058 wire rows (Python) OK")

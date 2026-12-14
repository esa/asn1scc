# Checks of 037b.asn1 / 037b.acn for the Python backend (run by v4Tests/scripts/runWireTests.sh; q/issues.md Issue 429).
# Usage: python3 -I 037b_wire_test.py <output directory of asn1scc -python>
# The CHOICE of the other module is not encoded inline (fail-closed, cycle i400 round 4): the encoder writes the CHOICE
# index, a known divergence from C. The test requires exactly the pinned Python encoding and that Python decodes its
# own bytes (a change, a fix included, fails and must update this table), and prints C's line, so that the output is
# 037b_expected.txt. Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_037B as T  # noqa: E402
from asn1pylib.asn1src import ACN_WIRE_037B_LIB as L  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder  # noqa: E402

S = L.ASN1SCC_Small
U = L.ASN1SCC_ChInUse

# row -> (value, pinned Python "<bits> <hex>", C "<bits> <hex>")
ROWS = [
    ("Imported.a", lambda: T.ASN1SCC_Imported(L.ASN1SCC_Ch(kind=U.Ch_a, data=S(5)), S(3)), "17 002980", "16 0053"),
    ("Imported.b", lambda: T.ASN1SCC_Imported(L.ASN1SCC_Ch(kind=U.Ch_b, data=True), S(3)), "14 01cc", "13 0198"),
]

failures = 0
for name, make, pinned, c_line in ROWS:
    try:
        value = make()
        enc = ACNEncoder.of_size(type(value).EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING + 1)
        value.encode_acn(enc)
        bits = enc.bit_index
        written = bytes(enc.get_bitstream_buffer()[: (bits + 7) // 8])
        if f"{bits} {written.hex()}" != pinned:
            print(name, "known divergence changed:", bits, written.hex(), "pinned", pinned)
            failures += 1
            continue
        decoded = type(value).decode_acn(ACNDecoder.from_buffer(bytearray(written)))
        if decoded != value:
            print(name, "decode FAILED:", decoded)
            failures += 1
            continue
        print(name, c_line)
    except Exception as ex:  # report every row, then fail
        print(name, "FAILED:", type(ex).__name__, ex)
        failures += 1
sys.exit(1 if failures else 0)

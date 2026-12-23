# Checks of 037b.asn1 / 037b.acn for the Python backend (run by v4Tests/scripts/runWireTests.sh; q/issues.md Issue 429).
# Usage: python3 -I 037b_wire_test.py <output directory of asn1scc -python>
# Each row is encoded, decoded back and printed; runWireTests.sh compares the output with 037b_expected.txt. Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_037B as T  # noqa: E402
from asn1pylib.asn1src import ACN_WIRE_037B_LIB as L  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder  # noqa: E402

S = L.ASN1SCC_Small
U = L.ASN1SCC_ChInUse

ROWS = [
    ("Imported.a", lambda: T.ASN1SCC_Imported(L.ASN1SCC_Ch(kind=U.Ch_a, data=S(5)), S(3))),
    ("Imported.b", lambda: T.ASN1SCC_Imported(L.ASN1SCC_Ch(kind=U.Ch_b, data=True), S(3))),
    ("E1", lambda: T.ASN1SCC_E1(T.ASN1SCC_E1_hdr(T.ASN1SCC_ChL(kind=T.ASN1SCC_ChLInUse.ChL_a, data=T.ASN1SCC_SmallC(5)),
                                                 L.ASN1SCC_Ch(kind=U.Ch_a, data=S(6)), T.ASN1SCC_SmallC(2)),
                                T.ASN1SCC_SmallC(3))),
    ("G2", lambda: T.ASN1SCC_G2(T.ASN1SCC_ChM(kind=T.ASN1SCC_ChMInUse.ChM_a, data=T.ASN1SCC_Mine(5)), T.ASN1SCC_SmallC(3))),
]

failures = 0
for name, make in ROWS:
    try:
        value = make()
        enc = ACNEncoder.of_size(type(value).EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING + 1)
        value.encode_acn(enc)
        bits = enc.bit_index
        written = bytes(enc.get_bitstream_buffer()[: (bits + 7) // 8])
        decoded = type(value).decode_acn(ACNDecoder.from_buffer(bytearray(written)))
        if decoded != value:
            print(name, "decode FAILED:", decoded)
            failures += 1
        print(name, bits, written.hex())
    except Exception as ex:  # report every row, then fail
        print(name, "FAILED:", type(ex).__name__, ex)
        failures += 1
sys.exit(1 if failures else 0)

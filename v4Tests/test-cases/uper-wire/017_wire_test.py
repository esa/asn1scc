# uPER ENUMERATED items of 017.asn1 for the Python backend (Issue 461; run by v4Tests/scripts/runWireTests.sh with the
# flags of the CI Python legs). Usage: python3 -I 017_wire_test.py <output directory of asn1scc -python>
# The OK rows of 017_wire_test.c for the types whose values are not in declaration order (B, N, K, S, CH): bytes and
# number of bits of the enumeration index (X.691 13.1, cross-checked with asn1tools 0.169), decoded back from the
# written octets. Before, the encoder wrote the declaration position (B b1 00, expected 80). Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ENUM_INDEX as T  # noqa: E402
from asn1pylib.asn1python import UPERDecoder, UPEREncoder  # noqa: E402

failures = 0


def B(v):
    return T.ASN1SCC_B(T.ASN1SCC_B_Enum[v])


def N(v):
    return T.ASN1SCC_N(T.ASN1SCC_N_Enum[v])


def K(v):
    return T.ASN1SCC_K(T.ASN1SCC_K_Enum[v])


ROWS = [
    ("B b1", B("b1"), 2, "80"),
    ("B b2", B("b2"), 2, "00"),
    ("B b3", B("b3"), 2, "40"),
    ("N n1", N("n1"), 2, "c0"),
    ("N n2", N("n2"), 2, "00"),
    ("N n3", N("n3"), 2, "80"),
    ("N n4", N("n4"), 2, "40"),
    ("K k1", K("k1"), 2, "00"),
    ("K k2", K("k2"), 2, "80"),
    ("K k3", K("k3"), 2, "40"),
    ("S 1", T.ASN1SCC_S(flag=True, x=B("b1"), y=N("n1"), z=K("k2")), 7, "dc"),
    ("S 2", T.ASN1SCC_S(flag=False, x=B("b2"), y=N("n2"), z=K("k3")), 7, "02"),
    ("S 3", T.ASN1SCC_S(flag=True, x=B("b3"), y=N("n4"), z=K("k1")), 7, "a8"),
    ("CH cb b1", T.ASN1SCC_CH(kind=T.ASN1SCC_CHInUse.CH_cb, data=B("b1")), 3, "40"),
    ("CH cb b3", T.ASN1SCC_CH(kind=T.ASN1SCC_CHInUse.CH_cb, data=B("b3")), 3, "20"),
    ("CH cn n1", T.ASN1SCC_CH(kind=T.ASN1SCC_CHInUse.CH_cn, data=N("n1")), 3, "e0"),
    ("CH cn n2", T.ASN1SCC_CH(kind=T.ASN1SCC_CHInUse.CH_cn, data=N("n2")), 3, "80"),
]

for name, value, bits, expected in ROWS:
    enc = UPEREncoder.of_size(1)
    value.encode_uper(enc)
    written = bytes(enc.get_bitstream_buffer()[: (enc.bit_index + 7) // 8])
    if enc.bit_index != bits or written.hex() != expected:
        print("FAILED:", name, "wrote", written.hex(), enc.bit_index, "bits, expected", expected, bits)
        failures += 1
        continue
    decoded = type(value).decode_uper(UPERDecoder.from_buffer(bytearray(written)))
    if decoded != value:
        print("FAILED:", name, "decoded", decoded)
        failures += 1

if failures:
    sys.exit(1)
print("uper-wire 017 (Python): all rows passed")

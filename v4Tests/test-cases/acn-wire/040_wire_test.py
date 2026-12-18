# Present-when expressions of 040.acn for the Python backend (Issues 425 / 432; run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 040_wire_test.py <output directory of asn1scc -python>
# The checks of 040_wire_test.c, encoder only: for every value of d, kk (0..15), f, g the encoder alone decides the
# presence of x1 .. x17 (starting with every component absent, the component whose PRESENT_WHEN_EXP_FAILED code the
# encoder raises is made present); the accepted value's bytes are checked, and every single presence flip must raise
# that component's code, with the encoder before the component. Prints "d u f g <x1 .. x17 presence>", compared with
# the output of 040_model.py. Not decoded: the Python decoder of a present-when expression reads the fields from the
# SEQUENCE it has not built yet (a separate defect, see 037_wire_test.py). Standard library only.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import PWPRINT as T  # noqa: E402
from asn1pylib.asn1python import ACNEncoder, Asn1Exception  # noqa: E402

N = 17
C = T.ASN1SCC_P.EncodeConstants
CODES = [getattr(C, f"ERR_ACNENCODE_P_X{k}_PRESENT_WHEN_EXP_FAILED") for k in range(1, N + 1)]
failures = 0


def make(d, u, f, g, p):
    xs = {f"x{k + 1}": (True if p[k] else None) for k in range(N)}
    return T.ASN1SCC_P(d=T.ASN1SCC_P_d(d), kk=T.ASN1SCC_P_kk(u), f=f, g=g, **xs)


def encode(value):
    """(error code or 0, bit index, bytes)"""
    enc = ACNEncoder.of_size(C.REQUIRED_BYTES_FOR_ACN_ENCODING)
    try:
        value.encode_acn(enc)
    except Asn1Exception as ex:
        return int(str(ex).split()[-1]), enc.bit_index, None
    bits = enc.bit_index
    return 0, bits, bytes(enc.get_bitstream_buffer()[: (bits + 7) // 8])


for d in range(16):
    for u in range(16):
        for f in (False, True):
            for g in (False, True):
                name = f"{d} {u} {int(f)} {int(g)}"
                p = [False] * N
                tried = [False] * N
                ok = True
                while True:
                    err, bits, written = encode(make(d, u, f, g, p))
                    if err == 0:
                        break
                    k = CODES.index(err) if err in CODES else -1
                    if k < 0 or tried[k]:
                        print("FAILED:", name, "error code", err, "(component rejected both ways)")
                        failures += 1
                        ok = False
                        break
                    tried[k] = True
                    p[k] = True
                if not ok:
                    continue
                stream = format(d, "04b") + format(u, "04b") + str(int(f)) + str(int(g)) + "1" * sum(p)
                stream += "0" * (-len(stream) % 8)
                expected = int(stream, 2).to_bytes(len(stream) // 8, "big")
                if bits != 10 + sum(p) or written != expected:
                    print("FAILED:", name, "encoded", bits, "bits", written.hex(), "expected", expected.hex())
                    failures += 1
                for k in range(N):
                    q = list(p)
                    q[k] = not q[k]
                    err, bits, _ = encode(make(d, u, f, g, q))
                    if err != CODES[k] or bits != 10 + sum(q[:k]):
                        print("FAILED:", name, f"x{k + 1} flipped: error code", err, "at bit", bits)
                        failures += 1
                print(name, "".join("1" if b else "0" for b in p))
sys.exit(1 if failures else 0)

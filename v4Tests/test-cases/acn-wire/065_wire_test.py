# The rows of 065_wire_test.c for the Python backend, uPER and legacy ACN (cycle py2; run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 065_wire_test.py <output directory of asn1scc -python> <065_expected.txt> <065_values.asn1>. Standard library only.
# The bytes are decoded, compared with the value in 065_values.asn1 and encoded again; without their last octet the decoder raises.
# Then: values that the ACN encoder refuses and messages that the ACN decoder refuses, as C does, with an Asn1Exception.
import re
import sys
from enum import Enum

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_PY_FIELDS as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder, Asn1Exception, UPERDecoder, UPEREncoder  # noqa: E402

CODEC = {"UPER": (UPERDecoder, UPEREncoder, "decode_uper", "encode_uper", "REQUIRED_BYTES_FOR_ENCODING"),
         "ACN": (ACNDecoder, ACNEncoder, "decode_acn", "encode_acn", "REQUIRED_BYTES_FOR_ACN_ENCODING")}


def written(text):
    """The leaves of a value as 065_values.asn1 writes it: numbers, octets, characters, alternatives (name:) and items."""
    out = []
    for m in re.finditer(r"'([0-9A-F]*)'H|'([01]*)'B|\"([^\"]*)\"|([\w-]+):|(-?\b\d+\b)|\b(TRUE|FALSE)\b|\w+ ([a-z]\w*)(?= *[,}])", text):
        octets, bits, chars, alternative, number, boolean, item = m.groups()
        if octets is not None:
            out += bytes.fromhex(octets)
        elif bits is not None:
            out += [int(bits[i:i + 8].ljust(8, "0"), 2) for i in range(0, len(bits), 8)]
        elif chars is not None:
            out += chars.encode()
        elif number is not None:
            out.append(int(number))
        elif boolean is not None:
            out.append(boolean == "TRUE")
        else:
            out.append((alternative or item).replace("-", "_"))
    return out


def leaves(v):
    names = [c.__name__ for c in type(v).__mro__]
    if v is None or "NullType" in names:
        return []
    if isinstance(v, bool) or "Asn1Boolean" in names:
        return [bool(v)]
    if isinstance(v, int):
        return [int(v)]
    if isinstance(getattr(v, "kind", None), Enum):
        return [v.kind.name] + leaves(v.data)
    if isinstance(getattr(v, "val", None), Enum):
        return [v.val.name]
    if isinstance(getattr(v, "arr", None), (list, bytes, bytearray)):
        items = list(v.arr)
        while items and items[-1] == 0:
            items.pop()
        return [leaf for x in items for leaf in leaves(x)]
    return [leaf for f in v.__dataclass_fields__ for leaf in leaves(getattr(v, f))]


def same(got, want):        # the name of an alternative in Python: <type>_<alternative>
    return len(got) == len(want) and all(
        type(g) is type(w) and (g == w or isinstance(w, str) and g.endswith("_" + w)) for g, w in zip(got, want))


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


def decoded(typ, enc, octets, check_constraints=True):
    codec = CODEC[enc][0].from_buffer(bytearray(octets))
    return getattr(getattr(T, "ASN1SCC_" + typ), CODEC[enc][2])(codec, check_constraints), codec.bit_index


def refused(what, action):
    try:
        fail(what, "accepted:", action())
    except Asn1Exception:
        pass
    except Exception as ex:
        fail(what, type(ex).__name__, ex)


values = {m[1]: (m[2], written(m[3])) for m in re.finditer(r"^    (\w+) (\w+) ::= (.*)$", open(sys.argv[3], encoding="ascii").read(), re.M)}
rows = [line.split() for line in open(sys.argv[2], encoding="ascii")]
if not values or [(r[0], r[1]) for r in rows] != [(name, enc) for name in values for enc in CODEC]:
    fail("the rows of", sys.argv[2])
for name, enc, bits, octets in rows:
    typ, want = values[name]
    try:
        value, read = decoded(typ, enc, bytes.fromhex(octets))
        if not same(leaves(value), want) or read != int(bits):
            fail(name, enc, "decoded", leaves(value), read, "bits, expected", want, bits)
        if encoded(value, enc) != (int(bits), octets):
            fail(name, enc, "encoded", encoded(value, enc), "expected", bits, octets)
    except Exception as ex:  # report every row, then fail
        fail(name, enc, type(ex).__name__, ex)
    if len(octets) > 2:
        refused(f"{name} {enc} without its last octet", lambda: decoded(typ, enc, bytes.fromhex(octets[:-2])))


def t(name, **components):
    return getattr(T, "ASN1SCC_" + name)(**components)


def os(*octets):
    return T.ASN1SCC_Os(len(octets), list(octets))


def base(x):
    return T.ASN1SCC_Base(x)


def ch(typ, name, data):
    return t(typ, kind=getattr(getattr(T, f"ASN1SCC_{typ}InUse"), f"{typ}_{name}"), data=data)


def pa(d, e):
    return t("Pa", d=d, e=e)


# the class of the base type in an alternative: the class of the alternative decides the encoding
for enc in CODEC:
    try:
        got = encoded(t("Cdet", c=ch("Cv", "a", base(2)), z=True), enc)
        if ["cdet1", enc, str(got[0]), got[1]] not in rows:
            fail("cdet1", enc, "built with the base class:", got)
    except Exception as ex:
        fail("cdet1", enc, "built with the base class:", type(ex).__name__, ex)

REFUSED = {
    # two readers that need different values of one field
    "Mtwo": lambda: t("Mtwo", o=os(1, 2), p=os(1, 2, 3), z=True),
    "Mman": lambda: t("Mman", o=os(1, 2), p=os(1, 2, 3), z=True),
    "Mpar.level1": lambda: t("Mpar", o=os(1, 2, 3), pl=t("Mi", m=None, q=pa(os(1, 2), None)), z=True),
    "Mpar.level2": lambda: t("Mpar", o=None, pl=t("Mi", m=None, q=pa(os(1, 2), os(1))), z=True),
    "Mchc": lambda: t("Mchc", c=ch("Ci", "a", base(3)), d=ch("Ci", "b", True), z=True),
    "Menu": lambda: t("Menu", c=ch("Ce", "a", base(3)), d=ch("Ce", "b", True), z=True),
    # no reader of an IA5String field, which has no default value
    "Achs": lambda: t("Achs", c=None, z=True),
    # the component that holds the field is absent, its reader present
    "Hoct.o": lambda: t("Hoct", h=None, o=os(1, 2), b=None, z=True),
    "Hoct.b": lambda: t("Hoct", h=None, o=None, b=base(3), z=True),
    "Hin": lambda: t("Hin", h=None, g=t("Hin_g", o=os(1, 2)), z=True),
    "Hcho": lambda: t("Hcho", h=None, c=ch("Cs", "b", True), z=True),
    "Hnes.outer": lambda: t("Hnes", h=None, o=os(1, 2), z=True),
    "Hnes.inner": lambda: t("Hnes", h=t("Hnes_h", i=None, w=True), o=os(1, 2), z=True),
    "Harg": lambda: t("Harg", h=None, c=t("Pq", x=base(1), o=os(1, 2)), z=True),
    "Hsqf": lambda: t("Hsqf", l=T.ASN1SCC_Hsqf_l(2, [t("Hsqf_l_elem", h=t("Hsqf_l_elem_h", a=base(1)), o=None),
                                                      t("Hsqf_l_elem", h=None, o=os(1))]), z=True),
}
for name, build in REFUSED.items():
    try:
        value = build()
        if not value.is_constraint_valid():
            fail(name, "is not valid")
    except Exception as ex:
        fail(name, type(ex).__name__, ex)
        continue
    refused(name, lambda: encoded(value, "ACN"))

MESSAGES = (
    # the component that holds the field is absent, its reader present
    ("Hoct", "4040A0"), ("Hin", "4040A0"), ("Hcho", "600000"), ("Henu", "400000"), ("Hnes", "4040A0"), ("Hnes", "D00000"),
    ("Hsqf", "500000"), ("Harg", "440000"), ("Hpre", "800000"), ("Htwo", "200000"),
    # the termination pattern too early, too late
    ("Tbit", "A0FFFF80"), ("Tbit", "000000FFFF80"), ("Tvar", "000000FC"), ("Tsub", "A0A0FFFF80"),
    # another pattern, no pattern, no octet for it
    ("Tnu", "0080"), ("Nu", "00"), ("Nu", ""), ("Bt", ""), ("Btf", ""),
    ("Toct", "010203040506"), ("Tsqo", "0102030405"), ("Oct3", "010203"), ("Oct3", "01020304"), ("Tvo", "01020304"), ("Tvo", "010203FE80"),
)
for typ, octets in MESSAGES:            # by the decoder itself, not by the check of the constraints after it
    refused(f"the message {octets} of {typ}", lambda: decoded(typ, "ACN", bytes.fromhex(octets), False))
if failures:
    sys.exit(1)
print("065 wire rows (Python) OK")

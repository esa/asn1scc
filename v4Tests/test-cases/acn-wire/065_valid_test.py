# is_constraint_valid of the Python backend (cycle py2; types: 065_valid.asn1; run by v4Tests/scripts/runWireTests.sh).
# Usage: python3 -I 065_valid_test.py <output directory of asn1scc -python> <065_valid_expected.txt>. Standard library only.
# The answers are the ones of C (065_valid_test.c). The encoders refuse exactly the invalid values, with an Asn1Exception.
# Many values have the class of the base type of the component's type, which a component accepts.
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_PY_VALID as M  # noqa: E402
from asn1pylib.asn1src import ACN_WIRE_PY_VALID_LIB as Lib  # noqa: E402
from asn1pylib.asn1python import ACNEncoder, Asn1ConstraintValidResult, Asn1Exception, UPEREncoder  # noqa: E402


def t(name, module=M):
    return getattr(module, "ASN1SCC_" + name)


def enum(item):
    return t("En")(getattr(M.ASN1SCC_En_Enum, item))


def alt(typ, name, data, items="Ch"):
    return t(typ)(kind=getattr(getattr(M, f"ASN1SCC_{items}InUse"), f"{items}_{name}"), data=data)


def text(cls, s):
    return cls(arr=[ord(c) for c in s])


def kbs(typ, *v):
    return t(typ)(len(v), [t("Kb")(x) for x in v])


def sq(x, y, w, typ="Sq"):
    return t(typ)(x=t("Kb")(x), y=y, w=t("Sq_w")(w))


def t1(c=None, o=(1, 2), e="e2"):
    return t("T1")(c=None if c is None else t("Base")(c), o=t("Os")(len(o), list(o)), e=enum(e), z=True)


def t4(a=None, b=None, f=None, d=None):
    return t("T4")(a=None if a is None else t("T4_a")(a), b=b, f=f, d=None if d is None else t("Kb")(d))


def a3(c=None, s=None):
    return t("A3")(b=t("Bq")(a=True), c=None if c is None else t("Lb", Lib)(c), s=None if s is None else text(t("Lis", Lib), s))


def b1(s=None, u=None):
    return t("B1")(s=None if s is None else text(t("F1"), s), t=None if u is None else text(t("B1_t"), u))


def p(x, typ="Ch"):
    return alt(typ, "p", t("Kb")(x))


def q(typ="Ch"):
    return alt(typ, "q", True)


def r(typ, *v):
    return alt(typ, "r", kbs("So", *v))


VALUES = {
    "A1.ok": lambda: t("A1")(b=t("Bm")(True), c=t("Kb")(2)),
    "A1.c": lambda: t("A1")(b=t("Bm")(True), c=t("Kb")(9)),
    "A2.ok": lambda: t("A2")(b=t("Lbo", Lib)(True), c=t("Lb", Lib)(2), d=t("Same")(a=t("Kb")(1))),
    "A2.c": lambda: t("A2")(b=t("Lbo", Lib)(True), c=t("Lb", Lib)(9), d=t("Same")(a=t("Kb")(1))),
    "A2.d": lambda: t("A2")(b=t("Lbo", Lib)(True), c=t("Lb", Lib)(2), d=t("Same")(a=t("Kb")(9))),
    "A3.none": lambda: a3(),
    "A3.ok": lambda: a3(0, "ab"),
    "A3.c": lambda: a3(9),
    "A3.long": lambda: a3(None, "abc"),
    "A3.empty": lambda: a3(None, ""),
    "T1.ok": lambda: t1(2),
    "T1.none": lambda: t1(),
    "T1.c": lambda: t1(9),
    "T1.c20": lambda: t1(20),
    "T1.o": lambda: t1(o=(1, 2, 3, 4, 5)),
    "T1.e": lambda: t1(e="e4"),
    "T2.ok": lambda: t("T2")(2, [t("Base")(1), t("Base")(2)]),
    "T2.bad": lambda: t("T2")(2, [t("Base")(1), t("Base")(9)]),
    "T3.c": lambda: alt("T3", "c", t("K3")(2), "T3"),
    "T3.c9": lambda: alt("T3", "c", t("K3")(9), "T3"),
    "T3.d": lambda: alt("T3", "d", t("T3_d")(9), "T3"),
    "T3.d7": lambda: alt("T3", "d", t("T3_d")(7), "T3"),
    "T3.e": lambda: alt("T3", "e", t("Ken")(M.ASN1SCC_En_Enum.e1), "T3"),
    "T3.e4": lambda: alt("T3", "e", t("Ken")(M.ASN1SCC_En_Enum.e4), "T3"),
    "T3.o": lambda: alt("T3", "o", t("Kos")(2, [1, 2]), "T3"),
    "T3.o5": lambda: alt("T3", "o", t("Kos")(5, [1, 2, 3, 4, 5]), "T3"),
    "T4.none": lambda: t4(),
    "T4.ok": lambda: t4(0, 0.0, True, 3),
    "T4.a": lambda: t4(a=5),
    "T4.b": lambda: t4(b=2.0),
    "T4.f": lambda: t4(f=False),
    "T4.d": lambda: t4(d=2),
    "T4.d0": lambda: t4(d=0),
    "B1.ok": lambda: b1("AB", "AC"),
    "B1.s": lambda: b1("AC"),
    "B1.t": lambda: b1(None, "AB"),
    "B3.ok": lambda: t("B3")(1, [text(t("F1"), "AB")]),
    "B3.bad": lambda: t("B3")(2, [text(t("F1"), "AB"), text(t("F1"), "AD")]),
    "C1.ok": lambda: sq(2, None, 7, "C1"),
    "C1.x": lambda: sq(3, None, 7, "C1"),
    "C1.y": lambda: sq(2, True, 7, "C1"),
    "C1.w": lambda: sq(2, None, 8, "C1"),
    "C2.ok": lambda: t("C2")(c=sq(2, False, 7)),
    "C2.y": lambda: t("C2")(c=sq(2, None, 7)),
    "C2.w": lambda: t("C2")(c=sq(2, True, 8)),
    "C2.x": lambda: t("C2")(c=sq(5, True, 7)),
    "C3.left": lambda: sq(1, None, 7, "C3"),
    "C3.right": lambda: sq(3, True, 7, "C3"),
    "C3.none": lambda: sq(3, None, 7, "C3"),
    "D1.size": lambda: kbs("D1", 3),
    "D1.elem": lambda: kbs("D1", 1, 0),
    "D1.none": lambda: kbs("D1", 1, 3),
    "D2.size": lambda: kbs("D2", 3),
    "D2.elem": lambda: kbs("D2", 1, 0),
    "D2.none": lambda: kbs("D2", 1, 3),
    "D3.ok": lambda: kbs("D3", 1, 0),
    "D3.size": lambda: kbs("D3", 1, 0, 0),
    "D3.elem": lambda: kbs("D3", 1, 3),
    "D4.ok": lambda: kbs("D4", 1, 0),
    "D4.size": lambda: kbs("D4", 1),
    "D4.elem": lambda: kbs("D4", 1, 3),
    "D5.ok": lambda: t("D5")(d=kbs("So", 1, 0)),
    "D5.elem": lambda: t("D5")(d=kbs("So", 1, 3)),
    "D6.ok": lambda: kbs("D6", 1, 3),
    "D6.elem": lambda: kbs("D6", 1, 1),
    "D6.size": lambda: kbs("D6", 3, 3, 3, 3),
    "D7.ok": lambda: t("D7")(1, [enum("e2")]),
    "D7.bad": lambda: t("D7")(2, [enum("e1"), enum("e4")]),
    "D8.ok": lambda: t("D8")(1, [sq(1, None, 0)]),
    "D8.bad": lambda: t("D8")(1, [sq(2, None, 0)]),
    "Ch.p": lambda: p(2),
    "Ch.p9": lambda: p(9),
    "Ch.r9": lambda: r("Ch", 9),
    "E1.p": lambda: p(1, "E1"),
    "E1.p3": lambda: p(3, "E1"),
    "E1.q": lambda: q("E1"),
    "E1.r": lambda: r("E1", 3),
    "E2.none": lambda: t("E2")(c=None),
    "E2.p": lambda: t("E2")(c=p(1)),
    "E2.p3": lambda: t("E2")(c=p(3)),
    "E2.q": lambda: t("E2")(c=q()),
    "E3.ok": lambda: t("E3")(2, [q(), p(1)]),
    "E3.p3": lambda: t("E3")(2, [q(), p(3)]),
    "E4.p1": lambda: p(1, "E4"),
    "E4.p2": lambda: p(2, "E4"),
    "E4.p3": lambda: p(3, "E4"),
    "E4.r": lambda: r("E4", 1, 1),
    "E5.z": lambda: alt("E5", "z", True, "E5"),
    "E5.a": lambda: alt("E5", "s", t("E5_s")(a=False), "E5"),
    "E5.none": lambda: alt("E5", "s", t("E5_s")(a=None), "E5"),
    "G1.ok": lambda: t("G1")(o=t("Kb")(1)),
    "G1.o": lambda: t("G1")(o=t("Kb")(9)),
}
# The class of the base type in an alternative: the same answers and bytes, as for a component.
BASE_CLASS = {
    "T3.c": lambda: alt("T3", "c", t("Base")(2), "T3"),
    "T3.c9": lambda: alt("T3", "c", t("Base")(9), "T3"),
    "T3.d": lambda: alt("T3", "d", t("Base")(9), "T3"),
    "T3.d7": lambda: alt("T3", "d", t("Base")(7), "T3"),
    "T3.e": lambda: alt("T3", "e", enum("e1"), "T3"),
    "T3.e4": lambda: alt("T3", "e", enum("e4"), "T3"),
    "T3.o": lambda: alt("T3", "o", t("Os")(2, [1, 2]), "T3"),
    "T3.o5": lambda: alt("T3", "o", t("Os")(5, [1, 2, 3, 4, 5]), "T3"),
}

failures = 0


def fail(*what):
    global failures
    failures += 1
    print("FAILED", *what)


def answer(value):
    result = value.is_constraint_valid()
    if not isinstance(result, Asn1ConstraintValidResult) or result.is_valid != (result.error_code == 0):
        return repr(result)
    return "valid" if result.is_valid else "invalid"


expected = dict(line.split() for line in open(sys.argv[2], encoding="ascii"))
if list(expected) != list(VALUES):
    fail("the values of", sys.argv[2])
for table in VALUES, BASE_CLASS:
    for name, build in table.items():
        try:
            if answer(build()) != expected[name]:
                fail(name, answer(build()), "expected", expected[name])
            for encoder, encode in ((UPEREncoder, "encode_uper"), (ACNEncoder, "encode_acn")):
                codecs = encoder.of_size(60), encoder.of_size(60)
                try:
                    getattr(build(), encode)(codecs[0])
                    encoded = "valid"
                    getattr(VALUES[name](), encode)(codecs[1])
                    if codecs[0].get_bitstream_buffer() != codecs[1].get_bitstream_buffer():
                        fail(name, encode, "other bytes with the base class")
                except Asn1Exception:
                    encoded = "invalid"
                if encoded != expected[name]:
                    fail(name, encode, encoded, "expected", expected[name])
        except Exception as ex:  # report every value, then fail
            fail(name, type(ex).__name__, ex)
if failures:
    sys.exit(1)
print("065 validators (Python) OK")

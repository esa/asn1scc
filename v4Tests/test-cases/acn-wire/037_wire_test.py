# Checks of 037.asn1 / 037.acn for the Python backend (run by v4Tests/scripts/runWireTests.sh; q/issues.md Issues
# 400 / 407).
# Usage: python3 -I 037_wire_test.py <output directory of asn1scc -python>
# Each row is encoded into a buffer of exactly REQUIRED_BYTES_FOR_ACN_ENCODING, decoded from the written octets (equal
# to the encoded value) and printed as "<row> <bits> <hex>"; runWireTests.sh compares the output with 037_expected.txt,
# the table 037_wire_test.c checks the C backend against. REJECT rows: the encoder raises Asn1Exception. Standard
# library only (no pytest).
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import ACN_WIRE_SITE_CHOICE as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, ACNEncoder, Asn1Exception  # noqa: E402

S = T.ASN1SCC_Small
U = T.ASN1SCC_ChLInUse


def ch_a(val):
    return T.ASN1SCC_ChL(kind=U.ChL_a, data=S(val))


def ch_b():
    return T.ASN1SCC_ChL(kind=U.ChL_b, data=True)


def ch_c(val):
    return T.ASN1SCC_ChL(kind=U.ChL_c, data=T.ASN1SCC_ChL_c(val))


def inl(kind, data):
    return T.ASN1SCC_Inl_item(kind=kind, data=data)


IU = T.ASN1SCC_Inl_itemInUse

ROWS = [
    ("Lit.a", lambda: T.ASN1SCC_Lit(ch_a(5), S(3))),
    ("Lit.b", lambda: T.ASN1SCC_Lit(ch_b(), S(3))),
    ("Lit.c", lambda: T.ASN1SCC_Lit(ch_c(200), S(3))),
    ("Inl.a", lambda: T.ASN1SCC_Inl(inl(IU.Inl_item_a, S(5)), S(3))),
    ("Inl.b", lambda: T.ASN1SCC_Inl(inl(IU.Inl_item_b, True), S(3))),
    ("Outer", lambda: T.ASN1SCC_Outer(T.ASN1SCC_Body(ch_c(200), S(4)), S(3))),
    ("Nest", lambda: T.ASN1SCC_Nest(T.ASN1SCC_Nest_hdr(ch_c(200), S(4)), S(3))),
    ("Opt", lambda: T.ASN1SCC_Opt(ch_c(200), S(3))),
    ("Two.cc", lambda: T.ASN1SCC_Two(ch_c(200), ch_c(200))),
    ("Two.ba", lambda: T.ASN1SCC_Two(ch_b(), ch_a(7))),
    ("Sib", lambda: T.ASN1SCC_Sib(T.ASN1SCC_Sib_hdr(S(9)), ch_c(200))),
    ("Plain", lambda: T.ASN1SCC_Plain(ch_c(200), S(3))),
    ("Body", lambda: T.ASN1SCC_Body(ch_c(200), S(4))),
    ("Text.a", lambda: T.ASN1SCC_Text(ch_a(5), S(3))),
    ("Text.c", lambda: T.ASN1SCC_Text(ch_c(200), S(3))),
    ("OuterI", lambda: T.ASN1SCC_OuterI(T.ASN1SCC_BodyI(T.ASN1SCC_BodyI_item(kind=T.ASN1SCC_BodyI_itemInUse.BodyI_item_a, data=S(5)), S(4)), S(3))),
    ("Dft.b", lambda: T.ASN1SCC_Dft(ch_b(), S(3))),
    ("Dft.c", lambda: T.ASN1SCC_Dft(ch_c(200), S(3))),
    ("Top", lambda: T.ASN1SCC_Top(T.ASN1SCC_ChP(kind=T.ASN1SCC_ChPInUse.ChP_a, data=S(5)), S(3))),
    ("Clash", lambda: T.ASN1SCC_Clash(T.ASN1SCC_Clash_h1(S(9)), T.ASN1SCC_Clash_h2(S(4)), ch_a(5), ch_b())),
    ("SibS", lambda: T.ASN1SCC_SibS(T.ASN1SCC_SibS_hdr(S(9)), ch_a(5))),
    ("Pw.present", lambda: T.ASN1SCC_Pw(T.ASN1SCC_Pw_d(2), True)),
    ("Pw.absent", lambda: T.ASN1SCC_Pw(T.ASN1SCC_Pw_d(1), None)),
    ("Pw.bad1", lambda: T.ASN1SCC_Pw(T.ASN1SCC_Pw_d(1), True)),
    ("Pw.bad2", lambda: T.ASN1SCC_Pw(T.ASN1SCC_Pw_d(2), None)),
    ("Po.present", lambda: T.ASN1SCC_Po(T.ASN1SCC_Po_d(2), True)),
    ("Po.absent", lambda: T.ASN1SCC_Po(T.ASN1SCC_Po_d(1), None)),
    ("Po.bad", lambda: T.ASN1SCC_Po(T.ASN1SCC_Po_d(2), None)),
]
# rows whose presence contradicts the present-when expression: the encoder raises Asn1Exception
REJECT = {"Pw.bad1", "Pw.bad2", "Po.bad"}
# encoded and pinned, not decoded: the Python decoder of a present-when expression reads the field from the SEQUENCE
# it has not built yet (instance_Pw.d instead of the local instance_Pw_d: UnboundLocalError), a separate defect
ENCODE_ONLY = {"Pw.present", "Pw.absent", "Po.present", "Po.absent"}

# Rows the Python backend does not encode like C (q/issues.md Issue 429; cycle i400 rounds 4 / 5). They are printed as
# "# <row> ..." lines: runWireTests.sh compares the other lines with 037_expected.txt and leaves out the rows named
# here (no C bytes are printed for a row Python did not write them for).
# Python raises, encode and decode of C's bytes: equally named determinants h1.k / h2.k in sibling SEQUENCEs (a
# shared local `k` would select the wrong alternative; the class method would write the CHOICE index).
KNOWN_RAISES = {"Clash": "00901458"}
# Python writes the standalone encoding with the CHOICE index (master's text, fail-closed): a string determinant in a
# sibling SEQUENCE. Pinned: a change, a fix included, fails and must update this table.
KNOWN_DIVERGENT = {"SibS": "18 419140"}

failures = 0
# every class is defined once (a second definition of a class shadows the first: i400 review, ASN1SCC_OuterI was
# printed twice, the first one with the methods of its inline CHOICE)
with open(T.__file__, encoding="utf-8") as src:
    class_names = [line.split("(")[0].split(":")[0][len("class "):] for line in src if line.startswith("class ")]
for dup in sorted({c for c in class_names if class_names.count(c) > 1}):
    print("class defined twice:", dup)
    failures += 1
for name, make in ROWS:
    try:
        value = make()
        enc = ACNEncoder.of_size(type(value).EncodeConstants.REQUIRED_BYTES_FOR_ACN_ENCODING)
        if name in KNOWN_RAISES:
            raised = []
            for what, action in (("encode", lambda: value.encode_acn(enc)),
                                 ("decode", lambda: type(value).decode_acn(
                                     ACNDecoder.from_buffer(bytearray(bytes.fromhex(KNOWN_RAISES[name])))))):
                try:
                    action()
                except Asn1Exception as ex:
                    if "is not unique in this type" in str(ex):
                        raised.append(what)
            if raised != ["encode", "decode"]:
                print(name, "expected a raise on encode and decode, got one on:", raised)
                failures += 1
            else:
                print("#", name, "raises on encode and decode (ambiguous determinant name)")
            continue
        if name in REJECT:
            try:
                value.encode_acn(enc)
            except Asn1Exception:
                print(name, "rejected")
                continue
            print(name, "accepted")
            failures += 1
            continue
        value.encode_acn(enc)
        bits = enc.bit_index
        written = bytes(enc.get_bitstream_buffer()[: (bits + 7) // 8])
        if name in KNOWN_DIVERGENT:
            pinned = KNOWN_DIVERGENT[name]
            if f"{bits} {written.hex()}" != pinned:
                print(name, "known divergence changed:", bits, written.hex(), "pinned", pinned)
                failures += 1
            else:
                print("#", name, "known divergence (CHOICE index written):", pinned)
            continue
        print(name, bits, written.hex())
        if name in ENCODE_ONLY:
            continue
        decoded = type(value).decode_acn(ACNDecoder.from_buffer(bytearray(written)))
        if decoded != value:
            print(name, "decode FAILED:", decoded)
            failures += 1
    except Exception as ex:  # report every row, then fail
        print(name, "FAILED:", type(ex).__name__, ex)
        failures += 1
sys.exit(1 if failures else 0)

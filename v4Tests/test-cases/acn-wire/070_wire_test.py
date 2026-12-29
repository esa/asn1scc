# The rows of 070_messages.txt decoded with the generated Python code; prints what 070_wire_test.c prints.
# Usage: python3 -I 070_wire_test.py <output directory of asn1scc -python> <070_messages.txt>. Standard library only.
import struct
import sys

sys.path.insert(0, sys.argv[1])

from asn1pylib.asn1src import T070 as T  # noqa: E402
from asn1pylib.asn1python import ACNDecoder, Asn1Exception, UPERDecoder  # noqa: E402
from asn1pylib.asn1python.xer_decoder import XERDecoder  # noqa: E402


def number(v):
    return str(int(v) if isinstance(v, int) else int(bool(v)))  # INTEGER, BOOLEAN


def show(name, v):
    if name.startswith("Rl"):
        return "nan" if v != v else struct.pack(">d", v).hex().upper()
    if name == "Nl":
        return "null"
    if name == "En":
        return str(int(v.val))
    if name == "Str":
        return bytes(v.arr).hex().upper()
    if name in ("Oct", "OctF", "Bit", "BitF", "BitN", "BitA"):
        return bytes(v.arr).hex().upper() + (f"/{v.n_count}" if name in ("Bit", "BitA") else "")
    if name in ("SqBl", "SqF"):
        return ",".join(number(x) for x in v.arr)
    if name in ("SqEn", "SqRef"):
        return ",".join(show("En", x) for x in v.arr)
    if name == "Ch":
        return f"{v.kind.name}={number(v.data)}"
    if name.startswith("Nt"):
        return f"{bytes(int(x) for x in v.v.arr).hex().upper()},{int(v.t)}"
    if name.startswith("Str"):
        return f"{bytes(v.s.arr).hex().upper()},{int(v.t)}"
    if name == "Inner":
        return f"{int(v.a)},{bytes(v.b.arr).hex().upper()}"
    if name == "Cont":
        return f"{number(v.a)},{show('Inner', v.b)},{show('Inner', v.c)},{int(v.d)}"
    if name in ("ContO", "ContB"):
        return f"{int(v.a)},{show('Inner', v.b)},{int(v.c)}"
    if name in ("LstAl", "LstAlW"):
        return f"{int(v.a)},{bytes(int(x) for x in v.b.arr).hex().upper()}"
    if name in ("OptB", "Sq"):
        first, second = (v.x, v.t) if name == "OptB" else (v.a, v.b)
        return ",".join("-" if x is None else number(x) for x in (first, second))
    return number(v)


def decode(name, encoding, message):
    if encoding == "X":
        return show(name, getattr(T, name).decode_xer(XERDecoder.from_buffer(bytearray(message.encode()))))
    codec, method = (ACNDecoder, "decode_acn") if encoding == "A" else (UPERDecoder, "decode_uper")
    decoder = codec.from_buffer(bytearray.fromhex(message))
    value = getattr(getattr(T, name), method)(decoder)
    return f"{show(name, value)} @{decoder.bit_index}"


for line in open(sys.argv[2], encoding="utf-8"):
    line = line.rstrip("\n")
    if line.startswith("#") or "|" not in line:
        print(line)
        continue
    name, encoding, message = line.rsplit("|", 1)[0].split("|", 2)
    try:
        result = decode(name, encoding, message)
    except Asn1Exception:
        result = "REFUSED"
    except Exception as e:  # not an error of the runtime
        result = f"{type(e).__name__}: {e}"
    print(f"{name}|{encoding}|{message}|{result}")

import copy
import dataclasses
import pickle

import pytest

from asn1python.asn1_types import Asn1Base, Asn1Boolean, NullType
from asn1python.codec_uper import UPEREncoder


# GitHub issue 440: copies of values of the wrapper classes, with subclasses as the compiler writes them
class MyBool(Asn1Boolean, Asn1Base):
    def encode_uper(self, codec: UPEREncoder) -> None:
        codec.append_bit(bool(self))


class MyNull(NullType, Asn1Base):
    def encode_uper(self, codec: UPEREncoder) -> None:
        pass


@dataclasses.dataclass
class MySequence(Asn1Base):
    b: MyBool
    n: MyNull

    def encode_uper(self, codec: UPEREncoder) -> None:
        self.b.encode_uper(codec)
        self.n.encode_uper(codec)


def _encoded(v) -> tuple:
    enc = UPEREncoder.of_size(1)
    v.encode_uper(enc)
    return bytes(enc.get_bitstream_buffer()), enc.bit_index


COPIES = [copy.copy, copy.deepcopy] + [
    lambda v, p=p: pickle.loads(pickle.dumps(v, p)) for p in range(2, pickle.HIGHEST_PROTOCOL + 1)]


@pytest.mark.parametrize("make_copy", COPIES)
@pytest.mark.parametrize("value", [
    MyBool(True), MyBool(False), MyNull(), MySequence(MyBool(True), MyNull()), MySequence(MyBool(False), MyNull())])
def test_copy_has_the_class_the_value_and_the_encoding(make_copy, value) -> None:
    res = make_copy(value)
    assert type(res) is type(value)
    assert res == value
    assert _encoded(res) == _encoded(value)


def test_asdict() -> None:
    res = dataclasses.asdict(MySequence(MyBool(True), MyNull()))
    assert res == {"b": True, "n": None}
    assert type(res["b"]) is MyBool and type(res["n"]) is MyNull


def test_boolean_still_delegates_to_bool() -> None:
    assert MyBool(True).bit_length() == 1
    assert not hasattr(MyBool(True), "no_such_attribute")

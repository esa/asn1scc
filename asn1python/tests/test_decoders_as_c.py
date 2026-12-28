"""Messages with fixed bytes, and what the decoders of the C runtime make of them: refused, or the value and the number of
bits read. (Python and C over the same messages with generated code: v4Tests/test-cases/acn-wire/070.)"""
import math
import struct

import pytest

from asn1python.acn_decoder import ACNDecoder
from asn1python.asn1_exceptions import Asn1InvalidValueException
from asn1python.codec_uper import UPERDecoder, UPEREncoder
from asn1python.xer_decoder import XERDecoder

REFUSED = None
Z, CRLF = bytearray(b"\0"), bytearray(b"\r\n")
AA_TRUE, AA_FALSE = bytearray(b"\xaa\xff"), bytearray(b"\xaa\x00")


def _check(result, decoder, expected) -> None:
    if expected is REFUSED:
        assert not result.success and result.decoded_value is None
    else:
        value, bits = expected
        assert result.success, result.error_message
        assert (result.decoded_value, result.bits_consumed, decoder.bit_index) == (value, bits, bits)


@pytest.mark.parametrize("function, args, message, expected", [
    # integers with a length octet: at most 8 octets, 20 BCD digits, 64 bits
    ("dec_int_positive_integer_var_size_length_embedded", (), "00", (0, 8)),
    ("dec_int_positive_integer_var_size_length_embedded", (), "08FFFFFFFFFFFFFFFF", (2 ** 64 - 1, 72)),
    ("dec_int_positive_integer_var_size_length_embedded", (), "09000000000000000001", REFUSED),
    ("dec_int_twos_complement_var_size_length_embedded", (), "00", (0, 8)),
    ("dec_int_twos_complement_var_size_length_embedded", (), "0180", (-128, 16)),
    ("dec_int_twos_complement_var_size_length_embedded", (), "020080", (128, 24)),
    ("dec_int_twos_complement_var_size_length_embedded", (), "088000000000000000", (-2 ** 63, 72)),
    ("dec_int_twos_complement_var_size_length_embedded", (), "09FFFFFFFFFFFFFFFFFF", REFUSED),
    ("dec_int_bcd_var_size_length_embedded", (), "00", (0, 8)),
    ("dec_int_bcd_var_size_length_embedded", (), "1418446744073709551615", (2 ** 64 - 1, 88)),
    ("dec_int_bcd_var_size_length_embedded", (), "1418446744073709551616", REFUSED),
    ("dec_int_bcd_var_size_length_embedded", (), "150000000000000000000010", REFUSED),
    ("dec_uint_ascii_var_size_length_embedded", (), "14" + b"18446744073709551615".hex(), (2 ** 64 - 1, 168)),
    ("dec_uint_ascii_var_size_length_embedded", (), "14" + b"18446744073709551616".hex(), REFUSED),
    ("dec_uint_ascii_var_size_length_embedded", (), "00", REFUSED),
    ("dec_sint_ascii_var_size_length_embedded", (), "022B35", (5, 24)),
    ("dec_sint_ascii_var_size_length_embedded", (), "012B", REFUSED),   # a sign without digits
    ("dec_sint_ascii_const_size", (1,), "2B", REFUSED),
    ("dec_sint_ascii_const_size", (20,), b"-9223372036854775808".hex(), (-2 ** 63, 160)),
    ("dec_sint_ascii_const_size", (20,), b"-9223372036854775809".hex(), REFUSED),
    ("dec_sint_ascii_const_size", (20,), b"+9223372036854775808".hex(), REFUSED),
    # null-terminated: the limit is the value, not the number of digits
    ("dec_int_bcd_var_size_null_terminated", (), "18446744073709551615F0", (2 ** 64 - 1, 84)),
    ("dec_int_bcd_var_size_null_terminated", (), "18446744073709551616F0", REFUSED),
    ("dec_int_bcd_var_size_null_terminated", (), "99999999999999999999F0", REFUSED),
    ("dec_int_bcd_var_size_null_terminated", (), "000000000000000000000000123F", (123, 112)),
    ("dec_int_bcd_var_size_null_terminated", (), "1A3F", REFUSED),
    ("dec_uint_ascii_var_size_null_terminated", (Z,), b"18446744073709551615\0".hex(), (2 ** 64 - 1, 168)),
    ("dec_uint_ascii_var_size_null_terminated", (Z,), b"18446744073709551616\0".hex(), REFUSED),
    ("dec_uint_ascii_var_size_null_terminated", (Z,), b"0000000000000000000000005\0".hex(), (5, 208)),
    ("dec_uint_ascii_var_size_null_terminated", (CRLF,), b"12\r\n".hex(), (12, 32)),
    ("dec_uint_ascii_var_size_null_terminated", (CRLF,), b"1\r2\r\n".hex(), REFUSED),
    ("dec_uint_ascii_var_size_null_terminated", (bytearray(),), "3100", REFUSED),
    ("dec_sint_ascii_var_size_null_terminated", (Z,), b"-9223372036854775808\0".hex(), (-2 ** 63, 168)),
    ("dec_sint_ascii_var_size_null_terminated", (Z,), b"-9223372036854775809\0".hex(), REFUSED),
    ("dec_sint_ascii_var_size_null_terminated", (Z,), b"+9223372036854775808\0".hex(), REFUSED),
    # null-terminated strings: the null characters come after at most max characters
    ("dec_string_ascii_null_terminated", (3, 0), "41424300", ("ABC", 32)),
    ("dec_string_ascii_null_terminated", (3, 0), "4142434400", REFUSED),
    ("dec_string_ascii_null_terminated_mult", (3, Z), "00", ("", 8)),
    ("dec_string_ascii_null_terminated_mult", (3, Z), "4142434400", REFUSED),
    ("dec_string_ascii_null_terminated_mult", (3, CRLF), "4142430D0A", ("ABC", 40)),
    ("dec_string_ascii_null_terminated_mult", (3, CRLF), "414243440D0A", REFUSED),
    ("dec_string_ascii_null_terminated_mult", (3, CRLF), "4142430D", REFUSED),
    # strings whose size is in another field: a size out of range is refused, not cut
    ("dec_string_ascii_external_field_determinant", (3, 3), "41424344", ("ABC", 24)),
    ("dec_string_ascii_external_field_determinant", (3, 4), "41424344", REFUSED),
    ("dec_string_ascii_external_field_determinant", (3, -1), "41424344", REFUSED),
    ("dec_string_char_index_external_field_determinant", (3, bytearray(b"ABCD"), 2), "10", ("AB", 4)),
    ("dec_string_char_index_external_field_determinant", (3, bytearray(b"ABCD"), 4), "1B", REFUSED),
    ("dec_string_char_index_external_field_determinant", (3, bytearray(b"ABCD"), -1), "1B", REFUSED),
    ("dec_ia5_string_char_index_external_field_determinant", (3, 1), "82", ("A", 7)),
    ("dec_ia5_string_char_index_external_field_determinant", (3, 4), "83060C28", REFUSED),
    ("dec_ia5_string_char_index_external_field_determinant", (3, -1), "83060C28", REFUSED),
    # BOOLEAN: two patterns that begin alike
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 16), "AAFF", (True, 16)),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 16), "AA00", (False, 16)),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 16), "AA01", REFUSED),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 9), "AA00", (False, 9)),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 9), "AA80", (True, 9)),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 9), "AB80", REFUSED),
    ("decode_true_false_boolean", (AA_TRUE, AA_FALSE, 16), "AA", REFUSED),
])
def test_acn(function, args, message, expected) -> None:
    decoder = ACNDecoder.from_buffer(bytearray.fromhex(message))
    _check(getattr(decoder, function)(*args), decoder, expected)


@pytest.mark.parametrize("function, min_val, message, expected", [
    ("decode_semi_constrained_pos_whole_number", 5, "08FFFFFFFFFFFFFFFA", (2 ** 64 - 1, 72)),
    ("decode_semi_constrained_pos_whole_number", 5, "08FFFFFFFFFFFFFFFB", REFUSED),
    ("decode_semi_constrained_whole_number", -5, "088000000000000004", (2 ** 63 - 1, 72)),
    ("decode_semi_constrained_whole_number", -5, "088000000000000005", REFUSED),
])
def test_uper_integer_without_upper_limit(function, min_val, message, expected) -> None:
    decoder = UPERDecoder.from_buffer(bytearray.fromhex(message))
    _check(getattr(decoder, function)(min_val), decoder, expected)


@pytest.mark.parametrize("message, value", [
    ("00", 0.0),
    ("0140", math.inf),
    ("0141", -math.inf),
    ("0142", math.nan),
    ("0143", -0.0),
    ("024000", REFUSED),                    # a special value has one octet (X.690 8.5.9)
    ("0243FF", REFUSED),
    ("0144", REFUSED),
    ("03800001", 1.0),
    ("03C00001", -1.0),
    ("0390FF08", 1.0),                      # base 8
    ("03A8FF04", 1.0),                      # base 16, F = 2
    ("03B00101", REFUSED),                  # the reserved base (8.5.7.2)
    ("028005", REFUSED),                    # no mantissa
    ("0180", REFUSED),
    ("0A8000FFFFFFFFFFFFFFFF", 2.0 ** 64),
    ("0B8000000000000000000001", REFUSED),  # 9 octets of mantissa
    ("848000" + "FF" * 130, REFUSED),
    ("0483010001", 1.0),                    # the length of the exponent in an octet of its own (8.5.7.4 d)
    ("0583020000" + "01", 1.0),
    ("0783040000000101", 2.0),
    ("098305000000000001", REFUSED),        # 5 octets of exponent
    ("0483000001", REFUSED),
    ("0183", REFUSED),
    ("0481040001", math.inf),               # 2^1024
    ("04C17FFF01", -math.inf),
    ("04817FFF00", 0.0),
    ("03C00000", -0.0),
    ("0481FBCE01", 5e-324),
    ("0481FBCD01", 0.0),
    ("04C1800001", -0.0),
    ("0A81FB9A10000000000000", 5e-324),
    ("03000001", REFUSED),                  # decimal
    ("038000", REFUSED),                    # the message ends
    ("", REFUSED),
])
def test_real(message, value) -> None:
    decoder = UPERDecoder.from_buffer(bytearray.fromhex(message))
    result = decoder.dec_real()
    if value is REFUSED:
        assert not result.success
    else:
        assert result.success, result.error_message
        assert math.isnan(value) == math.isnan(result.decoded_value)
        assert math.isnan(value) or struct.pack(">d", result.decoded_value) == struct.pack(">d", value)  # also the sign of 0
        assert result.bits_consumed == decoder.bit_index == 4 * len(message)


@pytest.mark.parametrize("value", [5e-324, 1e-310, 2.2250738585072014e-308, 1.7976931348623157e308, -1e-310])
def test_real_limits_round_trip(value) -> None:
    encoder = UPEREncoder.of_size(16)
    assert encoder.enc_real(value).success
    assert encoder.get_decoder().dec_real().decoded_value == value


@pytest.mark.parametrize("function, message, value", [
    ("integer", "<x> 42\n</x>", 42),
    ("integer", "<x>+5</x>", 5),
    ("integer", "<x>-9223372036854775808</x>", -2 ** 63),
    ("integer", "<x>9223372036854775807</x>", 2 ** 63 - 1),
    ("integer", "<x>9223372036854775808</x>", REFUSED),
    ("integer", "<x>1_000</x>", REFUSED),
    ("integer", "<x>\u0664\u0662</x>", REFUSED),
    ("integer", "<x>" + "1" * 5000 + "</x>", REFUSED),
    ("integer", "<x>abc</x>", REFUSED),
    ("integer", "<x/>", REFUSED),
    ("integer", "<x>42<y/></x>", REFUSED),
    ("integer", "<x>4<x>7</x></x>", REFUSED),
    ("integer", '<x a="1">5</x>', REFUSED),
    ("integer", '<x xmlns="urn:y">5</x>', REFUSED),
    ("integer", '<y:x xmlns:y="urn:y">5</y:x>', REFUSED),
    ("integer", "", REFUSED),
    ("integer", "<x>5", REFUSED),
    ("integer", "<x>5</y>", REFUSED),
    ("integer", "<x>5</x>rest", 5),         # what comes after the value is not read
    ("integer", '<?xml version="1.0" encoding="UTF-8"?><x>5</x>', 5),
    ("integer", '<?xml version="1.0" encoding="foo"?><x>5</x>', REFUSED),
    ("integer", '<?xml version="1.0" encoding="shift_jis"?><x>5</x>', REFUSED),
    ("pos_integer", "<x>18446744073709551615</x>", 2 ** 64 - 1),
    ("pos_integer", "<x>18446744073709551616</x>", REFUSED),
    ("pos_integer", "<x>-1</x>", REFUSED),
    ("real", "<x>1.5E3</x>", 1500.0),
    ("real", "<x>-INF</x>", -math.inf),
    ("real", "<x>1e999</x>", REFUSED),
    ("real", "<x>1_0.5</x>", REFUSED),
    ("real", "<x>abc</x>", REFUSED),
    ("boolean", "<x><true/></x>", True),
    ("boolean", "<x> <false></false> </x>", False),
    ("boolean", "<x><bogus/></x>", REFUSED),
    ("boolean", "<x><TRUE/></x>", REFUSED),
    ("boolean", "<x></x>", REFUSED),
    ("boolean", "<x><true/><false/></x>", REFUSED),
    ("boolean", "<x><true/>text</x>", REFUSED),
    ("boolean", "<x>text<true/></x>", REFUSED),
    ("boolean", "<x><true><y/></true></x>", REFUSED),
    ("enumerated", "<x><red/></x>", "red"),
    ("enumerated", "<x><red/><green/></x>", REFUSED),
    ("enumerated", "<x><red>text<y/></red></x>", REFUSED),
    ("null", "<x/>", None),
    ("octet_string", "<x>0 102\nfF</x>", b"\x01\x02\xff"),
    ("octet_string", "<x></x>", b""),
    ("octet_string", "<x>010</x>", REFUSED),
    ("octet_string", "<x>ZZ</x>", REFUSED),
    ("bit_string", "<x>10 10</x>", "1010"),
    ("bit_string", "<x>1020</x>", REFUSED),
    ("string", "<x>a&lt;b </x>", "a<b "),
    ("string", "<x>ab<y>cd</y></x>", REFUSED),
])
def test_xer(function, message, value) -> None:
    decoder = XERDecoder.from_buffer(bytearray(message.encode()))
    decode = getattr(decoder, f"decode_{function}")
    if value is REFUSED and function != "null":
        with pytest.raises(Asn1InvalidValueException):
            decode("x")
    else:
        assert decode("x") == value


def test_xer_null_with_an_element() -> None:
    with pytest.raises(Asn1InvalidValueException):
        XERDecoder.from_buffer(bytearray(b"<x><y/></x>")).decode_null("x")


def test_xer_elements_of_a_sequence_of() -> None:
    """the empty tag: elements that have no tag of their own, as the BOOLEAN ones; the text between them is white space only"""
    decoder = XERDecoder.from_buffer(bytearray(b"<x>\n <true/> <red/>\n</x>"))
    decoder.complex_start("x")
    assert decoder.decode_boolean("") is True
    assert decoder.decode_enumerated("") == "red"
    with pytest.raises(Asn1InvalidValueException):
        decoder.decode_boolean("")
    decoder.complex_end("x")


@pytest.mark.parametrize("message", [
    b"<x><a>5</a><unknown/></x>",
    b"<x><a>5</a><a>6</a></x>",
    b"<x><a>5</a>text</x>",
    b"<x>text<a>5</a></x>",
    b"<x><a>5</a>",
])
def test_xer_end_of_a_sequence(message) -> None:
    decoder = XERDecoder.from_buffer(bytearray(message))
    decoder.complex_start("x")
    assert decoder.decode_integer("a") == 5
    with pytest.raises(Asn1InvalidValueException):
        decoder.complex_end("x")

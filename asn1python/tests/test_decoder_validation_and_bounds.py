"""
Regression tests for ACN, PER/uPER, and XER decoder validation, bounds, and
packaging fixes (adversarial / malformed wire input).

Written with stdlib unittest so they run both directly via `python3 -m unittest`
and under `pytest`.
"""

import math
import pathlib
import tomllib
import unittest

from asn1python.acn_decoder import ACNDecoder
from asn1python.acn_encoder import ACNEncoder
from asn1python.asn1_exceptions import Asn1InvalidValueException
from asn1python.codec import ERROR_INSUFFICIENT_DATA, ERROR_INVALID_VALUE
from asn1python.codec_uper import UPEREncoder
from asn1python.decoder import Decoder
from asn1python.xer_decoder import XERDecoder


class TestAcnVarSizeIntAndDigitBounds(unittest.TestCase):
    def test_twos_complement_var_size_rejects_zero_and_overlong_length(self) -> None:
        # Regression: 0x00 length previously caused ValueError: negative shift count.
        res_zero = ACNDecoder.from_buffer(bytearray([0x00])).dec_int_twos_complement_var_size_length_embedded()
        self.assertFalse(res_zero.success)
        self.assertEqual(res_zero.error_code, ERROR_INVALID_VALUE)

        res_nine = ACNDecoder.from_buffer(
            bytearray([0x09] + [0x00] * 9)
        ).dec_int_twos_complement_var_size_length_embedded()
        self.assertFalse(res_nine.success)
        self.assertEqual(res_nine.error_code, ERROR_INVALID_VALUE)

        res_ff = ACNDecoder.from_buffer(bytearray([0xFF])).dec_int_twos_complement_var_size_length_embedded()
        self.assertFalse(res_ff.success)
        self.assertEqual(res_ff.error_code, ERROR_INVALID_VALUE)

    def test_twos_complement_var_size_valid_boundaries(self) -> None:
        for val in (-(1 << 63), -1, 0, 1, (1 << 63) - 1):
            enc = ACNEncoder.empty()
            self.assertTrue(enc.enc_int_twos_complement_var_size_length_embedded(val).success)
            res = enc.get_decoder().dec_int_twos_complement_var_size_length_embedded()
            self.assertTrue(res.success)
            self.assertEqual(res.decoded_value, val)

    def test_positive_int_var_size_rejects_zero_and_overlong_length(self) -> None:
        res_zero = ACNDecoder.from_buffer(bytearray([0x00])).dec_int_positive_integer_var_size_length_embedded()
        self.assertFalse(res_zero.success)
        self.assertEqual(res_zero.error_code, ERROR_INVALID_VALUE)

        res_nine = ACNDecoder.from_buffer(
            bytearray([0x09] + [0x01] * 9)
        ).dec_int_positive_integer_var_size_length_embedded()
        self.assertFalse(res_nine.success)
        self.assertEqual(res_nine.error_code, ERROR_INVALID_VALUE)

        enc = ACNEncoder.empty()
        self.assertTrue(enc.enc_int_positive_integer_var_size_length_embedded((1 << 64) - 1).success)
        res = enc.get_decoder().dec_int_positive_integer_var_size_length_embedded()
        self.assertTrue(res.success)
        self.assertEqual(res.decoded_value, (1 << 64) - 1)

    def test_bcd_var_size_length_embedded_bounds(self) -> None:
        res_zero = ACNDecoder.from_buffer(bytearray([0x00])).dec_int_bcd_var_size_length_embedded()
        self.assertFalse(res_zero.success)
        self.assertEqual(res_zero.error_code, ERROR_INVALID_VALUE)

        res_over = ACNDecoder.from_buffer(
            bytearray([21] + [0x11] * 11)
        ).dec_int_bcd_var_size_length_embedded()
        self.assertFalse(res_over.success)
        self.assertEqual(res_over.error_code, ERROR_INVALID_VALUE)

        # Max valid 20 nibbles (UINT64_MAX = 18446744073709551615)
        enc = ACNEncoder.empty()
        max_u64 = (1 << 64) - 1
        self.assertTrue(enc.enc_int_bcd_var_size_length_embedded(max_u64).success)
        res = enc.get_decoder().dec_int_bcd_var_size_length_embedded()
        self.assertTrue(res.success)
        self.assertEqual(res.decoded_value, max_u64)

    def test_bcd_var_size_null_terminated_caps_digits(self) -> None:
        # 20 digits + 0xF succeeds
        enc = ACNEncoder.empty()
        max_u64 = (1 << 64) - 1
        self.assertTrue(enc.enc_int_bcd_var_size_null_terminated(max_u64).success)
        res_ok = enc.get_decoder().dec_int_bcd_var_size_null_terminated()
        self.assertTrue(res_ok.success)
        self.assertEqual(res_ok.decoded_value, max_u64)

        # Bare 0xF terminator (C RTL zero encoding) succeeds as 0
        res_bare_f = ACNDecoder.from_buffer(bytearray([0xF0])).dec_int_bcd_var_size_null_terminated()
        self.assertTrue(res_bare_f.success)
        self.assertEqual(res_bare_f.decoded_value, 0)

        # 21 digits before 0xF is rejected to prevent unbounded bignum CPU growth
        buf_21_digits = bytearray([0x00] * 10 + [0x0F])
        res_21 = ACNDecoder.from_buffer(buf_21_digits).dec_int_bcd_var_size_null_terminated()
        self.assertFalse(res_21.success)
        self.assertEqual(res_21.error_code, ERROR_INVALID_VALUE)

    def test_ascii_int_null_terminated_caps_digits_and_rejects_empty_terminator(self) -> None:
        # Empty terminator must be rejected cleanly
        res_empty_uint = ACNDecoder.from_buffer(bytearray(b"123")).dec_uint_ascii_var_size_null_terminated(bytearray())
        self.assertFalse(res_empty_uint.success)
        res_empty_sint = ACNDecoder.from_buffer(bytearray(b"+123")).dec_sint_ascii_var_size_null_terminated(bytearray())
        self.assertFalse(res_empty_sint.success)

        # Exceeding digit cap (256 digits) is rejected cleanly
        huge_uint = bytearray(b"9" * 256 + b"\x00")
        res_huge_uint = ACNDecoder.from_buffer(huge_uint).dec_uint_ascii_var_size_null_terminated(bytearray(b"\x00"))
        self.assertFalse(res_huge_uint.success)
        self.assertEqual(res_huge_uint.error_code, ERROR_INVALID_VALUE)

        huge_sint = bytearray(b"-" + b"9" * 256 + b"\x00")
        res_huge_sint = ACNDecoder.from_buffer(huge_sint).dec_sint_ascii_var_size_null_terminated(bytearray(b"\x00"))
        self.assertFalse(res_huge_sint.success)
        self.assertEqual(res_huge_sint.error_code, ERROR_INVALID_VALUE)

        # 255 digits still succeeds
        valid_255 = bytearray(b"1" + b"0" * 254 + b"\x00")
        res_ok = ACNDecoder.from_buffer(valid_255).dec_uint_ascii_var_size_null_terminated(bytearray(b"\x00"))
        self.assertTrue(res_ok.success)
        self.assertEqual(res_ok.decoded_value, 10**254)


class TestAcnStringValidation(unittest.TestCase):
    def test_null_terminated_rejects_missing_terminator(self) -> None:
        # Regression: previously returned success=True with max_len + 1 chars ("ABCD").
        res_over = ACNDecoder.from_buffer(bytearray(b"ABCD\x00")).dec_string_ascii_null_terminated(3, 0)
        self.assertFalse(res_over.success)
        self.assertEqual(res_over.error_code, ERROR_INVALID_VALUE)

        res_absent = ACNDecoder.from_buffer(bytearray(b"ABCD")).dec_string_ascii_null_terminated(3, 0)
        self.assertFalse(res_absent.success)

        res_zero_over = ACNDecoder.from_buffer(bytearray(b"A\x00")).dec_string_ascii_null_terminated(0, 0)
        self.assertFalse(res_zero_over.success)

        res_neg = ACNDecoder.from_buffer(bytearray(b"\x00")).dec_string_ascii_null_terminated(-1, 0)
        self.assertFalse(res_neg.success)

        res_ok = ACNDecoder.from_buffer(bytearray(b"ABC\x00")).dec_string_ascii_null_terminated(3, 0)
        self.assertTrue(res_ok.success)
        self.assertEqual(res_ok.decoded_value, "ABC")
        self.assertEqual(res_ok.bits_consumed, 32)

    def test_null_terminated_mult_rejects_missing_terminator(self) -> None:
        term = bytearray(b"\x00\x01")
        res_over = ACNDecoder.from_buffer(bytearray(b"ABCD\x00\x01")).dec_string_ascii_null_terminated_mult(3, term)
        self.assertFalse(res_over.success)
        self.assertEqual(res_over.error_code, ERROR_INVALID_VALUE)

        res_absent = ACNDecoder.from_buffer(bytearray(b"ABCDEF")).dec_string_ascii_null_terminated_mult(3, term)
        self.assertFalse(res_absent.success)

        res_zero_over = ACNDecoder.from_buffer(bytearray(b"A\x00\x01")).dec_string_ascii_null_terminated_mult(0, term)
        self.assertFalse(res_zero_over.success)

        res_neg = ACNDecoder.from_buffer(bytearray(b"\x00\x01")).dec_string_ascii_null_terminated_mult(-1, term)
        self.assertFalse(res_neg.success)

        res_ok = ACNDecoder.from_buffer(bytearray(b"ABC\x00\x01")).dec_string_ascii_null_terminated_mult(3, term)
        self.assertTrue(res_ok.success)
        self.assertEqual(res_ok.decoded_value, "ABC")
        self.assertEqual(res_ok.bits_consumed, 40)

    def test_external_field_determinant_rejects_out_of_range_instead_of_clamping(self) -> None:
        res_ascii_over = ACNDecoder.from_buffer(bytearray(b"ABCDE")).dec_string_ascii_external_field_determinant(3, 4)
        self.assertFalse(res_ascii_over.success)
        self.assertEqual(res_ascii_over.error_code, ERROR_INVALID_VALUE)

        res_ascii_neg = ACNDecoder.from_buffer(bytearray(b"ABCDE")).dec_string_ascii_external_field_determinant(3, -1)
        self.assertFalse(res_ascii_neg.success)

        charset = bytearray(b"AB")
        res_ci_over = ACNDecoder.from_buffer(bytearray([0x00, 0xFF])).dec_string_char_index_external_field_determinant(
            3, charset, 4
        )
        self.assertFalse(res_ci_over.success)
        self.assertEqual(res_ci_over.error_code, ERROR_INVALID_VALUE)

        res_ia5_over = ACNDecoder.from_buffer(bytearray(b"ABCDE")).dec_ia5_string_char_index_external_field_determinant(
            3, 4
        )
        self.assertFalse(res_ia5_over.success)
        self.assertEqual(res_ia5_over.error_code, ERROR_INVALID_VALUE)


class TestAcnBitPatternAndBoolean(unittest.TestCase):
    def test_read_bit_pattern_rejects_truncated_stream(self) -> None:
        # Regression: empty stream previously read 0 bits and matched 0x00 pattern as True!
        res_empty = ACNDecoder.from_buffer(bytearray()).read_bit_pattern(bytearray([0x00]), 8)
        self.assertFalse(res_empty.success)
        self.assertEqual(res_empty.error_code, ERROR_INSUFFICIENT_DATA)

        res_short = ACNDecoder.from_buffer(bytearray([0xFF])).read_bit_pattern(bytearray([0xFF, 0x00]), 12)
        self.assertFalse(res_short.success)
        self.assertEqual(res_short.error_code, ERROR_INSUFFICIENT_DATA)

        res_neg = ACNDecoder.from_buffer(bytearray([0xFF])).read_bit_pattern(bytearray([0xFF]), -1)
        self.assertFalse(res_neg.success)

        res_short_pat = ACNDecoder.from_buffer(bytearray([0xFF])).read_bit_pattern(bytearray(), 8)
        self.assertFalse(res_short_pat.success)

        res_match = ACNDecoder.from_buffer(bytearray([0xA0])).read_bit_pattern(bytearray([0xA0]), 3)
        self.assertTrue(res_match.success)
        self.assertTrue(res_match.decoded_value)

        res_mismatch = ACNDecoder.from_buffer(bytearray([0x80])).read_bit_pattern(bytearray([0xA0]), 3)
        self.assertTrue(res_mismatch.success)
        self.assertFalse(res_mismatch.decoded_value)

        # Unaligned stream: 3 prefix bits (0b101) + 10-bit pattern (0xAA, 0b11...)
        enc = ACNEncoder.empty()
        self.assertTrue(enc.append_bits(bytearray([0xA0]), 3).success)
        self.assertTrue(enc.append_bits(bytearray([0xAA, 0xC0]), 10).success)
        dec = enc.get_decoder()
        self.assertTrue(dec.read_bit_pattern(bytearray([0xA0]), 3).decoded_value)
        res_unaligned = dec.read_bit_pattern(bytearray([0xAA, 0xC0]), 10)
        self.assertTrue(res_unaligned.success)
        self.assertTrue(res_unaligned.decoded_value)
        self.assertEqual(res_unaligned.bits_consumed, 10)

    def test_decode_true_false_boolean_shared_prefix_and_truncation(self) -> None:
        true_pat = bytearray([0xAA, 0xFF])
        false_pat = bytearray([0xAA, 0x00])

        res_true = ACNDecoder.from_buffer(bytearray([0xAA, 0xFF])).decode_true_false_boolean(true_pat, false_pat, 16)
        self.assertTrue(res_true.success)
        self.assertTrue(res_true.decoded_value)

        # Regression: previously decided on byte 0 (0xAA == true_pat[0]) and rejected false_pat!
        res_false = ACNDecoder.from_buffer(bytearray([0xAA, 0x00])).decode_true_false_boolean(true_pat, false_pat, 16)
        self.assertTrue(res_false.success)
        self.assertFalse(res_false.decoded_value)

        # Partial trailing bits with shared prefix
        true_12 = bytearray([0xAA, 0xF0])
        false_12 = bytearray([0xAA, 0x00])
        res_false_12 = ACNDecoder.from_buffer(bytearray([0xAA, 0x00])).decode_true_false_boolean(true_12, false_12, 12)
        self.assertTrue(res_false_12.success)
        self.assertFalse(res_false_12.decoded_value)

        res_neither = ACNDecoder.from_buffer(bytearray([0xAA, 0x0F])).decode_true_false_boolean(true_pat, false_pat, 16)
        self.assertFalse(res_neither.success)

        # Truncated stream must fail even when false_pat starts with 0x00
        res_empty = ACNDecoder.from_buffer(bytearray()).decode_true_false_boolean(
            bytearray([0xFF]), bytearray([0x00]), 8
        )
        self.assertFalse(res_empty.success)
        self.assertEqual(res_empty.error_code, ERROR_INSUFFICIENT_DATA)

        # Ambiguous identical patterns and non-positive bit counts must fail
        res_ambig = ACNDecoder.from_buffer(bytearray([0xAA])).decode_true_false_boolean(
            bytearray([0xAA]), bytearray([0xAA]), 8
        )
        self.assertFalse(res_ambig.success)

        res_zero_bits = ACNDecoder.from_buffer(bytearray([0xAA])).decode_true_false_boolean(
            bytearray([0xAA]), bytearray([0x00]), 0
        )
        self.assertFalse(res_zero_bits.success)


class TestPerRealValidation(unittest.TestCase):
    def test_dec_real_rejects_exponent_overflow(self) -> None:
        # length=4, header=0x81 (base 2, exp_len=2), exp=0x7FFF (32767), mantissa=0x01
        res = Decoder.from_buffer(bytearray([0x04, 0x81, 0x7F, 0xFF, 0x01])).dec_real()
        self.assertFalse(res.success)
        self.assertEqual(res.error_code, ERROR_INVALID_VALUE)

        # Base 16 exponent overflow: length=4, header=0xA1 (base 16, exp_len=2), exp=0x0200 (512 * 4 = 2048), man=0x01
        res_b16 = Decoder.from_buffer(bytearray([0x04, 0xA1, 0x02, 0x00, 0x01])).dec_real()
        self.assertFalse(res_b16.success)
        self.assertEqual(res_b16.error_code, ERROR_INVALID_VALUE)

    def test_dec_real_rejects_reserved_base_0x30(self) -> None:
        # header=0xB0 has bits 5-4 == 11 (reserved base)
        res = Decoder.from_buffer(bytearray([0x03, 0xB0, 0x00, 0x01])).dec_real()
        self.assertFalse(res.success)
        self.assertEqual(res.error_code, ERROR_INVALID_VALUE)

    def test_dec_real_validates_special_values_length_one(self) -> None:
        for hdr, check in [
            (0x40, lambda v: v == math.inf),
            (0x41, lambda v: v == -math.inf),
            (0x42, math.isnan),
            (0x43, lambda v: v == 0.0 and math.copysign(1.0, v) == -1.0),
        ]:
            ok = Decoder.from_buffer(bytearray([0x01, hdr])).dec_real()
            self.assertTrue(ok.success)
            self.assertTrue(check(ok.decoded_value))

            bad = Decoder.from_buffer(bytearray([0x02, hdr, 0x00])).dec_real()
            self.assertFalse(bad.success)
            self.assertEqual(bad.error_code, ERROR_INVALID_VALUE)

    def test_dec_real_handles_zero_byte_and_zero_value_mantissa_safely(self) -> None:
        # 0-byte mantissa (exp_len == length - 1) must be rejected cleanly
        res_zero_man = Decoder.from_buffer(bytearray([0x02, 0x80, 0x05])).dec_real()
        self.assertFalse(res_zero_man.success)
        self.assertEqual(res_zero_man.error_code, ERROR_INVALID_VALUE)

        res_zero_man_big_exp = Decoder.from_buffer(bytearray([0x04, 0x82, 0x7F, 0xFF, 0xFF])).dec_real()
        self.assertFalse(res_zero_man_big_exp.success)
        self.assertEqual(res_zero_man_big_exp.error_code, ERROR_INVALID_VALUE)

        # 1-byte zero mantissa with large exponent must not crash or become NaN
        res_zero_val = Decoder.from_buffer(bytearray([0x04, 0x81, 0x7F, 0xFF, 0x00])).dec_real()
        self.assertTrue(res_zero_val.success)
        self.assertEqual(res_zero_val.decoded_value, 0.0)
        self.assertEqual(math.copysign(1.0, res_zero_val.decoded_value), 1.0)

        res_neg_zero_val = Decoder.from_buffer(bytearray([0x04, 0xC1, 0x7F, 0xFF, 0x00])).dec_real()
        self.assertTrue(res_neg_zero_val.success)
        self.assertEqual(res_neg_zero_val.decoded_value, 0.0)
        self.assertEqual(math.copysign(1.0, res_neg_zero_val.decoded_value), -1.0)

        # Over-long (> 8 byte) mantissa must be rejected cleanly (no int-to-float OverflowError)
        res_huge_man = Decoder.from_buffer(bytearray([11, 0x80, 0x00] + [0xFF] * 9)).dec_real()
        self.assertFalse(res_huge_man.success)

    def test_dec_real_subnormal_roundtrip_and_explicit_exp_len(self) -> None:
        enc = UPEREncoder.empty()
        self.assertTrue(enc.enc_real(5e-324).success)
        res = enc.get_decoder().dec_real()
        self.assertTrue(res.success)
        self.assertEqual(res.decoded_value, 5e-324)

        # X.690 8.5.7.4d explicit exponent length: header=0x83, explicit_len=1, exp=0, man=1 -> 1.0
        res_exp4 = Decoder.from_buffer(bytearray([0x04, 0x83, 0x01, 0x00, 0x01])).dec_real()
        self.assertTrue(res_exp4.success)
        self.assertEqual(res_exp4.decoded_value, 1.0)

        # Invalid explicit exponent length 0
        res_exp4_bad = Decoder.from_buffer(bytearray([0x04, 0x83, 0x00, 0x00, 0x01])).dec_real()
        self.assertFalse(res_exp4_bad.success)

        # Base 8 (0x10), base 16 (0x20), scaling factor F=2 (0x08 -> *4), negative exponent
        # header=0x90 (base 8, exp_len=1), exp=-1 (0xFF), man=8 -> 8 * 8^(-1) = 1.0
        res_b8 = Decoder.from_buffer(bytearray([0x03, 0x90, 0xFF, 0x08])).dec_real()
        self.assertTrue(res_b8.success)
        self.assertEqual(res_b8.decoded_value, 1.0)

        # header=0xA8 (base 16, F=2 -> factor 4, exp_len=1), exp=-1 (0xFF), man=4 -> 4 * 4 * 16^(-1) = 1.0
        res_b16_f = Decoder.from_buffer(bytearray([0x03, 0xA8, 0xFF, 0x04])).dec_real()
        self.assertTrue(res_b16_f.success)
        self.assertEqual(res_b16_f.decoded_value, 1.0)

        # Truncated binary REAL
        res_trunc = Decoder.from_buffer(bytearray([0x03, 0x80, 0x00])).dec_real()
        self.assertFalse(res_trunc.success)
        self.assertEqual(res_trunc.error_code, ERROR_INSUFFICIENT_DATA)


class TestXerDecoderHardening(unittest.TestCase):
    def test_decode_boolean_rejects_bogus_tags_and_eof(self) -> None:
        for xml in (b"<b><bogus/></b>", b"<b><TRUE/></b>", b"<b></b>", b"<b><true><x/></true></b>", b"<b><true/><false/></b>"):
            with self.assertRaises(Asn1InvalidValueException):
                XERDecoder.from_buffer(bytearray(xml)).decode_boolean("b")

        # Empty-tag mode
        with self.assertRaises(Asn1InvalidValueException):
            XERDecoder.from_buffer(bytearray(b"<bogus/>")).decode_boolean("")

        dec = XERDecoder.from_buffer(bytearray(b"<wrap></wrap>"))
        dec.complex_start("wrap")
        with self.assertRaises(Asn1InvalidValueException):
            dec.decode_boolean("")

        self.assertTrue(XERDecoder.from_buffer(bytearray(b"<true/>")).decode_boolean(""))
        self.assertFalse(XERDecoder.from_buffer(bytearray(b"<false/>")).decode_boolean(""))

    def test_read_text_element_rejects_unexpected_child_and_clears_elements(self) -> None:
        for xml in (b"<age><bogus>42</bogus></age>", b"<age>42<bogus/></age>", b"<age><age><bogus/></age></age>"):
            with self.assertRaises(Asn1InvalidValueException):
                XERDecoder.from_buffer(bytearray(xml)).read_text_element("age")

        # Null with child element must also be rejected
        with self.assertRaises(Asn1InvalidValueException):
            XERDecoder.from_buffer(bytearray(b"<n><bogus/></n>")).decode_null("n")

        # Verify skipped same-named elements are cleared (no retained child text)
        dec = XERDecoder.from_buffer(bytearray(b"<outer><outer>inner</outer></outer>"))
        el = dec._lookahead[1]
        self.assertEqual(dec.read_text_element("outer"), "")
        self.assertEqual(len(el), 0)
        self.assertIsNone(el.text)

    def test_malformed_xml_and_value_errors_raise_asn1_invalid_value(self) -> None:
        for bad_xml in (b"", b"<unclosed", b"<a/><b/>", b"<a>\x80</a>", b"<a>123</wrong>"):
            with self.assertRaises(Asn1InvalidValueException):
                dec = XERDecoder.from_buffer(bytearray(bad_xml))
                dec.decode_integer("a")

        for bad_int in (b"<a>abc</a>", b"<a></a>", b"<a>" + b"1" * 5000 + b"</a>"):
            with self.assertRaises(Asn1InvalidValueException):
                XERDecoder.from_buffer(bytearray(bad_int)).decode_integer("a")

        for bad_real in (b"<a>abc</a>", b"<a></a>"):
            with self.assertRaises(Asn1InvalidValueException):
                XERDecoder.from_buffer(bytearray(bad_real)).decode_real("a")

        for bad_hex in (b"<a>ZZZZ</a>", b"<a>ABC</a>"):
            with self.assertRaises(Asn1InvalidValueException):
                XERDecoder.from_buffer(bytearray(bad_hex)).decode_octet_string("a")

        with self.assertRaises(Asn1InvalidValueException):
            XERDecoder.from_buffer(bytearray(b"<a>1020</a>")).decode_bit_string("a")


class TestPyprojectDependencies(unittest.TestCase):
    def test_pytest_not_in_production_dependencies(self) -> None:
        pyproject_path = pathlib.Path(__file__).resolve().parents[1] / "pyproject.toml"
        data = tomllib.loads(pyproject_path.read_text(encoding="utf-8"))
        deps = data["project"]["dependencies"]
        dev_deps = data["project"]["optional-dependencies"]["dev"]
        self.assertFalse(any(d.startswith("pytest") for d in deps))
        self.assertTrue(any(d.startswith("pytest") for d in dev_deps))


if __name__ == "__main__":
    unittest.main()

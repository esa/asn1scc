#!/usr/bin/env python3
"""Unit tests for the exemption checks of classifyStatements.py (stdlib only).

Each exemption of Docs/statement-coverage-exemptions.md must accept its own
generated shape and reject every near miss, because a wrong acceptance would
count a reachable statement as proven unreachable."""
from pathlib import Path
import re
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parent))
from classifyStatements import exemption_mismatches, function_kind, proven_unreachable  # noqa: E402

UPER_ENUM = """\
{
    asn1SccSint enumIndex;
    ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &enumIndex, 0, 2);
    *pErrCode = ret ? 0 : ERR_UPER_DECODE_COLOR;
    if (ret) {
        switch(enumIndex)
        {
            case 0:
                (*(pVal)) = red;
                break;
            case 1:
                (*(pVal)) = green;
                break;
            case 2:
                (*(pVal)) = blue;
                break;
            default:                        /*COVERAGE_IGNORE*/
                *pErrCode = ERR_UPER_DECODE_COLOR;     /*COVERAGE_IGNORE*/
                ret = FALSE;                /*COVERAGE_IGNORE*/
        }
    }
}"""

# A CHOICE whose second alternative holds an ENUMERATED: the outer default arm
# must be checked against the outer switch, not the nearest (inner) one.
UPER_CHOICE = """\
ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &Shape_index_tmp, 0, 1);
*pErrCode = ret ? 0 : ERR_UPER_DECODE_SHAPE;
if (ret) {
    switch(Shape_index_tmp)
    {
    case 0:
        pVal->kind = circle_PRESENT;
        break;
    case 1:
        pVal->kind = color_PRESENT;
        {
            asn1SccSint enumIndex;
            ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &enumIndex, 0, 4);
            if (ret) {
                switch(enumIndex)
                {
                    case 0:
                        pVal->u.color = red;
                        break;
                    default:                        /*COVERAGE_IGNORE*/
                        ret = FALSE;                /*COVERAGE_IGNORE*/
                }
            }
        }
        break;
    default:                        /*COVERAGE_IGNORE*/
        *pErrCode = ERR_UPER_DECODE_SHAPE;     /*COVERAGE_IGNORE*/
        ret = FALSE;                /*COVERAGE_IGNORE*/
    }
}  /*COVERAGE_IGNORE*/"""

ACN_ENUM = """\
ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, (&(intVal_pVal)), 0, 1);
*pErrCode = ret ? 0 : ERR_ACN_DECODE_MYPDU;
if (ret) {
    switch (intVal_pVal) {
        case 0:
            (*(pVal)) = MyPDU_alpha;
            break;
        case 1:
            (*(pVal)) = MyPDU_beta;
            break;
    default:                                    /*COVERAGE_IGNORE*/
        ret = FALSE;                            /*COVERAGE_IGNORE*/
        *pErrCode = ERR_ACN_DECODE_MYPDU;                 /*COVERAGE_IGNORE*/
    }
} /*COVERAGE_IGNORE*/"""

ADA_ACN_ENUM = """\
    result.ErrorCode := ERR_ACN_DECODE_MYPDU;
    adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber(bs, intVal_val, 0, 1, 1, result.Success);
    if result.Success then
        case intVal_val is
            when 0 => val := MyPDU_alpha;
            when 1 => val := MyPDU_beta;
        when others =>                                  -- COVERAGE_IGNORE
            val := MyPDU_alpha;                         -- COVERAGE_IGNORE
            result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => ERR_ACN_DECODE_MYPDU);    -- COVERAGE_IGNORE
        end case;
    else
        val := MyPDU_alpha;                             -- COVERAGE_IGNORE
    end if;"""

# Coverage step 14c2a: the value read with a _FullRange twin (no Result, no success branch).
ADA_ACN_ENUM_FULL = """\
    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    -- cannot fail, no result to check: every bit pattern of the field is a valid value
    adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize_FullRange(bs, intVal_val, 2);
    case intVal_val is
        when 0 => val := red;
        when 1 => val := green;
        when 2 => val := blue;
        when 3 => val := black;
    when others => pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-001: x");    -- COVERAGE_IGNORE
        -- unreachable: the read returns only the values of the field, each of them an item
        val := red; pragma Annotate (Xcov, Exempt_Off);                       -- COVERAGE_IGNORE
    end case;"""

CHAR_GUARD = """\
asn1SccSint charIndex = 0;
ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &charIndex, 0, 2);
*pErrCode = ret ? 0 : ERR_UPER_DECODE_SHAPE_LABEL;
if (ret && (charIndex < 0 || charIndex > 2)) { ret = FALSE; *pErrCode = ERR_UPER_DECODE_SHAPE_LABEL; }
pVal->u.label[i1] = ret ? allowedCharSet[charIndex] : '\\0' ;"""


def line_of(lines, text, occurrence=1):
    """1-based number of the `occurrence`-th line containing `text`."""
    seen = 0
    for number, line in enumerate(lines, 1):
        if text in line:
            seen += 1
            if seen == occurrence:
                return number
    raise AssertionError(f"{text!r} not found")


def check(source, text, occurrence=1, src=None, language="c"):
    lines = source.splitlines()
    first = line_of(lines, text, occurrence)
    return proven_unreachable(language, lines, first, src if src is not None else text)


class Mismatch(unittest.TestCase):
    def test_region_and_classifier_must_agree(self):
        rows = [{"exempted": True, "proven": "ASN1SCC-COV-001"}, {"exempted": False, "proven": ""},
                {"exempted": None, "proven": "ASN1SCC-COV-001"},  # run measured before step 07
                {"exempted": True, "proven": ""}, {"exempted": False, "proven": "ASN1SCC-COV-003"}]
        self.assertEqual(exemption_mismatches(rows), rows[3:])


class Cov001(unittest.TestCase):
    def test_uper_enum_default_is_proven(self):
        self.assertEqual(check(UPER_ENUM, "*pErrCode = ERR_UPER_DECODE_COLOR;"), "ASN1SCC-COV-001")
        self.assertEqual(check(UPER_ENUM, "ret = FALSE;"), "ASN1SCC-COV-001")

    def test_marked_shape_with_slim_decoder_is_proven(self):
        # Exemption markers on the arm lines (step 07) and the UInt8 / Int16 ... wrappers.
        source = (UPER_ENUM.replace("BitStream_DecodeConstraintWholeNumber(", "BitStream_DecodeConstraintWholeNumberInt8(")
                  .replace("default:                        /*COVERAGE_IGNORE*/",
                           'default: /*COVERAGE_IGNORE*/ /* GNATCOV_EXEMPT_ON "ASN1SCC-COV-001: x" */')
                  .replace("ret = FALSE;                /*COVERAGE_IGNORE*/",
                           "ret = FALSE; /*COVERAGE_IGNORE*/ /* GNATCOV_EXEMPT_OFF */"))
        self.assertEqual(check(source, "ret = FALSE;"), "ASN1SCC-COV-001")

    def test_other_suffix_is_not_proven(self):
        source = UPER_ENUM.replace("BitStream_DecodeConstraintWholeNumber(", "BitStream_DecodeConstraintWholeNumberInt64(")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_missing_case_is_not_proven(self):
        source = UPER_ENUM.replace("            case 2:\n", "")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_wider_decoded_range_is_not_proven(self):
        source = UPER_ENUM.replace("&enumIndex, 0, 2)", "&enumIndex, 0, 3)")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_other_decoder_is_not_proven(self):
        # A fixed-size ACN integer admits every value of its bit width.
        source = UPER_ENUM.replace("BitStream_DecodeConstraintWholeNumber(pBitStrm, &enumIndex, 0, 2)",
                                   "Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, &enumIndex)")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_selector_assigned_after_decode_is_not_proven(self):
        source = UPER_ENUM.replace("    if (ret) {\n", "    enumIndex = enumIndex + 1;\n    if (ret) {\n", 1)
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_other_selector_is_not_proven(self):
        source = UPER_ENUM.replace("switch(enumIndex)", "switch(otherIndex)")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_outer_choice_default_uses_outer_switch(self):
        self.assertEqual(check(UPER_CHOICE, "*pErrCode = ERR_UPER_DECODE_SHAPE;"), "ASN1SCC-COV-001")
        # The inner switch has only case 0 for 0..4: not proven.
        self.assertEqual(check(UPER_CHOICE, "ret = FALSE;", 1), "")

    def test_acn_pos_whole_number_is_proven(self):
        self.assertEqual(check(ACN_ENUM, "ret = FALSE;"), "ASN1SCC-COV-001")

    def test_sparse_acn_values_are_not_proven(self):
        source = ACN_ENUM.replace("case 1:", "case 5:").replace("0, 1);", "0, 5);")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_c_shape_is_not_classified_as_ada(self):
        self.assertEqual(check(UPER_ENUM, "ret = FALSE;", language="Ada"), "")


C_FIXED_SIZE_ENUM = """\
ret = Acn_Dec_Int_PositiveInteger_ConstSize(pBitStrm, (&(intVal_pVal)), 1);
*pErrCode = ret ? 0 : ERR_ACN_DECODE_DELIVERYCODE;
if (ret) {
    switch (intVal_pVal) {
        case 0:
            (*(pVal)) = data_complete;
            break;
        case 1:
            (*(pVal)) = data_incomplete;
            break;
    default:                                    /*COVERAGE_IGNORE*/
        ret = FALSE;                            /*COVERAGE_IGNORE*/
        *pErrCode = ERR_ACN_DECODE_DELIVERYCODE;                 /*COVERAGE_IGNORE*/
    }
} /*COVERAGE_IGNORE*/"""


class Cov003(unittest.TestCase):
    def test_every_value_of_the_width_has_a_case(self):
        self.assertEqual(check(C_FIXED_SIZE_ENUM, "ret = FALSE;"), "ASN1SCC-COV-003")

    def test_wider_encoding_is_not_proven(self):
        source = C_FIXED_SIZE_ENUM.replace("(&(intVal_pVal)), 1);", "(&(intVal_pVal)), 2);")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_eight_bit_variant_needs_256_cases(self):
        source = C_FIXED_SIZE_ENUM.replace("ConstSize(pBitStrm, (&(intVal_pVal)), 1)", "ConstSize_8(pBitStrm, (&(intVal_pVal)))")
        self.assertEqual(check(source, "ret = FALSE;"), "")

    def test_signed_decoder_is_not_proven(self):
        source = C_FIXED_SIZE_ENUM.replace("Acn_Dec_Int_PositiveInteger_ConstSize", "Acn_Dec_Int_TwosComplement_ConstSize")
        self.assertEqual(check(source, "ret = FALSE;"), "")


class Cov001Ada(unittest.TestCase):
    ARM = "val := MyPDU_alpha;                         -- COVERAGE_IGNORE"

    def test_dense_acn_enum_others_is_proven(self):
        self.assertEqual(check(ADA_ACN_ENUM, self.ARM, language="Ada"), "ASN1SCC-COV-001")
        self.assertEqual(check(ADA_ACN_ENUM, "result := adaasn1rtl", language="Ada"), "ASN1SCC-COV-001")

    def test_marked_shape_with_slim_decoder_is_proven(self):
        source = (ADA_ACN_ENUM.replace("UPER_Dec_ConstraintPosWholeNumber(", "UPER_Dec_ConstraintPosWholeNumberUInt8(")
                  .replace("when others =>  ", 'when others => pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-001: x");')
                  .replace("ErrorCode => ERR_ACN_DECODE_MYPDU);", "ErrorCode => ERR_ACN_DECODE_MYPDU); pragma Annotate (Xcov, Exempt_Off);"))
        self.assertIn("Exempt_On", source)
        self.assertEqual(check(source, self.ARM, language="Ada"), "ASN1SCC-COV-001")
        self.assertEqual(check(source, "result := adaasn1rtl", language="Ada"), "ASN1SCC-COV-001")

    def test_full_range_twin_without_success_branch_is_proven(self):
        arm = "val := red; pragma"
        self.assertEqual(check(ADA_ACN_ENUM_FULL, arm, language="Ada"), "ASN1SCC-COV-001")
        for twin in ("Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange(bs, intVal_val)",
                     "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRangeUInt16(bs, intVal_val)",
                     "UPER_Dec_ConstraintPosWholeNumber_FullRange(bs, intVal_val, 0, 2)"):
            source = ADA_ACN_ENUM_FULL.replace("Acn_Dec_Int_PositiveInteger_ConstSize_FullRange(bs, intVal_val, 2)", twin)
            expected = "ASN1SCC-COV-001" if twin.startswith("UPER") else ""   # 8 / 16 bits: 4 choices do not cover them
            self.assertEqual(check(source, arm, language="Ada"), expected, twin)

    def test_full_range_twin_wider_than_choices_is_not_proven(self):
        source = ADA_ACN_ENUM_FULL.replace("intVal_val, 2);", "intVal_val, 3);")
        self.assertEqual(check(source, "val := red; pragma", language="Ada"), "")
        source = ADA_ACN_ENUM_FULL.replace("UPER", "UPER").replace(
            "Acn_Dec_Int_PositiveInteger_ConstSize_FullRange(bs, intVal_val, 2)",
            "UPER_Dec_ConstraintPosWholeNumber_FullRange(bs, intVal_val, 1, 2)")
        self.assertEqual(check(source, "val := red; pragma", language="Ada"), "")

    def test_full_range_twin_of_another_variable_is_not_proven(self):
        source = ADA_ACN_ENUM_FULL.replace("ConstSize_FullRange(bs, intVal_val, 2)", "ConstSize_FullRange(bs, other, 2)")
        self.assertEqual(check(source, "val := red; pragma", language="Ada"), "")

    def test_failure_branch_is_not_exempted(self):
        self.assertEqual(check(ADA_ACN_ENUM, "val := MyPDU_alpha;", 3, language="Ada"), "")

    def test_sparse_values_are_not_proven(self):
        source = ADA_ACN_ENUM.replace("when 1 =>", "when 5 =>").replace("0, 1, 1,", "0, 5, 3,")
        self.assertEqual(check(source, self.ARM, language="Ada"), "")

    def test_fixed_size_decode_with_dense_values_is_proven(self):
        # The ACN fixed-size decoders check minVal .. maxVal (postcondition).
        source = ADA_ACN_ENUM.replace(
            "adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber(bs, intVal_val, 0, 1, 1, result.Success)",
            "adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize(bs, intVal_val, 0, 1, 10, result)")
        self.assertEqual(check(source, self.ARM, language="Ada"), "ASN1SCC-COV-001")
        source = source.replace("ConstSize(bs, intVal_val, 0, 1, 10, result)", "ConstSize_8(bs, intVal_val, 0, 1, result)")
        self.assertEqual(check(source, self.ARM, language="Ada"), "ASN1SCC-COV-001")

    def test_fixed_size_decode_with_wider_bounds_is_not_proven(self):
        source = ADA_ACN_ENUM.replace(
            "adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber(bs, intVal_val, 0, 1, 1, result.Success)",
            "adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize(bs, intVal_val, 0, 1023, 10, result)")
        self.assertEqual(check(source, self.ARM, language="Ada"), "")

    def test_unbounded_decoder_is_not_proven(self):
        source = ADA_ACN_ENUM.replace(
            "adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber(bs, intVal_val, 0, 1, 1, result.Success)",
            "adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded(bs, intVal_val, 0, 1, result)")
        self.assertEqual(check(source, self.ARM, language="Ada"), "")

    def test_case_outside_success_branch_is_not_proven(self):
        source = ADA_ACN_ENUM.replace("    if result.Success then\n", "    if True then\n")
        self.assertEqual(check(source, self.ARM, language="Ada"), "")


class Cov002(unittest.TestCase):
    def test_guard_body_is_proven(self):
        guard = "if (ret && (charIndex"
        self.assertEqual(check(CHAR_GUARD, guard, src="ret = FALSE;"), "ASN1SCC-COV-002")
        self.assertEqual(check(CHAR_GUARD, guard, src="*pErrCode = ERR_UPER_DECODE_SHAPE_LABEL;"),
                         "ASN1SCC-COV-002")

    def test_guard_condition_itself_is_not_exempted(self):
        self.assertEqual(check(CHAR_GUARD, "if (ret && (charIndex"), "")

    def test_mismatched_bound_is_not_proven(self):
        source = CHAR_GUARD.replace("charIndex > 2", "charIndex > 3")
        self.assertEqual(check(source, "if (ret && (charIndex", src="ret = FALSE;"), "")


# Legacy ACN encoder: the update of the determinant switches on the CHOICE selector
# (failing default), its encoding maps the local, and the CHOICE switch follows.
LEGACY_CHOICE_DET = """\
flag Msg_ACN_Encode(const Msg* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;

	Kind Msg_kind;
	asn1SccUint intVal_Msg_kind;
    *pErrCode = 0;
	ret = bCheckConstraints ? Msg_IsConstraintValid(pVal, pErrCode) : TRUE ;
	if (ret) {
	    switch (pVal->chr.kind) {
	        case Ch_a_PRESENT:
	            Msg_kind = Kind_a;
	            break;
	        case Ch_b_PRESENT:
	            Msg_kind = Kind_b;
	            break;
	        default:
	            ret = FALSE;                            /*COVERAGE_IGNORE*/
	            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/
	    }
	    if (ret) {
	        /*Encode Msg_kind */
	        switch(Msg_kind) {
	            case Kind_a:
	                intVal_Msg_kind = 0UL;
	                break;
	            case Kind_b:
	                intVal_Msg_kind = 1UL;
	                break;
	            default:                                    /*COVERAGE_IGNORE*/
	                ret = FALSE;                            /*COVERAGE_IGNORE*/
	                *pErrCode = ERR_ACN_ENCODE_MSG_KIND;                 /*COVERAGE_IGNORE*/
	        }
	        if (ret) {
	        	Acn_Enc_Int_PositiveInteger_ConstSize_8(pBitStrm, intVal_Msg_kind);
	        }
	    }   /*COVERAGE_IGNORE*/
	    if (ret) {
	        /*Encode chr */
	        switch(pVal->chr.kind)
	        {
	            case Ch_a_PRESENT:
	            	BitStream_EncodeConstraintPosWholeNumber(pBitStrm, pVal->chr.u.a, 0, 10);
	            	break;
	            case Ch_b_PRESENT:
	            	BitStream_AppendBit(pBitStrm,pVal->chr.u.b);
	            	break;
	        default:
	            *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	            ret = FALSE;                    /*COVERAGE_IGNORE*/
	        }
	    }   /*COVERAGE_IGNORE*/
    } /*COVERAGE_IGNORE*/
    return ret;
}"""

# acn-v2 specialised encoder: the CHOICE switch, then the PatchDet value switch.
V2_PATCHDET = """\
flag Msg_chr_ACN_Encode(const Ch* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints, AcnInsertedFieldRef* Msg_chr_kind)
{
    flag ret = TRUE;

    switch(pVal->kind)
    {
        case Ch_a_PRESENT:
        	BitStream_EncodeConstraintPosWholeNumber(pBitStrm, pVal->u.a, 0, 10);
        	break;
        case Ch_b_PRESENT:
        	break;
    default:
        *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
        ret = FALSE;                    /*COVERAGE_IGNORE*/
    }
    if (ret) {
        {
        asn1SccUint patchDetVal;
        switch(pVal->kind) {
            case Ch_a_PRESENT: patchDetVal = 0; break;
            case Ch_b_PRESENT: patchDetVal = 1; break;
            default:                                    /*COVERAGE_IGNORE*/
                *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE; /*COVERAGE_IGNORE*/
                return FALSE;                           /*COVERAGE_IGNORE*/
        }
        ret = Acn_PatchDet_U8((asn1SccUint)patchDetVal, pBitStrm, Msg_chr_kind, pErrCode);
        }
    }   /*COVERAGE_IGNORE*/
    return ret;
}"""

# Legacy: the CHOICE sits in an alternative; the update is guarded by `if (E == L)`,
# the CHOICE by `case L:` of `switch (E)`.
LEGACY_IN_ALTERNATIVE = """\
flag O3_ACN_Encode(const O3* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;
	K2 O3_k;
	flag O3_k_is_initialized=FALSE;
	asn1SccUint intVal_O3_k;
	ret = bCheckConstraints ? O3_IsConstraintValid(pVal, pErrCode) : TRUE ;
	if (ret) {
	    if (pVal->i3.kind == p_PRESENT) {
	        switch (pVal->i3.u.p.y.kind) {
	            case p_y_a_PRESENT:
	                O3_k = a;
	                O3_k_is_initialized = TRUE;
	                break;
	            case p_y_b_PRESENT:
	                O3_k = b;
	                O3_k_is_initialized = TRUE;
	                break;
	            default:
	                ret = FALSE;                            /*COVERAGE_IGNORE*/
	                *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/
	        }
	    }
	    if (ret) {
	        /*Encode O3_k */
	        if (O3_k_is_initialized) {
	            ret = TRUE;
	            switch(O3_k) {
	                case a:
	                    intVal_O3_k = 0UL;
	                    break;
	                case b:
	                    intVal_O3_k = 1UL;
	                    break;
	                default:                                    /*COVERAGE_IGNORE*/
	                    ret = FALSE;                            /*COVERAGE_IGNORE*/
	                    *pErrCode = ERR_ACN_ENCODE_O3_K;                 /*COVERAGE_IGNORE*/
	            }
	        } else {
	            *pErrCode = ERR_ACN_ENCODE_O3_K_UNINITIALIZED;         /*COVERAGE_IGNORE*/
	            ret = FALSE;                    /*COVERAGE_IGNORE*/
	        }
	    }   /*COVERAGE_IGNORE*/
	    if (ret) {
	        switch(pVal->i3.kind)
	        {
	        case p_PRESENT:
	        	switch(pVal->i3.u.p.y.kind)
	        	{
	        	    case p_y_a_PRESENT:
	        	    	break;
	        	    case p_y_b_PRESENT:
	        	    	break;
	        	default:
	        	    *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	        	    ret = FALSE;                    /*COVERAGE_IGNORE*/
	        	}
	        	break;
	        case q_PRESENT:
	        	break;
	        default: /*COVERAGE_IGNORE*/
	            *pErrCode = ERR_ACN_ENCODE_O3_I3;         /*COVERAGE_IGNORE*/
	            ret = FALSE;                    /*COVERAGE_IGNORE*/
	        } /*COVERAGE_IGNORE*/
	    }   /*COVERAGE_IGNORE*/
    } /*COVERAGE_IGNORE*/
    return ret;
}"""

# Legacy: one determinant, two CHOICEs (MultiAcnUpdate).
LEGACY_MULTI = """\
flag Direct_ACN_Encode(const Direct* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;

	SelKind Direct_kind;
	asn1SccUint intVal_Direct_kind;
	ret = bCheckConstraints ? Direct_IsConstraintValid(pVal, pErrCode) : TRUE ;
	if (ret) {
	    {
	        SelKind Direct_kind00;
	        flag Direct_kind00_is_initialized=FALSE;
	        SelKind Direct_kind01;
	        flag Direct_kind01_is_initialized=FALSE;

	        switch (pVal->status.kind) {
	            case status_alpha_PRESENT:
	                Direct_kind00 = SelKind_alpha;
	                Direct_kind00_is_initialized = TRUE;
	                break;
	            default:
	                ret = FALSE;                            /*COVERAGE_IGNORE*/
	                *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/
	        }
	        switch (pVal->mask.kind) {
	            case mask_alpha_PRESENT:
	                Direct_kind01 = SelKind_alpha;
	                Direct_kind01_is_initialized = TRUE;
	                break;
	            default:
	                ret = FALSE;                            /*COVERAGE_IGNORE*/
	                *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/
	        }

	        if (ret) {
	            if (Direct_kind00_is_initialized) { /*COVERAGE_IGNORE*/
	                Direct_kind = Direct_kind00; /*COVERAGE_IGNORE*/
	            } /*COVERAGE_IGNORE*/ else if (Direct_kind01_is_initialized) { /*COVERAGE_IGNORE*/
	                Direct_kind = Direct_kind01; /*COVERAGE_IGNORE*/
	            } /*COVERAGE_IGNORE*/ else {
	                ret = FALSE; /*COVERAGE_IGNORE*/
	            }
	            if (ret) {
	                ret = (((Direct_kind00_is_initialized && Direct_kind == Direct_kind00) || !Direct_kind00_is_initialized));
	            }
	            if (!ret) {
	                *pErrCode = ERR_ACN_ENCODE_UPDATE_DIRECT_KIND; /*COVERAGE_IGNORE*/
	            }
	        }
	    }
	    if (ret) {
	        /*Encode Direct_kind */
	        switch(Direct_kind) {
	            case SelKind_alpha:
	                intVal_Direct_kind = 0UL;
	                break;
	            default:                                    /*COVERAGE_IGNORE*/
	                ret = FALSE;                            /*COVERAGE_IGNORE*/
	                *pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;                 /*COVERAGE_IGNORE*/
	        }
	        if (ret) {
	            switch(pVal->mask.kind)
	            {
	                case mask_alpha_PRESENT:
	                	break;
	            default:
	                *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	                ret = FALSE;                    /*COVERAGE_IGNORE*/
	            }
	        }   /*COVERAGE_IGNORE*/
	    }   /*COVERAGE_IGNORE*/
    } /*COVERAGE_IGNORE*/
    return ret;
}"""

CHOICE_ARM = "*pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/"


class Cov004(unittest.TestCase):
    def test_choice_switch_after_the_update_is_proven(self):
        self.assertEqual(check(LEGACY_CHOICE_DET, CHOICE_ARM), "ASN1SCC-COV-004")
        self.assertEqual(check(LEGACY_CHOICE_DET, "ret = FALSE;                    /*COVERAGE_IGNORE*/"),
                         "ASN1SCC-COV-004")

    def test_the_update_switch_itself_is_not_exempted(self):
        self.assertEqual(check(LEGACY_CHOICE_DET, "ret = FALSE;", 1), "")

    def test_patchdet_switch_after_the_choice_is_proven(self):
        self.assertEqual(check(V2_PATCHDET, "*pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;"), "ASN1SCC-COV-004")
        self.assertEqual(check(V2_PATCHDET, "return FALSE;"), "ASN1SCC-COV-004")

    def test_patchdet_under_the_checks_of_the_path_is_proven(self):
        # q/issues.md Issue 50: the CHOICE sits in an OPTIONAL component inside an alternative; its own switch runs
        # under `case p_PRESENT` and `if (exist)`, the patch under one `if (kind == p_PRESENT && exist)`
        source = (V2_PATCHDET
                  .replace("    switch(pVal->kind)\n    {", "    switch(pVal->kind)\n    {\n    case p_PRESENT:\n    if (pVal->u.p.exist.y) {\n    switch(pVal->u.p.y.kind)\n    {", 1)
                  .replace("        ret = FALSE;                    /*COVERAGE_IGNORE*/\n    }\n",
                           "        ret = FALSE;                    /*COVERAGE_IGNORE*/\n    }\n    }\n    break;\n    default:\n        ret = FALSE;\n    }\n", 1)
                  .replace("        {\n        asn1SccUint patchDetVal;\n        switch(pVal->kind) {",
                           "        if (pVal->kind == p_PRESENT && pVal->u.p.exist.y) {\n        asn1SccUint patchDetVal;\n        switch(pVal->u.p.y.kind) {", 1))
        self.assertIn("switch(pVal->u.p.y.kind) {", source)
        self.assertEqual(check(source, "return FALSE;"), "ASN1SCC-COV-004")
        # one condition of the CHOICE's own switch is missing from the patch's checks
        weaker = source.replace("if (pVal->kind == p_PRESENT && pVal->u.p.exist.y) {", "if (pVal->kind == p_PRESENT) {")
        self.assertEqual(check(weaker, "return FALSE;"), "")

    def test_choice_in_an_alternative_is_proven(self):
        self.assertEqual(check(LEGACY_IN_ALTERNATIVE, CHOICE_ARM), "ASN1SCC-COV-004")

    def test_multi_determinant_update_is_proven(self):
        self.assertEqual(check(LEGACY_MULTI, CHOICE_ARM), "ASN1SCC-COV-004")

    def test_earlier_switch_under_another_condition_is_not_proven(self):
        # acn-v2, OPTIONAL CHOICE: the CHOICE switch runs only when present, the PatchDet switch always
        source = V2_PATCHDET.replace("    switch(pVal->kind)\n    {", "    if (pVal->exist.y) {\n    switch(pVal->kind)\n    {", 1)
        source = source.replace("        ret = FALSE;                    /*COVERAGE_IGNORE*/\n    }\n",
                                "        ret = FALSE;                    /*COVERAGE_IGNORE*/\n    }\n    }\n", 1)
        self.assertEqual(check(source, "return FALSE;"), "")
        source = LEGACY_IN_ALTERNATIVE.replace("if (pVal->i3.kind == p_PRESENT) {", "if (pVal->i3.kind == q_PRESENT) {")
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_update_under_the_exist_flag_of_an_always_present_choice_is_not_proven(self):
        # ALWAYS PRESENT: the update checks the exist flag, the CHOICE encoding does not
        source = LEGACY_CHOICE_DET.replace("\t    switch (pVal->chr.kind) {", "\t    if (pVal->exist.chr) {\n\t    switch (pVal->chr.kind) {", 1)
        source = source.replace("\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n",
                                "\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n\t    }\n", 1)
        self.assertIn("if (pVal->exist.chr) {", source)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_label_missing_in_the_later_switch_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace(
            "\t            case Ch_b_PRESENT:\n\t            \tBitStream_AppendBit(pBitStrm,pVal->chr.u.b);\n\t            \tbreak;\n", "")
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_earlier_default_that_does_not_fail_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("ret = FALSE;                            /*COVERAGE_IGNORE*/\n\t            *pErrCode = ERR_INVALID_ENUM_VALUE;",
                                           "Msg_kind = Kind_a;\n\t            *pErrCode = ERR_INVALID_ENUM_VALUE;", 1)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_ret_set_again_before_the_check_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("\t    if (ret) {\n\t        /*Encode chr */", "\t    ret = TRUE;\n\t    if (ret) {\n\t        /*Encode chr */")
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_later_switch_not_under_a_check_is_not_proven(self):
        source = V2_PATCHDET.replace("    if (ret) {\n        {\n", "    {\n        {\n")
        self.assertEqual(check(source, "return FALSE;"), "")

    def test_non_const_value_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("(const Msg* pVal", "(Msg* pVal")
        self.assertEqual(check(source, CHOICE_ARM), "")


# Legacy, a CHOICE in a SEQUENCE OF element with an ACN determinant (corpus 11-SEQUENCE-OF/013 L1, asn1scc 4.9.207.0):
# both switches read element i1 inside one iteration of the element loop (q/issues.md Issue 366).
LEGACY_SEQOF = """\
flag ASN1SCC_L1_ACN_Encode(const ASN1SCC_L1* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;

	int i1;
	ASN1SCC_Tg L1_elm_f;
	int i2;
    *pErrCode = 0;
	ret = bCheckConstraints ? ASN1SCC_L1_IsConstraintValid(pVal, pErrCode) : TRUE ;
	if (ret) {
	    BitStream_EncodeConstraintWholeNumber(pBitStrm, pVal->nCount, 1, 3);
	    for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++)
	    {
	    	switch (pVal->arr[i1].item.kind) {
	    	    case L1_elem_item_a_PRESENT:
	    	        strcpy(L1_elm_f, "ABCD");
	    	        break;
	    	    case L1_elem_item_b_PRESENT:
	    	        strcpy(L1_elm_f, "EFGH");
	    	        break;
	    	    default:
	    	        ret = FALSE;                                    /*COVERAGE_IGNORE*/
	    	        *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;     /*COVERAGE_IGNORE*/
	    	}
	    	if (ret) {
	    	    /*Encode L1_elm_f */
	    	    for(i2=0; (i2 < (int)4); i2++)
	    	    {
	    	    	BitStream_EncodeConstraintWholeNumber(pBitStrm, L1_elm_f[i2], 0, 127);
	    	    }
	    	}   /*COVERAGE_IGNORE*/
	    	if (ret) {
	    	    /*Encode item */
	    	    switch(pVal->arr[i1].item.kind)
	    	    {
	    	    case L1_elem_item_a_PRESENT:
	    	    	BitStream_EncodeConstraintPosWholeNumber(pBitStrm, pVal->arr[i1].item.u.a, 0, 255);
	    	    	break;
	    	    case L1_elem_item_b_PRESENT:
	    	    	BitStream_AppendBit(pBitStrm,pVal->arr[i1].item.u.b);
	    	    	break;
	    	    default:                                    /*COVERAGE_IGNORE*/
	    	        *pErrCode = ERR_ACN_ENCODE_L1_ELM_ITEM;         /*COVERAGE_IGNORE*/
	    	        return FALSE;                   /*COVERAGE_IGNORE*/
	    	    }
	    	}   /*COVERAGE_IGNORE*/
	    }
    } /*COVERAGE_IGNORE*/


    return BitStream_EncodeResult(pBitStrm, ret, pErrCode);
}"""

SEQOF_ARM = "*pErrCode = ERR_ACN_ENCODE_L1_ELM_ITEM;"

# Both switches read element [i1][i2] inside one iteration of both loops (shape of a SEQUENCE OF in a SEQUENCE OF element).
NESTED_SEQOF = (LEGACY_SEQOF
                .replace("\tint i2;\n", "\tint i2;\n\tint i3;\n", 1)
                .replace("for(i2=0; (i2 < (int)4); i2++)", "for(i3=0; (i3 < (int)4); i3++)")
                .replace("L1_elm_f[i2]", "L1_elm_f[i3]")
                .replace("\t    {\n\t    \tswitch (pVal->arr[i1].item.kind) {",
                         "\t    {\n\t    for(i2=0; (i2 < (int)pVal->arr[i1].sub.nCount) && ret; i2++)\n\t    {\n"
                         "\t    \tswitch (pVal->arr[i1].item.kind) {", 1)
                .replace("\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n    } /*COVERAGE_IGNORE*/",
                         "\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n\t    }\n    } /*COVERAGE_IGNORE*/", 1)
                .replace("pVal->arr[i1].item.kind", "pVal->arr[i1].sub.arr[i2].kind"))

# acn-v2, the PatchDet loop after the encoding loop (corpus 25-ACNV2-BOUNDARIES/043 TX4_pl, asn1scc 4.9.207.0): the
# earlier switch on the same element selector is in another `for (i1 ...)` loop; no marker on the PatchDet default.
V2_SEQOF_PATCHDET = """\
flag ASN1SCC_TX4_pl_ACN_Encode(const ASN1SCC_PX4* pVal, BitStream* pBitStrm, int* pErrCode, flag bCheckConstraints, AcnInsertedFieldRef* TX4_pl_k)
{
    flag ret = TRUE;

	int i1;
	(void)TX4_pl_k;
    *pErrCode = 0;
    (void)bCheckConstraints;

    /*Encode items */
    BitStream_EncodeConstraintWholeNumber(pBitStrm, pVal->items.nCount, 1, 2);
    for(i1=0; (i1 < (int)pVal->items.nCount) && ret; i1++)
    {
    	switch(pVal->items.arr[i1].kind)
    	{
    	    case PX4_items_elem_k1_PRESENT:
    	    	BitStream_EncodeConstraintPosWholeNumber(pBitStrm, pVal->items.arr[i1].u.k1, 0, 7);
    	    	break;
    	    case PX4_items_elem_k2_PRESENT:
    	    	BitStream_AppendBit(pBitStrm,pVal->items.arr[i1].u.k2);
    	    	break;
    	default:
    	    *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
    	    ret = FALSE;                    /*COVERAGE_IGNORE*/
    	}
    }
    if (ret) {
        for (i1 = 0; i1 < (int)pVal->items.nCount; i1++) {
            {
            asn1SccUint _patchDetVal;
            switch(pVal->items.arr[i1].kind) {
                case PX4_items_elem_k1_PRESENT: _patchDetVal = 0; break;
                case PX4_items_elem_k2_PRESENT: _patchDetVal = 1; break;
                default:                                    /*COVERAGE_IGNORE*/
                    *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE; /*COVERAGE_IGNORE*/
                    return FALSE;                           /*COVERAGE_IGNORE*/
            }
            ret = Acn_PatchDet_ConstSize((asn1SccUint)_patchDetVal, pBitStrm, 2, TX4_pl_k, pErrCode);
            if (!ret) {
                *pErrCode = ERR_ACN_DET_CONSISTENCY_MISMATCH; /*COVERAGE_IGNORE*/
                return FALSE; /*COVERAGE_IGNORE*/
            }
            }
        }
    }   /*COVERAGE_IGNORE*/


    return BitStream_EncodeResult(pBitStrm, ret, pErrCode);
}"""


class Cov004IndexedSelector(unittest.TestCase):
    """q/issues.md Issue 366: a selector with an index is proven only when both switches
    run in one iteration of the loop over that index."""

    def test_switches_in_the_same_iteration_are_proven(self):
        self.assertEqual(check(LEGACY_SEQOF, SEQOF_ARM), "ASN1SCC-COV-004")
        self.assertEqual(check(LEGACY_SEQOF, "return FALSE;"), "ASN1SCC-COV-004")

    def test_earlier_switch_in_another_loop_is_not_proven(self):
        self.assertEqual(check(V2_SEQOF_PATCHDET, "*pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;"), "")
        self.assertEqual(check(V2_SEQOF_PATCHDET, "return FALSE;"), "")

    def test_index_that_is_not_a_loop_variable_is_not_proven(self):
        source = LEGACY_SEQOF.replace("pVal->arr[i1].item.kind", "pVal->arr[n].item.kind").replace("\tint i2;\n", "\tint i2;\n\tint n = 0;\n", 1)
        self.assertEqual(source.count("pVal->arr[n].item.kind"), 2)
        self.assertIn("\tint n = 0;\n", source)
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_index_assigned_between_the_switches_is_not_proven(self):
        # an inner loop that reuses the element index (the q/issues.md Issue 352 shape) moves to another element
        source = LEGACY_SEQOF.replace("for(i2=0; (i2 < (int)4); i2++)", "for(i1=0; (i1 < (int)4); i1++)")
        self.assertNotEqual(source, LEGACY_SEQOF)
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_index_of_an_inner_loop_outside_the_earlier_switch_is_not_proven(self):
        # the second index is the variable of a loop that holds only the later switch (indexes declared and initialised)
        source = NESTED_SEQOF.replace("\t    for(i2=0; (i2 < (int)pVal->arr[i1].sub.nCount) && ret; i2++)\n\t    {\n", "", 1)
        source = source.replace("\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n",
                                "\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n"
                                "\t    for(i2=0; (i2 < (int)pVal->arr[i1].sub.nCount); i2++)\n\t    {\n", 1)
        source = source.replace("\tint i2;\n", "\tint i2 = 0;\n", 1)
        self.assertEqual(source.count("for(i2=0;"), 1)
        self.assertEqual(source.count("{"), source.count("}"))
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_nested_indexes_in_the_same_iterations_are_proven(self):
        self.assertEqual(check(NESTED_SEQOF, SEQOF_ARM), "ASN1SCC-COV-004")
        self.assertEqual(check(NESTED_SEQOF, "return FALSE;"), "ASN1SCC-COV-004")

    def test_loop_around_only_the_later_switch_is_not_proven(self):
        # Codex r1 P2-1: an inner loop runs the later switch again; the write of i1 is after the later switch
        source = LEGACY_SEQOF.replace("\t    \t    /*Encode item */\n",
                                      "\t    \t    /*Encode item */\n\t    \t    for (j = 0; j < 2; j++) {\n", 1)
        source = source.replace("\t    \t    }\n\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n",
                                "\t    \t    }\n\t    \t    ++i1;\n\t    \t    }\n\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n", 1)
        source = source.replace("\tint i2;\n", "\tint i2;\n\tint j;\n", 1)
        self.assertIn("++i1;", source)
        self.assertEqual(source.count("{"), source.count("}"))
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_index_mentioned_between_the_switches_is_not_proven(self):
        # Codex r1 P2-2 / P2-3: any spelling of a write, or a declaration that shadows the loop index
        between = "\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n"
        self.assertIn(between, LEGACY_SEQOF)
        for write in ("(i1)++;", "i1 >>= 1;", "i1\n\t    \t    = 0;", "i1 = i1;", "f(i1);"):
            source = LEGACY_SEQOF.replace(between, between + "\t    \t    " + write + "\n", 1)
            self.assertEqual(check(source, SEQOF_ARM), "", write)
        shadow = LEGACY_SEQOF.replace("\t    \tswitch (pVal->arr[i1].item.kind) {", "\t    \t{ int i1 = 0;\n\t    \tswitch (pVal->arr[i1].item.kind) {", 1)
        shadow = shadow.replace("\t    \t        *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;     /*COVERAGE_IGNORE*/\n\t    \t}\n",
                                "\t    \t        *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;     /*COVERAGE_IGNORE*/\n\t    \t}\n\t    \t}\n", 1)
        self.assertIn("{ int i1 = 0;", shadow)
        self.assertEqual(shadow.count("{"), shadow.count("}"))
        self.assertEqual(check(shadow, SEQOF_ARM), "")

    def test_index_whose_address_is_taken_is_not_proven(self):
        # Codex r1 P2-2: a write through an alias does not name the index
        between = "\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n"
        source = LEGACY_SEQOF.replace("\tint i2;\n", "\tint i2;\n\tint *idx = &i1;\n", 1)
        source = source.replace(between, between + "\t    \t    ++*idx;\n", 1)
        self.assertIn("++*idx;", source)
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_selector_with_an_operator_is_not_proven(self):
        # Codex r1 P2-7 / r2 P3: `kind--` writes the selector; through a pointer member (`Item *arr[2]`) this compiles
        # for a `const` pVal
        pointer = LEGACY_SEQOF.replace("pVal->arr[i1].item.kind)", "pVal->arr[i1]->item.kind)")
        self.assertEqual(pointer.count("arr[i1]->item.kind)"), 2)
        self.assertEqual(check(pointer, SEQOF_ARM), "ASN1SCC-COV-004")  # control: the member chain itself is accepted
        source = pointer.replace("pVal->arr[i1]->item.kind)", "pVal->arr[i1]->item.kind--)")
        self.assertEqual(source.count("item.kind--)"), 2)
        self.assertEqual(check(source, SEQOF_ARM), "")
        source = LEGACY_CHOICE_DET.replace("pVal->chr.kind)", "pVal->pchr->kind--)")
        self.assertEqual(source.count("pchr->kind--)"), 2)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_goto_in_the_iteration_is_not_proven(self):
        # Codex r1 P2-5: a jump over the `if (ret)` of the later switch, inside the loop of an indexed selector
        source = LEGACY_SEQOF.replace("\t    \tif (ret) {\n\t    \t    /*Encode item */\n",
                                      "\t    \tgoto encode;\n\t    \tif (ret) {\n\t    \t    encode:\n\t    \t    /*Encode item */\n", 1)
        self.assertIn("goto encode;", source)
        self.assertEqual(check(source, SEQOF_ARM), "")
        # a label in the iteration alone (target of a jump from outside the loop)
        source = LEGACY_SEQOF.replace("\t    \t    /*Encode item */\n", "\t    \t    encode:\n\t    \t    /*Encode item */\n", 1)
        self.assertIn("encode:", source)
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_goto_outside_the_iteration_or_unindexed_is_proven(self):
        # Codex r2 P3: the goto rule covers indexed selectors, from the loop's '{' to the later switch only
        done = "\t    \tgoto done;\n"
        seqof = LEGACY_SEQOF.replace("    } /*COVERAGE_IGNORE*/\n\n\n    return", "    } /*COVERAGE_IGNORE*/\n" + done + "done:\n    return", 1)
        self.assertIn("goto done;", seqof)
        self.assertEqual(check(seqof, SEQOF_ARM), "ASN1SCC-COV-004")
        plain = LEGACY_CHOICE_DET.replace("    } /*COVERAGE_IGNORE*/\n    return ret;", "    } /*COVERAGE_IGNORE*/\n" + done + "done:\n    return ret;", 1)
        self.assertIn("goto done;", plain)
        self.assertEqual(check(plain, CHOICE_ARM), "ASN1SCC-COV-004")

    def test_split_loop_header_around_only_the_later_switch_is_not_proven(self):
        # Codex r2 P2-1: the header of the inner loop spans two lines
        source = LEGACY_SEQOF.replace("\t    \t    /*Encode item */\n",
                                      "\t    \t    /*Encode item */\n\t    \t    for (j = 0;\n\t    \t         j < 2; ++j) {\n", 1)
        source = source.replace("\t    \t    }\n\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n",
                                "\t    \t    }\n\t    \t    }\n\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n", 1)
        source = source.replace("\tint i2;\n", "\tint i2;\n\tint j;\n", 1)
        self.assertIn("j < 2; ++j) {", source)
        self.assertEqual(source.count("{"), source.count("}"))
        self.assertEqual(check(source, SEQOF_ARM), "")
        # control: the same loop on one line is rejected too, and a split header of the shared loop is still read
        self.assertEqual(check(source.replace("for (j = 0;\n\t    \t         j < 2; ++j) {", "for (j = 0; j < 2; ++j) {"), SEQOF_ARM), "")
        split_shared = LEGACY_SEQOF.replace("for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++)",
                                            "for(i1=0;\n\t         (i1 < (int)pVal->nCount) && ret; i1++)", 1)
        self.assertEqual(check(split_shared, SEQOF_ARM), "ASN1SCC-COV-004")

    def test_address_in_any_spelling_is_not_proven(self):
        # Codex r2 P2-2: `&((i1))`, `&` at the end of a line
        between = "\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n"
        for take in ("\tint *idx = &((i1));\n", "\tint *idx = &\n\t    i1;\n", "\tint *idx = & i1;\n"):
            source = LEGACY_SEQOF.replace("\tint i2;\n", "\tint i2;\n" + take, 1).replace(between, between + "\t    \t    ++*idx;\n", 1)
            self.assertIn("++*idx;", source)
            self.assertEqual(check(source, SEQOF_ARM), "", take)
        # control: `&&` next to the index is no address
        source = LEGACY_SEQOF.replace("(i1 < (int)pVal->nCount) && ret", "ret &&i1 < (int)pVal->nCount", 1)
        self.assertEqual(check(source, SEQOF_ARM), "ASN1SCC-COV-004")

    def test_shadow_on_the_line_of_the_loop_brace_is_not_proven(self):
        # Codex r2 P2-2: `for (i1 = ...) { { int i1 = 0;` -- the scan starts at the loop's '{'
        source = LEGACY_SEQOF.replace("\t    for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++)\n\t    {\n",
                                      "\t    for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++) { { int i1 = 0;\n", 1)
        source = source.replace("\t    \t        *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;     /*COVERAGE_IGNORE*/\n\t    \t}\n",
                                "\t    \t        *pErrCode = ERR_INVALID_CHOICE_ALTERNATIVE;     /*COVERAGE_IGNORE*/\n\t    \t}\n\t    \t}\n", 1)
        self.assertIn("{ { int i1 = 0;", source)
        self.assertEqual(source.count("{"), source.count("}"))
        self.assertEqual(check(source, SEQOF_ARM), "")
        # control: the loop header on the brace line is not a mention of the index
        control = LEGACY_SEQOF.replace("\t    for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++)\n\t    {\n",
                                       "\t    for(i1=0; (i1 < (int)pVal->nCount) && ret; i1++) {\n", 1)
        self.assertEqual(check(control, SEQOF_ARM), "ASN1SCC-COV-004")

    def test_pointer_assigned_in_the_function_is_not_proven(self):
        # Codex r2 P2-4: `pVal = &other;` makes the two switches read different objects
        between = "\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */\n"
        for write in ("pVal = &other;", "pVal++;", "(pVal) = &other;"):
            source = LEGACY_SEQOF.replace(between, between + "\t    \t    " + write + "\n", 1)
            self.assertEqual(check(source, SEQOF_ARM), "", write)
        source = LEGACY_CHOICE_DET.replace("\t    if (ret) {\n\t        /*Encode chr */\n", "\t    pVal = &other;\n\t    if (ret) {\n\t        /*Encode chr */\n", 1)
        self.assertIn("pVal = &other;", source)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_continue_that_skips_both_switches_is_proven(self):
        # Codex r2 P3: positive control, a jump that skips the later switch as well
        source = LEGACY_SEQOF.replace("\t    {\n\t    \tswitch (pVal->arr[i1].item.kind) {",
                                      "\t    {\n\t    \tif (skip) { continue; }\n\t    \tswitch (pVal->arr[i1].item.kind) {", 1)
        self.assertIn("if (skip) { continue; }", source)
        self.assertEqual(check(source, SEQOF_ARM), "ASN1SCC-COV-004")

    def test_break_that_skips_the_earlier_switch_is_not_proven(self):
        # Codex r1 P2-5: the earlier switch under `case 1:` of an outer switch, skipped by a break in the same arm;
        # the later switch under the matching condition
        source = LEGACY_CHOICE_DET.replace("\t    switch (pVal->chr.kind) {", "\t    switch (skip) {\n\t    case 1:\n"
                                           "\t    SKIP\n\t    switch (pVal->chr.kind) {", 1)
        source = source.replace("\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n",
                                "\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n"
                                "\t    break;\n\t    default:\n\t        break;\n\t    }\n", 1)
        source = source.replace("\t    if (ret) {\n\t        /*Encode chr */\n", "\t    if (skip == 1) {\n\t    if (ret) {\n\t        /*Encode chr */\n", 1)
        source = source.replace("\t    }   /*COVERAGE_IGNORE*/\n    } /*COVERAGE_IGNORE*/\n    return ret;",
                                "\t    }   /*COVERAGE_IGNORE*/\n\t    }\n    } /*COVERAGE_IGNORE*/\n    return ret;", 1)
        self.assertEqual(source.count("{"), source.count("}"))
        # control: without the break the shape is proven
        self.assertEqual(check(source.replace("\t    SKIP\n", ""), CHOICE_ARM), "ASN1SCC-COV-004")
        self.assertEqual(check(source.replace("SKIP", "if (skip) { break; }"), CHOICE_ARM), "")
        # a break that leaves the earlier switch's own arm in another arm, or an inner switch, is harmless
        other_arm = source.replace("\t    case 1:\n\t    SKIP\n", "\t    case 2:\n\t        break;\n\t    case 1:\n", 1)
        self.assertEqual(check(other_arm, CHOICE_ARM), "ASN1SCC-COV-004")

    def test_later_switch_after_the_loop_is_not_proven(self):
        # the loop over i1 holds only the earlier switch: after it, i1 names no checked element
        source = LEGACY_SEQOF.replace("\t    \t}   /*COVERAGE_IGNORE*/\n\t    \tif (ret) {\n\t    \t    /*Encode item */",
                                      "\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n\t    \tif (ret) {\n\t    \t    /*Encode item */", 1)
        source = source.replace("\t    \t}   /*COVERAGE_IGNORE*/\n\t    }\n    } /*COVERAGE_IGNORE*/",
                                "\t    \t}   /*COVERAGE_IGNORE*/\n    } /*COVERAGE_IGNORE*/", 1)
        self.assertEqual(source.count("{"), LEGACY_SEQOF.count("{"))
        self.assertEqual(source.count("}"), LEGACY_SEQOF.count("}"))
        self.assertNotEqual(source, LEGACY_SEQOF)
        self.assertEqual(check(source, SEQOF_ARM), "")

    def test_selector_without_an_index_is_unchanged(self):
        self.assertEqual(check(LEGACY_CHOICE_DET, CHOICE_ARM), "ASN1SCC-COV-004")

    def test_earlier_switch_in_a_loop_that_may_not_run_is_not_proven(self):
        # a loop around only the earlier switch may run zero times: guard() must not read its header as a function head
        source = LEGACY_CHOICE_DET.replace("\t    switch (pVal->chr.kind) {",
                                           "\t    for(i1=0; (i1 < (int)pVal->n) && ret; i1++) {\n\t    switch (pVal->chr.kind) {", 1)
        source = source.replace("\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n",
                                "\t            *pErrCode = ERR_INVALID_ENUM_VALUE;     /*COVERAGE_IGNORE*/\n\t    }\n\t    }\n", 1)
        self.assertIn("for(i1=0; (i1 < (int)pVal->n) && ret; i1++) {\n", source)
        self.assertEqual(source.count("{"), source.count("}"))
        self.assertEqual(check(source, CHOICE_ARM), "")
        for loop in ("while (i1 < (int)pVal->n) {", "for (i1 = 0; i1 < (int)pVal->n; i1++) {"):
            self.assertEqual(check(source.replace("for(i1=0; (i1 < (int)pVal->n) && ret; i1++) {", loop), CHOICE_ARM), "")


DET_ARM = "*pErrCode = ERR_ACN_ENCODE_MSG_KIND;"


class Cov005(unittest.TestCase):
    def test_local_set_by_the_update_on_every_path_is_proven(self):
        self.assertEqual(check(LEGACY_CHOICE_DET, DET_ARM), "ASN1SCC-COV-005")

    def test_local_read_under_its_flag_is_proven(self):
        self.assertEqual(check(LEGACY_IN_ALTERNATIVE, "*pErrCode = ERR_ACN_ENCODE_O3_K;"), "ASN1SCC-COV-005")

    def test_local_of_a_multi_determinant_update_is_proven(self):
        self.assertEqual(check(LEGACY_MULTI, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "ASN1SCC-COV-005")

    def test_value_from_the_input_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("Msg_kind = Kind_b;", "Msg_kind = pVal->k;")
        self.assertEqual(check(source, DET_ARM), "")

    def test_item_without_a_label_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("\t            case Kind_b:\n\t                intVal_Msg_kind = 1UL;\n\t                break;\n", "")
        self.assertEqual(check(source, DET_ARM), "")

    def test_update_that_may_not_assign_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("\t            Msg_kind = Kind_b;\n", "")
        self.assertEqual(check(source, DET_ARM), "")

    def test_conditional_assignment_in_the_update_is_not_proven(self):
        source = LEGACY_CHOICE_DET.replace("\t            Msg_kind = Kind_b;\n",
                                           "\t            if (pVal->x) {\n\t                Msg_kind = Kind_b;\n\t            }\n")
        self.assertEqual(check(source, DET_ARM), "")

    def test_flag_set_without_the_value_is_not_proven(self):
        source = LEGACY_IN_ALTERNATIVE.replace("\t                O3_k = b;\n", "")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_O3_K;"), "")

    def test_multi_source_read_after_its_unconditional_update_is_proven(self):
        # asn1scc 4.9.140.0: a source whose update assigns it on every exit with ret TRUE is read without its flag
        source = LEGACY_MULTI.replace("else if (Direct_kind01_is_initialized) {", "else if (TRUE) {")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "ASN1SCC-COV-005")

    def test_multi_value_from_an_unconditional_source_is_proven(self):
        # asn1scc 4.9.140.0: the chain over the sources' flags is a plain assignment from a source whose update is not
        # under a check of the path, and the equality check follows it in the same block
        old = ("\t            if (Direct_kind00_is_initialized) { /*COVERAGE_IGNORE*/\n"
               "\t                Direct_kind = Direct_kind00; /*COVERAGE_IGNORE*/\n"
               "\t            } /*COVERAGE_IGNORE*/ else if (Direct_kind01_is_initialized) { /*COVERAGE_IGNORE*/\n"
               "\t                Direct_kind = Direct_kind01; /*COVERAGE_IGNORE*/\n"
               "\t            } /*COVERAGE_IGNORE*/ else {\n"
               "\t                ret = FALSE; /*COVERAGE_IGNORE*/\n"
               "\t            }\n"
               "\t            if (ret) {\n"
               "\t                ret = (((Direct_kind00_is_initialized && Direct_kind == Direct_kind00) || !Direct_kind00_is_initialized));\n"
               "\t            }\n")
        new = ("\t            Direct_kind = Direct_kind00;\n"
               "\t            ret = (((Direct_kind00_is_initialized && Direct_kind == Direct_kind00) || !Direct_kind00_is_initialized));\n")
        self.assertIn(old, LEGACY_MULTI)
        source = LEGACY_MULTI.replace(old, new)
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "ASN1SCC-COV-005")

    def test_multi_value_after_a_failure_in_the_same_block_is_not_proven(self):
        # the same, but ret may be FALSE before the equality check sets it again
        old = "\t            if (Direct_kind00_is_initialized) { /*COVERAGE_IGNORE*/\n"
        self.assertIn(old, LEGACY_MULTI)
        source = LEGACY_MULTI.replace("\t            if (ret) {\n\t                ret = (((Direct_kind00", "\t            {\n\t                ret = (((Direct_kind00")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "")

    def test_multi_source_read_without_its_flag_is_not_proven(self):
        # the source is not assigned on every exit of its update, and is read without its flag
        source = LEGACY_MULTI.replace("else if (Direct_kind01_is_initialized) {", "else if (TRUE) {").replace(
            "Direct_kind01 = SelKind_alpha;\n", "")
        self.assertIn("else if (TRUE)", source)
        self.assertNotIn("Direct_kind01 = SelKind_alpha;", source)
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "")

    def test_chain_without_a_failing_else_is_not_proven(self):
        source = LEGACY_MULTI.replace("\t                ret = FALSE; /*COVERAGE_IGNORE*/\n", "")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "")

    NO_SOURCE_FAILS = "\t                ret = FALSE; /*COVERAGE_IGNORE*/\n"

    def test_chain_whose_else_assigns_the_default_item_is_proven(self):
        # asn1scc Issue 105: when no source is set the determinant takes its default value (the first item)
        self.assertIn(self.NO_SOURCE_FAILS, LEGACY_MULTI)
        source = LEGACY_MULTI.replace(self.NO_SOURCE_FAILS, "\t                Direct_kind = SelKind_alpha; /*COVERAGE_IGNORE*/\n")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "ASN1SCC-COV-005")

    def test_chain_whose_else_assigns_a_value_that_is_not_an_item_is_not_proven(self):
        source = LEGACY_MULTI.replace(self.NO_SOURCE_FAILS, "\t                Direct_kind = 7; /*COVERAGE_IGNORE*/\n")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "")

    def test_chain_whose_else_assigns_another_local_is_not_proven(self):
        source = LEGACY_MULTI.replace(self.NO_SOURCE_FAILS, "\t                Direct_kind00 = SelKind_alpha; /*COVERAGE_IGNORE*/\n")
        self.assertEqual(check(source, "*pErrCode = ERR_ACN_ENCODE_DIRECT_KIND;"), "")


# Coverage step 14c3: the decoder of a SEQUENCE decodes the ENUMERATED determinant into a local, then the CHOICE
# switches on it (legacy PUS-C ErrorCodes shape, two items in 8 bits).
DECODE_CHOICE_DET = """flag ASN1SCC_Notice_ACN_Decode(ASN1SCC_Notice* pVal, BitStream* pBitStrm, int* pErrCode)
{
    flag ret = TRUE;
	*pErrCode = 0;

	ASN1SCC_Code Notice_code;
	asn1SccUint intVal_Notice_code;

	/*Decode Notice_code */
	ret = Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, (&(intVal_Notice_code)));
	*pErrCode = ret ? 0 : ERR_ACN_DECODE_NOTICE_CODE;
	if (ret) {
	    switch (intVal_Notice_code) {
	        case 0:
	            Notice_code = Code_a;
	            break;
	        case 1:
	            Notice_code = Code_b;
	            break;
	    default:                                    /*COVERAGE_IGNORE*/
	        ret = FALSE;                            /*COVERAGE_IGNORE*/
	        *pErrCode = ERR_ACN_DECODE_NOTICE_CODE;                 /*COVERAGE_IGNORE*/
	    }
	} /*COVERAGE_IGNORE*/
	if (ret) {
	    /*Decode data */
	    switch(Notice_code)
	    {
	        case Code_a:
	        	pVal->data.kind = Data_a_PRESENT;
	        	ret = BitStream_ReadBit(pBitStrm, (&(pVal->data.u.a)));
	        	break;
	        case Code_b:
	        	pVal->data.kind = Data_b_PRESENT;
	        	ret = BitStream_ReadBit(pBitStrm, (&(pVal->data.u.b)));
	        	break;
	    default:                                    /*COVERAGE_IGNORE*/
	        *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	        ret = FALSE;                    /*COVERAGE_IGNORE*/
	    }
	}   /*COVERAGE_IGNORE*/

    return ret;
}"""

# One item, uPER-like: nothing on the wire, the item is assigned (no check after it).
DECODE_ONE_ITEM = """flag ASN1SCC_Notice_ACN_Decode(ASN1SCC_Notice* pVal, BitStream* pBitStrm, int* pErrCode)
{
    flag ret = TRUE;
	*pErrCode = 0;

	ASN1SCC_Code Notice_code;

	/*Decode Notice_code */
	/* one possible value: nothing on the wire */
	Notice_code = Code_a;
	/* no check of ret after a part that does not write it */
	/*Decode data */
	switch(Notice_code)
	{
	    case Code_a:
	    	pVal->data.kind = Data_a_PRESENT;
	    	ret = BitStream_ReadBit(pBitStrm, (&(pVal->data.u.a)));
	    	break;
	default:                                    /*COVERAGE_IGNORE*/
	    *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	    ret = FALSE;                    /*COVERAGE_IGNORE*/
	}

    return ret;
}"""


class Cov008(unittest.TestCase):
    def test_choice_after_the_determinant_switch_is_proven(self):
        self.assertEqual(check(DECODE_CHOICE_DET, CHOICE_ARM), "ASN1SCC-COV-008")

    def test_choice_after_a_one_item_assignment_is_proven(self):
        self.assertEqual(check(DECODE_ONE_ITEM, CHOICE_ARM), "ASN1SCC-COV-008")

    def test_the_determinant_switch_itself_is_not_exempted(self):
        self.assertEqual(check(DECODE_CHOICE_DET, "*pErrCode = ERR_ACN_DECODE_NOTICE_CODE;                 /*COVERAGE_IGNORE*/"), "")

    def test_item_without_a_case_is_not_proven(self):
        source = DECODE_CHOICE_DET.replace("\t        case Code_b:\n\t        \tpVal->data.kind = Data_b_PRESENT;\n"
                                           "\t        \tret = BitStream_ReadBit(pBitStrm, (&(pVal->data.u.b)));\n\t        \tbreak;\n", "")
        self.assertNotEqual(source, DECODE_CHOICE_DET)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_determinant_switch_without_a_failing_default_is_not_proven(self):
        source = DECODE_CHOICE_DET.replace("\t        ret = FALSE;                            /*COVERAGE_IGNORE*/\n", "")
        self.assertNotEqual(source, DECODE_CHOICE_DET)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_choice_switch_not_under_ret_is_not_proven(self):
        source = DECODE_CHOICE_DET.replace("\tif (ret) {\n\t    /*Decode data */", "\t{\n\t    /*Decode data */")
        self.assertNotEqual(source, DECODE_CHOICE_DET)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_conditional_one_item_assignment_is_not_proven(self):
        source = DECODE_ONE_ITEM.replace("\tNotice_code = Code_a;\n", "\tif (pVal->x) {\n\t    Notice_code = Code_a;\n\t}\n")
        self.assertNotEqual(source, DECODE_ONE_ITEM)
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_determinant_parameter_is_not_proven(self):
        source = DECODE_ONE_ITEM.replace("\tASN1SCC_Code Notice_code;\n", "").replace("\tNotice_code = Code_a;\n", "").replace(
            "int* pErrCode)", "int* pErrCode, ASN1SCC_Code Notice_code)")
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_value_that_is_not_a_label_is_not_proven(self):
        source = DECODE_ONE_ITEM.replace("\tNotice_code = Code_a;\n", "\tNotice_code = Code_c;\n")
        self.assertEqual(check(source, CHOICE_ARM), "")

    def test_determinant_of_an_inline_sequence_under_ret_is_proven(self):
        # the field is decoded inside the `if (ret)` of an inline SEQUENCE component (09-CHOICE/007 header): when that
        # block is not entered, ret stays FALSE and the CHOICE switch does not run either
        source = DECODE_CHOICE_DET.replace(
            "\t/*Decode Notice_code */\n",
            "\tret = BitStream_ReadBit(pBitStrm, (&(pVal->h.a)));\n\tif (ret) {\n\t/*Decode Notice_code */\n").replace(
            "\t} /*COVERAGE_IGNORE*/\n\tif (ret) {\n\t    /*Decode data */",
            "\t} /*COVERAGE_IGNORE*/\n\t}   /*COVERAGE_IGNORE*/\n\tif (ret) {\n\t    /*Decode data */")
        self.assertEqual(source.count("if (ret) {"), 3)
        self.assertIn("\t}   /*COVERAGE_IGNORE*/\n\tif (ret) {\n\t    /*Decode data */", source)
        self.assertEqual(check(source, CHOICE_ARM), "ASN1SCC-COV-008")

    def test_encoder_is_not_proven(self):
        source = DECODE_ONE_ITEM.replace("_ACN_Decode(", "_ACN_Encode(")
        self.assertEqual(check(source, CHOICE_ARM), "")


SPEC_CHOICE = """flag ASN1SCC_P_data_ACN_Decode(ASN1SCC_Data* pVal, BitStream* pBitStrm, int* pErrCode, AcnInsertedFieldRef* P_data_code)
{
    flag ret = TRUE;
	*pErrCode = 0;

	(void)P_data_code;

	switch(P_data_code->value)
	{
	    case 0:
	    	pVal->kind = Data_a_PRESENT;
	    	ret = BitStream_ReadBit(pBitStrm, (&(pVal->u.a)));
	    	break;
	    case 1:
	    	pVal->kind = Data_b_PRESENT;
	    	ret = BitStream_ReadBit(pBitStrm, (&(pVal->u.b)));
	    	break;
	default:                                    /*COVERAGE_IGNORE*/
	    *pErrCode = ERR_INVALID_ENUM_VALUE;         /*COVERAGE_IGNORE*/
	    ret = FALSE;                    /*COVERAGE_IGNORE*/
	}

    return ret;
}
"""

CALLER_CAST = """flag ASN1SCC_P_ACN_Decode(ASN1SCC_P* pVal, BitStream* pBitStrm, int* pErrCode)
{
    flag ret = TRUE;
	*pErrCode = 0;

	ASN1SCC_Code P_code_tmp;
	AcnInsertedFieldRef code = {0};
	asn1SccUint intVal_P_code_tmp;

	/*Decode P_code */
	ret = Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, (&(intVal_P_code_tmp)));
	*pErrCode = ret ? 0 : ERR_ACN_DECODE_P_CODE;
	if (ret) {
	    switch (intVal_P_code_tmp) {
	        case 0:
	            P_code_tmp = Code_a;
	            break;
	        case 1:
	            P_code_tmp = Code_b;
	            break;
	    default:                                    /*COVERAGE_IGNORE*/
	        ret = FALSE;                            /*COVERAGE_IGNORE*/
	        *pErrCode = ERR_ACN_DECODE_P_CODE;                 /*COVERAGE_IGNORE*/
	    }
	} /*COVERAGE_IGNORE*/
	if (ret) {
	    code.value = (asn1SccUint)P_code_tmp;
	}
	if (ret) {
	    /*Decode data */
	    ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);
	}   /*COVERAGE_IGNORE*/

    return ret && ASN1SCC_P_IsConstraintValid(pVal, pErrCode);
}
"""

CALLER_ONE_ITEM = """flag ASN1SCC_P_ACN_Decode(ASN1SCC_P* pVal, BitStream* pBitStrm, int* pErrCode)
{
    flag ret = TRUE;
	*pErrCode = 0;

	ASN1SCC_Code P_code_tmp;
	AcnInsertedFieldRef code = {0};

	/*Decode P_code */
	/* one possible value: nothing on the wire */
	P_code_tmp = Code_a;
	if (ret) {
	    switch (P_code_tmp) {
	        case Code_a: code.value = 0; break;
	    }
	}
	/* no check of ret after a part that does not write it */
	/*Decode data */
	ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);

    return ret && ASN1SCC_P_IsConstraintValid(pVal, pErrCode);
}
"""

PASS_THROUGH = """flag ASN1SCC_P_w_ACN_Decode(ASN1SCC_W* pVal, BitStream* pBitStrm, int* pErrCode, AcnInsertedFieldRef* P_w_code)
{
    flag ret = TRUE;
	*pErrCode = 0;

	(void)P_w_code;

	/*Decode data */
	ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, P_w_code);

    return ret;
}
"""

CODE_ENUM = ["typedef enum {", "    Code_a = 0,", "    Code_b = 1", "} ASN1SCC_Code;"]


def check009(source, headers=(CODE_ENUM,)):
    lines = source.splitlines()
    return proven_unreachable("c", lines, line_of(lines, CHOICE_ARM), CHOICE_ARM, list(headers))


class Cov009(unittest.TestCase):
    def test_caller_stores_the_decoded_item(self):
        self.assertEqual(check009(SPEC_CHOICE + CALLER_CAST), "ASN1SCC-COV-009")

    def test_one_item_determinant(self):
        self.assertEqual(check009(SPEC_CHOICE + CALLER_ONE_ITEM), "ASN1SCC-COV-009")

    def test_ref_passed_through_a_parameter(self):
        source = SPEC_CHOICE + PASS_THROUGH + CALLER_CAST.replace("ASN1SCC_P_data_ACN_Decode((&(pVal->data))",
                                                                  "ASN1SCC_P_w_ACN_Decode((&(pVal->w))")
        self.assertEqual(check009(source), "ASN1SCC-COV-009")

    def test_one_item_inside_an_outer_check(self):
        source = CALLER_ONE_ITEM.replace("""	/*Decode P_code */""", """	ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, (&(pVal->id)), 0, 255);
	if (ret) {
	/*Decode P_code */""").replace("""	ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);
""", """	ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);
	}
""")
        self.assertEqual(check009(SPEC_CHOICE + source), "ASN1SCC-COV-009")

    def test_one_item_after_a_write_of_ret(self):
        source = CALLER_ONE_ITEM.replace("""	/*Decode P_code */""", """	ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, (&(pVal->id)), 0, 255);
	/*Decode P_code */""")
        self.assertEqual(check009(SPEC_CHOICE + source), "")

    def test_enum_values_unknown(self):
        self.assertEqual(check009(SPEC_CHOICE + CALLER_CAST, headers=()), "")

    def test_item_value_without_case(self):
        header = ["typedef enum {", "    Code_a = 0,", "    Code_b = 5", "} ASN1SCC_Code;"]
        self.assertEqual(check009(SPEC_CHOICE + CALLER_CAST, headers=(header,)), "")

    def test_call_may_run_after_a_failed_decode(self):
        source = CALLER_CAST.replace("""	if (ret) {
	    /*Decode data */
	    ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);
	}   /*COVERAGE_IGNORE*/""", """	/*Decode data */
	ret = ASN1SCC_P_data_ACN_Decode((&(pVal->data)), pBitStrm, pErrCode, &code);""")
        self.assertEqual(check009(SPEC_CHOICE + source), "")

    def test_store_under_a_presence_condition(self):
        source = CALLER_CAST.replace("""	if (ret) {
	    code.value = (asn1SccUint)P_code_tmp;
	}""", """	if (pVal->exist.x) {
	    code.value = (asn1SccUint)P_code_tmp;
	}""")
        self.assertEqual(check009(SPEC_CHOICE + source), "")

    def test_other_caller_stores_a_wire_value(self):
        other = CALLER_CAST.replace("ASN1SCC_P_ACN_Decode(", "ASN1SCC_Q_ACN_Decode(").replace(
            "code.value = (asn1SccUint)P_code_tmp;", "code.value = intVal_P_code_tmp;")
        self.assertEqual(check009(SPEC_CHOICE + CALLER_CAST + other), "")

    def test_no_caller(self):
        self.assertEqual(check009(SPEC_CHOICE), "")


# ASN1SCC-COV-010 (coverage step 14e, E5 B): the region check after 'size deduced' contents
REGION_C = """flag ASN1SCC_P_ACN_Decode(ASN1SCC_P* pVal, BitStream* pBitStrm, int* pErrCode)
{
    {
        long acn_saved_count = pBitStrm->count;
        long acn_expected_end = pBitStrm->currentByte + (long)acn_nCount;
        int acn_end_bit = pBitStrm->currentBit;
        int acn_saved_tail_bits = pBitStrm->unusedTailBits;
        pBitStrm->count = acn_expected_end + (acn_end_bit != 0);
        /*the region ends at bit acn_end_bit of its last byte: 'size deduced' contents must not see the rest of it*/
        pBitStrm->unusedTailBits = (8 - acn_end_bit) % 8;
        ret = ASN1SCC_List_ACN_Decode((&(pVal->payload)), pBitStrm, pErrCode);
        pBitStrm->count = acn_saved_count;
        pBitStrm->unusedTailBits = acn_saved_tail_bits;
        if (ret && pBitStrm->currentByte * 8L + pBitStrm->currentBit > acn_expected_end * 8L + acn_end_bit) {
            /*the contents read past the end of the region (into the rest of its last byte)*/
            ret = FALSE; /*COVERAGE_IGNORE*/
            *pErrCode = ERR_ACN_DECODE_P_PAYLOAD_2; /*COVERAGE_IGNORE*/
        }
        pBitStrm->currentByte = acn_expected_end;
    }
    return ret;
}
"""
DEDUCED_C = """flag ASN1SCC_List_ACN_Decode(ASN1SCC_List* pVal, BitStream* pBitStrm, int* pErrCode)
{
    {
        long ded_avail_bits = (pBitStrm->count * 8L - pBitStrm->unusedTailBits - 0) - (pBitStrm->currentByte * 8L + pBitStrm->currentBit);
        ret = ASN1SCC_Item_ACN_Decode((&(pVal->arr[0])), pBitStrm, pErrCode);
    }
    return ret;
}
"""
PLAIN_C = """flag ASN1SCC_List_ACN_Decode(ASN1SCC_List* pVal, BitStream* pBitStrm, int* pErrCode)
{
    ret = Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, (&(pVal->a)));
    return ret;
}
"""
NESTED_C = """flag ASN1SCC_List_ACN_Decode(ASN1SCC_List* pVal, BitStream* pBitStrm, int* pErrCode)
{
    {
        pBitStrm->count = acn_end_byte + (acn_end_bit != 0);
        ret = ASN1SCC_Inner_ACN_Decode((&(pVal->b)), pBitStrm, pErrCode);
        pBitStrm->count = acn_saved_count;
    }
    return ret;
}
flag ASN1SCC_Inner_ACN_Decode(ASN1SCC_Inner* pVal, BitStream* pBitStrm, int* pErrCode)
{
    long ded_avail_bits = (pBitStrm->count * 8L - pBitStrm->unusedTailBits - 0) - (pBitStrm->currentByte * 8L + pBitStrm->currentBit);
    return ret;
}
"""
REGION_ADA = """procedure ASN1SCC_P_ACN_Decode_aux(val: in out ASN1SCC_P; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
begin
    declare --COVERAGE_IGNORE
        acn_expected_end : constant Natural := bs.Current_Bit_Pos + Natural(acn_nCount) * 8;
        acn_saved_end : constant Natural := bs.End_Bit_Pos;
    begin
        --  'size deduced' contents end with the region
        bs.End_Bit_Pos := acn_expected_end;
        ASN1SCC_List_ACN_Decode_aux(val.payload, bs, result);
        bs.End_Bit_Pos := acn_saved_end;
        if result.Success and then bs.Current_Bit_Pos > acn_expected_end then
            result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => ERR_ACN_DECODE_P_PAYLOAD_2);  --COVERAGE_IGNORE (corrupted input only)
        end if;
        bs.Current_Bit_Pos := acn_expected_end;
    end;
end ASN1SCC_P_ACN_Decode_aux;
"""
DEDUCED_ADA = """procedure ASN1SCC_List_ACN_Decode_aux(val: in out ASN1SCC_List; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
begin
    declare
        Ded_Avail_Bits : constant Integer := (bs.End_Bit_Pos - 0) - bs.Current_Bit_Pos;
    begin
        null;
    end;
end ASN1SCC_List_ACN_Decode_aux;
"""


def check010(language, source, others=()):
    lines = source.splitlines()
    check = next(i for i, line in enumerate(lines, 1)
                 if "8L + acn_end_bit) {" in line or "Current_Bit_Pos > acn_expected_end then" in line)
    first = next(i for i, line in enumerate(lines, 1) if i > check and
                 ("ret = FALSE;" in line or "result := adaasn1rtl.ASN1_RESULT'(Success => False" in line))
    return proven_unreachable(language, lines, first, lines[first - 1],
                              sources=[o.splitlines() for o in others])


class Cov010(unittest.TestCase):
    def test_deduced_contents_in_the_same_file(self):
        self.assertEqual(check010("c", REGION_C + DEDUCED_C), "ASN1SCC-COV-010")

    def test_deduced_contents_in_another_source(self):
        self.assertEqual(check010("c", REGION_C, [DEDUCED_C]), "ASN1SCC-COV-010")

    def test_inline_deduced_contents(self):
        inline = REGION_C.replace(
            "ret = ASN1SCC_List_ACN_Decode((&(pVal->payload)), pBitStrm, pErrCode);",
            "long ded_avail_bits = (pBitStrm->count * 8L - pBitStrm->unusedTailBits - 8) - (pBitStrm->currentByte * 8L + pBitStrm->currentBit);")
        self.assertEqual(check010("c", inline), "ASN1SCC-COV-010")

    def test_contents_without_deduced_part(self):
        self.assertEqual(check010("c", REGION_C + PLAIN_C), "")

    def test_deduced_part_only_inside_a_nested_region(self):
        self.assertEqual(check010("c", REGION_C + NESTED_C), "")

    def test_region_without_deduced_end(self):
        source = REGION_C.replace("        pBitStrm->unusedTailBits = (8 - acn_end_bit) % 8;\n", "")
        self.assertEqual(check010("c", source + DEDUCED_C), "")

    def test_other_check_is_not_proven(self):
        source = REGION_C.replace("acn_expected_end * 8L + acn_end_bit) {", "acn_end_byte * 8L + acn_end_bit) {")
        self.assertEqual(check010("c", source + DEDUCED_C), "")

    def test_ada_deduced_contents(self):
        self.assertEqual(check010("Ada", REGION_ADA + DEDUCED_ADA), "ASN1SCC-COV-010")

    def test_ada_marked_shape(self):
        marked = REGION_ADA.replace(
            "then\n            result :=",
            "then\n            pragma Annotate (Xcov, Exempt_On, \"ASN1SCC-COV-010: x\");\n            result :=")
        self.assertEqual(check010("Ada", marked + DEDUCED_ADA), "ASN1SCC-COV-010")

    def test_ada_contents_without_deduced_part(self):
        self.assertEqual(check010("Ada", REGION_ADA), "")

    def _choice_region(self, second):
        chain = """    if ((P_kind->value == 1)) {
        pVal->kind = P_a_PRESENT;
        ret = ASN1SCC_List_ACN_Decode((&(pVal->u.a)), pBitStrm, pErrCode);
    }
    else if ((P_kind->value == 2)) {
        pVal->kind = P_b_PRESENT;
        ret = %s((&(pVal->u.b)), pBitStrm, pErrCode);
    }
    else {
        *pErrCode = ERR_ACN_DECODE_P_PAYLOAD;         /*COVERAGE_IGNORE*/
        ret = FALSE;                    /*COVERAGE_IGNORE*/
    }
""" % second
        return REGION_C.replace("        ret = ASN1SCC_List_ACN_Decode((&(pVal->payload)), pBitStrm, pErrCode);\n", chain)

    def test_choice_region_every_alternative_deduced(self):
        source = self._choice_region("ASN1SCC_List2_ACN_Decode")
        self.assertEqual(check010("c", source + DEDUCED_C + DEDUCED_C.replace("ASN1SCC_List_", "ASN1SCC_List2_")),
                         "ASN1SCC-COV-010")

    def test_choice_region_one_alternative_not_deduced(self):
        source = self._choice_region("ASN1SCC_Value_ACN_Decode")
        self.assertEqual(check010("c", source + DEDUCED_C + PLAIN_C.replace("ASN1SCC_List_", "ASN1SCC_Value_")), "")

    def test_ada_choice_region_one_alternative_not_deduced(self):
        chain = """        if ((P_kind.Value = 1)) then
          ASN1SCC_List_ACN_Decode_aux(val.a, bs, result);
        elsif ((P_kind.Value = 4)) then
          ASN1SCC_Value_ACN_Decode_aux(val.b, bs, result);
        else
            result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_DECODE_P_PAYLOAD);		-- COVERAGE_IGNORE
        end if;
"""
        source = REGION_ADA.replace("        ASN1SCC_List_ACN_Decode_aux(val.payload, bs, result);\n", chain)
        value = DEDUCED_ADA.replace("ASN1SCC_List_", "ASN1SCC_Value_").replace(
            "Ded_Avail_Bits : constant Integer := (bs.End_Bit_Pos - 0) - bs.Current_Bit_Pos;", "X : Integer := 0;")
        self.assertEqual(check010("Ada", source + DEDUCED_ADA + value), "")
        self.assertEqual(check010("Ada", source + DEDUCED_ADA + DEDUCED_ADA.replace("ASN1SCC_List_", "ASN1SCC_Value_")),
                         "ASN1SCC-COV-010")


class FunctionKind(unittest.TestCase):
    def test_ber_needs_the_encoding_suffix(self):
        self.assertEqual(function_kind("ASN1SCC_TC_number_of_cycles_Decode"), "uper-decode")
        self.assertEqual(function_kind("T_BER_Decode"), "ber-decode")
        self.assertEqual(function_kind("T_XER_Encode"), "xer-encode")



# ASN1SCC-COV-011 (coverage step 14e, E5 D, Ada): the "region does not fit the stream" arm after an embedded length
EMBEDDED_ADA = """procedure ASN1SCC_P_ACN_Decode_aux(val: in out ASN1SCC_P; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
begin
    declare
        acn_nCount : Integer;
    begin
        result.ErrorCode := ERR_ACN_DECODE_P_2;
        adaasn1rtl.encoding.uper.UPER_Dec_ConstraintWholeNumberInt(bs, acn_nCount, 1, 3, 2, result.Success);
        if result.Success then
            if bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 and then
               acn_nCount >= 0 and then acn_nCount <= (bs.Size_In_Bytes * 8 - bs.Current_Bit_Pos) / 8
            then
                declare --COVERAGE_IGNORE
                    acn_expected_end : constant Natural := bs.Current_Bit_Pos + Natural(acn_nCount) * 8;
                begin
                    ASN1SCC_Inner_ACN_Decode_aux(val, bs, result);
                    bs.Current_Bit_Pos := acn_expected_end;
                end;
            else
                result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => adaasn1rtl.ERR_INSUFFICIENT_DATA); --COVERAGE_IGNORE
            end if;
        end if;
    end;
end ASN1SCC_P_ACN_Decode_aux;
"""


def check011(source):
    lines = source.splitlines()
    first = next(i for i, line in enumerate(lines, 1) if "ERR_INSUFFICIENT_DATA" in line)
    return proven_unreachable("Ada", lines, first, lines[first - 1])


class Cov011(unittest.TestCase):
    def test_embedded_length(self):
        self.assertEqual(check011(EMBEDDED_ADA), "ASN1SCC-COV-011")

    def test_marked_shape(self):
        marked = EMBEDDED_ADA.replace(
            "else\n                result :=",
            "else\n                pragma Annotate (Xcov, Exempt_On, \"ASN1SCC-COV-011: x\");\n                result :=")
        self.assertEqual(check011(marked), "ASN1SCC-COV-011")

    def test_length_from_a_field_is_not_proven(self):
        # an external size field (ext field / AcnInsertedFieldRef) may hold any value of its encoding
        source = EMBEDDED_ADA.replace(
            "        adaasn1rtl.encoding.uper.UPER_Dec_ConstraintWholeNumberInt(bs, acn_nCount, 1, 3, 2, result.Success);\n",
            "        adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize_8(bs, acn_nCount, result.Success);\n")
        self.assertEqual(check011(source), "")

    def test_assignment_between_read_and_check_is_not_proven(self):
        source = EMBEDDED_ADA.replace("        if result.Success then\n            if bs.",
                                      "        acn_nCount := acn_nCount * 2;\n        if result.Success then\n            if bs.")
        self.assertEqual(check011(source), "")

    def test_other_condition_is_not_proven(self):
        source = EMBEDDED_ADA.replace("acn_nCount <= (bs.Size_In_Bytes * 8 - bs.Current_Bit_Pos) / 8",
                                      "acn_nCount <= (bs.Size_In_Bytes * 8 - bs.Current_Bit_Pos) / 16")
        self.assertEqual(check011(source), "")


class Cov010AdaBitString(unittest.TestCase):
    def test_bit_string_region_with_deduced_contents(self):
        bits = REGION_ADA.replace("Natural(acn_nCount) * 8;", "Natural(P_len.Value);")
        self.assertEqual(check010("Ada", bits + DEDUCED_ADA), "ASN1SCC-COV-010")

    def test_bit_string_region_without_deduced_contents(self):
        bits = REGION_ADA.replace("Natural(acn_nCount) * 8;", "Natural(P_len.Value);")
        self.assertEqual(check010("Ada", bits), "")


# ASN1SCC-COV-009 in Ada (coverage step 14g)
SPEC_CHOICE_ADA = """procedure ASN1SCC_P_data_ACN_Decode_aux(val: in out ASN1SCC_Data; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; P_data_code : in out adaasn1rtl.encoding.acn.AcnInsertedFieldRef)
is
begin
    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    case P_data_code.Value is
        when 1 =>
          val := ASN1SCC_Data'(kind => Data_a_PRESENT, a => 0);
        when 5 =>
          val := ASN1SCC_Data'(kind => Data_b_PRESENT, b => False);

    when others => -- COVERAGE_IGNORE
            result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => ERR_ACN_DECODE_P_DATA); -- COVERAGE_IGNORE
    end case;
end ASN1SCC_P_data_ACN_Decode_aux;
"""

ADA_ARM = "result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => ERR_ACN_DECODE_P_DATA); -- COVERAGE_IGNORE"

CALLER_ADA = """procedure ASN1SCC_P_ACN_Decode_aux(val: in out ASN1SCC_P; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    P_code_tmp : ASN1SCC_Code;
    code : adaasn1rtl.encoding.acn.AcnInsertedFieldRef := (others => <>);
    intVal_P_code_tmp : adaasn1rtl.Asn1UInt;
begin
    adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize_8(bs, intVal_P_code_tmp, 1, 5, result);
    result.ErrorCode := ERR_ACN_DECODE_P_CODE;
    if result.Success then
        case intVal_P_code_tmp is
            when 1 => P_code_tmp := Code_a;
            when 5 => P_code_tmp := Code_b;
        when others =>
            P_code_tmp := Code_a;
            result := adaasn1rtl.ASN1_RESULT'(Success => False, ErrorCode => ERR_ACN_DECODE_P_CODE);
        end case;
    else
        P_code_tmp := Code_a;
        result.ErrorCode := ERR_ACN_DECODE_P_CODE;
    end if;
    if result.Success then
        code.Value := adaasn1rtl.Asn1UInt(ASN1SCC_Code'Enum_Rep(P_code_tmp));
    end if;
    if result.Success then
        -- Decode data
        ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);
    end if;
end ASN1SCC_P_ACN_Decode_aux;
"""

CODE_SPEC_ADA = ["type ASN1SCC_Code is (Code_a, Code_b) with Size => adaasn1rtl.Enumerated_Size;",
                 "for ASN1SCC_Code use", "    (Code_a => 1, Code_b => 5);"]


def check009ada(source, specs=(CODE_SPEC_ADA,), others=()):
    lines = source.splitlines()
    return proven_unreachable("Ada", lines, line_of(lines, ADA_ARM), ADA_ARM, list(specs),
                              [o.splitlines() for o in others])


class Cov009Ada(unittest.TestCase):
    def test_enum_rep_store(self):
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + CALLER_ADA), "ASN1SCC-COV-009")

    def test_caller_in_another_body(self):
        self.assertEqual(check009ada(SPEC_CHOICE_ADA, others=(CALLER_ADA.replace(
            "        ASN1SCC_P_data_ACN_Decode_aux(", "        Other.ASN1SCC_P_data_ACN_Decode_aux("),)), "ASN1SCC-COV-009")

    def test_case_expression_store(self):
        source = CALLER_ADA.replace("code.Value := adaasn1rtl.Asn1UInt(ASN1SCC_Code'Enum_Rep(P_code_tmp));",
                                    "code.Value := (case P_code_tmp is\n            when Code_a => adaasn1rtl.Asn1UInt(1),\n"
                                    "            when Code_b => adaasn1rtl.Asn1UInt(5));")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source, specs=()), "ASN1SCC-COV-009")

    def test_case_expression_value_not_a_label(self):
        source = CALLER_ADA.replace("code.Value := adaasn1rtl.Asn1UInt(ASN1SCC_Code'Enum_Rep(P_code_tmp));",
                                    "code.Value := (case P_code_tmp is\n            when Code_a => adaasn1rtl.Asn1UInt(1),\n"
                                    "            when Code_b => adaasn1rtl.Asn1UInt(7));")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source, specs=()), "")

    def test_unguarded_store_after_full_range_read(self):
        source = CALLER_ADA.replace("""    if result.Success then
        code.Value := adaasn1rtl.Asn1UInt(ASN1SCC_Code'Enum_Rep(P_code_tmp));
    end if;
    if result.Success then
        -- Decode data
        ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);
    end if;""", """    code.Value := adaasn1rtl.Asn1UInt(ASN1SCC_Code'Enum_Rep(P_code_tmp));
    -- Decode data
    ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);""")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source), "ASN1SCC-COV-009")

    def test_pass_through_parameter(self):
        middle = """procedure ASN1SCC_P_w_ACN_Decode_aux(val: in out ASN1SCC_W; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; P_w_code : in out adaasn1rtl.encoding.acn.AcnInsertedFieldRef)
is
begin
    ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, P_w_code);
end ASN1SCC_P_w_ACN_Decode_aux;
"""
        caller = CALLER_ADA.replace("ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);",
                                    "ASN1SCC_P_w_ACN_Decode_aux(val.w, bs, result, code);")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + middle + caller), "ASN1SCC-COV-009")

    def test_label_missing_in_representation(self):
        spec = ["type ASN1SCC_Code is (Code_a, Code_b);", "for ASN1SCC_Code use", "    (Code_a => 1, Code_b => 6);"]
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + CALLER_ADA, specs=(spec,)), "")

    def test_no_representation_clause_uses_positions(self):
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + CALLER_ADA, specs=(["type ASN1SCC_Code is (Code_a, Code_b);"],)), "")

    def test_local_not_assigned_on_every_path(self):
        source = CALLER_ADA.replace("""    else
        P_code_tmp := Code_a;
        result.ErrorCode := ERR_ACN_DECODE_P_CODE;
    end if;""", """    else
        result.ErrorCode := ERR_ACN_DECODE_P_CODE;
    end if;""")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source), "")

    def test_local_with_initializer(self):
        source = CALLER_ADA.replace("P_code_tmp : ASN1SCC_Code;", "P_code_tmp : ASN1SCC_Code := Code_a;")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source), "")

    def test_call_not_after_the_store(self):
        source = CALLER_ADA.replace("""    if result.Success then
        -- Decode data
        ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);
    end if;""", """    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    if result.Success then
        -- Decode data
        ASN1SCC_P_data_ACN_Decode_aux(val.data, bs, result, code);
    end if;""")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + source), "")

    def test_ref_written_by_another_callee(self):
        writer = """procedure ASN1SCC_P_hdr_ACN_Decode_aux(val: in out ASN1SCC_H; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; P_hdr_code : in out adaasn1rtl.encoding.acn.AcnInsertedFieldRef)
is
begin
    adaasn1rtl.encoding.acn.Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange(bs, P_hdr_code.Value);
end ASN1SCC_P_hdr_ACN_Decode_aux;
"""
        caller = CALLER_ADA.replace("""    if result.Success then
        -- Decode data""", """    ASN1SCC_P_hdr_ACN_Decode_aux(val.hdr, bs, result, code);
    if result.Success then
        -- Decode data""")
        self.assertEqual(check009ada(SPEC_CHOICE_ADA + writer + caller), "")

    def test_no_call(self):
        self.assertEqual(check009ada(SPEC_CHOICE_ADA), "")

    def test_selector_not_a_parameter(self):
        source = SPEC_CHOICE_ADA.replace("case P_data_code.Value is", "case other.Value is")
        self.assertEqual(check009ada(source + CALLER_ADA), "")


# ASN1SCC-COV-001 in Ada, ALWAYS ABSENT alternatives (coverage step 14g, K2)
ABSENT_ADA = """procedure ASN1SCC_T_SubThing_ACN_Decode_aux(val: in out ASN1SCC_T_SubThing; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    TEST_CASE_T_SubThing_index_tmp:adaasn1rtl.Asn1Int;
begin
    result.ErrorCode := ERR_ACN_DECODE_T_SUBTHING;
    adaasn1rtl.encoding.Dec_ConstraintWholeNumber(bs, TEST_CASE_T_SubThing_index_tmp, 0, 1, 1, result.Success);
    if result.Success AND TEST_CASE_T_SubThing_index_tmp >= 0 AND  TEST_CASE_T_SubThing_index_tmp <= 1 then
        case ASN1SCC_T_SubThing_index_range(TEST_CASE_T_SubThing_index_tmp) is
            when 0 =>
              val := ASN1SCC_T_SubThing'(kind => T_Thing_field2_PRESENT, field2 => 0);
              ASN1SCC_T_UInt8_ACN_Decode_aux(val.field2, bs, result);
            when 1 =>
              val := ASN1SCC_T_SubThing'(kind => T_Thing_field3_PRESENT, field3 => 0);
              ASN1SCC_T_UInt8_ACN_Decode_aux(val.field3, bs, result);
            when 2 =>
                result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_DECODE_T_SUBTHING);		-- COVERAGE_IGNORE
        end case;
    end if;
end ASN1SCC_T_SubThing_ACN_Decode_aux;
"""
ABSENT_ARM = "result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_DECODE_T_SUBTHING);"


def check001absent(source):
    lines = source.splitlines()
    return proven_unreachable("Ada", lines, line_of(lines, ABSENT_ARM), ABSENT_ARM)


class Cov001AdaAbsent(unittest.TestCase):
    def test_arm_above_the_checked_range(self):
        self.assertEqual(check001absent(ABSENT_ADA), "ASN1SCC-COV-001")

    def test_arm_inside_the_checked_range(self):
        self.assertEqual(check001absent(ABSENT_ADA.replace("<= 1 then", "<= 2 then")), "")

    def test_no_range_check_above_the_case(self):
        source = ABSENT_ADA.replace("""    if result.Success AND TEST_CASE_T_SubThing_index_tmp >= 0 AND  TEST_CASE_T_SubThing_index_tmp <= 1 then
""", """    if result.Success then
""")
        self.assertEqual(check001absent(source), "")

    def test_function_as_selector(self):
        # cycle 15t-a r2: the guard path takes only the index subtype conversion too
        self.assertEqual(check001absent(ABSENT_ADA.replace("case ASN1SCC_T_SubThing_index_range(", "case Shift_Index(")), "")

    def test_check_of_another_variable(self):
        self.assertEqual(check001absent(ABSENT_ADA.replace("case ASN1SCC_T_SubThing_index_range(TEST_CASE_T_SubThing_index_tmp) is",
                                                           "case ASN1SCC_T_SubThing_index_range(other_tmp) is")), "")


# Cycle 15t-a: the full index of the present alternatives read with the _FullRange twin, no guard above the case
ABSENT_FULL_ADA = """procedure PDU1_ACN_Decode_aux(val: in out PDU1; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    TEST_CASE_PDU1_item_index_tmp:adaasn1rtl.Asn1Int;
begin
    result := adaasn1rtl.ASN1_RESULT'(Success => True, ErrorCode => ERR_ACN_DECODE_PDU1_ITEM);
    -- cannot fail, no result to check: every index of the field is an alternative
    adaasn1rtl.encoding.uper.UPER_Dec_ConstraintWholeNumber_FullRange(bs, TEST_CASE_PDU1_item_index_tmp, 0, 1);
    case PDU1_item_index_range(TEST_CASE_PDU1_item_index_tmp) is
        when 0 =>
          val.item := PDU1_item'(kind => a_PRESENT, a => 0);
          adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber_FullRange(bs, val.item.a, 0, 8);
        when 1 =>
          val.item := PDU1_item'(kind => b_PRESENT, b => 0);
          result.ErrorCode := ERR_ACN_DECODE_PDU1_ITEM_B;
          adaasn1rtl.encoding.uper.UPER_Dec_ConstraintPosWholeNumber(bs, val.item.b, 0, 1000, 10, result.Success);
        when 2 =>
            result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_DECODE_PDU1_ITEM);		-- COVERAGE_IGNORE
    end case;
end PDU1_ACN_Decode_aux;
"""
ABSENT_FULL_ARM = "result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_DECODE_PDU1_ITEM);"


def check001absentFull(source):
    lines = source.splitlines()
    return proven_unreachable("Ada", lines, line_of(lines, ABSENT_FULL_ARM), ABSENT_FULL_ARM)


class Cov001AdaAbsentFullIndex(unittest.TestCase):
    def test_arm_above_the_index_range(self):
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA), "ASN1SCC-COV-001")

    def test_arm_inside_the_index_range(self):
        # 2 bits: the index can be 2
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA.replace("index_tmp, 0, 1);", "index_tmp, 0, 2);")), "")

    def test_index_with_another_minimum(self):
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA.replace("index_tmp, 0, 1);", "index_tmp, 1, 1);")), "")

    def test_read_of_another_variable(self):
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA.replace("_FullRange(bs, TEST_CASE_PDU1_item_index_tmp,",
                                                                    "_FullRange(bs, other_tmp,")), "")

    def test_checked_read_without_guard(self):
        # a checked read (it may fail and leave any value) without the range guard proves nothing
        source = ABSENT_FULL_ADA.replace("UPER_Dec_ConstraintWholeNumber_FullRange(bs, TEST_CASE_PDU1_item_index_tmp, 0, 1);",
                                         "Dec_ConstraintWholeNumber(bs, TEST_CASE_PDU1_item_index_tmp, 0, 1, 1, result.Success);")
        self.assertEqual(check001absentFull(source), "")

    def test_function_as_selector(self):
        # cycle 15t-a r2 (Codex #5): only the index subtype conversion is the decoded index
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA.replace("case PDU1_item_index_range(", "case Shift_Index(")), "")

    def test_package_qualified_selector(self):
        self.assertEqual(check001absentFull(ABSENT_FULL_ADA.replace("case PDU1_item_index_range(", "case WC_Base.ASN1SCC_Ch_index_range(")),
                         "ASN1SCC-COV-001")

    def test_statement_between_read_and_case(self):
        source = ABSENT_FULL_ADA.replace("""index_tmp, 0, 1);
    case""", """index_tmp, 0, 1);
    TEST_CASE_PDU1_item_index_tmp := 2;
    case""")
        self.assertEqual(check001absentFull(source), "")


# ASN1SCC-COV-012 (cycle g101-a): Ada encoder arms that the entry validation rejects
COV012_SPEC = """\
package Sub with SPARK_Mode
is
type DataRecord_status is (DataRecord_status_idle, DataRecord_status_active, DataRecord_status_error) with Size => 32;
type DataValue_selection is (DataValue_intValue_PRESENT, DataValue_realValue_PRESENT, DataValue_stringValue_PRESENT);
procedure Active_ACN_Encode_aux(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT);
procedure Numeric_ACN_Encode_aux(val : Numeric; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT);
procedure Outer_ACN_Encode_aux(val : Outer; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT);
end Sub;
"""

COV012_ADA = """\
package body Sub with SPARK_Mode is
function Active_IsConstraintValid(val : Active) return adaasn1rtl.ASN1_RESULT
is
    ret : adaasn1rtl.ASN1_RESULT := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
begin
    ret.Success := ((1 <= val.id) AND (val.id <= 1000));
    if ret.Success then
        ret.Success := (val.status = DataRecord_status_active);
    end if;
    ret.ErrorCode := (if ret.Success then 0 else ERR_ACTIVE);
    return ret;
end Active_IsConstraintValid;

function DataValue_IsConstraintValid(val : DataValue) return adaasn1rtl.ASN1_RESULT
is
    ret : adaasn1rtl.ASN1_RESULT := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
begin
    case val.kind is
        WHEN DataValue_intValue_PRESENT =>
            ret := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
        WHEN DataValue_realValue_PRESENT =>
            ret := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
        WHEN DataValue_stringValue_PRESENT =>
            ret := DataValue_stringValue_IsConstraintValid(val.stringValue);
    end case;
    return ret;
end DataValue_IsConstraintValid;

function Numeric_IsConstraintValid(val : Numeric) return adaasn1rtl.ASN1_RESULT
is
    ret : adaasn1rtl.ASN1_RESULT := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
begin
    ret := DataValue_IsConstraintValid(val);
    if ret.Success then
        ret.Success := val.kind = DataValue_intValue_PRESENT;
        if not ret.Success then
            ret.Success := val.kind = DataValue_realValue_PRESENT;
        end if;
        ret.ErrorCode := (if ret.Success then 0 else ERR_NUMERIC);
    end if;
    return ret;
end Numeric_IsConstraintValid;

function Outer_IsConstraintValid(val : Outer) return adaasn1rtl.ASN1_RESULT
is
    ret : adaasn1rtl.ASN1_RESULT := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
begin
    ret := Active_IsConstraintValid(val.rec);
    if ret.Success then
        ret := Numeric_IsConstraintValid(val.num);
    end if;
    return ret;
end Outer_IsConstraintValid;

procedure Active_ACN_Encode_Body_aux(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
with
    Pre => Active_IsConstraintValid(val).Success;
procedure Active_ACN_Encode_Body_aux(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    intVal_val_status : adaasn1rtl.Asn1UInt;
begin
    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    adaasn1rtl.encoding.uper.UPER_Enc_UnConstraintWholeNumber(bs, val.id);
    case val.status is
        when DataRecord_status_idle    => intVal_val_status := 0;
        when DataRecord_status_active    => intVal_val_status := 1;
        when DataRecord_status_error    => intVal_val_status := 2;
    end case;
    adaasn1rtl.encoding.uper.UPER_Enc_ConstraintPosWholeNumber(bs, intVal_val_status, 0, 2);
end Active_ACN_Encode_Body_aux;

procedure Active_ACN_Encode_aux(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is

begin
    result := Active_IsConstraintValid(val);
    if result.Success then
        Active_ACN_Encode_Body_aux(val, bs, result);
    end if;
end Active_ACN_Encode_aux;

procedure Numeric_ACN_Encode_aux(val : Numeric; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is

begin
    result := Numeric_IsConstraintValid(val);
    if result.Success then
        case val.kind is
            when DataValue_intValue_PRESENT =>
                adaasn1rtl.encoding.Enc_ConstraintWholeNumber(bs, 0, 0, 1);
            when DataValue_realValue_PRESENT =>
                adaasn1rtl.encoding.Enc_ConstraintWholeNumber(bs, 1, 0, 1);
            when DataValue_stringValue_PRESENT =>
                result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_ENCODE_NUMERIC);		-- COVERAGE_IGNORE
        end case;
    end if;
end Numeric_ACN_Encode_aux;

procedure Outer_ACN_Encode_Body_aux(val : Outer; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    intVal_val_rec_status : adaasn1rtl.Asn1UInt;
begin
    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    if val.exist.opt = 1 then
        adaasn1rtl.encoding.uper.UPER_Enc_UnConstraintWholeNumber(bs, val.opt);
    end if;
    case val.rec.status is
        when DataRecord_status_idle    => intVal_val_rec_status := 0;
        when DataRecord_status_active    => intVal_val_rec_status := 1;
        when DataRecord_status_error    => intVal_val_rec_status := 2;
    end case;
    case val.num.kind is
        when DataValue_intValue_PRESENT =>
            adaasn1rtl.encoding.Enc_ConstraintWholeNumber(bs, 0, 0, 1);
        when DataValue_realValue_PRESENT =>
            adaasn1rtl.encoding.Enc_ConstraintWholeNumber(bs, 1, 0, 1);
        when DataValue_stringValue_PRESENT =>
            result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_ENCODE_OUTER_NUM);		-- COVERAGE_IGNORE
    end case;
end Outer_ACN_Encode_Body_aux;

procedure Outer_ACN_Encode_aux(val : Outer; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is

begin
    result := Outer_IsConstraintValid(val);
    if result.Success then
        Outer_ACN_Encode_Body_aux(val, bs, result);
    end if;
end Outer_ACN_Encode_aux;
end Sub;
"""


def check012(source, arm, occurrence=1, specs=(COV012_SPEC,), others=()):
    lines = source.splitlines()
    first = line_of(lines, arm, occurrence)
    if not re.search(r"=>\s*\S", re.sub(r"pragma\s+Annotate\s*\([^;]*\)\s*;", "", lines[first - 1].split("--")[0])):
        first += 1
    return proven_unreachable("Ada", lines, first, "", list(specs), [o.splitlines() for o in others])


class Cov012Ada(unittest.TestCase):
    def test_excluded_item_in_private_body(self):
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_idle"), "ASN1SCC-COV-012")
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_error"), "ASN1SCC-COV-012")

    def test_permitted_item_is_not_proven(self):
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_active"), "")

    def test_absent_alternative_under_own_entry_validation(self):
        # the base validator first, then the union of the permitted alternatives (if not ret.Success)
        self.assertEqual(check012(COV012_ADA, "when DataValue_stringValue_PRESENT =>"), "ASN1SCC-COV-012")

    def test_present_alternative_is_not_proven(self):
        self.assertEqual(check012(COV012_ADA, "when DataValue_intValue_PRESENT =>"), "")

    def test_inline_components_through_child_validators(self):
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_idle", 2), "ASN1SCC-COV-012")
        self.assertEqual(check012(COV012_ADA, "when DataValue_stringValue_PRESENT =>", 2), "ASN1SCC-COV-012")
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_active", 2), "")

    def test_marked_shape(self):
        marked = COV012_ADA.replace(
            "when DataRecord_status_idle    => intVal_val_status := 0;",
            'when DataRecord_status_idle    => pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-012: x"); '
            "intVal_val_status := 0; pragma Annotate (Xcov, Exempt_Off);").replace(
            "when DataValue_stringValue_PRESENT =>\n                result",
            'when DataValue_stringValue_PRESENT => pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-012: x");\n'
            "                result")
        self.assertEqual(check012(marked, "when DataRecord_status_idle"), "ASN1SCC-COV-012")
        self.assertEqual(check012(marked, "when DataValue_stringValue_PRESENT =>"), "ASN1SCC-COV-012")

    def test_body_without_validated_caller(self):
        # a second caller that does not validate first
        source = COV012_ADA.replace("end Sub;\n", """procedure Other(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
begin
    Active_ACN_Encode_Body_aux(val, bs, result);
end Other;
end Sub;
""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_body_declared_in_the_spec(self):
        spec = COV012_SPEC.replace("end Sub;", "procedure Active_ACN_Encode_Body_aux(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT);\nend Sub;")
        self.assertEqual(check012(COV012_ADA, "when DataRecord_status_idle", specs=(spec,)), "")

    def test_call_outside_the_validated_block(self):
        source = COV012_ADA.replace("""    result := Active_IsConstraintValid(val);
    if result.Success then
        Active_ACN_Encode_Body_aux(val, bs, result);
    end if;""", """    result := Active_IsConstraintValid(val);
    if result.Success then
        null;
    end if;
    Active_ACN_Encode_Body_aux(val, bs, result);""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_validation_of_another_value(self):
        source = COV012_ADA.replace("""    result := Active_IsConstraintValid(val);
    if result.Success then
        Active_ACN_Encode_Body_aux(val, bs, result);""", """    result := Active_IsConstraintValid(other);
    if result.Success then
        Active_ACN_Encode_Body_aux(val, bs, result);""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_check_inside_failure_branch(self):
        # the item check runs only when an earlier check failed: a value may pass it without being checked
        source = COV012_ADA.replace("""    if ret.Success then
        ret.Success := (val.status = DataRecord_status_active);
    end if;
    ret.ErrorCode := (if ret.Success then 0 else ERR_ACTIVE);""", """    if not ret.Success then
        ret.Success := (val.status = DataRecord_status_active);
    end if;
    ret.ErrorCode := (if ret.Success then 0 else ERR_ACTIVE);""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_union_of_with_components(self):
        # Fable p1: a = red | b = 5: a = blue passes when b = 5
        source = COV012_ADA.replace("""        ret.Success := (val.status = DataRecord_status_active);
    end if;""", """        ret.Success := (val.status = DataRecord_status_active);
        if not ret.Success then
            ret.Success := (val.id = 5);
        end if;
    end if;""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_child_validator_called_under_a_condition(self):
        source = COV012_ADA.replace("""    ret := Active_IsConstraintValid(val.rec);
    if ret.Success then
        ret := Numeric_IsConstraintValid(val.num);
    end if;""", """    if val.exist.rec = 1 then
        ret := Active_IsConstraintValid(val.rec);
    end if;
    if ret.Success then
        ret := Numeric_IsConstraintValid(val.num);
    end if;""")
        self.assertEqual(check012(source, "when DataRecord_status_idle", 2), "")
        # the arm under the same presence condition is proven
        source2 = source.replace("""    case val.rec.status is
        when DataRecord_status_idle    => intVal_val_rec_status := 0;
        when DataRecord_status_active    => intVal_val_rec_status := 1;
        when DataRecord_status_error    => intVal_val_rec_status := 2;
    end case;""", """    if val.exist.rec = 1 then
        case val.rec.status is
            when DataRecord_status_idle    => intVal_val_rec_status := 0;
            when DataRecord_status_active    => intVal_val_rec_status := 1;
            when DataRecord_status_error    => intVal_val_rec_status := 2;
        end case;
    end if;""")
        self.assertEqual(check012(source2, "when DataRecord_status_idle", 2), "ASN1SCC-COV-012")

    def test_selector_is_a_local(self):
        # Fable F1: an ACN-inserted ENUMERATED field (a local) holds what its dependency writes
        source = COV012_ADA.replace("    case val.status is\n", "    case S_d is\n")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_selector_with_index(self):
        source = COV012_ADA.replace("    case val.status is\n", "    case val.items.Data(i1) is\n")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_validator_with_unparsed_statement(self):
        # a one-line if (not modelled) makes the result unknown
        source = COV012_ADA.replace("""    if ret.Success then
        ret.Success := (val.status = DataRecord_status_active);
    end if;
    ret.ErrorCode := (if ret.Success then 0 else ERR_ACTIVE);""", """    if ret.Success then ret.Success := (val.status = DataRecord_status_active); end if;
    ret.ErrorCode := (if ret.Success then 0 else ERR_ACTIVE);""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_early_return_of_success(self):
        source = COV012_ADA.replace("""    ret.Success := ((1 <= val.id) AND (val.id <= 1000));
    if ret.Success then
        ret.Success := (val.status = DataRecord_status_active);""", """    ret.Success := ((1 <= val.id) AND (val.id <= 1000));
    if val.id = 7 then
        return ret;
    end if;
    if ret.Success then
        ret.Success := (val.status = DataRecord_status_active);""")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_named_constant_is_not_an_enumeration_literal(self):
        # val.status = C with C a constant: it may be the arm's value
        source = COV012_ADA.replace("ret.Success := (val.status = DataRecord_status_active);",
                                    "ret.Success := (val.status = Some_Constant);")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_second_statement_in_the_arm(self):
        source = COV012_ADA.replace("""            when DataValue_stringValue_PRESENT =>
                result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_ENCODE_NUMERIC);		-- COVERAGE_IGNORE
""", """            when DataValue_stringValue_PRESENT =>
                result := adaasn1rtl.ASN1_RESULT'(Success => false, ErrorCode => ERR_ACN_ENCODE_NUMERIC);		-- COVERAGE_IGNORE
                null;
""")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>"), "")

    def test_other_arm_statement_is_not_proven(self):
        # e.g. a determinant update `when X_PRESENT => sel := Sel_x;` or a uPER CHOICE arm: not an arm of COV-012
        source = COV012_ADA.replace("when DataRecord_status_idle    => intVal_val_status := 0;",
                                    "when DataRecord_status_idle    => sel := Sel_idle;")
        self.assertEqual(check012(source, "when DataRecord_status_idle"), "")

    def test_indexed_element_is_not_proven(self):
        # an element of a SEQUENCE OF (the validator checks it in a loop of its own): not modelled, not marked
        source = COV012_ADA.replace("    case val.num.kind is\n", "    case val.l.Data(i1).kind is\n")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>", 2), "")

    def test_specialised_function_is_not_proven(self):
        # Fable F2: --acn-v2 specialised functions are outside COV-012 (the backend does not mark them)
        source = COV012_ADA.replace(
            "procedure Numeric_ACN_Encode_aux(val : Numeric; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)\n",
            "procedure Numeric_ACN_Encode_aux(val : Numeric; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; "
            "P_s : in out adaasn1rtl.encoding.acn.AcnInsertedFieldRef)\n")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>"), "")

    def test_decoder_is_not_proven(self):
        source = COV012_ADA.replace("Numeric_ACN_Encode_aux", "Numeric_ACN_Decode_aux")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>"), "")

    def test_in_out_parameter(self):
        source = COV012_ADA.replace("procedure Numeric_ACN_Encode_aux(val : Numeric;", "procedure Numeric_ACN_Encode_aux(val : in out Numeric;")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>"), "")

    def test_validator_in_another_package(self):
        # the validators may live in another body of the unit (package-qualified call)
        validators = COV012_ADA[:COV012_ADA.index("procedure Active_ACN_Encode_Body_aux")]
        rest = COV012_ADA[COV012_ADA.index("procedure Active_ACN_Encode_Body_aux"):]
        body = "package body Sub with SPARK_Mode is\n" + rest.replace(
            "result := Active_IsConstraintValid(val);", "result := Val.Active_IsConstraintValid(val);")
        other = validators.replace("package body Sub with SPARK_Mode is", "package body Val with SPARK_Mode is") + "end Val;\n"
        self.assertEqual(check012(body, "when DataRecord_status_idle", others=(other,)), "ASN1SCC-COV-012")
        # an ambiguous name in two other bodies is not evaluated
        self.assertEqual(check012(body.replace("Val.Active_IsConstraintValid", "Active_IsConstraintValid"),
                                  "when DataRecord_status_idle",
                                  others=(other, other.replace("package body Val", "package body Val2"))), "")


# Codex r1 (cycle g101-a): a SEQUENCE OF of the type whose shared body holds the arm
COV012_LIST = """\
function Actives_IsConstraintValid(val : Actives) return adaasn1rtl.ASN1_RESULT
is
    ret : adaasn1rtl.ASN1_RESULT := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    i1:Integer;
begin
    pragma Assert (((1 <= val.Length) AND (val.Length <= 2)));
    i1 := val.Data'First;
    declare
        pragma Assertion_Policy (Loop_Invariant => Ignore);
    begin
        while ret.Success and i1 <= val.Length loop
            pragma Loop_Invariant ((for all j1 in val.Data'First .. i1 - 1 =>
                                    Active_IsConstraintValid(val.Data(j1)).Success));
            ret := Active_IsConstraintValid(val.Data(i1));
            i1 := i1+1;
        end loop;
    end;
    return ret;
end Actives_IsConstraintValid;

procedure Actives_ACN_Encode_Body_aux(val : Actives; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
    i1:Integer;
begin
    result := adaasn1rtl.ASN1_RESULT'(Success => true, ErrorCode => 0);
    i1 := 1;
    adaasn1rtl.encoding.uper.UPER_Enc_ConstraintWholeNumber(bs, adaasn1rtl.Asn1Int(val.Length), 1, 1);
    while i1<= val.Length loop
        pragma Loop_Invariant (i1 >=1 and i1<=val.Length);
        Active_ACN_Encode_Body_aux(val.Data(i1), bs, result);
        i1 := i1 + 1;
    end loop;
end Actives_ACN_Encode_Body_aux;

procedure Actives_ACN_Encode_aux(val : Actives; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is

begin
    result := Actives_IsConstraintValid(val);
    if result.Success then
        Actives_ACN_Encode_Body_aux(val, bs, result);
    end if;
end Actives_ACN_Encode_aux;
"""

COV012_LIST_SPEC = COV012_SPEC.replace("end Sub;", """subtype Actives_index is Integer range 1..2;
type Actives_array is array (Actives_index) of Active;
procedure Actives_ACN_Encode_aux(val : Actives; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT);
end Sub;""")


def with_list(list_text=COV012_LIST):
    return COV012_ADA.replace("end Sub;\n", list_text + "end Sub;\n")


class Cov012AdaCodexR1(unittest.TestCase):
    ARM = "when DataRecord_status_idle"

    def check(self, source, specs=(COV012_LIST_SPEC,)):
        return check012(source, self.ARM, specs=specs)

    # 1: every call form of the body is a caller
    def test_qualified_call_in_failure_branch(self):
        source = COV012_ADA.replace("""        Active_ACN_Encode_Body_aux(val, bs, result);
    end if;
end Active_ACN_Encode_aux;""", """        Active_ACN_Encode_Body_aux(val, bs, result);
    else
        Sub.Active_ACN_Encode_Body_aux(val, bs, result);
    end if;
end Active_ACN_Encode_aux;""")
        self.assertEqual(self.check(source, (COV012_SPEC,)), "")

    def test_standard_qualified_upper_case_call(self):
        source = COV012_ADA.replace("end Sub;\n", """procedure Other(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT)
is
begin
    STANDARD.SUB.ACTIVE_ACN_ENCODE_BODY_AUX(val, bs, result);
end Other;
end Sub;
""")
        self.assertEqual(self.check(source, (COV012_SPEC,)), "")

    def test_renaming(self):
        source = COV012_ADA.replace("end Sub;\n", "procedure Alias_Body(val : Active; bs : in out adaasn1rtl.encoding.Bitstream; "
                                    "result : OUT adaasn1rtl.ASN1_RESULT) renames Active_ACN_Encode_Body_aux;\nend Sub;\n")
        self.assertEqual(self.check(source, (COV012_SPEC,)), "")

    # 2: the shared body called with an element of a SEQUENCE OF
    def test_element_caller_is_proven(self):
        self.assertEqual(self.check(with_list()), "ASN1SCC-COV-012")

    def test_element_caller_validator_loop_shorter(self):
        source = with_list(COV012_LIST.replace("while ret.Success and i1 <= val.Length loop", "while ret.Success and i1 <= 1 loop"))
        self.assertEqual(self.check(source), "")

    def test_element_caller_validator_skips_first_element(self):
        source = with_list(COV012_LIST.replace("    i1 := val.Data'First;\n", "    i1 := 2;\n"))
        self.assertEqual(self.check(source), "")

    def test_element_caller_index_moved_before_call(self):
        source = with_list(COV012_LIST.replace("""        Active_ACN_Encode_Body_aux(val.Data(i1), bs, result);
        i1 := i1 + 1;""", """        i1 := i1 + 1;
        Active_ACN_Encode_Body_aux(val.Data(i1), bs, result);"""))
        self.assertEqual(self.check(source), "")

    def test_element_caller_starts_at_zero(self):
        source = with_list(COV012_LIST.replace("    i1 := 1;\n    adaasn1rtl", "    i1 := 0;\n    adaasn1rtl"))
        self.assertEqual(self.check(source), "")

    def test_element_caller_arrays_not_one_based(self):
        spec = COV012_LIST_SPEC.replace("subtype Actives_index is Integer range 1..2;", "subtype Actives_index is Integer range 0..2;")
        self.assertEqual(self.check(with_list(), (spec,)), "")

    def test_element_caller_validator_checks_another_list(self):
        source = with_list(COV012_LIST.replace("ret := Active_IsConstraintValid(val.Data(i1));",
                                               "ret := Active_IsConstraintValid(val.Other.Data(i1));"))
        self.assertEqual(self.check(source), "")

    def test_element_caller_loop_without_success_stop(self):
        source = with_list(COV012_LIST.replace("while ret.Success and i1 <= val.Length loop", "while i1 <= val.Length loop"))
        self.assertEqual(self.check(source), "")

    # 3: unions of WITH COMPONENTS are proven when every branch rejects (the backend marks them)
    def test_union_where_every_branch_rejects(self):
        source = COV012_ADA.replace("""        ret.Success := (val.status = DataRecord_status_active);
    end if;""", """        ret.Success := (val.status = DataRecord_status_active);
        if not ret.Success then
            ret.Success := (val.status = DataRecord_status_active);
            if ret.Success then
                ret.Success := (val.id = 5);
            end if;
        end if;
    end if;""")
        self.assertEqual(check012(source, self.ARM), "ASN1SCC-COV-012")

    # 4: an encoder that is neither public nor a type assignment's body is a specialised function
    def test_specialised_function_without_refs(self):
        source = COV012_ADA.replace("Numeric_ACN_Encode_aux", "Frame_x_Containing_ACN_Encode_aux")
        self.assertEqual(check012(source, "when DataValue_stringValue_PRESENT =>"), "")


if __name__ == "__main__":
    unittest.main()

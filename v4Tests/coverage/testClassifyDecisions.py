#!/usr/bin/env python3
"""Unit tests for the labels and the decision exemption of classifyDecisions.py (stdlib only)."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parent))
from classifyDecisions import construct, cov013_ada, decision_proven, missing_outcome  # noqa: E402

CHAR_GUARD = """\
{
    ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &charIndex, 0, 94);
    *pErrCode = ret ? 0 : ERR_UPER_DECODE_TEXT;
    if (ret && (charIndex < 0 || charIndex > 94)) {
        *pErrCode = ERR_UPER_DECODE_TEXT;
        ret = FALSE;
    }
}"""


REF = "adaasn1rtl.encoding.acn.AcnInsertedFieldRef"
COV013 = """\
procedure P_hdr_ACN_Encode_aux(val : Hdr; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; H_msg : in out REF; H_srv : in out REF)
is

begin
    Flags_ACN_Encode_aux(val.flags, bs, result);
    pragma Assert (result.Success);
    adaasn1rtl.encoding.acn.Acn_InitDet_U8(bs, H_srv);
    adaasn1rtl.encoding.acn.Acn_InitDet_U8(bs, H_msg);
    PRODUCER_EXTRA
    Other.Id_ACN_Encode_aux(val.id, bs, result);
end P_hdr_ACN_Encode_aux;

procedure P_data_ACN_Encode_aux(val : Payload; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; D_service : in out REF; D_message : in out REF)
is

begin
    --align to next NextByte
    if ((bs.Current_Bit_Pos - bs.Align_Origin) mod 8) /= 0 then
        bs.Current_Bit_Pos := bs.Current_Bit_Pos + (8 - ((bs.Current_Bit_Pos - bs.Align_Origin) mod 8));
    end if;
    case val.kind is
        when Payload_tc_PRESENT =>
        	adaasn1rtl.encoding.uper.UPER_Enc_ConstraintPosWholeNumber(bs, val.tc, 0, 8);
    end case;
    declare
    patchDetVal : constant adaasn1rtl.Asn1UInt :=
        (case val.kind is
            when Payload_tc_PRESENT => adaasn1rtl.Asn1UInt(255),
            when others => 0); -- COVERAGE_IGNORE
    begin
    adaasn1rtl.encoding.acn.Acn_PatchDet_U8(adaasn1rtl.Asn1UInt(patchDetVal), bs, D_service, result);
    pragma Assume (result.Success);
    end;
    CALLEE_EXTRA
    adaasn1rtl.encoding.acn.Acn_PatchDet_U8(adaasn1rtl.Asn1UInt(255), bs, D_message, result);
    -- cannot fail: the first patch of D_message since its InitDet (an unset ref takes any value)
    pragma Assume (result.Success);
end P_data_ACN_Encode_aux;

procedure P_field_ACN_Encode_aux(val : Field; bs : in out adaasn1rtl.encoding.Bitstream; result : OUT adaasn1rtl.ASN1_RESULT; P_flag : in out REF)
is
    loc_msg : REF := (others => <>);
    loc_srv : REF := (others => <>);
begin
    case val.kind is
        when Field_with_PRESENT =>
        	-- Encode hdr
        	P_hdr_ACN_Encode_aux(val.with.hdr, bs, result, loc_msg, loc_srv);
        	pragma Assume (result.Success);
        	DATA_CALL
        	pragma Assume (result.Success);
        	bs.Current_Bit_Pos := bs.Current_Bit_Pos + (8 - ((bs.Current_Bit_Pos - bs.Align_Origin) mod 8)) mod 8;
        	adaasn1rtl.encoding.BitStream_AppendBitArray(bs, val.with.crc.Data, Integer(16));
        when Field_without_PRESENT =>
        	OTHER_ARM
        	-- no check: Payload2_ACN_Encode cannot fail (Post => result.Success)
        	pragma Assert (result.Success);
        	adaasn1rtl.encoding.BitStream_AppendBitArray(bs, val.without.crc.Data, Integer(16));
    end case;
    JOIN
        declare
        patchDetVal : constant adaasn1rtl.Asn1UInt :=
            (case val.kind is
                when Field_with_PRESENT => adaasn1rtl.Asn1UInt(1),
                when Field_without_PRESENT => adaasn1rtl.Asn1UInt(0),
                when others => 0); -- COVERAGE_IGNORE
        begin
        adaasn1rtl.encoding.acn.Acn_PatchDet_ConstSize(adaasn1rtl.Asn1UInt(patchDetVal), bs, P_flag, 1, result);
        pragma Assume (result.Success);
        end;
    end if;
end P_field_ACN_Encode_aux;
""".replace("REF", REF)
COV013_DEFAULTS = {
    "PRODUCER_EXTRA": "",
    "CALLEE_EXTRA": "",
    "DATA_CALL": "P_data_ACN_Encode_aux(val.with.data, bs, result, loc_srv, loc_msg);",
    "OTHER_ARM": "Other.Payload2_ACN_Encode_aux(val.without.data, bs, result);",
    "JOIN": "if result.Success then",
}


def cov013_lines(**changes):
    text = COV013
    for key, value in {**COV013_DEFAULTS, **changes}.items():
        text = text.replace(key, value)
    lines = text.splitlines()
    join = next(n for n, line in enumerate(lines, 1) if "if result.Success then" in line and n > 50)
    return lines, join


class Cov013Ada(unittest.TestCase):
    """ASN1SCC-COV-013: the result check after proved last writes, and near misses."""

    def proven(self, **changes):
        lines, join = cov013_lines(**changes)
        return cov013_ada(lines, join)

    def test_pusc_shape_is_proven(self):
        self.assertTrue(self.proven())

    def test_marked_line_is_proven(self):
        self.assertTrue(self.proven(JOIN='pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-013: x"); if result.Success then '
                                         'pragma Annotate (Xcov, Exempt_Off);'))

    def test_decision_dispatch(self):
        lines, join = cov013_lines(JOIN='pragma Annotate (Xcov, Exempt_On, "ASN1SCC-COV-013: x"); if result.Success then '
                                        'pragma Annotate (Xcov, Exempt_Off);')
        self.assertEqual(decision_proven("Ada", lines, join, "FALSE"), "ASN1SCC-COV-013")
        self.assertEqual(decision_proven("Ada", lines, join, "condition"), "ASN1SCC-COV-013")
        self.assertEqual(decision_proven("Ada", lines, join, "TRUE"), "")
        self.assertEqual(decision_proven("Ada", lines, join, "never evaluated"), "")
        self.assertEqual(decision_proven("c", lines, join, "FALSE"), "")

    def test_unmarked_join_is_not_evaluated(self):
        lines, join = cov013_lines()
        self.assertTrue(cov013_ada(lines, join))
        self.assertEqual(decision_proven("Ada", lines, join, "FALSE"), "")

    def test_second_patch_of_the_same_ref(self):
        self.assertFalse(self.proven(CALLEE_EXTRA="adaasn1rtl.encoding.acn.Acn_PatchDet_U8(1, bs, D_message, result);"))

    def test_ref_patched_by_an_earlier_body(self):
        self.assertFalse(self.proven(PRODUCER_EXTRA="adaasn1rtl.encoding.acn.Acn_PatchDet_U8(3, bs, H_msg, result);"))

    def test_ref_passed_on_by_the_producer(self):
        self.assertFalse(self.proven(PRODUCER_EXTRA="Q_ACN_Encode_aux(val.q, bs, result, H_msg);"))

    def test_aliased_actuals(self):
        self.assertFalse(self.proven(DATA_CALL="P_data_ACN_Encode_aux(val.with.data, bs, result, loc_msg, loc_msg);"))

    def test_actual_is_a_formal_of_the_caller(self):
        self.assertFalse(self.proven(DATA_CALL="P_data_ACN_Encode_aux(val.with.data, bs, result, loc_srv, P_flag);"))

    def test_loop_around_the_call(self):
        self.assertFalse(self.proven(DATA_CALL="for i1 in 1 .. 2 loop\n        \tP_data_ACN_Encode_aux(val.with.data, bs, "
                                               "result, loc_srv, loc_msg);\n        \tend loop;"))

    def test_arm_ending_in_an_unproved_call(self):
        self.assertFalse(self.proven(OTHER_ARM="Other.Payload2_ACN_Encode_aux(val.without.data, bs, result);\n"
                                               "        \tOther.Payload3_ACN_Encode_aux(val.without.x, bs, result);\n"
                                               "        \tpragma Assume (result.Success);"))

    def test_arm_with_assume_only(self):
        lines, join = cov013_lines()
        text = "\n".join(lines).replace("-- no check: Payload2_ACN_Encode cannot fail (Post => result.Success)\n"
                                         "        \tpragma Assert (result.Success);", "pragma Assume (result.Success);")
        self.assertFalse(cov013_ada(text.splitlines(), join - 1))

    def test_guarded_last_patch_after_an_unproved_call(self):
        lines, join = cov013_lines(CALLEE_EXTRA="Other.X_ACN_Encode_aux(val.x, bs, result);")
        patch = "    adaasn1rtl.encoding.acn.Acn_PatchDet_U8(adaasn1rtl.Asn1UInt(255), bs, D_message, result);"
        text = "\n".join(lines).replace(patch, "    if val.kind = Payload_tc_PRESENT then\n" + patch + "\n    end if;")
        self.assertFalse(cov013_ada(text.splitlines(), join + 2))

    def test_assignment_after_the_patch(self):
        lines, join = cov013_lines()
        text = "\n".join(lines).replace("    pragma Assume (result.Success);\nend P_data_ACN_Encode_aux;",
                                         "    result := Payload_IsConstraintValid(val);\nend P_data_ACN_Encode_aux;")
        self.assertFalse(cov013_ada(text.splitlines(), join))

    def test_local_without_default(self):
        lines, join = cov013_lines()
        text = "\n".join(lines).replace("loc_msg : " + REF + " := (others => <>);", "loc_msg : " + REF + ";")
        self.assertFalse(cov013_ada(text.splitlines(), join))

    def test_join_not_at_top_level(self):
        lines, join = cov013_lines(JOIN="if val.kind = Field_with_PRESENT then\n    if result.Success then")
        text = "\n".join(lines).replace("    end if;\nend P_field_ACN_Encode_aux;", "    end if;\n    end if;\nend P_field_ACN_Encode_aux;")
        self.assertFalse(cov013_ada(text.splitlines(), join + 1))

    def test_early_return_before_the_join(self):
        self.assertFalse(self.proven(OTHER_ARM="Other.Payload2_ACN_Encode_aux(val.without.data, bs, result);\n"
                                               "        \tif bs.Current_Bit_Pos = 0 then\n        \treturn;\n        \tend if;"))

    def test_unasserted_call_with_success_post(self):
        changes = {"OTHER_ARM": "Payload2_ACN_Encode_aux(val.without.data, bs, result);"}
        lines, join = cov013_lines(**changes)
        text = "\n".join(lines).replace("-- no check: Payload2_ACN_Encode cannot fail (Post => result.Success)\n"
                                         "        \tpragma Assert (result.Success);\n", "")
        lines = text.splitlines()
        join = next(n for n, line in enumerate(lines, 1) if "if result.Success then" in line and n > 50)
        spec = ["procedure Payload2_ACN_Encode_aux(val : Payload2; bs : in out adaasn1rtl.encoding.Bitstream; "
                "result : OUT adaasn1rtl.ASN1_RESULT)", "with", "    Pre => True,", "       Post =>",
                "         result.Success and bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old", ";"]
        self.assertFalse(cov013_ada(lines, join))
        self.assertTrue(cov013_ada(lines, join, {"p.ads": spec, "p.adb": lines}, "p.adb"))
        conditional = spec[:3] + ["       Post => (if Payload2_IsConstraintValid(val).Success then result.Success)", ";"]
        self.assertFalse(cov013_ada(lines, join, {"p.ads": conditional, "p.adb": lines}, "p.adb"))
        self.assertFalse(cov013_ada(lines, join, {"q.ads": spec, "p.adb": lines}, "p.adb"))

    def test_local_initdet_in_the_caller(self):
        lines, join = cov013_lines()
        text = "\n".join(lines).replace("\tP_hdr_ACN_Encode_aux(val.with.hdr, bs, result, loc_msg, loc_srv);",
                                         "\tP_hdr_ACN_Encode_aux(val.with.hdr, bs, result, loc_msg, loc_srv);\n"
                                         "        \tadaasn1rtl.encoding.acn.Acn_InitDet_U8(bs, loc_msg);")
        self.assertTrue(cov013_ada(text.splitlines(), join + 1))
        text = text.replace("Acn_InitDet_U8(bs, loc_msg);", "Acn_PatchDet_U8(2, bs, loc_msg, result);")
        self.assertFalse(cov013_ada(text.splitlines(), join + 1))

    def test_other_decision(self):
        lines, join = cov013_lines()
        self.assertFalse(cov013_ada(lines, join - 2))


class Constructs(unittest.TestCase):
    def test_labels(self):
        cases = {
            "if (ret) {": "ret check",
            "} else if (ret) {": "ret check",
            "if ret.Success then": "ret check",
            "if ret then": "ret check",
            "*pErrCode = ret ? 0 :  ERR_MYPDU_INT1;": "errcode select",
            "ret.ErrorCode := (if ret.Success then 0 else ERR_PACKETDATALENGTH);": "errcode select",
            "if (ret && *pErrCode == 0) {": "ret and no error code",
            "if result.success and  result.ErrorCode = 0 then": "ret and no error code",
            "if (bs.Current_Bit_Pos mod 8) /= 0 then": "alignment",
            "if not result.Success then": "ret check",
            "return ret  && ASN1SCC_MyPDU_IsConstraintValid(pVal, pErrCode);": "validity call",
            "if ret and then val1.Exist.packetErrorControl = 1 then": "presence / CHOICE selection",
            "if (ret && (charIndex < 0 || charIndex > 94)) {": "charIndex guard",
            "pVal[i1] = ret ? allowedCharSet[charIndex] : '\\0' ;": "ret select",
            "ret = ((1UL <= (*(pVal))) && ((*(pVal)) <= 255UL));": "range check",
            "for(i1=0; i1 < (int)pVal->nCount; i1++)": "size / length",
            "for(i1 = 0; ret && i1 < pVal1->nCount; i1++)": "loop with ret",
            "while ret.Success and i <= p.Length loop": "loop with ret",
        }
        for src, label in cases.items():
            self.assertEqual(construct(src), label, src)

    def test_missing_outcome(self):
        self.assertEqual(missing_outcome({"status": "!", "messages": ["outcome FALSE never exercised"]}), "FALSE")
        self.assertEqual(missing_outcome({"status": "!", "messages": ["outcome TRUE never exercised"]}), "TRUE")
        self.assertEqual(missing_outcome({"status": "-", "messages": []}), "never evaluated")


class DecisionExemption(unittest.TestCase):
    def setUp(self):
        self.lines = CHAR_GUARD.splitlines()

    def test_char_guard_true_outcome_is_proven(self):
        self.assertEqual(decision_proven("c", self.lines, 4, "TRUE"), "ASN1SCC-COV-002")

    def test_false_outcome_is_not_proven(self):
        self.assertEqual(decision_proven("c", self.lines, 4, "FALSE"), "")

    def test_bound_mismatch_is_not_proven(self):
        lines = CHAR_GUARD.replace("&charIndex, 0, 94", "&charIndex, 0, 95").splitlines()
        self.assertEqual(decision_proven("c", lines, 4, "TRUE"), "")

    def test_other_decision_is_not_proven(self):
        self.assertEqual(decision_proven("c", self.lines, 3, "TRUE"), "")

    def test_ada_is_never_proven_here(self):
        self.assertEqual(decision_proven("Ada", self.lines, 4, "TRUE"), "")


if __name__ == "__main__":
    unittest.main()

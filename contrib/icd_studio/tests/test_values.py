# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Recursive ASN.1 value model and lexical rendering tests."""
from __future__ import annotations

import sys
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from values import (  # noqa: E402
    VALUE_KINDS, ValueAssignment, ValueModelError, ValueNode, default_value,
    validate_value, value_from_xml, value_to_asn1,
)


def xml(text):
    return ET.fromstring(text)


class ValueTests(unittest.TestCase):
    def test_every_kind_has_default_and_json_roundtrip(self):
        for kind in VALUE_KINDS:
            with self.subTest(kind=kind):
                node = default_value(kind)
                self.assertEqual(node.kind, kind)
                restored = ValueNode.from_dict(node.to_dict())
                self.assertEqual(restored.to_dict(), node.to_dict())
                self.assertEqual(validate_value(node), [])

    def test_scalar_xml_mapping(self):
        cases = [
            ("<IntegerValue>123456789012345678901</IntegerValue>", "INTEGER", "123456789012345678901"),
            ("<RealValue>3.14</RealValue>", "REAL", "3.14"),
            ("<BooleanValue>true</BooleanValue>", "BOOLEAN", "TRUE"),
            ("<BooleanValue>false</BooleanValue>", "BOOLEAN", "FALSE"),
            ("<EnumValue>green</EnumValue>", "ENUMERATED", "green"),
            ("<StringValue>hello</StringValue>", "STRING", "hello"),
            ("<BitStringValue>0101</BitStringValue>", "BIT_STRING", "0101"),
            ("<OctetStringValue>A5FF</OctetStringValue>", "OCTET_STRING", "A5FF"),
            ("<NullValue />", "NULL", "NULL"),
        ]
        for text, kind, expected in cases:
            with self.subTest(text=text):
                node = value_from_xml(xml(text))
                self.assertEqual((node.kind, node.value), (kind, expected))

    def test_recursive_sequence_list_and_choice(self):
        sequence = value_from_xml(xml(
            "<SequenceValue>"
            "<NamedValue Name='x'><IntegerValue>4</IntegerValue></NamedValue>"
            "<NamedValue Name='y'><BooleanValue>false</BooleanValue></NamedValue>"
            "</SequenceValue>"
        ))
        self.assertEqual(sequence.kind, "SEQUENCE")
        self.assertEqual([child.name for child in sequence.children], ["x", "y"])
        text = value_to_asn1(sequence)
        self.assertIn("x 4", text)
        self.assertIn("y FALSE", text)
        self.assertEqual(ValueNode.from_dict(sequence.to_dict()).to_dict(), sequence.to_dict())

        sequence_of = value_from_xml(xml(
            "<SequenceOfValue><IntegerValue>1</IntegerValue>"
            "<IntegerValue>2</IntegerValue><IntegerValue>3</IntegerValue></SequenceOfValue>"
        ))
        self.assertEqual(sequence_of.kind, "SEQUENCE_OF")
        self.assertEqual(len(sequence_of.children), 3)
        self.assertIn("1", value_to_asn1(sequence_of))

        choice = value_from_xml(xml(
            "<ChoiceValue><NamedValue Name='a'><IntegerValue>7</IntegerValue>"
            "</NamedValue></ChoiceValue>"
        ))
        self.assertEqual(choice.kind, "CHOICE")
        self.assertEqual(value_to_asn1(choice), "a : 7")
        choice.children.append(ValueNode(kind="NULL", name="b"))
        self.assertTrue(any("exactly one" in error for error in validate_value(choice)))

    def test_reference_identity_is_not_inlined(self):
        node = value_from_xml(xml(
            "<ReferenceValue Module='Common' Name='answer'><IntegerValue>42</IntegerValue></ReferenceValue>"
        ), module_name="Packet")
        self.assertEqual(node.kind, "REFERENCE")
        self.assertEqual((node.reference_module, node.value), ("Common", "answer"))
        self.assertEqual(node.children, [])
        # ASN.1 IMPORTS introduces the unqualified value name. Module.value is
        # backend qualification, not ASN.1 value-assignment syntax.
        self.assertEqual(value_to_asn1(node), "answer")

    def test_oid_arcs_and_raw_fallback(self):
        oid = value_from_xml(xml(
            "<ObjectIdentifierValue>"
            "<ObjIdComponent label='iso' IntValue='1' />"
            "<ObjIdComponent label='member-body' IntValue='2' />"
            "<ObjIdComponent IntValue='999' />"
            "</ObjectIdentifierValue>"
        ))
        self.assertEqual(oid.value, "iso(1) member-body(2) 999")
        self.assertEqual(value_to_asn1(oid), "{ iso(1) member-body(2) 999 }")
        raw = value_from_xml(xml("<FutureValue>abc</FutureValue>"), raw_text="future-syntax")
        self.assertEqual((raw.kind, raw.value), ("RAW", "future-syntax"))
        self.assertEqual(value_to_asn1(raw), "future-syntax")

    def test_string_and_string_literal_rendering(self):
        self.assertEqual(value_to_asn1(ValueNode(kind="STRING", value='a "quote"')), '"a ""quote"""')
        self.assertEqual(value_to_asn1(ValueNode(kind="BIT_STRING", value="01 01")), "'0101'B")
        self.assertEqual(value_to_asn1(ValueNode(kind="OCTET_STRING", value="a5f")), "'0A5F'H")
        with self.assertRaises(ValueModelError):
            value_to_asn1(ValueNode(kind="BIT_STRING", value="0102"))

    def test_assignment_raw_and_structured_export(self):
        assignment = ValueAssignment(
            name="answer", type_name="INTEGER",
            value=ValueNode(kind="INTEGER", value="42"),
        )
        self.assertEqual(assignment.to_asn1(), "answer INTEGER ::= 42")
        restored = ValueAssignment.from_dict(assignment.to_dict())
        self.assertEqual(restored.to_dict(), assignment.to_dict())
        assignment.raw_assignment = "answer INTEGER ::= otherConstant\n"
        self.assertEqual(assignment.to_asn1(), "answer INTEGER ::= otherConstant")


if __name__ == "__main__":
    unittest.main()

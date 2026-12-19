# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Compiler-backed Python message encode/decode tests."""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / "tests"
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from codec_service import CodecError, MessageCodec, _hex_bytes  # noqa: E402
from model import Project, TypeDefinition, create_field  # noqa: E402
from module_fixtures import compiler_available  # noqa: E402
from values import ValueNode  # noqa: E402


def probe_project():
    inner = TypeDefinition(name="Inner", root=create_field("SEQUENCE", "Inner", children=[
        create_field("INTEGER", "a", properties={"min": "0", "max": "7"}),
    ]))
    root = create_field("SEQUENCE", "P", children=[
        create_field("INTEGER", "x", properties={"min": "0", "max": "10"}),
        create_field("BOOLEAN", "flag"),
        create_field("IA5String", "name", properties={"min_length": 0, "max_length": 5}),
        create_field("ENUMERATED", "colour", properties={"enum_values": [
            {"name": "red", "value": 0}, {"name": "green", "value": 1}]}),
        create_field("OCTET_STRING", "id", properties={"min_count": 2, "max_count": 2}),
        create_field("BIT_STRING", "bits", properties={"min_count": 0, "max_count": 8}),
        create_field("SEQUENCE_OF", "items", properties={"min_count": 0, "max_count": 3},
                     children=[create_field("INTEGER", "element", properties={"min": "0", "max": "5"})]),
        create_field("REFERENCE", "nested", reference_name="Inner"),
    ])
    return Project("Probe", [inner, TypeDefinition(name="P", root=root)])


def probe_value():
    return ValueNode(kind="SEQUENCE", children=[
        ValueNode(kind="INTEGER", name="x", value="3"),
        ValueNode(kind="BOOLEAN", name="flag", value="TRUE"),
        ValueNode(kind="STRING", name="name", value="hi"),
        ValueNode(kind="ENUMERATED", name="colour", value="green"),
        ValueNode(kind="OCTET_STRING", name="id", value="ABCD"),
        ValueNode(kind="BIT_STRING", name="bits", value="10101010"),
        ValueNode(kind="SEQUENCE_OF", name="items", children=[
            ValueNode(kind="INTEGER", value="1"), ValueNode(kind="INTEGER", value="2")]),
        ValueNode(kind="SEQUENCE", name="nested", children=[ValueNode(kind="INTEGER", name="a", value="4")]),
    ])


@unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
class MessageCodecTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.project = probe_project()
        cls.module = cls.project.current_module
        cls.root = cls.project.find_type("P")
        cls.codec = MessageCodec(timeout=180)

    def test_roundtrip_all_encodings(self):
        value = probe_value()
        for encoding in ("uper", "acn", "xer"):
            with self.subTest(encoding=encoding):
                encoded = self.codec.encode(self.project, self.module, self.root, value, encoding)
                self.assertTrue(encoded.ok, encoded.error)
                self.assertTrue(encoded.hex)
                decoded = self.codec.decode(self.project, self.module, self.root, encoded.hex, encoding)
                self.assertTrue(decoded.ok, decoded.error)
                fields = {child.name: child for child in decoded.value.children}
                self.assertEqual(fields["x"].kind, "INTEGER")
                self.assertEqual(fields["x"].value, "3")
                self.assertEqual(fields["flag"].value, "TRUE")
                self.assertEqual(fields["name"].kind, "STRING")
                self.assertEqual(fields["name"].value, "hi")
                self.assertEqual(fields["colour"].value, "green")
                self.assertEqual(fields["id"].kind, "OCTET_STRING")
                self.assertEqual(fields["id"].value, "ABCD")
                self.assertEqual(fields["bits"].kind, "BIT_STRING")
                self.assertEqual(fields["bits"].value, "10101010")
                self.assertEqual([item.value for item in fields["items"].children], ["1", "2"])
                nested = {child.name: child for child in fields["nested"].children}
                self.assertEqual(nested["a"].value, "4")

    def test_empty_input_is_rejected_before_decoding(self):
        with self.assertRaises(CodecError):
            self.codec.decode(self.project, self.module, self.root, "", "uper")

    def test_truncated_input_reports_generated_error(self):
        result = self.codec.decode(self.project, self.module, self.root, "00", "uper")
        self.assertFalse(result.ok)
        self.assertTrue(result.error)

    def test_hex_parsing(self):
        self.assertEqual(_hex_bytes("0x0A ff", "uper"), b"\x0a\xff")
        self.assertEqual(_hex_bytes("<P><x>1</x></P>", "xer"), b"<P><x>1</x></P>")
        with self.assertRaises(CodecError):
            _hex_bytes("zz", "uper")


if __name__ == "__main__":
    unittest.main()

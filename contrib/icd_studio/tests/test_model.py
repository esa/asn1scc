# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Unittest coverage for the dependency-free ASN.1/ACN editor core."""

from __future__ import annotations

import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

CORE_DIR = Path(__file__).resolve().parents[1]
if str(CORE_DIR) not in sys.path:
    sys.path.insert(0, str(CORE_DIR))

from exporter import ExportError, estimate_layout, export_acn, export_asn1, export_pair, flatten_layout  # noqa: E402
from model import ModelError, Project, TypeDefinition, create_field, demo_project  # noqa: E402
from validation import ERROR, Severity, ceil_log2, validate_project  # noqa: E402


def errors(project: Project) -> list[str]:
    return [issue.message for issue in validate_project(project) if issue.severity == ERROR]


def project_with(root, name="Packet") -> Project:
    return Project("TestModule", [TypeDefinition(name=name, root=root, pdu=True)])


class ModelTests(unittest.TestCase):
    def test_json_roundtrip_and_deep_clone(self) -> None:
        project = demo_project()
        text = project.to_json()
        loaded = Project.from_json(text)
        self.assertEqual(project.to_dict(), loaded.to_dict())
        self.assertEqual(json.loads(text)["version"], 1)
        clone = loaded.clone()
        self.assertEqual(clone.to_dict(), loaded.to_dict())
        clone.types[0].root.set("size", "7")
        self.assertNotEqual(clone.types[0].root.get_size(), loaded.types[0].root.get_size())
        fresh = loaded.clone(new_ids=True)
        old_ids = {node.id for node in loaded.walk_fields()}
        self.assertTrue(all(node.id not in old_ids for node in fresh.walk_fields()))

    def test_invalid_json_version_and_duplicate_ids(self) -> None:
        project = demo_project()
        data = project.to_dict()
        data["version"] = 999
        with self.assertRaises(ModelError):
            Project.from_dict(data)
        data = project.to_dict()
        data["types"][1]["root"]["children"][0]["id"] = data["types"][1]["root"]["id"]
        with self.assertRaises(ModelError):
            Project.from_dict(data)

    def test_create_field_defaults_are_independent(self) -> None:
        first = create_field("ENUMERATED", "first")
        second = create_field("ENUMERATED", "second")
        first.get_enum_values().append({"name": "bad", "value": 1})  # typed getter returns a copy
        self.assertEqual(first.get_enum_values(), [])
        first.set_enum_values([{"name": "one", "value": 1}])
        self.assertEqual(second.get_enum_values(), [])
        self.assertTrue(create_field("ACN_INTEGER", "wire").acn_only)
        self.assertEqual(create_field("ACN_STRING", "text").declared_type, "IA5String")


class ExportTests(unittest.TestCase):
    def test_demo_validation_and_export_pair(self) -> None:
        project = demo_project()
        self.assertEqual(errors(project), [])
        asn1 = export_asn1(project)
        acn = export_acn(project)
        self.assertIn("Telemetry DEFINITIONS AUTOMATIC TAGS ::= BEGIN", asn1)
        self.assertIn("Telemetry DEFINITIONS ::= BEGIN", acn)
        self.assertIn("payloadLength INTEGER", acn)
        self.assertNotIn("payloadLength", asn1)
        self.assertNotIn("extended BOOLEAN", asn1)
        self.assertIn("extended BOOLEAN", acn)
        self.assertIn("PayloadChoice <INTEGER:mode>", acn)
        self.assertIn("payload <mode> [present-when extended]", acn)
        with tempfile.TemporaryDirectory() as directory:
            asn1_path, acn_path = export_pair(project, directory)
            self.assertEqual(asn1_path.name, "Telemetry.asn1")
            self.assertEqual(acn_path.name, "Telemetry.acn")
            self.assertEqual(asn1_path.read_text(encoding="utf-8"), asn1)
            self.assertEqual(acn_path.read_text(encoding="utf-8"), acn)

    def test_nested_sequence_repeated_reference_choice_and_acn_only(self) -> None:
        root = create_field("SEQUENCE", "Packet")
        nested = create_field("SEQUENCE", "header")
        nested.children = [create_field("INTEGER", "version", properties={"min": "0", "max": "3", "encoding": "pos-int", "size": "2"})]
        repeated = create_field("SEQUENCE_OF", "samples", properties={"min_count": 2, "max_count": 2})
        repeated.children = [create_field("BOOLEAN", "")]
        choice = create_field("CHOICE", "body")
        choice.children = [create_field("NULL", "empty"), create_field("IA5String", "text", properties={"min_length": 1, "max_length": 4})]
        root.children = [nested, repeated, choice, create_field("ACN_NULL", "sync", properties={"pattern": "'A5'H"})]
        project = project_with(root)
        asn1 = export_asn1(project)
        acn = export_acn(project)
        self.assertIn("header SEQUENCE {", asn1)
        self.assertIn("samples SEQUENCE (SIZE(2)) OF BOOLEAN", asn1)
        self.assertIn("body CHOICE {", asn1)
        self.assertIn("samples [] {\n        []\n    }", acn)
        self.assertIn("sync NULL [pattern 'A5'H]", acn)
        self.assertNotIn("sync", asn1)

    def test_nested_sequence_closing_braces_align_with_field_names(self) -> None:
        inner = create_field("SEQUENCE", "inner", children=[
            create_field("INTEGER", "value"),
        ])
        header = create_field("SEQUENCE", "header", children=[inner])
        root = create_field("SEQUENCE", "Packet", children=[header])
        asn1 = export_asn1(project_with(root))
        self.assertIn(
            "Packet ::= SEQUENCE {\n"
            "    header SEQUENCE {\n"
            "        inner SEQUENCE {\n"
            "            value INTEGER (0..255)\n"
            "        }\n"
            "    }\n"
            "}", asn1,
        )

    def test_named_reference_arguments_and_forward_reference(self) -> None:
        choice = create_field("CHOICE", "ChoiceType")
        choice.children = [create_field("INTEGER", "a", properties={"min": "0", "max": "1"}), create_field("NULL", "b")]
        choice.set("determinant", "selector")
        choice_type = TypeDefinition(name="ChoiceType", root=choice, parameters=[{"type_name": "INTEGER", "name": "selector"}])
        packet = create_field("SEQUENCE", "Packet")
        packet.children = [
            create_field("ACN_INTEGER", "selector", properties={"min": "0", "max": "1", "encoding": "pos-int", "size": "1"}),
            create_field("REFERENCE", "body", reference_name="ChoiceType", arguments=["selector"]),
        ]
        project = Project("Forward", [TypeDefinition(name="Packet", root=packet, pdu=True), choice_type])
        acn = export_acn(project)
        self.assertLess(acn.index("Packet []"), acn.index("ChoiceType <INTEGER:selector>"))
        self.assertIn("body <selector> []", acn)
        self.assertIn("ChoiceType <INTEGER:selector> [determinant selector]", acn)

    def test_enum_acn_value_overrides_named_and_inline(self) -> None:
        enum = create_field("ENUMERATED", "Mode", properties={
            "encoding": "pos-int", "size": "8", "encode_values": True,
            "enum_acn_values": {"idle": 7, "active": 8},
        })
        enum.set_enum_values([{"name": "idle", "value": 0}, {"name": "active", "value": 1}, {"name": "debug", "value": 2}])
        mode_type = TypeDefinition(name="Mode", root=enum)
        packet = create_field("SEQUENCE", "Packet", children=[create_field("REFERENCE", "mode", reference_name="Mode")])
        project = Project("EnumOverrides", [mode_type, TypeDefinition(name="Packet", root=packet)])
        self.assertEqual(errors(project), [])
        acn = export_acn(project)
        self.assertIn("Mode [encoding pos-int, size 8, encode-values] {\n    idle[7],\n    active[8]\n}", acn)
        layout = estimate_layout(mode_type, project)
        self.assertEqual(layout.min_bits, 8)
        inline = enum.clone(new_ids=True)
        inline.name = "mode"
        packet.children = [inline]
        acn = export_acn(project)
        self.assertIn("mode [encoding pos-int, size 8, encode-values] {\n        idle[7],\n        active[8]\n    }", acn)

    def test_sequence_of_element_arguments_and_acn_v2_warning(self) -> None:
        item_root = create_field("SEQUENCE", "Item", children=[
            create_field("OCTET_STRING", "data", properties={
                "min_count": 1, "max_count": 4, "length_mode": "external", "external_field": "len", "size": "len",
            })
        ])
        item = TypeDefinition(name="Item", root=item_root, parameters=[{"type_name": "INTEGER", "name": "len"}])
        repeated = create_field("SEQUENCE_OF", "items", properties={
            "min_count": 0, "max_count": 4, "length_mode": "external", "external_field": "count", "size": "count",
        }, element_arguments=["len"])
        repeated.children = [create_field("REFERENCE", "", reference_name="Item")]
        root = create_field("SEQUENCE", "Msg", children=[
            create_field("ACN_INTEGER", "len", properties={"min": "1", "max": "4", "encoding": "pos-int", "size": "8"}),
            create_field("ACN_INTEGER", "count", properties={"min": "0", "max": "4", "encoding": "pos-int", "size": "8"}),
            repeated,
        ])
        project = Project("ElementArgs", [item, TypeDefinition(name="Msg", root=root)])
        self.assertEqual(errors(project), [])
        self.assertIn("items [size count] {\n        <len> []\n    }", export_acn(project))
        warnings = [i.message for i in validate_project(project) if i.severity == Severity.WARNING]
        self.assertEqual(len(warnings), 1)
        self.assertIn("--acn-v2", warnings[0])
        repeated.element_arguments = []
        self.assertTrue(any("expects 1 ACN arguments" in message for message in errors(project)))

    def test_comment_line_break_rejected(self) -> None:
        root = create_field("SEQUENCE", "Packet")
        root.children = [create_field("INTEGER", "value", comment="safe\nEND\nInjected DEFINITIONS ::= BEGIN")]
        with self.assertRaises(ExportError):
            export_asn1(project_with(root))


class ValidationTests(unittest.TestCase):
    def test_duplicate_sequence_and_choice_names_are_reported_once_and_preserved(self) -> None:
        first = create_field("INTEGER", "value")
        second = create_field("BOOLEAN", "value")
        root = create_field("SEQUENCE", "Packet", children=[first, second])
        project = project_with(root)
        issues = [issue for issue in validate_project(project)
                  if issue.severity == ERROR and "Duplicate" in issue.message]
        self.assertEqual(len(issues), 1, [issue.message for issue in issues])
        self.assertIn("ASN.1 + ACN", issues[0].message)
        self.assertIn("SEQUENCE 'Packet'", issues[0].message)
        self.assertEqual(root.children, [first, second])
        choice = create_field("CHOICE", "body", children=[
            create_field("NULL", "same"), create_field("NULL", "same"),
        ])
        root.children = [choice]
        messages = [issue.message for issue in validate_project(project)
                    if issue.severity == ERROR and "Duplicate" in issue.message]
        self.assertEqual(len(messages), 1, messages)
        self.assertIn("CHOICE 'body'", messages[0])

    def test_signed_pos_int_and_unsigned_twos_complement(self) -> None:
        signed = create_field("INTEGER", "value", properties={"min": "-10", "max": "10", "encoding": "pos-int", "size": "8"})
        root = create_field("SEQUENCE", "Packet", children=[signed])
        messages = errors(project_with(root))
        self.assertTrue(any("Signed INTEGER" in message for message in messages), messages)
        unsigned = create_field("INTEGER", "value", properties={"min": "0", "max": "10", "encoding": "twos-complement", "size": "8"})
        root.children = [unsigned]
        self.assertTrue(any("Unsigned INTEGER" in message for message in errors(project_with(root))))

    def test_empty_pattern_and_enum_override_require_valid_semantics(self) -> None:
        null = create_field("NULL", "sync", properties={"pattern": "'   'H"})
        root = create_field("SEQUENCE", "Packet", children=[null])
        self.assertTrue(any("Invalid NULL pattern" in message for message in errors(project_with(root))))
        enum = create_field("ENUMERATED", "mode", properties={"enum_acn_values": {"idle": 7}})
        enum.set_enum_values([{"name": "idle", "value": 0}])
        root.children = [enum]
        self.assertTrue(any("require encode-values" in message for message in errors(project_with(root))))

    def test_bit_string_deduced_is_invalid(self) -> None:
        bits = create_field("BIT_STRING", "bits", properties={"min_count": 0, "max_count": 32, "length_mode": "deduced", "size": "deduced"})
        root = create_field("SEQUENCE", "Packet", children=[bits])
        self.assertTrue(any("BIT STRING cannot use deduced" in message for message in errors(project_with(root))))

    def test_width_range_and_multiples(self) -> None:
        integer = create_field("INTEGER", "value", properties={"min": "0", "max": "256", "encoding": "pos-int", "size": "8"})
        root = create_field("SEQUENCE", "Packet", children=[integer])
        self.assertTrue(any("does not fit" in message for message in errors(project_with(root))))
        integer.set("max", "255")
        integer.set_size("65")
        self.assertTrue(any("above 64" in message for message in errors(project_with(root))))
        integer.set("encoding", "ASCII")
        integer.set_size("12")
        integer.set("max", "255")
        self.assertTrue(any("multiple of 8" in message for message in errors(project_with(root))))
        integer.set("encoding", "BCD")
        integer.set_size("6")
        self.assertTrue(any("multiple of 4" in message for message in errors(project_with(root))))

    def test_external_determinant_scope_and_type(self) -> None:
        length = create_field("ACN_INTEGER", "length", properties={"min": "0", "max": "4", "encoding": "pos-int", "size": "3"})
        items = create_field("SEQUENCE_OF", "items", properties={"min_count": 0, "max_count": 4, "length_mode": "external", "external_field": "missing", "size": "missing"})
        items.children = [create_field("BOOLEAN", "")]
        root = create_field("SEQUENCE", "Packet", children=[length, items])
        self.assertTrue(any("Unknown external determinant" in message for message in errors(project_with(root))))
        items.set("external_field", "length")
        items.set_size("length")
        self.assertEqual(errors(project_with(root)), [])
        items.set("external_field", "")
        items.set_size("")
        self.assertTrue(any("requires a determinant" in message for message in errors(project_with(root))))

    def test_reference_cycle_and_parameter_count(self) -> None:
        first = create_field("REFERENCE", "First", reference_name="Second")
        second = create_field("REFERENCE", "Second", reference_name="First")
        project = Project("Cycle", [TypeDefinition(name="First", root=first), TypeDefinition(name="Second", root=second)])
        self.assertTrue(any("Reference cycle" in message for message in errors(project)))

    def test_fixed_sizeable_size_must_match_asn1(self) -> None:
        text = create_field("IA5String", "text", properties={"min_length": 2, "max_length": 2, "encoding": "ASCII", "length_mode": "fixed", "size": "3"})
        root = create_field("SEQUENCE", "Packet", children=[text])
        self.assertTrue(any("must equal fixed ASN.1 SIZE" in message for message in errors(project_with(root))))

    def test_optional_and_present_when_context(self) -> None:
        value = create_field("INTEGER", "value", optional=True, properties={"present_when": "value"})
        root = create_field("SEQUENCE", "Packet", children=[value])
        self.assertTrue(any("cannot be an encoding determinant" in message for message in errors(project_with(root))))
        root.children = [create_field("BOOLEAN", "flag", optional=True)]
        self.assertTrue(any("OPTIONAL is allowed only" in message for message in errors(project_with(create_field("SEQUENCE_OF", "List", children=[root.children[0]])))))


class LayoutTests(unittest.TestCase):
    def test_fixed_packet_total_and_flatten(self) -> None:
        root = create_field("SEQUENCE", "FixedPacket")
        root.children = [
            create_field("NULL", "sync", properties={"pattern": "'A5'H"}),
            create_field("INTEGER", "version", properties={"min": "0", "max": "3", "encoding": "pos-int", "size": "2"}),
            create_field("BOOLEAN", "flag", properties={"true_value": "'101'B", "false_value": "'010'B"}),
            create_field("REAL", "voltage", properties={"encoding": "IEEE754-1985-32"}),
        ]
        type_def = TypeDefinition(name="FixedPacket", root=root, pdu=True)
        project = Project("Fixed", [type_def])
        self.assertEqual(errors(project), [])
        layout = estimate_layout(type_def, project)
        self.assertEqual(layout.min_bits, 8 + 2 + 3 + 32)
        self.assertEqual(layout.max_bits, 45)
        self.assertTrue(layout.exact)
        rows = flatten_layout(layout)
        self.assertEqual(len(rows), 5)
        self.assertEqual(rows[0].depth, 0)
        self.assertEqual(rows[1].min_offset, 0)
        self.assertEqual(rows[1].max_offset, 0)
        self.assertEqual(rows[2].min_offset, 8)
        self.assertEqual(rows[-1].min_offset, 13)

    def test_sequence_optional_and_alignment(self) -> None:
        root = create_field("SEQUENCE", "Packet")
        root.children = [
            create_field("INTEGER", "small", properties={"min": "0", "max": "3", "encoding": "pos-int", "size": "2"}),
            create_field("INTEGER", "aligned", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16", "align": "byte"}),
            create_field("BOOLEAN", "maybe", optional=True),
        ]
        type_def = TypeDefinition(name="Packet", root=root)
        layout = estimate_layout(type_def, Project("Layout", [type_def]))
        self.assertEqual(layout.min_bits, 24)  # mandatory 2 + 6 pad + 16; optional contributes zero
        self.assertEqual(layout.max_bits, 25)  # fixed mask + aligned integer + optional BOOLEAN
        aligned = layout.root.children[1]
        self.assertEqual(aligned.min_offset, 8)
        self.assertEqual(aligned.max_offset, 8)

    def test_enum_default_and_encode_values(self) -> None:
        enum = create_field("ENUMERATED", "mode")
        enum.set_enum_values([{"name": "a", "value": 10}, {"name": "b", "value": 20}, {"name": "c", "value": 30}])
        root = create_field("SEQUENCE", "Packet", children=[enum])
        type_def = TypeDefinition(name="Packet", root=root)
        project = Project("Enums", [type_def])
        layout = estimate_layout(type_def, project)
        self.assertEqual(layout.root.children[0].min_bits, 2)
        enum.set("encode_values", True)
        layout = estimate_layout(type_def, project)
        self.assertEqual(layout.root.children[0].min_bits, 5)  # bit_length(30-10)
        enum.set("encode_values", False)
        enum.set("encoding", "pos-int")
        enum.set_size(8)
        self.assertEqual(errors(project), [])  # index encoding, not values 10/20/30
        enum.set("encode_values", True)
        enum.set_size(4)
        self.assertTrue(any("does not fit" in message for message in errors(project)))

    def test_string_termination_and_variable_length(self) -> None:
        text = create_field("IA5String", "text", properties={"min_length": 1, "max_length": 3, "encoding": "ASCII", "length_mode": "null_terminated", "size": "null-terminated", "termination_pattern": "'0D0A'H"})
        root = create_field("SEQUENCE", "Packet", children=[text])
        type_def = TypeDefinition(name="Packet", root=root)
        project = Project("Strings", [type_def])
        self.assertEqual(errors(project), [])
        node = estimate_layout(type_def, project).root.children[0]
        self.assertEqual((node.min_bits, node.max_bits), (1 * 8 + 16, 3 * 8 + 16))
        self.assertTrue(node.variable)
        text.set("termination_pattern", "'1'B")
        self.assertTrue(any("whole bytes" in message for message in errors(project)))
        self.assertEqual(ceil_log2(0), 0)
        self.assertEqual(ceil_log2(1), 1)
        self.assertEqual(ceil_log2(2), 2)
        self.assertEqual(ceil_log2(3), 2)

    def test_choice_index_offsets_use_model_fields(self) -> None:
        choice = create_field("CHOICE", "body")
        choice.children = [
            create_field("NULL", "none"),
            create_field("INTEGER", "number", properties={"min": "0", "max": "255", "encoding": "pos-int", "size": "8"}),
            create_field("BOOLEAN", "flag"),
        ]
        root = create_field("SEQUENCE", "Packet", children=[choice])
        definition = TypeDefinition(name="Packet", root=root)
        layout = estimate_layout(definition, Project("Choice", [definition]))
        self.assertEqual(layout.root.children[0].min_bits, 2)
        self.assertEqual(layout.root.children[0].max_bits, 10)
        self.assertEqual(layout.root.children[0].children[1].min_offset, 2)

    def test_reference_cycle_is_marked_variable(self) -> None:
        first = create_field("REFERENCE", "First", reference_name="Second")
        second_root = create_field("SEQUENCE", "Second")
        second_root.children = [create_field("REFERENCE", "first", reference_name="First")]
        first_type = TypeDefinition(name="First", root=first)
        second_type = TypeDefinition(name="Second", root=second_root)
        project = Project("CycleLayout", [first_type, second_type])
        layout = estimate_layout(first_type, project)
        self.assertTrue(layout.variable)
        self.assertIsNone(layout.max_bits)


class CompatibilityTests(unittest.TestCase):
    def test_issue_severity_is_string_comparable(self) -> None:
        self.assertEqual(str(Severity.ERROR), "ERROR")
        self.assertEqual(Severity.ERROR, "ERROR")

    def test_layout_adapter_call_order(self) -> None:
        project = demo_project()
        definition = project.types[0]
        canonical = estimate_layout(definition, project)
        adapted = estimate_layout(project, definition)
        self.assertEqual(canonical.to_dict()["root"], adapted.to_dict()["root"])
        combined = estimate_layout(project)
        self.assertIn("rows", combined)
        self.assertIn("totals", combined)

    def test_export_pair_refuses_errors(self) -> None:
        root = create_field("SEQUENCE", "Packet")
        root.children = [create_field("INTEGER", "bad", properties={"min": "-1", "max": "2", "encoding": "pos-int", "size": "8"})]
        with tempfile.TemporaryDirectory() as directory:
            with self.assertRaises(ExportError):
                export_pair(project_with(root), directory)
            self.assertEqual(list(Path(directory).iterdir()), [])


if __name__ == "__main__":
    unittest.main()

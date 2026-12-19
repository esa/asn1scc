# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Shared ICD Generator XML/JSON import and compiler round-trip tests."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TESTS = Path(__file__).resolve().parent
REPO = ROOT.parent.parent
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from exporter import export_all, export_module_acn, export_module_asn1  # noqa: E402
from model import Project  # noqa: E402
from module_fixtures import compiler_available  # noqa: E402
from source_import import SourceImportError, import_sources  # noqa: E402
from ui.compiler import run_validation  # noqa: E402
from validation import ERROR, validate_project  # noqa: E402

EXAMPLES = ROOT / "examples"


def validation_errors(project):
    return [issue for issue in validate_project(project) if issue.severity == ERROR]


@unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
class SharedPipelineImportTests(unittest.TestCase):
    def assert_roundtrip(self, result, *, edited=False):
        project = result.project
        self.assertEqual(validation_errors(project), [])
        restored = Project.from_json(project.to_json())
        self.assertEqual(restored.to_dict(), project.to_dict())
        if edited:
            for module in restored.modules:
                module.mark_structured_edit()
        with tempfile.TemporaryDirectory() as directory:
            paths = export_all(restored, directory)
            self.assertTrue(all(path.is_file() for pair in paths for path in pair))
        compiler = run_validation(restored, timeout=120)
        self.assertTrue(compiler["ok"], compiler)

    def test_pipeline_reuses_generator_document_and_grammar(self):
        result = import_sources([EXAMPLES / "Telemetry.asn1", EXAMPLES / "Telemetry.acn"])
        self.assertIsNotNone(result.icd_document)
        self.assertIsNotNone(result.grammar_model)
        self.assertTrue(hasattr(result.icd_document, "tables"))
        self.assertTrue(hasattr(result.grammar_model, "constants"))

    def test_telemetry_xml_structure_and_unchanged_raw_export(self):
        result = import_sources([EXAMPLES / "Telemetry.asn1", EXAMPLES / "Telemetry.acn"])
        project = result.project
        packet = project.find_type("TelemetryPacket")
        self.assertEqual(
            [(field.name, field.kind) for field in packet.root.children],
            [
                ("sync", "NULL"), ("version", "INTEGER"),
                ("modeValue", "REFERENCE"), ("mode", "ACN_INTEGER"),
                ("payloadLength", "ACN_INTEGER"), ("header", "REFERENCE"),
                ("channels", "SEQUENCE_OF"), ("optionalFlag", "BOOLEAN"),
                ("extended", "ACN_BOOLEAN"), ("payload", "REFERENCE"),
                ("crc", "INTEGER"),
            ],
        )
        by_name = {field.name: field for field in packet.root.children}
        self.assertEqual(by_name["mode"].get_size(), "2")
        self.assertEqual(by_name["channels"].get("external_field"), "payloadLength")
        self.assertEqual(by_name["payload"].arguments, ["mode"])
        module = project.current_module
        self.assertEqual(export_module_asn1(project, module), module.raw_asn1_module)
        self.assertEqual(export_module_acn(project, module), module.raw_acn_module)
        self.assert_roundtrip(result)
        self.assert_roundtrip(result, edited=True)

    def test_ccsds_named_inserted_type_uses_xml_type_assignment(self):
        result = import_sources([
            REPO / "contrib/icd-test/ccsds-space-packet.asn",
            REPO / "contrib/icd-test/ccsds-space-packet.acn",
        ], timeout=120)
        definition = result.project.find_type("ROOT-ROUTING-FAILURE-NOTICE")
        inserted = definition.root.children[0]
        self.assertEqual(inserted.name, "failure-notice-code")
        self.assertTrue(inserted.acn_only)
        self.assertEqual(
            inserted.reference_name,
            "CCSDS-SPACE-PACKET.ROOT-ROUTING-FAILURE-NOTICE-CODE",
        )
        self.assertEqual(inserted.declared_type, "ROOT-ROUTING-FAILURE-NOTICE-CODE")
        self.assert_roundtrip(result)
        self.assert_roundtrip(result, edited=True)

    def test_multi_module_and_asn1_only(self):
        paths = [
            EXAMPLES / "multi-module/Common.asn1",
            EXAMPLES / "multi-module/Packet.asn1",
            EXAMPLES / "multi-module/Common.acn",
            EXAMPLES / "multi-module/Packet.acn",
        ]
        result = import_sources(paths)
        self.assertEqual([module.name for module in result.project.modules], ["Common", "Packet"])
        self.assertEqual(result.project.find_type("Packet.Msg").root.children[0].reference_name, "Common.Channel")
        self.assert_roundtrip(result)
        self.assert_roundtrip(result, edited=True)

        asn1_only = import_sources([EXAMPLES / "Telemetry.asn1"])
        self.assertEqual(len(asn1_only.project.types), 5)
        self.assertEqual(asn1_only.project.current_module.acn_filename, "")
        self.assertEqual(validation_errors(asn1_only.project), [])

    def test_unsupported_visual_type_is_retained_raw(self):
        with tempfile.TemporaryDirectory() as directory:
            source = Path(directory) / "Advanced.asn1"
            source.write_text(
                "Advanced DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n"
                "Thing ::= OBJECT IDENTIFIER\nEND\n",
                encoding="utf-8",
            )
            result = import_sources([source])
        definition = result.project.find_type("Thing")
        self.assertEqual(definition.root.kind, "RAW")
        self.assertIn("Thing ::= OBJECT IDENTIFIER", definition.raw_asn1)
        self.assertTrue(any(issue.severity == "INFO" for issue in result.issues))

    def test_constants_from_grammar_model_roundtrip_in_source_order(self):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory)
            (target / "Values.asn1").write_text(
                "Values DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n"
                "Before ::= INTEGER (0..10)\n"
                "answer Before ::= 4\n"
                "After ::= SEQUENCE { value INTEGER (0..10) }\n"
                "structured After ::= { value 7 }\n"
                "reference Before ::= answer\nEND\n",
                encoding="utf-8",
            )
            result = import_sources([target / "Values.asn1"])
        project = result.project
        self.assertEqual([item.name for item in project.current_module.value_assignments],
                         ["answer", "structured", "reference"])
        self.assertEqual(project.current_module.value_assignments[2].value.kind, "REFERENCE")
        self.assertEqual(project.current_module.value_assignments[2].value.value, "answer")
        by_id = {
            item.id: item.name
            for item in (*project.current_module.types, *project.current_module.value_assignments)
        }
        names = [by_id[entry["id"]] for entry in project.current_module.assignment_order]
        self.assertEqual(names, ["Before", "answer", "After", "structured", "reference"])
        self.assert_roundtrip(result)
        self.assert_roundtrip(result, edited=True)

    def test_units_and_advanced_assignments_survive_visual_edits(self):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory)
            asn1 = target / "Advanced.asn1"
            acn = target / "Advanced.acn"
            asn1.write_text(
                "Advanced DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n"
                "P ::= SEQUENCE { x INTEGER (0..10) --{rad}-- }\n"
                "O ::= OBJECT IDENTIFIER\n"
                "SET-TYPE ::= SET { y INTEGER }\n"
                "END\n", encoding="utf-8")
            acn.write_text("Advanced DEFINITIONS ::= BEGIN\nP []\nEND\n", encoding="utf-8")
            result = import_sources([asn1, acn])
        module = result.project.current_module
        # Compiler XML normalizes SET to SEQUENCE, but source text remains the
        # authority for this unsupported visual kind.
        self.assertEqual(module.find_type("O").root.kind, "RAW")
        self.assertIn("SET", module.find_type("SET-TYPE").raw_asn1)
        self.assertEqual(export_module_asn1(result.project, module), module.raw_asn1_module)
        module.mark_structured_edit("asn1")
        module.find_type("P").mark_structured_edit("asn1")
        module.find_type("P").root.children[0].set_max("20")
        text = export_module_asn1(result.project, module)
        self.assertIn("x INTEGER (0..20)", text)
        self.assertIn("O ::= OBJECT IDENTIFIER", text)
        self.assertIn("SET-TYPE ::= SET", text)
        self.assertNotIn("ASSERT-FAIL", text)

    def test_invalid_inputs_have_actionable_errors(self):
        with self.assertRaisesRegex(SourceImportError, "at least one"):
            import_sources([])
        with tempfile.TemporaryDirectory() as directory:
            acn = Path(directory) / "Only.acn"
            acn.write_text("Only DEFINITIONS ::= BEGIN END", encoding="utf-8")
            with self.assertRaisesRegex(SourceImportError, "requires its matching ASN.1"):
                import_sources([acn])
            bad = Path(directory) / "Bad.asn1"
            bad.write_text("not ASN.1", encoding="utf-8")
            with self.assertRaises(SourceImportError):
                import_sources([bad])


if __name__ == "__main__":
    unittest.main()

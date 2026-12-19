# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Lossless source-span extraction tests using real compiler locations."""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))
from module_fixtures import compiler_available  # noqa: E402
from source_text import (  # noqa: E402
    assignment_spans, balanced_raw_assignment, mask_source, module_spans,
    offset_at, raw_value_text,
)
from ui.compiler import find_compiler  # noqa: E402


class SourceTextTests(unittest.TestCase):
    def test_mask_preserves_offsets_and_ignores_comments_and_literals(self):
        text = 'A -- END\nB ::= "END" /* } */ { x }\n'
        masked = mask_source(text)
        self.assertEqual(len(masked), len(text))
        self.assertEqual([i for i, c in enumerate(text) if c == "\n"],
                         [i for i, c in enumerate(masked) if c == "\n"])
        self.assertNotIn("END", masked)
        self.assertIn("B", masked)
        self.assertIn("{ x }", masked)

    def test_units_annotations_do_not_hide_structural_braces(self):
        text = (
            "U DEFINITIONS ::= BEGIN\n"
            "P ::= SEQUENCE {\n"
            "  nested SEQUENCE { value INTEGER --{rad}-- },\n"
            "  other INTEGER --{deg}--\n"
            "}\nEND\n"
        )
        masked = mask_source(text)
        self.assertNotIn("rad", masked)
        self.assertNotIn("deg", masked)
        self.assertIn("nested SEQUENCE { value INTEGER", masked)
        self.assertEqual(masked.count("{"), masked.count("}"))
        spans = module_spans(text)
        self.assertEqual([span.name for span in spans], ["U"])
        self.assertEqual(spans[0].text, text[:text.rindex("END") + 3])

    def test_module_spans_multiple_modules(self):
        text = (
            "A DEFINITIONS ::= BEGIN\nX ::= INTEGER\nEND\n"
            "-- between\n"
            "B DEFINITIONS AUTOMATIC TAGS ::= BEGIN\nY ::= SET { z INTEGER }\nEND\n"
        )
        spans = module_spans(text)
        self.assertEqual([span.name for span in spans], ["A", "B"])
        self.assertEqual(spans[0].text, text[:text.index("END") + 3])
        self.assertIn("Y ::= SET", spans[1].text)

    def test_raw_value_and_balance_validation(self):
        name, type_name, value = raw_value_text("answer My-Type ::= { x 1, y { 2 } }")
        self.assertEqual((name, type_name, value), ("answer", "My-Type", "{ x 1, y { 2 } }"))
        self.assertEqual(balanced_raw_assignment("answer INTEGER ::= { x 1 }"), [])
        self.assertTrue(balanced_raw_assignment("answer INTEGER ::= { x 1"))
        self.assertTrue(balanced_raw_assignment("answer INTEGER ::= 1 END"))

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_real_compiler_locations_extract_original_assignments(self):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory)
            asn1 = target / "M.asn1"
            acn = target / "M.acn"
            asn1.write_text(
                "M DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n"
                "A ::= INTEGER (0..3)\n"
                "B ::= SET { x INTEGER }\n"
                "answer A ::= 2\nEND\n", encoding="utf-8")
            acn.write_text("M DEFINITIONS ::= BEGIN\nA []\nB []\nEND\n", encoding="utf-8")
            # Use a supported B type as well so compiler validation succeeds;
            # source extraction itself must also work for normalized constructs.
            asn1.write_text(asn1.read_text().replace("SET", "SEQUENCE"))
            xml = target / "model.xml"
            completed = subprocess.run(
                [str(find_compiler()), "-x", str(xml), "-ACN", "-fp", "AUTO", str(asn1), str(acn)],
                capture_output=True, text=True,
            )
            self.assertEqual(completed.returncode, 0, completed.stdout + completed.stderr)
            root = ET.parse(xml).getroot()
            text = asn1.read_text()
            module = module_spans(text)[0]
            locations = [
                (element.attrib["Name"], int(element.attrib["Line"]), int(element.attrib["CharPositionInLine"]))
                for element in root.iter()
                if element.tag in {"TypeAssignment", "ValueAssignment"}
            ]
            spans = assignment_spans(text, module, locations)
            self.assertEqual([span.name for span in spans], ["A", "B", "answer"])
            self.assertEqual(spans[0].text.strip(), "A ::= INTEGER (0..3)")
            self.assertEqual(spans[1].text.strip(), "B ::= SEQUENCE { x INTEGER }")
            self.assertEqual(spans[2].text.strip(), "answer A ::= 2")
            self.assertEqual(spans[0].start, text.index("A ::="))
            self.assertEqual(offset_at(text, 2, 0), text.index("A ::="))


if __name__ == "__main__":
    unittest.main()

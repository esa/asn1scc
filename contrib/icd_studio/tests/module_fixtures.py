# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Small real two-module fixture shared by core, UI, compiler and ICD tests."""
from __future__ import annotations

import os
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from model import ModuleDefinition, Project, TypeDefinition, create_field  # noqa: E402


def two_module_project() -> Project:
    channel_root = create_field("SEQUENCE", "Channel", children=[
        create_field("INTEGER", "value", properties={
            "min": "0", "max": "255", "encoding": "pos-int", "size": "8",
        }),
    ])
    common = ModuleDefinition(
        name="Common",
        types=[TypeDefinition(name="Channel", root=channel_root)],
        exports=["Channel"],
    )
    packet_root = create_field("SEQUENCE", "Msg", children=[
        create_field("REFERENCE", "channel", reference_name="Common.Channel"),
    ])
    packet = ModuleDefinition(
        name="Packet",
        types=[TypeDefinition(name="Msg", root=packet_root, pdu=True)],
        imports=[{"module": "Common", "types": ["Channel"]}],
    )
    project = Project(modules=[common, packet])
    project.set_current_module(packet.id)
    return project


def compiler_available() -> bool:
    from ui.compiler import find_compiler
    return find_compiler() is not None


def openpyxl_available() -> bool:
    try:
        import openpyxl  # noqa: F401
        return True
    except ImportError:
        return False


__all__ = ["two_module_project", "compiler_available", "openpyxl_available"]

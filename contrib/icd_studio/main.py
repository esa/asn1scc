# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
#!/usr/bin/env python3
"""Launch the ASN.1/ACN ICD Studio."""
from __future__ import annotations

import sys
from pathlib import Path

if __package__ in (None, ""):
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from app import main
else:
    from .app import main


if __name__ == "__main__":
    raise SystemExit(main())

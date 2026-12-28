"""
ASN.1 Python Runtime Library - Helper Functions

This module provides utility functions for ASN.1 operations.
"""


def int_quotient(a: int, b: int) -> int:
    """a / b truncated toward zero, as in C and Ada (Python's // rounds down)."""
    q = abs(a) // abs(b)
    return q if (a < 0) == (b < 0) else -q


def int_remainder(a: int, b: int) -> int:
    """The remainder of int_quotient: it has the sign of a, as in C and Ada."""
    return a - b * int_quotient(a, b)

"""int_quotient / int_remainder: division of a present-when expression (Issue 426), as in C99 6.5.5."""
import pytest
from asn1python import int_quotient, int_remainder


@pytest.mark.parametrize("a, b, q, r", [
    (3, 2, 1, 1), (-3, 2, -1, -1), (3, -2, -1, 1), (-3, -2, 1, -1),
    (4, 2, 2, 0), (-4, 2, -2, 0), (0, 5, 0, 0), (1, 5, 0, 1), (-1, 5, 0, -1),
    (2**64 - 1, 3, (2**64 - 1) // 3, 0), (-2**63, 10, -922337203685477580, -8),
])
def test_int_division(a, b, q, r):
    assert (int_quotient(a, b), int_remainder(a, b)) == (q, r)

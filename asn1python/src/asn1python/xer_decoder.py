"""
ASN.1 XER (XML Encoding Rules) decoder.

This module provides the XERDecoder for decoding ASN.1 values from XML,
using xml.etree.ElementTree.iterparse for bounded-memory streaming decoding.
"""

from io import BytesIO
import math
from typing import Callable, Optional, Tuple, TypeVar
import xml.etree.ElementTree as ET
from .asn1_exceptions import Asn1InvalidValueException


T = TypeVar("T")


class XERDecoder:
    """
    XER decoder that streams XML events via iterparse.

    Maintains a one-event lookahead so callers can ask "is the next start
    element <tag>?" without consuming it. As in the C runtime every element is
    read up to its end tag: an unknown or repeated element, an attribute, a
    namespace or text between elements is an error, not skipped.
    """

    def __init__(self, buffer: bytearray) -> None:
        self._iter = ET.iterparse(BytesIO(bytes(buffer)), events=("start", "end", "start-ns"))
        self._lookahead: Optional[Tuple[str, ET.Element]] = None
        self._advance()

    @classmethod
    def from_buffer(cls, buffer: bytearray) -> "XERDecoder":
        """
        Create a decoder from a bytearray of XML-encoded data.

        Args:
            buffer: UTF-8 encoded XML bytes.

        Returns:
            A new XERDecoder instance.
        """
        return cls(buffer)

    @classmethod
    def from_codec(cls, codec) -> "XERDecoder":
        """
        Create a decoder from an XEREncoder instance.

        Args:
            codec: An XEREncoder whose get_bitstream_buffer() provides the XML.

        Returns:
            A new XERDecoder instance.
        """
        return cls(codec.get_bitstream_buffer())

    def _advance(self) -> None:
        """Pull the next event into the lookahead slot: None at the end of the data and where the XML is malformed
        (LookupError, ValueError: an encoding in the XML header that Python does not have)."""
        try:
            self._lookahead = next(self._iter)
        except (StopIteration, ET.ParseError, LookupError, ValueError):
            self._lookahead = None

    def peek_start_tag(self) -> Optional[str]:
        """
        Return the tag name of the next start element, or None.

        Does not consume the event.
        """
        if self._lookahead and self._lookahead[0] == "start":
            return self._lookahead[1].tag
        return None

    def next_start_element_is(self, tag: str) -> bool:
        """
        Return True if the next event is a start element with the given tag.

        Does not consume the event.
        """
        return self.peek_start_tag() == tag

    def at_end_element(self, tag: str) -> bool:
        """
        Return True if the next event is the end of the element with the given tag.

        Used for SEQUENCE OF loop termination.
        """
        return (
            self._lookahead is not None
            and self._lookahead[0] == "end"
            and self._lookahead[1].tag == tag
        )

    def expect_start(self, tag: str) -> ET.Element:
        """
        Consume the start event for <tag>.

        Args:
            tag: The expected element tag name.

        Returns:
            The Element object (for text access etc.).

        Raises:
            Asn1InvalidValueException: If the next event is not a start of <tag>, or it has attributes.
        """
        if not self.next_start_element_is(tag) or self._lookahead[1].attrib:
            raise Asn1InvalidValueException(
                f"XER decode: expected <{tag}> without attributes, got {self.peek_start_tag()}",
                field_name=tag,
            )
        el = self._lookahead[1]
        self._advance()
        return el

    def expect_end(self, tag: str) -> None:
        """
        Consume the end event for </tag>, which must be the next one.

        Args:
            tag: The element tag name whose end to consume.

        Raises:
            Asn1InvalidValueException: If something else comes first, or the data ends or is malformed.
        """
        if not self.at_end_element(tag):
            raise Asn1InvalidValueException(f"XER decode: expected </{tag}>", field_name=tag)
        self._advance()

    def read_text_element(self, tag: str) -> str:
        """
        Consume <tag>...text...</tag> and return the text content.

        Args:
            tag: The element tag name.

        Returns:
            The text content of the element, or "" if empty.

        Raises:
            Asn1InvalidValueException: If the start or end tag is missing, or the element contains another one.
        """
        el = self.expect_start(tag)
        self.expect_end(tag)
        return el.text or ""

    def _read_value(self, tag: str, convert: Callable[[str], T]) -> T:
        """The text of <tag> converted to a value; Python's own extensions (1_000, digits of other alphabets) are errors."""
        text = self.read_text_element(tag)
        try:
            if "_" in text or not text.isascii():
                raise ValueError("not a character of XER")
            return convert(text)
        except ValueError as e:
            raise Asn1InvalidValueException(f"XER decode: invalid contents of <{tag}>: {e}", field_name=tag) from e

    def _read_integer(self, tag: str, min_val: int, max_val: int) -> int:
        value = self._read_value(tag, int)
        if not min_val <= value <= max_val:
            raise Asn1InvalidValueException(f"XER decode: <{tag}> does not fit in 64 bits", field_name=tag)
        return value

    def decode_integer(self, tag: str) -> int:
        return self._read_integer(tag, -(1 << 63), (1 << 63) - 1)

    def decode_pos_integer(self, tag: str) -> int:
        """An INTEGER type without negative values: unsigned in C."""
        return self._read_integer(tag, 0, (1 << 64) - 1)

    def decode_real(self, tag: str) -> float:
        def convert(text: str) -> float:
            value = float(text)
            if math.isinf(value) and "inf" not in text.lower():
                raise ValueError("beyond a double")
            return value
        return self._read_value(tag, convert)

    def decode_string(self, tag: str) -> str:
        return self.read_text_element(tag)

    def decode_null(self, tag: str) -> None:
        self.expect_start(tag)
        self.expect_end(tag)

    def _read_single_child_tag(self, tag: str) -> str:
        """The name of the one element in <tag>; an empty tag: in place (an element of a SEQUENCE OF)."""
        if tag:
            self.expect_start(tag)
        child = self.peek_start_tag()
        if child is None:
            raise Asn1InvalidValueException(f"XER decode: <{tag}> expected a child element", field_name=tag)
        self.expect_start(child)
        self.expect_end(child)
        if tag:
            self.complex_end(tag)
        return child

    def decode_boolean(self, tag: str) -> bool:
        child = self._read_single_child_tag(tag)
        if child not in ("true", "false"):
            raise Asn1InvalidValueException(f"XER decode: expected <true/> or <false/>, got <{child}>", field_name=tag)
        return child == "true"

    def decode_enumerated(self, tag: str) -> str:
        return self._read_single_child_tag(tag)

    def decode_octet_string(self, tag: str) -> bytes:
        return self._read_value(tag, lambda text: bytes.fromhex("".join(text.split())))

    def decode_bit_string(self, tag: str) -> str:
        def convert(text: str) -> str:
            bits = "".join(text.split())
            if bits.strip("01"):
                raise ValueError("not 0 or 1")
            return bits
        return self._read_value(tag, convert)

    def complex_start(self, tag: str) -> ET.Element:
        return self.expect_start(tag)

    def complex_end(self, tag: str) -> None:
        """Consume </tag> of an element that contains only elements: text between them is an error."""
        if self.at_end_element(tag):
            el = self._lookahead[1]
            if "".join([el.text or "", *(child.tail or "" for child in el)]).strip():
                raise Asn1InvalidValueException(f"XER decode: text between the elements of <{tag}>", field_name=tag)
            del el[:]  # they have been read
        self.expect_end(tag)

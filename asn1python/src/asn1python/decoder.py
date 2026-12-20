from typing import List, Optional, TypeVar

from .codec import Codec, DecodeResult, ERROR_INSUFFICIENT_DATA, DECODE_OK, BitStreamError, ERROR_INVALID_VALUE, ERROR_CONSTRAINT_VIOLATION
from .bitstream import BitStream

DecType = TypeVar("DecType")

class Decoder(Codec):

    # ============================================================================
    # TYPE-SAFE ERROR RESULT HELPERS
    # ============================================================================

    @staticmethod
    def _error_int(result: DecodeResult[DecType]) -> DecodeResult[int]:
        """Create a typed error result for int from another DecodeResult."""
        return DecodeResult[int](
            success=False,
            error_code=result.error_code,
            error_message=result.error_message,
            bits_consumed=result.bits_consumed
        )

    @staticmethod
    def _error_float(result: DecodeResult[DecType]) -> DecodeResult[float]:
        """Create a typed error result for float from another DecodeResult."""
        return DecodeResult[float](
            success=False,
            error_code=result.error_code,
            error_message=result.error_message,
            bits_consumed=result.bits_consumed
        )

    @staticmethod
    def _error_str(result: DecodeResult[DecType]) -> DecodeResult[str]:
        """Create a typed error result for str from another DecodeResult."""
        return DecodeResult[str](
            success=False,
            error_code=result.error_code,
            error_message=result.error_message,
            bits_consumed=result.bits_consumed
        )

    # ============================================================================
    # INTEGER DECODING
    # ============================================================================

    def decode_integer(self,
                      min_val: int,
                      max_val: int,
                      size_in_bits: Optional[int] = None) -> DecodeResult[int]:
        """
        Decode a constrained integer value using offset decoding.

        This method implements ASN.1 PER constrained integer decoding:
        - Requires both min_val and max_val (range-based decoding)
        - Uses offset decoding: decodes unsigned value and adds min_val
        - Calculates bits needed from range size

        For unsigned integers without a range, use decode_unsigned_integer().
        For signed integers with two's complement, use dec_int_twos_complement_*().

        Args:
            min_val: Minimum allowed value (required)
            max_val: Maximum allowed value (required)
            size_in_bits: Optional hint for bits needed (must match range calculation)
        """
        try:
            # Calculate bits needed from range
            range_size = max_val - min_val + 1
            bits_needed = (range_size - 1).bit_length()

            # If size_in_bits is provided, validate it matches
            if size_in_bits is not None and size_in_bits != bits_needed:
                # Note: In practice, callers should ensure size_in_bits matches the range
                # If they don't match, use the range-calculated size (safer)
                pass

            if self._bitstream.remaining_bits < bits_needed:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {bits_needed} bits, have {self._bitstream.remaining_bits}"
                )

            # Decode the offset value as unsigned
            offset_value = self._bitstream.read_bits(bits_needed)

            # Apply offset decoding: add min_val to get actual value
            value = offset_value + min_val

            # Validate result is within range
            if value < min_val:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_CONSTRAINT_VIOLATION,
                    error_message=f"Decoded value {value} below minimum {min_val}"
                )

            if value > max_val:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_CONSTRAINT_VIOLATION,
                    error_message=f"Decoded value {value} above maximum {max_val}"
                )

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=bits_needed
            )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    @property
    def bit_index(self) -> int:
        """
        Get the current bit position in the bitstream.

        Matches C: BitStream.currentBit + BitStream.currentByte * 8
        Matches Scala: BitStream.bitIndex
        Used by: ACN for tracking position, calculating sizes

        Returns:
            Current bit position (0-based index)
        """
        return self._bitstream.current_used_bits

    def align_to_byte(self) -> DecodeResult[None]:
        """
        Align bitstream to next byte boundary.

        Matches C: Acn_AlignToNextByte(pBitStrm, FALSE)
        Matches Scala: BitStream.alignToByte()
        Used by: ACN for byte-aligned decoding

        Returns:
            DecodeResult with success/failure status
        """
        try:
            initial_pos = self.bit_index
            self._bitstream.read_align_to_byte()
            final_pos = self.bit_index
            bits_consumed = final_pos - initial_pos
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=None,
                bits_consumed=bits_consumed
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def align_to_word(self) -> DecodeResult[None]:
        """
        Align bitstream to next 16-bit word boundary.

        Matches C: Acn_AlignToNextWord(pBitStrm, FALSE)
        Matches Scala: BitStream.alignToWord()
        Used by: ACN for word-aligned decoding

        Returns:
            DecodeResult with success/failure status
        """
        try:
            initial_pos = self.bit_index

            # First align to byte
            self._bitstream.read_align_to_byte()

            # Then align to 2-byte (16-bit) boundary
            if self._bitstream.current_byte_position % 2 != 0:
                # Need to skip to next word boundary
                if self._bitstream.remaining_bits < 8:
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INSUFFICIENT_DATA,
                        error_message="Insufficient data for word alignment"
                    )
                self._bitstream.read_bits(8)

            final_pos = self.bit_index
            bits_consumed = final_pos - initial_pos
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=None,
                bits_consumed=bits_consumed
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def align_to_dword(self) -> DecodeResult[None]:
        """
        Align bitstream to next 32-bit dword boundary.

        Matches C: Acn_AlignToNextDWord(pBitStrm, FALSE)
        Matches Scala: BitStream.alignToDWord()
        Used by: ACN for dword-aligned decoding

        Returns:
            DecodeResult with success/failure status
        """
        try:
            initial_pos = self.bit_index

            # First align to byte
            self._bitstream.read_align_to_byte()

            # Then align to 4-byte (32-bit) boundary
            current_byte = self._bitstream.current_byte_position
            padding_bytes = (4 - (current_byte % 4)) % 4

            if self._bitstream.remaining_bits < padding_bytes * 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message="Insufficient data for dword alignment"
                )

            for _ in range(padding_bytes):
                self._bitstream.read_bits(8)

            final_pos = self.bit_index
            bits_consumed = final_pos - initial_pos
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=None,
                bits_consumed=bits_consumed
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def read_bit(self) -> DecodeResult[bool]:
        """
        Read a single bit from the bitstream.

        Matches C: BitStream_ReadBit(pBitStrm, pBit)
        Matches Scala: BitStream.readBit(): Boolean
        Used by: ACN for boolean decoding, optional field markers

        Returns:
            DecodeResult containing boolean value (True = 1, False = 0)
        """
        try:
            if self._bitstream.remaining_bits < 1:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message="Insufficient data to read bit"
                )

            bit_value = self._bitstream.read_bit()
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=bit_value,
                bits_consumed=1
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_null(self) -> DecodeResult[None]:
        """Decode a NULL value (typically no bits)"""
        return DecodeResult(
            success=True,
            error_code=DECODE_OK,
            decoded_value=None,
            bits_consumed=0
        )

    def decode_bit_string(self,
                         min_length: int,
                         max_length: int) -> DecodeResult[str]:
        """Decode a bit string value"""
        try:
            bits_consumed = 0

            # Decode length if not fixed
            if min_length == max_length:
                length = min_length
            else:
                length_bits = (max_length - 1).bit_length() if max_length else 16
                if self._bitstream.remaining_bits < length_bits:
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INSUFFICIENT_DATA,
                        error_message="Insufficient data for bit string length"
                    )
                length = self._bitstream.read_bits(length_bits)
                bits_consumed += length_bits

            # Validate length constraints
            if min_length is not None and length < min_length:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_CONSTRAINT_VIOLATION,
                    error_message=f"Bit string length {length} below minimum {min_length}"
                )

            if max_length is not None and length > max_length:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_CONSTRAINT_VIOLATION,
                    error_message=f"Bit string length {length} above maximum {max_length}"
                )

            # Decode bit string data
            if self._bitstream.remaining_bits < length:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data for bit string: need {length} bits"
                )

            bit_string = ""
            for _ in range(length):
                bit = self._bitstream.read_bit()
                bit_string += '1' if bit else '0'
                bits_consumed += 1

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=bit_string,
                bits_consumed=bits_consumed
            )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    # ============================================================================
    # BASE BITSTREAM PRIMITIVES (matching Scala BitStream structure)
    # ============================================================================

    def read_byte(self) -> DecodeResult[int]:
        """
        Read a single byte from the bitstream.

        Matches Scala: BitStream.readByte(): UByte
        Used by: ACN, UPER, PER codecs

        Returns:
            DecodeResult containing byte value (0-255)
        """
        try:
            if self._bitstream.remaining_bits < 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message="Insufficient data to read byte"
                )

            value = self._bitstream.read_bits(8)
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=8
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def read_byte_array(self, num_bytes: int) -> DecodeResult[bytearray]:
        """
        Read multiple bytes from the bitstream.

        Matches Scala: BitStream.readByteArray(nBytes: Int): Array[UByte]
        Used by: ACN, UPER for octet strings

        Args:
            num_bytes: Number of bytes to read

        Returns:
            DecodeResult containing bytes
        """
        try:
            if self._bitstream.remaining_bits < num_bytes * 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {num_bytes * 8} bits, have {self._bitstream.remaining_bits}"
                )

            result = bytearray()
            bits_consumed = 0
            for _ in range(num_bytes):
                byte_val = self._bitstream.read_bits(8)
                result.append(byte_val)
                bits_consumed += 8

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=result,
                bits_consumed=bits_consumed
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def read_bits(self, num_bits: int) -> DecodeResult[bytearray]:
        """
        Read arbitrary bits from the bitstream into a buffer.

        Matches Scala: BitStream.readBits(nBits: Long): Array[UByte]
        Matches C: BitStream_ReadBits(pBitStrm, BuffToWrite, nbits)
        Used by: ACN for bit patterns and partial byte reads

        Args:
            num_bits: Number of bits to read

        Returns:
            DecodeResult containing bytes with the read bits
            (MSB-first, last byte may be partial)
        """
        try:
            if num_bits < 0:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"num_bits must be non-negative, got {num_bits}"
                )

            if num_bits == 0:
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=bytearray(),
                    bits_consumed=0
                )

            if self._bitstream.remaining_bits < num_bits:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {num_bits} bits, have {self._bitstream.remaining_bits}"
                )

            # Calculate required buffer size
            num_bytes = (num_bits + 7) // 8
            result = bytearray(num_bytes)
            bits_consumed = 0

            # Read complete bytes
            complete_bytes = num_bits // 8
            for i in range(complete_bytes):
                result[i] = self._bitstream.read_bits(8)
                bits_consumed += 8

            # Read remaining bits into partial byte
            remaining_bits = num_bits % 8
            if remaining_bits > 0:
                # Read the remaining bits
                partial_byte = self._bitstream.read_bits(remaining_bits)
                # Shift to align to MSB (high-order bits)
                result[complete_bytes] = partial_byte << (8 - remaining_bits)
                bits_consumed += remaining_bits

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=result,
                bits_consumed=bits_consumed
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_octet_string_no_length(self, num_bytes: int) -> DecodeResult[bytearray]:
        """
        Decode octet string without length prefix.

        Matches C: BitStream_DecodeOctetString_no_length(pBitStrm, arr, n_count)
        Matches Scala: BitStream.readByteArray without length decoding
        Used by: ACN for fixed-size or externally-determined length octet strings

        Args:
            num_bytes: Number of bytes to decode

        Returns:
            DecodeResult containing decoded bytes
        """
        try:
            if num_bytes < 0:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"num_bytes must be non-negative, got {num_bytes}"
                )

            if num_bytes == 0:
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=bytearray(),
                    bits_consumed=0
                )

            if self._bitstream.remaining_bits < num_bytes * 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {num_bytes * 8} bits, have {self._bitstream.remaining_bits}"
                )

            # Check if we're byte-aligned
            if self._bitstream.current_bit_position == 0:
                # Optimized path: byte-aligned, can read directly
                result = bytearray()
                for _ in range(num_bytes):
                    byte_val = self._bitstream.read_bits(8)
                    result.append(byte_val)

                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=bytearray(result),
                    bits_consumed=num_bytes * 8
                )
            else:
                # Not byte-aligned, use read_byte_array which handles bit offset
                return self.read_byte_array(num_bytes)

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_octet_string_no_length_vec(self, num_bytes: int) -> DecodeResult[list[int]]:
        """
        Decode octet string without length prefix, returning as list.

        Matches Scala: BitStream.readByteArrayVec without length decoding
        Used by: ACN for fixed-size or externally-determined length octet strings

        Args:
            num_bytes: Number of bytes to decode

        Returns:
            DecodeResult containing list of byte values
        """
        result = self.decode_octet_string_no_length(num_bytes)
        if result.success and result.decoded_value is not None:
            # Convert bytes to list
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=list(result.decoded_value),
                bits_consumed=result.bits_consumed
            )
        else:
            return DecodeResult(
                success=False,
                error_code=result.error_code,
                error_message=result.error_message
            )

    def check_bit_pattern_present(self, pattern: bytearray, num_bits: int) -> DecodeResult[int]:
        """
        Check if a bit pattern is present at the current position.

        Matches C: BitStream_checkBitPatternPresent(pBitStrm, pattern, num_bits)
        Used by: ACN for null-terminated strings and bit patterns

        Args:
            pattern: Bit pattern to check for
            num_bits: Number of bits in the pattern

        Returns:
            DecodeResult containing:
                0 - Insufficient data (cannot check pattern)
                1 - Pattern not present (can continue reading)
                2 - Pattern present (found terminator)

        Note: This method does not advance the bitstream position
        """
        try:
            # Check if we have enough bits to read the pattern
            if self._bitstream.remaining_bits < num_bits:
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=0,  # Insufficient data
                    bits_consumed=0
                )

            # Save current position
            saved_index = self._bitstream.current_used_bits

            # Calculate required bytes for pattern
            num_pattern_bytes = (num_bits + 7) // 8
            complete_bytes = num_bits // 8
            remaining_bits = num_bits % 8

            # Read and compare pattern
            pattern_matches = True
            for i in range(complete_bytes):
                byte_val = self._bitstream.read_bits(8)
                if byte_val != pattern[i]:
                    pattern_matches = False
                    break

            # Check remaining bits if pattern still matches
            if pattern_matches and remaining_bits > 0:
                partial_byte = self._bitstream.read_bits(remaining_bits)
                # Compare high-order bits
                expected = pattern[complete_bytes] >> (8 - remaining_bits)
                if partial_byte != expected:
                    pattern_matches = False

            # Restore position (this is a check, not a consume)
            self._bitstream.set_bit_index(saved_index)

            # Return result
            result_value = 2 if pattern_matches else 1
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=result_value,
                bits_consumed=0
            )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def read_bits_null_terminated(self, terminator_pattern: bytearray,
                                  terminator_size_in_bits: int,
                                  max_read_bits: int) -> DecodeResult[bytearray]:
        """
        Read bits until a null terminator pattern is found.

        Reads bits one by one until the specified terminator pattern is en_countered
        at the current position, or until max_read_bits are read.

        Matches C: BitStream_ReadBits_nullterminated(pBitStrm, bit_terminated_pattern,
                                                      bit_terminated_pattern_size_in_bits,
                                                      BuffToWrite, nMaxReadBits, bitsRead)

        Args:
            terminator_pattern: Byte array containing the terminator bit pattern
            terminator_size_in_bits: Size of the terminator pattern in bits
            max_read_bits: Maximum number of bits to read (excluding terminator)

        Returns:
            DecodeResult with:
            - decoded_value: bytearray containing the read bits (excluding terminator)
            - bits_consumed: Number of bits read (excluding terminator)

        Note: This method does NOT consume the terminator pattern itself
        """
        try:
            bits_read = 0

            # Calculate buffer size needed for output
            buffer_size = (max_read_bits + 7) // 8
            output_buffer = bytearray(buffer_size)

            # Create temporary bitstream for writing output
            tmp_stream = BitStream(output_buffer)

            # Read bits until pattern found or max reached
            while bits_read < max_read_bits:
                # Check if terminator pattern is present at current position
                pattern_result = self.check_bit_pattern_present(terminator_pattern, terminator_size_in_bits)
                if not pattern_result.success:
                    return DecodeResult(
                        success=False,
                        error_code=pattern_result.error_code,
                        error_message=pattern_result.error_message
                    )

                pattern_check = pattern_result.decoded_value

                if pattern_check == 0:
                    # Error - not enough bits
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INSUFFICIENT_DATA,
                        error_message="Not enough bits remaining to check terminator pattern"
                    )
                elif pattern_check == 2:
                    # Terminator pattern found!
                    return DecodeResult(
                        success=True,
                        error_code=DECODE_OK,
                        decoded_value=tmp_stream.get_data(),
                        bits_consumed=bits_read
                    )
                # pattern_check == 1: pattern not present, keep reading

                # Read one bit and append to output
                if self._bitstream.remaining_bits < 1:
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INSUFFICIENT_DATA,
                        error_message="Unexpected end of bitstream"
                    )

                bit_val = self._bitstream.read_bit()
                tmp_stream.write_bit(bit_val)
                bits_read += 1

            # Reached max_read_bits - check pattern one more time
            pattern_result = self.check_bit_pattern_present(terminator_pattern, terminator_size_in_bits)
            if not pattern_result.success:
                return DecodeResult(
                    success=False,
                    error_code=pattern_result.error_code,
                    error_message=pattern_result.error_message
                )

            pattern_check = pattern_result.decoded_value

            if pattern_check == 2:
                # Terminator pattern found at the end
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=tmp_stream.get_data(),
                    bits_consumed=bits_read
                )
            else:
                # Terminator pattern not found within max_read_bits
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Terminator pattern not found within {max_read_bits} bits"
                )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_unsigned_integer(self, num_bits: int) -> DecodeResult[int]:
        """
        Decode unsigned integer with specified number of bits.

        Matches Scala: Codec.decodeUnsignedInteger(nBits: Int): ULong
        Used by: ACN, UPER, PER for constrained integers

        Args:
            num_bits: Number of bits to decode

        Returns:
            DecodeResult containing unsigned integer value
        """
        try:
            if self._bitstream.remaining_bits < num_bits:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {num_bits} bits, have {self._bitstream.remaining_bits}"
                )

            value = self._bitstream.read_bits(num_bits)
            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=num_bits
            )
        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_constrained_pos_whole_number(self, min_val: int, max_val: int) -> DecodeResult[int]:
        """
        Decode constrained positive whole number.

        Matches Scala: Codec.decodeConstrainedPosWholeNumber(min: ULong, max: ULong): ULong
        Used by: UPER, PER for constrained non-negative integers

        Args:
            min_val: Minimum allowed value
            max_val: Maximum allowed value

        Returns:
            DecodeResult containing decoded value
        """
        return self.decode_integer(min_val=min_val, max_val=max_val)

    def decode_general_length(self, n_max: int, n_unit_bits: int) -> DecodeResult[bytearray]:
        """
        Decode a general length (parts of 16K .. 64K units, then the last part, of a length below 128 in one octet or
        128 .. 16K - 1 in two) and its units (n_unit_bits: 8 for octets, 1 for bits); every part is checked against
        n_max units before it is read. The value is the bytes read (MSB first, the last one may be partial).

        Matches C: BitStream_DecodeGeneralLength
        """
        data = bytearray()
        n_offset = 0
        b_last = False
        b_short_fragment = False
        while not b_last:
            res = self.decode_constrained_whole_number(0, 0xFF)
            if not res or res.decoded_value is None:
                return DecodeResult(success=False, error_code=ERROR_INSUFFICIENT_DATA, error_message="general length: header")
            n_header = int(res.decoded_value)
            if n_header < 0x80:
                n_part = n_header
                b_last = True
            elif n_header < 0xC0:
                res = self.decode_constrained_whole_number(0, 0xFF)
                if not res or res.decoded_value is None:
                    return DecodeResult(success=False, error_code=ERROR_INSUFFICIENT_DATA, error_message="general length: second octet")
                n_part = ((n_header & 0x3F) << 8) | int(res.decoded_value)
                if n_part < 0x80:
                    return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="general length: a length below 128 in two octets")
                b_last = True
            elif 0xC1 <= n_header <= 0xC4:
                if b_short_fragment:
                    # X.691 10.9.3.8.1: a part of 16K .. 48K units is the last fragment, only the final length follows
                    return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="general length: a fragment after a fragment of fewer than 64K units")
                b_short_fragment = n_header != 0xC4
                n_part = (n_header & 0x07) * 0x4000
            else:
                return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message=f"general length: header {n_header:#x}")
            if n_part > n_max - n_offset:
                return DecodeResult(success=False, error_code=ERROR_CONSTRAINT_VIOLATION, error_message=f"general length: above the maximum {n_max}")
            if n_part > 0:
                res_bits = self.read_bits(n_part * n_unit_bits)
                if not res_bits or res_bits.decoded_value is None:
                    return DecodeResult(success=False, error_code=ERROR_INSUFFICIENT_DATA, error_message="general length: contents")
                data += res_bits.decoded_value
            n_offset += n_part
        return DecodeResult(success=True, error_code=DECODE_OK, decoded_value=data)

    def decode_constrained_whole_number(self, min_val: int, max_val: int) -> DecodeResult[int]:
        """
        Decode constrained whole number (signed).

        Matches Scala: Codec.decodeConstrainedWholeNumber(min: Long, max: Long): Long
        Used by: UPER, PER for constrained signed integers

        Args:
            min_val: Minimum allowed value
            max_val: Maximum allowed value

        Returns:
            DecodeResult containing decoded value
        """
        return self.decode_integer(min_val=min_val, max_val=max_val)

    def decode_semi_constrained_whole_number(self, min_val: int) -> DecodeResult[int]:
        """
        Decode semi-constrained whole number (signed, only lower bound).

        Matches Scala: Codec.decodeSemiConstrainedWholeNumber(min: Long)
        Used by: UPER, PER for integers with only minimum constraint

        Decodes as: length byte + value bytes (MSB first)
        - Reads length as single byte
        - Reads value in big-endian byte order
        - Adds min_val offset

        Args:
            min_val: Minimum allowed value
        """
        try:
            # Read length byte
            length_result = self.read_byte()
            if not length_result.success or length_result.decoded_value is None:
                return length_result
            num_bytes = length_result.decoded_value

            if num_bytes == None or num_bytes == 0 or num_bytes > 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Invalid length: {num_bytes} (must be 1-8)"
                )

            # Read value bytes
            result = self.read_byte_array(num_bytes)
            if not result.success or result.decoded_value is None:
                return self._error_int(result)
            data_bytes = result.decoded_value

            # Convert from big-endian
            enc_value = 0
            for byte_val in data_bytes:
                enc_value = (enc_value << 8) | byte_val

            # Add offset
            value = enc_value + min_val

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=8 + num_bytes * 8
            )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def decode_semi_constrained_pos_whole_number(self, min_val: int) -> DecodeResult[int]:
        """
        Decode semi-constrained positive whole number (unsigned, only lower bound).

        Matches Scala: Codec.decodeSemiConstrainedPosWholeNumber(min: ULong)
        Used by: UPER, PER for non-negative integers with only minimum constraint

        Args:
            min_val: Minimum allowed value (non-negative)
        """
        if min_val < 0:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message="Minimum value must be non-negative for positive whole numbers"
            )
        return self.decode_semi_constrained_whole_number(min_val)

    def decode_unconstrained_whole_number(self) -> DecodeResult[int]:
        """
        Decode unconstrained whole number (signed, no constraints).

        Matches Scala: Codec.decodeUnconstrainedWholeNumber()
        Used by: UPER, PER for integers without size constraints

        Decodes as: length byte + value bytes (MSB first, two's complement for negative)
        - Reads length as single byte
        - Reads value in big-endian byte order
        - Applies sign extension for negative numbers

        Returns:
            DecodeResult with decoded signed integer value
        """
        try:
            # Read length byte
            length_result = self.read_byte()
            if not length_result.success or length_result.decoded_value is None:
                return length_result
            num_bytes = length_result.decoded_value

            if num_bytes == 0 or num_bytes > 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Invalid length: {num_bytes} (must be 1-8)"
                )

            # Read value bytes
            result = self.read_byte_array(num_bytes)
            if not result.success or result.decoded_value is None:
                return self._error_int(result)
            data_bytes = result.decoded_value

            # Convert from big-endian
            unsigned_value = 0
            for byte_val in data_bytes:
                unsigned_value = (unsigned_value << 8) | byte_val

            # Apply sign extension for two's complement
            num_bits = num_bytes * 8
            sign_bit = 1 << (num_bits - 1)
            if unsigned_value & sign_bit:
                # Negative number - sign extend
                value = unsigned_value - (1 << num_bits)
            else:
                # Positive number
                value = unsigned_value

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=8 + num_bytes * 8
            )

        except BitStreamError as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def dec_real(self) -> DecodeResult[float]:
        """
        Decode real (floating point) value according to ASN.1 PER standard.

        Matches C: BitStream_DecodeReal(pBitStrm, v)
        Matches Scala: Codec.decodeReal(): Double
        Used by: UPER, PER for REAL type decoding

        Binary encoding: REAL = M*B^E where M = S*N*2^F
        Decoding format:
        - 1 byte: length of encoding
        - 1 byte: header (sign, base=2, exponent length)
        - 1-3 bytes: exponent (two's complement)
        - 1-7 bytes: mantissa (unsigned)

        Returns:
            DecodeResult containing the decoded float value
        """
        import math

        try:
            # Read length byte
            length_result = self.read_byte()
            if not length_result.success or length_result.decoded_value is None:
                return self._error_float(length_result)
            length = length_result.decoded_value

            bits_consumed = 8

            # Special case: length = 0 means +0.0
            if length == 0:
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=0.0,
                    bits_consumed=bits_consumed
                )

            # Read header byte
            result = self.read_byte()
            if not result.success or result.decoded_value is None:
                return self._error_float(result)
            header = result.decoded_value
            bits_consumed += 8

            # Check for special values (X.690 8.5.9: must have length == 1)
            if 0x40 <= header <= 0x43:
                if length != 1:
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INVALID_VALUE,
                        error_message=f"Special REAL value 0x{header:02x} requires length 1, got {length}"
                    )
                if header == 0x40:
                    special_val = math.inf
                elif header == 0x41:
                    special_val = -math.inf
                elif header == 0x42:
                    special_val = math.nan
                else:
                    special_val = -0.0
                return DecodeResult(
                    success=True,
                    error_code=DECODE_OK,
                    decoded_value=special_val,
                    bits_consumed=bits_consumed
                )

            # Binary encoding (header & 0x80 == 0x80)
            if (header & 0x80) != 0x80:
                # Only binary mode supported
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message="Only binary real encoding is supported"
                )

            # Reject reserved base encoding (bits 4-5 == 11)
            if (header & 0x30) == 0x30:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Reserved base encoding in REAL header: 0x{header:02x}"
                )

            # Extract sign (bit 6)
            sign = -1 if (header & 0x40) else 1

            # Extract base factor (bits 4-5): base = 2^exp_factor
            if header & 0x10:
                exp_factor = 3  # base 8
            elif header & 0x20:
                exp_factor = 4  # base 16
            else:
                exp_factor = 1  # base 2

            # Extract scaling factor F (bits 2-3)
            f = (header & 0x0C) >> 2

            # Extract exponent length (bits 0-1); 3 means explicit length byte follows (X.690 8.5.7.4d)
            remaining_length = length - 1
            exp_len = (header & 0x03) + 1
            if exp_len == 4:
                if remaining_length < 1:
                    return DecodeResult(
                        success=False,
                        error_code=ERROR_INVALID_VALUE,
                        error_message="Missing explicit exponent length byte"
                    )
                exp_len_result = self.read_byte()
                if not exp_len_result.success or exp_len_result.decoded_value is None:
                    return self._error_float(exp_len_result)
                exp_len = exp_len_result.decoded_value
                remaining_length -= 1
                bits_consumed += 8

            # Validate exponent and mantissa lengths (1-4 exponent bytes, 1-8 mantissa bytes)
            if exp_len < 1 or exp_len > 4 or exp_len >= remaining_length:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Invalid exponent length {exp_len} for remaining data {remaining_length}"
                )

            mantissa_len = remaining_length - exp_len
            if mantissa_len > 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message=f"Mantissa length {mantissa_len} exceeds 8 bytes"
                )

            if self._bitstream.remaining_bits < remaining_length * 8:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INSUFFICIENT_DATA,
                    error_message=f"Insufficient data: need {remaining_length} bytes"
                )

            # Read exponent bytes (two's complement)
            # Check first bit for sign extension
            first_bit_result = self.read_bit()
            if not first_bit_result.success or first_bit_result.decoded_value is None:
                return self._error_float(first_bit_result)

            # Start with sign extension
            exponent = -1 if first_bit_result.decoded_value else 0
            bits_consumed += 1

            # Read remaining bits of first exponent byte
            partial_result = self._bitstream.read_bits(7)
            exponent = (exponent << 7) | partial_result
            bits_consumed += 7

            # Read remaining exponent bytes
            for _ in range(1, exp_len):
                result = self.read_byte()
                if not result.success or result.decoded_value is None:
                    return self._error_float(result)
                exponent = (exponent << 8) | result.decoded_value
                bits_consumed += 8

            # Read mantissa bytes
            mantissa = 0
            for _ in range(mantissa_len):
                result = self.read_byte()
                if not result.success or result.decoded_value is None:
                    return self._error_float(result)
                mantissa = (mantissa << 8) | result.decoded_value
                bits_consumed += 8

            # Calculate final value: sign * mantissa * 2^(exponent * exp_factor + f)
            if mantissa == 0:
                value = -0.0 if sign < 0 else 0.0
            else:
                scaled_exponent = exponent * exp_factor + f
                value = sign * math.ldexp(float(mantissa), scaled_exponent)

            return DecodeResult(
                success=True,
                error_code=DECODE_OK,
                decoded_value=value,
                bits_consumed=bits_consumed
            )

        except (BitStreamError, OverflowError) as e:
            return DecodeResult(
                success=False,
                error_code=ERROR_INVALID_VALUE,
                error_message=str(e)
            )

    def dec_real_fp32(self) -> 'DecodeResult[float]':
        """
        Decode 32-bit IEEE 754 float (big-endian, uPER style).

        Used when -fpWordSize 4 is specified at asn1scc call time.
        Matches C: BitStream_DecodeReal_fp32(pBitStrm, v)
        """
        import struct
        try:
            if self._bitstream.remaining_bits < 32:
                return DecodeResult(
                    success=False,
                    error_code=ERROR_INVALID_VALUE,
                    error_message="Insufficient data for 32-bit REAL"
                )
            result = self.read_byte_array(4)
            if not result.success or result.decoded_value is None:
                return self._error_float(result)
            value: float = struct.unpack('>f', result.decoded_value)[0]
            return DecodeResult(success=True, error_code=DECODE_OK, decoded_value=value, bits_consumed=32)
        except (BitStreamError, struct.error) as e:
            return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message=str(e))

    def _oid_decode_subidentifier(self, remaining: int):
        """
        Decode one subidentifier of an OBJECT IDENTIFIER / RELATIVE-OID (X.690 8.19.2).

        Matches C: ObjectIdentifier_subidentifiers_uper_decode. Returns (value, remaining octets); the value is None
        when the stream ends, when the contents length ends inside the subidentifier, when the arc exceeds 64 bits or
        when the leading octet is 0x80 (not the fewest octets).
        """
        si_value = 0
        while remaining > 0:
            byte_result = self.read_byte()
            if not byte_result.success or byte_result.decoded_value is None:
                return None, remaining
            remaining -= 1
            b = byte_result.decoded_value
            if si_value == 0 and b == 0x80:
                # X.690 8.19.2: the leading octet of a subidentifier is not 0x80 (si_value is 0 at the leading octet only)
                return None, remaining
            si_value = (si_value << 7) | (b & 0x7F)
            if si_value >= 1 << 64:
                # an arc beyond the 64-bit unsigned range of the other runtimes
                return None, remaining
            if (b & 0x80) == 0:
                return si_value, remaining
        return None, 0

    def _oid_decode_length(self, what: str):
        """
        Decode the contents length of an OBJECT IDENTIFIER / RELATIVE-OID: a general length (X.691 10.9).

        Matches C: ObjectIdentifier_uper_decode_length. Returns (length, None) or (None, failed DecodeResult).
        """
        len_result = self.decode_constrained_whole_number(0, 0xFF)
        if not len_result.success or len_result.decoded_value is None:
            return None, DecodeResult(success=False, error_code=len_result.error_code, error_message=f"Failed to decode {what} length")
        total_size = len_result.decoded_value
        if total_size >= 0xC0:
            # X.691 10.9.3.8: a fragment header cannot start the length of at most OBJECT_IDENTIFIER_MAX_LENGTH arcs
            return None, DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message=f"{what} length: fragment header")
        if total_size > 0x7F:
            # Two-byte length: read second byte
            len2_result = self.decode_constrained_whole_number(0, 0xFF)
            if not len2_result.success or len2_result.decoded_value is None:
                return None, DecodeResult(success=False, error_code=len2_result.error_code, error_message=f"Failed to decode {what} length (second byte)")
            total_size = ((total_size << 8) | len2_result.decoded_value) & 0x7FFF
            if total_size < 0x80:
                # X.691 10.9.3.6: a length below 128 takes one octet
                return None, DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message=f"{what} length: two octets below 128")
        if total_size == 0:
            # a value has at least one subidentifier
            return None, DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message=f"{what} length: 0")
        return total_size, None

    def ObjectIdentifier_decode(self) -> 'DecodeResult':
        """
        Decode an OBJECT IDENTIFIER value.

        Matches C: ObjectIdentifier_uper_decode(pBitStrm, pVal)
        Format: length prefix (8 or 16 bits) + base-128 encoded arcs.
        First subidentifier splits into arc0 = si//40, arc1 = si%40.
        """
        from .asn1_types import Asn1ObjectIdentifier, OBJECT_IDENTIFIER_MAX_LENGTH

        total_size, failed = self._oid_decode_length("OID")
        if failed is not None:
            return failed

        # Decode first subidentifier (encodes arc[0] and arc[1])
        si, total_size = self._oid_decode_subidentifier(total_size)
        if si is None:
            return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="Failed to decode OID first subidentifier")

        result = Asn1ObjectIdentifier()
        result.n_count = 2
        # X.690 8.19.4: arc1 = 2 for every first subidentifier from 80 (arc2 may exceed 39)
        result.values[0] = si // 40 if si < 80 else 2
        result.values[1] = si - result.values[0] * 40

        # Decode remaining subidentifiers
        while total_size > 0 and result.n_count < OBJECT_IDENTIFIER_MAX_LENGTH:
            si, total_size = self._oid_decode_subidentifier(total_size)
            if si is None:
                return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="Failed to decode OID subidentifier")
            result.values[result.n_count] = si
            result.n_count += 1

        if total_size != 0:
            return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="OID has more components than OBJECT_IDENTIFIER_MAX_LENGTH")

        return DecodeResult(success=True, error_code=DECODE_OK, decoded_value=result)

    def RelativeOID_decode(self) -> 'DecodeResult':
        """
        Decode a RELATIVE-OID value.

        Matches C: RelativeOID_uper_decode(pBitStrm, pVal)
        Like ObjectIdentifier_decode but arcs are NOT combined (no 40x rule).
        """
        from .asn1_types import Asn1ObjectIdentifier, OBJECT_IDENTIFIER_MAX_LENGTH

        total_size, failed = self._oid_decode_length("RelativeOID")
        if failed is not None:
            return failed

        result = Asn1ObjectIdentifier()
        result.n_count = 0

        while total_size > 0 and result.n_count < OBJECT_IDENTIFIER_MAX_LENGTH:
            si, total_size = self._oid_decode_subidentifier(total_size)
            if si is None:
                return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="Failed to decode RelativeOID subidentifier")
            result.values[result.n_count] = si
            result.n_count += 1

        if total_size != 0:
            return DecodeResult(success=False, error_code=ERROR_INVALID_VALUE, error_message="RelativeOID has more components than OBJECT_IDENTIFIER_MAX_LENGTH")

        return DecodeResult(success=True, error_code=DECODE_OK, decoded_value=result)

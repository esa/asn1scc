#include <string.h>
#include <assert.h>

#include "asn1crt_encoding_acn.h"

/*ASN1SCC_REAL_BEGIN*/
static flag RequiresReverse(void)
{
	short int word = 0x0001;
	const char *b = (const char *)&word;
	return b[0] == 1;
}
/*ASN1SCC_REAL_END*/

/* The alignment functions return FALSE when the aligned position is past the end of the
   stream. An encoder does not move then and sets the overflow flag of the stream (the encoder
   returns FALSE at its end); a decoder gets a stream from outside (possibly truncated) and fails. */
flag Acn_AlignToNextByte(BitStream* pBitStrm, flag bEncode)
{
	if (pBitStrm->alignOrigin != 0)
		return Acn_AlignToNextFromOrigin(pBitStrm, bEncode, NO_OF_BITS_IN_BYTE);
	if (bEncode && BITSTREAM_SHORT_BITS(pBitStrm, (NO_OF_BITS_IN_BYTE - pBitStrm->currentBit) & (NO_OF_BITS_IN_BYTE - 1))) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}

	if (pBitStrm->currentBit != 0)
	{
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		if (bEncode) {
			bitstream_push_data_if_required(pBitStrm);
			CHECK_BIT_STREAM(pBitStrm);
		}
		else
			bitstream_fetch_data_if_required(pBitStrm);
	}
	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}
void Acn_Dec_AlignToNextByte(BitStream* pBitStrm)
{
	/* The byte alignment of a decoder (coverage step 14c3). It reads nothing, so it has nothing to check: when the
	   current byte was partly read (currentBit != 0), that byte exists (currentByte < count), so the next byte boundary
	   is at most the end of the stream (count * 8). A stream position already past the end (which no RTL read that
	   succeeded leaves) is not checked here: the next read fails on its own bounds check. In streaming mode the move to
	   the end of the buffer fetches the next one, as every read does.
	   Inside --acn-v2 CONTAINING contents (alignOrigin != 0, Issue 307) the boundary counts from the first bit of the
	   contents, so it need not be a byte boundary of the buffer: from a position inside the region it is at most the
	   region end (the region holds whole octets from that first bit); from a position already past the region end,
	   inside its last byte, it can be up to 7 bits past the view, and the next read fails, or the region's "contents
	   read past the region" check rejects. */
	if (pBitStrm->alignOrigin != 0) {
		(void)Acn_AlignToNextFromOrigin(pBitStrm, FALSE, NO_OF_BITS_IN_BYTE);
		return;
	}
	if (pBitStrm->currentBit != 0)
	{
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		bitstream_fetch_data_if_required(pBitStrm);
	}
}
flag Acn_AlignToNextWord(BitStream* pBitStrm, flag bEncode)
{
	if (pBitStrm->alignOrigin != 0)
		return Acn_AlignToNextFromOrigin(pBitStrm, bEncode, NO_OF_BITS_IN_INT16);
	if (bEncode && BITSTREAM_SHORT_BITS(pBitStrm, (NO_OF_BITS_IN_INT16 -
			(NO_OF_BITS_IN_BYTE * (pBitStrm->currentByte & (NO_OF_BYTES_IN_INT16 - 1)) + pBitStrm->currentBit))
			& (NO_OF_BITS_IN_INT16 - 1))) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}

	(void)Acn_AlignToNextByte(pBitStrm, bEncode);
#ifdef ASN1SCC_STREAMING
	/* With a push or fetch callback, or in a chunk after the first (chunkBase != 0, e.g. inside an --acn-v2
	   CONTAINING region decoded with its fetch suspended), the boundary counts from the start of the message,
	   not from the start of the current chunk: Acn_AlignToNextFromOrigin adds the octets of the chunks pushed or
	   fetched before this one and passes the padding byte by byte, pushing or fetching each chunk it fills or
	   reads to its end, so that the position never passes the end of the chunk buffer. A decoder gets FALSE when
	   the data ends inside the padding, as without streaming. The encoding is then the same for every chunk
	   size, and the same as without streaming.
	   (This block keeps the line count of the code it replaced: the assertions after it keep their line
	   numbers in builds without ASN1SCC_STREAMING.) */
	if (pBitStrm->pushDataPrm != NULL || pBitStrm->fetchDataPrm != NULL || pBitStrm->chunkBase != 0)
		return Acn_AlignToNextFromOrigin(pBitStrm, bEncode, NO_OF_BITS_IN_INT16);
#endif
	pBitStrm->currentByte = ((pBitStrm->currentByte + (NO_OF_BYTES_IN_INT16 - 1)) / NO_OF_BYTES_IN_INT16) * NO_OF_BYTES_IN_INT16;

	if (bEncode) {
		bitstream_push_data_if_required(pBitStrm);
		CHECK_BIT_STREAM(pBitStrm);
	}
	else
		bitstream_fetch_data_if_required(pBitStrm);

	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}
flag Acn_AlignToNextFromOrigin(BitStream* pBitStrm, flag bEncode, int nAlignmentBits)
{
	/* Issue 307: the boundary counts from alignOrigin (the first bit of --acn-v2 CONTAINING contents, modulo 32, as
	   legacy, which encodes them in a stream of their own); in a streaming build from the start of the message
	   (chunkBase). An encoder refuses padding that does not fit (overflow set, no move) and writes no bit (the buffer
	   is zeroed); with a push / fetch callback the padding passes the chunk ends byte by byte. Result: the new
	   position is inside the stream. (Line count kept: later assertions keep their line numbers in builds without
	   ASN1SCC_STREAMING.) */
	long nPos = pBitStrm->currentByte * 8L + pBitStrm->currentBit;
	long nRel = ((nPos - pBitStrm->alignOrigin) % nAlignmentBits + nAlignmentBits) % nAlignmentBits;
	long nPad = (nAlignmentBits - nRel) % nAlignmentBits;
#ifdef ASN1SCC_STREAMING
	nRel = ((nPos + (long)(pBitStrm->chunkBase % 4) * 8L - pBitStrm->alignOrigin) % nAlignmentBits + nAlignmentBits) % nAlignmentBits; nPad = (nAlignmentBits - nRel) % nAlignmentBits;
#endif
	if (bEncode && BITSTREAM_SHORT_BITS(pBitStrm, nPad)) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}
#ifdef ASN1SCC_STREAMING
	if (bEncode ? pBitStrm->pushDataPrm != NULL : pBitStrm->fetchDataPrm != NULL) {
		while (nPad >= NO_OF_BITS_IN_BYTE - pBitStrm->currentBit) {
			nPad -= NO_OF_BITS_IN_BYTE - pBitStrm->currentBit;
			pBitStrm->currentBit = 0;
			pBitStrm->currentByte++;
			if (bEncode)
				bitstream_push_data_if_required(pBitStrm);
			else
				bitstream_fetch_data_if_required(pBitStrm);
		}
		pBitStrm->currentBit += (int)nPad;
		return bEncode || pBitStrm->currentByte * 8L + pBitStrm->currentBit <= pBitStrm->count * 8L;
	}
#endif
	nPos += nPad;
	pBitStrm->currentByte = nPos / 8;
	pBitStrm->currentBit = (int)(nPos % 8);
	if (bEncode) {
		CHECK_BIT_STREAM(pBitStrm);
	}
	return nPos <= pBitStrm->count * 8;
}
flag Acn_AlignToNextDWord(BitStream* pBitStrm, flag bEncode)
{
	if (pBitStrm->alignOrigin != 0)
		return Acn_AlignToNextFromOrigin(pBitStrm, bEncode, NO_OF_BITS_IN_INT32);
	if (bEncode && BITSTREAM_SHORT_BITS(pBitStrm, (NO_OF_BITS_IN_INT32 -
			(NO_OF_BITS_IN_BYTE * (pBitStrm->currentByte & (NO_OF_BYTES_IN_INT32 - 1)) + pBitStrm->currentBit))
			& (NO_OF_BITS_IN_INT32 - 1))) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}

	(void)Acn_AlignToNextByte(pBitStrm, bEncode);
#ifdef ASN1SCC_STREAMING
	/* With a push or fetch callback, or in a chunk after the first (chunkBase != 0, e.g. inside an --acn-v2
	   CONTAINING region decoded with its fetch suspended), the boundary counts from the start of the message,
	   not from the start of the current chunk: Acn_AlignToNextFromOrigin adds the octets of the chunks pushed or
	   fetched before this one and passes the padding byte by byte, pushing or fetching each chunk it fills or
	   reads to its end, so that the position never passes the end of the chunk buffer. A decoder gets FALSE when
	   the data ends inside the padding, as without streaming. The encoding is then the same for every chunk
	   size, and the same as without streaming.
	   (This block keeps the line count of the code it replaced: the assertions after it keep their line
	   numbers in builds without ASN1SCC_STREAMING.) */
	if (pBitStrm->pushDataPrm != NULL || pBitStrm->fetchDataPrm != NULL || pBitStrm->chunkBase != 0)
		return Acn_AlignToNextFromOrigin(pBitStrm, bEncode, NO_OF_BITS_IN_INT32);
#endif
	pBitStrm->currentByte = ((pBitStrm->currentByte + (NO_OF_BYTES_IN_INT32 - 1)) / NO_OF_BYTES_IN_INT32) * NO_OF_BYTES_IN_INT32;

	if (bEncode) {
		bitstream_push_data_if_required(pBitStrm);
		CHECK_BIT_STREAM(pBitStrm);
	}
	else
		bitstream_fetch_data_if_required(pBitStrm);

	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}

/*ACN Integer functions*/
void Acn_Enc_Int_PositiveInteger_ConstSize(BitStream* pBitStrm, asn1SccUint intVal, int encodedSizeInBits)
{
	int nBits = 0;
	if (encodedSizeInBits == 0)
		return;
	/* Get number of bits*/
	nBits = GetNumberOfBitsForNonNegativeInteger(intVal);
	/* put required zeros*/
	BitStream_AppendNBitZero(pBitStrm, encodedSizeInBits - nBits);
	/*Encode number */
	BitStream_EncodeNonNegativeInteger(pBitStrm, intVal);

	CHECK_BIT_STREAM(pBitStrm);
}
void Acn_Enc_Int_PositiveInteger_ConstSize_8(BitStream* pBitStrm, asn1SccUint intVal)
{
	BitStream_AppendByte0(pBitStrm, (byte)intVal);
	CHECK_BIT_STREAM(pBitStrm);
}

static void Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B(BitStream* pBitStrm,
	asn1SccUint intVal,
	int size)
{
	int i = 0;
	asn1SccUint tmp = intVal;
	asn1SccUint mask = 0xFF;
	mask <<= (size - 1) * 8;

	for (i = 0; i<size; i++) {
		byte ByteToEncode = (byte)((tmp & mask) >> ((size - i - 1) * 8));
		BitStream_AppendByte0(pBitStrm, ByteToEncode);
		mask >>= 8;
	}
	CHECK_BIT_STREAM(pBitStrm);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16(BitStream* pBitStrm, asn1SccUint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B(pBitStrm, intVal, 2);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32(BitStream* pBitStrm, asn1SccUint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B(pBitStrm, intVal, 4);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64(BitStream* pBitStrm, asn1SccUint intVal)
{
    // Avoid dead code warnings by conditionally compiling this part.
#if WORD_SIZE!=8
    int i;
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        BitStream_AppendByte0(pBitStrm, 0x0);
    }
#endif
	Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B(pBitStrm, intVal, WORD_SIZE);
}

static void Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N(BitStream* pBitStrm,
	asn1SccUint intVal,
	int size)
{
	int i = 0;
	asn1SccUint tmp = intVal;

	for (i = 0; i<size; i++) {
		byte ByteToEncode = (byte)tmp;
		BitStream_AppendByte0(pBitStrm, ByteToEncode);
		tmp >>= 8;
	}
	CHECK_BIT_STREAM(pBitStrm);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16(BitStream* pBitStrm, asn1SccUint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, intVal, 2);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32(BitStream* pBitStrm, asn1SccUint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, intVal, 4);
}

void Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64(BitStream* pBitStrm, asn1SccUint intVal)
{
    Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, intVal, WORD_SIZE);
    // Avoid dead code warnings by conditionally compiling this part.
#if WORD_SIZE!=8
    int i;
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        BitStream_AppendByte0(pBitStrm, 0x0);
    }
#endif
}


flag Acn_Dec_Int_PositiveInteger_ConstSize(BitStream* pBitStrm, asn1SccUint* pIntVal, int encodedSizeInBits)
{
	asn1SccUint tmp = 0;
	if (BitStream_DecodeNonNegativeInteger(pBitStrm, &tmp, encodedSizeInBits))
	{
		*pIntVal = tmp;
		return TRUE;
	}
	return FALSE;

}


flag Acn_Dec_Int_PositiveInteger_ConstSize_8(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	byte v = 0;
	if (!BitStream_ReadByte(pBitStrm, &v))
		return FALSE;
	*pIntVal = v;
	return TRUE;
}

static flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N(BitStream* pBitStrm,
	asn1SccUint* pIntVal,
	int SizeInBytes)
{
	int i;
	asn1SccUint ret = 0;

	*pIntVal = 0;

	for (i = 0; i<SizeInBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		ret <<= 8;
		ret |= b;
	}
	*pIntVal = ret;
	return TRUE;
}

flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	return Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N(pBitStrm, pIntVal, 2);
}

flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	return Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N(pBitStrm, pIntVal, 4);
}

flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes must be 0: a larger value does not fit in asn1SccUint */
    int i;
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        byte b = 0;
        if (!BitStream_ReadByte(pBitStrm, &b) || b != 0) {
            *pIntVal = 0;
            return FALSE;
        }
    }
#endif
	return Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N(pBitStrm, pIntVal, WORD_SIZE);
}

static flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N(BitStream* pBitStrm,
	asn1SccUint* pIntVal,
	int SizeInBytes)
{
	int i;
	asn1SccUint ret = 0;
	asn1SccUint tmp;

	*pIntVal = 0;

	for (i = 0; i<SizeInBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		tmp = b;
		tmp <<= i * 8;
		ret |= tmp;
	}
	*pIntVal = ret;
	return TRUE;

}

flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	return Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, pIntVal, 2);
}

flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	return Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, pIntVal, 4);
}

flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
#if WORD_SIZE!=8
    int i;
#endif
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, pIntVal, WORD_SIZE);
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes must be 0: a larger value does not fit in asn1SccUint */
    for (i = 0; ret && i < 8 - WORD_SIZE; i++) {
        byte b = 0;
        ret = BitStream_ReadByte(pBitStrm, &b) && b == 0;
    }
    if (!ret)
        *pIntVal = 0;
#endif
    return ret;
}




static void Encode_UnsignedInteger(BitStream* pBitStrm, asn1SccUint val, byte nBytes)
{
#if WORD_SIZE==8
#define MAX_BYTE_MASK 0xFF00000000000000ULL
#else
#define MAX_BYTE_MASK 0xFF000000U
#endif
	int i = 0;
	assert(nBytes <= 8);
	val <<= (WORD_SIZE * 8U - nBytes * 8U);
	for (i = 0; i<nBytes; i++) {
		byte ByteToEncode = (byte)((val & MAX_BYTE_MASK) >> ((WORD_SIZE - 1) * 8));
		BitStream_AppendByte0(pBitStrm, ByteToEncode);
		val <<= 8;
	}
}


void Acn_Enc_Int_PositiveInteger_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint intVal)
{
	asn1SccUint val = intVal;
	byte nBytes = (byte)GetLengthInBytesOfUInt(val);


	/* encode length */
	BitStream_AppendByte0(pBitStrm, nBytes);
	/* Encode integer data*/
	Encode_UnsignedInteger(pBitStrm, val, nBytes);


	CHECK_BIT_STREAM(pBitStrm);
}

flag Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	byte nBytes;
	int i;
	asn1SccUint v = 0;
	if (!BitStream_ReadByte(pBitStrm, &nBytes))
		return FALSE;
	if (nBytes > WORD_SIZE)
		return FALSE;
	for (i = 0; i<nBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		v = (v << 8) | b;
	}
	*pIntVal = v;
	return TRUE;
}


void Acn_Enc_Int_TwosComplement_ConstSize(BitStream* pBitStrm, asn1SccSint intVal, int encodedSizeInBits)
{
	if (intVal >= 0) {
		BitStream_AppendNBitZero(pBitStrm, encodedSizeInBits - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)intVal));
		BitStream_EncodeNonNegativeInteger(pBitStrm, (asn1SccUint)intVal);
	}
	else {
		BitStream_AppendNBitOne(pBitStrm, encodedSizeInBits - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)(-(intVal + 1))));
		BitStream_EncodeNonNegativeIntegerNeg(pBitStrm, (asn1SccUint)(-(intVal + 1)), 1);
	}
	CHECK_BIT_STREAM(pBitStrm);

}




void Acn_Enc_Int_TwosComplement_ConstSize_8(BitStream* pBitStrm, asn1SccSint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_8(pBitStrm, int2uint(intVal));
}

void Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16(BitStream* pBitStrm, asn1SccSint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16(pBitStrm, int2uint(intVal));
}

void Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32(BitStream* pBitStrm, asn1SccSint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, int2uint(intVal));
}

void Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64(BitStream* pBitStrm, asn1SccSint intVal)
{
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes are the sign extension of the value (0xFF for a negative value) */
    int i;
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        BitStream_AppendByte0(pBitStrm, intVal < 0 ? 0xFF : 0x00);
    }
    Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B(pBitStrm, int2uint(intVal), WORD_SIZE);
#else
    Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64(pBitStrm, int2uint(intVal));
#endif
}

void Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16(BitStream* pBitStrm, asn1SccSint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16(pBitStrm, int2uint(intVal));
}

void Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32(BitStream* pBitStrm, asn1SccSint intVal)
{
	Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32(pBitStrm, int2uint(intVal));
}

void Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64(BitStream* pBitStrm, asn1SccSint intVal)
{
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes are the sign extension of the value (0xFF for a negative value) */
    int i;
    Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, int2uint(intVal), WORD_SIZE);
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        BitStream_AppendByte0(pBitStrm, intVal < 0 ? 0xFF : 0x00);
    }
#else
	Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64(pBitStrm, int2uint(intVal));
#endif
}




flag Acn_Dec_Int_TwosComplement_ConstSize(BitStream* pBitStrm, asn1SccSint* pIntVal, int encodedSizeInBits)
{


	int i;
	flag valIsNegative = BitStream_PeekBit(pBitStrm);
	int nBytes = encodedSizeInBits / 8;
	int rstBits = encodedSizeInBits % 8;
	byte b = 0;
	asn1SccUint decoded = valIsNegative ? MAX_INT : 0;
	if (encodedSizeInBits < 1 || encodedSizeInBits > WORD_SIZE * 8)
		return FALSE;

	for (i = 0; i<nBytes; i++) {
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		decoded = (decoded << 8) | b;
	}

	if (rstBits>0)
	{
		if (!BitStream_ReadPartialByte(pBitStrm, &b, (byte)rstBits))
			return FALSE;
		decoded = (decoded << rstBits) | b;
	}
	*pIntVal = uint2int(decoded, WORD_SIZE);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_8(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, 1);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, 2);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, 4);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes must be the sign extension of the value: else it does not fit in asn1SccSint */
    byte ext[8 - WORD_SIZE];
    int i;
    *pIntVal = 0;
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        if (!BitStream_ReadByte(pBitStrm, &ext[i]))
            return FALSE;
    }
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N(pBitStrm, &tmp, WORD_SIZE))
		return FALSE;
	*pIntVal = uint2int(tmp, WORD_SIZE);
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        if (ext[i] != (*pIntVal < 0 ? 0xFF : 0x00)) {
            *pIntVal = 0;
            return FALSE;
        }
    }
	return TRUE;
#else
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, WORD_SIZE);
	return TRUE;
#endif
}

flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, 2);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, 4);
	return TRUE;
}

flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	asn1SccUint tmp = 0;
#if WORD_SIZE!=8
    /* the upper 8 - WORD_SIZE bytes must be the sign extension of the value: else it does not fit in asn1SccSint */
    int i;
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N(pBitStrm, &tmp, WORD_SIZE))
		return FALSE;
	*pIntVal = uint2int(tmp, WORD_SIZE);
    for (i = 0; i < 8 - WORD_SIZE; i++) {
        byte b = 0;
        if (!BitStream_ReadByte(pBitStrm, &b) || b != (*pIntVal < 0 ? 0xFF : 0x00)) {
            *pIntVal = 0;
            return FALSE;
        }
    }
	return TRUE;
#else
	if (!Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64(pBitStrm, &tmp))
		return FALSE;
	*pIntVal = uint2int(tmp, WORD_SIZE);
	return TRUE;
#endif
}




static asn1SccUint To_UInt(asn1SccSint intVal) {
	asn1SccUint ret = 0;
	if (intVal <0) {
		ret = (asn1SccUint)(-(intVal + 1));
		ret = ~ret;
	}
	else {
		ret = (asn1SccUint)intVal;
	}
	return ret;
}


void Acn_Enc_Int_TwosComplement_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccSint intVal)
{

	byte nBytes = (byte)GetLengthInBytesOfSInt(intVal);

	/* encode length */
	BitStream_AppendByte0(pBitStrm, nBytes);
	/* Encode integer data*/
	Encode_UnsignedInteger(pBitStrm, To_UInt(intVal), nBytes);


	CHECK_BIT_STREAM(pBitStrm);

}


flag Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccSint* pIntVal)
{

	byte nBytes;
	int i;
	asn1SccUint v = 0;
	flag isNegative = 0;
	if (!BitStream_ReadByte(pBitStrm, &nBytes))
		return FALSE;
	if (nBytes > WORD_SIZE)
		return FALSE;
	for (i = 0; i<nBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		if (i == 0 && (b & 0x80)>0) {
			v = MAX_INT;
			isNegative = 1;
		}

		v = (v << 8) | b;
	}
	if (isNegative) {
		*pIntVal = -((asn1SccSint)(~v)) - 1;
	}
	else {
		*pIntVal = (asn1SccSint)v;
	}
	return TRUE;

}


//return values is in nibbles
static int Acn_Get_Int_Size_BCD(asn1SccUint intVal)
{
	int ret = 1; /* 0 is one digit */
	while (intVal>9)
	{
		intVal /= 10;
		ret++;
	}
	return ret;
}




void Acn_Enc_Int_BCD_ConstSize(BitStream* pBitStrm, asn1SccUint intVal, int encodedSizeInNibbles)
{
	int i = 0;
	int totalNibbles = 0;
	char tmp[100];

	memset(tmp, 0x0, sizeof(tmp));


	while (intVal>0) {
		tmp[totalNibbles++] = (char)(intVal % 10);
		intVal /= 10;
	}
	assert(encodedSizeInNibbles >= totalNibbles);

	for (i = encodedSizeInNibbles - 1; i >= 0; i--) {
		BitStream_AppendPartialByte(pBitStrm, i < (int)sizeof(tmp) ? (byte)tmp[i] : 0, 4, 0);
	}

	CHECK_BIT_STREAM(pBitStrm);
}



flag Acn_Dec_Int_BCD_ConstSize(BitStream* pBitStrm, asn1SccUint* pIntVal, int encodedSizeInNibbles)
{
	byte digit;
	asn1SccUint ret = 0;
	if (encodedSizeInNibbles < 0) return FALSE;


	while (encodedSizeInNibbles>0)
	{
		if (!BitStream_ReadPartialByte(pBitStrm, &digit, 4))
			return FALSE;
		if (digit > 9 || ret > (MAX_INT - digit) / 10)
			return FALSE;

		ret *= 10;
		ret += digit;

		encodedSizeInNibbles--;
	}
	*pIntVal = ret;

	return TRUE;
}


void Acn_Enc_Int_BCD_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint intVal)
{
	int nNibbles = Acn_Get_Int_Size_BCD(intVal);
	/* encode length */
	BitStream_AppendByte0(pBitStrm, (byte)nNibbles);


	/* Encode Number */
	Acn_Enc_Int_BCD_ConstSize(pBitStrm, intVal, nNibbles);

	CHECK_BIT_STREAM(pBitStrm);
}

flag Acn_Dec_Int_BCD_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	byte nNibbles = 0;
	if (!BitStream_ReadByte(pBitStrm, &nNibbles))
		return FALSE;
	if (nNibbles > (WORD_SIZE == 8 ? 20 : 10))
		return FALSE;
	return Acn_Dec_Int_BCD_ConstSize(pBitStrm, pIntVal, nNibbles);
}



//encoding puts an 'F' at the end
void Acn_Enc_Int_BCD_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccUint intVal)
{

	int nNibbles = Acn_Get_Int_Size_BCD(intVal);

	/* Encode Number */
	Acn_Enc_Int_BCD_ConstSize(pBitStrm, intVal, nNibbles);

	BitStream_AppendPartialByte(pBitStrm, 0xF, 4, 0);

	CHECK_BIT_STREAM(pBitStrm);
}

flag Acn_Dec_Int_BCD_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	byte digit;
	asn1SccUint ret = 0;

	for (;;)
	{
		if (!BitStream_ReadPartialByte(pBitStrm, &digit, 4))
			return FALSE;
		if (digit == 0xF)
			break;
		if (digit > 9 || ret > (MAX_INT - digit) / 10)
			return FALSE;

		ret *= 10;
		ret += digit;

	}
	*pIntVal = ret;

	return TRUE;
}


void Acn_Enc_UInt_ASCII_ConstSize(BitStream* pBitStrm, asn1SccUint intVal, int encodedSizeInBytes)
{
	int i = 0;
	int totalNibbles = 0;
	char tmp[100];

	memset(tmp, 0x0, sizeof(tmp));


	while (intVal>0) {
		tmp[totalNibbles++] = (char)(intVal % 10);
		intVal /= 10;
	}
	assert(encodedSizeInBytes >= totalNibbles);

	for (i = encodedSizeInBytes - 1; i >= 0; i--) {
		BitStream_AppendByte0(pBitStrm, (byte)((i < (int)sizeof(tmp) ? tmp[i] : 0) + '0'));
	}

	CHECK_BIT_STREAM(pBitStrm);
}


void Acn_Enc_SInt_ASCII_ConstSize(BitStream* pBitStrm, asn1SccSint intVal, int encodedSizeInBytes)
{
	asn1SccUint absIntVal = intVal >= 0 ? (asn1SccUint)intVal : ((asn1SccUint)0 - (asn1SccUint)intVal);

	/* encode sign */
	BitStream_AppendByte0(pBitStrm, intVal >= 0 ? '+' : '-');
	encodedSizeInBytes--;



	Acn_Enc_UInt_ASCII_ConstSize(pBitStrm, absIntVal, encodedSizeInBytes);

}

flag Acn_Dec_UInt_ASCII_ConstSize(BitStream* pBitStrm, asn1SccUint* pIntVal, int encodedSizeInBytes)
{
	byte digit;
	asn1SccUint ret = 0;
	if (encodedSizeInBytes < 1) return FALSE;

	while (encodedSizeInBytes>0)
	{
		if (!BitStream_ReadByte(pBitStrm, &digit))
			return FALSE;
		if (digit < '0' || digit > '9') return FALSE;
		digit = (byte)((int)digit - '0');
		if (ret > (MAX_INT - digit) / 10) return FALSE;

		ret *= 10;
		ret += digit;

		encodedSizeInBytes--;
	}
	*pIntVal = ret;

	return TRUE;
}

flag Acn_Dec_SInt_ASCII_ConstSize(BitStream* pBitStrm, asn1SccSint* pIntVal, int encodedSizeInBytes)
{
	byte digit;
	asn1SccUint ret = 0;
	int sign = 1;
	if (encodedSizeInBytes < 2) return FALSE;

	if (!BitStream_ReadByte(pBitStrm, &digit))
		return FALSE;
	if (digit == '+')
		sign = 1;
	else if (digit == '-')
		sign = -1;
	else {
		return FALSE;
	}
	encodedSizeInBytes--;


	if (!Acn_Dec_UInt_ASCII_ConstSize(pBitStrm, &ret, encodedSizeInBytes)) {
		return false;
	}

	if (ret > (MAX_INT >> 1) + (sign < 0 ? (asn1SccUint)1 : 0)) return FALSE;
	*pIntVal = sign < 0 ? uint2int((asn1SccUint)0 - ret, WORD_SIZE) : (asn1SccSint)ret;
	return TRUE;

}


void getIntegerDigits(asn1SccUint intVal, byte digitsArray100[], byte* totalDigits);

void getIntegerDigits(asn1SccUint intVal, byte digitsArray100[], byte* totalDigits) {
	int i;
	*totalDigits = 0;
	byte reversedDigitsArray[100];
	memset(reversedDigitsArray, 0x0, 100);
	memset(digitsArray100, 0x0, 100);
	if (intVal > 0) {
		while (intVal > 0 && *totalDigits < 100) {
			reversedDigitsArray[*totalDigits] = '0' + (byte)(intVal % 10);
			(*totalDigits)++;
			intVal /= 10;
		}
		for (i = *totalDigits - 1; i >= 0; i--) {
			digitsArray100[(*totalDigits - 1) - i] = reversedDigitsArray[i];
		}
	}
	else {
		digitsArray100[0] = '0';
		*totalDigits = 1;
	}
}


void Acn_Enc_SInt_ASCII_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccSint intVal)
{
	byte digitsArray100[100];
	int i = 0;
	byte nChars;
	asn1SccUint absIntVal = intVal >= 0 ? (asn1SccUint)intVal : ((asn1SccUint)0 - (asn1SccUint)intVal);
	getIntegerDigits(absIntVal, digitsArray100, &nChars);

	/* encode length, plus 1 for sign */
	BitStream_AppendByte0(pBitStrm, nChars + 1);

	/* encode sign */
	BitStream_AppendByte0(pBitStrm, intVal >= 0 ? '+' : '-');

	/* encode digits */
	while (i < 100 && digitsArray100[i] != 0x0) {
		BitStream_AppendByte0(pBitStrm, digitsArray100[i]);
		i++;
	}

	CHECK_BIT_STREAM(pBitStrm);

}

void Acn_Enc_UInt_ASCII_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint intVal)
{
	byte digitsArray100[100];
	int i = 0;
	byte nChars;
	getIntegerDigits(intVal, digitsArray100, &nChars);

	/* encode length */
	BitStream_AppendByte0(pBitStrm, nChars);
	/* encode digits */
	while (i < 100 && digitsArray100[i] != 0x0) {
		BitStream_AppendByte0(pBitStrm, digitsArray100[i]);
		i++;
	}

	CHECK_BIT_STREAM(pBitStrm);

}


flag Acn_Dec_UInt_ASCII_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccUint* pIntVal)
{
	byte nChars = 0;
	if (BitStream_ReadByte(pBitStrm, &nChars))
		return Acn_Dec_UInt_ASCII_ConstSize(pBitStrm, pIntVal, nChars);

	return FALSE;
}

flag Acn_Dec_SInt_ASCII_VarSize_LengthEmbedded(BitStream* pBitStrm, asn1SccSint* pIntVal)
{
	byte nChars = 0;
	if (BitStream_ReadByte(pBitStrm, &nChars))
		return Acn_Dec_SInt_ASCII_ConstSize(pBitStrm, pIntVal, nChars);

	return FALSE;
}



void Acn_Enc_UInt_ASCII_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccUint intVal, const byte null_characters[], size_t null_characters_size)
{
	byte digitsArray100[100];
	byte nChars;
	size_t i = 0;
	getIntegerDigits(intVal, digitsArray100, &nChars);
	while (i < 100 && digitsArray100[i] != 0x0) {
		BitStream_AppendByte0(pBitStrm, digitsArray100[i]);
		i++;
	}
	for (i = 0; i<null_characters_size; i++)
		BitStream_AppendByte0(pBitStrm, null_characters[i]);
	CHECK_BIT_STREAM(pBitStrm);
}

void Acn_Enc_SInt_ASCII_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccSint intVal, const byte null_characters[], size_t null_characters_size)
{
	asn1SccUint absValue = intVal >= 0 ? (asn1SccUint)intVal : ((asn1SccUint)0 - (asn1SccUint)intVal);
	BitStream_AppendByte0(pBitStrm, intVal >= 0 ? '+' : '-');

	Acn_Enc_UInt_ASCII_VarSize_NullTerminated(pBitStrm, absValue, null_characters, null_characters_size);
}


flag Acn_Dec_UInt_ASCII_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccUint* pIntVal, const byte null_characters[], size_t null_characters_size)
{
	byte digit;
	asn1SccUint ret = 0;
	byte tmp[10];
	size_t sz = null_characters_size;
	if (sz == 0 || sz > sizeof(tmp) || null_characters == NULL) return FALSE;
	memset(tmp, 0x0, 10);

	//read null_character_size characters into the tmp buffer
	for (int j = 0; j < (int)sz; j++) {
		if (!BitStream_ReadByte(pBitStrm, &(tmp[j])))
			return FALSE;
	}

	while (memcmp(null_characters, tmp, sz) != 0) {
		digit = tmp[0];
		if (digit < '0' || digit > '9') return FALSE;
		for (int j = 0; j < (int)sz - 1; j++)
			tmp[j] = tmp[j + 1];
		if (!BitStream_ReadByte(pBitStrm, &(tmp[sz - 1])))
			return FALSE;

		digit = (byte)((int)digit - '0');
		if (ret > (MAX_INT - digit) / 10) return FALSE;

		ret *= 10;
		ret += digit;
	}

	*pIntVal = ret;

	return TRUE;
}


flag Acn_Dec_SInt_ASCII_VarSize_NullTerminated(BitStream* pBitStrm, asn1SccSint* pIntVal, const byte null_characters[], size_t null_characters_size)
{
	byte digit;
	asn1SccUint ret = 0;
	flag isNegative = FALSE;

	if (!BitStream_ReadByte(pBitStrm, &digit))
		return FALSE;
	if (digit != '-' && digit != '+') return FALSE;
	if (digit == '-')
		isNegative = TRUE;

	if (!Acn_Dec_UInt_ASCII_VarSize_NullTerminated(pBitStrm, &ret, null_characters, null_characters_size))
		return false;

	if (ret > (MAX_INT >> 1) + (isNegative ? (asn1SccUint)1 : 0)) return FALSE;
	*pIntVal = isNegative ? uint2int((asn1SccUint)0 - ret, WORD_SIZE) : (asn1SccSint)ret;
	return TRUE;
}





/* Boolean Decode */

/**
 * Reads nBitsToRead bits from the BitStream and compares them with the bitPattern to determine the boolean value.
 * If the read bits match the bitPattern, the function returns TRUE and sets the pBoolValue to TRUE.
 * If the read bits do not match the bitPattern, the function returns TRUE but sets the pBoolValue to FALSE.
 * If the are not enough bits in the BitStream to read nBitsToRead, the function returns FALSE.
 * 
 * @param pBitStrm The BitStream from which to read the bits.
 * @param bitPattern The pattern to compare the read bits with.
 * @param nBitsToRead The number of bits to read from the BitStream.
 * @param pBoolValue A pointer to the variable where the decoded boolean value will be stored.
 */

flag BitStream_ReadBitPattern(BitStream* pBitStrm, const byte* bitPattern, int nBitsToRead, flag* pBoolValue)
{
	int nBytesToRead = nBitsToRead / 8;
	int nRemainingBitsToRead = nBitsToRead % 8;
	byte curByte;
	int i = 0;

	*pBoolValue = TRUE;
	for (i = 0; i<nBytesToRead; i++) {
		if (!BitStream_ReadByte(pBitStrm, &curByte))
			return FALSE;
        *pBoolValue = *pBoolValue && (curByte == bitPattern[i]);
	}

	if (nRemainingBitsToRead > 0) {
		if (!BitStream_ReadPartialByte(pBitStrm, &curByte, (byte)nRemainingBitsToRead))
			return FALSE;
        *pBoolValue = *pBoolValue && (curByte == bitPattern[nBytesToRead] >> (8 - nRemainingBitsToRead));
	}

	return TRUE;
}

flag BitStream_ReadBitPattern_ignore_value(BitStream* pBitStrm, int nBitsToRead)
{
	int nBytesToRead = nBitsToRead / 8;
	int nRemainingBitsToRead = nBitsToRead % 8;
	byte curByte;
	int i = 0;

	for (i = 0; i<nBytesToRead; i++) {
		if (!BitStream_ReadByte(pBitStrm, &curByte))
			return FALSE;
	}

	if (nRemainingBitsToRead > 0) {
		if (!BitStream_ReadPartialByte(pBitStrm, &curByte, (byte)nRemainingBitsToRead))
			return FALSE;
	}

	return TRUE;

}

/**
 * Decodes a boolean value from a BitStream using the ACN encoding when both true and false bit patterns are provided.
 * The function reads nBitsToRead bits from the BitStream and compares them with the truePattern and falsePattern to determine the boolean value.
 * If the read bits match the truePattern, the function returns TRUE and sets the pBoolValue to TRUE.
 * If the read bits match the falsePattern, the function returns TRUE and sets the pBoolValue to FALSE.
 * If the read bits do not match either pattern, the function returns FALSE and sets the pBoolValue to FALSE.
 *
 * @param pBitStrm The BitStream from which to decode the boolean value.
 * @param truePattern The pattern representing the true value in the ACN encoding.
 * @param falsePattern The pattern representing the false value in the ACN encoding.
 * @param nBitsToRead The number of bits to read from the BitStream.
 * @param pBoolValue A pointer to the variable where the decoded boolean value will be stored.
 * @return Returns TRUE if the boolean value was successfully decoded, FALSE otherwise.
 */
flag BitStream_DecodeTrueFalseBoolean(BitStream* pBitStrm, const byte* truePattern, const byte* falsePattern, int nBitsToRead, flag* pBoolValue) 
{
	int nBytesToRead = nBitsToRead / 8;
	int nRemainingBitsToRead = nBitsToRead % 8;
	byte curByte;
	int i = 0;
    flag isTrue = TRUE;
    flag isFalse = TRUE;

	for (i = 0; i<nBytesToRead; i++) {
		if (!BitStream_ReadByte(pBitStrm, &curByte))
			return FALSE;
        isTrue = isTrue && (curByte == truePattern[i]);
        isFalse = isFalse && (curByte == falsePattern[i]);
	}

	if (nRemainingBitsToRead > 0) {
		if (!BitStream_ReadPartialByte(pBitStrm, &curByte, (byte)nRemainingBitsToRead))
			return FALSE;
        isTrue = isTrue && (curByte == truePattern[nBytesToRead] >> (8 - nRemainingBitsToRead));
        isFalse = isFalse && (curByte == falsePattern[nBytesToRead] >> (8 - nRemainingBitsToRead));
	}
    
    if (isTrue) {
        *pBoolValue = TRUE;
        return TRUE;
    } else if (isFalse) {
        *pBoolValue = FALSE;
        return TRUE;
    } else {
        *pBoolValue = FALSE;
        return FALSE;
    }
}


/*ASN1SCC_REAL_BEGIN*/
/*Real encoding functions*/
typedef union _float_tag
{
	float f;
	byte b[sizeof(float)];
} _float;

typedef union _double_tag
{
	double f;
	byte b[sizeof(double)];
} _double;


#define Acn_enc_real_big_endian(type)       \
    int i;                      \
    _##type dat1;               \
    dat1.f = (type)realValue;   \
    if (!RequiresReverse()) {   \
        for(i=0;i<(int)sizeof(dat1);i++)        \
            BitStream_AppendByte0(pBitStrm,dat1.b[i]);  \
    } else {    \
        for(i=(int)(sizeof(dat1)-1);i>=0;i--)   \
            BitStream_AppendByte0(pBitStrm,dat1.b[i]);  \
    }   \


#define Acn_dec_real_big_endian(type)   \
    int i;                  \
    _##type dat1;           \
    dat1.f=0.0;             \
    if (!RequiresReverse()) {       \
        for(i=0;i<(int)sizeof(dat1);i++) {  \
            if (!BitStream_ReadByte(pBitStrm, &dat1.b[i]))  \
                return FALSE;       \
        }                           \
    } else {                        \
        for(i=(int)(sizeof(dat1)-1);i>=0;i--) {         \
            if (!BitStream_ReadByte(pBitStrm, &dat1.b[i]))      \
                return FALSE;           \
        }       \
    }       \
    *pRealValue = dat1.f;   \
    return TRUE;            \


void Acn_Enc_Real_IEEE754_32_big_endian(BitStream* pBitStrm, asn1Real realValue)
{
	Acn_enc_real_big_endian(float)
}

flag Acn_Dec_Real_IEEE754_32_big_endian(BitStream* pBitStrm, asn1Real* pRealValue)
{
	Acn_dec_real_big_endian(float)
}

flag Acn_Dec_Real_IEEE754_32_big_endian_fp32(BitStream* pBitStrm, float* pRealValue)
{
	Acn_dec_real_big_endian(float)
}


void Acn_Enc_Real_IEEE754_64_big_endian(BitStream* pBitStrm, asn1Real realValue)
{
	Acn_enc_real_big_endian(double)
}

flag Acn_Dec_Real_IEEE754_64_big_endian(BitStream* pBitStrm, asn1Real* pRealValue)
{
	Acn_dec_real_big_endian(double)
}




#define Acn_enc_real_little_endian(type)        \
    int i;                      \
    _##type dat1;               \
    dat1.f = (type)realValue;   \
    if (RequiresReverse()) {    \
        for(i=0;i<(int)sizeof(dat1);i++)        \
            BitStream_AppendByte0(pBitStrm,dat1.b[i]);  \
    } else {    \
        for(i=(int)(sizeof(dat1)-1);i>=0;i--)   \
            BitStream_AppendByte0(pBitStrm,dat1.b[i]);  \
    }   \


#define Acn_dec_real_little_endian(type)    \
    int i;                  \
    _##type dat1;           \
    dat1.f=0.0;             \
    if (RequiresReverse()) {        \
        for(i=0;i<(int)sizeof(dat1);i++) {  \
            if (!BitStream_ReadByte(pBitStrm, &dat1.b[i]))  \
                return FALSE;       \
        }                           \
    } else {                        \
        for(i=(int)(sizeof(dat1)-1);i>=0;i--) {         \
            if (!BitStream_ReadByte(pBitStrm, &dat1.b[i]))      \
                return FALSE;           \
        }       \
    }       \
    *pRealValue = dat1.f;   \
    return TRUE;            \


void Acn_Enc_Real_IEEE754_32_little_endian(BitStream* pBitStrm, asn1Real realValue)
{
	Acn_enc_real_little_endian(float)
}

flag Acn_Dec_Real_IEEE754_32_little_endian(BitStream* pBitStrm, asn1Real* pRealValue)
{
	Acn_dec_real_little_endian(float)
}

flag Acn_Dec_Real_IEEE754_32_little_endian_fp32(BitStream* pBitStrm, float* pRealValue)
{
	Acn_dec_real_little_endian(float)
}

void Acn_Enc_Real_IEEE754_64_little_endian(BitStream* pBitStrm, asn1Real realValue)
{
	Acn_enc_real_little_endian(double)
}

flag Acn_Dec_Real_IEEE754_64_little_endian(BitStream* pBitStrm, asn1Real* pRealValue)
{
	Acn_dec_real_little_endian(double)
}


/*
REAL encoded as scaled integer.
The REAL range [a, b] is mapped linearly onto the integer range [intMin, intMax]:
    encoded = round((realValue - low) / scale) + intMin        (round half away from zero)
    real    = low + (encoded - intMin) * scale
where low = a and scale = (b - a) / (intMax - intMin) are computed by the compiler.
Rounding is implemented without math.h so that the ACN unit stays libm-free.
Out-of-range and NaN inputs are clamped to the integer range (constraint validity
is checked separately by the generated IsConstraintValid functions).
*/

asn1SccUint Acn_Real2ScaledUInt(asn1Real realValue, asn1Real low, asn1Real scale, asn1SccUint uintMax)
{
	asn1Real x = (realValue - low) / scale;
	if (!(x > 0.0))	/* covers x <= 0 and NaN */
		return 0;
	x += 0.5;	/* trunc(x + 0.5) == round half away from zero, for x > 0 */
	if (x >= (asn1Real)uintMax)
		return uintMax;
	return (asn1SccUint)x;
}

asn1SccSint Acn_Real2ScaledSInt(asn1Real realValue, asn1Real low, asn1Real scale, asn1SccSint intMin, asn1SccSint intMax)
{
	asn1SccUint range = int2uint(intMax) - int2uint(intMin);	/* modular arithmetic: exact */
	asn1SccUint delta = Acn_Real2ScaledUInt(realValue, low, scale, range);
	return uint2int(int2uint(intMin) + delta, WORD_SIZE);
}

asn1Real Acn_ScaledUInt2Real(asn1SccUint intVal, asn1Real low, asn1Real scale)
{
	return low + (asn1Real)intVal * scale;
}

asn1Real Acn_ScaledSInt2Real(asn1SccSint intVal, asn1Real low, asn1Real scale, asn1SccSint intMin)
{
	asn1SccUint delta = int2uint(intVal) - int2uint(intMin);	/* modular arithmetic: exact */
	return low + (asn1Real)delta * scale;
}
/*ASN1SCC_REAL_END*/


/* String functions*/
void Acn_Enc_String_Ascii_FixSize(BitStream* pBitStrm, asn1SccSint max, const char* strVal)
{
	asn1SccSint i = 0;
	while (i<max) {
		BitStream_AppendByte(pBitStrm, strVal[i], FALSE);
		i++;
	}
}

static asn1SccSint Acn_Enc_String_Ascii_private(BitStream* pBitStrm,
	asn1SccSint max,
	const char* strVal)
{
	asn1SccSint i = 0;
	while ((i < max) && (strVal[i] != '\0')) {
		BitStream_AppendByte(pBitStrm, strVal[i], FALSE);
		i++;
	}
	return i;
}

void Acn_Enc_String_Ascii_Null_Terminated(BitStream* pBitStrm, asn1SccSint max, char null_character, const char* strVal)
{
	Acn_Enc_String_Ascii_private(pBitStrm, max, strVal);
	BitStream_AppendByte(pBitStrm, null_character, FALSE);
}

void Acn_Enc_String_Ascii_Null_Terminated_mult(BitStream* pBitStrm, asn1SccSint max, const byte null_character[], size_t null_character_size, const char* strVal) {
	size_t i = 0;
	Acn_Enc_String_Ascii_private(pBitStrm, max, strVal);
	for (i = 0; i<null_character_size; i++) {
		BitStream_AppendByte(pBitStrm, null_character[i], FALSE);
	}
}


void Acn_Enc_String_Ascii_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, const char* strVal)
{
	Acn_Enc_String_Ascii_private(pBitStrm, max, strVal);
}

void Acn_Enc_String_Ascii_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint min, const char* strVal)
{
	int strLen = (int)Asn1Scc_StringLengthUpTo(strVal, (size_t)max);
	BitStream_EncodeConstraintWholeNumber(pBitStrm, strLen <= max ? strLen : max, min, max);
	Acn_Enc_String_Ascii_private(pBitStrm, max, strVal);
}

void Acn_Enc_String_CharIndex_FixSize(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, const char* strVal)
{
	asn1SccSint i = 0;
	while (i<max) {
		int charIndex = GetCharIndex(strVal[i], allowedCharSet, charSetSize);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, charIndex, 0, charSetSize - 1);
		i++;
	}
}

static asn1SccSint Acn_Enc_String_CharIndex_private(BitStream* pBitStrm,
	asn1SccSint max,
	byte allowedCharSet[],
	int charSetSize,
	const char* strVal)
{
	asn1SccSint i = 0;
	while ((i < max) && (strVal[i] != '\0') ) {
		int charIndex = GetCharIndex(strVal[i], allowedCharSet, charSetSize);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, charIndex, 0, charSetSize - 1);
		i++;
	}
	return i;
}


void Acn_Enc_String_CharIndex_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, const char* strVal)
{
	Acn_Enc_String_CharIndex_private(pBitStrm, max, allowedCharSet, charSetSize, strVal);
}

void Acn_Enc_String_CharIndex_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, asn1SccSint min, const char* strVal)
{
	int strLen = (int)Asn1Scc_StringLengthUpTo(strVal, (size_t)max);
	BitStream_EncodeConstraintWholeNumber(pBitStrm, strLen <= max ? strLen : max, min, max);
	Acn_Enc_String_CharIndex_private(pBitStrm, max, allowedCharSet, charSetSize, strVal);
}


void Acn_Enc_IA5String_CharIndex_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, const char* strVal)
{
	static byte allowedCharSet[] = {
		0x00,0x01,0x02,0x03,0x04,0x05,0x06,0x07,0x08,0x09,0x0A,0x0B,0x0C,0x0D,0x0E,0x0F,
		0x10,0x11,0x12,0x13,0x14,0x15,0x16,0x17,0x18,0x19,0x1A,0x1B,0x1C,0x1D,0x1E,0x1F,
		0x20,0x21,0x22,0x23,0x24,0x25,0x26,0x27,0x28,0x29,0x2A,0x2B,0x2C,0x2D,0x2E,0x2F,
		0x30,0x31,0x32,0x33,0x34,0x35,0x36,0x37,0x38,0x39,0x3A,0x3B,0x3C,0x3D,0x3E,0x3F,
		0x40,0x41,0x42,0x43,0x44,0x45,0x46,0x47,0x48,0x49,0x4A,0x4B,0x4C,0x4D,0x4E,0x4F,
		0x50,0x51,0x52,0x53,0x54,0x55,0x56,0x57,0x58,0x59,0x5A,0x5B,0x5C,0x5D,0x5E,0x5F,
		0x60,0x61,0x62,0x63,0x64,0x65,0x66,0x67,0x68,0x69,0x6A,0x6B,0x6C,0x6D,0x6E,0x6F,
		0x70,0x71,0x72,0x73,0x74,0x75,0x76,0x77,0x78,0x79,0x7A,0x7B,0x7C,0x7D,0x7E,0x7F
	};

	Acn_Enc_String_CharIndex_private(pBitStrm, max, allowedCharSet, 128, strVal);
}

void Acn_Enc_IA5String_CharIndex_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint min, const char* strVal)
{
	static byte allowedCharSet[] = {
		0x00,0x01,0x02,0x03,0x04,0x05,0x06,0x07,0x08,0x09,0x0A,0x0B,0x0C,0x0D,0x0E,0x0F,
		0x10,0x11,0x12,0x13,0x14,0x15,0x16,0x17,0x18,0x19,0x1A,0x1B,0x1C,0x1D,0x1E,0x1F,
		0x20,0x21,0x22,0x23,0x24,0x25,0x26,0x27,0x28,0x29,0x2A,0x2B,0x2C,0x2D,0x2E,0x2F,
		0x30,0x31,0x32,0x33,0x34,0x35,0x36,0x37,0x38,0x39,0x3A,0x3B,0x3C,0x3D,0x3E,0x3F,
		0x40,0x41,0x42,0x43,0x44,0x45,0x46,0x47,0x48,0x49,0x4A,0x4B,0x4C,0x4D,0x4E,0x4F,
		0x50,0x51,0x52,0x53,0x54,0x55,0x56,0x57,0x58,0x59,0x5A,0x5B,0x5C,0x5D,0x5E,0x5F,
		0x60,0x61,0x62,0x63,0x64,0x65,0x66,0x67,0x68,0x69,0x6A,0x6B,0x6C,0x6D,0x6E,0x6F,
		0x70,0x71,0x72,0x73,0x74,0x75,0x76,0x77,0x78,0x79,0x7A,0x7B,0x7C,0x7D,0x7E,0x7F
	};

	int strLen = (int)Asn1Scc_StringLengthUpTo(strVal, (size_t)max);
	BitStream_EncodeConstraintWholeNumber(pBitStrm, strLen <= max ? strLen : max, min, max);
	Acn_Enc_String_CharIndex_private(pBitStrm, max, allowedCharSet, 128, strVal);
}


static flag Acn_Dec_String_Ascii_private(BitStream* pBitStrm,
	asn1SccSint max,
	asn1SccSint charactersToDecode,
	char* strVal)
{
	asn1SccSint i = 0;
	byte decodedCharacter;
	if (max < 0 || charactersToDecode < 0 || charactersToDecode > max) return FALSE;
	memset(strVal, 0x0, (size_t)max + 1);
	while (i<charactersToDecode) {
		if (!BitStream_ReadByte(pBitStrm, &decodedCharacter))
			return FALSE;
		strVal[i] = decodedCharacter;
		i++;
	}
	return TRUE;
}


flag Acn_Dec_String_Ascii_FixSize(BitStream* pBitStrm, asn1SccSint max, char* strVal)
{
	return Acn_Dec_String_Ascii_private(pBitStrm, max, max, strVal);
}



flag Acn_Dec_String_Ascii_Null_Terminated(BitStream* pBitStrm, asn1SccSint max, char null_character, char* strVal)
{
	asn1SccSint i = 0;
	byte decodedCharacter;
	if (max < 0) return FALSE;
	memset(strVal, 0x0, (size_t)max + 1);
	while (i <= max) {
		if (!BitStream_ReadByte(pBitStrm, &decodedCharacter))
			return FALSE;
		if (decodedCharacter != (byte)null_character) {
			if (i == max) return FALSE;
			strVal[i] = decodedCharacter;
			i++;
		}
		else {
			strVal[i] = 0x0;
			return TRUE;
		}
	}

	return FALSE;

}

flag Acn_Dec_String_Ascii_Null_Terminated_mult(BitStream* pBitStrm, asn1SccSint max, const byte null_character[], size_t null_character_size, char* strVal)
{
	byte tmp[10];
	size_t sz = null_character_size;
	if (max < 0 || sz == 0 || sz > sizeof(tmp) || null_character == NULL) return FALSE;
	memset(tmp, 0x0, 10);
	memset(strVal, 0x0, (size_t)max + 1);
	//read null_character_size characters into the tmp buffer
	for (int j = 0; j < (int)sz; j++) {
		if (!BitStream_ReadByte(pBitStrm, &(tmp[j])))
			return FALSE;
	}

	asn1SccSint i = 0;
	while (memcmp(null_character, tmp, sz) != 0) {
		if (i == max) return FALSE;
		strVal[i] = tmp[0];
		i++;
		for (int j = 0; j < (int)sz - 1; j++)
			tmp[j] = tmp[j + 1];
		if (!BitStream_ReadByte(pBitStrm, &(tmp[sz - 1])))
			return FALSE;
	}

	strVal[i] = 0x0;
	return memcmp(null_character, tmp, sz) == 0;

}


flag Acn_Dec_String_Ascii_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint extSizeDeterminantFld, char* strVal)
{
	return Acn_Dec_String_Ascii_private(pBitStrm, max, extSizeDeterminantFld, strVal);
}

flag Acn_Dec_String_Ascii_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint min, char* strVal)
{
	asn1SccSint nCount;
	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nCount, min, max))
		return FALSE;

	return Acn_Dec_String_Ascii_private(pBitStrm, max, nCount <= max ? nCount : max, strVal);

}

static flag Acn_Dec_String_CharIndex_private(BitStream* pBitStrm,
	asn1SccSint max,
	asn1SccSint charactersToDecode,
	const byte allowedCharSet[],
	int charSetSize,
	char* strVal)
{
	asn1SccSint i = 0;
	if (max < 0 || charactersToDecode < 0 || charactersToDecode > max || charSetSize < 1) return FALSE;
	memset(strVal, 0x0, (size_t)max + 1);
	while (i<charactersToDecode) {
		asn1SccSint charIndex = 0;
		if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &charIndex, 0, charSetSize - 1))
			return FALSE;
		if (charIndex < 0 || charIndex >= charSetSize)
			return FALSE;
		strVal[i] = allowedCharSet[charIndex];
		i++;
	}
	return TRUE;
}


flag Acn_Dec_String_CharIndex_FixSize(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, char* strVal)
{
	return Acn_Dec_String_CharIndex_private(pBitStrm, max, max, allowedCharSet, charSetSize, strVal);
}

flag Acn_Dec_String_CharIndex_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, asn1SccSint extSizeDeterminantFld, char* strVal)
{
	return Acn_Dec_String_CharIndex_private(pBitStrm, max, extSizeDeterminantFld, allowedCharSet, charSetSize, strVal);
}

flag Acn_Dec_String_CharIndex_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, byte allowedCharSet[], int charSetSize, asn1SccSint min, char* strVal)
{
	asn1SccSint nCount;
	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nCount, min, max))
		return FALSE;
	return Acn_Dec_String_CharIndex_private(pBitStrm, max, nCount <= max ? nCount : max, allowedCharSet, charSetSize, strVal);
}




flag Acn_Dec_IA5String_CharIndex_External_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint extSizeDeterminantFld, char* strVal)
{
	static byte allowedCharSet[] = { 0x00,0x01,0x02,0x03,0x04,0x05,0x06,0x07,0x08,0x09,
		0x0A,0x0B,0x0C,0x0D,0x0E,0x0F,0x10,0x11,0x12,0x13,
		0x14,0x15,0x16,0x17,0x18,0x19,0x1A,0x1B,0x1C,0x1D,
		0x1E,0x1F,0x20,0x21,0x22,0x23,0x24,0x25,0x26,0x27,
		0x28,0x29,0x2A,0x2B,0x2C,0x2D,0x2E,0x2F,0x30,0x31,
		0x32,0x33,0x34,0x35,0x36,0x37,0x38,0x39,0x3A,0x3B,
		0x3C,0x3D,0x3E,0x3F,0x40,0x41,0x42,0x43,0x44,0x45,
		0x46,0x47,0x48,0x49,0x4A,0x4B,0x4C,0x4D,0x4E,0x4F,
		0x50,0x51,0x52,0x53,0x54,0x55,0x56,0x57,0x58,0x59,
		0x5A,0x5B,0x5C,0x5D,0x5E,0x5F,0x60,0x61,0x62,0x63,
		0x64,0x65,0x66,0x67,0x68,0x69,0x6A,0x6B,0x6C,0x6D,
		0x6E,0x6F,0x70,0x71,0x72,0x73,0x74,0x75,0x76,0x77,
		0x78,0x79,0x7A,0x7B,0x7C,0x7D,0x7E,0x7F };
	return Acn_Dec_String_CharIndex_private(pBitStrm, max, extSizeDeterminantFld, allowedCharSet, 128, strVal);
}

flag Acn_Dec_IA5String_CharIndex_Internal_Field_Determinant(BitStream* pBitStrm, asn1SccSint max, asn1SccSint min, char* strVal)
{
	asn1SccSint nCount;
	static byte allowedCharSet[] = { 0x00,0x01,0x02,0x03,0x04,0x05,0x06,0x07,0x08,0x09,
		0x0A,0x0B,0x0C,0x0D,0x0E,0x0F,0x10,0x11,0x12,0x13,
		0x14,0x15,0x16,0x17,0x18,0x19,0x1A,0x1B,0x1C,0x1D,
		0x1E,0x1F,0x20,0x21,0x22,0x23,0x24,0x25,0x26,0x27,
		0x28,0x29,0x2A,0x2B,0x2C,0x2D,0x2E,0x2F,0x30,0x31,
		0x32,0x33,0x34,0x35,0x36,0x37,0x38,0x39,0x3A,0x3B,
		0x3C,0x3D,0x3E,0x3F,0x40,0x41,0x42,0x43,0x44,0x45,
		0x46,0x47,0x48,0x49,0x4A,0x4B,0x4C,0x4D,0x4E,0x4F,
		0x50,0x51,0x52,0x53,0x54,0x55,0x56,0x57,0x58,0x59,
		0x5A,0x5B,0x5C,0x5D,0x5E,0x5F,0x60,0x61,0x62,0x63,
		0x64,0x65,0x66,0x67,0x68,0x69,0x6A,0x6B,0x6C,0x6D,
		0x6E,0x6F,0x70,0x71,0x72,0x73,0x74,0x75,0x76,0x77,
		0x78,0x79,0x7A,0x7B,0x7C,0x7D,0x7E,0x7F };
	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nCount, min, max))
		return FALSE;
	return Acn_Dec_String_CharIndex_private(pBitStrm, max, nCount <= max ? nCount : max, allowedCharSet, 128, strVal);
}






/* Length Determinant functions*/
void Acn_Enc_Length(BitStream* pBitStrm, asn1SccUint lengthValue, int lengthSizeInBits)
{
	/* encode length */
	Acn_Enc_Int_PositiveInteger_ConstSize(pBitStrm, lengthValue, lengthSizeInBits);
}

flag Acn_Dec_Length(BitStream* pBitStrm, asn1SccUint* pLengthValue, int lengthSizeInBits)
{
	return Acn_Dec_Int_PositiveInteger_ConstSize(pBitStrm, pLengthValue, lengthSizeInBits);
}

asn1SccSint milbus_encode(asn1SccSint val)
{
	return val == 32 ? 0 : val;
}

asn1SccSint milbus_decode(asn1SccSint val)
{
	return val == 0 ? 32 : val;
}


flag Acn_Dec_Int_PositiveInteger_ConstSizeUInt8(BitStream* pBitStrm, uint8_t* pIntVal, int encodedSizeInBits) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSizeUInt16(BitStream* pBitStrm, uint16_t* pIntVal, int encodedSizeInBits) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSizeUInt32(BitStream* pBitStrm, uint32_t* pIntVal, int encodedSizeInBits) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_8UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_8(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSizeInt8(BitStream* pBitStrm, int8_t* pIntVal, int encodedSizeInBits) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSizeInt16(BitStream* pBitStrm, int16_t* pIntVal, int encodedSizeInBits) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSizeInt32(BitStream* pBitStrm, int32_t* pIntVal, int encodedSizeInBits) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize(pBitStrm, &v, encodedSizeInBits);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_8Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_8(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_ConstSizeUInt8(BitStream* pBitStrm, uint8_t* pIntVal, int encodedSizeInNibbles) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_ConstSize(pBitStrm, &v, encodedSizeInNibbles);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_ConstSizeUInt16(BitStream* pBitStrm, uint16_t* pIntVal, int encodedSizeInNibbles) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_ConstSize(pBitStrm, &v, encodedSizeInNibbles);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_ConstSizeUInt32(BitStream* pBitStrm, uint32_t* pIntVal, int encodedSizeInNibbles) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_ConstSize(pBitStrm, &v, encodedSizeInNibbles);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_NullTerminated(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_NullTerminated(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_Int_BCD_VarSize_NullTerminated(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_ConstSizeInt8(BitStream* pBitStrm, int8_t* pIntVal, int encodedSizeInBytes) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_ConstSizeInt16(BitStream* pBitStrm, int16_t* pIntVal, int encodedSizeInBytes) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_ConstSizeInt32(BitStream* pBitStrm, int32_t* pIntVal, int encodedSizeInBytes) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt8(BitStream* pBitStrm, int8_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt16(BitStream* pBitStrm, int16_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt32(BitStream* pBitStrm, int32_t* pIntVal) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt8(BitStream* pBitStrm, int8_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v < INT8_MIN || v > INT8_MAX) return FALSE;
	*pIntVal = (int8_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt16(BitStream* pBitStrm, int16_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v < INT16_MIN || v > INT16_MAX) return FALSE;
	*pIntVal = (int16_t)v;
	return ret;
}


flag Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt32(BitStream* pBitStrm, int32_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccSint v;
	flag ret = Acn_Dec_SInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v < INT32_MIN || v > INT32_MAX) return FALSE;
	*pIntVal = (int32_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_ConstSizeUInt8(BitStream* pBitStrm, uint8_t* pIntVal, int encodedSizeInBytes) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_ConstSizeUInt16(BitStream* pBitStrm, uint16_t* pIntVal, int encodedSizeInBytes) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_ConstSizeUInt32(BitStream* pBitStrm, uint32_t* pIntVal, int encodedSizeInBytes) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_ConstSize(pBitStrm, &v, encodedSizeInBytes);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt8(BitStream* pBitStrm, uint8_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt16(BitStream* pBitStrm, uint16_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt32(BitStream* pBitStrm, uint32_t* pIntVal) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_LengthEmbedded(pBitStrm, &v);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt8(BitStream* pBitStrm, uint8_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v > UINT8_MAX) return FALSE;
	*pIntVal = (uint8_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt16(BitStream* pBitStrm, uint16_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v > UINT16_MAX) return FALSE;
	*pIntVal = (uint16_t)v;
	return ret;
}


flag Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt32(BitStream* pBitStrm, uint32_t* pIntVal, const byte null_characters[], size_t null_characters_size) {
	asn1SccUint v;
	flag ret = Acn_Dec_UInt_ASCII_VarSize_NullTerminated(pBitStrm, &v, null_characters, null_characters_size);
	if (!ret || v > UINT32_MAX) return FALSE;
	*pIntVal = (uint32_t)v;
	return ret;
}
void Acn_InitDet_Bits(BitStream* bs, int nBits, AcnInsertedFieldRef* det) {
    /* --acn-v2 (Issue 306): reserve nBits zero bits for a determinant whose encoding the generated code computed
       (an IA5String field of any class but uPER fixed size / full alphabet); Acn_PatchDet_Bits writes it later */
    int i;
    det->pos = Acn_BitStream_GetPos(bs);
    det->is_set = FALSE;
    det->in_stream = TRUE;
    det->value = 0;
    for (i = 0; i < nBits; i++)
        BitStream_AppendBit(bs, 0);
}
flag Acn_PatchDet_Bits(asn1SccUint tag, const byte encTable[], int nBits, BitStream* bs, AcnInsertedFieldRef* det, int* err) {
    /* --acn-v2 (Issue 306): write entry `tag` of encTable (entries of (nBits + 7) / 8 bytes, the bits MSB first) at the
       position InitDet reserved, bit by bit (the data written after the field stays). The tag (the index of the
       value among the field's values) is the value recorded for the consistency check: a later patch with another
       tag fails. A field whose holder is absent is not in the stream: nothing is written. */
    int i;
    const byte* enc;
    AcnBitStreamPos cur;
    if (!det->in_stream) return TRUE;
    if (det->is_set) {
        if (det->value != tag) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
    enc = encTable + (size_t)tag * (size_t)((nBits + 7) / 8);
    cur = Acn_BitStream_GetPos(bs);
    Acn_BitStream_SetPos(bs, det->pos);
    for (i = 0; i < nBits; i++)
        BitStream_AppendBit(bs, (byte)((enc[i / 8] >> (7 - i % 8)) & 1));
    Acn_BitStream_SetPos(bs, cur);
    det->value = tag;
    det->is_set = TRUE;
    return TRUE;
}
flag Acn_PatchDet_BCD_ConstSize(asn1SccUint v, BitStream* bs, int nBits, AcnInsertedFieldRef* det, int* err) {
    /* --acn-v2 (Issue 470): the field's own encoder writes the nBits that Acn_InitDet_Bits reserved */
    AcnBitStreamPos cur;
    if (!det->in_stream) return TRUE;
    if (det->is_set) {
        if (det->value != v) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
    cur = Acn_BitStream_GetPos(bs);
    Acn_BitStream_SetPos(bs, det->pos);
    Acn_Enc_Int_BCD_ConstSize(bs, v, nBits / 4);
    Acn_BitStream_SetPos(bs, cur);
    det->value = v;
    det->is_set = TRUE;
    return TRUE;
}
flag Acn_PatchDet_UInt_ASCII_ConstSize(asn1SccUint v, BitStream* bs, int nBits, AcnInsertedFieldRef* det, int* err) {
    /* --acn-v2 (Issue 470): the field's own encoder writes the nBits that Acn_InitDet_Bits reserved */
    AcnBitStreamPos cur;
    if (!det->in_stream) return TRUE;
    if (det->is_set) {
        if (det->value != v) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
    cur = Acn_BitStream_GetPos(bs);
    Acn_BitStream_SetPos(bs, det->pos);
    Acn_Enc_UInt_ASCII_ConstSize(bs, v, nBits / 8);
    Acn_BitStream_SetPos(bs, cur);
    det->value = v;
    det->is_set = TRUE;
    return TRUE;
}
flag Acn_PatchDet_SInt_ASCII_ConstSize(asn1SccUint v, BitStream* bs, int nBits, AcnInsertedFieldRef* det, int* err) {
    /* --acn-v2 (Issue 470): the field's own encoder writes the nBits that Acn_InitDet_Bits reserved */
    AcnBitStreamPos cur;
    if (!det->in_stream) return TRUE;
    if (det->is_set) {
        if (det->value != v) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
    cur = Acn_BitStream_GetPos(bs);
    Acn_BitStream_SetPos(bs, det->pos);
    Acn_Enc_SInt_ASCII_ConstSize(bs, uint2int(v, WORD_SIZE), nBits / 8);
    Acn_BitStream_SetPos(bs, cur);
    det->value = v;
    det->is_set = TRUE;
    return TRUE;
}
flag Acn_PatchDet_TwosComplement_LE(asn1SccUint v, BitStream* bs, int nBits, AcnInsertedFieldRef* det, int* err) {
    /* --acn-v2 (Issue 470): the field's own encoder writes the nBits that Acn_InitDet_Bits reserved */
    AcnBitStreamPos cur;
    if (!det->in_stream) return TRUE;
    if (det->is_set) {
        if (det->value != v) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
    cur = Acn_BitStream_GetPos(bs);
    Acn_BitStream_SetPos(bs, det->pos);
    if (nBits == 16)
        Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16(bs, uint2int(v, WORD_SIZE));
    else if (nBits == 32)
        Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32(bs, uint2int(v, WORD_SIZE));
    else if (nBits == 64)
        Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64(bs, uint2int(v, WORD_SIZE));
    Acn_BitStream_SetPos(bs, cur);
    det->value = v;
    det->is_set = TRUE;
    return TRUE;
}
/* IA5String deferred patching: reserve space for nChars x 7-bit characters */
void Acn_InitDet_IA5String_FixSize(BitStream* bs, int nChars, AcnInsertedFieldRef* det) {
    int i;
    det->pos = Acn_BitStream_GetPos(bs);
    det->is_set = FALSE;
    det->in_stream = TRUE;
    det->value = 0;
    det->str_value[0] = '\0';
    for (i = 0; i < nChars * 7; i++)
        BitStream_AppendBit(bs, 0);
}

/* IA5String deferred patching: write string value at saved position */
flag Acn_PatchDet_IA5String_FixSize(const char* strVal, BitStream* bs, int nChars, AcnInsertedFieldRef* det, int* err) {
    if (!det->in_stream) return TRUE; /* the component holding the field is absent: it is not in the stream */
    if (!det->is_set) {
        int i, b;
        int slen = (int)strlen(strVal);
        AcnBitStreamPos cur = Acn_BitStream_GetPos(bs);
        Acn_BitStream_SetPos(bs, det->pos);
        for (i = 0; i < nChars; i++) {
            byte ch = (i < slen) ? (byte)strVal[i] : 0x20;
            for (b = 6; b >= 0; b--)
                BitStream_AppendBit(bs, (byte)((ch >> b) & 1));
        }
        Acn_BitStream_SetPos(bs, cur);
        strncpy(det->str_value, strVal, sizeof(det->str_value) - 1);
        det->str_value[sizeof(det->str_value) - 1] = '\0';
        det->is_set = TRUE;
        return TRUE;
    } else {
        if (strncmp(det->str_value, strVal, (size_t)nChars) != 0) {
            if (err) *err = ERR_ACN_DET_CONSISTENCY_MISMATCH;
            return FALSE;
        }
        return TRUE;
    }
}

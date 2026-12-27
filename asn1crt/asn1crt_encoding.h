#ifndef ASN1SCC_ASN1CRT_ENCODING_H_
#define ASN1SCC_ASN1CRT_ENCODING_H_

#include "asn1crt.h"

#ifdef  __cplusplus
extern "C" {
#endif

flag OctetString_equal(int len1, int len2, const byte arr1[], const byte arr2[]);

/* Byte stream functions */
void ByteStream_Init(ByteStream* pStrm, byte* buf, long count);
void BitStream_Init2(BitStream* pBitStrm, unsigned char* buf, long count, void* pushDataPrm, void* fetchDataPrm);

void ByteStream_AttachBuffer(ByteStream* pStrm, unsigned char* buf, long count);
void BitStream_AttachBuffer2(BitStream* pBitStrm, unsigned char* buf, long count, void* pushDataPrm, void* fetchDataPrm);
asn1SccSint ByteStream_GetLength(ByteStream* pStrm);

#ifdef ASN1SCC_STREAMING

void fetchData(BitStream* pBitStrm, void* param);
void pushData(BitStream* pBitStrm, void* param);

void bitstream_fetch_data_if_required(BitStream* pStrm);
void bitstream_push_data_if_required(BitStream* pStrm);
void* Acn_Region_SuspendFetch(BitStream* pBitStrm);
void Acn_Region_ResumeFetch(BitStream* pBitStrm, void* pPrm, flag bFetch);
#define ERR_ACN_DEDUCED_SIZE_FETCH (-2) /* Acn_Dec_DeducedSizeAllowed: a 'size deduced' field decoded with a fetch callback */
static inline flag Acn_Dec_DeducedSizeAllowed(const BitStream* pBitStrm, flag ret, int* pErrCode) { if (pBitStrm->fetchDataPrm != NULL) { *pErrCode = ERR_ACN_DEDUCED_SIZE_FETCH; return FALSE; } return ret; }
int Acn_Pattern_Check(BitStream* pBitStrm, const byte pattern[], size_t nBits);
flag Acn_Pattern_Stage(BitStream* pBitStrm, long nNeed);
/* Octets copied by a termination pattern look-ahead (laSeg != 0): when the position reaches the end of the view, the
   view moves to the copied octets of the next chunk, or back to the last chunk fetched (at the same octet), keeping
   chunkBase + currentByte. Not while the fetch is suspended (the view is then a region inside the current one). */
static inline void Acn_Pattern_Leave(BitStream* pBitStrm)
{
	while (pBitStrm->laSeg != 0 && pBitStrm->fetchDataPrm != NULL && pBitStrm->currentByte >= pBitStrm->count) {
		long nPast = pBitStrm->currentByte - pBitStrm->count;
		pBitStrm->chunkBase += (unsigned long)pBitStrm->count;
		if (pBitStrm->laCur + 1 < pBitStrm->laSeg) {
			pBitStrm->buf += pBitStrm->count;
			pBitStrm->laCur++;
			pBitStrm->count = pBitStrm->laEnd[pBitStrm->laCur] - pBitStrm->laEnd[pBitStrm->laCur - 1];
			pBitStrm->currentByte = nPast;
		} else {
			pBitStrm->buf = pBitStrm->laRealBuf;
			pBitStrm->count = pBitStrm->laRealCount;
			pBitStrm->currentByte = nPast;
			pBitStrm->laSeg = 0;
		}
	}
}

#else

#define bitstream_fetch_data_if_required(pStrm) ((void)pStrm)
#define bitstream_push_data_if_required(pStrm) ((void)pStrm)

#endif

/* Bit stream functions */

flag BitString_equal(int nBitsLength1, int nBitsLength2, const byte arr1[], const byte arr2[]);
void BitStream_AppendNBitZero(BitStream* pBitStrm, int nbits);
void BitStream_EncodeNonNegativeInteger(BitStream* pBitStrm, asn1SccUint v);
void BitStream_AppendNBitOne(BitStream* pBitStrm, int nbits);
void BitStream_EncodeNonNegativeIntegerNeg(BitStream* pBitStrm, asn1SccUint v, flag negate);
flag BitStream_DecodeNonNegativeInteger(BitStream* pBitStrm, asn1SccUint* v, int nBits);
flag BitStream_ReadPartialByte(BitStream* pBitStrm, byte *v, byte nbits);
void BitStream_AppendPartialByte(BitStream* pBitStrm, byte v, byte nbits, flag negate);

void BitStream_Init(BitStream* pBitStrm, unsigned char* buf, long count);
void BitStream_AttachBuffer(BitStream* pBitStrm, unsigned char* buf, long count);
/* Makes the current position the start of a message for align-to-next (alignOrigin = that bit position modulo 32,
   counted from the start of the stream): call it at the first bit of each further, independently encoded message
   encoded into or decoded from a stream that is not attached again (the init and attach functions do the same for
   position 0); see Docs/c-streaming.md. It changes nothing else. */
static inline void BitStream_StartMessage(BitStream* pBitStrm) { pBitStrm->alignOrigin = (int)((ASN1SCC_CHUNK_BASE_MOD4(pBitStrm) * 8L + pBitStrm->currentByte * 8L + pBitStrm->currentBit) % 32); }
void BitStream_AppendBit(BitStream* pBitStrm, flag v);
void BitStream_AppendBits(BitStream* pBitStrm, const byte* srcBuffer, int nBitsToWrite);
void BitStream_AppendByte(BitStream* pBitStrm, byte v, flag negate);
flag BitStream_AppendByte0(BitStream* pBitStrm, byte v);

asn1SccSint BitStream_GetLength(BitStream* pBitStrm);
/* Bound checks of the encoder writes (on unless ASN1SCC_UNCHECKED_WRITES, see asn1crt.h). A write or a position
   move that does not fit in the buffer sets pBitStrm->overflow and neither writes nor moves; the encoder then
   returns FALSE. The stream is frozen from then on: once overflow is set, no runtime function writes into the
   buffer or moves the position (not even into the space left, nor a value written again at a saved position), so
   the buffer holds the encoding up to the first refused write and the position stays there. In an ASN1SCC_STREAMING
   build with a push callback the buffer is a chunk that is pushed (and starts again at byte 0) whenever it is full,
   so only the chunk end is checked there (a write at the end of the chunk is refused); the freeze applies. */
#if !defined(ASN1SCC_CHECKED_WRITES)
#define BITSTREAM_FROZEN(p) 0
#define BITSTREAM_SHORT(p, nBytesAfterCurrent) 0
#elif defined(ASN1SCC_STREAMING)
#define BITSTREAM_FROZEN(p) ((p)->overflow)
#define BITSTREAM_SHORT(p, nBytesAfterCurrent) ((p)->overflow || (p)->currentByte + ((p)->pushDataPrm == NULL ? (nBytesAfterCurrent) : 0) >= (p)->count)
#else
#define BITSTREAM_FROZEN(p) ((p)->overflow)
#define BITSTREAM_SHORT(p, nBytesAfterCurrent) ((p)->overflow || (p)->currentByte + (nBytesAfterCurrent) >= (p)->count)
#endif
/* nBits more bits do not fit after the current position (a position move that writes nothing), or the stream is
   frozen */
#if !defined(ASN1SCC_CHECKED_WRITES)
#define BITSTREAM_SHORT_BITS(p, nBits) 0
#elif defined(ASN1SCC_STREAMING)
#define BITSTREAM_SHORT_BITS(p, nBits) ((p)->overflow || ((p)->pushDataPrm == NULL ? ((p)->count - (p)->currentByte) * 8 - (p)->currentBit < (long)(nBits) : (p)->currentByte >= (p)->count))
#else
#define BITSTREAM_SHORT_BITS(p, nBits) ((p)->overflow || ((p)->count - (p)->currentByte) * 8 - (p)->currentBit < (long)(nBits))
#endif
/* The final result of an encoder: FALSE with ERR_BITSTREAM_OVERFLOW when a write did not fit (an error code the
   encoder already set for its own FALSE is kept), else ret. */
#if defined(ASN1SCC_CHECKED_WRITES)
flag BitStream_EncodeResult(const BitStream* pBitStrm, flag ret, int* pErrCode);
#else
#define BitStream_EncodeResult(pBitStrm, ret, pErrCode) ((void)(pBitStrm), (void)(pErrCode), (ret))
#endif
/* An encoding written to a temporary bitstream did not fit there: the stream it is copied to fails too. */
void BitStream_TakeOverflow(BitStream* pBitStrm, const BitStream* pFrom);
void BitStream_AppendBitOne(BitStream* pBitStrm);
void BitStream_AppendBitZero(BitStream* pBitStrm);
flag BitStream_PeekBit(BitStream* pBitStrm);
flag BitStream_ReadBit(BitStream* pBitStrm, flag* v);
flag BitStream_ReadBits(BitStream* pBitStrm, byte* BuffToWrite, int nBitsToRead);
flag BitStream_ReadByte(BitStream* pBitStrm, byte* v);

/* Integer functions */
void BitStream_EncodeUnConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v);
void BitStream_EncodeSemiConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v, asn1SccSint min);
void BitStream_EncodeSemiConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint v, asn1SccUint min);
void BitStream_EncodeConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v, asn1SccSint min, asn1SccSint max);
void BitStream_EncodeConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint v, asn1SccUint min, asn1SccUint max);

flag BitStream_DecodeUnConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v);
flag BitStream_DecodeSemiConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v, asn1SccSint min);
flag BitStream_DecodeSemiConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint* v, asn1SccUint min);

flag BitStream_DecodeConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v, asn1SccSint min, asn1SccSint max);
flag BitStream_DecodeConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint* v, asn1SccUint min, asn1SccUint max);


flag BitStream_DecodeConstraintWholeNumberInt8 (BitStream* pBitStrm, int8_t* v,  int8_t min, int8_t max);
flag BitStream_DecodeConstraintWholeNumberInt16(BitStream* pBitStrm, int16_t* v, int16_t min, int16_t max);
flag BitStream_DecodeConstraintWholeNumberInt32(BitStream* pBitStrm, int32_t* v, int32_t min, int32_t max);

flag BitStream_DecodeConstraintPosWholeNumberUInt8 (BitStream* pBitStrm, uint8_t* v,  uint8_t min,  uint8_t max);
flag BitStream_DecodeConstraintPosWholeNumberUInt16(BitStream* pBitStrm, uint16_t* v, uint16_t min, uint16_t max);
flag BitStream_DecodeConstraintPosWholeNumberUInt32(BitStream* pBitStrm, uint32_t* v, uint32_t min, uint32_t max);


int GetNumberOfBitsForNonNegativeInteger(asn1SccUint v);

void CalculateMantissaAndExponent(asn1Real d, int* exp, asn1SccUint64* mantissa);
#if FP_WORD_SIZE==8 /* the mantissa of GetDoubleByMantissaAndExp (removed with it when unused, so every line names it) */
typedef asn1SccUint64 asn1SccMantissa; /* GetDoubleByMantissaAndExp: a double has 53 bits, also with -wordSize 4 */
#else /* GetDoubleByMantissaAndExp */
typedef asn1SccUint asn1SccMantissa; /* GetDoubleByMantissaAndExp */
#endif /* GetDoubleByMantissaAndExp */
asn1Real GetDoubleByMantissaAndExp(asn1SccMantissa mantissa, int exp);

int GetLengthInBytesOfSInt(asn1SccSint v);
int GetLengthInBytesOfUInt(asn1SccUint64 v);

void BitStream_EncodeReal(BitStream* pBitStrm, asn1Real v);
flag BitStream_DecodeReal(BitStream* pBitStrm, asn1Real* v);

flag BitStream_DecodeReal_fp32(BitStream* pBitStrm, float* v);

flag BitStream_AppendByteArray(BitStream* pBitStrm, const byte arr[], const int arr_len);
flag BitStream_EncodeOctetString_no_length(BitStream* pBitStrm, const byte* arr, int nCount);
flag BitStream_DecodeOctetString_no_length(BitStream* pBitStrm, byte* arr, int nCount);
flag BitStream_EncodeOctetString_fragmentation(BitStream* pBitStrm, const byte* arr, int nCount);
flag BitStream_DecodeOctetString_fragmentation(BitStream* pBitStrm, byte* arr, int* nCount, asn1SccSint asn1SizeMax);
flag BitStream_EncodeOctetString(BitStream* pBitStrm, const byte* arr, int nCount, asn1SccSint min, asn1SccSint max);
flag BitStream_DecodeOctetString(BitStream* pBitStrm, byte* arr, int* nCount, asn1SccSint min, asn1SccSint max);

flag BitStream_EncodeBitString(BitStream* pBitStrm, const byte* arr, int nCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax);
flag BitStream_DecodeBitString(BitStream* pBitStrm, byte* arr, int* pCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax);
void BitStream_EncodeGeneralLength(BitStream* pBitStrm, const byte* arr, int nCount, int nUnitBits);
flag BitStream_DecodeGeneralLength(BitStream* pBitStrm, byte* arr, int* pCount, int nMax, int nUnitBits);
flag BitStream_EncodeContainingOctets(BitStream* pBitStrm, const byte* arr, int nBits, int nMaxOctets);
flag BitStream_DecodeContainingOctets(BitStream* pBitStrm, byte* arr, int* pCount, int nMaxOctets);
flag BitStream_EncodeContainingBits(BitStream* pBitStrm, const byte* arr, int nBits, int nMaxBits);
flag BitStream_DecodeContainingBits(BitStream* pBitStrm, byte* arr, int* pCount, int nMaxBits);
flag BitStream_ReadByteArray(BitStream* pBitStrm, byte* arr, int arr_len);

/*
Checks if the bit pattern is (immediatelly) present in the bit stream.

bit_terminated_pattern: the bit pattern to check
bit_terminated_pattern_size_in_bits: the size of the bit pattern in bits

example: the bit pattern 'FFF'H is passed as follows
bit_terminated_pattern (byte[]){0xFF, 0xF0}
bit_terminated_pattern_size_in_bits = 12

returns
0 = Error - end of bit stream. The bit stream does not contains at least bit_terminated_pattern_size_in_bits
1 = when bit pattern doesn't match.
2 = when bit pattern matches.
In this case the bit_pattern is consumed (i.e. the currentByte and currentBit are moved)

*/
int BitStream_checkBitPatternPresent(BitStream* pBitStrm, const byte bit_terminated_pattern[], size_t bit_terminated_pattern_size_in_bits);

flag BitStream_ReadBits_nullterminated(BitStream* pBitStrm, const byte bit_terminated_pattern[], size_t bit_terminated_pattern_size_in_bits, byte* BuffToWrite, int nMaxReadBits, int *bitsRead);

#ifdef  __cplusplus
}
#endif

#endif

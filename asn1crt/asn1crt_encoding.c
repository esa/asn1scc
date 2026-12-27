#include <string.h>
#include <assert.h>
#include <math.h>
#include <float.h>

#include "asn1crt_encoding.h"



const byte masks[] = { 0x80, 0x40, 0x20, 0x10, 0x08, 0x04, 0x02, 0x01 };
const byte masksb[] = { 0x0, 0x1, 0x3, 0x7, 0xF, 0x1F, 0x3F, 0x7F, 0xFF };

const asn1SccUint32 masks2[] = { 0x0,
0xFF,
0xFF00,
0xFF0000,
0xFF000000 };

flag OctetString_equal(int len1, int len2, const byte arr1[], const byte arr2[])
{
	return (len1 == len2) && (memcmp(arr1, arr2, len1) == 0);
}

/***********************************************************************************************/
/*   Byte Stream Functions                                                                      */
/***********************************************************************************************/
void ByteStream_Init(ByteStream* pStrm, byte* buf, long count)
{
    pStrm->count = count;
    pStrm->buf = buf;
    memset(pStrm->buf,0x0,(size_t)count);
    pStrm->currentByte = 0;
    pStrm->EncodeWhiteSpace = FALSE;
}

void ByteStream_AttachBuffer(ByteStream* pStrm, unsigned char* buf, long count)
{
    pStrm->count = count;
    pStrm->buf = buf;
    pStrm->currentByte = 0;
    pStrm->EncodeWhiteSpace = FALSE;
}

asn1SccSint ByteStream_GetLength(ByteStream* pStrm)
{
    return pStrm->currentByte;
}


/***********************************************************************************************/
/*   Bit Stream Functions                                                                      */
/***********************************************************************************************/

flag BitString_equal(int nBitsLength1, int nBitsLength2, const byte arr1[], const byte arr2[])
{
	return
		(nBitsLength1 == nBitsLength2) &&
		(nBitsLength1 / 8 == 0 || memcmp(arr1, arr2, nBitsLength1 / 8) == 0) &&
		(nBitsLength1 % 8 > 0 ? (arr1[nBitsLength1 / 8] >> (8 - nBitsLength1 % 8) == arr2[nBitsLength1 / 8] >> (8 - nBitsLength1 % 8)) : TRUE);
}


void BitStream_Init(BitStream* pBitStrm, unsigned char* buf, long count)
{
	pBitStrm->count = count;
	pBitStrm->buf = buf;
	memset(pBitStrm->buf, 0x0, (size_t)count);
	pBitStrm->currentByte = 0;
	pBitStrm->currentBit = 0;
	pBitStrm->pushDataPrm = NULL;
	pBitStrm->fetchDataPrm = NULL;
	pBitStrm->unusedTailBits = 0;
	pBitStrm->overflow = FALSE;
	pBitStrm->alignOrigin = 0; ASN1SCC_RESET_CHUNK_BASE(pBitStrm)
}

void BitStream_Init2(BitStream* pBitStrm, unsigned char* buf, long count,  void* pushDataPrm, void* fetchDataPrm)
{
	BitStream_Init(pBitStrm, buf, count);
	pBitStrm->fetchDataPrm = fetchDataPrm;
	pBitStrm->pushDataPrm = pushDataPrm;
}

void BitStream_AttachBuffer(BitStream* pBitStrm, unsigned char* buf, long count)
{
	pBitStrm->count = count;
	pBitStrm->buf = buf;
	pBitStrm->currentByte = 0;
	pBitStrm->currentBit = 0;
	pBitStrm->pushDataPrm = NULL;
	pBitStrm->fetchDataPrm = NULL;
	pBitStrm->unusedTailBits = 0;
	pBitStrm->overflow = FALSE;
	pBitStrm->alignOrigin = 0; ASN1SCC_RESET_CHUNK_BASE(pBitStrm)
}

void BitStream_AttachBuffer2(BitStream* pBitStrm, unsigned char* buf, long count, void* pushDataPrm, void* fetchDataPrm)
{
	BitStream_AttachBuffer(pBitStrm, buf, count);
	pBitStrm->pushDataPrm = pushDataPrm;
	pBitStrm->fetchDataPrm = fetchDataPrm;
}


#if defined(ASN1SCC_CHECKED_WRITES)
flag BitStream_EncodeResult(const BitStream* pBitStrm, flag ret, int* pErrCode)
{
	/* a failure the encoder reported with an error code of its own keeps that code */
	if (pBitStrm->overflow) {
		if (ret || *pErrCode == 0)
			*pErrCode = ERR_BITSTREAM_OVERFLOW;
		return FALSE;
	}
	return ret;
}
#endif
void BitStream_TakeOverflow(BitStream* pBitStrm, const BitStream* pFrom)
{
	if (pFrom->overflow)
		pBitStrm->overflow = TRUE;
}
asn1SccSint BitStream_GetLength(BitStream* pBitStrm)
{
	long ret = pBitStrm->currentByte;
	if (pBitStrm->currentBit)
		ret++;
	return ret;
}

/*
Append bit one.

Example
      cur bit = 3
   x x x |
  |_|_|_|_|_|_|_|_|
   0 1 2 3 4 5 6 7

    xxxy????
or  00010000
------------
    xxx1????
*/

void BitStream_AppendBitOne(BitStream* pBitStrm)
{
	if (BITSTREAM_SHORT(pBitStrm, 0)) {
		pBitStrm->overflow = TRUE;
		return;
	}
	pBitStrm->buf[pBitStrm->currentByte] |= masks[pBitStrm->currentBit];

	if (pBitStrm->currentBit<7)
		pBitStrm->currentBit++;
	else {
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		bitstream_push_data_if_required(pBitStrm);
	}
	assert(pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8);
}

/*
	Append bit zero.

	Example
	cur bit = 3
	x x x |
	|_|_|_|_|_|_|_|_|
	0 1 2 3 4 5 6 7

	    xxxy????
	and 11101111
	    ------------
	    xxx0????
*/

void BitStream_AppendBitZero(BitStream* pBitStrm)
{
	byte nmask = (byte)~masks[pBitStrm->currentBit];
	if (BITSTREAM_SHORT(pBitStrm, 0)) {
		pBitStrm->overflow = TRUE;
		return;
	}
	pBitStrm->buf[pBitStrm->currentByte] &= nmask;
	if (pBitStrm->currentBit<7)
		pBitStrm->currentBit++;
	else {
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		bitstream_push_data_if_required(pBitStrm);
	}
	assert(pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8);
}

void BitStream_AppendNBitZero(BitStream* pBitStrm, int nbits)
{
	int totalBits;
	int totalBytes;
	/* nbits < 0: the value did not fit its range (an unchecked invalid value, or a length computed after a write
	   that did not fit); moving back would corrupt the position */
	if (nbits < 0 || BITSTREAM_SHORT_BITS(pBitStrm, nbits)) {
		pBitStrm->overflow = TRUE;
		return;
	}
	totalBits = pBitStrm->currentBit + nbits;
	totalBytes = totalBits / 8;
	pBitStrm->currentBit = totalBits % 8;
#ifdef ASN1SCC_STREAMING
	/* a chunk buffer with a push callback: push every chunk the zeros reach, so the position never passes its end */
	while (pBitStrm->pushDataPrm != NULL && pBitStrm->count > 0 && pBitStrm->currentByte + totalBytes >= pBitStrm->count) {
		totalBytes -= (int)(pBitStrm->count - pBitStrm->currentByte);
		pBitStrm->currentByte = pBitStrm->count;
		bitstream_push_data_if_required(pBitStrm);
	}
#endif
	//pBitStrm->currentByte += totalBits / 8;
	if (pBitStrm->currentByte + totalBytes <= pBitStrm->count) {
		pBitStrm->currentByte += totalBytes;
		bitstream_push_data_if_required(pBitStrm);
	} else {
		int extraBytes = pBitStrm->currentByte + totalBytes - pBitStrm->count;
		pBitStrm->currentByte = pBitStrm->count;
		bitstream_push_data_if_required(pBitStrm);
		pBitStrm->currentByte = extraBytes;
	}
}

void BitStream_AppendNBitOne(BitStream* pBitStrm, int nbits)
{
	int i;

	/* nbits < 0: the value did not fit its range, as in BitStream_AppendNBitZero */
	if (nbits < 0) {
		pBitStrm->overflow = TRUE;
		return;
	}
	while (nbits >= 8) {
		BitStream_AppendByte(pBitStrm, 0xFF, FALSE);
		nbits -= 8;
	}
	for (i = 0; i<nbits; i++)
		BitStream_AppendBitOne(pBitStrm);

}

void BitStream_AppendBits(BitStream* pBitStrm, const byte* srcBuffer, int nbits)
{
	byte lastByte = 0;

    int bytesToEncode = nbits / 8;
    int remainingBits = nbits % 8;
    
    BitStream_EncodeOctetString_no_length(pBitStrm, srcBuffer, bytesToEncode);

    if (remainingBits > 0) {
		lastByte = (byte)(srcBuffer[bytesToEncode] >> (8 - remainingBits));
		BitStream_AppendPartialByte(pBitStrm, lastByte, (byte)remainingBits, FALSE);
	}
}

void BitStream_AppendBit(BitStream* pBitStrm, flag v)
{
	if (BITSTREAM_SHORT(pBitStrm, 0)) {
		pBitStrm->overflow = TRUE;
		return;
	}
	if (v) {
		pBitStrm->buf[pBitStrm->currentByte] |= masks[pBitStrm->currentBit];
	}
	else {
		byte nmask = (byte)~masks[pBitStrm->currentBit];
		pBitStrm->buf[pBitStrm->currentByte] &= nmask;
	}

	if (pBitStrm->currentBit<7)
		pBitStrm->currentBit++;
	else {
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		bitstream_push_data_if_required(pBitStrm);
	}
	assert(pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8);
}


flag BitStream_ReadBit(BitStream* pBitStrm, flag* v)
{
	if (pBitStrm->currentByte < 0 || pBitStrm->currentByte >= pBitStrm->count ||
		pBitStrm->currentBit < 0 || pBitStrm->currentBit > 7)
		return FALSE;
	*v = pBitStrm->buf[pBitStrm->currentByte] & masks[pBitStrm->currentBit];

	if (pBitStrm->currentBit<7)
		pBitStrm->currentBit++;
	else {
		pBitStrm->currentBit = 0;
		pBitStrm->currentByte++;
		bitstream_fetch_data_if_required(pBitStrm);
	}
	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}

flag BitStream_PeekBit(BitStream* pBitStrm) {
	/* This legacy API returns the bit value, not a success flag. */
	if (pBitStrm->currentByte < 0 || pBitStrm->currentByte >= pBitStrm->count ||
		pBitStrm->currentBit < 0 || pBitStrm->currentBit > 7)
		return FALSE;
	return pBitStrm->buf[pBitStrm->currentByte] & masks[pBitStrm->currentBit];
}


/*
Append byte.

Example
cur bit = 3
       |
 x x x b b b b b b b b
|_|_|_|_|_|_|_|_|_|_|_|_|_|_|_|_|
 0 1 2 3 4 5 6 7 0 1 2 3 4 5 6 7

first byte
    xxx?????
and 11100000 (mask)
------------
    xxx00000
or  000bbbbb
------------
    xxxbbbbb

*/


void BitStream_AppendByte(BitStream* pBitStrm, byte v, flag negate)
{
	//static byte masksb[] = { 0x0, 0x1, 0x3, 0x7, 0xF, 0x1F, 0x3F, 0x7F, 0xFF };
	int cb = pBitStrm->currentBit;
	int ncb = 8 - cb;
	if (negate)
		v = (byte)~v;
	byte mask = (byte)~masksb[ncb];
	if (BITSTREAM_SHORT(pBitStrm, cb != 0)) {
		pBitStrm->overflow = TRUE;
		return;
	}

	pBitStrm->buf[pBitStrm->currentByte] &= mask;
	pBitStrm->buf[pBitStrm->currentByte++] |= (byte)(v >> cb);
	bitstream_push_data_if_required(pBitStrm);
	assert(pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8);

	if (cb) {
		mask = (byte)~mask;
		pBitStrm->buf[pBitStrm->currentByte] &= mask;
		pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << ncb);
	}

}

flag BitStream_AppendByte0(BitStream* pBitStrm, byte v)
{
	int cb = pBitStrm->currentBit;
	int ncb = 8 - cb;
	if (BITSTREAM_FROZEN(pBitStrm) || cb < 0 || cb > 7 || pBitStrm->currentByte < 0 ||
		pBitStrm->currentByte >= pBitStrm->count) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}
	/* the second byte must fit too (also in a streaming build without a push callback): nothing is written before
	   the test */
	if (cb && pBitStrm->count - pBitStrm->currentByte < 2
#ifdef ASN1SCC_STREAMING
		&& pBitStrm->pushDataPrm == NULL
#endif
		) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}

	byte mask = (byte)~masksb[ncb];

	pBitStrm->buf[pBitStrm->currentByte] &= mask;
	pBitStrm->buf[pBitStrm->currentByte++] |= (byte)(v >> cb);
	bitstream_push_data_if_required(pBitStrm);

	if (cb) {
		if (pBitStrm->currentByte >= pBitStrm->count) {
			pBitStrm->overflow = TRUE;
			return FALSE;
		}
		mask = (byte)~mask;
		pBitStrm->buf[pBitStrm->currentByte] &= mask;
		pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << ncb);
	}
	return TRUE;
}

flag BitStream_AppendByteArray(BitStream* pBitStrm, const byte arr[], const int arr_len)
{
#ifdef ASN1SCC_STREAMING
    if (arr_len < 0 || BITSTREAM_FROZEN(pBitStrm)) return FALSE;
    for (int i = 0; i < arr_len; i++)
        if (!BitStream_AppendByte0(pBitStrm, arr[i])) return FALSE;   /* sets overflow */
    return TRUE;
#else
    //static byte  masks[] = { 0x80, 0x40, 0x20, 0x10, 0x08, 0x04, 0x02, 0x01 };
    //static byte masksb[] = { 0x00, 0x01, 0x03, 0x07, 0x0F, 0x1F, 0x3F, 0x7F, 0xFF };

    int cb = pBitStrm->currentBit;
    int ncb = 8 - cb;

    byte mask = 0;
    byte nmask = 0;
    //if (pBitStrm->currentByte + (int)arr_len + (cb > 0 ? 1 : 0) >= pBitStrm->count)
    if (BITSTREAM_FROZEN(pBitStrm) || arr_len < 0 || cb < 0 || cb > 7 || pBitStrm->currentByte < 0 ||
        pBitStrm->currentByte > pBitStrm->count ||
        arr_len > pBitStrm->count - pBitStrm->currentByte ||
        (arr_len > 0 && cb && arr_len == pBitStrm->count - pBitStrm->currentByte)) {
        pBitStrm->overflow = TRUE;
        return FALSE;
    }

    if (arr_len> 0) {
        mask = (byte)~masksb[ncb];
        nmask = (byte)~mask;
        byte v = arr[0];
        pBitStrm->buf[pBitStrm->currentByte] &= mask;       //make zero right bits (i.e. the ones that will get the new value)
        pBitStrm->buf[pBitStrm->currentByte++] |= (byte)(v >> cb);  //shift right and then populate current byte
        bitstream_push_data_if_required(pBitStrm);

        if (cb) {
            pBitStrm->buf[pBitStrm->currentByte] &= nmask;
            pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << ncb);
        }
    }

    for (int i = 1; i < arr_len - 1; i++) {
        byte v = arr[i];
        byte v1 = (byte)(v >> cb);
        byte v2 = (byte)(v << ncb);
        pBitStrm->buf[pBitStrm->currentByte++] |= v1;  //shift right and then populate current byte
        bitstream_push_data_if_required(pBitStrm);
        pBitStrm->buf[pBitStrm->currentByte] |= v2;
    }
    if (arr_len - 1 > 0) {
        byte v = arr[arr_len - 1];
        pBitStrm->buf[pBitStrm->currentByte] &= mask;       //make zero right bits (i.e. the ones that will get the new value)
        pBitStrm->buf[pBitStrm->currentByte++] |= (byte)(v >> cb);  //shift right and then populate current byte
        bitstream_push_data_if_required(pBitStrm);

        if (cb) {
            pBitStrm->buf[pBitStrm->currentByte] &= nmask;
            pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << ncb);
        }
    }
    return TRUE;
#endif
}


flag BitStream_ReadByte(BitStream* pBitStrm, byte* v)
{
#ifdef ASN1SCC_STREAMING
    return BitStream_ReadByteArray(pBitStrm, v, 1);
#else
    int cb = pBitStrm->currentBit;			//bit position in the current byte

    //check if the available bytes are enough
	int requiredBytes = (cb > 0) ? 2 : 1;
	long availableBytes;
	if (cb < 0 || cb > 7 || pBitStrm->currentByte < 0 || pBitStrm->currentByte > pBitStrm->count)
		return FALSE;
	availableBytes = pBitStrm->count - pBitStrm->currentByte;

	if (availableBytes < requiredBytes) {
		return FALSE;
	}

	*v = (byte)(pBitStrm->buf[pBitStrm->currentByte++] << cb);
	bitstream_fetch_data_if_required(pBitStrm);

	if (cb > 0) {
        // we need to read bits from the next byte
		int ncb = 8 - cb;						
		*v |= (byte)(pBitStrm->buf[pBitStrm->currentByte] >> ncb);
	}

	return TRUE;
#endif
}




flag BitStream_ReadByteArray(BitStream* pBitStrm, byte* arr, int arr_len) {
    int cb = pBitStrm->currentBit;
    int ncb = 8 - cb;
	byte* wb = arr;
	if (arr_len < 0 || cb < 0 || cb > 7 || pBitStrm->currentByte < 0 ||
		pBitStrm->currentByte > pBitStrm->count)
		return FALSE;

#ifndef ASN1SCC_STREAMING
    if (arr_len > pBitStrm->count - pBitStrm->currentByte ||
        (arr_len > 0 && cb && arr_len == pBitStrm->count - pBitStrm->currentByte))
        return FALSE;
#endif

    for (int i = 0; i < arr_len; i++) {
		if (pBitStrm->currentByte >= pBitStrm->count)
			return FALSE;
		*wb = (byte)(pBitStrm->buf[pBitStrm->currentByte++] << cb);
		bitstream_fetch_data_if_required(pBitStrm);
		if (cb) {
			if (pBitStrm->currentByte >= pBitStrm->count)
				return FALSE;
			*wb |= (byte)(pBitStrm->buf[pBitStrm->currentByte] >> ncb);
		}
		wb++;
    }
    return TRUE;
}


/*
flag BitStream_ReadByte2(BitStream2* pBitStrm, byte* v)
{
	int cb = pBitStrm->currentBit;
	int ncb = 8 - pBitStrm->currentBit;
	*v = (byte)(pBitStrm->buf[pBitStrm->currentByte++] << cb);

	if (pBitStrm->currentByte == pBitStrm->count && pBitStrm->fetchData != NULL) {
		pBitStrm->fetchData(pBitStrm);
	}

	if (cb) {
		*v |= (byte)(pBitStrm->buf[pBitStrm->currentByte] >> ncb);
	}

	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}

*/

flag BitStream_ReadBits(BitStream* pBitStrm, byte* BuffToWrite, int nbits)
{
    if (nbits < 0)
        return FALSE;
    int bytesToRead = nbits / 8;
    int remainingBits = nbits % 8;
    flag ret;

    ret = BitStream_DecodeOctetString_no_length(pBitStrm, BuffToWrite, bytesToRead);

    
	if (ret && remainingBits > 0) {
		if (!BitStream_ReadPartialByte(pBitStrm, &BuffToWrite[bytesToRead], (byte)remainingBits))
			return FALSE;
		BuffToWrite[bytesToRead] = (byte)(BuffToWrite[bytesToRead] << (8 - remainingBits));
	}

	return ret;
}

/* nbits 1..7*/
void BitStream_AppendPartialByte(BitStream* pBitStrm, byte v, byte nbits, flag negate)
{
	int cb = pBitStrm->currentBit;
	int totalBits = cb + nbits;
	int ncb = 8 - cb;
	int totalBitsForNextByte;
	if (negate)
		v = masksb[nbits] & ((byte)~v);
	byte mask1 = (byte)~masksb[ncb];
	if (nbits == 0)
		return;   /* nothing to write (also at the end of the buffer) */
	if (BITSTREAM_SHORT(pBitStrm, totalBits > 8)) {
		pBitStrm->overflow = TRUE;
		return;
	}

	if (totalBits <= 8) {
		//static byte masksb[] = { 0x0, 0x1, 0x3, 0x7, 0xF, 0x1F, 0x3F, 0x7F, 0xFF };
		byte mask2 = masksb[8 - totalBits];
		byte mask = mask1 | mask2;
		//e.g. current bit = 3 --> mask =  1110 0000
		//nbits = 3 --> totalBits = 6
		//                         mask=   1110 0000
		//                         and     0000 0011 <- masks[totalBits - 1]
        //	                              -----------
		//					final mask     1110 0011
		pBitStrm->buf[pBitStrm->currentByte] &= mask;
		pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << (8 - totalBits));
		pBitStrm->currentBit += nbits;
		if (pBitStrm->currentBit == 8) {
			pBitStrm->currentBit = 0;
			pBitStrm->currentByte++;
			bitstream_push_data_if_required(pBitStrm);
		}
	}
	else {
		totalBitsForNextByte = totalBits - 8;
		pBitStrm->buf[pBitStrm->currentByte] &= mask1;
		pBitStrm->buf[pBitStrm->currentByte++] |= (byte)(v >> totalBitsForNextByte);
		bitstream_push_data_if_required(pBitStrm);
		/*keep the bits after the written ones: an --acn-v2 encoder writes a length again over the data that follows it*/
		byte mask = masksb[8 - totalBitsForNextByte];
		pBitStrm->buf[pBitStrm->currentByte] &= mask;
		pBitStrm->buf[pBitStrm->currentByte] |= (byte)(v << (8 - totalBitsForNextByte));
		pBitStrm->currentBit = totalBitsForNextByte;
	}
	assert(pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8);

}

/* nbits 1..7*/
flag BitStream_ReadPartialByte(BitStream* pBitStrm, byte *v, byte nbits)
{
	int cb = pBitStrm->currentBit;
	int totalBits = cb + nbits;
	int totalBitsForNextByte;
	if (nbits == 0 || nbits > 7 || cb < 0 || cb > 7 ||
		pBitStrm->currentByte < 0 || pBitStrm->currentByte >= pBitStrm->count)
		return FALSE;
#ifndef ASN1SCC_STREAMING
	if (totalBits > 8 && pBitStrm->count - pBitStrm->currentByte < 2)
		return FALSE;
#endif

	if (totalBits <= 8) {
		*v = (byte)((pBitStrm->buf[pBitStrm->currentByte] >> (8 - totalBits)) & masksb[nbits]);
		pBitStrm->currentBit += nbits;
		if (pBitStrm->currentBit == 8) {
			pBitStrm->currentBit = 0;
			pBitStrm->currentByte++;
			bitstream_fetch_data_if_required(pBitStrm);
		}
	}
	else {
		totalBitsForNextByte = totalBits - 8;
		*v = (byte)(pBitStrm->buf[pBitStrm->currentByte++] << totalBitsForNextByte);
		bitstream_fetch_data_if_required(pBitStrm);
		if (pBitStrm->currentByte >= pBitStrm->count)
			return FALSE;
		*v |= (byte)(pBitStrm->buf[pBitStrm->currentByte] >> (8 - totalBitsForNextByte));
		*v &= masksb[nbits];
		pBitStrm->currentBit = totalBitsForNextByte;
	}
	return pBitStrm->currentByte * 8 + pBitStrm->currentBit <= pBitStrm->count * 8;
}




/***********************************************************************************************/
/***********************************************************************************************/
/***********************************************************************************************/
/***********************************************************************************************/
/*   Integer Functions                                                                     */
/***********************************************************************************************/
/***********************************************************************************************/
/***********************************************************************************************/
/***********************************************************************************************/



static void BitStream_EncodeNonNegativeInteger32Neg(BitStream* pBitStrm,
	asn1SccUint32 v,
	flag negate)
{
	int cc;
	asn1SccUint32 curMask;
	int pbits;

	if (v == 0)
		return;

	if (v<0x100) {
		cc = 8;
		curMask = 0x80;
	}
	else if (v<0x10000) {
		cc = 16;
		curMask = 0x8000;
	}
	else if (v<0x1000000) {
		cc = 24;
		curMask = 0x800000;
	}
	else {
		cc = 32;
		curMask = 0x80000000;
	}

	while ((v & curMask) == 0) {
		curMask >>= 1;
		cc--;
	}

	pbits = cc % 8;
	if (pbits) {
		cc -= pbits;
		BitStream_AppendPartialByte(pBitStrm, (byte)(v >> cc), (byte)pbits, negate);
	}

	while (cc) {
		asn1SccUint32 t1 = v & masks2[cc >> 3];
		cc -= 8;
		BitStream_AppendByte(pBitStrm, (byte)(t1 >> cc), negate);
	}

}

static flag BitStream_DecodeNonNegativeInteger32Neg(BitStream* pBitStrm,
	asn1SccUint32* v,
	int nBits)
{
	byte b;
	*v = 0;
	while (nBits >= 8) {
		*v <<= 8;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		*v |= b;
		nBits -= 8;
	}
	if (nBits)
	{
		*v <<= nBits;
		if (!BitStream_ReadPartialByte(pBitStrm, &b, (byte)nBits))
			return FALSE;
		*v |= b;
	}

	return TRUE;
}



void BitStream_EncodeNonNegativeInteger(BitStream* pBitStrm, asn1SccUint v)
{

#if WORD_SIZE==8
	if (v<0x100000000LL)
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, (asn1SccUint32)v, 0);
	else {
		asn1SccUint32 hi = (asn1SccUint32)(v >> 32);
		asn1SccUint32 lo = (asn1SccUint32)v;
		int nBits;
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, hi, 0);

		nBits = GetNumberOfBitsForNonNegativeInteger(lo);
		BitStream_AppendNBitZero(pBitStrm, 32 - nBits);
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, lo, 0);
	}
#else
	BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, v, 0);
#endif
}


flag BitStream_DecodeNonNegativeInteger(BitStream* pBitStrm, asn1SccUint* v, int nBits)
{
	if (nBits < 0 || nBits > WORD_SIZE * 8)
		return FALSE;
#if WORD_SIZE==8
	asn1SccUint32 hi = 0;
	asn1SccUint32 lo = 0;
	flag ret;

	if (nBits <= 32)
	{
		ret = BitStream_DecodeNonNegativeInteger32Neg(pBitStrm, &lo, nBits);
		*v = lo;
		return ret;
	}

	ret = BitStream_DecodeNonNegativeInteger32Neg(pBitStrm, &hi, 32) && BitStream_DecodeNonNegativeInteger32Neg(pBitStrm, &lo, nBits - 32);

	*v = hi;
	*v <<= nBits - 32;
	*v |= lo;
	return ret;
#else
	return BitStream_DecodeNonNegativeInteger32Neg(pBitStrm, v, nBits);
#endif
}


void BitStream_EncodeNonNegativeIntegerNeg(BitStream* pBitStrm, asn1SccUint v, flag negate)
{
#if WORD_SIZE==8
	if (v<0x100000000LL)
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, (asn1SccUint32)v, negate);
	else {
		int nBits;
		asn1SccUint32 hi = (asn1SccUint32)(v >> 32);
		asn1SccUint32 lo = (asn1SccUint32)v;
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, hi, negate);

		/*bug !!!!*/
		if (negate)
			lo = ~lo;
		nBits = GetNumberOfBitsForNonNegativeInteger(lo);
		BitStream_AppendNBitZero(pBitStrm, 32 - nBits);
		BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, lo, 0);
	}
#else
	BitStream_EncodeNonNegativeInteger32Neg(pBitStrm, v, negate);
#endif
}

int GetNumberOfBitsForNonNegativeInteger32(asn1SccUint32 v)
{
	int ret = 0;

	if (v<0x100) {
		ret = 0;
	}
	else if (v<0x10000) {
		ret = 8;
		v >>= 8;
	}
	else if (v<0x1000000) {
		ret = 16;
		v >>= 16;
	}
	else {
		ret = 24;
		v >>= 24;
	}
	while (v>0) {
		v >>= 1;
		ret++;
	}
	return ret;
}

int GetNumberOfBitsForNonNegativeInteger(asn1SccUint v)
{
#if WORD_SIZE==8
	if (v<0x100000000LL)
		return GetNumberOfBitsForNonNegativeInteger32((asn1SccUint32)v);
	else {
		asn1SccUint32 hi = (asn1SccUint32)(v >> 32);
		return 32 + GetNumberOfBitsForNonNegativeInteger32(hi);
	}
#else
	return GetNumberOfBitsForNonNegativeInteger32(v);
#endif
}

int GetLengthInBytesOfUInt(asn1SccUint64 v)
{
	int ret = 0;
	asn1SccUint32 v32 = (asn1SccUint32)v;
#if WORD_SIZE==8 || FP_WORD_SIZE==8
	if (v>0xFFFFFFFF) {
		ret = 4;
		v32 = (asn1SccUint32)(v >> 32);
	}
#endif

	if (v32<0x100)
		return ret + 1;
	if (v32<0x10000)
		return ret + 2;
	if (v32<0x1000000)
		return ret + 3;
	return ret + 4;
}

static int GetLengthSIntHelper(asn1SccUint v)
{
	int ret = 0;
	asn1SccUint32 v32 = (asn1SccUint32)v;
#if WORD_SIZE==8
	if (v>0x7FFFFFFF) {
		ret = 4;
		v32 = (asn1SccUint32)(v >> 32);
	}
#endif

	if (v32 <= 0x7F)
		return ret + 1;
	if (v32 <= 0x7FFF)
		return ret + 2;
	if (v32 <= 0x7FFFFF)
		return ret + 3;
	return ret + 4;
}

int GetLengthInBytesOfSInt(asn1SccSint v)
{
	if (v >= 0)
		return GetLengthSIntHelper((asn1SccUint)v);

	return GetLengthSIntHelper((asn1SccUint)(-(v + 1)));
}



void BitStream_EncodeConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v, asn1SccSint min, asn1SccSint max)
{
	int nRangeBits;
	int nBits;
	asn1SccUint range;
	assert(min <= max);
	range = (asn1SccUint)max - (asn1SccUint)min;
	if (!range)
		return;
	nRangeBits = GetNumberOfBitsForNonNegativeInteger(range);
	nBits = GetNumberOfBitsForNonNegativeInteger((asn1SccUint)v - (asn1SccUint)min);
	BitStream_AppendNBitZero(pBitStrm, nRangeBits - nBits);
	BitStream_EncodeNonNegativeInteger(pBitStrm, (asn1SccUint)v - (asn1SccUint)min);
}

void BitStream_EncodeConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint v, asn1SccUint min, asn1SccUint max)
{
	int nRangeBits;
	int nBits;
	asn1SccUint range;
	assert(min <= v);
	assert(v <= max);
	range = (asn1SccUint)(max - min);
	if (!range)
		return;
	nRangeBits = GetNumberOfBitsForNonNegativeInteger(range);
	nBits = GetNumberOfBitsForNonNegativeInteger(v - min);
	BitStream_AppendNBitZero(pBitStrm, nRangeBits - nBits);
	BitStream_EncodeNonNegativeInteger(pBitStrm, v - min);
}


flag BitStream_DecodeConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v, asn1SccSint min, asn1SccSint max)
{
	asn1SccUint uv;
	int nRangeBits;
	asn1SccUint range = (asn1SccUint)max - (asn1SccUint)min;

	ASSERT_OR_RETURN_FALSE(min <= max);


	*v = 0;
	if (!range) {
		*v = min;
		return TRUE;
	}

	nRangeBits = GetNumberOfBitsForNonNegativeInteger(range);


	if (BitStream_DecodeNonNegativeInteger(pBitStrm, &uv, nRangeBits))
	{
		if (uv > range)
			return FALSE;
		*v = uint2int(uv + (asn1SccUint)min, WORD_SIZE);
		return TRUE;
	}
	return FALSE;
}

flag BitStream_DecodeConstraintWholeNumberInt8(BitStream* pBitStrm, int8_t* v, int8_t min, int8_t max)
{
    asn1SccSint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &bv, min, max);
    *v = (int8_t)bv;
    return ret;
}

flag BitStream_DecodeConstraintWholeNumberInt16(BitStream* pBitStrm, int16_t* v, int16_t min, int16_t max)
{
    asn1SccSint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &bv, min, max);
    *v = (int16_t)bv;
    return ret;
}

flag BitStream_DecodeConstraintWholeNumberInt32(BitStream* pBitStrm, int32_t* v, int32_t min, int32_t max)
{
    asn1SccSint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &bv, min, max);
    *v = (int32_t)bv;
    return ret;
}


flag BitStream_DecodeConstraintPosWholeNumberUInt8(BitStream* pBitStrm, uint8_t* v, uint8_t min, uint8_t max)
{
    asn1SccUint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, &bv, min, max);
    *v = (uint8_t)bv;
    return ret;
}

flag BitStream_DecodeConstraintPosWholeNumberUInt16(BitStream* pBitStrm, uint16_t* v, uint16_t min, uint16_t max)
{
    asn1SccUint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, &bv, min, max);
    *v = (uint16_t)bv;
    return ret;
}


flag BitStream_DecodeConstraintPosWholeNumberUInt32(BitStream* pBitStrm, uint32_t* v, uint32_t min, uint32_t max)
{
    asn1SccUint bv = 0;
    flag ret;
    ret = BitStream_DecodeConstraintPosWholeNumber(pBitStrm, &bv, min, max);
    *v = (uint32_t)bv;
    return ret;
}




flag BitStream_DecodeConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint* v, asn1SccUint min, asn1SccUint max)
{
	asn1SccUint uv;
	int nRangeBits;
	asn1SccUint range = max - min;

	ASSERT_OR_RETURN_FALSE(min <= max);


	*v = 0;
	if (!range) {
		*v = min;
		return TRUE;
	}

	nRangeBits = GetNumberOfBitsForNonNegativeInteger(range);

	if (BitStream_DecodeNonNegativeInteger(pBitStrm, &uv, nRangeBits))
	{
		if (uv > range)
			return FALSE;
		*v = uv + min;
		return TRUE;
	}
	return FALSE;
}


void BitStream_EncodeSemiConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v, asn1SccSint min)
{
	int nBytes;
	assert(v >= min);
	nBytes = GetLengthInBytesOfUInt(((asn1SccUint)v - (asn1SccUint)min));

	/* encode length */
	BitStream_EncodeConstraintWholeNumber(pBitStrm, nBytes, 0, 255); /*8 bits, first bit is always 0*/
																	 /* put required zeros*/
	BitStream_AppendNBitZero(pBitStrm, nBytes * 8 - GetNumberOfBitsForNonNegativeInteger(((asn1SccUint)v - (asn1SccUint)min)));
	/*Encode number */
	BitStream_EncodeNonNegativeInteger(pBitStrm, ((asn1SccUint)v - (asn1SccUint)min));
}

void BitStream_EncodeSemiConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint v, asn1SccUint min)
{
	int nBytes;
	assert(v >= min);
	nBytes = GetLengthInBytesOfUInt(v - min);

	/* encode length */
	BitStream_EncodeConstraintWholeNumber(pBitStrm, nBytes, 0, 255); /*8 bits, first bit is always 0*/
																	 /* put required zeros*/
	BitStream_AppendNBitZero(pBitStrm, nBytes * 8 - GetNumberOfBitsForNonNegativeInteger(v - min));
	/*Encode number */
	BitStream_EncodeNonNegativeInteger(pBitStrm, (v - min));
}


flag BitStream_DecodeSemiConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v, asn1SccSint min)
{
	asn1SccSint nBytes;
	int i;
	asn1SccUint decoded = 0;
	*v = 0;
	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nBytes, 0, 255))
		return FALSE;
	if (nBytes < 1 || nBytes > WORD_SIZE)
		return FALSE;
	for (i = 0; i<nBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		decoded = (decoded << 8) | b;
	}
	if (decoded > (MAX_INT >> 1) - (asn1SccUint)min) return FALSE;
	*v = uint2int(decoded + (asn1SccUint)min, WORD_SIZE);
	return TRUE;
}

flag BitStream_DecodeSemiConstraintPosWholeNumber(BitStream* pBitStrm, asn1SccUint* v, asn1SccUint min)
{
	asn1SccSint nBytes;
	int i;
	*v = 0;
	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nBytes, 0, 255))
		return FALSE;
	if (nBytes < 1 || nBytes > WORD_SIZE)
		return FALSE;
	for (i = 0; i<nBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		*v = (*v << 8) | b;
	}
	if (*v > MAX_INT - min) return FALSE;
	*v += min;
	return TRUE;
}


void BitStream_EncodeUnConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint v)
{
	int nBytes = GetLengthInBytesOfSInt(v);

	/* encode length */
	BitStream_EncodeConstraintWholeNumber(pBitStrm, nBytes, 0, 255); /*8 bits, first bit is always 0*/

	if (v >= 0) {
		BitStream_AppendNBitZero(pBitStrm, nBytes * 8 - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)v));
		BitStream_EncodeNonNegativeInteger(pBitStrm, (asn1SccUint)(v));
	}
	else {
		BitStream_AppendNBitOne(pBitStrm, nBytes * 8 - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)(-(v + 1))));
		BitStream_EncodeNonNegativeIntegerNeg(pBitStrm, (asn1SccUint)(-(v + 1)), 1);
	}
}

flag BitStream_DecodeUnConstraintWholeNumber(BitStream* pBitStrm, asn1SccSint* v)
{
	asn1SccSint nBytes;
	int i;
	flag valIsNegative;
	asn1SccUint decoded;


	if (!BitStream_DecodeConstraintWholeNumber(pBitStrm, &nBytes, 0, 255))
		return FALSE;
	if (nBytes < 1 || nBytes > WORD_SIZE)
		return FALSE;

	valIsNegative = BitStream_PeekBit(pBitStrm);

	decoded = valIsNegative ? MAX_INT : 0;

	for (i = 0; i<nBytes; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		decoded = (decoded << 8) | b;
	}
	*v = uint2int(decoded, WORD_SIZE);

	return TRUE;
}



#ifndef INFINITY
#ifdef __GNUC__
#define INFINITY (__builtin_inf())
#endif
#endif

/*
Bynary encoding will be used
REAL = M*B^E
where
M = S*N*2^F

ENCODING is done within three parts
part 1 is 1 byte header
part 2 is 1 or more byte for exponent
part 3 is 3 or more byte for mantissa (N)

First byte
S :0-->+, S:1-->-1
Base will be always be 2 (implied by 6th and 5th bit which are zero)
ab: F  (0..3)
cd:00 --> 1 byte for exponent as 2's complement
cd:01 --> 2 byte for exponent as 2's complement
cd:10 --> 3 byte for exponent as 2's complement
cd:11 --> 1 byte for encoding the length of the exponent, then the expoent

8 7 6 5 4 3 2 1
+-+-+-+-+-+-+-+-+
|1|S|0|0|a|b|c|d|
+-+-+-+-+-+-+-+-+
*/

#if FP_WORD_SIZE==8

#define ExpoBitMask  0x7FF0000000000000ULL
#define MantBitMask  0x000FFFFFFFFFFFFFULL
#define MantBitMask2 0xFFE0000000000000ULL
#define MantisaExtraBit 0x0010000000000000ULL
#else

#define ExpoBitMask  0x7F800000U
#define MantBitMask  0x007FFFFFU
#define MantBitMask2 0xF0000000U
#define MantisaExtraBit 0x00800000U

#endif


void CalculateMantissaAndExponent(asn1Real d, int* exponent, asn1SccUint64* mantissa)
{

#if FP_WORD_SIZE==8
	union {
		asn1Real in;
		asn1SccUint64 out;
	} double2uint;
	asn1SccUint64 ll = 0;
#else
	union {
		asn1Real in;
		asn1SccUint32 out;
	} double2uint;
	asn1SccUint32 ll = 0;
#endif

	double2uint.in = d;
	ll = double2uint.out;

	*exponent = 0;
	*mantissa = 0;

#if FP_WORD_SIZE==8
	* exponent = (int)(((ll & ExpoBitMask) >> 52) - 1023 - 52);
	*mantissa = ll & MantBitMask;
#else
	*exponent = (int)(((ll & ExpoBitMask) >> 23) - 127 - 23);

	*mantissa = ll & MantBitMask;
#endif
	if ((ll & ExpoBitMask) != 0)
		(*mantissa) |= MantisaExtraBit;
	else if (*mantissa != 0) {
		/* a subnormal number: no hidden bit, the exponent of the smallest normal number; shifted to a mantissa of full length */
		(*exponent)++;
		while (((*mantissa) & MantisaExtraBit) == 0) { (*mantissa) <<= 1; (*exponent)--; }
	}
}

asn1Real GetDoubleByMantissaAndExp(asn1SccMantissa mantissa, int exponent)
{
#ifdef USE_LDEXP
	return (asn1Real)ldexp((double)mantissa, exponent);
#else
	asn1Real ret = (asn1Real)mantissa;
	if (mantissa == 0)
		return 0.0;
	if (exponent > DBL_MAX_EXP) return INFINITY;
	if (exponent < -(DBL_MAX_EXP + DBL_MANT_DIG + (int)sizeof(asn1SccMantissa) * 8)) return 0.0;
	while (exponent > 0) { ret *= 2.0; exponent--; }
	while (exponent < 0) { ret /= 2.0; exponent++; }
	return ret;
#endif
}




void BitStream_EncodeReal(BitStream* pBitStrm, asn1Real v)
{
	byte header = 0x80;
	int nExpLen;
	int nManLen;
	int exponent;
	asn1SccUint64 mantissa;

	if (isnan(v)) {
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 1, 0, 0xFF);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0x42, 0, 0xFF);
		return;
	}

	if (v == 0.0)
	{
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0, 0, 0xFF);
		return;
	}
	if (v == -0.0) {
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 1, 0, 0xFF);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0x43, 0, 0xFF);
		return;
    }

	if (v == INFINITY)
	{
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 1, 0, 0xFF);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0x40, 0, 0xFF);
		return;
	}

	if (v == -INFINITY)
	{
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 1, 0, 0xFF);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0x41, 0, 0xFF);
		return;
	}

	if (v < 0) {
		header |= 0x40;
		v = -v;
	}

	CalculateMantissaAndExponent(v, &exponent, &mantissa);
	nExpLen = GetLengthInBytesOfSInt(exponent);
	nManLen = GetLengthInBytesOfUInt(mantissa);
	assert(nExpLen <= 3);
	if (nExpLen == 2)
		header |= 1;
	else if (nExpLen == 3)
		header |= 2;


	/* encode length */
	BitStream_EncodeConstraintWholeNumber(pBitStrm, 1 + nExpLen + nManLen, 0, 0xFF);

	/* encode header */
	BitStream_EncodeConstraintWholeNumber(pBitStrm, header, 0, 0xFF);

	/* encode exponent */
	if (exponent >= 0) {
		BitStream_AppendNBitZero(pBitStrm, nExpLen * 8 - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)exponent));
		BitStream_EncodeNonNegativeInteger(pBitStrm, (asn1SccUint)exponent);
	}
	else {
		BitStream_AppendNBitOne(pBitStrm, nExpLen * 8 - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)(-(exponent + 1))));
		BitStream_EncodeNonNegativeIntegerNeg(pBitStrm, (asn1SccUint)(-(exponent + 1)), 1);
	}


	/* encode mantissa */
#if FP_WORD_SIZE > WORD_SIZE
	/* asn1SccUint is too short for the mantissa of a double */
	while (nManLen > 0) { nManLen--; BitStream_AppendByte(pBitStrm, (byte)(mantissa >> (nManLen * 8)), FALSE); }
#else
	BitStream_AppendNBitZero(pBitStrm, nManLen * 8 - GetNumberOfBitsForNonNegativeInteger((asn1SccUint)(mantissa)));
	BitStream_EncodeNonNegativeInteger(pBitStrm, mantissa);
#endif

}

flag DecodeRealAsBinaryEncoding(BitStream* pBitStrm, int length, byte header, asn1Real* v);

flag BitStream_DecodeReal(BitStream* pBitStrm, asn1Real* v)
{
	byte header;
	byte length;

	if (!BitStream_ReadByte(pBitStrm, &length))
		return FALSE;
	if (length == 0)
	{
		*v = 0.0;
		return TRUE;
	}

	if (!BitStream_ReadByte(pBitStrm, &header))
		return FALSE;
	if (header >= 0x40 && header <= 0x43 && length != 1)
		return FALSE;

	if (header == 0x40)
	{
		*v = INFINITY;
		return TRUE;
	}

	if (header == 0x41)
	{
		*v = -INFINITY;
		return TRUE;
	}

	if (header == 0x42) {
        *v = NAN;
        return TRUE;
    }

	if (header == 0x43) {
        *v = -0.0;
        return TRUE;
    }

	return DecodeRealAsBinaryEncoding(pBitStrm, length - 1, header, v);
}


flag DecodeRealAsBinaryEncoding(BitStream* pBitStrm, int length, byte header, asn1Real* v)
{
	int sign = 1;
	/*int base=2;*/
	int F;
	unsigned factor = 1;
	int expLen;
	int exponent;
	asn1SccUint32 exponentBits;
	asn1SccSint64 scaledExponent;
	flag expIsNegative = FALSE;
	int expFactor = 1;
	asn1SccMantissa N = 0;
	int i;
	if ((header & 0x80) == 0 || (header & 0x30) == 0x30)
		return FALSE;

	if (header & 0x40)
		sign = -1;
	if (header & 0x10) {
		/*base = 8;*/
		expFactor = 3;
	}
	else if (header & 0x20) {
		/*base = 16;*/
		expFactor = 4;
	}

	F = (header & 0x0C) >> 2;
	factor <<= F;

	expLen = (header & 0x03) + 1;
	if (expLen == 4) {
		byte explicitLength;
		if (length < 1 || !BitStream_ReadByte(pBitStrm, &explicitLength)) return FALSE;
		length--;
		expLen = explicitLength;
	}

	if (expLen < 1 || expLen > 4 || expLen >= length || length - expLen > (int)sizeof(N))
		return FALSE;
	expIsNegative = BitStream_PeekBit(pBitStrm);
	exponentBits = expIsNegative ? UINT32_MAX : 0;
	for (i = 0; i<expLen; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		exponentBits = (exponentBits << 8) | b;
	}
	exponent = expIsNegative ? -(int)(~exponentBits) - 1 : (int)exponentBits;

	length -= expLen;

	for (i = 0; i<length; i++) {
		byte b = 0;
		if (!BitStream_ReadByte(pBitStrm, &b))
			return FALSE;
		N = N << 8 | b;
	}


	/*  *v = N*factor * pow(base,exp);*/
	(void)factor;
	scaledExponent = (asn1SccSint64)expFactor * exponent + F;
	if (scaledExponent > DBL_MAX_EXP) *v = N == 0 ? 0.0 : INFINITY;
	else if (scaledExponent < -(DBL_MAX_EXP + DBL_MANT_DIG + (int)sizeof(asn1SccMantissa) * 8)) *v = 0.0;
	else *v = GetDoubleByMantissaAndExp(N, (int)scaledExponent);

	if (sign<0)
		*v = -(*v);


	return TRUE;
}

int BitStream_checkBitPatternPresent(BitStream* pBitStrm, const byte bit_terminated_pattern[], size_t bit_terminated_pattern_size_in_bits)
{
	long tmp_currentByte = pBitStrm->currentByte;
	int tmp_currentBit = pBitStrm->currentBit;
	byte tmp_byte;
#ifdef ASN1SCC_STREAMING
	if (pBitStrm->fetchDataPrm != NULL) return Acn_Pattern_Check(pBitStrm, bit_terminated_pattern, bit_terminated_pattern_size_in_bits); /* the window can reach into the next chunks */
#endif
	int i = 0;
	if (pBitStrm->currentByte * 8 + pBitStrm->currentBit + (long)bit_terminated_pattern_size_in_bits > pBitStrm->count * 8)
		return 0;

	while (bit_terminated_pattern_size_in_bits >= 8) {
		if (!BitStream_ReadByte(pBitStrm, &tmp_byte))
			return 0;
		bit_terminated_pattern_size_in_bits -= 8;
		if (bit_terminated_pattern[i] != tmp_byte) {
			pBitStrm->currentByte = tmp_currentByte;
			pBitStrm->currentBit = tmp_currentBit;
			return 1;
		}

		i++;
	}

	if (bit_terminated_pattern_size_in_bits > 0) {
		if (!BitStream_ReadPartialByte(pBitStrm, &tmp_byte, (byte)bit_terminated_pattern_size_in_bits))
			return FALSE;
		tmp_byte = (byte)(tmp_byte << (8 - bit_terminated_pattern_size_in_bits));

		if (bit_terminated_pattern[i] != tmp_byte) {
			pBitStrm->currentByte = tmp_currentByte;
			pBitStrm->currentBit = tmp_currentBit;
			return 1;
		}
	}

	return 2;
}


flag BitStream_ReadBits_nullterminated(BitStream* pBitStrm, const byte bit_terminated_pattern[], size_t bit_terminated_pattern_size_in_bits, byte* BuffToWrite, int nMaxReadBits, int *bitsRead)
{

	int checkBitPatternPresentResult = 0;
	*bitsRead = 0;
	int ret = TRUE;
	flag bitVal;
	BitStream tmpStrm;
	BitStream_Init(&tmpStrm, BuffToWrite, nMaxReadBits % 8 == 0 ? nMaxReadBits / 8 : nMaxReadBits / 8 + 1);
	while (ret && (*bitsRead < nMaxReadBits) && ((checkBitPatternPresentResult = BitStream_checkBitPatternPresent(pBitStrm, bit_terminated_pattern, bit_terminated_pattern_size_in_bits)) == 1))
	{
		ret = BitStream_ReadBit(pBitStrm, &bitVal);
		if (ret) {
			BitStream_AppendBit(&tmpStrm, bitVal);
			*bitsRead += 1;
		}
	}
	if (ret && (*bitsRead == nMaxReadBits) && (checkBitPatternPresentResult == 1)) {
		checkBitPatternPresentResult = BitStream_checkBitPatternPresent(pBitStrm, bit_terminated_pattern, bit_terminated_pattern_size_in_bits);
	}

	return ret && (checkBitPatternPresentResult == 2);
}


flag BitStream_EncodeOctetString_no_length (BitStream* pBitStrm, const byte* arr, int nCount) {
	int cb = pBitStrm->currentBit;
	//int i1;
	flag ret = TRUE;
	if (BITSTREAM_FROZEN(pBitStrm) || nCount < 0 || pBitStrm->currentByte < 0 || pBitStrm->currentByte > pBitStrm->count) {
		pBitStrm->overflow = TRUE;
		return FALSE;
	}

	if (cb == 0) {
#ifdef ASN1SCC_STREAMING
		int remainingBytesToSend = nCount;
		while (remainingBytesToSend > 0) {
			if (pBitStrm->currentByte >= pBitStrm->count) {
				pBitStrm->overflow = TRUE;
				return FALSE;
			}
			int currentBatch =
				pBitStrm->currentByte + remainingBytesToSend <= pBitStrm->count ?
				remainingBytesToSend :
				pBitStrm->count - pBitStrm->currentByte;

			memcpy(&pBitStrm->buf[pBitStrm->currentByte], arr, currentBatch);
			arr += currentBatch;
			pBitStrm->currentByte += currentBatch;
			bitstream_push_data_if_required(pBitStrm);
			remainingBytesToSend -= currentBatch;
		}
#else
		ret = nCount <= pBitStrm->count - pBitStrm->currentByte;
		if (ret) {
			memcpy(&pBitStrm->buf[pBitStrm->currentByte], arr, nCount);
			pBitStrm->currentByte += nCount;
		} else {
			pBitStrm->overflow = TRUE;
		}
#endif

	}
	else {
		ret = BitStream_AppendByteArray(pBitStrm, arr, (size_t) nCount);
/*
		for (i1 = 0; (i1 < (int)nCount) && ret; i1++)
		{
			ret = BitStream_AppendByte0(pBitStrm, arr[i1]);
		}
*/		
	}

	return ret;
}

flag BitStream_DecodeOctetString_no_length(BitStream* pBitStrm, byte* arr, int nCount) {
    int cb = pBitStrm->currentBit;
    //int i1;
	flag ret=TRUE;
	if (nCount < 0 || pBitStrm->currentByte < 0 || pBitStrm->currentByte > pBitStrm->count)
		return FALSE;

    if (cb == 0) {
#ifdef ASN1SCC_STREAMING
        int remainingBytesToRead = nCount;
        while (remainingBytesToRead > 0) {
            if (pBitStrm->currentByte >= pBitStrm->count)
                return FALSE;
            int currentBatch =
                pBitStrm->currentByte + remainingBytesToRead <= pBitStrm->count ?
                remainingBytesToRead :
                pBitStrm->count - pBitStrm->currentByte;

            memcpy(arr, &pBitStrm->buf[pBitStrm->currentByte], currentBatch);
            arr += currentBatch;
            pBitStrm->currentByte += currentBatch;
            bitstream_fetch_data_if_required(pBitStrm);
            remainingBytesToRead -= currentBatch;
        }
#else
        ret = nCount <= pBitStrm->count - pBitStrm->currentByte;
        if (ret) {
            memcpy(arr, &pBitStrm->buf[pBitStrm->currentByte], nCount);
            pBitStrm->currentByte += nCount;
        }
#endif

    }
    else {
		ret = BitStream_ReadByteArray(pBitStrm, arr, nCount);
        //for (i1 = 0; (i1 < nCount) && ret; i1++)
        //{
        //    ret = BitStream_ReadByte(pBitStrm, &arr[i1]);
        //}
    }

	return ret;
}



flag BitStream_EncodeOctetString_fragmentation(BitStream* pBitStrm, const byte* arr, int nCount) {
	int i1;
	int nRemainingItemsVar1 = nCount;
	int nCurBlockSize1 = 0;
	int nCurOffset1 = 0;
	flag ret = nCount >= 0;

	while (nRemainingItemsVar1 >= 0x4000 && ret)
	{
		if (nRemainingItemsVar1 >= 0x10000)
		{
			nCurBlockSize1 = 0x10000;
			BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC4, 0, 0xFF);
		}
		else if (nRemainingItemsVar1 >= 0xC000)
		{
			nCurBlockSize1 = 0xC000;
			BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC3, 0, 0xFF);
		}
		else if (nRemainingItemsVar1 >= 0x8000)
		{
			nCurBlockSize1 = 0x8000;
			BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC2, 0, 0xFF);
		}
		else
		{
			nCurBlockSize1 = 0x4000;
			BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC1, 0, 0xFF);
		}

		for (i1 = nCurOffset1; (i1 < nCurBlockSize1 + nCurOffset1) && ret; i1++)
		{
			ret = BitStream_AppendByte0(pBitStrm, arr[i1]);
		}
		nCurOffset1 += nCurBlockSize1;
		nRemainingItemsVar1 -= nCurBlockSize1;
	}
	if (ret) {
		if (nRemainingItemsVar1 <= 0x7F)
			BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemainingItemsVar1, 0, 0xFF);
		else
		{
			BitStream_AppendBit(pBitStrm, 1);
			BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemainingItemsVar1, 0, 0x7FFF);
		}

		for (i1 = nCurOffset1; i1 < (nCurOffset1 + nRemainingItemsVar1) && ret; i1++)
		{
			ret = BitStream_AppendByte0(pBitStrm, arr[i1]);
		}
	}
	return ret;
}

flag BitStream_DecodeOctetString_fragmentation(BitStream* pBitStrm, byte* arr, int* nCount, asn1SccSint asn1SizeMax) {
	flag ret = TRUE;

	int i1;
	asn1SccSint nLengthTmp1 = 0;
	asn1SccSint nRemainingItemsVar1 = 0;
	asn1SccSint nCurBlockSize1 = 0;
	asn1SccSint nCurOffset1 = 0;

	ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nRemainingItemsVar1, 0, 0xFF);
	if (ret) {
		while (ret && (nRemainingItemsVar1 & 0xC0) == 0xC0)
		{
			if (nRemainingItemsVar1 == 0xC4)
				nCurBlockSize1 = 0x10000;
			else if (nRemainingItemsVar1 == 0xC3)
				nCurBlockSize1 = 0xC000;
			else if (nRemainingItemsVar1 == 0xC2)
				nCurBlockSize1 = 0x8000;
			else if (nRemainingItemsVar1 == 0xC1)
				nCurBlockSize1 = 0x4000;
			else {
				ret =  FALSE;
			}
			if (ret) {
				ret = nCurOffset1 + nCurBlockSize1 <= asn1SizeMax;
				for (i1 = (int)nCurOffset1; ret && (i1 < (int)(nCurOffset1 + nCurBlockSize1)); i1++)
				{
					ret = BitStream_ReadByte(pBitStrm, &(arr[i1]));
				}

				if (ret) {
					nLengthTmp1 += (long)nCurBlockSize1;
					nCurOffset1 += nCurBlockSize1;
					ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nRemainingItemsVar1, 0, 0xFF);
				}
			}
		}
		if (ret) {
			if ((nRemainingItemsVar1 & 0x80)>0)
			{
				asn1SccSint len2;
				nRemainingItemsVar1 <<= 8;
				ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &len2, 0, 0xFF);
				if (ret) {
					nRemainingItemsVar1 |= len2;
					nRemainingItemsVar1 &= 0x7FFF;
				}
			}
			ret = ret && (nCurOffset1 + nRemainingItemsVar1 <= asn1SizeMax);
			if (ret) {
				for (i1 = (int)nCurOffset1; ret && (i1 < (int)(nCurOffset1 + nRemainingItemsVar1)); i1++)
				{
					ret = BitStream_ReadByte(pBitStrm, &(arr[i1]));
				}
				if (ret) {
					nLengthTmp1 += (long)nRemainingItemsVar1;

					if ((nLengthTmp1 >= 1) && (nLengthTmp1 <= asn1SizeMax)) {
						*nCount = (int)nLengthTmp1;

					}
					else {
						ret = FALSE;  /*COVERAGE_IGNORE*/
					}

				}
			}
		}
	}

	return ret;
}
void BitStream_EncodeGeneralLength(BitStream* pBitStrm, const byte* arr, int nCount, int nUnitBits) {
	/* X.691 10.9.3.8: nCount units (octets: nUnitBits = 8, bits: 1) in parts of 64K, 48K, 32K or 16K units (header
	   octets C4 .. C1) while 16K or more remain, then the length of the last part (one or two octets) and its units */
	int nOffset = 0;
	int nRemaining = nCount;
	while (nRemaining >= 0x4000) {
		int nBlocks = nRemaining >= 0x10000 ? 4 : nRemaining / 0x4000;
		int nPart = nBlocks * 0x4000;
		BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC0 + nBlocks, 0, 0xFF);
		BitStream_AppendBits(pBitStrm, &arr[(nOffset * nUnitBits) / 8], nPart * nUnitBits);
		nOffset += nPart;
		nRemaining -= nPart;
	}
	if (nRemaining <= 0x7F) {
		BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemaining, 0, 0xFF);
	} else {
		BitStream_AppendBit(pBitStrm, 1);
		BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemaining, 0, 0x7FFF);
	}
	BitStream_AppendBits(pBitStrm, &arr[(nOffset * nUnitBits) / 8], nRemaining * nUnitBits);
}
flag BitStream_DecodeGeneralLength(BitStream* pBitStrm, byte* arr, int* pCount, int nMax, int nUnitBits) {
	/* X.691 10.9.3.8: parts of 16K .. 64K units (headers C1 .. C4), then the last part (length below 128 in one octet,
	   128 .. 16K - 1 in two); every part is checked against the maximum (nMax units, the size of arr) before it is read */
	int nOffset = 0;
	flag bLast = FALSE;
	flag bShortFragment = FALSE;
	flag ret = TRUE;
	while (ret && !bLast) {
		asn1SccSint nHeader = 0;
		asn1SccSint nPart = 0;
		ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nHeader, 0, 0xFF);
		if (ret) {
			if (nHeader < 0x80) {
				nPart = nHeader;
				bLast = TRUE;
			} else if (nHeader < 0xC0) {
				asn1SccSint nLow = 0;
				ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nLow, 0, 0xFF);
				nPart = ((nHeader & 0x3F) << 8) | nLow;
				ret = ret && nPart >= 0x80; /* X.691 10.9.3.6: a shorter length takes one octet */
				bLast = TRUE;
			} else {
				/* X.691 10.9.3.8.1: a part of 16K .. 48K units is the last fragment, only the final length follows */
				ret = !bShortFragment && nHeader >= 0xC1 && nHeader <= 0xC4;
				bShortFragment = nHeader != 0xC4;
				nPart = (nHeader & 0x07) * 0x4000;
			}
		}
		ret = ret && nPart <= nMax - nOffset;
		if (ret) {
			ret = BitStream_ReadBits(pBitStrm, &arr[(nOffset * nUnitBits) / 8], (int)nPart * nUnitBits);
			nOffset += (int)nPart;
		}
	}
	*pCount = nOffset;
	return ret;
}
flag BitStream_EncodeContainingOctets(BitStream* pBitStrm, const byte* arr, int nBits, int nMaxOctets) {
	/* OCTET STRING (CONTAINING X), X.691 10.1.3: the nBits of the encoding of X padded to whole octets (arr holds
	   zeros after them), an empty encoding as one zero octet; general length in octets */
	int nCount = nBits > 0 ? (nBits + 7) / 8 : 1;
	flag ret = nBits >= 0 && nCount <= nMaxOctets;
	if (ret) {
		BitStream_EncodeGeneralLength(pBitStrm, arr, nCount, 8);
		ret = !pBitStrm->overflow;
	} else {
		pBitStrm->overflow = TRUE;   /* the contents do not fit their maximum: the encoder fails with ERR_BITSTREAM_OVERFLOW */
	}
	return ret;
}
flag BitStream_EncodeOctetString(BitStream* pBitStrm, const byte* arr, int nCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax) {
	flag ret= (nCount >= asn1SizeMin && nCount <= asn1SizeMax);

	if (ret) {
		if (asn1SizeMax < 65536) {
			if (asn1SizeMin != asn1SizeMax) {
				BitStream_EncodeConstraintWholeNumber(pBitStrm, nCount, asn1SizeMin, asn1SizeMax);
			}
			ret = BitStream_EncodeOctetString_no_length(pBitStrm, arr, nCount);
		}
		else {
			ret = BitStream_EncodeOctetString_fragmentation(pBitStrm, arr, nCount);
		}
	}


	return ret;
}

flag BitStream_DecodeOctetString(BitStream* pBitStrm, byte* arr, int* nCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax) {
	flag ret = TRUE;
	if (asn1SizeMax < 65536) {
		asn1SccSint nCountL;
		if (asn1SizeMin < asn1SizeMax) {
			ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nCountL, asn1SizeMin, asn1SizeMax);
		}
		else {
			ret = TRUE;
			nCountL = asn1SizeMin;
		}
		*nCount = (int)nCountL;
		ret = ret && (nCountL >= asn1SizeMin && nCountL <= asn1SizeMax);
		if (ret) {
			ret = BitStream_DecodeOctetString_no_length(pBitStrm, arr, *nCount);
		}
	}
	else {
		ret = BitStream_DecodeOctetString_fragmentation(pBitStrm, arr, nCount, asn1SizeMax);
	}
	return ret;
}
flag BitStream_DecodeContainingOctets(BitStream* pBitStrm, byte* arr, int* pCount, int nMaxOctets) {
	/* any length up to the maximum, also 0: the decoder of X decides on the contents */
	return BitStream_DecodeGeneralLength(pBitStrm, arr, pCount, nMaxOctets, 8);
}
flag BitStream_EncodeContainingBits(BitStream* pBitStrm, const byte* arr, int nBits, int nMaxBits) {
	/* BIT STRING (CONTAINING X), X.691 10.1.3: as for an OCTET STRING, the general length in bits */
	int nCount = (nBits > 0 ? (nBits + 7) / 8 : 1) * 8;
	flag ret = nBits >= 0 && nCount <= nMaxBits;
	if (ret) {
		BitStream_EncodeGeneralLength(pBitStrm, arr, nCount, 1);
		ret = !pBitStrm->overflow;
	} else {
		pBitStrm->overflow = TRUE;   /* the contents do not fit their maximum: the encoder fails with ERR_BITSTREAM_OVERFLOW */
	}
	return ret;
}
flag BitStream_EncodeBitString(BitStream* pBitStrm, const byte* arr, int nCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax) {
	if (asn1SizeMax < 65536) {
		if (asn1SizeMin != asn1SizeMax) {
			BitStream_EncodeConstraintWholeNumber(pBitStrm, nCount, asn1SizeMin, asn1SizeMax);
		}
		BitStream_AppendBits(pBitStrm, arr, nCount);
	}
	else {
		asn1SccSint nRemainingItemsVar1;
		asn1SccSint nCurBlockSize1;
		asn1SccSint nCurOffset1;
		nRemainingItemsVar1 = nCount;
		nCurBlockSize1 = 0;
		nCurOffset1 = 0;
		while (nRemainingItemsVar1 >= 0x4000 )
		{
			if (nRemainingItemsVar1 >= 0x10000)
			{
				nCurBlockSize1 = 0x10000;
				BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC4, 0, 0xFF);
			}
			else if (nRemainingItemsVar1 >= 0xC000)
			{
				nCurBlockSize1 = 0xC000;
				BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC3, 0, 0xFF);
			}
			else if (nRemainingItemsVar1 >= 0x8000)
			{
				nCurBlockSize1 = 0x8000;
				BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC2, 0, 0xFF);
			}
			else
			{
				nCurBlockSize1 = 0x4000;
				BitStream_EncodeConstraintWholeNumber(pBitStrm, 0xC1, 0, 0xFF);
			}

			BitStream_AppendBits(pBitStrm, &arr[nCurOffset1 / 8], (int)nCurBlockSize1);
			nCurOffset1 += nCurBlockSize1;
			nRemainingItemsVar1 -= nCurBlockSize1;
		}

		if (nRemainingItemsVar1 <= 0x7F)
			BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemainingItemsVar1, 0, 0xFF);
		else
		{
			BitStream_AppendBit(pBitStrm, 1);
			BitStream_EncodeConstraintWholeNumber(pBitStrm, nRemainingItemsVar1, 0, 0x7FFF);
		}

		BitStream_AppendBits(pBitStrm, &arr[nCurOffset1 / 8], (int)nRemainingItemsVar1);
	}

	return TRUE;

}

flag BitStream_DecodeBitString(BitStream* pBitStrm, byte* arr, int* pCount, asn1SccSint asn1SizeMin, asn1SccSint asn1SizeMax) {
	flag ret = TRUE;
	if (asn1SizeMax < 65536) {
		asn1SccSint nCount;
		if (asn1SizeMin != asn1SizeMax) {
			ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nCount, asn1SizeMin, asn1SizeMax);
		}
		else {
			nCount = asn1SizeMin;
		}
		if (ret) {
			*pCount = (int)nCount;
			ret = BitStream_ReadBits(pBitStrm, arr, *pCount);
		}
	}
	else {
		asn1SccSint nLengthTmp1;
		asn1SccSint nRemainingItemsVar1;
		asn1SccSint nCurBlockSize1;
		asn1SccSint nCurOffset1;

		nRemainingItemsVar1 = 0;
		nCurBlockSize1 = 0;
		nCurOffset1 = 0;
		nLengthTmp1 = 0;
		ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nRemainingItemsVar1, 0, 0xFF);
		if (ret) {
			while (ret && (nRemainingItemsVar1 & 0xC0) == 0xC0)
			{
				if (nRemainingItemsVar1 == 0xC4)
					nCurBlockSize1 = 0x10000;
				else if (nRemainingItemsVar1 == 0xC3)
					nCurBlockSize1 = 0xC000;
				else if (nRemainingItemsVar1 == 0xC2)
					nCurBlockSize1 = 0x8000;
				else if (nRemainingItemsVar1 == 0xC1)
					nCurBlockSize1 = 0x4000;
				else {
					return FALSE; /*COVERAGE_IGNORE*/
				}
				if (nCurOffset1 + nCurBlockSize1 > asn1SizeMax)
				{
					return FALSE; /*COVERAGE_IGNORE*/
				}

				ret = BitStream_ReadBits(pBitStrm, &arr[nCurOffset1 / 8], (int)nCurBlockSize1);

				if (ret) {
					nLengthTmp1 += (long)nCurBlockSize1;
					nCurOffset1 += nCurBlockSize1;
					ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &nRemainingItemsVar1, 0, 0xFF);
				}
			}
			if (ret) {
				if ((nRemainingItemsVar1 & 0x80)>0)
				{
					asn1SccSint len2;
					nRemainingItemsVar1 <<= 8;
					ret = BitStream_DecodeConstraintWholeNumber(pBitStrm, &len2, 0, 0xFF);
					if (ret) {
						nRemainingItemsVar1 |= len2;
						nRemainingItemsVar1 &= 0x7FFF;
					}
				}
				ret = ret && (nCurOffset1 + nRemainingItemsVar1 <= asn1SizeMax);
				if (ret) {
					ret = BitStream_ReadBits(pBitStrm, &arr[nCurOffset1 / 8], (int)nRemainingItemsVar1);
					if (ret) {
						nLengthTmp1 += (long)nRemainingItemsVar1;

						if ((nLengthTmp1 >= 1) && (nLengthTmp1 <= asn1SizeMax)) {
							*pCount = (int)nLengthTmp1;
						} else {
							ret = FALSE;  /*COVERAGE_IGNORE*/
						}

					}
				}
			}
		}
	}
	return ret;
}
flag BitStream_DecodeContainingBits(BitStream* pBitStrm, byte* arr, int* pCount, int nMaxBits) {
	/* any number of bits up to the maximum, also one that is not a multiple of 8 */
	return BitStream_DecodeGeneralLength(pBitStrm, arr, pCount, nMaxBits, 1);
}
#ifdef ASN1SCC_STREAMING
void bitstream_fetch_data_if_required(BitStream* pStrm) {
	Acn_Pattern_Leave(pStrm); if (pStrm->currentByte == pStrm->count && pStrm->fetchDataPrm != NULL) {
		pStrm->chunkBase += (unsigned long)pStrm->count; fetchData(pStrm, pStrm->fetchDataPrm);
		pStrm->currentByte = 0;
	}
}
void* Acn_Region_SuspendFetch(BitStream* pBitStrm) { void* pPrm = pBitStrm->fetchDataPrm; /* --acn-v2 CONTAINING region decoded in place: no fetch while count is narrowed to the region (it must lie in the current chunk); see Docs/c-streaming.md */ pBitStrm->fetchDataPrm = NULL; return pPrm; }
void Acn_Region_ResumeFetch(BitStream* pBitStrm, void* pPrm, flag bFetch) { pBitStrm->fetchDataPrm = pPrm; /* after the region (count and position restored): if it was decoded and ended at the end of the chunk, fetch the next one, as a read would have (not after count = 0, the end of the data) */ if (bFetch && pBitStrm->count != 0) { bitstream_fetch_data_if_required(pBitStrm); } }
flag Acn_Pattern_Stage(BitStream* pBitStrm, long nNeed) {
	/* Makes nNeed octets from the position readable at laBuf[0]: the octets of the current view and of the copied
	   chunks after it (each keeps its own end in laEnd), then the octets of the chunk the stream holds, then those of
	   the next chunks. Before each fetch the stream is put back on the callback's own buffer, at its end. FALSE at
	   the end of the data (count 0 before nNeed octets), with the stream at the end of the last chunk. The caller
	   guarantees nNeed <= ASN1SCC_PATTERN_WINDOW. */
	byte ends[ASN1SCC_PATTERN_WINDOW];
	int nSeg = 0;
	long n = 0;
	long nLastEnd = 0;
	unsigned long base = pBitStrm->chunkBase + (unsigned long)pBitStrm->currentByte;
	byte* rb;
	long rc;
	long rp;
	unsigned long rbase;
	if (pBitStrm->laSeg != 0) {
		/* the view is copied octets: move them and those of the later chunks to the front (n <= src) */
		long src = (long)(pBitStrm->buf - pBitStrm->laBuf) + pBitStrm->currentByte;
		int k;
		for (k = pBitStrm->laCur; k < pBitStrm->laSeg; k++) {
			while (src < pBitStrm->laEnd[k])
				pBitStrm->laBuf[n++] = pBitStrm->laBuf[src++];
			if (n > nLastEnd) {
				ends[nSeg++] = (byte)n;
				nLastEnd = n;
			}
		}
		/* then the chunk fetched last, from its start (its first octets follow laEnd[laSeg - 1]) */
		rb = pBitStrm->laRealBuf;
		rc = pBitStrm->laRealCount;
		rp = 0;
		rbase = pBitStrm->chunkBase - (unsigned long)(pBitStrm->buf - pBitStrm->laBuf) + (unsigned long)src;
	} else {
		rb = pBitStrm->buf;
		rc = pBitStrm->count;
		rp = pBitStrm->currentByte;
		rbase = pBitStrm->chunkBase;
	}
	while (n < nNeed && rp < rc)
		pBitStrm->laBuf[n++] = rb[rp++];
	while (n < nNeed && rc != 0) {
		/* every octet left in this chunk is copied */
		if (n > nLastEnd) {
			ends[nSeg++] = (byte)n;
			nLastEnd = n;
		}
		pBitStrm->buf = rb;
		pBitStrm->count = rc;
		pBitStrm->currentByte = rc;
		pBitStrm->laSeg = 0;
		pBitStrm->chunkBase = rbase + (unsigned long)rc; fetchData(pBitStrm, pBitStrm->fetchDataPrm);
		pBitStrm->currentByte = 0;
		rb = pBitStrm->buf;
		rc = pBitStrm->count;
		rbase = pBitStrm->chunkBase;
		rp = 0;
		while (n < nNeed && rp < rc)
			pBitStrm->laBuf[n++] = rb[rp++];
	}
	pBitStrm->laSeg = 0;
	if (n < nNeed || nSeg == 0) {
		/* end of the data (the stream stays at the end of the last chunk), or every octet is in the chunk fetched */
		pBitStrm->buf = rb;
		pBitStrm->count = rc;
		pBitStrm->currentByte = n < nNeed ? rc : 0;
		pBitStrm->chunkBase = rbase;
		return n >= nNeed;
	}
	memcpy(pBitStrm->laEnd, ends, (size_t)nSeg);
	pBitStrm->laSeg = nSeg;
	pBitStrm->laCur = 0;
	pBitStrm->laRealBuf = rb;
	pBitStrm->laRealCount = rc;
	pBitStrm->buf = pBitStrm->laBuf;
	pBitStrm->count = ends[0];
	pBitStrm->currentByte = 0;
	pBitStrm->chunkBase = base;
	return TRUE;
}
int Acn_Pattern_Check(BitStream* pBitStrm, const byte pattern[], size_t nBits) {
	/* The termination pattern check with a fetch callback: 0 = the data ends before the pattern (or the pattern does
	   not fit the look-ahead window), 1 = not the pattern (position unchanged), 2 = the pattern, consumed. The octets
	   it covers may lie in the next chunks: they are copied first (Acn_Pattern_Stage). */
	long nNeed;
	long k;
	if (nBits > (size_t)ASN1SCC_PATTERN_WINDOW * 8 - (size_t)pBitStrm->currentBit)
		return 0;
	nNeed = ((long)nBits + pBitStrm->currentBit + 7) / 8;
	if (pBitStrm->count - pBitStrm->currentByte < nNeed && !Acn_Pattern_Stage(pBitStrm, nNeed))
		return 0;
	for (k = 0; k < (long)nBits; k++) {
		long b = pBitStrm->currentBit + k;
		if (((pBitStrm->buf[pBitStrm->currentByte + b / 8] >> (7 - b % 8)) & 1) != ((pattern[k / 8] >> (7 - k % 8)) & 1))
			return 1;
	}
	k = pBitStrm->currentBit + (long)nBits;
	pBitStrm->currentByte += k / 8;
	pBitStrm->currentBit = (int)(k % 8);
	bitstream_fetch_data_if_required(pBitStrm);
	return 2;
}
void bitstream_push_data_if_required(BitStream* pStrm) {
	if (pStrm->currentByte == pStrm->count && pStrm->pushDataPrm != NULL) {
		pStrm->chunkBase += (unsigned long)pStrm->count; pushData(pStrm, pStrm->pushDataPrm);
		pStrm->currentByte = 0;
		/* the encoder skips zero bits and padding without writing them (BitStream_AppendNBitZero) */
		memset(pStrm->buf, 0x0, (size_t)pStrm->count);
	}
}
#endif


flag BitStream_DecodeReal_fp32(BitStream* pBitStrm, float* v)
{
	asn1Real rv = 0;
	flag ret = BitStream_DecodeReal(pBitStrm, &rv);
	*v = (float)rv;
	return ret;
}

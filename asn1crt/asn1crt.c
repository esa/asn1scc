#include <string.h>
#include <assert.h>
#include <math.h>
#include <float.h>

#include "asn1crt.h"

#if WORD_SIZE==8
const asn1SccUint64 ber_aux[] = { 
    0xFF,
    0xFF00,
    0xFF0000,
    0xFF000000U,
    0xFF00000000ULL,
    0xFF0000000000ULL,
    0xFF000000000000ULL,
    0xFF00000000000000ULL };
#else
const asn1SccUint32 ber_aux[] = {
    0xFF,
    0xFF00,
    0xFF0000,
    0xFF000000U };
#endif

asn1SccUint int2uint(asn1SccSint v) {
    return (asn1SccUint)v;
}

asn1SccSint uint2int(asn1SccUint v, int uintSizeInBytes) {
    int i;
    asn1SccUint tmp = 0x80;
    if (uintSizeInBytes < 1 || uintSizeInBytes > WORD_SIZE)
        return 0;
    flag bIsNegative = (v & (tmp << ((uintSizeInBytes - 1) * 8)))>0;
    if (!bIsNegative)
        return (asn1SccSint)v;
    for (i = WORD_SIZE - 1; i >= uintSizeInBytes; i--)
        v |= ber_aux[i];
    return -(asn1SccSint)(~v) - 1;
}

int GetCharIndex(char ch, byte Set[], int setLen)
{
    int i=0;
    for(i=0; i<setLen; i++)
        if (ch == Set[i])
            return i;
    return 0;
}

/*ASN1SCC_REAL_BEGIN*/
flag Asn1Real_Equal(const asn1Real Left, asn1Real Right) {
    if (Left == Right) {
        return true;
    } else if (Left == 0.0) {
        return Right == 0.0;
    } else if ((Left > 0.0 && Right < 0.0) || (Left < 0.0 && Right > 0.0)) {
        return false;
    } else if (fabs(Left) > fabs(Right)) {
        return fabs(Right) / fabs(Left) >= 0.99999;
    }else {
        return fabs(Left) / fabs(Right) >= 0.99999;
    }
}
/*ASN1SCC_REAL_END*/

int binarySearch(const asn1SccSint arr[], int size, asn1SccSint value) {
    int low = 0;
    int high = size - 1;
    while (low <= high) {
        int mid = low + (high - low) / 2; // This prevents overflow.
        if (arr[mid] == value)
            return mid; // Value found
        else if (arr[mid] < value)
            low = mid + 1; // Search the right half
        else
            high = mid - 1; // Search the left half
    }
    return -1; // Value not found
}

int linearSearch(const asn1SccSint arr[], int size, asn1SccSint value) {
    for (int i = 0; i < size; i++) {
        if (arr[i] == value)
            return i; // Value found
    }
    return -1; // Value not found
}
size_t Asn1Scc_StrLen(const char* str, size_t nMax)
{
    /* the length of a string value of at most nMax characters, reading no more than nMax + 1 characters: nMax + 1
       when none of them is the terminating NUL (a char[nMax + 1] array without it has no C length) */
    size_t n = 0;
    while (n <= nMax && str[n] != '\0') {
        n++;
    }
    return n;
}
size_t Asn1Scc_StringLengthUpTo(const char* str, size_t nMax)
{
    /* the length of a string value clamped to nMax, reading no more than nMax characters: what an encoder writes,
       never more than the maximum, also for a char array without its terminating NUL */
    size_t n = 0;
    while (n < nMax && str[n] != '\0') {
        n++;
    }
    return n;
}
/*

#######                                      ###
#     # #####       # ######  ####  #####     #  #####  ###### #    # ##### # ###### # ###### #####
#     # #    #      # #      #    #   #       #  #    # #      ##   #   #   # #      # #      #    #
#     # #####       # #####  #        #       #  #    # #####  # #  #   #   # #####  # #####  #    #
#     # #    #      # #      #        #       #  #    # #      #  # #   #   # #      # #      #####
#     # #    # #    # #      #    #   #       #  #    # #      #   ##   #   # #      # #      #   #
####### #####   ####  ######  ####    #      ### #####  ###### #    #   #   # #      # ###### #    #

Object Identifier

*/

void ObjectIdentifier_Init(Asn1ObjectIdentifier *pVal) {
	int i;
	for (i = 0; i < OBJECT_IDENTIFIER_MAX_LENGTH; i++) {
		pVal->values[i] = 0;
	}
	pVal->nCount = 0;
}

flag ObjectIdentifier_isValid(const Asn1ObjectIdentifier *pVal) {
	/* X.660: the second arc is limited to 39 only below the first arc 2; the encoder adds 80 to it there
	   (X.690 8.19.4), and the sum must fit in an asn1SccUint */
	return (pVal->nCount >= 2) && (pVal->nCount <= OBJECT_IDENTIFIER_MAX_LENGTH) &&
		(pVal->values[0] <= 2) && (pVal->values[1] <= (pVal->values[0] == 2 ? MAX_INT - 80 : 39));
}

flag RelativeOID_isValid(const Asn1ObjectIdentifier *pVal) {
	return pVal->nCount > 0 && pVal->nCount <= OBJECT_IDENTIFIER_MAX_LENGTH;
}

flag ObjectIdentifier_equal(const Asn1ObjectIdentifier *pVal1, const Asn1ObjectIdentifier *pVal2) {
	int i;
	if ((pVal1 != NULL) && (pVal2 != NULL) && pVal1->nCount == pVal2->nCount && pVal1->nCount <= OBJECT_IDENTIFIER_MAX_LENGTH) {
		flag ret = true;
		for (i = 0; i < pVal1->nCount && ret; i++)
		{
			ret = (pVal1->values[i] == pVal2->values[i]);
		}
		return ret;
	}
	else {
		return FALSE;
	}
}

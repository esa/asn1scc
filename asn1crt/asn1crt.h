#ifndef ASN1SCC_ASN1CRT_H_
#define ASN1SCC_ASN1CRT_H_

#include <stddef.h>


#ifdef  __cplusplus
extern "C" {
#  include <cstdint>
#  include <cinttypes>
	/* C99 check */
#elif (defined(__STDC_VERSION__) && __STDC_VERSION__ >= 199901L) || _MSC_VER >= 1900
#  include <stdbool.h>
#  include <stdint.h>
#  include <inttypes.h>
#else /* No C++ nor C99 */
#  ifndef _MSC_VER
typedef unsigned char bool;
#    define true 1u
#    define false 0u
#  endif /* _MSC_VER */

typedef unsigned char uint8_t;

typedef int int32_t;
typedef unsigned int uint32_t;

typedef long long int64_t;
typedef unsigned long long uint64_t;

#endif	/* C++/C99 */

#ifndef NULL
#define NULL	0
#endif

#ifndef TRUE
#define TRUE	true
#endif

#ifndef FALSE
#define FALSE	false
#endif

#ifndef WORD_SIZE
#define WORD_SIZE	8
#endif

#ifndef FP_WORD_SIZE
#define FP_WORD_SIZE	8
#endif

#ifndef NO_OF_BITS_IN_BYTE
#define NO_OF_BITS_IN_BYTE 8
#endif

#ifndef NO_OF_BYTES_IN_INT16
#define NO_OF_BYTES_IN_INT16 (sizeof(int16_t))	// 2
#endif

#ifndef NO_OF_BYTES_IN_INT32
#define NO_OF_BYTES_IN_INT32 (sizeof(int32_t))	// 4
#endif

#ifndef NO_OF_BITS_IN_INT16 
#define NO_OF_BITS_IN_INT16 (NO_OF_BYTES_IN_INT16 * NO_OF_BITS_IN_BYTE)	// 16
#endif

#ifndef NO_OF_BITS_IN_INT32 
#define NO_OF_BITS_IN_INT32 (NO_OF_BYTES_IN_INT32 * NO_OF_BITS_IN_BYTE)	// 32
#endif

#ifndef PRId32
#define PRId32 "d"
#endif

#ifndef PRId64
#define PRId64 "lld"
#endif

#ifndef PRIu32
#define PRIu32 "u"
#endif

#ifndef PRIu64
#define PRIu64 "llu"
#endif

#define OBJECT_IDENTIFIER_MAX_LENGTH	20


/*ASN1SCC_REAL_BEGIN*/
typedef float asn1Real32;
typedef double asn1Real64;
/*ASN1SCC_REAL_END*/

typedef uint8_t byte;

typedef int32_t asn1SccSint32;
typedef uint32_t asn1SccUint32;

typedef int64_t asn1SccSint64;
typedef uint64_t asn1SccUint64;

#if WORD_SIZE==8
typedef asn1SccUint64 asn1SccUint;
typedef asn1SccSint64 asn1SccSint;
#define ASN1SCC_PRId PRId64
#define ASN1SCC_PRIu PRIu64
#else
typedef asn1SccUint32 asn1SccUint;
typedef asn1SccSint32 asn1SccSint;
#define ASN1SCC_PRId PRId32
#define ASN1SCC_PRIu PRIu32
#endif

asn1SccUint int2uint(asn1SccSint v);
asn1SccSint uint2int(asn1SccUint v, int uintSizeInBytes);

/*ASN1SCC_REAL_BEGIN*/
#if FP_WORD_SIZE==8
typedef asn1Real64 asn1Real;
typedef asn1SccUint64 asn1SccMantissa; /* of a decoded REAL: a double has 53 bits, also with -wordSize 4 */
#else
typedef asn1Real32 asn1Real;
typedef asn1SccUint asn1SccMantissa;
#endif
/*ASN1SCC_REAL_END*/

#if WORD_SIZE==8
#define MAX_INT 0xFFFFFFFFFFFFFFFFULL
#else
#define MAX_INT 0xFFFFFFFFU
#endif

/*ASN1SCC_REAL_BEGIN*/
#ifdef _MSC_VER
#  ifndef INFINITY
#    define INFINITY (DBL_MAX+DBL_MAX)
#  endif
#  ifndef NAN
#    define NAN (INFINITY-INFINITY)
#  endif
#endif
/*ASN1SCC_REAL_END*/

typedef bool flag;

typedef char NullType;

struct BitStream_t;

//typedef void(*PushDataFnc)(struct BitStream_t* pThis, void* pushDataPrm);
//typedef void(*FetchDataFnc)(struct BitStream_t* pThis, void* fetchDataPrm);

#ifdef ASN1SCC_STREAMING
/* Octets a termination pattern check can look ahead through the fetch callback. A pattern of up to
   8 * (ASN1SCC_PATTERN_WINDOW - 1) bits fits from any bit position; a longer one that does not fit from the position
   where it is checked is not looked for (the decode fails). At most 255. */
#ifndef ASN1SCC_PATTERN_WINDOW
#define ASN1SCC_PATTERN_WINDOW 16
#endif
#if ASN1SCC_PATTERN_WINDOW < 2 || ASN1SCC_PATTERN_WINDOW > 255
#error "ASN1SCC_PATTERN_WINDOW must be 2 .. 255"
#endif
#endif
typedef struct BitStream_t {
	uint8_t* buf;
	long count;
	long currentByte;
	/* Next available bit for writting.
	Possible vallues 0..7, 0 is most significant
	bit of current byte*/
	int currentBit;
	//PushDataFnc pushData;
	void* pushDataPrm;
	//FetchDataFnc fetchData;
	void* fetchDataPrm;
	/* Bits of the last byte of the view (buf[count - 1]) that lie outside it, 0..7: the view ends at bit
	   count * 8 - unusedTailBits. 0 (set when a buffer is attached or initialized) = it ends at a byte
	   boundary. Only the 'size deduced' decoders read it; an --acn-v2 OCTET STRING CONTAINING region that
	   does not start at a byte boundary ends inside a byte and sets it while its contents are decoded. */
	int unusedTailBits;
	/* TRUE after an encoder write did not fit in the buffer (count bytes): that write wrote nothing and did not
	   move the position, and no later write or position move is made (the stream is frozen there). The encoder
	   returns FALSE, with ERR_BITSTREAM_OVERFLOW or with the code of a check that failed on what the refused write
	   left behind: test this member to recognise a buffer that was too short. FALSE when a buffer is attached or
	   initialized; a stream reused without that keeps it. */
	flag overflow;
	/* Where align-to-next counts from, as a bit position modulo 32: 0 (set when a buffer is attached or initialized)
	   = the start of the buffer. While the contents of an --acn-v2 OCTET / BIT STRING CONTAINING are encoded or
	   decoded in place, the generated code sets it to the first bit of the contents and restores it after them, so an
	   alignment inside the contents counts from their start, as when they are encoded alone (Issue 307). A stream
	   that does not come from the initialization or attach functions must have it 0 (e.g. a zeroed struct). */
	int alignOrigin;
#ifdef ASN1SCC_STREAMING
	/* Octets of the message before buf[0]: the chunks pushed or fetched so far, counted modulo 2^N (only its value
	   modulo 4, equality and small differences are used). Alignment counts from the start of the message, and a saved
	   position of another chunk is refused (see Docs/c-streaming.md). 0 when a buffer is attached or initialized; a
	   stream that does not come from those functions must have it 0 (e.g. a zeroed struct). */
	unsigned long chunkBase;
	/* Look-ahead of a termination pattern through the fetch callback (see Docs/c-streaming.md). A pattern check
	   that needs octets of the next chunks copies the rest of the current view and the first octets of the next
	   chunks into laBuf; laEnd[k] is the end in laBuf of the octets of the k-th of these chunks (k < laSeg; the
	   first one can be the end of the chunk the stream was in), and the octets after laEnd[laSeg - 1] are a copy of
	   the first octets of laRealBuf (the chunk fetched last, still held by the stream). While laSeg != 0 the view
	   (buf, count) is the part of laBuf from the laCur-th chunk, so a view never runs over the end of a chunk;
	   chunkBase keeps counting from the start of the message. laSeg is 0 when a buffer is attached or initialized
	   (a stream that does not come from those functions must have it 0). */
	uint8_t laBuf[ASN1SCC_PATTERN_WINDOW];
	uint8_t laEnd[ASN1SCC_PATTERN_WINDOW];
	int laSeg;
	int laCur;
	uint8_t* laRealBuf;
	long laRealCount;
#endif
} BitStream;
/* sets chunkBase to 0 in a streaming build, nothing otherwise (written on an existing line: no line moves) */
#ifdef ASN1SCC_STREAMING
#define ASN1SCC_RESET_CHUNK_BASE(p) (p)->chunkBase = 0; (p)->laSeg = 0;
#define ASN1SCC_CHUNK_BASE_MOD4(p) ((long)((p)->chunkBase % 4))
#else
#define ASN1SCC_RESET_CHUNK_BASE(p)
#define ASN1SCC_CHUNK_BASE_MOD4(p) 0L
#endif





typedef struct {
	uint8_t* buf;
	long count;
	long currentByte;
	flag EncodeWhiteSpace;
} ByteStream;

typedef struct {
	int TokenID;
	char Value[100];
} Token;

typedef struct {
	char Name[50];
	char Value[100];
} XmlAttribute;

typedef struct {
	XmlAttribute attrs[20];
	int nCount;
} XmlAttributeArray;

typedef struct {
	int nCount;
	asn1SccUint values[OBJECT_IDENTIFIER_MAX_LENGTH];
} Asn1ObjectIdentifier;

#define ERR_INSUFFICIENT_DATA	101
#define ERR_INCORRECT_PER_STREAM	102
#define ERR_INVALID_CHOICE_ALTERNATIVE	103
#define ERR_INVALID_ENUM_VALUE	104
#define ERR_INVALID_XML_FILE	200
#define ERR_INVALID_BER_FILE	201
#define ERR_BER_LENGTH_MISMATCH	202
#define ERR_ACN_DET_CONSISTENCY_MISMATCH	203
/* An encoder write did not fit in the buffer, or the encoding of the contents of an OCTET / BIT STRING
   (CONTAINING ...) was longer than its maximum. Negative: no error code of the generated code has this value. */
#define ERR_BITSTREAM_OVERFLOW	(-1)

/* The encoder writes are bound-checked unless ASN1SCC_UNCHECKED_WRITES is defined when every unit is compiled;
   that option restores the unchecked writes of earlier versions, which the automatic tests do not cover. */
#ifndef ASN1SCC_UNCHECKED_WRITES
#define ASN1SCC_CHECKED_WRITES
#endif

int GetCharIndex(char ch, uint8_t allowedCharSet[], int setLen);

/*ASN1SCC_REAL_BEGIN*/
flag Asn1Real_Equal(asn1Real Left, asn1Real Right);
/*ASN1SCC_REAL_END*/
size_t Asn1Scc_StrLen(const char* str, size_t nMax);
size_t Asn1Scc_StringLengthUpTo(const char* str, size_t nMax);

/**
 * Performs a binary search on a sorted array to find the index of a given value.
 *
 * @param arr The sorted array to search.
 * @param size The size of the array.
 * @param value The value to search for.
 * @return The index of the value if found, -1 otherwise.
 */
int binarySearch(const asn1SccSint arr[], int size, asn1SccSint value);

/**
 * Performs a linear search on an array to find a specific value.
 *
 * @param arr The array to be searched.
 * @param size The size of the array.
 * @param value The value to be searched for.
 * @return The index of the value if found, or -1 if not found.
 */
int linearSearch(const asn1SccSint arr[], int size, asn1SccSint value);

void ObjectIdentifier_Init(Asn1ObjectIdentifier* pVal);
flag ObjectIdentifier_equal(const Asn1ObjectIdentifier* pVal1, const Asn1ObjectIdentifier* pVal2);
flag ObjectIdentifier_isValid(const Asn1ObjectIdentifier* pVal);
flag RelativeOID_isValid(const Asn1ObjectIdentifier* pVal);

/* Time Classes
	Asn1LocalTime,					// TIME-OF-DAY  ::= TIME(SETTINGS "Basic=Time Time=HMS Local-or-UTC=L")
	Asn1UtcTime,					//                  TIME(SETTINGS "Basic=Time Time=HMS Local-or-UTC=Z")
	Asn1LocalTimeWithTimeZone,		//                  TIME(SETTINGS "Basic=Time Time=HMS Local-or-UTC=LD")
	Asn1Date,						//  DATE ::=        TIME(SETTINGS "Basic=Date Date=YMD Year=Basic")
	Asn1Date_LocalTime,				//  DATE-TIME   ::= TIME(SETTINGS "Basic=Date-Time Date=YMD Year=Basic Time=HMS Local-or-UTC=L")
	Asn1Date_UtcTime,				// 			        TIME(SETTINGS "Basic=Date-Time Date=YMD Year=Basic Time=HMS Local-or-UTC=Z")
	Asn1Date_LocalTimeWithTimeZone	//                  TIME(SETTINGS "Basic=Date-Time Date=YMD Year=Basic Time=HMS Local-or-UTC=LD")
*/
typedef struct {
	int sign;		//-1 or +1
	int hours;
	int mins;
} Asn1TimeZone;

typedef struct {
	int hours;
	int mins;
	int secs;
	int fraction;
	Asn1TimeZone tz;
} Asn1TimeWithTimeZone;

typedef struct {
	int hours;
	int mins;
	int secs;
	int fraction;
} Asn1UtcTime;

typedef struct {
	int hours;
	int mins;
	int secs;
	int fraction;
} Asn1LocalTime;

typedef struct {
	int years;
	int months;
	int days;
} Asn1Date;

typedef struct {
	Asn1Date	   date;
	Asn1LocalTime  time;
} Asn1DateLocalTime;

typedef struct {
	Asn1Date	 date;
	Asn1UtcTime  time;
} Asn1DateUtcTime;

typedef struct {
	Asn1Date	 date;
	Asn1TimeWithTimeZone  time;
} Asn1DateTimeWithTimeZone;

typedef enum {
	Asn1TC_LocalTimeStamp,
	Asn1TC_UtcTimeStamp,
	Asn1TC_LocalTimeTZStamp
} Asn1TimeZoneClass;

typedef asn1SccUint BerTag;

#if WORD_SIZE==8
extern const asn1SccUint64 ber_aux[];
#else
extern const asn1SccUint32 ber_aux[];
#endif

#define CHECK_BIT_STREAM(pBitStrm)		assert((pBitStrm)->currentByte*8+(pBitStrm)->currentBit<=(pBitStrm)->count*8)

// check if nBits still have space in pBitStrm (only for non streaming mode)
#ifndef ASN1SCC_STREAMING
#define CHECK_BIT_STREAM_PRE(pBitStrm, nBits)	assert( (long)((pBitStrm)->currentByte * 8 + (pBitStrm)->currentBit + (nBits)) <= ((pBitStrm)->count * 8))
#else
#define CHECK_BIT_STREAM_PRE(pBitStrm, nBits) ((void)pBitStrm)
#endif

#ifdef _MSC_VER
#pragma warning( disable : 4127)
#endif

#define ASSERT_OR_RETURN_FALSE(_Expression) do { assert(_Expression); if (!(_Expression)) return FALSE;} while(0)

#ifdef  __cplusplus
}
#endif


#endif

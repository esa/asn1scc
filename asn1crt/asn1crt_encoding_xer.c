#include <stdio.h>
#include <string.h>
#include <assert.h>
#include <math.h>
#include <float.h>
#include <ctype.h>
#include <stdlib.h>
#include <inttypes.h>
#include <errno.h>

#include "asn1crt_encoding_xer.h"

char* Int2String(asn1SccSint v) {
	static char tmp[256];
	snprintf(tmp, sizeof(tmp), "%" ASN1SCC_PRId, v);
	return tmp;
}

char* UInt2String(asn1SccUint v) {
	static char tmp[256];
	snprintf(tmp, sizeof(tmp), "%" ASN1SCC_PRIu, v);
	return tmp;
}

/*ASN1SCC_REAL_BEGIN*/
char* Double2String(double v) {
	if (isnan(v))
		return "NaN";
	if (isinf(v))
		return v < 0 ? "-INF" : "INF";
	if (v == 0)
		return "0";

	static char tmp[256];
	int exponent = 0;

	while (fabs(v) >= 10) {
		v /= 10;
		exponent++;
	}

	while (fabs(v) < 1) {
		v *= 10;
		exponent--;
	}

	if (fabs(fabs(v) - llabs((asn1SccSint)v)) < 1e-17) {
		snprintf(tmp, sizeof(tmp), "%.1fE%d", v, exponent);
	}
	else {
		snprintf(tmp, sizeof(tmp), "%.17gE%d", v, exponent);
	}

	return tmp;
}
/*ASN1SCC_REAL_END*/

flag GetNextChar(ByteStream* pStrm, char* c) {
	if (pStrm->currentByte < 0 || pStrm->currentByte >= pStrm->count)
		return FALSE;
	*c = (char)pStrm->buf[pStrm->currentByte];
	pStrm->currentByte++;
	return TRUE;
}

void PushBackChar(ByteStream* pStrm)
{
	pStrm->currentByte--;
	assert(pStrm->currentByte >= 0);
}

flag ByteStream_PutSpace(ByteStream* pStrm, int level)
{
	int i;
	int len = 2 * level;

	if (!pStrm->EncodeWhiteSpace)
		return TRUE;

	if (level<0)
		return TRUE;
	if (pStrm->currentByte + len >= pStrm->count)
		return FALSE;

	for (i = 0; i< len; i++) {
		pStrm->buf[pStrm->currentByte] = ' ';
		pStrm->currentByte++;
	}
	return TRUE;
}

flag ByteStream_PutNL(ByteStream* pStrm)
{
	if (!pStrm->EncodeWhiteSpace)
		return TRUE;

	if (pStrm->currentByte >= pStrm->count)
		return FALSE;

	pStrm->buf[pStrm->currentByte] = '\n';
	pStrm->currentByte++;
	return TRUE;
}

flag ByteStream_AppendString(ByteStream* pStrm, const char* v)
{
	size_t len = strlen(v);
	if (pStrm->currentByte < 0 || pStrm->currentByte >= pStrm->count ||
		len >= (size_t)(pStrm->count - pStrm->currentByte))
		return FALSE;

	memcpy(&pStrm->buf[pStrm->currentByte], v, len + 1);
	pStrm->currentByte += (long)len;
	return TRUE;
}



#define WORD_ID 1000

flag isPartOfID(char c) {
	if (isalpha((unsigned char)c))
		return TRUE;
	if (isdigit((unsigned char)c))
		return TRUE;
	if (c == '.')
		return TRUE;
	if (c == '+')
		return TRUE;
	if (c == '-')
		return TRUE;
	if (c == '_')
		return TRUE;

	return FALSE;
}

Token NT(ByteStream* pByteStrm) {
	Token ret;
	const char spChrs[] = { '<', '>', '/', '=', '"', 0 };
	char *tmp;
	size_t written = 0;
	memset(&ret, 0x0, sizeof(Token));
	if (pByteStrm->currentByte < 0)
		return ret;

	while (pByteStrm->currentByte < pByteStrm->count && isspace(pByteStrm->buf[pByteStrm->currentByte]))
		pByteStrm->currentByte++;

	if (pByteStrm->currentByte >= pByteStrm->count)
		return ret;

	if (pByteStrm->currentByte + 1 < pByteStrm->count &&
		(pByteStrm->buf[pByteStrm->currentByte] == '<') && (pByteStrm->buf[pByteStrm->currentByte + 1] == '?')) {
		pByteStrm->currentByte++;
		while (pByteStrm->currentByte < pByteStrm->count &&
			!((pByteStrm->buf[pByteStrm->currentByte - 1] == '?') && (pByteStrm->buf[pByteStrm->currentByte] == '>')))
			pByteStrm->currentByte++;
		pByteStrm->currentByte++;
		while (pByteStrm->currentByte < pByteStrm->count && isspace(pByteStrm->buf[pByteStrm->currentByte]))
			pByteStrm->currentByte++;
	}

	if (pByteStrm->currentByte >= pByteStrm->count)
		return ret;

	if (pByteStrm->currentByte + 3 < pByteStrm->count &&
		(pByteStrm->buf[pByteStrm->currentByte] == '<') && (pByteStrm->buf[pByteStrm->currentByte + 1] == '!') && (pByteStrm->buf[pByteStrm->currentByte + 2] == '-') && (pByteStrm->buf[pByteStrm->currentByte + 3] == '-')) {
		pByteStrm->currentByte++;
		pByteStrm->currentByte++;
		while (pByteStrm->currentByte < pByteStrm->count &&
			!((pByteStrm->buf[pByteStrm->currentByte - 2] == '-') && (pByteStrm->buf[pByteStrm->currentByte - 1] == '-') && (pByteStrm->buf[pByteStrm->currentByte] == '>')))
			pByteStrm->currentByte++;
		pByteStrm->currentByte++;
		while (pByteStrm->currentByte < pByteStrm->count && isspace(pByteStrm->buf[pByteStrm->currentByte]))
			pByteStrm->currentByte++;
	}

	if (pByteStrm->currentByte >= pByteStrm->count)
		return ret;

	tmp = strchr(spChrs, pByteStrm->buf[pByteStrm->currentByte]);
	if (tmp != NULL) {
		ret.TokenID = pByteStrm->buf[pByteStrm->currentByte];
		ret.Value[0] = (char)pByteStrm->buf[pByteStrm->currentByte];
		pByteStrm->currentByte++;
		return ret;
	}

	tmp = &ret.Value[0];
	while (pByteStrm->currentByte < pByteStrm->count &&
		isPartOfID((char)pByteStrm->buf[pByteStrm->currentByte]) &&
		written < sizeof(ret.Value) - 1) {
		ret.TokenID = WORD_ID;
		*tmp = (char)pByteStrm->buf[pByteStrm->currentByte];
		tmp++;
		written++;
		pByteStrm->currentByte++;
	}


	return ret;
}

Token LA(ByteStream* pByteStrm) {
	long tmp;
	Token ret;
	tmp = pByteStrm->currentByte;

	ret = NT(pByteStrm);

	pByteStrm->currentByte = tmp;

	return ret;
}




/*
Maximum number of attributes an XmlAttributeArray can hold (the capacity of
its fixed-size attrs[] member).
*/
#define MAX_NUM_OF_XML_ATTRIBUTES	((int)(sizeof(((XmlAttributeArray*)0)->attrs) / sizeof(((XmlAttributeArray*)0)->attrs[0])))

/*
Appends one attribute to pAttrArray.

Returns FALSE (and leaves pAttrArray untouched) when the attribute cannot be
stored safely: pAttrArray is NULL (the caller did not provide attribute
storage), the array is already full, or the name/value does not fit in the
fixed-size Name/Value fields. The check must be a run-time check and not an
assert(): the array holds attacker-controlled data and production builds are
compiled with -DNDEBUG.
*/
flag AddAttribute(XmlAttributeArray* pAttrArray, const char* attr, const char* val)
{
	size_t attrLen;
	size_t valLen;

	if (pAttrArray == NULL || attr == NULL || val == NULL)
		return FALSE;
	if (pAttrArray->nCount < 0 || pAttrArray->nCount >= MAX_NUM_OF_XML_ATTRIBUTES)
		return FALSE;

	attrLen = strlen(attr);
	valLen = strlen(val);
	if (attrLen >= sizeof(pAttrArray->attrs[0].Name))
		return FALSE;
	if (valLen >= sizeof(pAttrArray->attrs[0].Value))
		return FALSE;

	memcpy(pAttrArray->attrs[pAttrArray->nCount].Name, attr, attrLen + 1);
	memcpy(pAttrArray->attrs[pAttrArray->nCount].Value, val, valLen + 1);
	pAttrArray->nCount++;
	return TRUE;
}

/*
<elementTag>value</elementTag>
<elementTag/>
*/
flag Xer_EncodePrimitiveElement(ByteStream* pByteStrm, const char* elementTag, const char* value, int *pErrCode, int level)
{
	*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!ByteStream_AppendString(pByteStrm, "<"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, elementTag))
		return FALSE;
	if (value == NULL || strlen(value) == 0) {
		if (!ByteStream_AppendString(pByteStrm, "/"))
			return FALSE;
		if (!ByteStream_AppendString(pByteStrm, ">"))
			return FALSE;
		if (level >= 0)
			if (!ByteStream_PutNL(pByteStrm))
				return FALSE;
		return TRUE;
	}

	if (!ByteStream_AppendString(pByteStrm, ">"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, value))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, "<"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, "/"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, elementTag))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, ">"))
		return FALSE;
	if (level >= 0)
		if (!ByteStream_PutNL(pByteStrm))
			return FALSE;
	*pErrCode = 0;
	return TRUE;
}



/* <elementTag> or <elementTag/>, which has no contents and no end tag (*pEmpty) */
static flag Xer_PrimitiveElementStart(ByteStream* pByteStrm, const char* elementTag, flag* pEmpty, int *pErrCode)
{
	Token t;

	*pEmpty = FALSE;
	*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
	if (elementTag == NULL)
		return FALSE;

	if (NT(pByteStrm).TokenID != '<')
		return FALSE;

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0))
		return FALSE;

	t = NT(pByteStrm);
	if (t.TokenID == '/') {
		*pEmpty = TRUE;
		return NT(pByteStrm).TokenID == '>';
	}
	return t.TokenID == '>';
}

/* </elementTag> */
static flag Xer_PrimitiveElementEnd(ByteStream* pByteStrm, const char* elementTag)
{
	Token t;

	if (NT(pByteStrm).TokenID != '<')
		return FALSE;

	if (NT(pByteStrm).TokenID != '/')
		return FALSE;

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0))
		return FALSE;

	return NT(pByteStrm).TokenID == '>';
}

flag Xer_DecodePrimitiveElement(ByteStream* pByteStrm, const char* elementTag, char* pDecodedValue, size_t maxLen, int *pErrCode)
{
	size_t written = 0;
	flag bEmpty;
	char c;

	*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
	if (maxLen == 0 || pDecodedValue == NULL)
		return FALSE;
	pDecodedValue[0] = '\0';

	if (!Xer_PrimitiveElementStart(pByteStrm, elementTag, &bEmpty, pErrCode))
		return FALSE;
	if (bEmpty)
		return TRUE;

	for (;;) {
		if (!GetNextChar(pByteStrm, &c))
			return FALSE;
		if (c == '<')
			break;
		if (written >= maxLen - 1)
			return FALSE;
		pDecodedValue[written] = c;
		written++;
	}
	pDecodedValue[written] = '\0';
	PushBackChar(pByteStrm);

	return Xer_PrimitiveElementEnd(pByteStrm, elementTag);
}

/* The next digit of an element whose contents are digits and white space. FALSE: no more digits, *pEnd says whether
   the contents are complete (the next character is the '<' of the end tag) or the stream has ended. */
static flag Xer_NextDigit(ByteStream* pByteStrm, char* pDigit, flag* pEnd)
{
	*pEnd = FALSE;
	do {
		if (!GetNextChar(pByteStrm, pDigit))
			return FALSE;
	} while (isspace((unsigned char)*pDigit));

	if (*pDigit != '<')
		return TRUE;
	PushBackChar(pByteStrm);
	*pEnd = TRUE;
	return FALSE;
}



/*
attrName="attrValue"
*/


flag Xer_DecodeAttributes(ByteStream* pByteStrm, XmlAttributeArray* pAttrs, int *pErrCode)
{
	Token t1;
	Token t2;

	while (LA(pByteStrm).TokenID != '>') {
		t1 = NT(pByteStrm);
		if (t1.TokenID != WORD_ID) {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}

		if (NT(pByteStrm).TokenID != '=') {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}

		if (NT(pByteStrm).TokenID != '"') {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}

		t2 = NT(pByteStrm);
		if (t2.TokenID != WORD_ID) {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}

		if (NT(pByteStrm).TokenID != '"') {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}
		/* Fail closed: an attribute that cannot be stored makes the whole document invalid. */
		if (!AddAttribute(pAttrs, t1.Value, t2.Value)) {
			*pErrCode = ERR_INVALID_XML_FILE;
			return FALSE;
		}
	}
	return TRUE;
}


flag Xer_EncodeComplexElementStart(ByteStream* pByteStrm, const char* elementTag, XmlAttributeArray* pAttrs, int *pErrCode, int level)
{
	int i;
	*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
	if (elementTag == NULL || strlen(elementTag) == 0)
		return TRUE;

	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;


	if (!ByteStream_AppendString(pByteStrm, "<"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, elementTag))
		return FALSE;
	if (pAttrs != NULL) {
		for (i = 0; i<pAttrs->nCount; i++) {
			if (!ByteStream_AppendString(pByteStrm, pAttrs->attrs[i].Name))
				return FALSE;
			if (!ByteStream_AppendString(pByteStrm, "="))
				return FALSE;
			if (!ByteStream_AppendString(pByteStrm, "\""))
				return FALSE;
			if (!ByteStream_AppendString(pByteStrm, pAttrs->attrs[i].Value))
				return FALSE;
			if (!ByteStream_AppendString(pByteStrm, "\""))
				return FALSE;
		}
	}

	if (!ByteStream_AppendString(pByteStrm, ">"))
		return FALSE;
	if (level >= 0)
		if (!ByteStream_PutNL(pByteStrm))
			return FALSE;

	return TRUE;
}

flag Xer_DecodeComplexElementStart(ByteStream* pByteStrm, const char* elementTag, XmlAttributeArray* pAttrs, int *pErrCode)
{
	Token t;

	if (elementTag == NULL || strlen(elementTag) == 0)
		return TRUE;

	if (NT(pByteStrm).TokenID != '<') {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0)) {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	if (!Xer_DecodeAttributes(pByteStrm, pAttrs, pErrCode))
		return FALSE;


	t = NT(pByteStrm);
	if (t.TokenID == '/') {
		if (NT(pByteStrm).TokenID == '>') {
			return TRUE;
		}
		else {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}
	}
	else {
		if (t.TokenID != '>') {
			*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
			return FALSE;
		}
	}

	return TRUE;
}

flag Xer_EncodeComplexElementEnd(ByteStream* pByteStrm, const char* elementTag, int *pErrCode, int level)
{
	*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
	if (elementTag == NULL || strlen(elementTag) == 0)
		return TRUE;
	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!ByteStream_AppendString(pByteStrm, "<"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, "/"))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, elementTag))
		return FALSE;
	if (!ByteStream_AppendString(pByteStrm, ">"))
		return FALSE;
	*pErrCode = 0;

	if (level >= 0)
		if (!ByteStream_PutNL(pByteStrm))
			return FALSE;
	return TRUE;
}

flag Xer_DecodeComplexElementEnd(ByteStream* pByteStrm, const char* elementTag, int *pErrCode)
{
	Token t;
	
	if (elementTag == NULL || strlen(elementTag) == 0)
        return TRUE;

	if (NT(pByteStrm).TokenID != '<') {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	if (NT(pByteStrm).TokenID != '/') {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0)) {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	if (NT(pByteStrm).TokenID != '>') {
		*pErrCode = ERR_INVALID_XML_FILE; /* +++ */
		return FALSE;
	}

	return TRUE;
}




flag Xer_EncodeNull(ByteStream* pByteStrm, const char* elementTag, NullType value, int *pErrCode, int level)
{
	(void)value;
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, NULL, pErrCode, level);
}

flag Xer_EncodeInteger(ByteStream* pByteStrm, const char* elementTag, asn1SccSint value, int *pErrCode, int level)
{
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, Int2String(value), pErrCode, level);
}

flag Xer_EncodePosInteger(ByteStream* pByteStrm, const char* elementTag, asn1SccUint value, int *pErrCode, int level)
{
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, UInt2String(value), pErrCode, level);
}

flag Xer_EncodeBoolean(ByteStream* pByteStrm, const char* elementTag, flag value, int *pErrCode, int level) {
	if (elementTag == NULL || strlen(elementTag) == 0) {
		if (value)
			return Xer_EncodePrimitiveElement(pByteStrm, "true", "", pErrCode, level);
		else
			return Xer_EncodePrimitiveElement(pByteStrm, "false", "", pErrCode, level);
	}
	else {
		if (value)
			return Xer_EncodePrimitiveElement(pByteStrm, elementTag, "<true/>", pErrCode, level);
		else
			return Xer_EncodePrimitiveElement(pByteStrm, elementTag, "<false/>", pErrCode, level);
	}
}

flag Xer_EncodeEnumerated(ByteStream* pByteStrm, const char* elementTag, const char* value, int *pErrCode, int level)
{
	if (elementTag == NULL || strlen(elementTag) == 0)
		return Xer_EncodePrimitiveElement(pByteStrm, value, "", pErrCode, level);

	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!Xer_EncodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode, -1))
		return FALSE;

	if (!Xer_EncodePrimitiveElement(pByteStrm, value, "", pErrCode, -1))
		return FALSE;

	if (!Xer_EncodeComplexElementEnd(pByteStrm, elementTag, pErrCode, -1))
		return FALSE;

	if (!ByteStream_PutNL(pByteStrm))
		return FALSE;


	return TRUE;
}

/*ASN1SCC_REAL_BEGIN*/
flag Xer_EncodeReal(ByteStream* pByteStrm, const char* elementTag, asn1Real value, int *pErrCode, int level)
{
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, Double2String(value), pErrCode, level);
}
/*ASN1SCC_REAL_END*/

flag Xer_EncodeString(ByteStream* pByteStrm, const char* elementTag, const char* value, int *pErrCode, int level)
{
	/* unbounded: value must be NUL-terminated (kept for hand-written callers; the generated code calls
	   Xer_EncodeStringBounded) */
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, value, pErrCode, level);
}

flag Xer_EncodeStringBounded(ByteStream* pByteStrm, const char* elementTag, const char* value, size_t nMax, int *pErrCode, int level)
{
	/* a value of at most nMax characters: an array without its terminating NUL within nMax + 1 characters has no
	   length and is rejected before anything is read past it or written (the caller sets the type's error code) */
	if (Asn1Scc_StrLen(value, nMax) > nMax)
		return FALSE;
	return Xer_EncodePrimitiveElement(pByteStrm, elementTag, value, pErrCode, level);
}

flag Xer_EncodeOctetString(ByteStream* pByteStrm, const char* elementTag, const byte value[], int nCount, int *pErrCode, int level)
{
	int i;
	*pErrCode = 44444;//++++

	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!Xer_EncodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode, -1))
		return FALSE;

	for (i = 0; i<nCount; i++) {
		char tmp[3];
		snprintf(tmp, sizeof(tmp), "%02X", value[i]);
		if (!ByteStream_AppendString(pByteStrm, tmp))
			return FALSE;

	}
	if (!Xer_EncodeComplexElementEnd(pByteStrm, elementTag, pErrCode, -1))
		return FALSE;

	if (!ByteStream_PutNL(pByteStrm))
		return FALSE;

	return TRUE;
}

flag Xer_EncodeBitString(ByteStream* pByteStrm, const char* elementTag, const byte value[], int nCount, int *pErrCode, int level) {

	int i;
	int curByte;
	int curBit;
	char tmp[2];
	memset(tmp, 0x0, sizeof(tmp));
	*pErrCode = 44444;//++++

	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!Xer_EncodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode, -1))
		return FALSE;

	for (i = 0; i<nCount; i++) {
		curByte = i / 8;
		curBit = 7 - i % 8;

		if (value[curByte] & (1 << curBit))
			tmp[0] = '1';
		else
			tmp[0] = '0';

		if (!ByteStream_AppendString(pByteStrm, tmp))
			return FALSE;
	}

	if (!Xer_EncodeComplexElementEnd(pByteStrm, elementTag, pErrCode, -1))
		return FALSE;

	if (!ByteStream_PutNL(pByteStrm))
		return FALSE;
	return TRUE;
}


flag Xer_EncodeObjectIdentifier(ByteStream* pByteStrm, const char* elementTag, const Asn1ObjectIdentifier *pVal, int *pErrCode, int level)
{
	int i;
	*pErrCode = 44444;//++++

	if (!ByteStream_PutSpace(pByteStrm, level))
		return FALSE;

	if (!Xer_EncodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode, -1))
		return FALSE;
	if (pVal->nCount > 0) {
		char tmp[40];
		snprintf(tmp, sizeof(tmp), "%" ASN1SCC_PRIu, pVal->values[0]);
		if (!ByteStream_AppendString(pByteStrm, tmp))
			return FALSE;
	}

	for (i = 1; i<pVal->nCount; i++) {
		char tmp[40];
		snprintf(tmp, sizeof(tmp), ".%" ASN1SCC_PRIu, pVal->values[i]);
		if (!ByteStream_AppendString(pByteStrm, tmp))
			return FALSE;

	}
	if (!Xer_EncodeComplexElementEnd(pByteStrm, elementTag, pErrCode, -1))
		return FALSE;

	if (!ByteStream_PutNL(pByteStrm))
		return FALSE;

	return TRUE;
}










flag Xer_DecodeNull(ByteStream* pByteStrm, const char* elementTag, NullType* value, int *pErrCode)
{
	char tmp[256];
	memset(tmp, 0x0, sizeof(tmp));
	if (!Xer_DecodePrimitiveElement(pByteStrm, elementTag, tmp, sizeof(tmp), pErrCode))
		return FALSE;
	*value = 0;
	return TRUE;
}





flag Xer_DecodeInteger(ByteStream* pByteStrm, const char* elementTag, asn1SccSint* value, int *pErrCode)
{
	char tmp[256];
	char* end;
	intmax_t parsed;
	memset(tmp, 0x0, sizeof(tmp));
	if (!Xer_DecodePrimitiveElement(pByteStrm, elementTag, tmp, sizeof(tmp), pErrCode))
		return FALSE;
	errno = 0;
	parsed = strtoimax(tmp, &end, 10);
	if (end == tmp || errno == ERANGE)
		return FALSE;
	while (isspace((unsigned char)*end)) end++;
	if (*end != '\0' || parsed < -(intmax_t)(MAX_INT >> 1) - 1 || parsed > (intmax_t)(MAX_INT >> 1))
		return FALSE;
	*value = (asn1SccSint)parsed;
	return TRUE;
}

flag Xer_DecodePosInteger(ByteStream* pByteStrm, const char* elementTag, asn1SccUint* value, int *pErrCode)
{
	char tmp[256];
	char* end;
	char* start = tmp;
	uintmax_t parsed;
	memset(tmp, 0x0, sizeof(tmp));
	if (!Xer_DecodePrimitiveElement(pByteStrm, elementTag, tmp, sizeof(tmp), pErrCode))
		return FALSE;
	while (isspace((unsigned char)*start)) start++;
	if (*start == '-') return FALSE;
	errno = 0;
	parsed = strtoumax(start, &end, 10);
	if (end == start || errno == ERANGE || parsed > MAX_INT)
		return FALSE;
	while (isspace((unsigned char)*end)) end++;
	if (*end != '\0') return FALSE;
	*value = (asn1SccUint)parsed;
	return TRUE;
}

flag Xer_DecodeBoolean(ByteStream* pByteStrm, const char* elementTag, flag* value, int *pErrCode)
{
	char tmp[256];
	flag hasExtTag = (elementTag != NULL && (strlen(elementTag)>0));
	memset(tmp, 0x0, sizeof(tmp));

	if (hasExtTag)
		if (!Xer_DecodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode))
			return FALSE;

	if (!Xer_LA_NextElementTag(pByteStrm, tmp))
		return FALSE;

	if (strcmp(tmp, "true") == 0) {
		*value = TRUE;
		if (!Xer_DecodePrimitiveElement(pByteStrm, "true", tmp, sizeof(tmp), pErrCode))
			return FALSE;
	}
	else {
		*value = FALSE;
		if (!Xer_DecodePrimitiveElement(pByteStrm, "false", tmp, sizeof(tmp), pErrCode))
			return FALSE;
	}


	if (hasExtTag)
		if (!Xer_DecodeComplexElementEnd(pByteStrm, elementTag, pErrCode))
			return FALSE;
	return TRUE;
}

flag Xer_DecodeEnumerated(ByteStream* pByteStrm, const char* elementTag, char* value, int *pErrCode)
{
	char tmp[256];
	flag hasExtTag = (elementTag != NULL && (strlen(elementTag)>0));
	memset(tmp, 0x0, sizeof(tmp));

	if (hasExtTag)
		if (!Xer_DecodeComplexElementStart(pByteStrm, elementTag, NULL, pErrCode))
			return FALSE;

	if (!Xer_LA_NextElementTag(pByteStrm, value))
		return FALSE;

	if (!Xer_DecodePrimitiveElement(pByteStrm, value, tmp, sizeof(tmp), pErrCode))
		return FALSE;

	if (hasExtTag)
		if (!Xer_DecodeComplexElementEnd(pByteStrm, elementTag, pErrCode))
			return FALSE;

	return TRUE;
}

/*ASN1SCC_REAL_BEGIN*/
flag Xer_DecodeReal(ByteStream* pByteStrm, const char* elementTag, asn1Real* value, int *pErrCode)
{
	char tmp[256];
	char* end;
	double parsed;
	memset(tmp, 0x0, sizeof(tmp));
	if (!Xer_DecodePrimitiveElement(pByteStrm, elementTag, tmp, sizeof(tmp), pErrCode))
		return FALSE;
	errno = 0;
	parsed = strtod(tmp, &end);
	if (end == tmp || (errno == ERANGE && isinf(parsed))) return FALSE;
	while (isspace((unsigned char)*end)) end++;
	if (*end != '\0') return FALSE;
	*value = (asn1Real)parsed;
	return TRUE;
}
/*ASN1SCC_REAL_END*/


flag Xer_DecodeString(ByteStream* pByteStrm, const char* elementTag, char* value, size_t valSize, int *pErrCode)
{
	return Xer_DecodePrimitiveElement(pByteStrm, elementTag, value, valSize, pErrCode);
}


flag CharToNibble(char c, byte* pNibble) {
	*pNibble = 0;
	if (c >= '0' && c <= '9') {
		*pNibble = (byte)(c - '0');
		return TRUE;
	}
	if (c >= 'A' && c <= 'F') {
		*pNibble = (byte)(c - 'A' + 10);
		return TRUE;
	}
	if (c >= 'a' && c <= 'f') {
		*pNibble = (byte)(c - 'a' + 10);
		return TRUE;
	}
	return FALSE;
}

flag Xer_DecodeOctetString(ByteStream* pByteStrm, const char* elementTag, byte value[], int bufferMaxSize, int* nCount, int *pErrCode)
{
	/* the digits go from the stream into the value: no limit but bufferMaxSize */
	int nOctets = 0;
	flag bSecondDigit = FALSE;
	flag bEnd;
	char c;

	if (!Xer_PrimitiveElementStart(pByteStrm, elementTag, &bEnd, pErrCode))
		return FALSE;

	if (!bEnd) {
		while (Xer_NextDigit(pByteStrm, &c, &bEnd)) {
			byte nibble;
			if (nOctets >= bufferMaxSize || !CharToNibble(c, &nibble))
				return FALSE;
			if (bSecondDigit) {
				value[nOctets] |= nibble;
				nOctets++;
			}
			else {
				value[nOctets] = (byte)(nibble << 4);
			}
			bSecondDigit = !bSecondDigit;
		}
		if (!bEnd || bSecondDigit || !Xer_PrimitiveElementEnd(pByteStrm, elementTag))
			return FALSE;
	}
	if (nCount != NULL)
		*nCount = nOctets;

	return TRUE;
}




flag Xer_DecodeObjectIdentifier(ByteStream* pByteStrm, const char* elementTag, Asn1ObjectIdentifier *pVal, int *pErrCode)
{
	char tmp[1024];
	char* ptr = tmp;
	Asn1ObjectIdentifier decoded = {0};
	memset(tmp, 0x0, sizeof(tmp));
	if (!Xer_DecodePrimitiveElement(pByteStrm, elementTag, tmp, sizeof(tmp), pErrCode))
		return FALSE;

	for (;;) {
		char* end;
		uintmax_t arc;
		while (isspace((unsigned char)*ptr)) ptr++;
		if (*ptr < '0' || *ptr > '9' || decoded.nCount >= OBJECT_IDENTIFIER_MAX_LENGTH)
			return FALSE;
		errno = 0;
		arc = strtoumax(ptr, &end, 10);
		if (errno == ERANGE || arc > MAX_INT) return FALSE;
		decoded.values[decoded.nCount++] = (asn1SccUint)arc;
		while (isspace((unsigned char)*end)) end++;
		if (*end == '\0') break;
		if (*end != '.') return FALSE;
		ptr = end + 1;
	}
	*pVal = decoded;
	return TRUE;
}




















flag Xer_DecodeBitString(ByteStream* pByteStrm, const char* elementTag, byte value[], int bufferMaxSize, int* nCount, int *pErrCode)
{
	/* the digits go from the stream into the value: no limit but bufferMaxSize */
	int nBits = 0;
	flag bEnd;
	char c;

	if (!Xer_PrimitiveElementStart(pByteStrm, elementTag, &bEnd, pErrCode))
		return FALSE;

	if (bufferMaxSize > 0)
		memset(value, 0x0, (size_t)bufferMaxSize);

	if (!bEnd) {
		while (Xer_NextDigit(pByteStrm, &c, &bEnd)) {
			if (nBits / 8 >= bufferMaxSize || (c != '0' && c != '1'))
				return FALSE;
			if (c == '1')
				value[nBits / 8] |= (byte)(0x80 >> (nBits % 8));
			nBits++;
		}
		if (!bEnd || !Xer_PrimitiveElementEnd(pByteStrm, elementTag))
			return FALSE;
	}
	if (nCount != NULL)
		*nCount = nBits;

	return TRUE;
}



flag Xer_NextEndElementIs(ByteStream* pByteStrm, const char* elementTag)
{
	Token t;
	long save = pByteStrm->currentByte;

	if (NT(pByteStrm).TokenID != '<') {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	if (NT(pByteStrm).TokenID != '/') {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0)) {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	if (NT(pByteStrm).TokenID != '>') {
		pByteStrm->currentByte = save;
		return FALSE;
	}


	pByteStrm->currentByte = save;
	return TRUE;
}


flag Xer_NextStartElementIs(ByteStream* pByteStrm, const char* elementTag)
{
	Token t;
	long save = pByteStrm->currentByte;

	if (NT(pByteStrm).TokenID != '<') {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	t = NT(pByteStrm);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0)) {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	t = NT(pByteStrm);
	if (t.TokenID == '/') {
		if (NT(pByteStrm).TokenID == '>') {
			pByteStrm->currentByte = save;
			return TRUE;
		}
		else {
			pByteStrm->currentByte = save;
			return FALSE;
		}
	}
	else {
		if (t.TokenID != '>') {
			pByteStrm->currentByte = save;
			return FALSE;
		}
	}

	pByteStrm->currentByte = save;
	return TRUE;
}


flag Xer_LA_NextElementTag(ByteStream* pByteStrm, char* elementTag)
{
	Token t;
	long save = pByteStrm->currentByte;

	if (NT(pByteStrm).TokenID != '<') {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	t = NT(pByteStrm);
	strcpy(elementTag, t.Value);
	if ((t.TokenID != WORD_ID) || (strcmp(t.Value, elementTag) != 0)) {
		pByteStrm->currentByte = save;
		return FALSE;
	}

	t = NT(pByteStrm);
	if (t.TokenID == '/') {
		if (NT(pByteStrm).TokenID == '>') {
			pByteStrm->currentByte = save;
			return TRUE;
		}
		else {
			pByteStrm->currentByte = save;
			return FALSE;
		}
	}
	else {
		if (t.TokenID != '>') {
			pByteStrm->currentByte = save;
			return FALSE;
		}
	}



	pByteStrm->currentByte = save;
	return TRUE;
}



flag Xer_EncodeComment(ByteStream* pByteStrm, const char* comment, int *pErrCode)
{
	*pErrCode = ERR_INVALID_XML_FILE;
	if (!ByteStream_AppendString(pByteStrm, "<!--"))
		return FALSE;

	if (!ByteStream_AppendString(pByteStrm, comment))
		return FALSE;

	if (!ByteStream_AppendString(pByteStrm, "-->"))
		return FALSE;
	return TRUE;
}

void Xer_EncodeXmlHeader(ByteStream* pByteStrm, const char* xmlHeader)
{
	const char* hdr = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>";
	if (xmlHeader != NULL)
		hdr = xmlHeader;

	size_t len = strlen(hdr);
	if (pByteStrm->count <= 0 || len >= (size_t)pByteStrm->count)
		return;
	memcpy(pByteStrm->buf, hdr, len);
	pByteStrm->currentByte = (long)len;
	pByteStrm->buf[pByteStrm->currentByte++] = '\n';
}


/*
The following functions are used to load an XML file (by removing white spaces) into an ByteStream
*/



typedef enum {
	XmlStart = 0,
	XmlHeader = 1,
	XmlStartTag = 2,
	XmlContent = 3,
	XmlEndTag = 4,
	XmlMixedContent = 5,
	XmlComment = 6
} XmlState;

XmlState PreviousState = XmlStart;

flag ByteStream_AppendChar(ByteStream* pStrm, const char v)
{
	if (pStrm->currentByte >= pStrm->count)
		return FALSE;

	pStrm->buf[pStrm->currentByte] = (byte)v;
	pStrm->currentByte++;
	return TRUE;
}

typedef flag(*OnXmlStateFunc)(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState);


flag OnXmlStart(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;
	(void)pTmpStrm;

	if (c != '<') {
		*pNewState = XmlStart;
		return TRUE;
	}

	if (l1 == '!') {
		*pNewState = XmlComment;
		PreviousState = XmlStart;
		return TRUE;
	}

	if (l1 == '?') {
		*pNewState = XmlHeader;
		return TRUE;
	}

	if (!ByteStream_AppendChar(pStrm, (char)c))
		return FALSE;

	*pNewState = XmlStartTag;
	return TRUE;
}

flag OnXmlHeader(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;
	(void)pTmpStrm;
	(void)l1;
	(void)pStrm;


	if (c == '?' && l1 == '>') {
		fgetc(xmlFile); //discard l1 --> '>';
		*pNewState = XmlStart;
	}
	else {
		*pNewState = XmlHeader;
	}

	return TRUE;
}


flag OnXmlStartTag(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;
	(void)pTmpStrm;
	(void)l1;

	if (c == '>')
		*pNewState = XmlContent;
	else
		*pNewState = XmlStartTag;

	if (!ByteStream_AppendChar(pStrm, (char)c))
		return FALSE;

	return TRUE;
}

flag OnXmlContent(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;

	if (c != '<')
	{
		*pNewState = XmlContent;
		if (!ByteStream_AppendChar(pTmpStrm, (char)c))
			return FALSE;
	}
	else {
		if (l1 == '!') {
			*pNewState = XmlComment;
			PreviousState = XmlContent;
			return TRUE;
		}

		if (l1 == '/') {
			int i = 0;
			*pNewState = XmlEndTag;
			//copy data from tmp buf to main steam
			for (i = 0; i<pTmpStrm->currentByte; i++)
				if (!ByteStream_AppendChar(pStrm, (char)pTmpStrm->buf[i]))
					return FALSE;
			//Discard tmp buf
			pTmpStrm->currentByte = 0;
		}
		else {
			*pNewState = XmlStartTag;
			//Discard tmp buf
			pTmpStrm->currentByte = 0;
		}
		if (!ByteStream_AppendChar(pStrm, (char)c))
			return FALSE;
	}

	return TRUE;
}


flag OnXmlEndTag(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;
	(void)pTmpStrm;
	(void)l1;

	if (c == '>')
		*pNewState = XmlMixedContent;
	else
		*pNewState = XmlEndTag;

	if (!ByteStream_AppendChar(pStrm, (char)c))
		return FALSE;

	return TRUE;
}

flag OnXmlMixedContent(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)xmlFile;
	(void)pTmpStrm;

	if (c != '<')
	{
		*pNewState = XmlMixedContent;
	}
	else {
		if (l1 == '!') {
			*pNewState = XmlComment;
			PreviousState = XmlMixedContent;
			return TRUE;
		}

		if (l1 == '/')
			*pNewState = XmlEndTag;
		else
			*pNewState = XmlStartTag;

		if (!ByteStream_AppendChar(pStrm, (char)c))
			return FALSE;
	}

	return TRUE;
}


flag OnXmlComment(int c, int l1, ByteStream* pStrm, ByteStream* pTmpStrm, FILE* xmlFile, XmlState* pNewState)
{
	(void)pTmpStrm;
	(void)pStrm;

	if (c == '-' && l1 == '>') {
		fgetc(xmlFile); //discard l1 i.e. '>';
		*pNewState = PreviousState;
	}
	else {
		*pNewState = XmlComment;
	}


	return TRUE;
}


#define TMP_BUFFER_SIZE 4096
flag LoadXmlFile(const char* fileName, ByteStream* pStrm, int* nBytesLoaded)
{
	int c;
	int l1;
	ByteStream tmpStrm;
	static byte tmpBuffer[TMP_BUFFER_SIZE];
	OnXmlStateFunc StateMachine[] = { OnXmlStart, OnXmlHeader, OnXmlStartTag, OnXmlContent, OnXmlEndTag, OnXmlMixedContent, OnXmlComment };

	XmlState curState = XmlStart;

	FILE* fp = fopen(fileName, "r");
	ByteStream_Init(&tmpStrm, tmpBuffer, TMP_BUFFER_SIZE);

	if (fp == NULL)
		return FALSE;
	while ((c = fgetc(fp)) != EOF) {
		l1 = fgetc(fp);
		ungetc(l1, fp);
		if (!(StateMachine[curState])(c, l1, pStrm, &tmpStrm, fp, &curState)) {
			fclose(fp);
			return FALSE;
		}
	}

	*nBytesLoaded = pStrm->currentByte;
	pStrm->currentByte = 0;
	fclose(fp);
	return TRUE;

}

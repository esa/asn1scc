/* module test-mappers of 049.acn: the generated code includes it; the functions take and return the RTL integer type
   of the encoding (asn1SccUint / asn1SccSint), whatever the options (Issue 436) */
#ifndef TEST_MAPPERS_H
#define TEST_MAPPERS_H
#include "asn1crt.h"
asn1SccUint plus200_encode(asn1SccUint v);
asn1SccUint plus200_decode(asn1SccUint v);
asn1SccSint neg_encode(asn1SccSint v);
asn1SccSint neg_decode(asn1SccSint v);
asn1SccUint times10_encode(asn1SccUint v);
asn1SccUint times10_decode(asn1SccUint v);
asn1SccUint sub5_encode(asn1SccUint v);
asn1SccUint sub5_decode(asn1SccUint v);
asn1SccUint minus10_encode(asn1SccUint v);
asn1SccUint minus10_decode(asn1SccUint v);
asn1SccUint plus100_encode(asn1SccUint v);
asn1SccUint plus100_decode(asn1SccUint v);
#endif

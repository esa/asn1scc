/* module ad1-mappers of 051.acn (the RTL integer type of the encoding, Issue 436) */
#ifndef AD1_MAPPERS_H
#define AD1_MAPPERS_H
#include "asn1crt.h"
asn1SccUint plus3_encode(asn1SccUint v);
asn1SccUint plus3_decode(asn1SccUint v);
asn1SccSint dec1_encode(asn1SccSint v);
asn1SccSint dec1_decode(asn1SccSint v);
#endif

/* module dp1-mappers of 063.acn (the RTL integer type of the encoding, Issue 436) */
#ifndef DP1_MAPPERS_H
#define DP1_MAPPERS_H
#include "asn1crt.h"
asn1SccUint tens_encode(asn1SccUint v);
asn1SccUint tens_decode(asn1SccUint v);
asn1SccSint meight_encode(asn1SccSint v);
asn1SccSint meight_decode(asn1SccSint v);
#endif

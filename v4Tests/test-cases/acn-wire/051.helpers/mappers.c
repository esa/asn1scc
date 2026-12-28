/* the mapping functions of 051.acn (051_model.py has the same arithmetic) */
#include "ad1_mappers.h"
asn1SccUint plus3_encode(asn1SccUint v) { return v >= 3 ? v - 3 : 0; }
asn1SccUint plus3_decode(asn1SccUint v) { return v <= 1000000 ? v + 3 : v; }
asn1SccSint dec1_encode(asn1SccSint v) { return v > -1000000 ? v - 1 : v; }
asn1SccSint dec1_decode(asn1SccSint v) { return v < 1000000 ? v + 1 : v; }

/* the mapping functions of 063.acn: v * 10 and v * -8 (063_model.py has the same arithmetic) */
#include "dp1_mappers.h"
asn1SccUint tens_encode(asn1SccUint v) { return v * 10; }
asn1SccUint tens_decode(asn1SccUint v) { return v / 10; }
asn1SccSint meight_encode(asn1SccSint v) { return v * -8; }
asn1SccSint meight_decode(asn1SccSint v) { return v / -8; }

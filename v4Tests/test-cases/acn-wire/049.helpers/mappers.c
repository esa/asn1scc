/* the mapping functions of 049.acn (049_model.py has the same arithmetic): asn1SccUint for pos-int / BCD / ASCII of an
   unsigned type, asn1SccSint for twos-complement; unsigned arithmetic wraps modulo 2^64 (2^32 with -wordSize 4) */
#include "test_mappers.h"
asn1SccUint plus200_encode(asn1SccUint v) { return v >= 200 ? v - 200 : 0; }
asn1SccUint plus200_decode(asn1SccUint v) { return v <= 1000000 ? v + 200 : v; }
asn1SccSint neg_encode(asn1SccSint v) { return v < -1000000 ? v : -v; }
asn1SccSint neg_decode(asn1SccSint v) { return v < -1000000 ? v : -v; }
asn1SccUint times10_encode(asn1SccUint v) { return v <= 1000000 ? v * 10 : 0; }
asn1SccUint times10_decode(asn1SccUint v) { return v / 10; }
asn1SccUint sub5_encode(asn1SccUint v) { return v <= 1000000 ? v + 5 : 0; }
asn1SccUint sub5_decode(asn1SccUint v) { return v >= 5 ? v - 5 : 1000; }
/* no guard: a wire value below 10 wraps to a value above every field maximum (as a user's 'value - 10' does) */
asn1SccUint minus10_encode(asn1SccUint v) { return v + 10; }
asn1SccUint minus10_decode(asn1SccUint v) { return v - 10; }
asn1SccUint plus100_encode(asn1SccUint v) { return v >= 100 ? v - 100 : 0; }
asn1SccUint plus100_decode(asn1SccUint v) { return v + 100; }

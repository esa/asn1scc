#include "asn1crt.h"

/* mapping-function minus: the wire carries the value - 100 (a value below 100 is not encoded by the test: 0) */
asn1SccUint minus_encode(asn1SccUint value) { return value >= 100 ? value - 100 : 0; }
asn1SccUint minus_decode(asn1SccUint value) { return value + 100; }

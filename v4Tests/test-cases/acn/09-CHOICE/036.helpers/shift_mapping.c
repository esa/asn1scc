#include "asn1crt.h"

/* mapping-function shift (a signed field): the wire carries the value - 2, so 0 .. 3 fit 2 bits twos-complement */
asn1SccSint shift_encode(asn1SccSint value) { return value - 2; }
asn1SccSint shift_decode(asn1SccSint value) { return value + 2; }

/* the mapping function of 052b.acn, defined in 052b_wire_test.c */
#ifndef CH1_MAPPERS_H
#define CH1_MAPPERS_H
#include "asn1crt.h"
asn1SccUint ch1_times2_encode(asn1SccUint v);
asn1SccUint ch1_times2_decode(asn1SccUint v);
#endif

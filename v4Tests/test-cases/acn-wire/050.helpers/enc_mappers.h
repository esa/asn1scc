/* module enc-mappers of 050.acn (acn-wire/050, cycle pw6): the mapping functions add an offset the driver sets before
   each row (u: asn1SccUint, wrapping modulo 2^64 / 2^32 with -wordSize 4; s: asn1SccSint, two's complement wrap) */
#ifndef ENC_MAPPERS_H
#define ENC_MAPPERS_H
#include "asn1crt.h"
extern asn1SccUint enc_off_u;
extern asn1SccSint enc_off_s;
asn1SccUint u_encode(asn1SccUint v);
asn1SccUint u_decode(asn1SccUint v);
asn1SccSint s_encode(asn1SccSint v);
asn1SccSint s_decode(asn1SccSint v);
#endif

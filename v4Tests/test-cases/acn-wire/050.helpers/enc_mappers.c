/* the mapping functions of 050.acn (050_model.py has the same arithmetic) */
#include "enc_mappers.h"
asn1SccUint enc_off_u = 0;
asn1SccSint enc_off_s = 0;
asn1SccUint u_encode(asn1SccUint v) { return v + enc_off_u; }
asn1SccUint u_decode(asn1SccUint v) { return v - enc_off_u; }
asn1SccSint s_encode(asn1SccSint v) { return (asn1SccSint)((asn1SccUint)v + (asn1SccUint)enc_off_s); }
asn1SccSint s_decode(asn1SccSint v) { return (asn1SccSint)((asn1SccUint)v - (asn1SccUint)enc_off_s); }

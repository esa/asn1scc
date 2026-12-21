--  the mapping functions of 051.acn (Ada twins of mappers.c)
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;
package Ad1_Mappers is
   function plus3_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V >= 3 then V - 3 else 0);
   function plus3_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V <= 1000000 then V + 3 else V);
end Ad1_Mappers;

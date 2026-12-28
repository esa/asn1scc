--  the mapping functions of 063.acn (Ada twins of mappers.c)
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;
use type adaasn1rtl.Asn1Int;
package Dp1_Mappers is
   function tens_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V <= 1000000 then V * 10 else V);
   function tens_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V / 10);
   function meight_encode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (if V in -1000000 .. 1000000 then V * (-8) else V);
   function meight_decode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (if V in -1000000 .. 1000000 then V / (-8) else V);
end Dp1_Mappers;

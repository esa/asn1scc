--  The mapping functions of 072.acn
with adaasn1rtl; use type adaasn1rtl.Asn1UInt;
package functions072 is
   function minus10_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V >= 10 then V - 10 else 0);
   function minus10_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V + 10);
   function times2_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V * 2);
   function times2_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V / 2);
end functions072;

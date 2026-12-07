--  opaque mapping functions (no expression function, no contract)
with adaasn1rtl;

package Test_Mappers is
   function plus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt;
   function plus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt;
end Test_Mappers;

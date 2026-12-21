with adaasn1rtl.encoding; use adaasn1rtl.encoding;
package body Enc_Mappers is
   use type Asn1UInt;
   function u_encode (V : Asn1UInt) return Asn1UInt is (V + Off_U);
   function u_decode (V : Asn1UInt) return Asn1UInt is (V - Off_U);
   function s_encode (V : Asn1Int) return Asn1Int is (To_Int (To_UInt (V) + To_UInt (Off_S)));
   function s_decode (V : Asn1Int) return Asn1Int is (To_Int (To_UInt (V) - To_UInt (Off_S)));
end Enc_Mappers;

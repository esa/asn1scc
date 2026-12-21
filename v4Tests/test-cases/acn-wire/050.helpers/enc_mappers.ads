--  module enc-mappers of 050.acn (acn-wire/050, cycle pw6): Ada twins of enc_mappers.c; the driver sets the offsets
--  before each row (Asn1UInt is modular: u wraps as in C; s wraps through To_UInt / To_Int)
with adaasn1rtl; use adaasn1rtl;
package Enc_Mappers is
   Off_U : Asn1UInt := 0;
   Off_S : Asn1Int := 0;
   function u_encode (V : Asn1UInt) return Asn1UInt;
   function u_decode (V : Asn1UInt) return Asn1UInt;
   function s_encode (V : Asn1Int) return Asn1Int;
   function s_decode (V : Asn1Int) return Asn1Int;
end Enc_Mappers;

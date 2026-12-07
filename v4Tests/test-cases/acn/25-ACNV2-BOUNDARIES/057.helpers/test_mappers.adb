package body Test_Mappers is
   use type adaasn1rtl.Asn1UInt;

   function plus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is
   begin
      return V + 2;
   end plus_encode;

   function plus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is
   begin
      if V >= 2 then
         return V - 2;
      end if;
      return 0;
   end plus_decode;
end Test_Mappers;

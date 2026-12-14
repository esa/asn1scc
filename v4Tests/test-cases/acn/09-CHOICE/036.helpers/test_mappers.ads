--  The mapping function of the test (module test-mappers in the ACN),
--  the Ada twin of minus_mapping.c
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;

package Test_Mappers is
   --  mapping-function minus: the wire carries the value - 100
   --  (a value below 100 is not encoded by the test: 0)
   function minus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is (if V >= 100 then V - 100 else 0);
   function minus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is (V + 100);
end Test_Mappers;

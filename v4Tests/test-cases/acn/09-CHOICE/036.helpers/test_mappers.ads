--  The mapping function of the test (module test-mappers in the ACN),
--  the Ada twin of minus_mapping.c and shift_mapping.c
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;
use type adaasn1rtl.Asn1Int;

package Test_Mappers is
   --  mapping-function minus: the wire carries the value - 100
   --  (a value below 100 is not encoded by the test: 0)
   function minus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is (if V >= 100 then V - 100 else 0);
   function minus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt
   is (V + 100);
   --  mapping-function shift (a signed field): the wire carries the value - 2
   --  (the decoder gets -2 .. 1 from its 2 bits; no overflow for any value)
   function shift_encode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int
   is (if V >= adaasn1rtl.Asn1Int'First + 2 then V - 2 else V);
   function shift_decode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int
   is (if V <= adaasn1rtl.Asn1Int'Last - 2 then V + 2 else V);
end Test_Mappers;

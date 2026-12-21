--  the mapping functions of 049.acn (Ada twins of mappers.c; Asn1UInt is modular: minus10 / plus100 wrap as in C)
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;
use type adaasn1rtl.Asn1Int;
package Test_Mappers is
   function plus200_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V >= 200 then V - 200 else 0);
   function plus200_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V <= 1000000 then V + 200 else V);
   function neg_encode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (if V < -1000000 then V else -V);
   function neg_decode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (if V < -1000000 then V else -V);
   function times10_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V <= 1000000 then V * 10 else 0);
   function times10_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V / 10);
   function sub5_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V <= 1000000 then V + 5 else 0);
   function sub5_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V >= 5 then V - 5 else 1000);
   function minus10_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V + 10);
   function minus10_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V - 10);
   function plus100_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V >= 100 then V - 100 else 0);
   function plus100_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V + 100);
end Test_Mappers;

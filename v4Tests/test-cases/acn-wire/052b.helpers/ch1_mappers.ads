--  the mapping function of 052b.acn: twice the value on the wire (Ada twin of the functions in 052b_wire_test.c)
with adaasn1rtl;
use type adaasn1rtl.Asn1UInt;
package Ch1_Mappers is
   function ch1_times2_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V * 2);
   function ch1_times2_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V / 2);
end Ch1_Mappers;

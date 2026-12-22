--  The module the ACN of 057 names for one field: in Ada its function is the one that is called.
with adaasn1rtl;
package Milbus_Maps is
   use type adaasn1rtl.Asn1UInt;
   function milbus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V = 32 then 0 else V);
   function milbus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (if V = 0 then 32 else V);
end Milbus_Maps;

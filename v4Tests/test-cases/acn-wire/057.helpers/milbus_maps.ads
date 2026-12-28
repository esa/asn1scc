--  The module the ACN of 057 names for one field: in Ada its function is the one that is called, not the one
--  of the runtime (another transformation, so that the bytes show it).
with adaasn1rtl;
package Milbus_Maps is
   use type adaasn1rtl.Asn1UInt;
   function milbus_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V - 1);
   function milbus_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V + 1);
end Milbus_Maps;

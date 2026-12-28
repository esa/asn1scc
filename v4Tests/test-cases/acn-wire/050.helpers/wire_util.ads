--  acn-wire/050 (cycle pw6): the output of a row, shared by wire_test.adb and the two bodies of Wire_V2
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
package Wire_Util is
   subtype Stream is adaasn1rtl.encoding.Bitstream;
   function Img (V : Long_Long_Integer) return String;
   --  "E <row> 1 <bit position> <hex bytes>" or "E <row> 0 <code name> <bit position>"
   procedure Put_Row (Row : String; R : ASN1_RESULT; S : Stream; Code_Name : String);
end Wire_Util;

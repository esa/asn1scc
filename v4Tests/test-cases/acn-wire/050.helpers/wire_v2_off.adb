with ACN_WIRE_MAPPED_ENC;
package body Wire_V2 is
   procedure Encode (T, Row : String; A, B : Long_Long_Integer; Found : out Boolean) is
      pragma Unreferenced (T, Row, A, B);
   begin
      Found := False;
   end Encode;

   --  legacy only: the code of the field n of the inline PB, the consumers' update code of TT
   function Code_Name (C : Integer) return String is
     (if C = ACN_WIRE_MAPPED_ENC.ERR_ACN_ENCODE_TB1_I_N then "ERR_ACN_ENCODE_TB1_I_N"
      elsif C = ACN_WIRE_MAPPED_ENC.ERR_ACN_ENCODE_UPDATE_TT_N then "ERR_ACN_ENCODE_UPDATE_TT_N"
      else "OTHER");
end Wire_V2;

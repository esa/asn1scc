with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with Wire_Util; use Wire_Util;
with ACN_WIRE_MAPPED_ENC_V2; use ACN_WIRE_MAPPED_ENC_V2;
package body Wire_V2 is
   function Code_Name (C : Integer) return String is
     (if C = ERR_ACN_ENCODE_TR_LEN then "ERR_ACN_ENCODE_TR_LEN" else "OTHER");

   procedure Encode (T, Row : String; A, B : Long_Long_Integer; Found : out Boolean) is
      pragma Unreferenced (B);
      R : ASN1_RESULT;
   begin
      Found := True;
      if T = "TE" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TE_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            V : TE := TE_Init;
         begin
            --  a = -2: hd absent, d present (3 octets); a = -1: hd and d absent; else hd (v = 16#33#) and d of a octets
            V.h := 16#A5#;
            if A >= 0 then
               V.Exist.hd := 1; V.hd.v := 16#33#; V.Exist.d := 1;
               V.d.Length := Integer (A); V.d.Data := (others => 16#5A#);
            elsif A = -2 then
               V.Exist.hd := 0; V.Exist.d := 1;
               V.d.Length := 3; V.d.Data := (others => 16#5A#);
            else
               V.Exist.hd := 0; V.Exist.d := 0;
            end if;
            TE_ACN_Encode_aux (V, S, R); Put_Row (Row, R, S, Code_Name (R.ErrorCode));
         end;
      elsif T = "TR" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TR_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            V : TR := TR_Init;
         begin
            --  a = 1: alternative a (Inner, v = 16#42#), else b (Inner2, v = 16#4243#)
            V.h := 16#A5#;
            if A = 1 then
               V.r := (kind => a_PRESENT, a => (v => 16#42#));
            else
               V.r := (kind => b_PRESENT, b => (v => 16#4243#));
            end if;
            TR_ACN_Encode_aux (V, S, R); Put_Row (Row, R, S, Code_Name (R.ErrorCode));
         end;
      else
         Found := False;
      end if;
   end Encode;
end Wire_V2;

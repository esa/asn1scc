--  acn-wire/049 (cycle pw5, q/issues.md Issues 436 / 103): Ada twin of 049_wire_test.c. Reads the rows of
--  049_model.py (input) on stdin and prints the same lines. The field values go through the generated field subtypes,
--  so the same source builds with and without -slim, for 049.asn1 (x86) and 049b.asn1 (msp430 board).
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with Interfaces; use Interfaces;
with ACN_WIRE_MAPPED; use ACN_WIRE_MAPPED;
--  the second file of the test (the C text check reads its declarations): built, not called
with ACN_WIRE_MAPPED_TOP;
pragma Unreferenced (ACN_WIRE_MAPPED_TOP);
procedure Wire_Test is
   type Bytes is array (Positive range <>) of Asn1Byte;
   subtype Stream is adaasn1rtl.encoding.Bitstream;

   function Img (V : Long_Long_Integer) return String is
     (Long_Long_Integer'Image (V) ((if V < 0 then 1 else 2) .. Long_Long_Integer'Image (V)'Last));

   function Hex (S : Stream) return String is
      D : constant String := "0123456789ABCDEF";
      N : constant Natural := (S.Current_Bit_Pos + 7) / 8;
      R : String (1 .. 2 * N);
   begin
      for I in 0 .. N - 1 loop
         R (2 * I + 1) := D (Integer (S.Buffer (S.Buffer'First + I) / 16) + 1);
         R (2 * I + 2) := D (Integer (S.Buffer (S.Buffer'First + I) mod 16) + 1);
      end loop;
      return R;
   end Hex;

   --  the codes every mode defines; a consumer's code (the size field's user, a CONTAINING region): OTHER
   function CName (C : Integer) return String is
   begin
      if C = ERR_ACN_DECODE_TA_A then return "ERR_ACN_DECODE_TA_A"; end if;
      if C = ERR_ACN_DECODE_TS_S then return "ERR_ACN_DECODE_TS_S"; end if;
      if C = ERR_ACN_DECODE_TB_B then return "ERR_ACN_DECODE_TB_B"; end if;
      if C = ERR_ACN_DECODE_TC_C then return "ERR_ACN_DECODE_TC_C"; end if;
      if C = ERR_ACN_DECODE_TD_E then return "ERR_ACN_DECODE_TD_E"; end if;
      if C = ERR_ACN_DECODE_TZ_Z then return "ERR_ACN_DECODE_TZ_Z"; end if;
      if C = ERR_ACN_DECODE_TN_N then return "ERR_ACN_DECODE_TN_N"; end if;
      if C = ERR_ACN_DECODE_TP_P then return "ERR_ACN_DECODE_TP_P"; end if;
      if C = ERR_ACN_DECODE_TW_W then return "ERR_ACN_DECODE_TW_W"; end if;
      if C = ERR_ACN_DECODE_TG_LEN then return "ERR_ACN_DECODE_TG_LEN"; end if;
      if C = ERR_ACN_DECODE_TI_N then return "ERR_ACN_DECODE_TI_N"; end if;
      if C = ERR_ACN_DECODE_KM then return "ERR_ACN_DECODE_KM"; end if;
      if C = ERR_ACN_DECODE_TS2_S then return "ERR_ACN_DECODE_TS2_S"; end if;
      if C = ERR_KM then return "ERR_KM"; end if;
      if C = ERR_K400 then return "ERR_K400"; end if;
      if C = ERR_S100 then return "ERR_S100"; end if;
      if C = ERR_K100 then return "ERR_K100"; end if;
      if C = ERR_K10 then return "ERR_K10"; end if;
      if C = ERR_P300 then return "ERR_P300"; end if;
      if C = ERR_WB then return "ERR_WB"; end if;
      return "OTHER";
   end CName;

   procedure Load (S : in out Stream; B : Bytes) is
   begin
      S.Buffer := (others => 0);
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
   end Load;

   procedure Put_Dec (T, W : String; R : ASN1_RESULT; S : Stream; V : Long_Long_Integer) is
   begin
      if R.Success then
         Put_Line ("D " & T & " " & W & " 1 - " & Img (Long_Long_Integer (S.Current_Bit_Pos)) & " " & Img (V));
      else
         Put_Line ("D " & T & " " & W & " 0 " & CName (R.ErrorCode) & " "
                   & Img (Long_Long_Integer (S.Current_Bit_Pos)) & " -");
      end if;
   end Put_Dec;

   procedure Put_Enc (T : String; V : Long_Long_Integer; R : ASN1_RESULT; S : Stream) is
   begin
      if R.Success then
         Put_Line ("E " & T & " " & Img (V) & " " & Hex (S));
      else
         Put_Line ("E " & T & " " & Img (V) & " FAILED " & CName (R.ErrorCode));
      end if;
   end Put_Enc;

   --  Decode (T, W, B): one row of type T, wire value W (a label), bytes B
   procedure Decode (T, W : String; B : Bytes) is
      R : ASN1_RESULT;
   begin
      if T = "TA" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TA_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TA := TA_Init;
         begin
            Load (S, B); TA_ACN_Decode_aux (D, S, R);
            if R.Success then R := TA_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.a) else 0));
         end;
      elsif T = "TS" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TS_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TS := TS_Init;
         begin
            Load (S, B); TS_ACN_Decode_aux (D, S, R);
            if R.Success then R := TS_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.s) else 0));
         end;
      elsif T = "TB" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TB_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TB := TB_Init;
         begin
            Load (S, B); TB_ACN_Decode_aux (D, S, R);
            if R.Success then R := TB_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.b) else 0));
         end;
      elsif T = "TC" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TC_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TC := TC_Init;
         begin
            Load (S, B); TC_ACN_Decode_aux (D, S, R);
            if R.Success then R := TC_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.c) else 0));
         end;
      elsif T = "TD" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TD_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TD := TD_Init;
         begin
            Load (S, B); TD_ACN_Decode_aux (D, S, R);
            if R.Success then R := TD_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.e) else 0));
         end;
      elsif T = "TZ" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TZ_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TZ := TZ_Init;
         begin
            Load (S, B); TZ_ACN_Decode_aux (D, S, R);
            if R.Success then R := TZ_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.z) else 0));
         end;
      elsif T = "TP" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TP_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TP := TP_Init;
         begin
            Load (S, B); TP_ACN_Decode_aux (D, S, R);
            if R.Success then R := TP_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.p) else 0));
         end;
      elsif T = "TW" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TW_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TW := TW_Init;
         begin
            Load (S, B); TW_ACN_Decode_aux (D, S, R);
            if R.Success then R := TW_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.w) else 0));
         end;
      elsif T = "TN" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TN_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TN := TN_Init;
         begin
            Load (S, B); TN_ACN_Decode_aux (D, S, R);
            if R.Success then R := TN_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.d.Length) else 0));
         end;
      elsif T = "TG" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TG_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TG := TG_Init;
         begin
            Load (S, B); TG_ACN_Decode_aux (D, S, R);
            if R.Success then R := TG_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.c.v) else 0));
         end;
      elsif T = "TI" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TI_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TI := TI_Init;
         begin
            Load (S, B); TI_ACN_Decode_aux (D, S, R);
            if R.Success then R := TI_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.d.Length) else 0));
         end;
      elsif T = "KM" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (KM_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : KM := KM_Init;
         begin
            Load (S, B); KM_ACN_Decode_aux (D, S, R);
            if R.Success then R := KM_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D) else 0));
         end;
      elsif T = "TS2" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TS2_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            D : TS2 := TS2_Init;
         begin
            Load (S, B); TS2_ACN_Decode_aux (D, S, R);
            if R.Success then R := TS2_IsConstraintValid (D); end if;
            Put_Dec (T, W, R, S, (if R.Success then Long_Long_Integer (D.s) else 0));
         end;
      else
         Put_Line ("FAILED unknown type " & T);
      end if;
   exception
      when others => Put_Line ("D " & T & " " & W & " RAISED");
   end Decode;

   procedure Encode (T : String; V : Long_Long_Integer) is
      R : ASN1_RESULT;
   begin
      if T = "TA" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TA_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TA := TA_Init;
         begin
            X.a := K400 (V); TA_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TS" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TS_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TS := TS_Init;
         begin
            X.s := S100 (V); TS_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TB" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TB_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TB := TB_Init;
         begin
            X.b := K100 (V); TB_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TC" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TC_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TC := TC_Init;
         begin
            X.c := K400 (V); TC_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TD" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TD_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TD := TD_Init;
         begin
            X.e := K10 (V); TD_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TZ" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TZ_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TZ := TZ_Init;
         begin
            X.z := ZU (V); TZ_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TP" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TP_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TP := TP_Init;
         begin
            X.p := P300 (V); TP_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TW" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TW_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TW := TW_Init;
         begin
            X.w := WB (V); TW_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TN" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TN_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TN := TN_Init;
         begin
            X.d.Length := Integer (V); X.d.Data := (others => 16#5A#);
            TN_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TG" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TG_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TG := TG_Init;
         begin
            X.c.v := Inner_v (V); TG_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TI" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TI_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TI := TI_Init;
         begin
            X.d.Length := Integer (V); X.d.Data := (others => 16#5A#);
            TI_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "KM" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (KM_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : constant KM := KM (V);
         begin
            KM_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      elsif T = "TS2" then
         declare
            S : Stream := adaasn1rtl.encoding.BitStream_init (TS2_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
            X : TS2 := TS2_Init;
         begin
            X.s := S100 (V); TS2_ACN_Encode_aux (X, S, R); Put_Enc (T, V, R, S);
         end;
      else
         Put_Line ("FAILED unknown type " & T);
      end if;
   exception
      when others => Put_Line ("E " & T & " " & Img (V) & " RAISED");
   end Encode;

   --  the next blank-separated word of L from position P on
   procedure Next_Word (L : String; P : in out Natural; First, Last : out Natural) is
   begin
      while P <= L'Last and then L (P) = ' ' loop
         P := P + 1;
      end loop;
      First := P;
      while P <= L'Last and then L (P) /= ' ' loop
         P := P + 1;
      end loop;
      Last := P - 1;
   end Next_Word;

   function Hex_Digit (C : Character) return Asn1Byte is
     (if C in '0' .. '9' then Character'Pos (C) - Character'Pos ('0')
      else Character'Pos (C) - Character'Pos ('A') + 10);
begin
   while not End_Of_File loop
      declare
         L : constant String := Get_Line;
         P : Natural := L'First;
         K1, K2, T1, T2, W1, W2, H1, H2 : Natural;
      begin
         Next_Word (L, P, K1, K2);
         Next_Word (L, P, T1, T2);
         Next_Word (L, P, W1, W2);
         Next_Word (L, P, H1, H2);
         if K2 >= K1 and then L (K1 .. K2) = "D" and then H2 > H1 then
            declare
               B : Bytes (1 .. (H2 - H1 + 1) / 2);
            begin
               for I in B'Range loop
                  B (I) := Hex_Digit (L (H1 + 2 * (I - 1))) * 16 + Hex_Digit (L (H1 + 2 * (I - 1) + 1));
               end loop;
               Decode (L (T1 .. T2), L (W1 .. W2), B);
            end;
         elsif K2 >= K1 and then L (K1 .. K2) = "E" and then W2 >= W1 then
            Encode (L (T1 .. T2), Long_Long_Integer'Value (L (W1 .. W2)));
         else
            Put_Line ("FAILED bad row: " & L);
         end if;
      end;
   end loop;
end Wire_Test;

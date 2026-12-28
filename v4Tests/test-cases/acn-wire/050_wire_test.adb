--  acn-wire/050 (cycle pw6, q/issues.md Issue 475): Ada twin of 050_wire_test.c. Reads the rows of 050_model.py
--  (input) on stdin and prints the same lines. The same source builds for 050.asn1 (x86) and 050b.asn1 (msp430 board),
--  with and without -slim; Wire_V2 encodes the rows of the --acn-v2 only shapes (050v2.asn1) in the --acn-v2 legs.
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ACN_WIRE_MAPPED_ENC; use ACN_WIRE_MAPPED_ENC;
with Enc_Mappers;
with Wire_Util; use Wire_Util;
with Wire_V2;
procedure Wire_Test is
   --  the field codes both modes declare in the package spec (--acn-v2 declares the code of a field held in a
   --  specialised function in the body only): OTHER
   function CName (C : Integer) return String is
   begin
      if C = ERR_ACN_ENCODE_TU8_X then return "ERR_ACN_ENCODE_TU8_X"; end if;
      if C = ERR_ACN_ENCODE_TU16B_X then return "ERR_ACN_ENCODE_TU16B_X"; end if;
      if C = ERR_ACN_ENCODE_TU16L_X then return "ERR_ACN_ENCODE_TU16L_X"; end if;
      if C = ERR_ACN_ENCODE_TU32B_X then return "ERR_ACN_ENCODE_TU32B_X"; end if;
      if C = ERR_ACN_ENCODE_TU32L_X then return "ERR_ACN_ENCODE_TU32L_X"; end if;
      if C = ERR_ACN_ENCODE_TU64B_X then return "ERR_ACN_ENCODE_TU64B_X"; end if;
      if C = ERR_ACN_ENCODE_TU64L_X then return "ERR_ACN_ENCODE_TU64L_X"; end if;
      if C = ERR_ACN_ENCODE_TU12_X then return "ERR_ACN_ENCODE_TU12_X"; end if;
      if C = ERR_ACN_ENCODE_TS8_X then return "ERR_ACN_ENCODE_TS8_X"; end if;
      if C = ERR_ACN_ENCODE_TS16B_X then return "ERR_ACN_ENCODE_TS16B_X"; end if;
      if C = ERR_ACN_ENCODE_TS16L_X then return "ERR_ACN_ENCODE_TS16L_X"; end if;
      if C = ERR_ACN_ENCODE_TS32B_X then return "ERR_ACN_ENCODE_TS32B_X"; end if;
      if C = ERR_ACN_ENCODE_TS32L_X then return "ERR_ACN_ENCODE_TS32L_X"; end if;
      if C = ERR_ACN_ENCODE_TS64B_X then return "ERR_ACN_ENCODE_TS64B_X"; end if;
      if C = ERR_ACN_ENCODE_TS64L_X then return "ERR_ACN_ENCODE_TS64L_X"; end if;
      if C = ERR_ACN_ENCODE_TS12_X then return "ERR_ACN_ENCODE_TS12_X"; end if;
      if C = ERR_ACN_ENCODE_TAU_X then return "ERR_ACN_ENCODE_TAU_X"; end if;
      if C = ERR_ACN_ENCODE_TAS_X then return "ERR_ACN_ENCODE_TAS_X"; end if;
      if C = ERR_ACN_ENCODE_TANU_X then return "ERR_ACN_ENCODE_TANU_X"; end if;
      if C = ERR_ACN_ENCODE_TANS_X then return "ERR_ACN_ENCODE_TANS_X"; end if;
      if C = ERR_ACN_ENCODE_TBCD_X then return "ERR_ACN_ENCODE_TBCD_X"; end if;
      if C = ERR_ACN_ENCODE_TBCDN_X then return "ERR_ACN_ENCODE_TBCDN_X"; end if;
      if C = ERR_ACN_ENCODE_KM then return "ERR_ACN_ENCODE_KM"; end if;
      if C = ERR_ACN_ENCODE_TN4_N then return "ERR_ACN_ENCODE_TN4_N"; end if;
      if C = ERR_ACN_ENCODE_TN8_N then return "ERR_ACN_ENCODE_TN8_N"; end if;
      if C = ERR_ACN_ENCODE_TG_LEN then return "ERR_ACN_ENCODE_TG_LEN"; end if;
      if C = ERR_ACN_ENCODE_TF_N then return "ERR_ACN_ENCODE_TF_N"; end if;
      if C = ERR_ACN_ENCODE_TQ_K then return "ERR_ACN_ENCODE_TQ_K"; end if;
      if C = ERR_ACN_ENCODE_TQ2_K then return "ERR_ACN_ENCODE_TQ2_K"; end if;
      if C = ERR_ACN_ENCODE_TB1_K then return "ERR_ACN_ENCODE_TB1_K"; end if;
      if C = ERR_ACN_ENCODE_TT_N then return "ERR_ACN_ENCODE_TT_N"; end if;
      if C = ERR_ACN_ENCODE_TL_L_ELM then return "ERR_ACN_ENCODE_TL_L_ELM"; end if;
      if C = adaasn1rtl.ERR_ACN_DET_CONSISTENCY_MISMATCH then return "ERR_ACN_DET_CONSISTENCY_MISMATCH"; end if;
      --  the codes of one mode only (Wire_V2: legacy / --acn-v2 body)
      return Wire_V2.Code_Name (C);
   end CName;

   generic
      type T is private;
      Req : Integer;
      with function Init return T;
      with procedure Set (V : in out T; A, B : Long_Long_Integer);
      with procedure Enc (val : T; bs : in out adaasn1rtl.encoding.Bitstream; result : out ASN1_RESULT);
   procedure Gen (Row : String; A, B : Long_Long_Integer);

   procedure Gen (Row : String; A, B : Long_Long_Integer) is
      S : Stream := adaasn1rtl.encoding.BitStream_init (Req + 16);
      V : T := Init;
      R : ASN1_RESULT;
   begin
      Set (V, A, B);
      Enc (V, S, R);
      Put_Row (Row, R, S, CName (R.ErrorCode));
   end Gen;

   procedure Fill (D : in out Data; N : Long_Long_Integer) is
   begin
      D.Length := Integer (N); D.Data := (others => 16#5A#);
   end Fill;

   procedure Set_TU8 (V : in out TU8; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU8;
   procedure Set_TU16B (V : in out TU16B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU16B;
   procedure Set_TU16L (V : in out TU16L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU16L;
   procedure Set_TU32B (V : in out TU32B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU32B;
   procedure Set_TU32L (V : in out TU32L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU32L;
   procedure Set_TU64B (V : in out TU64B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU64B;
   procedure Set_TU64L (V : in out TU64L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU64L;
   procedure Set_TU12 (V : in out TU12; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TU12;
   procedure Set_TS8 (V : in out TS8; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS8;
   procedure Set_TS16B (V : in out TS16B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS16B;
   procedure Set_TS16L (V : in out TS16L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS16L;
   procedure Set_TS32B (V : in out TS32B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS32B;
   procedure Set_TS32L (V : in out TS32L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS32L;
   procedure Set_TS64B (V : in out TS64B; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS64B;
   procedure Set_TS64L (V : in out TS64L; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS64L;
   procedure Set_TS12 (V : in out TS12; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TS12;
   procedure Set_TAU (V : in out TAU; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TAU;
   procedure Set_TAS (V : in out TAS; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TAS;
   procedure Set_TANU (V : in out TANU; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TANU;
   procedure Set_TANS (V : in out TANS; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := S (A);
   end Set_TANS;
   procedure Set_TBCD (V : in out TBCD; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TBCD;
   procedure Set_TBCDN (V : in out TBCDN; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := U (A);
   end Set_TBCDN;
   procedure Set_TKM (V : in out TKM; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.x := KM (A);
   end Set_TKM;
   procedure Set_TZ0 (V : in out TZ0; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; Fill (V.d, A);
   end Set_TZ0;
   procedure Set_TN4 (V : in out TN4; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; Fill (V.d, A);
   end Set_TN4;
   procedure Set_TN8 (V : in out TN8; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; Fill (V.d, A);
   end Set_TN8;
   procedure Set_TG (V : in out TG; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.c.v := Inner_v (A);
   end Set_TG;
   --  a < 0: d absent
   procedure Set_TF (V : in out TF; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#;
      if A >= 0 then
         V.Exist.d := 1; Fill (V.d, A);
      else
         V.Exist.d := 0;
      end if;
   end Set_TF;
   --  a = 1: alternative a (True), else b
   procedure Set_TQ (V : in out TQ; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#;
      V.c := (if A = 1 then TQ_c'(kind => a_PRESENT, a => True) else TQ_c'(kind => b_PRESENT, b => 0));
   end Set_TQ;
   procedure Set_TQ2 (V : in out TQ2; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#;
      V.c := (if A = 1 then CQ'(kind => a_PRESENT, a => True) else CQ'(kind => b_PRESENT, b => 0));
   end Set_TQ2;
   procedure Set_TQ3 (V : in out TQ3; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#;
      V.c := (if A = 1 then CQ'(kind => a_PRESENT, a => True) else CQ'(kind => b_PRESENT, b => 0));
   end Set_TQ3;
   procedure Set_TB1 (V : in out TB1; A, B : Long_Long_Integer) is
   begin
      V.h := 16#A5#; Fill (V.i.d, A); Fill (V.i.e, B);
   end Set_TB1;
   procedure Set_TT (V : in out TT; A, B : Long_Long_Integer) is
   begin
      V.h := 16#A5#; Fill (V.d, A); Fill (V.e, B);
   end Set_TT;
   --  the elements 0, a, 10
   procedure Set_TL (V : in out TL; A, B : Long_Long_Integer) is
      pragma Unreferenced (B);
   begin
      V.h := 16#A5#; V.l.Length := 3; V.l.Data := (0, U (A), 10);
   end Set_TL;
   --  a < 0: c is b (True), else a with the value a; b < 0: o absent, else o with the value b
   procedure Set_TKC (V : in out TKC; A, B : Long_Long_Integer) is
   begin
      V.h := 16#A5#;
      V.c := (if A >= 0 then TKC_c'(kind => a_PRESENT, a => KM (A)) else TKC_c'(kind => b_PRESENT, b => True));
      if B >= 0 then
         V.Exist.o := 1; V.o := KM (B);
      else
         V.Exist.o := 0;
      end if;
   end Set_TKC;

   procedure E_TU8 is new Gen (TU8, TU8_REQUIRED_BYTES_FOR_ACN_ENCODING, TU8_Init, Set_TU8, TU8_ACN_Encode_aux);
   procedure E_TU16B is new Gen (TU16B, TU16B_REQUIRED_BYTES_FOR_ACN_ENCODING, TU16B_Init, Set_TU16B, TU16B_ACN_Encode_aux);
   procedure E_TU16L is new Gen (TU16L, TU16L_REQUIRED_BYTES_FOR_ACN_ENCODING, TU16L_Init, Set_TU16L, TU16L_ACN_Encode_aux);
   procedure E_TU32B is new Gen (TU32B, TU32B_REQUIRED_BYTES_FOR_ACN_ENCODING, TU32B_Init, Set_TU32B, TU32B_ACN_Encode_aux);
   procedure E_TU32L is new Gen (TU32L, TU32L_REQUIRED_BYTES_FOR_ACN_ENCODING, TU32L_Init, Set_TU32L, TU32L_ACN_Encode_aux);
   procedure E_TU64B is new Gen (TU64B, TU64B_REQUIRED_BYTES_FOR_ACN_ENCODING, TU64B_Init, Set_TU64B, TU64B_ACN_Encode_aux);
   procedure E_TU64L is new Gen (TU64L, TU64L_REQUIRED_BYTES_FOR_ACN_ENCODING, TU64L_Init, Set_TU64L, TU64L_ACN_Encode_aux);
   procedure E_TU12 is new Gen (TU12, TU12_REQUIRED_BYTES_FOR_ACN_ENCODING, TU12_Init, Set_TU12, TU12_ACN_Encode_aux);
   procedure E_TS8 is new Gen (TS8, TS8_REQUIRED_BYTES_FOR_ACN_ENCODING, TS8_Init, Set_TS8, TS8_ACN_Encode_aux);
   procedure E_TS16B is new Gen (TS16B, TS16B_REQUIRED_BYTES_FOR_ACN_ENCODING, TS16B_Init, Set_TS16B, TS16B_ACN_Encode_aux);
   procedure E_TS16L is new Gen (TS16L, TS16L_REQUIRED_BYTES_FOR_ACN_ENCODING, TS16L_Init, Set_TS16L, TS16L_ACN_Encode_aux);
   procedure E_TS32B is new Gen (TS32B, TS32B_REQUIRED_BYTES_FOR_ACN_ENCODING, TS32B_Init, Set_TS32B, TS32B_ACN_Encode_aux);
   procedure E_TS32L is new Gen (TS32L, TS32L_REQUIRED_BYTES_FOR_ACN_ENCODING, TS32L_Init, Set_TS32L, TS32L_ACN_Encode_aux);
   procedure E_TS64B is new Gen (TS64B, TS64B_REQUIRED_BYTES_FOR_ACN_ENCODING, TS64B_Init, Set_TS64B, TS64B_ACN_Encode_aux);
   procedure E_TS64L is new Gen (TS64L, TS64L_REQUIRED_BYTES_FOR_ACN_ENCODING, TS64L_Init, Set_TS64L, TS64L_ACN_Encode_aux);
   procedure E_TS12 is new Gen (TS12, TS12_REQUIRED_BYTES_FOR_ACN_ENCODING, TS12_Init, Set_TS12, TS12_ACN_Encode_aux);
   procedure E_TAU is new Gen (TAU, TAU_REQUIRED_BYTES_FOR_ACN_ENCODING, TAU_Init, Set_TAU, TAU_ACN_Encode_aux);
   procedure E_TAS is new Gen (TAS, TAS_REQUIRED_BYTES_FOR_ACN_ENCODING, TAS_Init, Set_TAS, TAS_ACN_Encode_aux);
   procedure E_TANU is new Gen (TANU, TANU_REQUIRED_BYTES_FOR_ACN_ENCODING, TANU_Init, Set_TANU, TANU_ACN_Encode_aux);
   procedure E_TANS is new Gen (TANS, TANS_REQUIRED_BYTES_FOR_ACN_ENCODING, TANS_Init, Set_TANS, TANS_ACN_Encode_aux);
   procedure E_TBCD is new Gen (TBCD, TBCD_REQUIRED_BYTES_FOR_ACN_ENCODING, TBCD_Init, Set_TBCD, TBCD_ACN_Encode_aux);
   procedure E_TBCDN is new Gen (TBCDN, TBCDN_REQUIRED_BYTES_FOR_ACN_ENCODING, TBCDN_Init, Set_TBCDN, TBCDN_ACN_Encode_aux);
   procedure E_TKM is new Gen (TKM, TKM_REQUIRED_BYTES_FOR_ACN_ENCODING, TKM_Init, Set_TKM, TKM_ACN_Encode_aux);
   procedure E_TZ0 is new Gen (TZ0, TZ0_REQUIRED_BYTES_FOR_ACN_ENCODING, TZ0_Init, Set_TZ0, TZ0_ACN_Encode_aux);
   procedure E_TN4 is new Gen (TN4, TN4_REQUIRED_BYTES_FOR_ACN_ENCODING, TN4_Init, Set_TN4, TN4_ACN_Encode_aux);
   procedure E_TN8 is new Gen (TN8, TN8_REQUIRED_BYTES_FOR_ACN_ENCODING, TN8_Init, Set_TN8, TN8_ACN_Encode_aux);
   procedure E_TG is new Gen (TG, TG_REQUIRED_BYTES_FOR_ACN_ENCODING, TG_Init, Set_TG, TG_ACN_Encode_aux);
   procedure E_TF is new Gen (TF, TF_REQUIRED_BYTES_FOR_ACN_ENCODING, TF_Init, Set_TF, TF_ACN_Encode_aux);
   procedure E_TQ is new Gen (TQ, TQ_REQUIRED_BYTES_FOR_ACN_ENCODING, TQ_Init, Set_TQ, TQ_ACN_Encode_aux);
   procedure E_TQ2 is new Gen (TQ2, TQ2_REQUIRED_BYTES_FOR_ACN_ENCODING, TQ2_Init, Set_TQ2, TQ2_ACN_Encode_aux);
   procedure E_TQ3 is new Gen (TQ3, TQ3_REQUIRED_BYTES_FOR_ACN_ENCODING, TQ3_Init, Set_TQ3, TQ3_ACN_Encode_aux);
   procedure E_TB1 is new Gen (TB1, TB1_REQUIRED_BYTES_FOR_ACN_ENCODING, TB1_Init, Set_TB1, TB1_ACN_Encode_aux);
   procedure E_TT is new Gen (TT, TT_REQUIRED_BYTES_FOR_ACN_ENCODING, TT_Init, Set_TT, TT_ACN_Encode_aux);
   procedure E_TL is new Gen (TL, TL_REQUIRED_BYTES_FOR_ACN_ENCODING, TL_Init, Set_TL, TL_ACN_Encode_aux);
   procedure E_TKC is new Gen (TKC, TKC_REQUIRED_BYTES_FOR_ACN_ENCODING, TKC_Init, Set_TKC, TKC_ACN_Encode_aux);

   procedure Encode (T, Row : String; A, B : Long_Long_Integer) is
      Found : Boolean;
   begin
      if T = "TU8" then E_TU8 (Row, A, B);
      elsif T = "TU16B" then E_TU16B (Row, A, B);
      elsif T = "TU16L" then E_TU16L (Row, A, B);
      elsif T = "TU32B" then E_TU32B (Row, A, B);
      elsif T = "TU32L" then E_TU32L (Row, A, B);
      elsif T = "TU64B" then E_TU64B (Row, A, B);
      elsif T = "TU64L" then E_TU64L (Row, A, B);
      elsif T = "TU12" then E_TU12 (Row, A, B);
      elsif T = "TS8" then E_TS8 (Row, A, B);
      elsif T = "TS16B" then E_TS16B (Row, A, B);
      elsif T = "TS16L" then E_TS16L (Row, A, B);
      elsif T = "TS32B" then E_TS32B (Row, A, B);
      elsif T = "TS32L" then E_TS32L (Row, A, B);
      elsif T = "TS64B" then E_TS64B (Row, A, B);
      elsif T = "TS64L" then E_TS64L (Row, A, B);
      elsif T = "TS12" then E_TS12 (Row, A, B);
      elsif T = "TAU" then E_TAU (Row, A, B);
      elsif T = "TAS" then E_TAS (Row, A, B);
      elsif T = "TANU" then E_TANU (Row, A, B);
      elsif T = "TANS" then E_TANS (Row, A, B);
      elsif T = "TBCD" then E_TBCD (Row, A, B);
      elsif T = "TBCDN" then E_TBCDN (Row, A, B);
      elsif T = "TKM" then E_TKM (Row, A, B);
      elsif T = "TZ0" then E_TZ0 (Row, A, B);
      elsif T = "TN4" then E_TN4 (Row, A, B);
      elsif T = "TN8" then E_TN8 (Row, A, B);
      elsif T = "TG" then E_TG (Row, A, B);
      elsif T = "TF" then E_TF (Row, A, B);
      elsif T = "TQ" then E_TQ (Row, A, B);
      elsif T = "TQ2" then E_TQ2 (Row, A, B);
      elsif T = "TQ3" then E_TQ3 (Row, A, B);
      elsif T = "TB1" then E_TB1 (Row, A, B);
      elsif T = "TT" then E_TT (Row, A, B);
      elsif T = "TL" then E_TL (Row, A, B);
      elsif T = "TKC" then E_TKC (Row, A, B);
      else
         Wire_V2.Encode (T, Row, A, B, Found);
         if not Found then
            Put_Line ("FAILED unknown type " & T);
         end if;
      end if;
   exception
      when others => Put_Line ("E " & Row & " RAISED");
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
begin
   while not End_Of_File loop
      declare
         L : constant String := Get_Line;
         P : Natural := L'First;
         K1, K2, T1, T2, O1, O2, A1, A2, B1, B2 : Natural;
      begin
         Next_Word (L, P, K1, K2);
         Next_Word (L, P, T1, T2);
         Next_Word (L, P, O1, O2);
         Next_Word (L, P, A1, A2);
         Next_Word (L, P, B1, B2);
         if K2 >= K1 and then L (K1 .. K2) = "E" and then B2 >= B1 then
            --  the offset (in the signed range of the word size) as the mapping functions take it
            Enc_Mappers.Off_S := Asn1Int (Long_Long_Integer'Value (L (O1 .. O2)));
            Enc_Mappers.Off_U := adaasn1rtl.encoding.To_UInt (Enc_Mappers.Off_S);
            Encode (L (T1 .. T2), L (T1 .. B2), Long_Long_Integer'Value (L (A1 .. A2)),
                    Long_Long_Integer'Value (L (B1 .. B2)));
         else
            Put_Line ("FAILED bad row: " & L);
         end if;
      end;
   end loop;
end Wire_Test;

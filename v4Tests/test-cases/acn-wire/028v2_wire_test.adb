--  Checks of 028v2.asn1 / 028v2.acn in Ada (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only (legacy cannot build
--  these shapes), with and without -gnata; Issue 307): the rows of 028_wire_test.c built with -DWIRE_ACNV2 (CHOICE
--  regions, contents with an ACN parameter, a site that overrides the contents' encoding), the same row checks as
--  028_wire_test.adb, and an encode that fails inside the contents of a region (TQ) leaves Align_Origin 0, so the same
--  stream then encodes a value exactly as a fresh stream does.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_align_origin_v2; use acn_wire_align_origin_v2;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      type T is private;
      Required_Bits : Natural;
      with procedure Encode
        (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
      with function Init return T;
   package Rows is
      procedure Row (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural);
   end Rows;

   package body Rows is

      --  encode V from bit Off into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit position
      --  and bytes pinned, nothing after the end; decode from the same stream holding only the written octets
      procedure Row (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         D : T := Init;
         R : ASN1_RESULT;
         Ctx : constant String := Name & " from bit" & Natural'Image (Off);
      begin
         if Expected'Length /= (End_Bit + 7) / 8 or else End_Bit > Off + Required_Bits then
            Fail (Ctx & ": row");
            return;
         end if;
         S.Current_Bit_Pos := Off;
         Encode (V, S, R);
         if not R.Success then
            Fail (Ctx & ": encode");
            return;
         end if;
         if S.Current_Bit_Pos /= End_Bit or else S.Buffer (1 .. Expected'Length) /= Expected then
            Fail (Ctx & ": encoded bytes, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if S.Align_Origin /= 0 then
            Fail (Ctx & ": encode left Align_Origin" & Natural'Image (S.Align_Origin));
         end if;
         if (for some K in Expected'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Ctx & ": octets after the end");
         end if;
         S.Buffer := (others => 0);
         S.Buffer (1 .. Expected'Length) := Expected;
         S.Current_Bit_Pos := Off;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= End_Bit then
            Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if S.Align_Origin /= 0 then
            Fail (Ctx & ": decode left Align_Origin" & Natural'Image (S.Align_Origin));
         end if;
      exception
         when others =>
            Fail (Ctx & ": exception");
      end Row;

   end Rows;

   procedure Dec_TCH (V : in out TCH; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TCH_ACN_Decode_aux (V, S, R);
   end Dec_TCH;
   package P_TCH is new Rows (TCH, TCH_REQUIRED_BITS_FOR_ACN_ENCODING, TCH_ACN_Encode_aux, Dec_TCH, TCH_Equal, TCH_Init);

   procedure Dec_TCHP (V : in out TCHP; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TCHP_ACN_Decode_aux (V, S, R);
   end Dec_TCHP;
   package P_TCHP is new Rows (TCHP, TCHP_REQUIRED_BITS_FOR_ACN_ENCODING, TCHP_ACN_Encode_aux, Dec_TCHP, TCHP_Equal, TCHP_Init);

   procedure Dec_TCHA (V : in out TCHA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TCHA_ACN_Decode_aux (V, S, R);
   end Dec_TCHA;
   package P_TCHA is new Rows (TCHA, TCHA_REQUIRED_BITS_FOR_ACN_ENCODING, TCHA_ACN_Encode_aux, Dec_TCHA, TCHA_Equal, TCHA_Init);

   procedure Dec_TCHW (V : in out TCHW; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TCHW_ACN_Decode_aux (V, S, R);
   end Dec_TCHW;
   package P_TCHW is new Rows (TCHW, TCHW_REQUIRED_BITS_FOR_ACN_ENCODING, TCHW_ACN_Encode_aux, Dec_TCHW, TCHW_Equal, TCHW_Init);

   procedure Dec_TCHB (V : in out TCHB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TCHB_ACN_Decode_aux (V, S, R);
   end Dec_TCHB;
   package P_TCHB is new Rows (TCHB, TCHB_REQUIRED_BITS_FOR_ACN_ENCODING, TCHB_ACN_Encode_aux, Dec_TCHB, TCHB_Equal, TCHB_Init);

   procedure Dec_TP (V : in out TP; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TP_ACN_Decode_aux (V, S, R);
   end Dec_TP;
   package P_TP is new Rows (TP, TP_REQUIRED_BITS_FOR_ACN_ENCODING, TP_ACN_Encode_aux, Dec_TP, TP_Equal, TP_Init);

   procedure Dec_TPB (V : in out TPB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TPB_ACN_Decode_aux (V, S, R);
   end Dec_TPB;
   package P_TPB is new Rows (TPB, TPB_REQUIRED_BITS_FOR_ACN_ENCODING, TPB_ACN_Encode_aux, Dec_TPB, TPB_Equal, TPB_Init);

   procedure Dec_TSP (V : in out TSP; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TSP_ACN_Decode_aux (V, S, R);
   end Dec_TSP;
   package P_TSP is new Rows (TSP, TSP_REQUIRED_BITS_FOR_ACN_ENCODING, TSP_ACN_Encode_aux, Dec_TSP, TSP_Equal, TSP_Init);

   procedure Dec_TQ (V : in out TQ; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TQ_ACN_Decode_aux (V, S, R);
   end Dec_TQ;
   package P_TQ is new Rows (TQ, TQ_REQUIRED_BITS_FOR_ACN_ENCODING, TQ_ACN_Encode_aux, Dec_TQ, TQ_Equal, TQ_Init);

   procedure Check_tch is
      V : TCH := TCH_Init;
   begin
      V.b := 21; V.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); V.z := 3;
      P_TCH.Row ("tch", V, 0, (16#A8#, 16#1A#, 16#80#, 16#01#, 16#80#, 16#C0#), 42);
      P_TCH.Row ("tch", V, 3, (16#15#, 16#03#, 16#50#, 16#00#, 16#30#, 16#C0#), 42);
      P_TCH.Row ("tch", V, 5, (16#05#, 16#40#, 16#D4#, 16#00#, 16#0C#, 16#00#, 16#C0#), 50);
      P_TCH.Row ("tch", V, 11, (16#00#, 16#15#, 16#03#, 16#50#, 16#00#, 16#30#, 16#C0#), 50);
      P_TCH.Row ("tch", V, 13, (16#00#, 16#05#, 16#40#, 16#D4#, 16#00#, 16#0C#, 16#00#, 16#C0#), 58);
      P_TCH.Row ("tch", V, 19, (16#00#, 16#00#, 16#15#, 16#03#, 16#50#, 16#00#, 16#30#, 16#C0#), 58);
      P_TCH.Row ("tch", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#40#, 16#D4#, 16#00#, 16#0C#, 16#00#, 16#C0#), 74);
   end Check_tch;

   procedure Check_tchb is
      V : TCH := TCH_Init;
   begin
      V.b := 6; V.ch := (kind => b_PRESENT, b => (d => 2, y => 9)); V.z := 1;
      P_TCH.Row ("tchb", V, 0, (16#30#, 16#16#, 16#02#, 16#40#, 16#40#), 34);
      P_TCH.Row ("tchb", V, 3, (16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 34);
      P_TCH.Row ("tchb", V, 5, (16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 42);
      P_TCH.Row ("tchb", V, 11, (16#00#, 16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 42);
      P_TCH.Row ("tchb", V, 13, (16#00#, 16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 50);
      P_TCH.Row ("tchb", V, 19, (16#00#, 16#00#, 16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 50);
      P_TCH.Row ("tchb", V, 29, (16#00#, 16#00#, 16#00#, 16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 66);
   end Check_tchb;

   procedure Check_tchp is
      V : TCHP := TCHP_Init;
   begin
      V.b := 21; V.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); V.z := 3;
      P_TCHP.Row ("tchp", V, 0, (16#AA#, 16#07#, 16#40#, 16#00#, 16#C0#, 16#C0#), 42);
      P_TCHP.Row ("tchp", V, 3, (16#15#, 16#40#, 16#E8#, 16#00#, 16#18#, 16#00#, 16#C0#), 50);
      P_TCHP.Row ("tchp", V, 5, (16#05#, 16#50#, 16#3A#, 16#00#, 16#06#, 16#00#, 16#C0#), 50);
      P_TCHP.Row ("tchp", V, 11, (16#00#, 16#15#, 16#40#, 16#E8#, 16#00#, 16#18#, 16#00#, 16#C0#), 58);
      P_TCHP.Row ("tchp", V, 13, (16#00#, 16#05#, 16#50#, 16#3A#, 16#00#, 16#06#, 16#00#, 16#C0#), 58);
      P_TCHP.Row ("tchp", V, 19, (16#00#, 16#00#, 16#15#, 16#40#, 16#E8#, 16#00#, 16#18#, 16#00#, 16#C0#), 66);
      P_TCHP.Row ("tchp", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#50#, 16#3A#, 16#00#, 16#06#, 16#00#, 16#C0#), 74);
   end Check_tchp;

   procedure Check_tcha is
      V : TCHA := TCHA_Init;
   begin
      V.b := 21; V.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); V.z := 3;
      P_TCHA.Row ("tcha", V, 0, (16#A8#, 16#18#, 16#A0#, 16#00#, 16#60#, 16#C0#), 42);
      P_TCHA.Row ("tcha", V, 3, (16#15#, 16#04#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#C0#), 50);
      P_TCHA.Row ("tcha", V, 5, (16#05#, 16#41#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#00#, 16#C0#), 58);
      P_TCHA.Row ("tcha", V, 11, (16#00#, 16#15#, 16#04#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#C0#), 58);
      P_TCHA.Row ("tcha", V, 13, (16#00#, 16#05#, 16#41#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#00#, 16#C0#), 66);
      P_TCHA.Row ("tcha", V, 19, (16#00#, 16#00#, 16#15#, 16#04#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#C0#), 66);
      P_TCHA.Row ("tcha", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#41#, 16#00#, 16#A0#, 16#00#, 16#60#, 16#00#, 16#C0#), 82);
   end Check_tcha;

   procedure Check_tchab is
      V : TCHA := TCHA_Init;
   begin
      V.b := 6; V.ch := (kind => b_PRESENT, b => (d => 2, y => 9)); V.z := 1;
      P_TCHA.Row ("tchab", V, 0, (16#30#, 16#16#, 16#02#, 16#40#, 16#40#), 34);
      P_TCHA.Row ("tchab", V, 3, (16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 34);
      P_TCHA.Row ("tchab", V, 5, (16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 42);
      P_TCHA.Row ("tchab", V, 11, (16#00#, 16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 42);
      P_TCHA.Row ("tchab", V, 13, (16#00#, 16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 50);
      P_TCHA.Row ("tchab", V, 19, (16#00#, 16#00#, 16#06#, 16#02#, 16#C0#, 16#48#, 16#40#), 50);
      P_TCHA.Row ("tchab", V, 29, (16#00#, 16#00#, 16#00#, 16#01#, 16#80#, 16#B0#, 16#12#, 16#00#, 16#40#), 66);
   end Check_tchab;

   procedure Check_tchw is
      V : TCHW := TCHW_Init;
   begin
      V.b := 21; V.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); V.z := 3;
      P_TCHW.Row ("tchw", V, 0, (16#A8#, 16#18#, 16#50#, 16#00#, 16#30#, 16#C0#), 42);
      P_TCHW.Row ("tchw", V, 3, (16#15#, 16#03#, 16#50#, 16#00#, 16#30#, 16#C0#), 42);
      P_TCHW.Row ("tchw", V, 5, (16#05#, 16#41#, 16#40#, 16#00#, 16#50#, 16#00#, 16#30#, 16#00#, 16#C0#), 66);
      P_TCHW.Row ("tchw", V, 11, (16#00#, 16#15#, 16#04#, 16#00#, 16#50#, 16#00#, 16#30#, 16#C0#), 58);
      P_TCHW.Row ("tchw", V, 13, (16#00#, 16#05#, 16#41#, 16#00#, 16#50#, 16#00#, 16#30#, 16#00#, 16#C0#), 66);
      P_TCHW.Row ("tchw", V, 19, (16#00#, 16#00#, 16#15#, 16#03#, 16#50#, 16#00#, 16#30#, 16#C0#), 58);
      P_TCHW.Row ("tchw", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#41#, 16#00#, 16#50#, 16#00#, 16#30#, 16#00#, 16#C0#), 82);
   end Check_tchw;

   procedure Check_tchbit is
      V : TCHB := TCHB_Init;
   begin
      V.b := 21; V.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); V.z := 3;
      P_TCHB.Row ("tchbit", V, 0, (16#A8#, 16#A2#, 16#80#, 16#01#, 16#80#, 16#C0#), 42);
      P_TCHB.Row ("tchbit", V, 3, (16#15#, 16#14#, 16#50#, 16#00#, 16#30#, 16#C0#), 42);
      P_TCHB.Row ("tchbit", V, 5, (16#05#, 16#45#, 16#14#, 16#00#, 16#0C#, 16#C0#), 42);
      P_TCHB.Row ("tchbit", V, 11, (16#00#, 16#15#, 16#14#, 16#50#, 16#00#, 16#30#, 16#C0#), 50);
      P_TCHB.Row ("tchbit", V, 13, (16#00#, 16#05#, 16#45#, 16#14#, 16#00#, 16#0C#, 16#C0#), 50);
      P_TCHB.Row ("tchbit", V, 19, (16#00#, 16#00#, 16#15#, 16#14#, 16#50#, 16#00#, 16#30#, 16#C0#), 58);
      P_TCHB.Row ("tchbit", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#45#, 16#14#, 16#00#, 16#0C#, 16#C0#), 66);
   end Check_tchbit;

   procedure Check_tp is
      V : TP := TP_Init;
   begin
      V.b := 21; V.payload.c := 5; V.payload.w.Length := 2; V.payload.w.Data (1 .. 2) := (1, 2); V.z := 3;
      P_TP.Row ("tp", V, 0, (16#AC#, 16#07#, 16#40#, 16#00#, 16#50#, 16#C0#), 42);
      P_TP.Row ("tp", V, 3, (16#15#, 16#80#, 16#E8#, 16#00#, 16#0A#, 16#00#, 16#C0#), 50);
      P_TP.Row ("tp", V, 5, (16#05#, 16#60#, 16#3A#, 16#00#, 16#02#, 16#80#, 16#C0#), 50);
      P_TP.Row ("tp", V, 11, (16#00#, 16#15#, 16#80#, 16#E8#, 16#00#, 16#0A#, 16#00#, 16#C0#), 58);
      P_TP.Row ("tp", V, 13, (16#00#, 16#05#, 16#60#, 16#3A#, 16#00#, 16#02#, 16#80#, 16#C0#), 58);
      P_TP.Row ("tp", V, 19, (16#00#, 16#00#, 16#15#, 16#80#, 16#E8#, 16#00#, 16#0A#, 16#00#, 16#C0#), 66);
      P_TP.Row ("tp", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#60#, 16#3A#, 16#00#, 16#02#, 16#80#, 16#C0#), 74);
   end Check_tp;

   procedure Check_tpb is
      V : TPB := TPB_Init;
   begin
      V.b := 21; V.payload.c := 5; V.payload.w.Length := 2; V.payload.w.Data (1 .. 2) := (1, 2); V.z := 3;
      P_TPB.Row ("tpb", V, 0, (16#AC#, 16#2D#, 16#40#, 16#00#, 16#50#, 16#C0#), 42);
      P_TPB.Row ("tpb", V, 3, (16#15#, 16#85#, 16#A8#, 16#00#, 16#0A#, 16#C0#), 42);
      P_TPB.Row ("tpb", V, 5, (16#05#, 16#61#, 16#6A#, 16#00#, 16#02#, 16#80#, 16#C0#), 50);
      P_TPB.Row ("tpb", V, 11, (16#00#, 16#15#, 16#85#, 16#A8#, 16#00#, 16#0A#, 16#C0#), 50);
      P_TPB.Row ("tpb", V, 13, (16#00#, 16#05#, 16#61#, 16#6A#, 16#00#, 16#02#, 16#80#, 16#C0#), 58);
      P_TPB.Row ("tpb", V, 19, (16#00#, 16#00#, 16#15#, 16#85#, 16#A8#, 16#00#, 16#0A#, 16#C0#), 58);
      P_TPB.Row ("tpb", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#61#, 16#6A#, 16#00#, 16#02#, 16#80#, 16#C0#), 74);
   end Check_tpb;

   procedure Check_tsp is
      V : TSP := TSP_Init;
   begin
      V.b := 5; V.payload.c := 6; V.payload.x := 3; V.z := 2;
      P_TSP.Row ("tsp", V, 0, (16#B6#, 16#00#, 16#03#, 16#04#), 31);
      P_TSP.Row ("tsp", V, 3, (16#16#, 16#C0#, 16#00#, 16#60#, 16#80#), 34);
      P_TSP.Row ("tsp", V, 5, (16#05#, 16#B0#, 16#00#, 16#18#, 16#20#), 36);
      P_TSP.Row ("tsp", V, 11, (16#00#, 16#16#, 16#C0#, 16#00#, 16#60#, 16#80#), 42);
      P_TSP.Row ("tsp", V, 13, (16#00#, 16#05#, 16#B0#, 16#00#, 16#18#, 16#20#), 44);
      P_TSP.Row ("tsp", V, 19, (16#00#, 16#00#, 16#16#, 16#C0#, 16#00#, 16#60#, 16#80#), 50);
      P_TSP.Row ("tsp", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#, 16#00#, 16#18#, 16#20#), 60);
   end Check_tsp;

   procedure Check_tq is
      V : TQ := TQ_Init;
   begin
      V.b := 21; V.payload.c := 5; V.payload.w1.Exist.x := 1; V.payload.w1.x := 2; V.payload.Exist.o := 1; V.payload.o := 1; V.payload.w.Length := 1; V.payload.w.Data (1) := 3; V.z := 1;
      P_TQ.Row ("tq", V, 0, (16#AA#, 16#07#, 16#72#, 16#00#, 16#C0#, 16#40#), 42);
      P_TQ.Row ("tq", V, 3, (16#15#, 16#40#, 16#EE#, 16#40#, 16#18#, 16#00#, 16#40#), 50);
      P_TQ.Row ("tq", V, 5, (16#05#, 16#50#, 16#3B#, 16#90#, 16#06#, 16#00#, 16#40#), 50);
      P_TQ.Row ("tq", V, 11, (16#00#, 16#15#, 16#40#, 16#EE#, 16#40#, 16#18#, 16#00#, 16#40#), 58);
      P_TQ.Row ("tq", V, 13, (16#00#, 16#05#, 16#50#, 16#3B#, 16#90#, 16#06#, 16#00#, 16#40#), 58);
      P_TQ.Row ("tq", V, 19, (16#00#, 16#00#, 16#15#, 16#40#, 16#EE#, 16#40#, 16#18#, 16#00#, 16#40#), 66);
      P_TQ.Row ("tq", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#50#, 16#3B#, 16#90#, 16#06#, 16#00#, 16#40#), 74);
   end Check_tq;
   --  TQ: w1 makes the ACN field m TRUE, the absent o makes it FALSE; m and its consumers are inside the contents of
   --  the region (inline in the specialised function), whose patch of m fails and returns early. The encode fails and
   --  leaves Align_Origin 0: the same stream, rewound by hand, then encodes a value exactly as a fresh stream
   procedure Check_Failed_Encode is
      V : TQ := TQ_Init;
      C : TCH := TCH_Init;
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (16);
      F : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (16);
      R : ASN1_RESULT;
   begin
      V.b := 21; V.payload.c := 5; V.payload.w1.Exist.x := 1; V.payload.w1.x := 2; V.payload.Exist.o := 0;
      V.payload.w.Length := 1; V.payload.w.Data (1) := 3; V.z := 1;
      C.b := 21; C.ch := (kind => a_PRESENT, a => (c => 5, x => 3)); C.z := 3;
      for Off in 0 .. 31 loop
         S := adaasn1rtl.encoding.BitStream_init (16);
         S.Current_Bit_Pos := Off;
         TQ_ACN_Encode_aux (V, S, R);
         if R.Success or else S.Align_Origin /= 0 then
            Fail ("failed encode from bit" & Natural'Image (Off) & ": encode or Align_Origin");
         end if;
         S.Buffer := (others => 0);
         S.Current_Bit_Pos := 3;
         TCH_ACN_Encode_aux (C, S, R);
         F := adaasn1rtl.encoding.BitStream_init (16);
         F.Current_Bit_Pos := 3;
         TCH_ACN_Encode_aux (C, F, R);
         if S.Current_Bit_Pos /= F.Current_Bit_Pos or else S.Buffer /= F.Buffer then
            Fail ("failed encode from bit" & Natural'Image (Off) & ": the reused stream encodes differently");
         end if;
      end loop;
   end Check_Failed_Encode;

begin
   Check_tch;
   Check_tchb;
   Check_tchp;
   Check_tcha;
   Check_tchab;
   Check_tchw;
   Check_tchbit;
   Check_tp;
   Check_tpb;
   Check_tsp;
   Check_tq;
   Check_Failed_Encode;
end Wire_Test;

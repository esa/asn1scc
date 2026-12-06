--  Checks of 028.asn1 / 028.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 307): the full rows of 028_wire_test.c. An align-to-next inside the contents of an OCTET / BIT STRING
--  CONTAINING counts from the first bit of the contents (legacy encodes them in a stream of their own; --acn-v2 runs
--  them in place and sets Bitstream.Align_Origin around them). Each value is encoded with the _aux encoder from bits 0,
--  3, 5, 11, 13, 19 and 29 into a stream of exactly (start + REQUIRED_BITS + 7) / 8 octets: success, end bit position
--  and bytes pinned (legacy's bytes; nothing written after the end), Align_Origin back to 0, then decoded from the same
--  stream holding only the written octets (Equal, end position, Align_Origin 0). Also: a region whose length is one
--  octet short (its view ends with the padding inside the contents) is rejected by the decoder (TA). No short buffers:
--  a stream shorter than REQUIRED_BITS violates the encoder precondition.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_align_origin; use acn_wire_align_origin;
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

   procedure Dec_TA (V : in out TA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TA_ACN_Decode_aux (V, S, R);
   end Dec_TA;
   package P_TA is new Rows (TA, TA_REQUIRED_BITS_FOR_ACN_ENCODING, TA_ACN_Encode_aux, Dec_TA, TA_Equal, TA_Init);

   procedure Dec_TA2 (V : in out TA2; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TA2_ACN_Decode_aux (V, S, R);
   end Dec_TA2;
   package P_TA2 is new Rows (TA2, TA2_REQUIRED_BITS_FOR_ACN_ENCODING, TA2_ACN_Encode_aux, Dec_TA2, TA2_Equal, TA2_Init);

   procedure Dec_TW (V : in out TW; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TW_ACN_Decode_aux (V, S, R);
   end Dec_TW;
   package P_TW is new Rows (TW, TW_REQUIRED_BITS_FOR_ACN_ENCODING, TW_ACN_Encode_aux, Dec_TW, TW_Equal, TW_Init);

   procedure Dec_TD (V : in out TD; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TD_ACN_Decode_aux (V, S, R);
   end Dec_TD;
   package P_TD is new Rows (TD, TD_REQUIRED_BITS_FOR_ACN_ENCODING, TD_ACN_Encode_aux, Dec_TD, TD_Equal, TD_Init);

   procedure Dec_TBE (V : in out TBE; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TBE_ACN_Decode_aux (V, S, R);
   end Dec_TBE;
   package P_TBE is new Rows (TBE, TBE_REQUIRED_BITS_FOR_ACN_ENCODING, TBE_ACN_Encode_aux, Dec_TBE, TBE_Equal, TBE_Init);

   procedure Dec_TBX (V : in out TBX; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TBX_ACN_Decode_aux (V, S, R);
   end Dec_TBX;
   package P_TBX is new Rows (TBX, TBX_REQUIRED_BITS_FOR_ACN_ENCODING, TBX_ACN_Encode_aux, Dec_TBX, TBX_Equal, TBX_Init);

   procedure Dec_TN (V : in out TN; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TN_ACN_Decode_aux (V, S, R);
   end Dec_TN;
   package P_TN is new Rows (TN, TN_REQUIRED_BITS_FOR_ACN_ENCODING, TN_ACN_Encode_aux, Dec_TN, TN_Equal, TN_Init);

   procedure Dec_TZ (V : in out TZ; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TZ_ACN_Decode_aux (V, S, R);
   end Dec_TZ;
   package P_TZ is new Rows (TZ, TZ_REQUIRED_BITS_FOR_ACN_ENCODING, TZ_ACN_Encode_aux, Dec_TZ, TZ_Equal, TZ_Init);

   procedure Dec_DA (V : in out DA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      DA_ACN_Decode_aux (V, S, R);
   end Dec_DA;
   package P_DA is new Rows (DA, DA_REQUIRED_BITS_FOR_ACN_ENCODING, DA_ACN_Encode_aux, Dec_DA, DA_Equal, DA_Init);

   procedure Dec_DA2 (V : in out DA2; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      DA2_ACN_Decode_aux (V, S, R);
   end Dec_DA2;
   package P_DA2 is new Rows (DA2, DA2_REQUIRED_BITS_FOR_ACN_ENCODING, DA2_ACN_Encode_aux, Dec_DA2, DA2_Equal, DA2_Init);

   procedure Dec_TF (V : in out TF; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TF_ACN_Decode_aux (V, S, R);
   end Dec_TF;
   package P_TF is new Rows (TF, TF_REQUIRED_BITS_FOR_ACN_ENCODING, TF_ACN_Encode_aux, Dec_TF, TF_Equal, TF_Init);

   procedure Dec_T0 (V : in out T0; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      T0_ACN_Decode_aux (V, S, R);
   end Dec_T0;
   package P_T0 is new Rows (T0, T0_REQUIRED_BITS_FOR_ACN_ENCODING, T0_ACN_Encode_aux, Dec_T0, T0_Equal, T0_Init);

   procedure Dec_TS (V : in out TS; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TS_ACN_Decode_aux (V, S, R);
   end Dec_TS;
   package P_TS is new Rows (TS, TS_REQUIRED_BITS_FOR_ACN_ENCODING, TS_ACN_Encode_aux, Dec_TS, TS_Equal, TS_Init);

   procedure Check_ta is
      V : TA := TA_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_TA.Row ("ta", V, 0, (16#B6#, 16#0C#, 16#08#), 22);
      P_TA.Row ("ta", V, 3, (16#16#, 16#C1#, 16#81#, 16#00#), 25);
      P_TA.Row ("ta", V, 5, (16#05#, 16#B0#, 16#60#, 16#40#), 27);
      P_TA.Row ("ta", V, 11, (16#00#, 16#16#, 16#C1#, 16#81#, 16#00#), 33);
      P_TA.Row ("ta", V, 13, (16#00#, 16#05#, 16#B0#, 16#60#, 16#40#), 35);
      P_TA.Row ("ta", V, 19, (16#00#, 16#00#, 16#16#, 16#C1#, 16#81#, 16#00#), 41);
      P_TA.Row ("ta", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#, 16#60#, 16#40#), 51);
   end Check_ta;

   procedure Check_ta2 is
      V : TA2 := TA2_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_TA2.Row ("ta2", V, 0, (16#A0#, 16#4C#, 16#18#, 16#10#), 29);
      P_TA2.Row ("ta2", V, 3, (16#14#, 16#09#, 16#83#, 16#02#), 32);
      P_TA2.Row ("ta2", V, 5, (16#05#, 16#02#, 16#60#, 16#C0#, 16#80#), 34);
      P_TA2.Row ("ta2", V, 11, (16#00#, 16#14#, 16#09#, 16#83#, 16#02#), 40);
      P_TA2.Row ("ta2", V, 13, (16#00#, 16#05#, 16#02#, 16#60#, 16#C0#, 16#80#), 42);
      P_TA2.Row ("ta2", V, 19, (16#00#, 16#00#, 16#14#, 16#09#, 16#83#, 16#02#), 48);
      P_TA2.Row ("ta2", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#02#, 16#60#, 16#C0#, 16#80#), 58);
   end Check_ta2;

   procedure Check_tw is
      V : TW := TW_Init;
   begin
      V.h.Data := (16#FF#, 16#00#); V.payload.c := 16#FF#; V.payload.x := 16#FF#; V.z := 16#FF#;
      P_TW.Row ("tw", V, 0, (16#FF#, 16#00#, 16#03#, 16#FF#, 16#00#, 16#FF#, 16#FF#), 56);
      P_TW.Row ("tw", V, 3, (16#1F#, 16#E0#, 16#00#, 16#7F#, 16#E0#, 16#1F#, 16#FF#, 16#E0#), 59);
      P_TW.Row ("tw", V, 5, (16#07#, 16#F8#, 16#00#, 16#1F#, 16#F8#, 16#07#, 16#FF#, 16#F8#), 61);
      P_TW.Row ("tw", V, 11, (16#00#, 16#1F#, 16#E0#, 16#00#, 16#7F#, 16#E0#, 16#1F#, 16#FF#, 16#E0#), 67);
      P_TW.Row ("tw", V, 13, (16#00#, 16#07#, 16#F8#, 16#00#, 16#1F#, 16#F8#, 16#07#, 16#FF#, 16#F8#), 69);
      P_TW.Row ("tw", V, 19, (16#00#, 16#00#, 16#1F#, 16#E0#, 16#00#, 16#7F#, 16#E0#, 16#1F#, 16#FF#, 16#E0#), 75);
      P_TW.Row ("tw", V, 29, (16#00#, 16#00#, 16#00#, 16#07#, 16#F8#, 16#00#, 16#1F#, 16#F8#, 16#07#, 16#FF#, 16#F8#), 85);
   end Check_tw;

   procedure Check_td is
      V : TD := TD_Init;
   begin
      V.b := 12345678; V.payload.c := 5; V.payload.x := 6; V.z := 1;
      P_TD.Row ("td", V, 0, (16#05#, 16#E3#, 16#0A#, 16#70#, 16#2D#, 16#00#, 16#00#, 16#00#, 16#06#, 16#02#), 79);
      P_TD.Row ("td", V, 3, (16#00#, 16#BC#, 16#61#, 16#4E#, 16#05#, 16#A0#, 16#00#, 16#00#, 16#00#, 16#C0#, 16#40#), 82);
      P_TD.Row ("td", V, 5, (16#00#, 16#2F#, 16#18#, 16#53#, 16#81#, 16#68#, 16#00#, 16#00#, 16#00#, 16#30#, 16#10#), 84);
      P_TD.Row ("td", V, 11, (16#00#, 16#00#, 16#BC#, 16#61#, 16#4E#, 16#05#, 16#A0#, 16#00#, 16#00#, 16#00#, 16#C0#, 16#40#), 90);
      P_TD.Row ("td", V, 13, (16#00#, 16#00#, 16#2F#, 16#18#, 16#53#, 16#81#, 16#68#, 16#00#, 16#00#, 16#00#, 16#30#, 16#10#), 92);
      P_TD.Row ("td", V, 19, (16#00#, 16#00#, 16#00#, 16#BC#, 16#61#, 16#4E#, 16#05#, 16#A0#, 16#00#, 16#00#, 16#00#, 16#C0#, 16#40#), 98);
      P_TD.Row ("td", V, 29, (16#00#, 16#00#, 16#00#, 16#00#, 16#2F#, 16#18#, 16#53#, 16#81#, 16#68#, 16#00#, 16#00#, 16#00#, 16#30#, 16#10#), 108);
   end Check_td;

   procedure Check_tbe is
      V : TBE := TBE_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_TBE.Row ("tbe", V, 0, (16#BA#, 16#C0#, 16#01#, 16#A0#), 28);
      P_TBE.Row ("tbe", V, 3, (16#17#, 16#58#, 16#00#, 16#34#), 31);
      P_TBE.Row ("tbe", V, 5, (16#05#, 16#D6#, 16#00#, 16#0D#, 16#00#), 33);
      P_TBE.Row ("tbe", V, 11, (16#00#, 16#17#, 16#58#, 16#00#, 16#34#), 39);
      P_TBE.Row ("tbe", V, 13, (16#00#, 16#05#, 16#D6#, 16#00#, 16#0D#, 16#00#), 41);
      P_TBE.Row ("tbe", V, 19, (16#00#, 16#00#, 16#17#, 16#58#, 16#00#, 16#34#), 47);
      P_TBE.Row ("tbe", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#D6#, 16#00#, 16#0D#, 16#00#), 57);
   end Check_tbe;

   procedure Check_tbx is
      V : TBX := TBX_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_TBX.Row ("tbx", V, 0, (16#A2#, 16#6C#, 16#00#, 16#1A#), 32);
      P_TBX.Row ("tbx", V, 3, (16#14#, 16#4D#, 16#80#, 16#03#, 16#40#), 35);
      P_TBX.Row ("tbx", V, 5, (16#05#, 16#13#, 16#60#, 16#00#, 16#D0#), 37);
      P_TBX.Row ("tbx", V, 11, (16#00#, 16#14#, 16#4D#, 16#80#, 16#03#, 16#40#), 43);
      P_TBX.Row ("tbx", V, 13, (16#00#, 16#05#, 16#13#, 16#60#, 16#00#, 16#D0#), 45);
      P_TBX.Row ("tbx", V, 19, (16#00#, 16#00#, 16#14#, 16#4D#, 16#80#, 16#03#, 16#40#), 51);
      P_TBX.Row ("tbx", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#13#, 16#60#, 16#00#, 16#D0#), 61);
   end Check_tbx;

   procedure Check_tn is
      V : TN := TN_Init;
   begin
      V.b := 5; V.payload.d := 6; V.payload.inner.c := 3; V.payload.inner.x := 5; V.payload.e := 1; V.z := 2;
      P_TN.Row ("tn", V, 0, (16#BE#, 16#B0#, 16#50#, 16#00#, 16#04#, 16#04#), 47);
      P_TN.Row ("tn", V, 3, (16#17#, 16#D6#, 16#0A#, 16#00#, 16#00#, 16#80#, 16#80#), 50);
      P_TN.Row ("tn", V, 5, (16#05#, 16#F5#, 16#82#, 16#80#, 16#00#, 16#20#, 16#20#), 52);
      P_TN.Row ("tn", V, 11, (16#00#, 16#17#, 16#D6#, 16#0A#, 16#00#, 16#00#, 16#80#, 16#80#), 58);
      P_TN.Row ("tn", V, 13, (16#00#, 16#05#, 16#F5#, 16#82#, 16#80#, 16#00#, 16#20#, 16#20#), 60);
      P_TN.Row ("tn", V, 19, (16#00#, 16#00#, 16#17#, 16#D6#, 16#0A#, 16#00#, 16#00#, 16#80#, 16#80#), 66);
      P_TN.Row ("tn", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#F5#, 16#82#, 16#80#, 16#00#, 16#20#, 16#20#), 76);
   end Check_tn;

   procedure Check_tz is
      V : TZ := TZ_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_TZ.Row ("tz", V, 0, (16#B6#, 16#0C#, 16#00#, 16#80#), 26);
      P_TZ.Row ("tz", V, 3, (16#16#, 16#C1#, 16#80#, 16#80#), 26);
      P_TZ.Row ("tz", V, 5, (16#05#, 16#B0#, 16#60#, 16#00#, 16#80#), 34);
      P_TZ.Row ("tz", V, 11, (16#00#, 16#16#, 16#C1#, 16#80#, 16#80#), 34);
      P_TZ.Row ("tz", V, 13, (16#00#, 16#05#, 16#B0#, 16#60#, 16#00#, 16#80#), 42);
      P_TZ.Row ("tz", V, 19, (16#00#, 16#00#, 16#16#, 16#C1#, 16#80#, 16#80#), 42);
      P_TZ.Row ("tz", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#, 16#60#, 16#00#, 16#80#), 58);
   end Check_tz;

   procedure Check_da is
      V : DA := DA_Init;
   begin
      V.b := 5; V.payload.c := 6; V.payload.w.l.Length := 3; V.payload.w.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_DA.Row ("da", V, 0, (16#B6#, 16#03#, 16#3D#, 16#04#), 31);
      P_DA.Row ("da", V, 3, (16#16#, 16#C0#, 16#67#, 16#A0#, 16#80#), 34);
      P_DA.Row ("da", V, 5, (16#05#, 16#B0#, 16#19#, 16#E8#, 16#20#), 36);
      P_DA.Row ("da", V, 11, (16#00#, 16#16#, 16#C0#, 16#67#, 16#A0#, 16#80#), 42);
      P_DA.Row ("da", V, 13, (16#00#, 16#05#, 16#B0#, 16#19#, 16#E8#, 16#20#), 44);
      P_DA.Row ("da", V, 19, (16#00#, 16#00#, 16#16#, 16#C0#, 16#67#, 16#A0#, 16#80#), 50);
      P_DA.Row ("da", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#, 16#19#, 16#E8#, 16#20#), 60);
   end Check_da;

   procedure Check_da2 is
      V : DA2 := DA2_Init;
   begin
      V.b := 5; V.payload.c := 6; V.payload.w.l.Length := 3; V.payload.w.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_DA2.Row ("da2", V, 0, (16#A0#, 16#78#, 16#0C#, 16#F4#, 16#10#), 37);
      P_DA2.Row ("da2", V, 3, (16#14#, 16#0F#, 16#01#, 16#9E#, 16#82#), 40);
      P_DA2.Row ("da2", V, 5, (16#05#, 16#03#, 16#C0#, 16#67#, 16#A0#, 16#80#), 42);
      P_DA2.Row ("da2", V, 11, (16#00#, 16#14#, 16#0F#, 16#01#, 16#9E#, 16#82#), 48);
      P_DA2.Row ("da2", V, 13, (16#00#, 16#05#, 16#03#, 16#C0#, 16#67#, 16#A0#, 16#80#), 50);
      P_DA2.Row ("da2", V, 19, (16#00#, 16#00#, 16#14#, 16#0F#, 16#01#, 16#9E#, 16#82#), 56);
      P_DA2.Row ("da2", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#03#, 16#C0#, 16#67#, 16#A0#, 16#80#), 66);
   end Check_da2;

   procedure Check_tf is
      V : TF := TF_Init;
   begin
      V.b := 5; V.payload.c := True; V.z := 2;
      P_TF.Row ("tf", V, 0, (16#B0#, 16#10#), 13);
      P_TF.Row ("tf", V, 3, (16#16#, 16#02#), 16);
      P_TF.Row ("tf", V, 5, (16#05#, 16#80#, 16#80#), 18);
      P_TF.Row ("tf", V, 11, (16#00#, 16#16#, 16#02#), 24);
      P_TF.Row ("tf", V, 13, (16#00#, 16#05#, 16#80#, 16#80#), 26);
      P_TF.Row ("tf", V, 19, (16#00#, 16#00#, 16#16#, 16#02#), 32);
      P_TF.Row ("tf", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#80#, 16#80#), 42);
   end Check_tf;

   procedure Check_t0 is
      V : T0 := T0_Init;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      P_T0.Row ("t0", V, 0, (16#AF#, 16#10#), 13);
      P_T0.Row ("t0", V, 3, (16#15#, 16#E2#), 16);
      P_T0.Row ("t0", V, 5, (16#05#, 16#78#, 16#80#), 18);
      P_T0.Row ("t0", V, 11, (16#00#, 16#15#, 16#E2#), 24);
      P_T0.Row ("t0", V, 13, (16#00#, 16#05#, 16#78#, 16#80#), 26);
      P_T0.Row ("t0", V, 19, (16#00#, 16#00#, 16#15#, 16#E2#), 32);
      P_T0.Row ("t0", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#78#, 16#80#), 42);
   end Check_t0;

   procedure Check_ts is
      V : TS := TS_Init;
   begin
      V.b := 5; V.items.Length := 2; V.items.Data (1).c := 3; V.items.Data (1).x := 6; V.items.Data (2).c := 1; V.items.Data (2).x := 2; V.z := 2;
      P_TS.Row ("ts", V, 0, (16#AC#, 16#60#, 16#00#, 16#00#, 16#00#, 16#C0#, 16#84#, 16#00#, 16#00#, 16#00#, 16#08#, 16#10#), 93);
      P_TS.Row ("ts", V, 3, (16#15#, 16#8C#, 16#00#, 16#00#, 16#00#, 16#18#, 16#10#, 16#80#, 16#00#, 16#00#, 16#01#, 16#02#), 96);
      P_TS.Row ("ts", V, 5, (16#05#, 16#63#, 16#00#, 16#00#, 16#00#, 16#06#, 16#04#, 16#20#, 16#00#, 16#00#, 16#00#, 16#40#, 16#80#), 98);
      P_TS.Row ("ts", V, 11, (16#00#, 16#15#, 16#8C#, 16#00#, 16#00#, 16#00#, 16#18#, 16#10#, 16#80#, 16#00#, 16#00#, 16#01#, 16#02#), 104);
      P_TS.Row ("ts", V, 13, (16#00#, 16#05#, 16#63#, 16#00#, 16#00#, 16#00#, 16#06#, 16#04#, 16#20#, 16#00#, 16#00#, 16#00#, 16#40#, 16#80#), 106);
      P_TS.Row ("ts", V, 19, (16#00#, 16#00#, 16#15#, 16#8C#, 16#00#, 16#00#, 16#00#, 16#18#, 16#10#, 16#80#, 16#00#, 16#00#, 16#01#, 16#02#), 112);
      P_TS.Row ("ts", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#63#, 16#00#, 16#00#, 16#00#, 16#06#, 16#04#, 16#20#, 16#00#, 16#00#, 16#00#, 16#40#, 16#80#), 122);
   end Check_ts;
   --  A region whose length says one octet less than its contents take (the 1-bit embedded length of TA 2 -> 1 octet):
   --  its view ends with the padding before x, which is aligned to the next byte from the start of the contents; the
   --  decoder must fail, from every start bit
   procedure Check_Short_Region is
      V : TA := TA_Init;
      D : TA := TA_Init;
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (8);
      R : ASN1_RESULT;
      Idx : Positive;
   begin
      V.b := 5; V.payload.c := 3; V.payload.x := 6; V.z := 2;
      for Off in 0 .. 7 loop
         S := adaasn1rtl.encoding.BitStream_init (8);
         S.Current_Bit_Pos := Off;
         TA_ACN_Encode_aux (V, S, R);
         Idx := 1 + (Off + 3) / 8;
         if not R.Success or else (S.Buffer (Idx) and 2 ** (7 - (Off + 3) mod 8)) = 0 then
            Fail ("short region from bit" & Natural'Image (Off) & ": encode");
         end if;
         S.Buffer (Idx) := S.Buffer (Idx) and not (2 ** (7 - (Off + 3) mod 8));
         S.Current_Bit_Pos := Off;
         TA_ACN_Decode_aux (D, S, R);
         if R.Success or else R.ErrorCode = 0 or else S.Align_Origin /= 0 then
            Fail ("short region from bit" & Natural'Image (Off) & ": decode accepted it");
         end if;
      end loop;
   end Check_Short_Region;

begin
   Check_ta;
   Check_ta2;
   Check_tw;
   Check_td;
   Check_tbe;
   Check_tbx;
   Check_tn;
   Check_tz;
   Check_da;
   Check_da2;
   Check_tf;
   Check_t0;
   Check_ts;
   Check_Short_Region;
end Wire_Test;

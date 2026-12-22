--  Checks of 029.asn1 / 029.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 310): the full rows of 029_wire_test.c. An ACN inserted field of an ENUMERATED / IA5String / INTEGER
--  type assignment with align-to-next, written with an empty property list, takes the type assignment's alignment.
--  Each value is encoded with the _aux encoder from bits 0, 3, 5, 11, 13, 19 and 29 into a stream of exactly
--  (start + REQUIRED_BITS + 7) / 8 octets: success, end bit position and bytes pinned (master's bytes for the
--  explicit grammar 029_explicit.acn; nothing written after the end), then decoded from the same stream holding only
--  the written octets (Equal, end position). No short buffers: a stream shorter than REQUIRED_BITS violates the
--  encoder precondition.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_inherited_align; use acn_wire_inherited_align;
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

   procedure Dec_TE (V : in out TE; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TE_ACN_Decode_aux (V, S, R);
   end Dec_TE;
   package P_TE is new Rows (TE, TE_REQUIRED_BITS_FOR_ACN_ENCODING, TE_ACN_Encode_aux, Dec_TE, TE_Equal, TE_Init);

   procedure Dec_TEown (V : in out TEown; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TEown_ACN_Decode_aux (V, S, R);
   end Dec_TEown;
   package P_TEown is new Rows (TEown, TEown_REQUIRED_BITS_FOR_ACN_ENCODING, TEown_ACN_Encode_aux, Dec_TEown, TEown_Equal, TEown_Init);

   procedure Dec_TEalias (V : in out TEalias; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TEalias_ACN_Decode_aux (V, S, R);
   end Dec_TEalias;
   package P_TEalias is new Rows (TEalias, TEalias_REQUIRED_BITS_FOR_ACN_ENCODING, TEalias_ACN_Encode_aux, Dec_TEalias, TEalias_Equal, TEalias_Init);

   procedure Dec_TI (V : in out TI; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TI_ACN_Decode_aux (V, S, R);
   end Dec_TI;
   package P_TI is new Rows (TI, TI_REQUIRED_BITS_FOR_ACN_ENCODING, TI_ACN_Encode_aux, Dec_TI, TI_Equal, TI_Init);

   procedure Dec_TIown (V : in out TIown; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TIown_ACN_Decode_aux (V, S, R);
   end Dec_TIown;
   package P_TIown is new Rows (TIown, TIown_REQUIRED_BITS_FOR_ACN_ENCODING, TIown_ACN_Encode_aux, Dec_TIown, TIown_Equal, TIown_Init);

   procedure Dec_TS (V : in out TS; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TS_ACN_Decode_aux (V, S, R);
   end Dec_TS;
   package P_TS is new Rows (TS, TS_REQUIRED_BITS_FOR_ACN_ENCODING, TS_ACN_Encode_aux, Dec_TS, TS_Equal, TS_Init);

   procedure Dec_TB (V : in out TB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TB_ACN_Decode_aux (V, S, R);
   end Dec_TB;
   package P_TB is new Rows (TB, TB_REQUIRED_BITS_FOR_ACN_ENCODING, TB_ACN_Encode_aux, Dec_TB, TB_Equal, TB_Init);

   procedure Dec_TN (V : in out TN; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TN_ACN_Decode_aux (V, S, R);
   end Dec_TN;
   package P_TN is new Rows (TN, TN_REQUIRED_BITS_FOR_ACN_ENCODING, TN_ACN_Encode_aux, Dec_TN, TN_Equal, TN_Init);

   procedure Dec_TD (V : in out TD; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TD_ACN_Decode_aux (V, S, R);
   end Dec_TD;
   package P_TD is new Rows (TD, TD_REQUIRED_BITS_FOR_ACN_ENCODING, TD_ACN_Encode_aux, Dec_TD, TD_Equal, TD_Init);

   procedure Dec_TZ (V : in out TZ; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TZ_ACN_Decode_aux (V, S, R);
   end Dec_TZ;
   package P_TZ is new Rows (TZ, TZ_REQUIRED_BITS_FOR_ACN_ENCODING, TZ_ACN_Encode_aux, Dec_TZ, TZ_Equal, TZ_Init);

   procedure Dec_TZD (V : in out TZD; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TZD_ACN_Decode_aux (V, S, R);
   end Dec_TZD;
   package P_TZD is new Rows (TZD, TZD_REQUIRED_BITS_FOR_ACN_ENCODING, TZD_ACN_Encode_aux, Dec_TZD, TZD_Equal, TZD_Init);

   procedure Dec_TC (V : in out TC; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TC_ACN_Decode_aux (V, S, R);
   end Dec_TC;
   package P_TC is new Rows (TC, TC_REQUIRED_BITS_FOR_ACN_ENCODING, TC_ACN_Encode_aux, Dec_TC, TC_Equal, TC_Init);

   procedure Check_te is
      V : TE := TE_Init;
   begin
      V.b := 5; V.ch := (kind => b_PRESENT, b => 3); V.z := 2;
      P_TE.Row ("te", V, 0, (16#A0#, 16#00#, 16#F0#), 21);
      P_TE.Row ("te", V, 3, (16#14#, 16#00#, 16#F0#), 21);
      P_TE.Row ("te", V, 5, (16#05#, 16#00#, 16#F0#), 21);
      P_TE.Row ("te", V, 11, (16#00#, 16#14#, 16#F0#), 21);
      P_TE.Row ("te", V, 13, (16#00#, 16#05#, 16#F0#), 21);
      P_TE.Row ("te", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#F0#), 37);
      P_TE.Row ("te", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#F0#), 37);
   end Check_te;

   procedure Check_tea is
      V : TE := TE_Init;
   begin
      V.b := 1; V.ch := (kind => a_PRESENT, a => 0); V.z := 3;
      P_TE.Row ("tea", V, 0, (16#20#, 16#00#, 16#60#), 19);
      P_TE.Row ("tea", V, 3, (16#04#, 16#00#, 16#60#), 19);
      P_TE.Row ("tea", V, 5, (16#01#, 16#00#, 16#60#), 19);
      P_TE.Row ("tea", V, 11, (16#00#, 16#04#, 16#60#), 19);
      P_TE.Row ("tea", V, 13, (16#00#, 16#01#, 16#60#), 19);
      P_TE.Row ("tea", V, 19, (16#00#, 16#00#, 16#04#, 16#00#, 16#60#), 35);
      P_TE.Row ("tea", V, 29, (16#00#, 16#00#, 16#00#, 16#01#, 16#60#), 35);
   end Check_tea;

   procedure Check_teown is
      V : TEown := TEown_Init;
   begin
      V.b := 5; V.ch := (kind => b_PRESENT, b => 3); V.z := 2;
      P_TEown.Row ("teown", V, 0, (16#A0#, 16#00#, 16#01#, 16#E0#), 28);
      P_TEown.Row ("teown", V, 3, (16#14#, 16#00#, 16#01#, 16#E0#), 28);
      P_TEown.Row ("teown", V, 5, (16#05#, 16#00#, 16#01#, 16#E0#), 28);
      P_TEown.Row ("teown", V, 11, (16#00#, 16#14#, 16#01#, 16#E0#), 28);
      P_TEown.Row ("teown", V, 13, (16#00#, 16#05#, 16#01#, 16#E0#), 28);
      P_TEown.Row ("teown", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#01#, 16#E0#), 44);
      P_TEown.Row ("teown", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#01#, 16#E0#), 44);
   end Check_teown;

   procedure Check_tealias is
      V : TEalias := TEalias_Init;
   begin
      V.b := 6; V.ch := (kind => b_PRESENT, b => 2); V.z := 1;
      P_TEalias.Row ("tealias", V, 0, (16#C0#, 16#00#, 16#C8#), 21);
      P_TEalias.Row ("tealias", V, 3, (16#18#, 16#00#, 16#C8#), 21);
      P_TEalias.Row ("tealias", V, 5, (16#06#, 16#00#, 16#C8#), 21);
      P_TEalias.Row ("tealias", V, 11, (16#00#, 16#18#, 16#C8#), 21);
      P_TEalias.Row ("tealias", V, 13, (16#00#, 16#06#, 16#C8#), 21);
      P_TEalias.Row ("tealias", V, 19, (16#00#, 16#00#, 16#18#, 16#00#, 16#C8#), 37);
      P_TEalias.Row ("tealias", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#C8#), 37);
   end Check_tealias;

   procedure Check_ti is
      V : TI := TI_Init;
   begin
      V.b := 5; V.ch := (kind => b_PRESENT, b => 3); V.z := 2;
      P_TI.Row ("ti", V, 0, (16#A0#, 16#00#, 16#1E#), 24);
      P_TI.Row ("ti", V, 3, (16#14#, 16#00#, 16#1E#), 24);
      P_TI.Row ("ti", V, 5, (16#05#, 16#00#, 16#1E#), 24);
      P_TI.Row ("ti", V, 11, (16#00#, 16#14#, 16#1E#), 24);
      P_TI.Row ("ti", V, 13, (16#00#, 16#05#, 16#1E#), 24);
      P_TI.Row ("ti", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#1E#), 40);
      P_TI.Row ("ti", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#1E#), 40);
   end Check_ti;

   procedure Check_tia is
      V : TI := TI_Init;
   begin
      V.b := 2; V.ch := (kind => a_PRESENT, a => 0); V.z := 0;
      P_TI.Row ("tia", V, 0, (16#40#, 16#00#, 16#00#), 22);
      P_TI.Row ("tia", V, 3, (16#08#, 16#00#, 16#00#), 22);
      P_TI.Row ("tia", V, 5, (16#02#, 16#00#, 16#00#), 22);
      P_TI.Row ("tia", V, 11, (16#00#, 16#08#, 16#00#), 22);
      P_TI.Row ("tia", V, 13, (16#00#, 16#02#, 16#00#), 22);
      P_TI.Row ("tia", V, 19, (16#00#, 16#00#, 16#08#, 16#00#, 16#00#), 38);
      P_TI.Row ("tia", V, 29, (16#00#, 16#00#, 16#00#, 16#02#, 16#00#), 38);
   end Check_tia;

   procedure Check_tiown is
      V : TIown := TIown_Init;
   begin
      V.b := 5; V.ch := (kind => b_PRESENT, b => 3); V.z := 2;
      P_TIown.Row ("tiown", V, 0, (16#A0#, 16#00#, 16#1E#), 24);
      P_TIown.Row ("tiown", V, 3, (16#14#, 16#00#, 16#1E#), 24);
      P_TIown.Row ("tiown", V, 5, (16#05#, 16#00#, 16#1E#), 24);
      P_TIown.Row ("tiown", V, 11, (16#00#, 16#14#, 16#1E#), 24);
      P_TIown.Row ("tiown", V, 13, (16#00#, 16#05#, 16#1E#), 24);
      P_TIown.Row ("tiown", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#1E#), 40);
      P_TIown.Row ("tiown", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#1E#), 40);
   end Check_tiown;

   procedure Check_ts is
      V : TS := TS_Init;
   begin
      V.b := 5; V.cs := (kind => s2_PRESENT, s2 => 3); V.z := 2;
      P_TS.Row ("ts", V, 0, (16#A0#, 16#00#, 16#C7#, 16#93#, 16#80#), 34);
      P_TS.Row ("ts", V, 3, (16#14#, 16#00#, 16#C7#, 16#93#, 16#80#), 34);
      P_TS.Row ("ts", V, 5, (16#05#, 16#00#, 16#C7#, 16#93#, 16#80#), 34);
      P_TS.Row ("ts", V, 11, (16#00#, 16#14#, 16#C7#, 16#93#, 16#80#), 34);
      P_TS.Row ("ts", V, 13, (16#00#, 16#05#, 16#C7#, 16#93#, 16#80#), 34);
      P_TS.Row ("ts", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#C7#, 16#93#, 16#80#), 50);
      P_TS.Row ("ts", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#C7#, 16#93#, 16#80#), 50);
   end Check_ts;

   procedure Check_tb is
      V : TB := TB_Init;
   begin
      V.b := 5; V.Exist.o := 1; V.o := 3; V.z := 2;
      P_TB.Row ("tb", V, 0, (16#A0#, 16#F0#), 13);
      P_TB.Row ("tb", V, 3, (16#14#, 16#F0#), 13);
      P_TB.Row ("tb", V, 5, (16#05#, 16#F0#), 13);
      P_TB.Row ("tb", V, 11, (16#00#, 16#14#, 16#F0#), 21);
      P_TB.Row ("tb", V, 13, (16#00#, 16#05#, 16#F0#), 21);
      P_TB.Row ("tb", V, 19, (16#00#, 16#00#, 16#14#, 16#F0#), 29);
      P_TB.Row ("tb", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#F0#), 37);
   end Check_tb;

   procedure Check_tbabs is
      V : TB := TB_Init;
   begin
      V.b := 6; V.Exist.o := 0; V.z := 1;
      P_TB.Row ("tbabs", V, 0, (16#C0#, 16#20#), 11);
      P_TB.Row ("tbabs", V, 3, (16#18#, 16#20#), 11);
      P_TB.Row ("tbabs", V, 5, (16#06#, 16#20#), 11);
      P_TB.Row ("tbabs", V, 11, (16#00#, 16#18#, 16#20#), 19);
      P_TB.Row ("tbabs", V, 13, (16#00#, 16#06#, 16#20#), 19);
      P_TB.Row ("tbabs", V, 19, (16#00#, 16#00#, 16#18#, 16#20#), 27);
      P_TB.Row ("tbabs", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#20#), 35);
   end Check_tbabs;

   procedure Check_tn is
      V : TN := TN_Init;
   begin
      V.b := 5; V.z := 2;
      P_TN.Row ("tn", V, 0, (16#A0#, 16#B0#), 13);
      P_TN.Row ("tn", V, 3, (16#14#, 16#B0#), 13);
      P_TN.Row ("tn", V, 5, (16#05#, 16#B0#), 13);
      P_TN.Row ("tn", V, 11, (16#00#, 16#14#, 16#B0#), 21);
      P_TN.Row ("tn", V, 13, (16#00#, 16#05#, 16#B0#), 21);
      P_TN.Row ("tn", V, 19, (16#00#, 16#00#, 16#14#, 16#B0#), 29);
      P_TN.Row ("tn", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#), 37);
   end Check_tn;

   procedure Check_td is
      V : TD := TD_Init;
   begin
      V.b := 5; V.h.ch := (kind => b_PRESENT, b => 1); V.z := 3;
      P_TD.Row ("td", V, 0, (16#A0#, 16#00#, 16#B8#), 21);
      P_TD.Row ("td", V, 3, (16#14#, 16#00#, 16#B8#), 21);
      P_TD.Row ("td", V, 5, (16#05#, 16#00#, 16#B8#), 21);
      P_TD.Row ("td", V, 11, (16#00#, 16#14#, 16#B8#), 21);
      P_TD.Row ("td", V, 13, (16#00#, 16#05#, 16#B8#), 21);
      P_TD.Row ("td", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#B8#), 37);
      P_TD.Row ("td", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B8#), 37);
   end Check_td;

   procedure Check_tz is
      V : TZ := TZ_Init;
   begin
      V.b := 5; V.o.Length := 2; V.o.Data (1 .. 2) := (16#AB#, 16#CD#); V.z := 2;
      P_TZ.Row ("tz", V, 0, (16#A0#, 16#00#, 16#2A#, 16#BC#, 16#D8#), 38);
      P_TZ.Row ("tz", V, 3, (16#14#, 16#00#, 16#2A#, 16#BC#, 16#D8#), 38);
      P_TZ.Row ("tz", V, 5, (16#05#, 16#00#, 16#2A#, 16#BC#, 16#D8#), 38);
      P_TZ.Row ("tz", V, 11, (16#00#, 16#14#, 16#2A#, 16#BC#, 16#D8#), 38);
      P_TZ.Row ("tz", V, 13, (16#00#, 16#05#, 16#2A#, 16#BC#, 16#D8#), 38);
      P_TZ.Row ("tz", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#2A#, 16#BC#, 16#D8#), 54);
      P_TZ.Row ("tz", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#2A#, 16#BC#, 16#D8#), 54);
   end Check_tz;

   procedure Check_tzd is
      V : TZD := TZD_Init;
   begin
      V.b := 5; V.w.o.Length := 3; V.w.o.Data (1 .. 3) := (1, 2, 3); V.z := 1;
      P_TZD.Row ("tzd", V, 0, (16#A0#, 16#00#, 16#30#, 16#10#, 16#20#, 16#34#), 46);
      P_TZD.Row ("tzd", V, 3, (16#14#, 16#00#, 16#30#, 16#10#, 16#20#, 16#34#), 46);
      P_TZD.Row ("tzd", V, 5, (16#05#, 16#00#, 16#30#, 16#10#, 16#20#, 16#34#), 46);
      P_TZD.Row ("tzd", V, 11, (16#00#, 16#14#, 16#30#, 16#10#, 16#20#, 16#34#), 46);
      P_TZD.Row ("tzd", V, 13, (16#00#, 16#05#, 16#30#, 16#10#, 16#20#, 16#34#), 46);
      P_TZD.Row ("tzd", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#30#, 16#10#, 16#20#, 16#34#), 62);
      P_TZD.Row ("tzd", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#30#, 16#10#, 16#20#, 16#34#), 62);
   end Check_tzd;

   procedure Check_tc is
      V : TC := TC_Init;
   begin
      V.b := 5; V.payload.c := 6; V.payload.ch := (kind => b_PRESENT, b => 2); V.z := 2;
      P_TC.Row ("tc", V, 0, (16#B6#, 16#00#, 16#00#, 16#C4#), 31);
      P_TC.Row ("tc", V, 3, (16#16#, 16#C0#, 16#00#, 16#18#, 16#80#), 34);
      P_TC.Row ("tc", V, 5, (16#05#, 16#B0#, 16#00#, 16#06#, 16#20#), 36);
      P_TC.Row ("tc", V, 11, (16#00#, 16#16#, 16#C0#, 16#00#, 16#18#, 16#80#), 42);
      P_TC.Row ("tc", V, 13, (16#00#, 16#05#, 16#B0#, 16#00#, 16#06#, 16#20#), 44);
      P_TC.Row ("tc", V, 19, (16#00#, 16#00#, 16#16#, 16#C0#, 16#00#, 16#18#, 16#80#), 50);
      P_TC.Row ("tc", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#B0#, 16#00#, 16#06#, 16#20#), 60);
   end Check_tc;
begin
   Check_te;
   Check_tea;
   Check_teown;
   Check_tealias;
   Check_ti;
   Check_tia;
   Check_tiown;
   Check_ts;
   Check_tb;
   Check_tbabs;
   Check_tn;
   Check_td;
   Check_tz;
   Check_tzd;
   Check_tc;
end Wire_Test;

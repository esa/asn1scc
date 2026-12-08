--  Checks of 032.asn1 / 032.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2; coverage cycle 15s): an
--  Ada align-to-next whose residue (position - origin) mod 8 the earlier siblings of its SEQUENCE prove drops its test
--  and pads by a computed amount, (N - (position - origin) mod N) mod N. Round trips cannot see a wrong amount (encoder
--  and decoder share the template: a modulus 8 for a word / dword alignment, or N bits at residue 0, still decode), so
--  the bytes are pinned: BPad (byte alignment, residue always 5: always pads), BNever (residue always 0: never pads),
--  WPad (word alignment, residue 3), DPad (dword alignment, residue 1); controls whose alignment keeps its test (an
--  OCTET / BIT STRING CONTAINING of a type aligned in its own ACN, directly and through an alias, is not an anchor: the
--  contents' alignment runs inside the region): NOct, NBit, NAlias. COuter / COuterW: BPad / WPad as OCTET STRING CONTAINING
--  contents after a 3- / 2-bit field and the length, so the contents start off an octet boundary: --acn-v2 aligns them
--  from the contents' origin (legacy: a stream of their own, same bytes), which a decided amount without the origin
--  gets wrong. SExt: a string sized by an ACN field between two aligned fields: the encoder's residue is proved (7 per
--  character), the decoder's is not (it accepts every length 0 .. 3, the SIZE minimum is checked by the validator):
--  only the encoder drops its test. The expected bytes are those of the C code (C
--  aligns through the RTL, unchanged; legacy == --acn-v2). Each value is encoded from start bits 0, 3, 5, 11, 13, 19
--  and 29 (residues mod 16 / 32 differ) into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: success, end
--  bit position and bytes pinned, nothing written after the end; then decoded from the written octets only (Equal,
--  end position). runWireTests.sh also counts the decided alignments per Ada subprogram.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_align_residue; use acn_wire_align_residue;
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

   procedure Dec_BPad (V : in out BPad; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      BPad_ACN_Decode_aux (V, S, R);
   end Dec_BPad;
   package P_BPad is new Rows (BPad, BPad_REQUIRED_BITS_FOR_ACN_ENCODING, BPad_ACN_Encode_aux, Dec_BPad, BPad_Equal, BPad_Init);

   procedure Dec_BNever (V : in out BNever; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      BNever_ACN_Decode_aux (V, S, R);
   end Dec_BNever;
   package P_BNever is new Rows (BNever, BNever_REQUIRED_BITS_FOR_ACN_ENCODING, BNever_ACN_Encode_aux, Dec_BNever, BNever_Equal, BNever_Init);

   procedure Dec_WPad (V : in out WPad; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      WPad_ACN_Decode_aux (V, S, R);
   end Dec_WPad;
   package P_WPad is new Rows (WPad, WPad_REQUIRED_BITS_FOR_ACN_ENCODING, WPad_ACN_Encode_aux, Dec_WPad, WPad_Equal, WPad_Init);

   procedure Dec_DPad (V : in out DPad; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      DPad_ACN_Decode_aux (V, S, R);
   end Dec_DPad;
   package P_DPad is new Rows (DPad, DPad_REQUIRED_BITS_FOR_ACN_ENCODING, DPad_ACN_Encode_aux, Dec_DPad, DPad_Equal, DPad_Init);

   procedure Dec_NOct (V : in out NOct; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      NOct_ACN_Decode_aux (V, S, R);
   end Dec_NOct;
   package P_NOct is new Rows (NOct, NOct_REQUIRED_BITS_FOR_ACN_ENCODING, NOct_ACN_Encode_aux, Dec_NOct, NOct_Equal, NOct_Init);

   procedure Dec_NBit (V : in out NBit; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      NBit_ACN_Decode_aux (V, S, R);
   end Dec_NBit;
   package P_NBit is new Rows (NBit, NBit_REQUIRED_BITS_FOR_ACN_ENCODING, NBit_ACN_Encode_aux, Dec_NBit, NBit_Equal, NBit_Init);

   procedure Dec_NAlias (V : in out NAlias; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      NAlias_ACN_Decode_aux (V, S, R);
   end Dec_NAlias;
   package P_NAlias is new Rows (NAlias, NAlias_REQUIRED_BITS_FOR_ACN_ENCODING, NAlias_ACN_Encode_aux, Dec_NAlias, NAlias_Equal, NAlias_Init);

   procedure Dec_COuter (V : in out COuter; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      COuter_ACN_Decode_aux (V, S, R);
   end Dec_COuter;
   package P_COuter is new Rows (COuter, COuter_REQUIRED_BITS_FOR_ACN_ENCODING, COuter_ACN_Encode_aux, Dec_COuter, COuter_Equal, COuter_Init);

   procedure Dec_SExt (V : in out SExt; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      SExt_ACN_Decode_aux (V, S, R);
   end Dec_SExt;
   package P_SExt is new Rows (SExt, SExt_REQUIRED_BITS_FOR_ACN_ENCODING, SExt_ACN_Encode_aux, Dec_SExt, SExt_Equal, SExt_Init);

   procedure Dec_COuterW (V : in out COuterW; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      COuterW_ACN_Decode_aux (V, S, R);
   end Dec_COuterW;
   package P_COuterW is new Rows (COuterW, COuterW_REQUIRED_BITS_FOR_ACN_ENCODING, COuterW_ACN_Encode_aux, Dec_COuterW, COuterW_Equal, COuterW_Init);

   procedure Check_BPad is
      V : BPad := BPad_Init;
   begin
      V.x := 5; V.a := 165; V.f := 19; V.b := 60;
      P_BPad.Row ("BPad", V, 0, (16#A0#, 16#A5#, 16#98#, 16#3C#), 32);
      P_BPad.Row ("BPad", V, 3, (16#14#, 16#A5#, 16#98#, 16#3C#), 32);
      P_BPad.Row ("BPad", V, 5, (16#05#, 16#A5#, 16#98#, 16#3C#), 32);
      P_BPad.Row ("BPad", V, 11, (16#00#, 16#14#, 16#A5#, 16#98#, 16#3C#), 40);
      P_BPad.Row ("BPad", V, 13, (16#00#, 16#05#, 16#A5#, 16#98#, 16#3C#), 40);
      P_BPad.Row ("BPad", V, 19, (16#00#, 16#00#, 16#14#, 16#A5#, 16#98#, 16#3C#), 48);
      P_BPad.Row ("BPad", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#A5#, 16#98#, 16#3C#), 56);
   end Check_BPad;

   procedure Check_BNever is
      V : BNever := BNever_Init;
   begin
      V.x := 6; V.a := 129; V.y := 126; V.b := 195;
      P_BNever.Row ("BNever", V, 0, (16#C0#, 16#81#, 16#7E#, 16#C3#), 32);
      P_BNever.Row ("BNever", V, 3, (16#18#, 16#81#, 16#7E#, 16#C3#), 32);
      P_BNever.Row ("BNever", V, 5, (16#06#, 16#81#, 16#7E#, 16#C3#), 32);
      P_BNever.Row ("BNever", V, 11, (16#00#, 16#18#, 16#81#, 16#7E#, 16#C3#), 40);
      P_BNever.Row ("BNever", V, 13, (16#00#, 16#06#, 16#81#, 16#7E#, 16#C3#), 40);
      P_BNever.Row ("BNever", V, 19, (16#00#, 16#00#, 16#18#, 16#81#, 16#7E#, 16#C3#), 48);
      P_BNever.Row ("BNever", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#81#, 16#7E#, 16#C3#), 56);
   end Check_BNever;

   procedure Check_WPad is
      V : WPad := WPad_Init;
   begin
      V.x := 3; V.a := 90; V.f := 6; V.w := 153;
      P_WPad.Row ("WPad", V, 0, (16#60#, 16#5A#, 16#C0#, 16#00#, 16#99#), 40);
      P_WPad.Row ("WPad", V, 3, (16#0C#, 16#5A#, 16#C0#, 16#00#, 16#99#), 40);
      P_WPad.Row ("WPad", V, 5, (16#03#, 16#5A#, 16#C0#, 16#00#, 16#99#), 40);
      P_WPad.Row ("WPad", V, 11, (16#00#, 16#0C#, 16#5A#, 16#C0#, 16#99#), 40);
      P_WPad.Row ("WPad", V, 13, (16#00#, 16#03#, 16#5A#, 16#C0#, 16#99#), 40);
      P_WPad.Row ("WPad", V, 19, (16#00#, 16#00#, 16#0C#, 16#5A#, 16#C0#, 16#00#, 16#99#), 56);
      P_WPad.Row ("WPad", V, 29, (16#00#, 16#00#, 16#00#, 16#03#, 16#5A#, 16#C0#, 16#99#), 56);
   end Check_WPad;

   procedure Check_DPad is
      V : DPad := DPad_Init;
   begin
      V.x := 7; V.a := 15; V.f := 1; V.d := 240;
      P_DPad.Row ("DPad", V, 0, (16#E0#, 16#0F#, 16#80#, 16#00#, 16#F0#), 40);
      P_DPad.Row ("DPad", V, 3, (16#1C#, 16#0F#, 16#80#, 16#00#, 16#F0#), 40);
      P_DPad.Row ("DPad", V, 5, (16#07#, 16#0F#, 16#80#, 16#00#, 16#F0#), 40);
      P_DPad.Row ("DPad", V, 11, (16#00#, 16#1C#, 16#0F#, 16#80#, 16#F0#), 40);
      P_DPad.Row ("DPad", V, 13, (16#00#, 16#07#, 16#0F#, 16#80#, 16#F0#), 40);
      P_DPad.Row ("DPad", V, 19, (16#00#, 16#00#, 16#1C#, 16#0F#, 16#80#, 16#00#, 16#00#, 16#00#, 16#F0#), 72);
      P_DPad.Row ("DPad", V, 29, (16#00#, 16#00#, 16#00#, 16#07#, 16#0F#, 16#80#, 16#00#, 16#00#, 16#F0#), 72);
   end Check_DPad;

   procedure Check_NOct is
      V : NOct := NOct_Init;
   begin
      V.x := 5; V.c.v := 171; V.b := 119;
      P_NOct.Row ("NOct", V, 0, (16#AA#, 16#B0#, 16#77#), 24);
      P_NOct.Row ("NOct", V, 3, (16#15#, 16#56#, 16#77#), 24);
      P_NOct.Row ("NOct", V, 5, (16#05#, 16#55#, 16#80#, 16#77#), 32);
      P_NOct.Row ("NOct", V, 11, (16#00#, 16#15#, 16#56#, 16#77#), 32);
      P_NOct.Row ("NOct", V, 13, (16#00#, 16#05#, 16#55#, 16#80#, 16#77#), 40);
      P_NOct.Row ("NOct", V, 19, (16#00#, 16#00#, 16#15#, 16#56#, 16#77#), 40);
      P_NOct.Row ("NOct", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#55#, 16#80#, 16#77#), 56);
   end Check_NOct;

   procedure Check_NBit is
      V : NBit := NBit_Init;
   begin
      V.x := 2; V.c.v := 85; V.b := 238;
      P_NBit.Row ("NBit", V, 0, (16#41#, 16#54#, 16#EE#), 24);
      P_NBit.Row ("NBit", V, 3, (16#08#, 16#2A#, 16#80#, 16#EE#), 32);
      P_NBit.Row ("NBit", V, 5, (16#02#, 16#0A#, 16#A0#, 16#EE#), 32);
      P_NBit.Row ("NBit", V, 11, (16#00#, 16#08#, 16#2A#, 16#80#, 16#EE#), 40);
      P_NBit.Row ("NBit", V, 13, (16#00#, 16#02#, 16#0A#, 16#A0#, 16#EE#), 40);
      P_NBit.Row ("NBit", V, 19, (16#00#, 16#00#, 16#08#, 16#2A#, 16#80#, 16#EE#), 48);
      P_NBit.Row ("NBit", V, 29, (16#00#, 16#00#, 16#00#, 16#02#, 16#0A#, 16#A0#, 16#EE#), 56);
   end Check_NBit;

   procedure Check_NAlias is
      V : NAlias := NAlias_Init;
   begin
      V.x := 4; V.c.v := 18; V.b := 52;
      P_NAlias.Row ("NAlias", V, 0, (16#81#, 16#20#, 16#34#), 24);
      P_NAlias.Row ("NAlias", V, 3, (16#10#, 16#24#, 16#34#), 24);
      P_NAlias.Row ("NAlias", V, 5, (16#04#, 16#09#, 16#00#, 16#34#), 32);
      P_NAlias.Row ("NAlias", V, 11, (16#00#, 16#10#, 16#24#, 16#34#), 32);
      P_NAlias.Row ("NAlias", V, 13, (16#00#, 16#04#, 16#09#, 16#00#, 16#34#), 40);
      P_NAlias.Row ("NAlias", V, 19, (16#00#, 16#00#, 16#10#, 16#24#, 16#34#), 40);
      P_NAlias.Row ("NAlias", V, 29, (16#00#, 16#00#, 16#00#, 16#04#, 16#09#, 16#00#, 16#34#), 56);
   end Check_NAlias;

   procedure Check_COuter is
      V : COuter := COuter_Init;
   begin
      V.x := 6; V.c.x := 5; V.c.a := 165; V.c.f := 19; V.c.b := 60;
      P_COuter.Row ("COuter", V, 0, (16#CD#, 16#05#, 16#2C#, 16#C1#, 16#E0#), 37);
      P_COuter.Row ("COuter", V, 3, (16#19#, 16#A0#, 16#A5#, 16#98#, 16#3C#), 40);
      P_COuter.Row ("COuter", V, 5, (16#06#, 16#68#, 16#29#, 16#66#, 16#0F#, 16#00#), 42);
      P_COuter.Row ("COuter", V, 11, (16#00#, 16#19#, 16#A0#, 16#A5#, 16#98#, 16#3C#), 48);
      P_COuter.Row ("COuter", V, 13, (16#00#, 16#06#, 16#68#, 16#29#, 16#66#, 16#0F#, 16#00#), 50);
      P_COuter.Row ("COuter", V, 19, (16#00#, 16#00#, 16#19#, 16#A0#, 16#A5#, 16#98#, 16#3C#), 56);
      P_COuter.Row ("COuter", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#68#, 16#29#, 16#66#, 16#0F#, 16#00#), 66);
   end Check_COuter;

   procedure Check_SExt is
      V : SExt := SExt_Init;
   begin
      V.a := 129; V.b := "AB" & Character'Val (0) & Character'Val (0); V.d := 126;
      P_SExt.Row ("SExt", V, 0, (16#40#, 16#81#, 16#83#, 16#08#, 16#7E#), 40);
      P_SExt.Row ("SExt", V, 3, (16#08#, 16#81#, 16#83#, 16#08#, 16#7E#), 40);
      P_SExt.Row ("SExt", V, 5, (16#02#, 16#81#, 16#83#, 16#08#, 16#7E#), 40);
      P_SExt.Row ("SExt", V, 11, (16#00#, 16#08#, 16#81#, 16#83#, 16#08#, 16#7E#), 48);
      P_SExt.Row ("SExt", V, 13, (16#00#, 16#02#, 16#81#, 16#83#, 16#08#, 16#7E#), 48);
      P_SExt.Row ("SExt", V, 19, (16#00#, 16#00#, 16#08#, 16#81#, 16#83#, 16#08#, 16#7E#), 56);
      P_SExt.Row ("SExt", V, 29, (16#00#, 16#00#, 16#00#, 16#02#, 16#81#, 16#83#, 16#08#, 16#7E#), 64);
   end Check_SExt;

   procedure Check_COuterW is
      V : COuterW := COuterW_Init;
   begin
      V.x := 2; V.c.x := 3; V.c.a := 90; V.c.f := 6; V.c.w := 153;
      P_COuterW.Row ("COuterW", V, 0, (16#A6#, 16#05#, 16#AC#, 16#00#, 16#09#, 16#90#), 44);
      P_COuterW.Row ("COuterW", V, 3, (16#14#, 16#C0#, 16#B5#, 16#80#, 16#01#, 16#32#), 47);
      P_COuterW.Row ("COuterW", V, 5, (16#05#, 16#30#, 16#2D#, 16#60#, 16#00#, 16#4C#, 16#80#), 49);
      P_COuterW.Row ("COuterW", V, 11, (16#00#, 16#14#, 16#C0#, 16#B5#, 16#80#, 16#01#, 16#32#), 55);
      P_COuterW.Row ("COuterW", V, 13, (16#00#, 16#05#, 16#30#, 16#2D#, 16#60#, 16#00#, 16#4C#, 16#80#), 57);
      P_COuterW.Row ("COuterW", V, 19, (16#00#, 16#00#, 16#14#, 16#C0#, 16#B5#, 16#80#, 16#01#, 16#32#), 63);
      P_COuterW.Row ("COuterW", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#30#, 16#2D#, 16#60#, 16#00#, 16#4C#, 16#80#), 73);
   end Check_COuterW;

begin
   Check_BPad;
   Check_BNever;
   Check_WPad;
   Check_DPad;
   Check_NOct;
   Check_NBit;
   Check_NAlias;
   Check_COuter;
   Check_SExt;
   Check_COuterW;
end Wire_Test;

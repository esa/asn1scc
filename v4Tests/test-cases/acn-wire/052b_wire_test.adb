--  Checks of 052b.asn1 / 052b.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; q/issues.md Issue 471, cycle ch1): the rows of 052b_wire_test.c. An ACN-inserted field with properties of its
--  own takes the others from its type, as a component of the type does: the field k and the component c have the same type
--  and the same properties at their site, and give the same bits.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_own_props; use acn_wire_own_props;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the bits of Str ("0101 1...", blanks ignored) from bit Off of a buffer of Size octets
   function Bits (Str : String; Off : Natural; Size : Positive) return OctetBuffer is
      R : OctetBuffer (1 .. Size) := (others => 0);
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch = '1' then
            R (1 + (Off + N) / 8) := R (1 + (Off + N) / 8) or Interfaces.Shift_Right (16#80#, (Off + N) mod 8);
         end if;
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return R;
   end Bits;

   function Count (Str : String) return Natural is
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Count;

   type Natural_Array is array (Positive range <>) of Natural;

   generic
      type TT is private;
      Req_Bits : Natural;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Eq (A, B : TT) return Boolean;
   package Rows is
      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural);
   end Rows;

   package body Rows is

      function Size_For (Off : Natural) return Positive is ((Off + Req_Bits + 7) / 8);

      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural) is
      begin
         for Off of Natural_Array'(0, Off2) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               Expected : constant OctetBuffer := Bits (Exp, Off, Size);
               N_Bits : constant Natural := Count (Exp);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Current_Bit_Pos := Off;
               Enc (V, S, R);
               if not R.Success then
                  Fail (Ctx & ": encode, code" & Integer'Image (R.ErrorCode));
               elsif S.Current_Bit_Pos /= Off + N_Bits or else S.Buffer (1 .. Size) /= Expected then
                  Fail (Ctx & ": encoded bits, end" & Natural'Image (S.Current_Bit_Pos));
               else
                  S.Buffer := (others => 0);
                  S.Buffer (1 .. Size) := Expected;
                  S.Current_Bit_Pos := Off;
                  Dec (D, S, R);
                  if not R.Success or else not Eq (D, V) or else S.Current_Bit_Pos /= Off + N_Bits then
                     Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
                  end if;
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Row;

   end Rows;

   package R_O1 is new Rows (O1, O1_REQUIRED_BITS_FOR_ACN_ENCODING, O1_Init, O1_ACN_Encode_aux, O1_ACN_Decode_aux, O1_Equal);
   package R_O2 is new Rows (O2, O2_REQUIRED_BITS_FOR_ACN_ENCODING, O2_Init, O2_ACN_Encode_aux, O2_ACN_Decode_aux, O2_Equal);
   package R_O3 is new Rows (O3, O3_REQUIRED_BITS_FOR_ACN_ENCODING, O3_Init, O3_ACN_Encode_aux, O3_ACN_Decode_aux, O3_Equal);
   package R_O4 is new Rows (O4, O4_REQUIRED_BITS_FOR_ACN_ENCODING, O4_Init, O4_ACN_Encode_aux, O4_ACN_Decode_aux, O4_Equal);
   package R_O5 is new Rows (O5, O5_REQUIRED_BITS_FOR_ACN_ENCODING, O5_Init, O5_ACN_Encode_aux, O5_ACN_Decode_aux, O5_Equal);
   package R_O6 is new Rows (O6, O6_REQUIRED_BITS_FOR_ACN_ENCODING, O6_Init, O6_ACN_Encode_aux, O6_ACN_Decode_aux, O6_Equal);
   package R_O7 is new Rows (O7, O7_REQUIRED_BITS_FOR_ACN_ENCODING, O7_Init, O7_ACN_Encode_aux, O7_ACN_Decode_aux, O7_Equal);
   package R_O8 is new Rows (O8, O8_REQUIRED_BITS_FOR_ACN_ENCODING, O8_Init, O8_ACN_Encode_aux, O8_ACN_Decode_aux, O8_Equal);
   package R_O9 is new Rows (O9, O9_REQUIRED_BITS_FOR_ACN_ENCODING, O9_Init, O9_ACN_Encode_aux, O9_ACN_Decode_aux, O9_Equal);
   package R_O10 is new Rows (O10, O10_REQUIRED_BITS_FOR_ACN_ENCODING, O10_Init, O10_ACN_Encode_aux, O10_ACN_Decode_aux, O10_Equal);
   package R_O11 is new Rows (O11, O11_REQUIRED_BITS_FOR_ACN_ENCODING, O11_Init, O11_ACN_Encode_aux, O11_ACN_Decode_aux, O11_Equal);
   package R_O12 is new Rows (O12, O12_REQUIRED_BITS_FOR_ACN_ENCODING, O12_Init, O12_ACN_Encode_aux, O12_ACN_Decode_aux, O12_Equal);
   package R_O13 is new Rows (O13, O13_REQUIRED_BITS_FOR_ACN_ENCODING, O13_Init, O13_ACN_Encode_aux, O13_ACN_Decode_aux, O13_Equal);
   package R_O14 is new Rows (O14, O14_REQUIRED_BITS_FOR_ACN_ENCODING, O14_Init, O14_ACN_Encode_aux, O14_ACN_Decode_aux, O14_Equal);
   package R_O15 is new Rows (O15, O15_REQUIRED_BITS_FOR_ACN_ENCODING, O15_Init, O15_ACN_Encode_aux, O15_ACN_Decode_aux, O15_Equal);
   package R_O16 is new Rows (O16, O16_REQUIRED_BITS_FOR_ACN_ENCODING, O16_Init, O16_ACN_Encode_aux, O16_ACN_Decode_aux, O16_Equal);
   package R_O17 is new Rows (O17, O17_REQUIRED_BITS_FOR_ACN_ENCODING, O17_Init, O17_ACN_Encode_aux, O17_ACN_Decode_aux, O17_Equal);
   package R_O18 is new Rows (O18, O18_REQUIRED_BITS_FOR_ACN_ENCODING, O18_Init, O18_ACN_Encode_aux, O18_ACN_Decode_aux, O18_Equal);
   package R_O19 is new Rows (O19, O19_REQUIRED_BITS_FOR_ACN_ENCODING, O19_Init, O19_ACN_Encode_aux, O19_ACN_Decode_aux, O19_Equal);
   package R_O20 is new Rows (O20, O20_REQUIRED_BITS_FOR_ACN_ENCODING, O20_Init, O20_ACN_Encode_aux, O20_ACN_Decode_aux, O20_Equal);
   package R_O21 is new Rows (O21, O21_REQUIRED_BITS_FOR_ACN_ENCODING, O21_Init, O21_ACN_Encode_aux, O21_ACN_Decode_aux, O21_Equal);
   package R_O22 is new Rows (O22, O22_REQUIRED_BITS_FOR_ACN_ENCODING, O22_Init, O22_ACN_Encode_aux, O22_ACN_Decode_aux, O22_Equal);
   package R_O23 is new Rows (O23, O23_REQUIRED_BITS_FOR_ACN_ENCODING, O23_Init, O23_ACN_Encode_aux, O23_ACN_Decode_aux, O23_Equal);
   package R_O24 is new Rows (O24, O24_REQUIRED_BITS_FOR_ACN_ENCODING, O24_Init, O24_ACN_Encode_aux, O24_ACN_Decode_aux, O24_Equal);

   --  one octet AA
   Oct8 : constant String := "10101010 ";

begin
   declare
      V : O1 := O1_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O1.Row ("O1", V, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O2 := O2_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O2.Row ("O2", V, "1 0000000 00000000 00000010 00000000 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O3 := O3_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_O3.Row ("O3", V, "1 00000000 00000001 00000000 00000001" & Oct8, 3);
   end;
   declare
      V : O8 := O8_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_O8.Row ("O8", V, "1 00000001 00000000 00000001 00000000" & Oct8, 3);
   end;
   declare
      V : O12 := O12_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_O12.Row ("O12", V, "1 00000000 00000001 00000000 00000001" & Oct8, 3);
   end;
   declare
      V : O18 := O18_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_O18.Row ("O18", V, "1 00000000 00000001 00000000 00000001" & Oct8, 3);
   end;
   declare
      V : O14 := O14_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O14.Row ("O14", V, "1 0000000 00000100 00000100" & Oct8 & Oct8, 8);
   end;
   declare
      V : O20 := O20_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O20.Row ("O20", V, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O21 := O21_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O21.Row ("O21", V, "1 0000000 00000000 00000010 00000000 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O22 := O22_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O22.Row ("O22", V, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O23 := O23_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O23.Row ("O23", V, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O24 := O24_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O24.Row ("O24", V, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O19 := O19_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O19.Row ("O19", V, "1 00000100 00000100" & Oct8 & Oct8, 3);
   end;
   declare
      V : O15 := O15_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_O15.Row ("O15", V, "1 0000000 00000000 00000010 00000000 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      V : O17 := O17_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.p.data.Length := 2;
      V.p.data.Data := (others => 16#AA#);
      R_O17.Row ("O17", V, "1 0000000 00000010 00000000 00000010 00000000" & Oct8 & Oct8, 8);
   end;
   declare
      V : O6 := O6_Init;
   begin
      V.pre := True;
      V.c := e2;
      V.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_O6.Row ("O6 e2", V, "1 00000111 00000111" & Oct8, 3);
   end;
   declare
      V : O6 := O6_Init;
   begin
      V.pre := True;
      V.c := e1;
      V.alt := (kind => e1_PRESENT, e1 => 16#AA#);
      R_O6.Row ("O6 e1", V, "1 00000101 00000101" & Oct8, 3);
   end;
   declare
      V : O7 := O7_Init;
   begin
      V.pre := True;
      V.c := e2;
      V.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_O7.Row ("O7 e2", V, "1 0000000 00000111 00000111" & Oct8, 8);
   end;
   declare
      V : O9 := O9_Init;
   begin
      V.pre := True;
      V.c := (others => ASCII.NUL);
      V.c (1 .. 2) := "bb";
      V.alt := (kind => cb_PRESENT, cb => 16#AA#);
      R_O9.Row ("O9 cb", V, "1 0000000 01100010 01100010 01100010 01100010" & Oct8, 8);
   end;
   declare
      V : O11 := O11_Init;
   begin
      V.pre := True;
      V.c := e2;
      V.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_O11.Row ("O11 e2", V, "1 00000111 00000111" & Oct8, 3);
   end;
   declare
      V : O13 := O13_Init;
   begin
      V.pre := True;
      V.c := (others => ASCII.NUL);
      V.c (1 .. 2) := "bb";
      V.alt := (kind => cb_PRESENT, cb => 16#AA#);
      R_O13.Row ("O13 cb", V, "1 0000000 01100010 01100010 00000000 01100010 01100010 00000000" & Oct8, 8);
   end;
   declare
      V : O16 := O16_Init;
   begin
      V.pre := True;
      V.c := e2;
      V.p.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_O16.Row ("O16 e2", V, "1 0000000 00000111 00000111" & Oct8, 8);
   end;
   declare
      V : O4 := O4_Init;
   begin
      V.pre := True;
      V.c := True;
      V.o := 16#AA#;
      V.Exist := (o => 1);
      R_O4.Row ("O4", V, "1 0000000 11 000000 11" & Oct8, 8);
   end;
   declare
      V : O5 := O5_Init;
   begin
      V.pre := True;
      V.c := True;
      V.o := 16#AA#;
      V.Exist := (o => 1);
      R_O5.Row ("O5", V, "1 0000000 11 000000 11" & Oct8, 8);
   end;
   declare
      V : O10 := O10_Init;
   begin
      V.pre := True;
      V.x := 16#AA#;
      R_O10.Row ("O10", V, "1 0000000 1010 0000 1010" & Oct8, 8);
   end;

   if not Failed then
      Ada.Text_IO.Put_Line ("052b wire rows (Ada) OK");
   end if;
end Wire_Test;

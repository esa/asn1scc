--  Checks of 047.asn1 / 047.acn and 047b.asn1 / 047b.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and
--  --acn-v2, with and without -gnata; q/issues.md Issue 457, cycle if1): the rows of 047_wire_test.c. An ACN-inserted
--  field without properties of its own is encoded as a component of its type (the properties of the whole reference
--  chain): the field k and the component c of the same chain type give the same bits. Every row is encoded from bit 0
--  and from a second start bit (8, 16 for a word alignment) into a stream of exactly (Off + REQUIRED_BITS + 7) / 8
--  octets: success, end bit and the hand-written bits pinned; decoded from those octets (Equal, end bit).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_chain_field; use acn_wire_chain_field;
with acn_wire_chain_field_size; use acn_wire_chain_field_size;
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

   package RTI is new Rows (TI, TI_REQUIRED_BITS_FOR_ACN_ENCODING, TI_Init, TI_ACN_Encode_aux, TI_ACN_Decode_aux, TI_Equal);
   package RTJ is new Rows (TJ, TJ_REQUIRED_BITS_FOR_ACN_ENCODING, TJ_Init, TJ_ACN_Encode_aux, TJ_ACN_Decode_aux, TJ_Equal);
   package RTK is new Rows (TK, TK_REQUIRED_BITS_FOR_ACN_ENCODING, TK_Init, TK_ACN_Encode_aux, TK_ACN_Decode_aux, TK_Equal);
   package RTD is new Rows (TD, TD_REQUIRED_BITS_FOR_ACN_ENCODING, TD_Init, TD_ACN_Encode_aux, TD_ACN_Decode_aux, TD_Equal);
   package RTS is new Rows (TS, TS_REQUIRED_BITS_FOR_ACN_ENCODING, TS_Init, TS_ACN_Encode_aux, TS_ACN_Decode_aux, TS_Equal);
   package RTN is new Rows (TN, TN_REQUIRED_BITS_FOR_ACN_ENCODING, TN_Init, TN_ACN_Encode_aux, TN_ACN_Decode_aux, TN_Equal);
   package RTO is new Rows (TO, TO_REQUIRED_BITS_FOR_ACN_ENCODING, TO_Init, TO_ACN_Encode_aux, TO_ACN_Decode_aux, TO_Equal);
   package RTB is new Rows (TB, TB_REQUIRED_BITS_FOR_ACN_ENCODING, TB_Init, TB_ACN_Encode_aux, TB_ACN_Decode_aux, TB_Equal);
   package RTZ is new Rows (TZ, TZ_REQUIRED_BITS_FOR_ACN_ENCODING, TZ_Init, TZ_ACN_Encode_aux, TZ_ACN_Decode_aux, TZ_Equal);
   package RTL is new Rows (TL, TL_REQUIRED_BITS_FOR_ACN_ENCODING, TL_Init, TL_ACN_Encode_aux, TL_ACN_Decode_aux, TL_Equal);

begin
   --  TI: IB [align-to-next byte] over I [encoding pos-int, size 8]: k = c = aligned pos-int 8
   declare
      V : TI := TI_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.data.Length := 2;
      V.data.Data (1 .. 2) := (16#AA#, 16#BB#);
      RTI.Row ("TI 2", V, "1 0000000 00000010 00000010 10101010 10111011", 8);
      V.pre := False;
      V.c := 15;
      V.data.Length := 0;
      RTI.Row ("TI 0", V, "0 0000000 00000000 00001111", 8);
   end;
   --  TJ: J3 [align-to-next byte] / JB [] / J [encoding pos-int, size 8]
   declare
      V : TJ := TJ_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data (1) := 16#5A#;
      RTJ.Row ("TJ 1", V, "1 0000000 00000001 00000001 01011010", 8);
   end;
   --  TK: K3 [align-to-next byte] / KB [encoding pos-int, size 8] / K []
   declare
      V : TK := TK_Init;
   begin
      V.pre := True;
      V.c := 3;
      V.data.Length := 3;
      V.data.Data (1 .. 3) := (1, 2, 3);
      RTK.Row ("TK 3", V, "1 0000000 00000011 00000011 00000001 00000010 00000011", 8);
   end;
   --  TD: k IB [] passed to PD <IB:n>
   declare
      V : TD := TD_Init;
   begin
      V.pre := True;
      V.c := 2;
      V.dd.data.Length := 2;
      V.dd.data.Data (1 .. 2) := (16#11#, 16#22#);
      RTD.Row ("TD 2", V, "1 0000000 00000010 00000010 00010001 00100010", 8);
   end;
   --  TS: SB [align-to-next byte] over S [encoding ASCII]
   RTS.Row ("TS aa", TS'(pre => True, c => "aa" & ASCII.NUL, ch => (kind => ca_PRESENT, ca => 7)),
            "1 0000000 01100001 01100001 01100001 01100001 00000111", 8);
   RTS.Row ("TS bb", TS'(pre => False, c => "xy" & ASCII.NUL, ch => (kind => cb_PRESENT, cb => 9)),
            "0 0000000 01100010 01100010 01111000 01111001 00001001", 8);
   --  TN: N3 [align-to-next word] / NB [] / N [encoding ASCII]
   RTN.Row ("TN 456", TN'(pre => True, c => "456" & ASCII.NUL, ch => (kind => cb_PRESENT, cb => 9)),
            "1 000000000000000 00110100 00110101 00110110 00000000 00110100 00110101 00110110 00001001", 16);
   RTN.Row ("TN 123", TN'(pre => True, c => "789" & ASCII.NUL, ch => (kind => ca_PRESENT, ca => 1)),
            "1 000000000000000 00110001 00110010 00110011 00000000 00110111 00111000 00111001 00000001", 16);
   --  TO: k IB [encoding pos-int, size 16]: its own properties win, IB's alignment is appended (Issue 471)
   declare
      V : TO := TO_Init;
   begin
      V.pre := True;
      V.c := 3;
      V.data.Length := 3;
      V.data.Data (1 .. 3) := (1, 2, 3);
      RTO.Row ("TO 3", V, "1 0000000 00000000 00000011 00000011 00000001 00000010 00000011", 8);
   end;
   --  TB: B3 [align-to-next byte] / BB [] / B [true-value '11'B, false-value '00'B]
   RTB.Row ("TB true", TB'(pre => True, c => True, o => 5, Exist => (o => 1)), "1 0000000 11 000000 11 00000101", 8);
   RTB.Row ("TB false", TB'(pre => True, c => False, o => 0, Exist => (o => 0)), "1 0000000 00 000000 00", 8);
   --  TZ: Z3 [align-to-next byte] / ZB [] / Z [pattern '1010'B]
   declare
      V : TZ := TZ_Init;
   begin
      V.pre := True;
      V.x := 7;
      RTZ.Row ("TZ", V, "1 0000000 1010 0000 1010 00000111", 8);
   end;
   --  047b TL: LB [size 16] over L [encoding pos-int, size 8]: k = c = pos-int big-endian 16
   declare
      V : TL := TL_Init;
   begin
      V.pre := True;
      V.c := 1;
      V.data.Length := 1;
      V.data.Data (1) := 16#AB#;
      RTL.Row ("TL 1", V, "1 00000000 00000001 00000000 00000001 10101011", 3);
   end;
   if not Failed then
      Ada.Text_IO.Put_Line ("047 wire rows OK");
   end if;
end Wire_Test;

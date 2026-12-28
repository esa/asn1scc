--  Checks of 052.asn1 / 052.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, plain and -slim, with
--  and without -gnata; q/issues.md Issues 190 / 356, cycle ch1): the rows of 052_wire_test.c. An ACN-inserted field is
--  encoded with the constraints of its whole reference chain, as a component of its type: a row whose c holds the value of
--  k shows the same bits for both. Every row is encoded from bit 0 and from bit 3 into a stream of exactly
--  (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and the hand-written bits pinned; decoded from those octets
--  (Equal, end bit).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_chain_cons; use acn_wire_chain_cons;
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
      procedure Row (Name : String; V : TT; Exp : String);
      --  the received message In_Bits is rejected with Code at bit Pos (Code < 0: any code)
      procedure Reject (Name : String; In_Bits : String; Code : Integer; Pos : Natural);
   end Rows;

   package body Rows is

      function Size_For (Off : Natural) return Positive is ((Off + Req_Bits + 7) / 8);

      procedure Row (Name : String; V : TT; Exp : String) is
      begin
         for Off of Natural_Array'(0, 3) loop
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

      procedure Reject (Name : String; In_Bits : String; Code : Integer; Pos : Natural) is
         Size : constant Positive := (Count (In_Bits) + 7) / 8;
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Integer'Max (Size, Size_For (0)));
         D : TT := Init;
         R : ASN1_RESULT;
      begin
         S.Buffer (1 .. Size) := Bits (In_Bits, 0, Size);
         Dec (D, S, R);
         if R.Success or else (Code >= 0 and then R.ErrorCode /= Code) or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": " & Boolean'Image (R.Success) & " code" & Integer'Image (R.ErrorCode) & " at bit" &
                  Natural'Image (S.Current_Bit_Pos) & ", expected code" & Integer'Image (Code) & " at bit" & Natural'Image (Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Reject;

   end Rows;

   package R_A1 is new Rows (A1, A1_REQUIRED_BITS_FOR_ACN_ENCODING, A1_Init, A1_ACN_Encode_aux, A1_ACN_Decode_aux, A1_Equal);
   package R_A2 is new Rows (A2, A2_REQUIRED_BITS_FOR_ACN_ENCODING, A2_Init, A2_ACN_Encode_aux, A2_ACN_Decode_aux, A2_Equal);
   package R_A3 is new Rows (A3, A3_REQUIRED_BITS_FOR_ACN_ENCODING, A3_Init, A3_ACN_Encode_aux, A3_ACN_Decode_aux, A3_Equal);
   package R_A4 is new Rows (A4, A4_REQUIRED_BITS_FOR_ACN_ENCODING, A4_Init, A4_ACN_Encode_aux, A4_ACN_Decode_aux, A4_Equal);
   package R_A5 is new Rows (A5, A5_REQUIRED_BITS_FOR_ACN_ENCODING, A5_Init, A5_ACN_Encode_aux, A5_ACN_Decode_aux, A5_Equal);
   package R_A6 is new Rows (A6, A6_REQUIRED_BITS_FOR_ACN_ENCODING, A6_Init, A6_ACN_Encode_aux, A6_ACN_Decode_aux, A6_Equal);
   package R_A7 is new Rows (A7, A7_REQUIRED_BITS_FOR_ACN_ENCODING, A7_Init, A7_ACN_Encode_aux, A7_ACN_Decode_aux, A7_Equal);
   package R_A8 is new Rows (A8, A8_REQUIRED_BITS_FOR_ACN_ENCODING, A8_Init, A8_ACN_Encode_aux, A8_ACN_Decode_aux, A8_Equal);
   package R_AX is new Rows (AX, AX_REQUIRED_BITS_FOR_ACN_ENCODING, AX_Init, AX_ACN_Encode_aux, AX_ACN_Decode_aux, AX_Equal);
   package R_A9 is new Rows (A9, A9_REQUIRED_BITS_FOR_ACN_ENCODING, A9_Init, A9_ACN_Encode_aux, A9_ACN_Decode_aux, A9_Equal);
   package R_AA is new Rows (AA, AA_REQUIRED_BITS_FOR_ACN_ENCODING, AA_Init, AA_ACN_Encode_aux, AA_ACN_Decode_aux, AA_Equal);
   package R_AB is new Rows (AB, AB_REQUIRED_BITS_FOR_ACN_ENCODING, AB_Init, AB_ACN_Encode_aux, AB_ACN_Decode_aux, AB_Equal);
   package R_AC is new Rows (AC, AC_REQUIRED_BITS_FOR_ACN_ENCODING, AC_Init, AC_ACN_Encode_aux, AC_ACN_Decode_aux, AC_Equal);
   package R_AG is new Rows (AG, AG_REQUIRED_BITS_FOR_ACN_ENCODING, AG_Init, AG_ACN_Encode_aux, AG_ACN_Decode_aux, AG_Equal);
   package R_AH is new Rows (AH, AH_REQUIRED_BITS_FOR_ACN_ENCODING, AH_Init, AH_ACN_Encode_aux, AH_ACN_Decode_aux, AH_Equal);
   package R_AI is new Rows (AI, AI_REQUIRED_BITS_FOR_ACN_ENCODING, AI_Init, AI_ACN_Encode_aux, AI_ACN_Decode_aux, AI_Equal);
   package R_L1 is new Rows (L1, L1_REQUIRED_BITS_FOR_ACN_ENCODING, L1_Init, L1_ACN_Encode_aux, L1_ACN_Decode_aux, L1_Equal);
   package R_L2 is new Rows (L2, L2_REQUIRED_BITS_FOR_ACN_ENCODING, L2_Init, L2_ACN_Encode_aux, L2_ACN_Decode_aux, L2_Equal);
   package R_S1 is new Rows (S1, S1_REQUIRED_BITS_FOR_ACN_ENCODING, S1_Init, S1_ACN_Encode_aux, S1_ACN_Decode_aux, S1_Equal);
   package R_S2 is new Rows (S2, S2_REQUIRED_BITS_FOR_ACN_ENCODING, S2_Init, S2_ACN_Encode_aux, S2_ACN_Decode_aux, S2_Equal);
   package R_S3 is new Rows (S3, S3_REQUIRED_BITS_FOR_ACN_ENCODING, S3_Init, S3_ACN_Encode_aux, S3_ACN_Decode_aux, S3_Equal);
   package R_S4 is new Rows (S4, S4_REQUIRED_BITS_FOR_ACN_ENCODING, S4_Init, S4_ACN_Encode_aux, S4_ACN_Decode_aux, S4_Equal);
   package R_S5 is new Rows (S5, S5_REQUIRED_BITS_FOR_ACN_ENCODING, S5_Init, S5_ACN_Encode_aux, S5_ACN_Decode_aux, S5_Equal);
   package R_S6 is new Rows (S6, S6_REQUIRED_BITS_FOR_ACN_ENCODING, S6_Init, S6_ACN_Encode_aux, S6_ACN_Decode_aux, S6_Equal);
   package R_ES is new Rows (ES, ES_REQUIRED_BITS_FOR_ACN_ENCODING, ES_Init, ES_ACN_Encode_aux, ES_ACN_Decode_aux, ES_Equal);
   package R_BS is new Rows (BS, BS_REQUIRED_BITS_FOR_ACN_ENCODING, BS_Init, BS_ACN_Encode_aux, BS_ACN_Decode_aux, BS_Equal);
   package R_D1 is new Rows (D1, D1_REQUIRED_BITS_FOR_ACN_ENCODING, D1_Init, D1_ACN_Encode_aux, D1_ACN_Decode_aux, D1_Equal);
   package R_D2 is new Rows (D2, D2_REQUIRED_BITS_FOR_ACN_ENCODING, D2_Init, D2_ACN_Encode_aux, D2_ACN_Decode_aux, D2_Equal);
   package R_D3 is new Rows (D3, D3_REQUIRED_BITS_FOR_ACN_ENCODING, D3_Init, D3_ACN_Encode_aux, D3_ACN_Decode_aux, D3_Equal);
   package R_D4 is new Rows (D4, D4_REQUIRED_BITS_FOR_ACN_ENCODING, D4_Init, D4_ACN_Encode_aux, D4_ACN_Decode_aux, D4_Equal);
   package R_D5 is new Rows (D5, D5_REQUIRED_BITS_FOR_ACN_ENCODING, D5_Init, D5_ACN_Encode_aux, D5_ACN_Decode_aux, D5_Equal);
   package R_D6 is new Rows (D6, D6_REQUIRED_BITS_FOR_ACN_ENCODING, D6_Init, D6_ACN_Encode_aux, D6_ACN_Decode_aux, D6_Equal);
   package R_D7 is new Rows (D7, D7_REQUIRED_BITS_FOR_ACN_ENCODING, D7_Init, D7_ACN_Encode_aux, D7_ACN_Decode_aux, D7_Equal);
   package R_SH is new Rows (SH, SH_REQUIRED_BITS_FOR_ACN_ENCODING, SH_Init, SH_ACN_Encode_aux, SH_ACN_Decode_aux, SH_Equal);

   --  n octets AA
   Oct : constant String := "10101010 ";
   Nul : constant Character := ASCII.NUL;

begin
   declare
      V : A1 := A1_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A1.Row ("A1 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : A1 := A1_Init;
   begin
      V.c := 1;
      V.data.Length := 0;
      V.data.Data := (others => 16#AA#);
      R_A1.Row ("A1 0", V, "00 01");
   end;
   declare
      V : A1 := A1_Init;
   begin
      V.c := 0;
      V.data.Length := 3;
      V.data.Data := (others => 16#AA#);
      R_A1.Row ("A1 3", V, "11 00" & Oct & Oct & Oct);
   end;
   declare
      V : A2 := A2_Init;
   begin
      V.c := 2;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_A2.Row ("A2 1", V, "0 1" & Oct);
   end;
   declare
      V : A2 := A2_Init;
   begin
      V.c := 1;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A2.Row ("A2 2", V, "1 0" & Oct & Oct);
   end;
   declare
      V : A3 := A3_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A3.Row ("A3 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : A4 := A4_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A4.Row ("A4 2", V, "00000010 00000011" & Oct & Oct);
   end;
   declare
      V : A5 := A5_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A5.Row ("A5 2", V, "00000010 00000011" & Oct & Oct);
   end;
   declare
      V : A6 := A6_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A6.Row ("A6 2", V, "00000010 00000011" & Oct & Oct);
   end;
   declare
      V : A7 := A7_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A7.Row ("A7 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : A8 := A8_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_A8.Row ("A8 2", V, "0 10 0 11" & Oct & Oct);
   end;
   declare
      V : AX := AX_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_AX.Row ("AX 2", V, "0 10 0 11" & Oct & Oct);
   end;
   declare
      V : AX := AX_Init;
   begin
      V.c := 3;
      V.data.Length := 7;
      V.data.Data := (others => 16#AA#);
      R_AX.Row ("AX 7", V, "1 00000001 00000111 0 11" & Oct & Oct & Oct & Oct & Oct & Oct & Oct);
   end;
   declare
      V : AX := AX_Init;
   begin
      V.c := 7;
      V.data.Length := 10;
      V.data.Data := (others => 16#AA#);
      R_AX.Row ("AX 10", V,
            "1 00000001 00001010 1 00000001 00000111" & Oct & Oct & Oct & Oct & Oct & Oct & Oct & Oct & Oct & Oct);
   end;
   declare
      V : AB := AB_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_AB.Row ("AB 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : AC := AC_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_AC.Row ("AC 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : AG := AG_Init;
   begin
      V.c := 1;
      V.data.Length := 6;
      V.data.Data := (others => 16#AA#);
      R_AG.Row ("AG 6", V, "110 001" & Oct & Oct & Oct & Oct & Oct & Oct);
   end;
   declare
      V : AG := AG_Init;
   begin
      V.c := 6;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_AG.Row ("AG 2", V, "010 110" & Oct & Oct);
   end;
   declare
      V : AH := AH_Init;
   begin
      V.c := 3;
      V.data.Length := 9;
      V.data.Data := (others => 16#AA#);
      R_AH.Row ("AH 9", V, "1001 0011" & Oct & Oct & Oct & Oct & Oct & Oct & Oct & Oct & Oct);
   end;
   declare
      V : AI := AI_Init;
   begin
      V.c := 3;
      V.data.Length := 2;
      V.data.Data := (others => 16#AA#);
      R_AI.Row ("AI 2", V, "0001 0010" & Oct & Oct);
   end;
   declare
      V : L1 := L1_Init;
   begin
      V.c := 2;
      V.data.Length := 3;
      V.data.Data := (others => 16#AA#);
      R_L1.Row ("L1 3", V, "1 0" & Oct & Oct & Oct);
   end;
   declare
      V : L2 := L2_Init;
   begin
      V.c := 0;
      V.data.Length := 1;
      V.data.Data := (others => 16#AA#);
      R_L2.Row ("L2 1", V, "1 0" & Oct);
   end;
   declare
      V : D1 := D1_Init;
   begin
      V.c := 3;
      V.h.data.Length := 2;
      V.h.data.Data := (others => 16#AA#);
      R_D1.Row ("D1 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : D2 := D2_Init;
   begin
      V.c := 3;
      V.h.data.Length := 2;
      V.h.data.Data := (others => 16#AA#);
      R_D2.Row ("D2 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : D3 := D3_Init;
   begin
      V.c := 3;
      V.h.data.Length := 2;
      V.h.data.Data := (others => 16#AA#);
      R_D3.Row ("D3 2", V, "00000010 00000011" & Oct & Oct);
   end;
   declare
      V : D4 := D4_Init;
   begin
      V.c := 3;
      V.h.data.Length := 2;
      V.h.data.Data := (others => 16#AA#);
      R_D4.Row ("D4 2", V, "10 11" & Oct & Oct);
   end;
   declare
      V : D5 := D5_Init;
   begin
      V.c := 5;
      V.h.data.Length := 3;
      V.h.data.Data := (others => 16#AA#);
      R_D5.Row ("D5 3", V, "01 11" & Oct & Oct & Oct);
   end;
   R_S1.Row ("S1 bb", S1'(c => "bb" & (1 .. 9 => Nul), alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "1100010 1100010 1100010 1100010" & Oct);
   R_S1.Row ("S1 aa", S1'(c => "xy" & (1 .. 9 => Nul), alt => (kind => ca_PRESENT, ca => 16#AA#)),
             "1100001 1100001 1111000 1111001" & Oct);
   R_S2.Row ("S2 bb", S2'(c => "bb" & (1 .. 9 => Nul), alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "01100010 01100010 01100010 01100010" & Oct);
   R_S3.Row ("S3 22", S3'(c => "22" & (1 .. 9 => Nul), alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "0011 0011 0011 0011" & Oct);
   R_S3.Row ("S3 11", S3'(c => " 9" & (1 .. 9 => Nul), alt => (kind => ca_PRESENT, ca => 16#AA#)),
             "0010 0010 0000 1010" & Oct);
   R_S4.Row ("S4 bbb", S4'(c => "bbb" & (1 .. 8 => Nul), alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "010 1100010 1100010 1100010 010 1100010 1100010 1100010" & Oct);
   R_S4.Row ("S4 aaa", S4'(c => "z" & (1 .. 10 => Nul), alt => (kind => ca_PRESENT, ca => 16#AA#)),
             "010 1100001 1100001 1100001 000 1111010" & Oct);
   R_S5.Row ("S5 bbb", S5'(c => "z" & (1 .. 10 => Nul), alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "01100010 01100010 01100010 00000000 01111010 00000000" & Oct);
   R_S6.Row ("S6 22", S6'(c => "22" & Nul, alt => (kind => cb_PRESENT, cb => 16#AA#)),
             "0011 0011 0011 0011" & Oct);
   R_D6.Row ("D6 bb", D6'(c => "bb" & (1 .. 9 => Nul), h => (alt => (kind => cb_PRESENT, cb => 16#AA#))),
             "1100010 1100010 1100010 1100010" & Oct);
   R_D7.Row ("D7 22", D7'(c => "22" & (1 .. 9 => Nul), h => (alt => (kind => cb_PRESENT, cb => 16#AA#))),
             "0011 0011 0011 0011" & Oct);
   R_A9.Row ("A9 cb", A9'(c => 3, alt => (kind => cb_PRESENT, cb => 16#AA#)), "10 11" & Oct);
   R_A9.Row ("A9 ca", A9'(c => 0, alt => (kind => ca_PRESENT, ca => 5)), "01 00 00000101");
   --  presence bit of o, k (0 = 2), c; o absent: k takes the value of its range nearest to 0
   declare
      V : AA := AA_Init;
   begin
      V.c := 5;
      V.o.alt := (kind => cb_PRESENT, cb => 16#AA#);
      V.Exist := (o => 1);
      R_AA.Row ("AA cb", V, "1 01 11" & Oct);
      V.c := 3;
      V.Exist := (o => 0);
      R_AA.Row ("AA absent", V, "0 00 01");
   end;
   --  the constraint of EB does not apply to the field (3 = e3)
   R_ES.Row ("ES e3", ES'(c => e2, alt => (kind => e3_PRESENT, e3 => 16#AA#)), "00000010 00000001" & Oct);
   R_BS.Row ("BS true", BS'(c => True, o => 16#AA#, Exist => (o => 1)), "1 1" & Oct);
   R_BS.Row ("BS false", BS'(c => True, o => 0, Exist => (o => 0)), "0 1");
   declare
      V : SH := SH_Init;
   begin
      V.c := 3;
      V.da.Length := 2;
      V.da.Data := (others => 16#AA#);
      V.db.Length := 2;
      V.db.Data := (others => 16#55#);
      R_SH.Row ("SH 2", V, "10 11" & Oct & Oct & "01010101 01010101");
   end;

   --  received messages: k = 5 outside (0..3) in a pos-int field is rejected by the field; k = 3 and k = "33" select no
   --  alternative
   R_A6.Reject ("A6 k 5", "00000101 00000011" & Oct & Oct & Oct & Oct & Oct, ERR_ACN_DECODE_A6_K, 8);
   R_A9.Reject ("A9 k 3", "11 00" & Oct, -1, 4);
   R_S3.Reject ("S3 k 33", "0100 0100 0011 0011" & Oct, -1, 16);

   if not Failed then
      Ada.Text_IO.Put_Line ("052 wire rows (Ada) OK");
   end if;
end Wire_Test;

--  Checks of 046.asn1 / 046.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; q/issues.md Issue 469, cycle if1): the rows of 046_wire_test.c for the items with non-negative numbers (046b,
--  signed ASCII and two's complement little-endian, has a negative item: the Ada --acn-v2 decoders do not compile it,
--  Issue 460). An ENUMERATED determinant field encoded with BCD or ASCII of a fixed size: with --acn-v2 it is patched
--  with the bits of the item's encoding; before, it was never patched (Ada did not compile). Every row is encoded from
--  bit 0 and from bit 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and the
--  hand-written bits pinned; decoded from those octets (Equal, end bit). Rejection rows: failure, the error code and the
--  stream position. Two CHOICEs that disagree on their shared field: the encoder fails (--acn-v2:
--  ERR_ACN_DET_CONSISTENCY_MISMATCH; legacy: its update code, pinned by name in the C twin). With -gnata the contract of
--  the specialised encoder of InnO16 (a one-item field: Value = the bits of "37") is checked.
--  Argument: v2 for --acn-v2.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_det_enc; use acn_wire_det_enc;
procedure Wire_Test is

   Failed : Boolean := False;
   V2 : constant Boolean := Ada.Command_Line.Argument_Count > 0 and then Ada.Command_Line.Argument (1) = "v2";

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
      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural);
      --  the encoding fails: with Err when Err /= 0, else with any code
      procedure Enc_Reject (Name : String; V : TT; Err : Integer);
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

      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural) is
      begin
         for Off of Natural_Array'(0, 3) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Buffer (1 .. Size) := Bits (Inp, Off, Size);
               S.Current_Bit_Pos := Off;
               Dec (D, S, R);
               if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Off + End_Bit then
                  Fail (Ctx & ": rejection, success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode)
                        & ", position" & Natural'Image (S.Current_Bit_Pos));
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Reject;

      procedure Enc_Reject (Name : String; V : TT; Err : Integer) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size_For (0));
         R : ASN1_RESULT;
      begin
         Enc (V, S, R);
         if R.Success or else (Err /= 0 and then R.ErrorCode /= Err) or else R.ErrorCode = 0 then
            Fail (Name & ": encoder rejection, success " & Boolean'Image (R.Success) & ", code"
                  & Integer'Image (R.ErrorCode));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Enc_Reject;

   end Rows;

   package RDB8 is new Rows (DB8, DB8_REQUIRED_BITS_FOR_ACN_ENCODING, DB8_Init, DB8_ACN_Encode_aux, DB8_ACN_Decode_aux,
      DB8_Equal);
   package RPB8 is new Rows (PB8, PB8_REQUIRED_BITS_FOR_ACN_ENCODING, PB8_Init, PB8_ACN_Encode_aux, PB8_ACN_Decode_aux,
      PB8_Equal);
   package RSB8 is new Rows (SB8, SB8_REQUIRED_BITS_FOR_ACN_ENCODING, SB8_Init, SB8_ACN_Encode_aux, SB8_ACN_Decode_aux,
      SB8_Equal);
   package RQB8 is new Rows (QB8, QB8_REQUIRED_BITS_FOR_ACN_ENCODING, QB8_Init, QB8_ACN_Encode_aux, QB8_ACN_Decode_aux,
      QB8_Equal);
   package RFB8 is new Rows (FB8, FB8_REQUIRED_BITS_FOR_ACN_ENCODING, FB8_Init, FB8_ACN_Encode_aux, FB8_ACN_Decode_aux,
      FB8_Equal);
   package RDB12 is new Rows (DB12, DB12_REQUIRED_BITS_FOR_ACN_ENCODING, DB12_Init, DB12_ACN_Encode_aux,
      DB12_ACN_Decode_aux, DB12_Equal);
   package RPB12 is new Rows (PB12, PB12_REQUIRED_BITS_FOR_ACN_ENCODING, PB12_Init, PB12_ACN_Encode_aux,
      PB12_ACN_Decode_aux, PB12_Equal);
   package RDA16 is new Rows (DA16, DA16_REQUIRED_BITS_FOR_ACN_ENCODING, DA16_Init, DA16_ACN_Encode_aux,
      DA16_ACN_Decode_aux, DA16_Equal);
   package RPA16 is new Rows (PA16, PA16_REQUIRED_BITS_FOR_ACN_ENCODING, PA16_Init, PA16_ACN_Encode_aux,
      PA16_ACN_Decode_aux, PA16_Equal);
   package RSA16 is new Rows (SA16, SA16_REQUIRED_BITS_FOR_ACN_ENCODING, SA16_Init, SA16_ACN_Encode_aux,
      SA16_ACN_Decode_aux, SA16_Equal);
   package RPO16 is new Rows (PO16, PO16_REQUIRED_BITS_FOR_ACN_ENCODING, PO16_Init, PO16_ACN_Encode_aux,
      PO16_ACN_Decode_aux, PO16_Equal);
   package RNB8 is new Rows (NB8, NB8_REQUIRED_BITS_FOR_ACN_ENCODING, NB8_Init, NB8_ACN_Encode_aux, NB8_ACN_Decode_aux,
      NB8_Equal);

   Mismatch : constant Integer := (if V2 then ERR_ACN_DET_CONSISTENCY_MISMATCH else 0);

begin
   --  DB8 / PB8: k EB8 [encode-values, encoding BCD, size 8] { ea [42], eb [7], ec [99] }
   RDB8.Row ("DB8 ea", DB8'(item => (kind => ea_PRESENT, ea => 3)), "01000010 00000011");
   RDB8.Row ("DB8 eb", DB8'(item => (kind => eb_PRESENT, eb => 6)), "00000111 00000110");
   RDB8.Row ("DB8 ec", DB8'(item => (kind => ec_PRESENT, ec => 255)), "10011001 11111111");
   RDB8.Reject ("DB8 k 43 (no item)", "01000011 00000011", ERR_ACN_DECODE_DB8_K, 8);
   RDB8.Reject ("DB8 k 4A (no BCD digit)", "01001010 00000011", ERR_ACN_DECODE_DB8_K, 8);
   RPB8.Row ("PB8 ea", PB8'(pp => (item => (kind => ea_PRESENT, ea => 3))), "01000010 00000011");
   RPB8.Row ("PB8 eb", PB8'(pp => (item => (kind => eb_PRESENT, eb => 6))), "00000111 00000110");
   RPB8.Row ("PB8 ec", PB8'(pp => (item => (kind => ec_PRESENT, ec => 0))), "10011001 00000000");
   RPB8.Reject ("PB8 k 00", "00000000 00000011", ERR_ACN_DECODE_PB8_K, 8);
   --  SB8: two CHOICEs sharing k
   RSB8.Row ("SB8 ec ec", SB8'(item => (kind => ec_PRESENT, ec => 1), item2 => (kind => ec_PRESENT, ec => 2)),
             "10011001 00000001 00000010");
   RSB8.Row ("SB8 eb eb", SB8'(item => (kind => eb_PRESENT, eb => 1), item2 => (kind => eb_PRESENT, eb => 2)),
             "00000111 00000001 00000010");
   RSB8.Enc_Reject ("SB8 ea eb", SB8'(item => (kind => ea_PRESENT, ea => 1), item2 => (kind => eb_PRESENT, eb => 2)),
                    Mismatch);
   --  QB8: the field in a SEQUENCE OF element (length 1..3 in 2 bits)
   declare
      V : QB8 := QB8_Init;
   begin
      V.arr.Length := 2;
      V.arr.Data (1) := (item => (kind => ea_PRESENT, ea => 1));
      V.arr.Data (2) := (item => (kind => ec_PRESENT, ec => 2));
      RQB8.Row ("QB8 ea ec", V, "01 01000010 00000001 10011001 00000010");
      V.arr.Length := 3;
      V.arr.Data (3) := (item => (kind => eb_PRESENT, eb => 3));
      RQB8.Row ("QB8 ea ec eb", V, "10 01000010 00000001 10011001 00000010 00000111 00000011");
   end;
   --  FB8: an OPTIONAL consumer; absent, the fallback writes the first declared item ea (42)
   declare
      V : FB8 := FB8_Init;
   begin
      V.Exist.item := 0;
      V.z := 9;
      RFB8.Row ("FB8 absent", V, "0 01000010 00001001");
      RFB8.Row ("FB8 eb", FB8'(item => (kind => eb_PRESENT, eb => 5), z => 9, Exist => (item => 1)),
                "1 00000111 00000101 00001001");
   end;
   --  DB12 / PB12: BCD of 12 bits { ea [142], eb [7], ec [999] }
   RDB12.Row ("DB12 ea", DB12'(item => (kind => ea_PRESENT, ea => 3)), "0001 0100 0010 00000011");
   RDB12.Row ("DB12 eb", DB12'(item => (kind => eb_PRESENT, eb => 4)), "0000 0000 0111 00000100");
   RDB12.Row ("DB12 ec", DB12'(item => (kind => ec_PRESENT, ec => 5)), "1001 1001 1001 00000101");
   RPB12.Row ("PB12 ea", PB12'(pp => (item => (kind => ea_PRESENT, ea => 3))), "0001 0100 0010 00000011");
   RPB12.Row ("PB12 ec", PB12'(pp => (item => (kind => ec_PRESENT, ec => 5))), "1001 1001 1001 00000101");
   --  DA16 / PA16 / SA16: ASCII of 16 bits, unsigned { ea [42], eb [7], ec [0] }
   RDA16.Row ("DA16 ea", DA16'(item => (kind => ea_PRESENT, ea => 3)), "00110100 00110010 00000011");
   RDA16.Row ("DA16 eb", DA16'(item => (kind => eb_PRESENT, eb => 4)), "00110000 00110111 00000100");
   RDA16.Row ("DA16 ec", DA16'(item => (kind => ec_PRESENT, ec => 5)), "00110000 00110000 00000101");
   RDA16.Reject ("DA16 k ""43""", "00110100 00110011 00000011", ERR_ACN_DECODE_DA16_K, 16);
   RPA16.Row ("PA16 ea", PA16'(pp => (item => (kind => ea_PRESENT, ea => 3))), "00110100 00110010 00000011");
   RPA16.Row ("PA16 eb", PA16'(pp => (item => (kind => eb_PRESENT, eb => 4))), "00110000 00110111 00000100");
   RSA16.Row ("SA16 eb eb", SA16'(item => (kind => eb_PRESENT, eb => 1), item2 => (kind => eb_PRESENT, eb => 2)),
              "00110000 00110111 00000001 00000010");
   RSA16.Enc_Reject ("SA16 ec ea", SA16'(item => (kind => ec_PRESENT, ec => 1), item2 => (kind => ea_PRESENT, ea => 2)),
                     Mismatch);
   --  PO16: one item eo [37], ASCII "37", through a parameter (the contract of InnO16's specialised encoder)
   RPO16.Row ("PO16 eo", PO16'(pp => (item => (kind => eo_PRESENT, eo => 200))), "00110011 00110111 11001000");
   RPO16.Reject ("PO16 k ""36""", "00110011 00110110 11001000", ERR_ACN_DECODE_PO16_K, 16);
   --  NB8: an INTEGER BCD field consumed beside it (not deferred)
   declare
      V : NB8 := NB8_Init;
   begin
      V.data.Length := 2;
      V.data.Data (1 .. 2) := (16#41#, 16#42#);
      RNB8.Row ("NB8 2", V, "00000010 01000001 01000010");
   end;
   if not Failed then
      Ada.Text_IO.Put_Line ("046 wire rows OK");
   end if;
end Wire_Test;

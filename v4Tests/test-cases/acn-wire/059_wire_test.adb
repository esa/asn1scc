--  Checks of 059.asn1 in Ada: the rows of 059_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ACN_WIRE_PARAMS; use ACN_WIRE_PARAMS;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  Largest: the constant of the largest encoding; the value in a buffer of that size: exact bits; the same bytes decode
   --  to the value
   generic
      Name : String;
      type V_Type is private;
      Largest : Natural;
      with procedure Encode (V : V_Type; BS : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Row (Exp_Largest, Bits : Natural; Hex : String; V, Init : V_Type);

   procedure Row (Exp_Largest, Bits : Natural; Hex : String; V, Init : V_Type) is
      BS : adaasn1rtl.encoding.Bitstream ((Largest + 7) / 8);
      D  : V_Type := Init;
      R  : ASN1_RESULT;
   begin
      BS.Buffer := (others => 0);
      BS.Current_Bit_Pos := 0;
      if Largest /= Exp_Largest then
         Fail (Name & ": largest" & Integer'Image (Largest));
      end if;
      Encode (V, BS, R);
      if not R.Success or else BS.Current_Bit_Pos /= Bits
        or else (for some I in 1 .. Hex'Length / 2 => BS.Buffer (I) /= Asn1Byte'Value ("16#" & Hex (2 * I - 1 .. 2 * I) & "#"))
      then
         Fail (Name & ": encode" & Integer'Image (BS.Current_Bit_Pos) & Asn1Byte'Image (BS.Buffer (1)));
      end if;
      BS.Current_Bit_Pos := 0;
      Decode (D, BS, R);
      if not R.Success or else D /= V or else BS.Current_Bit_Pos /= Bits then
         Fail (Name & ": decode" & Integer'Image (BS.Current_Bit_Pos));
      end if;
   end Row;

   procedure Row_A1 is new Row ("A1", A1, A1_REQUIRED_BITS_FOR_ACN_ENCODING, A1_ACN_Encode, A1_ACN_Decode);
   procedure Row_A2 is new Row ("A2", A2, A2_REQUIRED_BITS_FOR_ACN_ENCODING, A2_ACN_Encode, A2_ACN_Decode);
   procedure Row_A3 is new Row ("A3", A3, A3_REQUIRED_BITS_FOR_ACN_ENCODING, A3_ACN_Encode, A3_ACN_Decode);
   procedure Row_A4 is new Row ("A4", A4, A4_REQUIRED_BITS_FOR_ACN_ENCODING, A4_ACN_Encode, A4_ACN_Decode);
   procedure Row_A5 is new Row ("A5", A5, A5_REQUIRED_BITS_FOR_ACN_ENCODING, A5_ACN_Encode, A5_ACN_Decode);
   procedure Row_A6 is new Row ("A6", A6, A6_REQUIRED_BITS_FOR_ACN_ENCODING, A6_ACN_Encode, A6_ACN_Decode);
   procedure Row_A7 is new Row ("A7", A7, A7_REQUIRED_BITS_FOR_ACN_ENCODING, A7_ACN_Encode, A7_ACN_Decode);
   procedure Row_A8 is new Row ("A8", A8, A8_REQUIRED_BITS_FOR_ACN_ENCODING, A8_ACN_Encode, A8_ACN_Decode);
   procedure Row_A9 is new Row ("A9", A9, A9_REQUIRED_BITS_FOR_ACN_ENCODING, A9_ACN_Encode, A9_ACN_Decode);
   procedure Row_B1 is new Row ("B1", B1, B1_REQUIRED_BITS_FOR_ACN_ENCODING, B1_ACN_Encode, B1_ACN_Decode);
   procedure Row_B2 is new Row ("B2", B2, B2_REQUIRED_BITS_FOR_ACN_ENCODING, B2_ACN_Encode, B2_ACN_Decode);
   procedure Row_B3 is new Row ("B3", B3, B3_REQUIRED_BITS_FOR_ACN_ENCODING, B3_ACN_Encode, B3_ACN_Decode);
   procedure Row_B4 is new Row ("B4", B4, B4_REQUIRED_BITS_FOR_ACN_ENCODING, B4_ACN_Encode, B4_ACN_Decode);
   procedure Row_B5 is new Row ("B5", B5, B5_REQUIRED_BITS_FOR_ACN_ENCODING, B5_ACN_Encode, B5_ACN_Decode);
   procedure Row_B6 is new Row ("B6", B6, B6_REQUIRED_BITS_FOR_ACN_ENCODING, B6_ACN_Encode, B6_ACN_Decode);
   procedure Row_B7 is new Row ("B7", B7, B7_REQUIRED_BITS_FOR_ACN_ENCODING, B7_ACN_Encode, B7_ACN_Decode);
   procedure Row_C1 is new Row ("C1", C1, C1_REQUIRED_BITS_FOR_ACN_ENCODING, C1_ACN_Encode, C1_ACN_Decode);
   procedure Row_C2 is new Row ("C2", C2, C2_REQUIRED_BITS_FOR_ACN_ENCODING, C2_ACN_Encode, C2_ACN_Decode);
   procedure Row_C3 is new Row ("C3", C3, C3_REQUIRED_BITS_FOR_ACN_ENCODING, C3_ACN_Encode, C3_ACN_Decode);
   procedure Row_C4 is new Row ("C4", C4, C4_REQUIRED_BITS_FOR_ACN_ENCODING, C4_ACN_Encode, C4_ACN_Decode);
   procedure Row_C5 is new Row ("C5", C5, C5_REQUIRED_BITS_FOR_ACN_ENCODING, C5_ACN_Encode, C5_ACN_Decode);
   procedure Row_C6 is new Row ("C6", C6, C6_REQUIRED_BITS_FOR_ACN_ENCODING, C6_ACN_Encode, C6_ACN_Decode);
   procedure Row_C7 is new Row ("C7", C7, C7_REQUIRED_BITS_FOR_ACN_ENCODING, C7_ACN_Encode, C7_ACN_Decode);
   procedure Row_C8 is new Row ("C8", C8, C8_REQUIRED_BITS_FOR_ACN_ENCODING, C8_ACN_Encode, C8_ACN_Decode);
   procedure Row_C9 is new Row ("C9", C9, C9_REQUIRED_BITS_FOR_ACN_ENCODING, C9_ACN_Encode, C9_ACN_Decode);
   procedure Row_D1 is new Row ("D1", D1, D1_REQUIRED_BITS_FOR_ACN_ENCODING, D1_ACN_Encode, D1_ACN_Decode);
   procedure Row_D2 is new Row ("D2", D2, D2_REQUIRED_BITS_FOR_ACN_ENCODING, D2_ACN_Encode, D2_ACN_Decode);
   procedure Row_D3 is new Row ("D3", D3, D3_REQUIRED_BITS_FOR_ACN_ENCODING, D3_ACN_Encode, D3_ACN_Decode);
   procedure Row_D4 is new Row ("D4", D4, D4_REQUIRED_BITS_FOR_ACN_ENCODING, D4_ACN_Encode, D4_ACN_Decode);
   procedure Row_D5 is new Row ("D5", D5, D5_REQUIRED_BITS_FOR_ACN_ENCODING, D5_ACN_Encode, D5_ACN_Decode);
   procedure Row_D6 is new Row ("D6", D6, D6_REQUIRED_BITS_FOR_ACN_ENCODING, D6_ACN_Encode, D6_ACN_Decode);
   procedure Row_D7 is new Row ("D7", D7, D7_REQUIRED_BITS_FOR_ACN_ENCODING, D7_ACN_Encode, D7_ACN_Decode);
   procedure Row_D8 is new Row ("D8", D8, D8_REQUIRED_BITS_FOR_ACN_ENCODING, D8_ACN_Encode, D8_ACN_Decode);
   procedure Row_D9 is new Row ("D9", D9, D9_REQUIRED_BITS_FOR_ACN_ENCODING, D9_ACN_Encode, D9_ACN_Decode);
   procedure Row_D10 is new Row ("D10", D10, D10_REQUIRED_BITS_FOR_ACN_ENCODING, D10_ACN_Encode, D10_ACN_Decode);
   procedure Row_D11 is new Row ("D11", D11, D11_REQUIRED_BITS_FOR_ACN_ENCODING, D11_ACN_Encode, D11_ACN_Decode);
   procedure Row_F1 is new Row ("F1", F1, F1_REQUIRED_BITS_FOR_ACN_ENCODING, F1_ACN_Encode, F1_ACN_Decode);
   procedure Row_F2 is new Row ("F2", F2, F2_REQUIRED_BITS_FOR_ACN_ENCODING, F2_ACN_Encode, F2_ACN_Decode);
   procedure Row_F4 is new Row ("F4", F4, F4_REQUIRED_BITS_FOR_ACN_ENCODING, F4_ACN_Encode, F4_ACN_Decode);
   procedure Row_F5 is new Row ("F5", F5, F5_REQUIRED_BITS_FOR_ACN_ENCODING, F5_ACN_Encode, F5_ACN_Decode);
   procedure Row_F6 is new Row ("F6", F6, F6_REQUIRED_BITS_FOR_ACN_ENCODING, F6_ACN_Encode, F6_ACN_Decode);
   procedure Row_F7 is new Row ("F7", F7, F7_REQUIRED_BITS_FOR_ACN_ENCODING, F7_ACN_Encode, F7_ACN_Decode);
   procedure Row_F8 is new Row ("F8", F8, F8_REQUIRED_BITS_FOR_ACN_ENCODING, F8_ACN_Encode, F8_ACN_Decode);
   procedure Row_F9 is new Row ("F9", F9, F9_REQUIRED_BITS_FOR_ACN_ENCODING, F9_ACN_Encode, F9_ACN_Decode);
   procedure Row_G1 is new Row ("G1", G1, G1_REQUIRED_BITS_FOR_ACN_ENCODING, G1_ACN_Encode, G1_ACN_Decode);
   procedure Row_G2 is new Row ("G2", G2, G2_REQUIRED_BITS_FOR_ACN_ENCODING, G2_ACN_Encode, G2_ACN_Decode);
begin
   Row_A1 (16, 16, "0500", (v => 5), A1_Init);
   Row_A2 (16, 16, "0500", (v => 5), A2_Init);
   Row_A3 (32, 32, "05000600", (Data => (5, 6)), A3_Init);
   Row_A4 (17, 17, "028000", (kind => v_PRESENT, v => 5), A4_Init);
   Row_A5 (10, 10, "82C0", (v => (a => 5, b => True, Exist => (b => 1))), A5_Init);
   Row_A6 (17, 17, "050080", (x => 5, t => True), A6_Init);
   Row_A7 (16, 16, "0500", (v => 5), A7_Init);
   Row_A8 (16, 16, "0500", (t => 5), A8_Init);
   Row_A9 (16, 16, "0005", (v => (t => 5)), A9_Init);
   Row_B1 (32, 32, "05000000", (v => 5), B1_Init);
   Row_B2 (5, 4, "30", (v => (a => 3, b => False, Exist => (b => 0))), B2_Init);
   Row_B3 (8, 8, "07", (v => high), B3_Init);
   Row_B4 (8, 8, "05", (v => 5), B4_Init);
   Row_B5 (23, 19, "030080", (w => (Length => 3, Data => (1 => True, others => False))), B5_Init);
   Row_B6 (32, 32, "05000000", (v => 5), B6_Init);
   Row_B7 (39, 35, "0300000080", (w => (Length => 3, Data => (1 => True, others => False))), B7_Init);
   Row_C1 (16, 16, "0300", (v => 3), C1_Init);
   Row_C2 (16, 16, "0300", 3, C2_Init);
   Row_C3 (16, 16, "0300", (v => 3), C3_Init);
   Row_C4 (16, 16, "0300", (v => 3), C4_Init);
   Row_C5 (8, 8, "03", (v => 3), C5_Init);
   Row_C6 (15, 11, "0380", (w => (Length => 3, Data => (1 => True, others => False))), C6_Init);
   Row_C7 (5, 4, "30", (v => (a => 3, b => False, Exist => (b => 0))), C7_Init);
   Row_C8 (16, 16, "0003", (v => 3), C8_Init);
   Row_C9 (16, 16, "0003", (v => 3), C9_Init);
   Row_D1 (32, 32, "05000000", 5, D1_Init);
   Row_D2 (32, 32, "05000000", (v => 5), D2_Init);
   Row_D3 (33, 33, "0500000080", (x => 5, t => True), D3_Init);
   Row_D4 (17, 17, "050080", (v => (x => 5, t => True)), D4_Init);
   Row_D5 (18, 18, "828040", (v => 5, b => True, Exist => (v => 1)), D5_Init);
   Row_D6 (5, 4, "30", (r => (a => 3, b => False, Exist => (b => 0))), D6_Init);
   Row_D7 (64, 64, "0500000006000000", (Data => (5, 6)), D7_Init);
   Row_D8 (33, 33, "0280000000", (kind => v_PRESENT, v => 5), D8_Init);
   Row_D9 (16, 16, "0300", (v => (v => 3)), D9_Init);
   Row_D10 (32, 32, "03000200", (v => (Data => (3, 2))), D10_Init);
   Row_D11 (32, 32, "03000200", (v => (Data => (3, 2))), D11_Init);
   Row_F1 (16, 16, "0500", (c => 5), F1_Init);
   Row_F2 (16, 16, "0500", (c => (v => 5)), F2_Init);
   Row_F4 (2417, 33, "0100817F80", (c => (v => (Length => 2, Data => (1, 2, others => 0)))), F4_Init);
   Row_F5 (4, 4, "B0", (v => 0, b => True), F5_Init);
   Row_F6 (64, 24, "02AABB", (q => (Length => 2, Data => (16#AA#, 16#BB#, others => 0))), F6_Init);
   Row_F7 (64, 64, "3F8000003F800000", (r1 => 1.0, r2 => 1.0), F7_Init);
   Row_F8 (72, 32, "0280AABB", (b => True, q => (Length => 2, Data => (16#AA#, 16#BB#, others => 0))), F8_Init);
   Row_F9 (8, 8, "06", on, F9_Init);
   Row_G1 (11, 11, "00A0", (p => (v => (kind => a_PRESENT, a => 5))), G1_Init);
   Row_G2 (19, 17, "000180", (s => (v => (kind => b_PRESENT, b => True))), G2_Init);
   Ada.Text_IO.Put_Line ("acn-wire/059 (Ada) done");
end Wire_Test;

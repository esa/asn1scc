--  Checks of 057.asn1 in Ada: the rows of 057_wire_test.c (M: other bytes).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ACN_WIRE_MILBUS; use ACN_WIRE_MILBUS;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      type V_Type is private;
      with procedure Encode (V : V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : in out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Row (Name : String; V, Init : V_Type; Bits : Natural; Head : Asn1UInt);

   --  encode the value, compare the number of bits and the first 16, decode them back (into Init)
   procedure Row (Name : String; V, Init : V_Type; Bits : Natural; Head : Asn1UInt) is
      BS : adaasn1rtl.encoding.Bitstream (40);
      D  : V_Type := Init;
      R  : ASN1_RESULT;
   begin
      BS.Buffer := (others => 0);
      BS.Current_Bit_Pos := 0;
      Encode (V, BS, R);
      if not R.Success or else BS.Current_Bit_Pos /= Bits
        or else Asn1UInt (BS.Buffer (1)) * 256 + Asn1UInt (BS.Buffer (2)) /= Head
      then
         Fail (Name & ": encode" & Integer'Image (BS.Current_Bit_Pos) & Asn1Byte'Image (BS.Buffer (1))
               & Asn1Byte'Image (BS.Buffer (2)));
      end if;
      BS.Current_Bit_Pos := 0;
      Decode (D, BS, R);
      if not R.Success or else D /= V or else BS.Current_Bit_Pos /= Bits then
         Fail (Name & ": decode");
      end if;
   end Row;

   procedure C_Row is new Row (C, C_ACN_Encode_aux, C_ACN_Decode_aux);
   procedure B_Row is new Row (B, B_ACN_Encode_aux, B_ACN_Decode_aux);
   procedure M_Row is new Row (M, M_ACN_Encode_aux, M_ACN_Decode_aux);
   procedure V_Row is new Row (V, V_ACN_Encode_aux, V_ACN_Decode_aux);
   procedure PV_Row is new Row (PV, PV_ACN_Encode_aux, PV_ACN_Decode_aux);
   procedure PF_Row is new Row (PF, PF_ACN_Encode_aux, PF_ACN_Decode_aux);
   procedure PO_Row is new Row (PO, PO_ACN_Encode_aux, PO_ACN_Decode_aux);
   procedure PC_Row is new Row (PC, PC_ACN_Encode_aux, PC_ACN_Decode_aux);

   Zeros : constant OctetBuffer (1 .. 32) := (others => 0);
begin
   C_Row ("C 1", (a => 1, y => 5), (a => 7, y => 0), 8, 16#0D00#);
   C_Row ("C 5", (a => 5, y => 5), (a => 7, y => 0), 8, 16#2D00#);
   C_Row ("C 31", (a => 31, y => 5), (a => 7, y => 0), 8, 16#FD00#);
   C_Row ("C 32", (a => 32, y => 5), (a => 7, y => 0), 8, 16#0500#);
   --  a: the digits, then F; y
   B_Row ("B 5", (a => 5, y => 5), (a => 7, y => 0), 11, 16#5FA0#);
   B_Row ("B 31", (a => 31, y => 5), (a => 7, y => 0), 15, 16#31FA#);
   B_Row ("B 32", (a => 32, y => 5), (a => 7, y => 0), 11, 16#0FA0#);
   declare
      --  the wire value 0 without a digit, as the C runtime wrote it before
      BS : adaasn1rtl.encoding.Bitstream (40);
      D  : B := (a => 7, y => 0);
      R  : ASN1_RESULT;
   begin
      BS.Buffer := (1 => 16#FA#, others => 0);
      BS.Current_Bit_Pos := 0;
      B_ACN_Decode_aux (D, BS, R);
      if not R.Success or else D /= (a => 32, y => 5) or else BS.Current_Bit_Pos /= 7 then
         Fail ("B without a digit: decode");
      end if;
   end;
   --  the function of the module Milbus_Maps: v - 1 (C: the function of the runtime)
   M_Row ("M 31", (a => 31, y => 5), (a => 7, y => 0), 8, 16#F500#);
   M_Row ("M 32", (a => 32, y => 5), (a => 7, y => 0), 8, 16#FD00#);
   V_Row ("V 1", (o => (Length => 1, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 13, 16#0800#);
   V_Row ("V 5", (o => (Length => 5, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 45, 16#2800#);
   V_Row ("V 31", (o => (Length => 31, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 253, 16#F800#);
   V_Row ("V 32", (o => (Length => 32, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 261, 16#0000#);
   PV_Row ("PV 1", (p => (o => (Length => 1, Data => Zeros))), (p => (o => (Length => 7, Data => Zeros))), 13, 16#0800#);
   PV_Row ("PV 31", (p => (o => (Length => 31, Data => Zeros))), (p => (o => (Length => 7, Data => Zeros))), 253, 16#F800#);
   PV_Row ("PV 32", (p => (o => (Length => 32, Data => Zeros))), (p => (o => (Length => 7, Data => Zeros))), 261, 16#0000#);
   PF_Row ("PF", (p => (o => (Data => Zeros))), (p => (o => (Data => (others => 1)))), 261, 16#0000#);
   PO_Row ("PO 1", (p => (o => (Length => 1, Data => Zeros)), y => 5, Exist => (p => 1)),
           (p => (o => (Length => 7, Data => Zeros)), y => 1, Exist => (p => 0)), 17, 16#8402#);
   PO_Row ("PO 32", (p => (o => (Length => 32, Data => Zeros)), y => 0, Exist => (p => 1)),
           (p => (o => (Length => 7, Data => Zeros)), y => 1, Exist => (p => 0)), 265, 16#8000#);
   PO_Row ("PO 7 (absent)", (p => (o => (Length => 7, Data => Zeros)), y => 5, Exist => (p => 0)),
           (p => (o => (Length => 7, Data => Zeros)), y => 1, Exist => (p => 1)), 9, 16#0680#);
   PC_Row ("PC 32", (ch => (kind => c32_PRESENT, c32 => 7)), (ch => (kind => c1_PRESENT, c1 => 0)), 8, 16#0700#);
   PC_Row ("PC 1", (ch => (kind => c1_PRESENT, c1 => 5)), (ch => (kind => c32_PRESENT, c32 => 0)), 8, 16#0D00#);
   Ada.Text_IO.Put_Line ("acn-wire/057 (Ada) done");
end Wire_Test;

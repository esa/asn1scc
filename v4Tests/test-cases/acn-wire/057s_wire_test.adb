--  Checks of 057s.asn1 in Ada: the rows of 057s_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ACN_WIRE_MILBUS_SIGNED; use ACN_WIRE_MILBUS_SIGNED;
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
   procedure V_Row is new Row (V, V_ACN_Encode_aux, V_ACN_Decode_aux);
   procedure PV_Row is new Row (PV, PV_ACN_Encode_aux, PV_ACN_Decode_aux);

   Zeros : constant OctetBuffer (1 .. 32) := (others => 0);
begin
   C_Row ("C -1", (a => -1, y => 7), (a => 7, y => 0), 16, 16#FF07#);
   C_Row ("C 5", (a => 5, y => 7), (a => 7, y => 0), 16, 16#0507#);
   C_Row ("C 32", (a => 32, y => 7), (a => 7, y => 0), 16, 16#0007#);
   V_Row ("V 1", (o => (Length => 1, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 16, 16#0100#);
   V_Row ("V 32", (o => (Length => 32, Data => Zeros)), (o => (Length => 7, Data => Zeros)), 264, 16#0000#);
   PV_Row ("PV 31", (p => (o => (Length => 31, Data => Zeros))), (p => (o => (Length => 7, Data => Zeros))), 256, 16#1F00#);
   PV_Row ("PV 32", (p => (o => (Length => 32, Data => Zeros))), (p => (o => (Length => 7, Data => Zeros))), 264, 16#0000#);
   Ada.Text_IO.Put_Line ("acn-wire/057s (Ada) done");
end Wire_Test;

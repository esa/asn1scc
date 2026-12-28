--  Checks of 058.asn1 in Ada: the rows of 058_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ACN_WIRE_BCD_ZERO; use ACN_WIRE_BCD_ZERO;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      Name : String;
      type V_Type is private;
      with procedure Encode (V : V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : in out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   package Rows is
      --  decode the bytes (into Init): the value and the final position
      procedure Dec (Bits : Natural; Hex : String; V, Init : V_Type);
      --  encode the value: exact bits; the same bytes decode to the value
      procedure Row (Bits : Natural; Hex : String; V, Init : V_Type);
   end Rows;

   package body Rows is
      function Byte_At (Hex : String; I : Positive) return Asn1Byte is
        (if 2 * I <= Hex'Length then Asn1Byte'Value ("16#" & Hex (Hex'First + 2 * I - 2 .. Hex'First + 2 * I - 1) & "#") else 0);

      procedure Dec (Bits : Natural; Hex : String; V, Init : V_Type) is
         BS : adaasn1rtl.encoding.Bitstream (40);
         D  : V_Type := Init;
         R  : ASN1_RESULT;
      begin
         for I in BS.Buffer'Range loop
            BS.Buffer (I) := Byte_At (Hex, I);
         end loop;
         BS.Current_Bit_Pos := 0;
         Decode (D, BS, R);
         if not R.Success or else D /= V or else BS.Current_Bit_Pos /= Bits then
            Fail (Name & " " & Hex & ": decode" & Integer'Image (BS.Current_Bit_Pos));
         end if;
      end Dec;

      procedure Row (Bits : Natural; Hex : String; V, Init : V_Type) is
         BS : adaasn1rtl.encoding.Bitstream (40);
         R  : ASN1_RESULT;
      begin
         BS.Buffer := (others => 0);
         BS.Current_Bit_Pos := 0;
         Encode (V, BS, R);
         if not R.Success or else BS.Current_Bit_Pos /= Bits
           or else (for some I in 1 .. 8 => BS.Buffer (I) /= Byte_At (Hex, I))
         then
            Fail (Name & " " & Hex & ": encode" & Integer'Image (BS.Current_Bit_Pos) & Asn1Byte'Image (BS.Buffer (1)));
         end if;
         Dec (Bits, Hex, V, Init);
      end Row;
   end Rows;

   package TN_Rows is new Rows ("TN", TN, TN_ACN_Encode_aux, TN_ACN_Decode_aux);
   package TZ_Rows is new Rows ("TZ", TZ, TZ_ACN_Encode_aux, TZ_ACN_Decode_aux);
   package TE_Rows is new Rows ("TE", TE, TE_ACN_Encode_aux, TE_ACN_Decode_aux);
   package TU_Rows is new Rows ("TU", TU, TU_ACN_Encode_aux, TU_ACN_Decode_aux);
   package TS_Rows is new Rows ("TS", TS, TS_ACN_Encode_aux, TS_ACN_Decode_aux);
   package TO_Rows is new Rows ("TO", TO, TO_ACN_Encode_aux, TO_ACN_Decode_aux);

   Zeros : constant OctetBuffer (1 .. 20) := (others => 0);
begin
   TN_Rows.Row (16, "0FAB", (a => 0, z => 16#AB#), (a => 7, z => 0));
   TN_Rows.Row (16, "1FAB", (a => 1, z => 16#AB#), (a => 7, z => 0));
   TN_Rows.Row (16, "9FAB", (a => 9, z => 16#AB#), (a => 7, z => 0));
   TN_Rows.Row (20, "10FAB0", (a => 10, z => 16#AB#), (a => 7, z => 0));
   TZ_Rows.Row (16, "0FAB", (a => 0, z => 16#AB#), (a => 0, z => 0));
   TE_Rows.Row (16, "0FAB", (a => zero, z => 16#AB#), (a => one, z => 0));
   TE_Rows.Row (16, "1FAB", (a => one, z => 16#AB#), (a => one, z => 0));
   TE_Rows.Row (20, "10FAB0", (a => ten, z => 16#AB#), (a => one, z => 0));
   TO_Rows.Row (16, "0FAB", (o => (Length => 0, Data => Zeros), z => 16#AB#), (o => (Length => 7, Data => Zeros), z => 0));
   TO_Rows.Row (24, "1F00AB", (o => (Length => 1, Data => Zeros), z => 16#AB#), (o => (Length => 7, Data => Zeros), z => 0));
   TU_Rows.Row (24, "3000AB", (a => 0, z => 16#AB#), (a => 7, z => 0));
   TS_Rows.Row (32, "2B3000AB", (a => 0, z => 16#AB#), (a => 7, z => 0));
   --  the value 0 without a digit, as the C runtime wrote it before
   TN_Rows.Dec (12, "FAB0", (a => 0, z => 16#AB#), (a => 7, z => 0));
   TZ_Rows.Dec (12, "FAB0", (a => 0, z => 16#AB#), (a => 0, z => 0));
   TE_Rows.Dec (12, "FAB0", (a => zero, z => 16#AB#), (a => one, z => 0));
   TO_Rows.Dec (12, "FAB0", (o => (Length => 0, Data => Zeros), z => 16#AB#), (o => (Length => 7, Data => Zeros), z => 0));
   Ada.Text_IO.Put_Line ("acn-wire/058 (Ada) done");
end Wire_Test;

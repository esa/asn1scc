--  Checks of 022_values.asn1 in Ada: the rows of 022_values_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with UPER_WIRE_VALUES; use UPER_WIRE_VALUES;
procedure Wire_Test is
   generic
      Name : String;
      type V_Type is private;
      Largest : Natural;
      with function Equal (A, B : V_Type) return Boolean;
      with procedure Encode (V : V_Type; BS : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Row (V : V_Type; Bits : Natural; Bytes : OctetBuffer);

   procedure Row (V : V_Type; Bits : Natural; Bytes : OctetBuffer) is
      BS     : adaasn1rtl.encoding.Bitstream ((Largest + 7) / 8);
      D      : V_Type;
      R1, R2 : ASN1_RESULT;
      Right  : Boolean;
   begin
      BS.Buffer := (others => 0);
      BS.Current_Bit_Pos := 0;
      Encode (V, BS, R1);
      Right := R1.Success and then BS.Current_Bit_Pos = Bits and then BS.Buffer (1 .. Bytes'Length) = Bytes;
      BS.Current_Bit_Pos := 0;
      Decode (D, BS, R2);
      if not (Right and then R2.Success and then Equal (D, V)) then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Row;

   procedure Row_Every is new Row ("all-v", Every, Every_REQUIRED_BITS_FOR_ENCODING, Every_Equal, Every_Encode, Every_Decode);
   procedure Row_Sta is new Row ("str-v", Sta, Sta_REQUIRED_BITS_FOR_ENCODING, Sta_Equal, Sta_Encode, Sta_Decode);
   procedure Row_Osb is new Row ("oct-v", Osb, Osb_REQUIRED_BITS_FOR_ENCODING, Osb_Equal, Osb_Encode, Osb_Decode);
begin
   Row_Every (all_v, 277,
              (16#45#, 16#0E#, 16#5D#, 16#CB#, 16#02#, 16#03#, 16#42#, 16#82#, 16#F0#, 16#70#, 16#80#, 16#40#, 16#80#, 16#EA#, 16#A6#,
               16#D4#, 16#BE#, 16#1D#, 16#2F#, 16#B0#, 16#61#, 16#58#, 16#B3#, 16#69#, 16#45#, 16#23#, 16#4A#, 16#72#, 16#E1#, 16#50#,
               16#A0#, 16#B0#, 16#C0#, 16#30#, 16#48#));
   Row_Sta (str_v, 38, (16#90#, 16#61#, 16#43#, 16#89#, 16#14#));
   Row_Osb (oct_v, 16, (16#07#, 16#08#));
   Ada.Text_IO.Put_Line ("uper-wire/022_values (Ada) done");
end Wire_Test;

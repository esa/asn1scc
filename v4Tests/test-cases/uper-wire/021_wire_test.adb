--  Checks of 021.asn1 in Ada: the rows of 021_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with UPER_WIRE_CONTAINING; use UPER_WIRE_CONTAINING;
procedure Wire_Test is
   generic
      Name : String;
      type V_Type is private;
      Largest : Natural;
      with procedure Encode (V : V_Type; BS : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Row (B1, B2 : Asn1Byte; V : V_Type);

   procedure Row (B1, B2 : Asn1Byte; V : V_Type) is
      BS       : adaasn1rtl.encoding.Bitstream ((Largest + 7) / 8);
      D        : V_Type;
      R1, R2   : ASN1_RESULT;
      Enc_Bits : Natural;
      Right    : Boolean;
   begin
      BS.Buffer := (others => 0);
      BS.Current_Bit_Pos := 0;
      Encode (V, BS, R1);
      Enc_Bits := BS.Current_Bit_Pos;
      Right := Largest = 16 and then Enc_Bits = 16 and then BS.Buffer (1) = B1 and then BS.Buffer (2) = B2;
      BS.Current_Bit_Pos := 0;
      Decode (D, BS, R2);
      if not (Right and then R1.Success and then R2.Success and then D = V) then
         Ada.Text_IO.Put_Line ("FAILED: " & Name & Integer'Image (Enc_Bits));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Row;

   procedure Row_Ref is new Row ("Ref", Ref, Ref_REQUIRED_BITS_FOR_ENCODING, Ref_Encode, Ref_Decode);
   procedure Row_X1 is new Row ("X1", X1, X1_REQUIRED_BITS_FOR_ENCODING, X1_Encode, X1_Decode);
   procedure Row_X2 is new Row ("X2", X2, X2_REQUIRED_BITS_FOR_ENCODING, X2_Encode, X2_Decode);
   procedure Row_X3 is new Row ("X3", X3, X3_REQUIRED_BITS_FOR_ENCODING, X3_Encode, X3_Decode);
   procedure Row_X4 is new Row ("X4", X4, X4_REQUIRED_BITS_FOR_ENCODING, X4_Encode, X4_Decode);
   procedure Row_X5 is new Row ("X5", X5, X5_REQUIRED_BITS_FOR_ENCODING, X5_Encode, X5_Decode);
   procedure Row_X6 is new Row ("X6", X6, X6_REQUIRED_BITS_FOR_ENCODING, X6_Encode, X6_Decode);
begin
   Row_Ref (16#01#, 16#A0#, (c => 5));
   Row_X1 (16#01#, 16#A0#, (c => 5));
   Row_X2 (16#08#, 16#A0#, (c => 5));
   Row_X3 (16#01#, 16#A0#, 5);
   Row_X4 (16#01#, 16#60#, (c => 3));
   Row_X5 (16#01#, 16#A0#, (d => (c => 5)));
   Row_X6 (16#01#, 16#A0#, (v => (c => 5)));
   Ada.Text_IO.Put_Line ("uper-wire/021 (Ada) done");
end Wire_Test;

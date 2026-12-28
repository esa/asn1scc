--  acn-wire/067 in Ada: reads the rows of 067_model.py and prints for each the decoded value and the octets that the
--  encoder writes for it, or fail (run by v4Tests/scripts/runWireTests.sh).
with Ada.Exceptions;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with ACN_WIRE_067; use ACN_WIRE_067;
procedure Wire_Test is
   Digit : constant String := "0123456789ABCDEF";

   function Hex (B : OctetBuffer; N : Natural) return String is
      S : String (1 .. 2 * N);
   begin
      for I in 1 .. N loop
         S (2 * I - 1) := Digit (Integer (B (B'First + I - 1)) / 16 + 1);
         S (2 * I)     := Digit (Integer (B (B'First + I - 1)) mod 16 + 1);
      end loop;
      return S;
   end Hex;

   --  the stream of the row, exactly as long as the type needs
   generic
      type T is private;
      Size : Positive;
      with procedure Decode (V : out T; S : in out Bitstream; R : out ASN1_RESULT);
      with procedure Encode (V : T; S : out Bitstream; R : out ASN1_RESULT);
      with function Img (V : T) return String;
   procedure Check (Octets : String);

   procedure Check (Octets : String) is
      S, B : Bitstream := BitStream_init (Size);
      V    : T;
      R    : ASN1_RESULT;
   begin
      for I in 1 .. Integer'Min (Size, Octets'Length / 2) loop
         S.Buffer (I) := Asn1Byte'Value ("16#" & Octets (Octets'First + 2 * I - 2 .. Octets'First + 2 * I - 1) & "#");
      end loop;
      Decode (V, S, R);
      if not R.Success then
         Put_Line (if R.ErrorCode /= 0 then "fail" else "fail without a code");
      else
         Encode (V, B, R);
         Put_Line ("ok " & Img (V) & " " & (if R.Success then Hex (B.Buffer, (B.Current_Bit_Pos + 7) / 8) else ""));
      end if;
   exception
      when E : others =>
         Put_Line (Ada.Exceptions.Exception_Name (E));
   end Check;

   function Img (V : Asn1UInt) return String is (Trim (V'Image, Ada.Strings.Both));
   function Img (V : Asn1Int) return String is (Trim (V'Image, Ada.Strings.Both));
   function Img (V : Box) return String is
     (Trim (V.data.Length'Image, Ada.Strings.Both) & ":" & Hex (V.data.Data, V.data.Length));
   function Img (V : DetBcd) return String is (Img (V.p));
   function Img (V : DetAsc) return String is (Img (V.p));

   procedure Check_BcdAll is new Check
     (BcdAll, BcdAll_REQUIRED_BYTES_FOR_ACN_ENCODING, BcdAll_ACN_Decode, BcdAll_ACN_Encode, Img);
   procedure Check_BcdLow is new Check
     (BcdLow, BcdLow_REQUIRED_BYTES_FOR_ACN_ENCODING, BcdLow_ACN_Decode, BcdLow_ACN_Encode, Img);
   procedure Check_BcdEnd is new Check
     (BcdEnd, BcdEnd_REQUIRED_BYTES_FOR_ACN_ENCODING, BcdEnd_ACN_Decode, BcdEnd_ACN_Encode, Img);
   procedure Check_BcdEndLo is new Check
     (BcdEndLo, BcdEndLo_REQUIRED_BYTES_FOR_ACN_ENCODING, BcdEndLo_ACN_Decode, BcdEndLo_ACN_Encode, Img);
   procedure Check_AscAll is new Check
     (AscAll, AscAll_REQUIRED_BYTES_FOR_ACN_ENCODING, AscAll_ACN_Decode, AscAll_ACN_Encode, Img);
   procedure Check_AscMore is new Check
     (AscMore, AscMore_REQUIRED_BYTES_FOR_ACN_ENCODING, AscMore_ACN_Decode, AscMore_ACN_Encode, Img);
   procedure Check_AscLow is new Check
     (AscLow, AscLow_REQUIRED_BYTES_FOR_ACN_ENCODING, AscLow_ACN_Decode, AscLow_ACN_Encode, Img);
   procedure Check_AscSgn is new Check
     (AscSgn, AscSgn_REQUIRED_BYTES_FOR_ACN_ENCODING, AscSgn_ACN_Decode, AscSgn_ACN_Encode, Img);
   procedure Check_AscSgnLo is new Check
     (AscSgnLo, AscSgnLo_REQUIRED_BYTES_FOR_ACN_ENCODING, AscSgnLo_ACN_Decode, AscSgnLo_ACN_Encode, Img);
   procedure Check_AscEnd is new Check
     (AscEnd, AscEnd_REQUIRED_BYTES_FOR_ACN_ENCODING, AscEnd_ACN_Decode, AscEnd_ACN_Encode, Img);
   procedure Check_AscSgnEn is new Check
     (AscSgnEn, AscSgnEn_REQUIRED_BYTES_FOR_ACN_ENCODING, AscSgnEn_ACN_Decode, AscSgnEn_ACN_Encode, Img);
   procedure Check_DetBcd is new Check
     (DetBcd, DetBcd_REQUIRED_BYTES_FOR_ACN_ENCODING, DetBcd_ACN_Decode, DetBcd_ACN_Encode, Img);
   procedure Check_DetAsc is new Check
     (DetAsc, DetAsc_REQUIRED_BYTES_FOR_ACN_ENCODING, DetAsc_ACN_Decode, DetAsc_ACN_Encode, Img);

begin
   while not End_Of_File loop
      declare
         Row    : constant String := Get_Line;
         Sep    : constant Natural := Index (Row, " ");
         Name   : constant String := Row (Row'First .. Sep - 1);
         Octets : constant String := Row (Sep + 1 .. Row'Last);
      begin
         Put (Row & " ");
         if Name = "BcdAll" then
            Check_BcdAll (Octets);
         elsif Name = "BcdLow" then
            Check_BcdLow (Octets);
         elsif Name = "BcdEnd" then
            Check_BcdEnd (Octets);
         elsif Name = "BcdEndLo" then
            Check_BcdEndLo (Octets);
         elsif Name = "AscAll" then
            Check_AscAll (Octets);
         elsif Name = "AscMore" then
            Check_AscMore (Octets);
         elsif Name = "AscLow" then
            Check_AscLow (Octets);
         elsif Name = "AscSgn" then
            Check_AscSgn (Octets);
         elsif Name = "AscSgnLo" then
            Check_AscSgnLo (Octets);
         elsif Name = "AscEnd" then
            Check_AscEnd (Octets);
         elsif Name = "AscSgnEn" then
            Check_AscSgnEn (Octets);
         elsif Name = "DetBcd" then
            Check_DetBcd (Octets);
         elsif Name = "DetAsc" then
            Check_DetAsc (Octets);
         else
            Put_Line ("unknown type");
         end if;
      end;
   end loop;
end Wire_Test;

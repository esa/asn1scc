--  acn-wire/066 in Ada: encodes and decodes the values of 066.asn1 and decodes the messages of 066_model.py, which
--  writes the rest of this procedure (run by v4Tests/scripts/runWireTests.sh). GRAMMAR stands for the package.
with Ada.Exceptions;
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with GRAMMAR; use GRAMMAR;
procedure Wire_Test is
   Digit : constant String := "0123456789ABCDEF";

   function Hex (S : Bitstream) return String is
      N : constant Natural := (S.Current_Bit_Pos + 7) / 8;
      R : String (1 .. 2 * N);
   begin
      for I in 1 .. N loop
         R (2 * I - 1) := Digit (Integer (S.Buffer (I)) / 16 + 1);
         R (2 * I)     := Digit (Integer (S.Buffer (I)) mod 16 + 1);
      end loop;
      return R;
   end Hex;

   generic
      type T is private;
      Name : String;
      Size : Positive;
      with procedure Encode (V : T; S : out Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : out T; S : in out Bitstream; R : out ASN1_RESULT);
      with function Equal (A, B : T) return Boolean;
   package Test is
      procedure Value (Value_Name : String; V : T);
      procedure Received (Octets : String);
   end Test;

   package body Test is
      procedure Value (Value_Name : String; V : T) is
         S   : Bitstream := BitStream_init (Size);
         R   : ASN1_RESULT;
         Val : T;
      begin
         Put (Name & " " & Value_Name & " ");
         Encode (V, S, R);
         if not R.Success then
            Put_Line ("not encoded:" & R.ErrorCode'Image);
            return;
         end if;
         Put (Hex (S));
         S.End_Bit_Pos := (S.Current_Bit_Pos + 7) / 8 * 8;
         S.Current_Bit_Pos := 0;
         Decode (Val, S, R);
         Put_Line (if not R.Success then " not decoded:" & R.ErrorCode'Image elsif Equal (V, Val) then " ok" else " another value");
      exception
         when E : others => Put_Line (Ada.Exceptions.Exception_Name (E));
      end Value;

      procedure Received (Octets : String) is
         --  the decoder takes a stream of the largest message: a longer one is cut
         N    : constant Natural := Integer'Min (Size, Octets'Length / 2);
         S, B : Bitstream := BitStream_init (Size);
         R    : ASN1_RESULT;
         Val  : T;
      begin
         Put (Name & " " & Octets & " ");
         for I in 1 .. N loop
            S.Buffer (I) := Asn1Byte'Value ("16#" & Octets (Octets'First + 2 * I - 2 .. Octets'First + 2 * I - 1) & "#");
         end loop;
         S.End_Bit_Pos := N * 8;
         Decode (Val, S, R);
         if not R.Success then
            Put_Line (if R.ErrorCode /= 0 then "fail" else "fail without a code");
         else
            Encode (Val, B, R);
            Put_Line (if R.Success then Hex (B) else "");
         end if;
      exception
         when E : others => Put_Line (Ada.Exceptions.Exception_Name (E));
      end Received;
   end Test;

--  Checks of 029.asn1 (run by v4Tests/scripts/runWireTests.sh; Issue 602): the rows of 029_wire_test.c
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with UPER_WIRE_REAL; use UPER_WIRE_REAL;

procedure wire_test is
   Long   : constant Boolean := Asn1Real'Digits >= 15;
   Low    : constant Integer := (if Long then -1074 else -149);
   Failed : Boolean := False;

   procedure Check (Name : String; OK : Boolean) is
   begin
      if not OK then
         Failed := True;
         Put_Line (Name & " FAILED");
      end if;
   end Check;

   procedure Fill (St : in out Bitstream; Hex : String) is
   begin
      for I in 1 .. Integer'Min (Hex'Length / 2, St.Size_In_Bytes) loop
         St.Buffer (I) := Asn1Byte'Value ("16#" & Hex (Hex'First + 2 * I - 2 .. Hex'First + 2 * I - 1) & "#");
      end loop;
   end Fill;

   procedure Row (Name : String; V : Asn1Real; D, F : String; Encoded : Boolean := True) is
      Hex : constant String := (if Long then D else F);
      St, Bytes : Bitstream := BitStream_init (R_REQUIRED_BYTES_FOR_ENCODING);
      Value : R := 5.0;
      Res : ASN1_RESULT;
   begin
      Fill (Bytes, Hex);
      if Encoded then
         R_Encode (V, St, Res);
         Check (Name & ": encoding", Res.Success and St.Current_Bit_Pos = Hex'Length * 4 and St.Buffer = Bytes.Buffer);
      end if;
      R_Decode (Value, Bytes, Res);
      Check (Name & ": decoding" & Value'Image, Res.Success and Value = V);
   end Row;

   procedure Refused (Hex : String) is
      St : Bitstream := BitStream_init (S_REQUIRED_BYTES_FOR_ENCODING);
      Value : S;
      Res : ASN1_RESULT;
   begin
      Fill (St, Hex);
      S_Decode (Value, St, Res);
      Check (Hex & ": accepted,", not Res.Success);
   end Refused;

   function P (E : Integer) return Asn1Real is (Asn1Real'Scaling (1.0, E));
   Tiny : constant Asn1Real := Asn1Real'Succ (0.0);
begin
   Row ("1.0", 1.0, "0980CC10000000000000", "0580E9800000");
   Row ("smallest number", Tiny, "0A81FB9A10000000000000", "0681FF54800000");
   Row ("-3 * smallest", -3.0 * Tiny, "0AC1FB9B18000000000000", "06C1FF55C00000");
   Row ("largest subnormal", Asn1Real'Pred (P (Low + Asn1Real'Machine_Mantissa - 1)), "0A81FBCD1FFFFFFFFFFFFE", "0681FF6AFFFFFE");
   Row ("smallest normal", P (Low + Asn1Real'Machine_Mantissa - 1), "0A81FBCE10000000000000", "0681FF6B800000");
   Row ("2 ** (-972) or 2 ** (-105)", P (if Long then -972 else -105), "0A81FC0010000000000000", "058080800000");
   Row ("-2 ** (-971) or -2 ** (-104)", -P (if Long then -971 else -104), "0AC1FC0110000000000000", "05C081800000");
   Row ("largest number", Asn1Real'Last, "0A8103CB1FFFFFFFFFFFFF", "058068FFFFFF");
   Row ("odd mantissa", Tiny, "0481FBCE01", "0481FF6B01", False);
   Row ("base 8", Tiny, "0491FE9A01", "0394CE01", False);
   Row ("base 16", Tiny, "04A9FEF301", "03ACDA01", False);
   Row ("3 octets of exponent", Tiny, "0582FFFBCE01", "0582FFFF6B01", False);
   Row ("factor 8, mantissa of full length", P (if Long then 66 else 34), "0A8C008000000000000000", "068C0080000000", False);
   Row ("mantissa 0", 0.0, "04817FFF00", "04817FFF00", False);
   Refused ("0D80000100000000000000000000");
   Refused ("FF05");
   Refused ("0340090907");
   Refused ("03B0010107");
   Refused ("0B800001020304050607080907");
   if Asn1UInt'Size = 32 then
      Refused ("0980CC1000000000000007");
   end if;
   Put_Line ("uper-wire/029 (Ada," & Integer'Image (Asn1Real'Size / 8) & "): " & (if Failed then "FAILED" else "passed"));
   if Failed then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end wire_test;

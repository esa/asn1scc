--  Checks of 018.asn1 / 018b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, cycle fe1): every module is a package,
--  so the constants keep their names; the values and the bits are those of 018_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with NAMES_A;
with NAMES_B;
procedure Wire_Test is

   procedure Check (Name : String; OK : Boolean) is
   begin
      if not OK then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   --  not static: the comparisons are not folded with a warning
   function I (V : Asn1Int) return Asn1Int is (V);
   function U (V : Asn1UInt) return Asn1UInt is (V);

   S  : adaasn1rtl.encoding.Bitstream (1);
   SX : adaasn1rtl.encoding.Bitstream (NAMES_A.Xa_REQUIRED_BYTES_FOR_ENCODING);
   R  : ASN1_RESULT;
begin
   Check ("NAMES_A.lim", I (NAMES_A.lim) = 3);
   Check ("NAMES_B.lim", I (NAMES_B.lim) = 7);
   Check ("NAMES_A.cap", I (NAMES_A.cap) = 1);
   Check ("NAMES_B.cap", I (NAMES_B.cap) = 6);
   Check ("NAMES_A.Sh_low", U (NAMES_A.Sh_low) = 1);
   Check ("NAMES_B.Sh_low", U (NAMES_B.Sh_low) = 4);
   Check ("NAMES_A.va", U (NAMES_A.va) = 1);
   Check ("NAMES_B.vb", U (NAMES_B.vb) = 4);
   Check ("NAMES_B.two", I (NAMES_B.two) = 2);
   Check ("Ka range", I (Asn1Int (NAMES_A.Ka'Last)) = 3);

   NAMES_A.Ka_Encode (3, S, R);
   Check ("Ka bits", R.Success and then S.Current_Bit_Pos = 2 and then S.Buffer (1) = 16#C0#);
   NAMES_B.Kb_Encode (7, S, R);
   Check ("Kb bits", R.Success and then S.Current_Bit_Pos = 3 and then S.Buffer (1) = 16#E0#);
   NAMES_A.Xa_Encode ((a => 5), SX, R);
   Check ("Xa bits", R.Success and then SX.Current_Bit_Pos = 4 and then SX.Buffer (1) = 16#50#);
   Ada.Text_IO.Put_Line ("uper-wire/018 (Ada) done");
end Wire_Test;

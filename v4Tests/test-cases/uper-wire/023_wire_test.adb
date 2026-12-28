--  Checks of 023.asn1 (run by v4Tests/scripts/runWireTests.sh; Issues 539, 540)
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with UPER_WIRE_HSTRING; use UPER_WIRE_HSTRING;

procedure wire_test is
   Failed : Boolean := False;

   procedure Check (Name : String; OK : Boolean) is
   begin
      if not OK then
         Failed := True;
         Put_Line (Name & " FAILED");
      end if;
   end Check;

   S : constant Set := (Length => 12, Data => (1 => 1, 3 => 1, 6 => 1, 8 .. 12 => 1, others => 0));
begin
   Check ("odd", odd.Length = 12 and odd.Data (9 .. 12) = Bits_array'(others => 1) (9 .. 12) and odd.Data (1 .. 8) = even.Data (1 .. 8));
   Check ("split", Bits_Equal (split, odd));
   Check ("one", one.Length = 4 and one.Data (1) = 1);
   Check ("fixed", (for all I in fixed.Data'Range => fixed.Data (I) = odd.Data (I)));
   Check ("octets", octets.Length = 2 and octets.Data (1) = 16#A5# and octets.Data (2) = 16#F0#);
   Check ("octBin", Octs_Equal (octBin, octets));
   Check ("Set, 12 bits", Set_IsConstraintValid (S).Success);
   Check ("deep", deep.u.u.u);
   Put_Line ("uper-wire/023 (Ada): " & (if Failed then "FAILED" else "passed"));
   if Failed then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end wire_test;

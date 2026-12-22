--  Checks of 020.asn1 / 020b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh): the DEFAULT values.
with Ada.Command_Line;
with Ada.Text_IO;
with VALS_A;
with VALS_B; use VALS_B;
procedure Wire_Test is

   procedure Check (Name : String; Value, Expected : Color) is
   begin
      if Value /= Expected then
         Ada.Text_IO.Put_Line ("FAILED: " & Name & " " & Color'Image (Value));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

begin
   Check ("Xm", VALS_A.Xm_Init.c, Color_blue);
   Check ("Xk", VALS_A.Xk_Init.c, green);
   Check ("Xi", VALS_A.Xi_Init.c, Color_blue);
   Check ("Xp", VALS_A.Xp_Init.c, green);
   Ada.Text_IO.Put_Line ("uper-wire/020 (Ada) done");
end Wire_Test;

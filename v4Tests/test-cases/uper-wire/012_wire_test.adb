--  Issue 256 (cycle i256 round 3): -slim init values judged as the declared typedef stores them (012.acn: RS32Top and
--  RS32 Standard.Float, RS64 Standard.Long_Float, on every board) and a string candidate without a trigraph.
with Ada.Text_IO;
with Ada.Command_Line;
with adaasn1rtl; use adaasn1rtl;
with slim_init; use slim_init;
procedure Wire_Test is
   Failed : Boolean := False;

   procedure Pin (Name : String; Ok : Boolean) is
   begin
      if not Ok then
         Ada.Text_IO.Put_Line ("FAILED " & Name & ": unexpected init value");
         Failed := True;
      end if;
   end Pin;

   procedure Valid (Name : String; R : ASN1_RESULT) is
   begin
      if not R.Success then
         Ada.Text_IO.Put_Line ("FAILED " & Name & ": init value rejected (error" & Integer'Image (R.ErrorCode) & ")");
         Failed := True;
      end if;
   end Valid;
begin
   --  no Float lies above Float'Last: master's 0.0 (before round 3 a Long_Float above Float'Last was printed)
   declare V : constant RS32Top := RS32Top_Init; begin
      Pin ("RS32Top", V = 0.0 and not RS32Top_IsConstraintValid (V).Success); end;
   --  Float value and Float literals: 0.7 is the bound itself
   declare V : constant RS32 := RS32_Init; begin
      Valid ("RS32", RS32_IsConstraintValid (V)); Pin ("RS32", V = 0.7); end;
   --  Long_Float also on msp430: the next double below -1.0E37
   declare V : constant RS64 := RS64_Init; begin
      Valid ("RS64", RS64_IsConstraintValid (V)); Pin ("RS64", V = -1.0000000000000000719E+037); end;
   declare V : constant RPlain := RPlain_Init; begin
      Valid ("RPlain", RPlain_IsConstraintValid (V)); Pin ("RPlain", V = 6.9999999999999995559E-001); end;
   declare V : constant Tri := Tri_Init; begin
      Valid ("Tri", Tri_IsConstraintValid (V)); Pin ("Tri", V (1 .. 3) = "?/?"); end;

   if Failed then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Ada.Text_IO.Put_Line ("uper-wire 012 (Ada): all init values valid and pinned");
   end if;
end Wire_Test;

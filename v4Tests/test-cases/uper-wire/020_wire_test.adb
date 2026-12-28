--  Checks of 020.asn1 / 020b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh): the DEFAULT of a message without the component.
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with VALS_A; use VALS_A;
with VALS_B; use VALS_B;
procedure Wire_Test is

   procedure Check (Name : String; R : ASN1_RESULT; Value, Expected : Color) is
   begin
      if not R.Success or else Value /= Expected then
         Ada.Text_IO.Put_Line ("FAILED: " & Name & " " & Color'Image (Value));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   SM : adaasn1rtl.encoding.Bitstream (Xm_REQUIRED_BYTES_FOR_ENCODING);
   SK : adaasn1rtl.encoding.Bitstream (Xk_REQUIRED_BYTES_FOR_ENCODING);
   SI : adaasn1rtl.encoding.Bitstream (Xi_REQUIRED_BYTES_FOR_ENCODING);
   SP : adaasn1rtl.encoding.Bitstream (Xp_REQUIRED_BYTES_FOR_ENCODING);
   VM : Xm;
   VK : Xk;
   VI : Xi;
   VP : Xp;
   R  : ASN1_RESULT;
begin
   SM.Buffer := (others => 0);
   SK.Buffer := (others => 0);
   SI.Buffer := (others => 0);
   SP.Buffer := (others => 0);
   Xm_Decode (VM, SM, R);
   Check ("Xm", R, VM.c, Color_blue);
   Xk_Decode (VK, SK, R);
   Check ("Xk", R, VK.c, green);
   Xi_Decode (VI, SI, R);
   Check ("Xi", R, VI.c, Color_blue);
   Xp_Decode (VP, SP, R);
   Check ("Xp", R, VP.c, green);
   Ada.Text_IO.Put_Line ("uper-wire/020 (Ada) done");
end Wire_Test;

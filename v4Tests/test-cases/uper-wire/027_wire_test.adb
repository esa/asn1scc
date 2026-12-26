--  Checks of 027.asn1 / 027b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh): the same bytes and DEFAULT values as in C.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_64; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with VARG_A; use VARG_A;
with VARG_B; use VARG_B;
procedure Wire_Test is

   procedure Check (Name : String; Ok : Boolean) is
   begin
      if not Ok then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   SA : adaasn1rtl.encoding.Bitstream (Ra_REQUIRED_BYTES_FOR_ENCODING);
   SB : adaasn1rtl.encoding.Bitstream (Rb_REQUIRED_BYTES_FOR_ENCODING);
   SC : adaasn1rtl.encoding.Bitstream (Rc_REQUIRED_BYTES_FOR_ENCODING);
   SE : adaasn1rtl.encoding.Bitstream (De_REQUIRED_BYTES_FOR_ENCODING);
   SF : adaasn1rtl.encoding.Bitstream (Df_REQUIRED_BYTES_FOR_ENCODING);
   SG : adaasn1rtl.encoding.Bitstream (Dg_REQUIRED_BYTES_FOR_ENCODING);
   SK : adaasn1rtl.encoding.Bitstream (Dk_REQUIRED_BYTES_FOR_ENCODING);
   SN : adaasn1rtl.encoding.Bitstream (Dn_REQUIRED_BYTES_FOR_ENCODING);
   SI : adaasn1rtl.encoding.Bitstream (Di_REQUIRED_BYTES_FOR_ENCODING);
   SD : adaasn1rtl.encoding.Bitstream (Dc_REQUIRED_BYTES_FOR_ENCODING);
   VA : Ra := Ra_Init;
   VB : Rb := Rb_Init;
   VC : Rc := Rc_Init;
   VE : De;
   VF : Df;
   VG : Dg;
   VK : Dk;
   VN : Dn;
   VI : Di;
   VD : Dc;
   R  : ASN1_RESULT;
begin
   VA.a := 9;
   VA.b.Length := 2;
   VA.b.Data (1 .. 2) := (1, 2);
   Ra_Encode (VA, SA, R);
   Check ("Ra", R.Success and then SA.Current_Bit_Pos = 24 and then SA.Buffer (1 .. 3) = (16#92#, 1, 2));
   VB.r.a := 9;
   VB.r.b.Length := 2;
   VB.r.b.Data (1 .. 2) := (1, 2);
   Rb_Encode (VB, SB, R);
   Check ("Rb", R.Success and then SB.Current_Bit_Pos = 24 and then SB.Buffer (1 .. 3) = (16#92#, 1, 2));
   VC.r.a := 5;
   VC.r.b.Length := 1;
   VC.r.b.Data (1) := 16#FF#;
   Rc_Encode (VC, SC, R);
   Check ("Rc", R.Success and then SC.Current_Bit_Pos = 14 and then SC.Buffer (1 .. 2) = (16#A7#, 16#FC#));
   SE.Buffer := (1 => 16#40#, others => 0);
   De_Decode (VE, SE, R);
   Check ("De", R.Success and then VE.x and then VE.d = aa);
   SF.Buffer := (1 => 16#40#, others => 0);
   Df_Decode (VF, SF, R);
   Check ("Df", R.Success and then VF.x and then VF.d.Data = (0, 1, 0, 0, 0, 0, 0, 0));
   SG.Buffer := (1 => 16#40#, others => 0);
   Dg_Decode (VG, SG, R);
   Check ("Dg", R.Success and then VG.x and then VG.d.Data = (0, 0, 1, 0, 0, 0, 0, 0));
   SK.Buffer := (1 => 16#40#, others => 0);
   Dk_Decode (VK, SK, R);
   Check ("Dk", R.Success and then VK.x and then VK.d.Data = (0, 1, 0, 0, 0, 0, 0, 0));
   SN.Buffer := (1 => 16#40#, others => 0);
   Dn_Decode (VN, SN, R);
   Check ("Dn", R.Success and then VN.x and then VN.d.f.Data = (0, 0, 1, 0, 0, 0, 0, 0)
          and then VN.d.c.k.Data = (0, 0, 1, 0, 0, 0, 0, 0) and then VN.d.l.Data (1).Data = (0, 0, 1, 0, 0, 0, 0, 0));
   SI.Buffer := (1 => 16#40#, others => 0);
   Di_Decode (VI, SI, R);
   Check ("Di", R.Success and then VI.x and then VI.d.f.Data = (0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0));
   SD.Buffer := (1 => 16#40#, others => 0);
   Dc_Decode (VD, SD, R);
   Check ("Dc", R.Success and then VD.x and then VD.d.x = 10 and then VD.d.y = 7);
   Check ("Rd", Rd_REQUIRED_BITS_FOR_ENCODING = 3 + 3 + 48);
   Check ("Rp", Rp_REQUIRED_BITS_FOR_ENCODING = 3 + 2);
   Ada.Text_IO.Put_Line ("uper-wire/027 (Ada) done");
end Wire_Test;

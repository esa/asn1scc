--  Checks of 024.asn1 / 024b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh): the last value of each range and a DEFAULT.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_64;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with NUMS_A; use NUMS_A;
procedure Wire_Test is

   procedure Check (Name : String; Value, Expected : Asn1UInt) is
   begin
      if Value /= Expected then
         Ada.Text_IO.Put_Line ("FAILED: " & Name & Asn1UInt'Image (Value));
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   SD : adaasn1rtl.encoding.Bitstream (Xd_REQUIRED_BYTES_FOR_ENCODING);
   VD : Xd;
   R  : ASN1_RESULT;
begin
   SD.Buffer := (others => 0);
   Xd_Decode (VD, SD, R);
   Check ("Xd", (if R.Success then VD.a else 0), 10);
   Check ("v", v, 10);
   Check ("Xr", Asn1UInt (Xr_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Xo", Asn1UInt (Xo_REQUIRED_BITS_FOR_ENCODING), 1);
   Check ("Xi", Asn1UInt (Xi_REQUIRED_BITS_FOR_ENCODING), 3);
   Check ("Xc", Asn1UInt (Xc_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Xs", Asn1UInt (Xs_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Xb", Asn1UInt (Xb_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Xl", Asn1UInt (Xl_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Yp", Asn1UInt (Yp_REQUIRED_BITS_FOR_ENCODING), 3);
   Check ("Yn", Asn1UInt (Yn_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Yi", Asn1UInt (Yi_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Ys", Asn1UInt (Ys_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Yw", Asn1UInt (Yw_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Yg", Asn1UInt (Yg_REQUIRED_BITS_FOR_ENCODING), 3);
   Check ("Yo", Asn1UInt (Yo_REQUIRED_BITS_FOR_ENCODING), 3);
   Check ("Yt", Asn1UInt (Yt_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Yu", Asn1UInt (Yu_REQUIRED_BITS_FOR_ENCODING), 3);
   Check ("Xy", Asn1UInt (Xy_REQUIRED_BITS_FOR_ENCODING), 4);
   Check ("Xn", Asn1UInt (Xn_REQUIRED_BITS_FOR_ENCODING), 4);
   Ada.Text_IO.Put_Line ("uper-wire/024 (Ada) done");
end Wire_Test;

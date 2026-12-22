--  Checks of 019.asn1 / 019b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh): the ranges of the types and some of the
--  bits of 019_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with ARGS_A; use ARGS_A;
with NEW_A;
procedure Wire_Test is

   procedure Fail (Text : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Text);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   procedure Check (Name : String; R : ASN1_RESULT; S : adaasn1rtl.encoding.Bitstream; Bits : Natural; B0 : Asn1Byte) is
   begin
      if not R.Success or else S.Current_Bit_Pos /= Bits or else S.Buffer (1) /= B0 then
         Fail (Name & Integer'Image (S.Current_Bit_Pos) & Asn1Byte'Image (S.Buffer (1)));
      end if;
   end Check;

   VB : constant Xb := (a => 3, b => 5);
   VC : constant Xc := (i => (a => 6, b => (Length => 0, Data => (others => 0))), c => 6);
   VE : constant Xe := (e => six);
   VK : constant Xk := (i => (p => 3));
   VY : constant NEW_A.Ya := (i => (a => 6), j => (p => 6), l => (p => (p => 6)));
   SB : adaasn1rtl.encoding.Bitstream (Xb_REQUIRED_BYTES_FOR_ENCODING);
   SC : adaasn1rtl.encoding.Bitstream (Xc_REQUIRED_BYTES_FOR_ENCODING);
   SE : adaasn1rtl.encoding.Bitstream (Xe_REQUIRED_BYTES_FOR_ENCODING);
   SK : adaasn1rtl.encoding.Bitstream (Xk_REQUIRED_BYTES_FOR_ENCODING);
   SY : adaasn1rtl.encoding.Bitstream (NEW_A.Ya_REQUIRED_BYTES_FOR_ENCODING);
   SG : adaasn1rtl.encoding.Bitstream (Xg_REQUIRED_BYTES_FOR_ENCODING);
   SO : adaasn1rtl.encoding.Bitstream (Xo_REQUIRED_BYTES_FOR_ENCODING);
   VG : Xg;
   VO : Xo;
   R  : ASN1_RESULT;
begin
   --  messages without the component: the DEFAULT
   SG.Buffer := (others => 0);
   Xg_Decode (VG, SG, R);
   if not R.Success or else (for some I in VG.b.Data'Range => VG.b.Data (I) /= (if I = 7 then 1 else 0)) then
      Fail ("Xg");
   end if;
   SO.Buffer := (others => 0);
   Xo_Decode (VO, SO, R);
   if not R.Success or else VO.o.Length /= 2 or else VO.o.values (1) /= 1 or else VO.o.values (2) /= 7 then
      Fail ("Xo");
   end if;
   Xb_Encode (VB, SB, R);
   Check ("Xb", R, SB, 5, 16#E8#);
   Xc_Encode (VC, SC, R);
   Check ("Xc", R, SC, 9, 16#C3#);
   Xe_Encode (VE, SE, R);
   Check ("Xe", R, SE, 1, 16#80#);
   Xk_Encode (VK, SK, R);
   Check ("Xk", R, SK, 2, 16#C0#);
   NEW_A.Ya_Encode (VY, SY, R);
   Check ("Ya", R, SY, 9, 16#DB#);
   if Xf_l_length_index'Last /= 4 then
      Fail ("Xf");
   end if;
   Ada.Text_IO.Put_Line ("uper-wire/019 (Ada) done");
end Wire_Test;

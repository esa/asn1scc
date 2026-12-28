--  Checks of 054.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, cycle fe1): the bytes of 054_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_mapped_type; use acn_wire_mapped_type;
procedure Wire_Test is

   procedure Check (Name : String; OK : Boolean) is
   begin
      if not OK then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   Expected : constant OctetBuffer (1 .. 9) :=
     (16#05#, 16#00#, 16#06#, 16#00#, 16#07#, 16#08#, 16#04#, 16#AA#, 16#BB#);
   V  : constant S :=
     (a => 3, l => (Data => (4, 5)), b => 6,
      o => (Length => 2, Data => (1 => 16#AA#, 2 => 16#BB#, others => 0)));
   D  : S;
   L  : Len;
   BS : adaasn1rtl.encoding.Bitstream (S_REQUIRED_BYTES_FOR_ACN_ENCODING);
   BL : adaasn1rtl.encoding.Bitstream (Len_REQUIRED_BYTES_FOR_ACN_ENCODING);
   R  : ASN1_RESULT;
begin
   S_ACN_Encode (V, BS, R);
   Check ("S encode", R.Success and then BS.Current_Bit_Pos = 72 and then BS.Buffer (1 .. 9) = Expected);
   BS.Current_Bit_Pos := 0;
   S_ACN_Decode (D, BS, R);
   Check ("S decode", R.Success and then S_Equal (V, D));
   --  the type on its own: 4 bits, not mapped
   Len_ACN_Encode (5, BL, R);
   Check ("Len encode", R.Success and then BL.Current_Bit_Pos = 4 and then BL.Buffer (1) = 16#50#);
   BL.Current_Bit_Pos := 0;
   Len_ACN_Decode (L, BL, R);
   Check ("Len decode", R.Success and then L = 5);
   Ada.Text_IO.Put_Line ("acn-wire/054 (Ada) done");
end Wire_Test;

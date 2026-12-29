--  Checks of 030.asn1 / 030.acn in Ada (run by v4Tests/scripts/runWireTests.sh): the same bytes as in C.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with VALUE_SIZE; use VALUE_SIZE;
procedure Wire_Test is

   procedure Check (Name : String; Ok : Boolean) is
   begin
      if not Ok then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   SU : adaasn1rtl.encoding.Bitstream (Msg_REQUIRED_BYTES_FOR_ENCODING);
   SA : adaasn1rtl.encoding.Bitstream (Msg_REQUIRED_BYTES_FOR_ACN_ENCODING);
   SH : adaasn1rtl.encoding.Bitstream (Hdr_REQUIRED_BYTES_FOR_ACN_ENCODING);
   V  : Msg := Msg_Init;
   D  : Msg;
   SG : adaasn1rtl.encoding.Bitstream (Hbg_REQUIRED_BYTES_FOR_ACN_ENCODING);
   H  : Hdr;
   G  : Hbg;
   R  : ASN1_RESULT;
begin
   V.one.Length := 2;
   V.one.Data (1 .. 2) := (1, 2);
   V.two.Length := 1;
   V.two.Data (1) := 1;
   V.bts.Length := 3;
   V.bts.Data (1 .. 3) := (1, 0, 1);
   V.str := "ab" & (1 .. 4 => ASCII.NUL);
   V.num := "45" & (1 .. 4 => ASCII.NUL);
   V.chr := "abc" & (1 .. 3 => ASCII.NUL);
   V.tmp.o.Length := 2;
   V.tmp.o.Data (1 .. 2) := (1, 2);
   V.fix.Data := (1, 2);
   V.exc.Length := 1;
   V.exc.Data (1) := 7;
   Msg_Encode (V, SU, R);
   Check ("uPER encode", R.Success and then (SU.Current_Bit_Pos + 7) / 8 = 15 and then SU.Buffer (1 .. 15) =
     (16#20#, 16#20#, 16#40#, 16#05#, 16#53#, 16#87#, 16#11#, 16#56#, 16#43#, 16#10#, 16#10#, 16#20#, 16#10#, 16#20#, 16#0E#));
   Msg_Decode (D, SU, R);
   Check ("uPER decode", R.Success and then Msg_Equal (D, V));
   Msg_ACN_Encode (V, SA, R);
   Check ("ACN encode", R.Success and then (SA.Current_Bit_Pos + 7) / 8 = 14 and then SA.Buffer (1 .. 14) =
     (16#01#, 16#02#, 16#00#, 16#D3#, 16#87#, 16#11#, 16#56#, 16#43#, 16#00#, 16#81#, 16#00#, 16#81#, 16#00#, 16#70#));
   Msg_ACN_Decode (D, SA, R);
   Check ("ACN decode", R.Success and then Msg_Equal (D, V));
   SH.Buffer := (16#38#, 16#71#, 16#40#);
   Hdr_ACN_Decode (H, SH, R);
   Check ("ACN field of 2 characters", R.Success and then H.c.kind = x_PRESENT and then H.c.x);
   SH.Buffer := (16#58#, 16#71#, 16#63#);
   Hdr_ACN_Decode (H, SH, R);
   Check ("ACN field of 3 characters", not R.Success and then R.ErrorCode /= 0 and then SH.Current_Bit_Pos = 3);
   SG.Buffer := (1 => 2, 2 => 16#C3#, 3 => 16#8A#, others => 0);
   Hbg_ACN_Decode (G, SG, R);
   Check ("ACN field of 70000, 2 characters", R.Success and then G.c.kind = z_PRESENT and then G.c.z);
   SG.Buffer (1) := 3;
   Hbg_ACN_Decode (G, SG, R);
   Check ("ACN field of 70000, 3 characters", not R.Success and then R.ErrorCode /= 0 and then SG.Current_Bit_Pos = 8);
   Ada.Text_IO.Put_Line ("uper-wire 030 Ada: done");
end Wire_Test;

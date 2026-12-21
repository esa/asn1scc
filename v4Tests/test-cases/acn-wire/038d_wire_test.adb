--  Issue 402 (see 038d.asn1; run by v4Tests/scripts/runWireTests.sh at word size 8 only: plain, -gnata, -slim, legacy
--  and --acn-v2): the rows of 038d_wire_test.c. T5: b [present-when (i1 + i2 > 0)], i1, i2 INTEGER (-2e9 .. 2e9): the
--  sum passes 2^31 (-slim Integer_32 operands are converted to Asn1Int). At word size 4 the grammar is rejected (cycle
--  pw2), so T5 left 038, which also runs on the msp430 board.
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with PWSUM; use PWSUM;
procedure Wire_Test is
   use type adaasn1rtl.Asn1Byte;
   use type adaasn1rtl.BIT;
   type Bytes is array (Positive range <>) of adaasn1rtl.Asn1Byte;
   No_Bytes : constant Bytes (1 .. 0) := (others => 0);

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the outcome of an encoding: Exp_Err = 0: success with the bytes B; else that error code; the encoder at Exp_Bit
   procedure Check_Encode (Name : String; R : adaasn1rtl.ASN1_RESULT; S : adaasn1rtl.encoding.Bitstream;
                           Exp_Err : Integer; Exp_Bit : Natural; B : Bytes) is
   begin
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         for I in B'Range loop
            if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
               Fail (Name & ": encoded byte" & Integer'Image (I));
            end if;
         end loop;
      end if;
   end Check_Encode;

   procedure Fill (S : in out adaasn1rtl.encoding.Bitstream; B : Bytes) is
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
   end Fill;

   function Bit (Present : Boolean) return adaasn1rtl.bit is (if Present then 1 else 0);

   --  T5: b [present-when (i1 + i2 > 0)], i1, i2 INTEGER (-2e9 .. 2e9): the sum passes 2^31 (-slim Integer_32
   --  operands are converted to Asn1Int); rows only where Asn1Int has 64 bits
   procedure Enc_T5 (Name : String; I1, I2 : Integer; Present : Boolean; Exp_Err : Integer; Exp_Bit : Natural;
                     B : Bytes) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T5_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T5 := T5_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      V.i1 := T5_i1 (I1);
      V.i2 := T5_i2 (I2);
      V.b := 9;
      V.Exist.b := Bit (Present);
      T5_ACN_Encode_aux (V, S, R);
      Check_Encode (Name, R, S, Exp_Err, Exp_Bit, B);
   exception
      when others => Fail (Name & ": exception");
   end Enc_T5;

   procedure Dec_T5 (Name : String; B : Bytes; I1, I2 : Integer; Present : Boolean; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T5_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T5 := T5_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      Fill (S, B);
      T5_ACN_Decode_aux (V, S, R);
      if not R.Success or else Integer (V.i1) /= I1 or else Integer (V.i2) /= I2
        or else V.Exist.b /= Bit (Present) or else (Present and then Integer (V.b) /= 9) or else S.Current_Bit_Pos /= Exp_Bit
      then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " present" &
               adaasn1rtl.bit'Image (V.Exist.b) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Dec_T5;

begin
   Enc_T5 ("T5 2e9 2e9 present", 2000000000, 2000000000, True, 0, 72,
           (16#77#, 16#35#, 16#94#, 16#00#, 16#77#, 16#35#, 16#94#, 16#00#, 16#09#));
   Enc_T5 ("T5 2e9 -2e9 absent", 2000000000, -2000000000, False, 0, 64,
           (16#77#, 16#35#, 16#94#, 16#00#, 16#88#, 16#CA#, 16#6C#, 16#00#));
   Enc_T5 ("T5 2e9 2e9 absent", 2000000000, 2000000000, False, ERR_ACN_ENCODE_T5_B_PRESENT_WHEN_EXP_FAILED, 64,
           No_Bytes);
   Dec_T5 ("T5 dec 2e9 2e9", (16#77#, 16#35#, 16#94#, 16#00#, 16#77#, 16#35#, 16#94#, 16#00#, 16#09#),
           2000000000, 2000000000, True, 72);
end Wire_Test;

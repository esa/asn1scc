--  Present-when expressions on unsigned INTEGER fields are evaluated in the signed integer type (Issue 402; Issue 416:
--  a unary minus operand of '+'; run by v4Tests/scripts/runWireTests.sh, plain, -gnata, -slim and the msp430 board
--  (-wordSize 4), legacy and --acn-v2): the rows of 038_wire_test.c. b [present-when (int1 - 3 > 2)] is absent for
--  int1 = 1, 2 and 5, present for 6; T4 / T5: sums that pass 2^31 (see 038.asn1). A value whose presence disagrees
--  with the expression is rejected with the PRESENT_WHEN_EXP_FAILED code (the encoder still writes b when it is
--  present). The values are given as Integer and converted, so the same source builds against the -slim field types
--  (Unsigned_8, Integer_8) and the msp430 board.
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with PWSIGNED; use PWSIGNED;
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

   --  T1: b [present-when (int1 - 3 > 2)]
   procedure Enc_T1 (Name : String; Int1 : Integer; Present : Boolean; Exp_Err : Integer; Exp_Bit : Natural; B : Bytes) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T1_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T1 := T1_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      V.int1 := T1_int1 (Int1);
      V.b := 9;
      V.Exist.b := Bit (Present);
      T1_ACN_Encode_aux (V, S, R);
      Check_Encode (Name, R, S, Exp_Err, Exp_Bit, B);
   exception
      when others => Fail (Name & ": exception");
   end Enc_T1;

   procedure Dec_T1 (Name : String; B : Bytes; Int1 : Integer; Present : Boolean; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T1_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T1 := T1_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      Fill (S, B);
      T1_ACN_Decode_aux (V, S, R);
      if not R.Success or else Integer (V.int1) /= Int1 or else V.Exist.b /= Bit (Present)
        or else (Present and then Integer (V.b) /= 9) or else S.Current_Bit_Pos /= Exp_Bit
      then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " present" &
               adaasn1rtl.bit'Image (V.Exist.b) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Dec_T1;

   --  T2: b [present-when (int1 == int2)], int1 unsigned, int2 signed
   procedure Enc_T2 (Name : String; Int1, Int2 : Integer; Present : Boolean; Exp_Err : Integer; Exp_Bit : Natural;
                     B : Bytes) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T2_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T2 := T2_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      V.int1 := T2_int1 (Int1);
      V.int2 := T2_int2 (Int2);
      V.b := 9;
      V.Exist.b := Bit (Present);
      T2_ACN_Encode_aux (V, S, R);
      Check_Encode (Name, R, S, Exp_Err, Exp_Bit, B);
   exception
      when others => Fail (Name & ": exception");
   end Enc_T2;

   procedure Dec_T2 (Name : String; B : Bytes; Int1, Int2 : Integer; Present : Boolean; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T2_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T2 := T2_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      Fill (S, B);
      T2_ACN_Decode_aux (V, S, R);
      if not R.Success or else Integer (V.int1) /= Int1 or else Integer (V.int2) /= Int2
        or else V.Exist.b /= Bit (Present) or else (Present and then Integer (V.b) /= 9) or else S.Current_Bit_Pos /= Exp_Bit
      then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " present" &
               adaasn1rtl.bit'Image (V.Exist.b) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Dec_T2;

   --  T3: b [present-when (int1 + -3 > 2)]
   procedure Enc_T3 (Name : String; Int1 : Integer; Present : Boolean; Exp_Err : Integer; Exp_Bit : Natural; B : Bytes) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T3_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T3 := T3_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      V.int1 := T3_int1 (Int1);
      V.b := 9;
      V.Exist.b := Bit (Present);
      T3_ACN_Encode_aux (V, S, R);
      Check_Encode (Name, R, S, Exp_Err, Exp_Bit, B);
   exception
      when others => Fail (Name & ": exception");
   end Enc_T3;

   procedure Dec_T3 (Name : String; B : Bytes; Int1 : Integer; Present : Boolean; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T3_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T3 := T3_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      Fill (S, B);
      T3_ACN_Decode_aux (V, S, R);
      if not R.Success or else Integer (V.int1) /= Int1 or else V.Exist.b /= Bit (Present)
        or else (Present and then Integer (V.b) /= 9) or else S.Current_Bit_Pos /= Exp_Bit
      then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " present" &
               adaasn1rtl.bit'Image (V.Exist.b) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Dec_T3;

   --  T4: b [present-when (u + w > 5)], u, w INTEGER (0 .. 2^31 - 1): at word size 4 (msp430) the expression keeps
   --  the unsigned type (the sum passes the signed maximum)
   procedure Enc_T4 (Name : String; U, W : Integer; Present : Boolean; Exp_Err : Integer; Exp_Bit : Natural;
                     B : Bytes) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T4_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T4 := T4_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      V.u := T4_u (U);
      V.w := T4_w (W);
      V.b := 9;
      V.Exist.b := Bit (Present);
      T4_ACN_Encode_aux (V, S, R);
      Check_Encode (Name, R, S, Exp_Err, Exp_Bit, B);
   exception
      when others => Fail (Name & ": exception");
   end Enc_T4;

   procedure Dec_T4 (Name : String; B : Bytes; U, W : Integer; Present : Boolean; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (T4_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : T4 := T4_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      Fill (S, B);
      T4_ACN_Decode_aux (V, S, R);
      if not R.Success or else Integer (V.u) /= U or else Integer (V.w) /= W
        or else V.Exist.b /= Bit (Present) or else (Present and then Integer (V.b) /= 9) or else S.Current_Bit_Pos /= Exp_Bit
      then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " present" &
               adaasn1rtl.bit'Image (V.Exist.b) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Dec_T4;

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
   Enc_T1 ("T1 1 absent", 1, False, 0, 8, (1 => 16#01#));
   Enc_T1 ("T1 2 absent", 2, False, 0, 8, (1 => 16#02#));
   Enc_T1 ("T1 5 absent", 5, False, 0, 8, (1 => 16#05#));
   Enc_T1 ("T1 6 present", 6, True, 0, 16, (16#06#, 16#09#));
   Enc_T1 ("T1 1 present", 1, True, ERR_ACN_ENCODE_T1_B_PRESENT_WHEN_EXP_FAILED, 16, No_Bytes);
   Enc_T1 ("T1 6 absent", 6, False, ERR_ACN_ENCODE_T1_B_PRESENT_WHEN_EXP_FAILED, 8, No_Bytes);
   Dec_T1 ("T1 dec 01", (16#01#, 16#09#), 1, False, 8);
   Dec_T1 ("T1 dec 02", (16#02#, 16#09#), 2, False, 8);
   Dec_T1 ("T1 dec 06 09", (16#06#, 16#09#), 6, True, 16);

   Enc_T2 ("T2 3 3 present", 3, 3, True, 0, 24, (16#03#, 16#03#, 16#09#));
   Enc_T2 ("T2 0 0 present", 0, 0, True, 0, 24, (16#00#, 16#00#, 16#09#));
   Enc_T2 ("T2 3 -3 absent", 3, -3, False, 0, 16, (16#03#, 16#FD#));
   Enc_T2 ("T2 3 3 absent", 3, 3, False, ERR_ACN_ENCODE_T2_B_PRESENT_WHEN_EXP_FAILED, 16, No_Bytes);
   Enc_T2 ("T2 3 -3 present", 3, -3, True, ERR_ACN_ENCODE_T2_B_PRESENT_WHEN_EXP_FAILED, 24, No_Bytes);
   Dec_T2 ("T2 dec 03 FD", (16#03#, 16#FD#, 16#09#), 3, -3, False, 16);
   Dec_T2 ("T2 dec 03 03 09", (16#03#, 16#03#, 16#09#), 3, 3, True, 24);

   Enc_T3 ("T3 1 absent", 1, False, 0, 8, (1 => 16#01#));
   Enc_T3 ("T3 6 present", 6, True, 0, 16, (16#06#, 16#09#));
   Enc_T3 ("T3 1 present", 1, True, ERR_ACN_ENCODE_T3_B_PRESENT_WHEN_EXP_FAILED, 16, No_Bytes);
   Dec_T3 ("T3 dec 01", (16#01#, 16#09#), 1, False, 8);
   Dec_T3 ("T3 dec 06 09", (16#06#, 16#09#), 6, True, 16);

   Enc_T4 ("T4 max 1 present", 2147483647, 1, True, 0, 72,
           (16#7F#, 16#FF#, 16#FF#, 16#FF#, 16#00#, 16#00#, 16#00#, 16#01#, 16#09#));
   Enc_T4 ("T4 0 5 absent", 0, 5, False, 0, 64, (16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#05#));
   Enc_T4 ("T4 max 1 absent", 2147483647, 1, False, ERR_ACN_ENCODE_T4_B_PRESENT_WHEN_EXP_FAILED, 64, No_Bytes);
   Dec_T4 ("T4 dec max 1", (16#7F#, 16#FF#, 16#FF#, 16#FF#, 16#00#, 16#00#, 16#00#, 16#01#, 16#09#),
           2147483647, 1, True, 72);
   Dec_T4 ("T4 dec 0 5", (16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#05#, 16#09#), 0, 5, False, 64);

   if adaasn1rtl.Asn1Int'Size = 64 then
      Enc_T5 ("T5 2e9 2e9 present", 2000000000, 2000000000, True, 0, 72,
              (16#77#, 16#35#, 16#94#, 16#00#, 16#77#, 16#35#, 16#94#, 16#00#, 16#09#));
      Enc_T5 ("T5 2e9 -2e9 absent", 2000000000, -2000000000, False, 0, 64,
              (16#77#, 16#35#, 16#94#, 16#00#, 16#88#, 16#CA#, 16#6C#, 16#00#));
      Enc_T5 ("T5 2e9 2e9 absent", 2000000000, 2000000000, False, ERR_ACN_ENCODE_T5_B_PRESENT_WHEN_EXP_FAILED, 64,
              No_Bytes);
      Dec_T5 ("T5 dec 2e9 2e9", (16#77#, 16#35#, 16#94#, 16#00#, 16#77#, 16#35#, 16#94#, 16#00#, 16#09#),
              2000000000, 2000000000, True, 72);
   end if;
end Wire_Test;

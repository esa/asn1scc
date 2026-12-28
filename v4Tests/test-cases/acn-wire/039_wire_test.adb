--  Issue 440 (cycle s3; run by v4Tests/scripts/runWireTests.sh, plain and -gnata, legacy and --acn-v2): the rows of
--  039_wire_test.c that fit a whole Ada stream (no truncated streams). A null-terminated list that holds its maximum
--  number of items must be followed by its termination pattern: rejected with the type's error code at the end of
--  the last item (the pattern is looked at, not consumed). With fewer items than a fixed size Ada stops before the
--  pattern (C after it).
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with NULLTERM; use NULLTERM;
procedure Wire_Test is
   use type adaasn1rtl.Asn1Byte;
   type Bytes is array (Positive range <>) of adaasn1rtl.Asn1Byte;

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      type T is private;
      Size : Positive;
      with procedure Decode (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out adaasn1rtl.ASN1_RESULT);
      with procedure Encode (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out adaasn1rtl.ASN1_RESULT);
      with function Equal (A, B : T) return Boolean;
      with function Init return T;
   package Rows is
      --  Exp_Err = 0: decoded to Exp, decoder at Exp_Bit; else rejected with Exp_Err at Exp_Bit
      procedure Dec (Name : String; B : Bytes; Exp : T; Exp_Err : Integer; Exp_Bit : Natural);
      --  V encodes to exactly B
      procedure Enc (Name : String; V : T; B : Bytes);
   end Rows;

   package body Rows is
      procedure Dec (Name : String; B : Bytes; Exp : T; Exp_Err : Integer; Exp_Bit : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
         V : T := Init;
         R : adaasn1rtl.ASN1_RESULT;
      begin
         for I in B'Range loop
            S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
         end loop;
         Decode (V, S, R);
         if Exp_Err /= 0 then
            if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
               Fail (Name & ": Success=" & Boolean'Image (R.Success) & " ErrorCode=" & Integer'Image (R.ErrorCode) &
                     " at bit" & Natural'Image (S.Current_Bit_Pos));
            end if;
         elsif not R.Success or else S.Current_Bit_Pos /= Exp_Bit or else not Equal (V, Exp) then
            Fail (Name & ": Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others => Fail (Name & ": exception");
      end Dec;

      procedure Enc (Name : String; V : T; B : Bytes) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
         R : adaasn1rtl.ASN1_RESULT;
      begin
         Encode (V, S, R);
         if not R.Success or else S.Current_Bit_Pos /= B'Length * 8 then
            Fail (Name & ": encode, bits" & Natural'Image (S.Current_Bit_Pos));
            return;
         end if;
         for I in B'Range loop
            if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
               Fail (Name & ": encoded byte" & Integer'Image (I));
            end if;
         end loop;
      exception
         when others => Fail (Name & ": exception");
      end Enc;
   end Rows;

   package Sq8_Rows is new Rows (Sq8, Sq8_REQUIRED_BYTES_FOR_ACN_ENCODING, Sq8_ACN_Decode_aux, Sq8_ACN_Encode_aux,
                                 Sq8_Equal, Sq8_Init);
   package Oc_Rows is new Rows (Oc, Oc_REQUIRED_BYTES_FOR_ACN_ENCODING, Oc_ACN_Decode_aux, Oc_ACN_Encode_aux,
                                Oc_Equal, Oc_Init);
   package SqFix_Rows is new Rows (SqFix, SqFix_REQUIRED_BYTES_FOR_ACN_ENCODING, SqFix_ACN_Decode_aux,
                                   SqFix_ACN_Encode_aux, SqFix_Equal, SqFix_Init);
   package OcFix_Rows is new Rows (OcFix, OcFix_REQUIRED_BYTES_FOR_ACN_ENCODING, OcFix_ACN_Decode_aux,
                                   OcFix_ACN_Encode_aux, OcFix_Equal, OcFix_Init);
   package Wrap_Rows is new Rows (Wrap, Wrap_REQUIRED_BYTES_FOR_ACN_ENCODING, Wrap_ACN_Decode_aux,
                                  Wrap_ACN_Encode_aux, Wrap_Equal, Wrap_Init);

   S4 : constant Sq8 := (Length => 4, Data => (1, 2, 3, 4));
   S1 : constant Sq8 := (Length => 1, Data => (1, 0, 0, 0));
   O4 : constant Oc := (Length => 4, Data => (16#FF#, 16#FF#, 16#FF#, 16#FF#));
   O2 : constant Oc := (Length => 2, Data => (16#FE#, 16#FF#, 0, 0));
   F3 : constant SqFix := (Data => (7, 8, 9));
   G3 : constant OcFix := (Data => (16#FF#, 16#00#, 16#FE#));
   W4 : constant Wrap := (s => (Length => 4, Data => (1, 2, 3, 4)), t => 7);
   W1 : constant Wrap := (s => (Length => 1, Data => (9, 0, 0, 0)), t => 7);
begin
   Sq8_Rows.Enc ("Sq8 max", S4, (1, 2, 3, 4, 16#FF#, 16#FE#));
   Sq8_Rows.Dec ("Sq8 max", (1, 2, 3, 4, 16#FF#, 16#FE#), S4, 0, 48);
   Sq8_Rows.Dec ("Sq8 one", (1, 16#FF#, 16#FE#), S1, 0, 24);
   Sq8_Rows.Dec ("Sq8 no pattern", (1, 2, 3, 4, 0, 0), Sq8_Init, ERR_ACN_DECODE_SQ8, 32);
   Sq8_Rows.Dec ("Sq8 half pattern", (1, 2, 3, 4, 16#FF#, 16#FF#), Sq8_Init, ERR_ACN_DECODE_SQ8, 32);

   Oc_Rows.Enc ("Oc max", O4, (16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FE#));
   Oc_Rows.Dec ("Oc max", (16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#FE#), O4, 0, 48);
   Oc_Rows.Dec ("Oc two", (16#FE#, 16#FF#, 16#FF#, 16#FE#), O2, 0, 32);
   Oc_Rows.Dec ("Oc no pattern", (16#0A#, 16#0B#, 16#0C#, 16#0D#, 16#FE#, 16#FF#), Oc_Init, ERR_ACN_DECODE_OC, 32);

   SqFix_Rows.Enc ("SqFix", F3, (7, 8, 9, 16#FF#));
   SqFix_Rows.Dec ("SqFix", (7, 8, 9, 16#FF#), F3, 0, 32);
   SqFix_Rows.Dec ("SqFix no pattern", (7, 8, 9, 0), SqFix_Init, ERR_ACN_DECODE_SQFIX, 24);
   SqFix_Rows.Dec ("SqFix other octet", (7, 8, 9, 16#FE#), SqFix_Init, ERR_ACN_DECODE_SQFIX, 24);
   SqFix_Rows.Dec ("SqFix early pattern", (7, 16#FF#, 9, 16#FF#), SqFix_Init, ERR_ACN_DECODE_SQFIX, 8);

   OcFix_Rows.Enc ("OcFix", G3, (16#FF#, 16#00#, 16#FE#, 16#FF#, 16#FE#));
   OcFix_Rows.Dec ("OcFix", (16#FF#, 16#00#, 16#FE#, 16#FF#, 16#FE#), G3, 0, 40);
   OcFix_Rows.Dec ("OcFix no pattern", (1, 2, 3, 16#FE#, 16#FE#), OcFix_Init, ERR_ACN_DECODE_OCFIX, 24);

   Wrap_Rows.Enc ("Wrap max", W4, (1, 2, 3, 4, 16#FF#, 16#FE#, 7));
   Wrap_Rows.Dec ("Wrap max", (1, 2, 3, 4, 16#FF#, 16#FE#, 7), W4, 0, 56);
   Wrap_Rows.Dec ("Wrap one", (9, 16#FF#, 16#FE#, 7), W1, 0, 32);
   Wrap_Rows.Dec ("Wrap no pattern", (1, 2, 3, 4, 7, 16#FF#, 16#FE#), Wrap_Init, ERR_ACN_DECODE_WRAP_S, 32);
end Wire_Test;

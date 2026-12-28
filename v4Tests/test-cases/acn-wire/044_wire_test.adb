--  Checks of 044.asn1 / 044.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; cycle en1): the rows of 044_wire_test.c but the validator rows (the _aux decoders do not validate). Without
--  encode-values an ENUMERATED item is written as its enumeration index (X.691 13.1, the number uPER writes); before,
--  the declaration position. Every row is encoded from bit 0 and from bit 3 into a stream of exactly
--  (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and bits pinned; decoded from those octets (Equal, end bit).
--  Rejection rows: failure, the error code and the stream position. With --acn-v2 the determinant k of T1 / T3 is
--  written by its patch (T'Enum_Rep or a mapping of the items).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_enum_index; use acn_wire_enum_index;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the bits of Str ("0101 1...", blanks ignored) from bit Off of a buffer of Size octets
   function Bits (Str : String; Off : Natural; Size : Positive) return OctetBuffer is
      R : OctetBuffer (1 .. Size) := (others => 0);
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch = '1' then
            R (1 + (Off + N) / 8) := R (1 + (Off + N) / 8) or Interfaces.Shift_Right (16#80#, (Off + N) mod 8);
         end if;
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return R;
   end Bits;

   function Count (Str : String) return Natural is
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Count;

   type Natural_Array is array (Positive range <>) of Natural;

   generic
      type TT is private;
      Req_Bits : Natural;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Eq (A, B : TT) return Boolean;
   package Rows is
      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural := 3);
      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural);
   end Rows;

   package body Rows is

      function Size_For (Off : Natural) return Positive is ((Off + Req_Bits + 7) / 8);

      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural := 3) is
      begin
         for Off of Natural_Array'(0, Off2) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               Expected : constant OctetBuffer := Bits (Exp, Off, Size);
               N_Bits : constant Natural := Count (Exp);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Current_Bit_Pos := Off;
               Enc (V, S, R);
               if not R.Success or else R.ErrorCode /= 0 then
                  Fail (Ctx & ": encode, code" & Integer'Image (R.ErrorCode));
               elsif S.Current_Bit_Pos /= Off + N_Bits or else S.Buffer (1 .. Size) /= Expected then
                  Fail (Ctx & ": encoded bits, end" & Natural'Image (S.Current_Bit_Pos));
               else
                  S.Buffer := (others => 0);
                  S.Buffer (1 .. Size) := Expected;
                  S.Current_Bit_Pos := Off;
                  Dec (D, S, R);
                  if not R.Success or else not Eq (D, V) or else S.Current_Bit_Pos /= Off + N_Bits then
                     Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
                  end if;
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Row;

      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural) is
      begin
         for Off of Natural_Array'(0, 3) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Buffer (1 .. Size) := Bits (Inp, Off, Size);
               S.Current_Bit_Pos := Off;
               Dec (D, S, R);
               if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Off + End_Bit then
                  Fail (Ctx & ": rejection, success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode)
                        & ", position" & Natural'Image (S.Current_Bit_Pos));
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Reject;

   end Rows;

   --  the same rows for the ENUMERATED types, whose decoders take the value as an out parameter
   generic
      type TT is private;
      Req_Bits : Natural;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : out TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Eq (A, B : TT) return Boolean;
   package Scalar_Rows is
      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural := 3);
      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural);
   end Scalar_Rows;

   package body Scalar_Rows is

      function Size_For (Off : Natural) return Positive is ((Off + Req_Bits + 7) / 8);

      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural := 3) is
      begin
         for Off of Natural_Array'(0, Off2) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               Expected : constant OctetBuffer := Bits (Exp, Off, Size);
               N_Bits : constant Natural := Count (Exp);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Current_Bit_Pos := Off;
               Enc (V, S, R);
               if not R.Success or else R.ErrorCode /= 0 then
                  Fail (Ctx & ": encode, code" & Integer'Image (R.ErrorCode));
               elsif S.Current_Bit_Pos /= Off + N_Bits or else S.Buffer (1 .. Size) /= Expected then
                  Fail (Ctx & ": encoded bits, end" & Natural'Image (S.Current_Bit_Pos));
               else
                  S.Buffer := (others => 0);
                  S.Buffer (1 .. Size) := Expected;
                  S.Current_Bit_Pos := Off;
                  Dec (D, S, R);
                  if not R.Success or else not Eq (D, V) or else S.Current_Bit_Pos /= Off + N_Bits then
                     Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
                  end if;
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Row;

      procedure Reject (Name : String; Inp : String; Err : Integer; End_Bit : Natural) is
      begin
         for Off of Natural_Array'(0, 3) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Buffer (1 .. Size) := Bits (Inp, Off, Size);
               S.Current_Bit_Pos := Off;
               Dec (D, S, R);
               if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Off + End_Bit then
                  Fail (Ctx & ": rejection, success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode)
                        & ", position" & Natural'Image (S.Current_Bit_Pos));
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Reject;

   end Scalar_Rows;

   package RP is new Scalar_Rows (P, P_REQUIRED_BITS_FOR_ACN_ENCODING, P_Init, P_ACN_Encode_aux, P_ACN_Decode_aux,
      P_Equal);
   package RQ is new Scalar_Rows (Q, Q_REQUIRED_BITS_FOR_ACN_ENCODING, Q_Init, Q_ACN_Encode_aux, Q_ACN_Decode_aux,
      Q_Equal);
   package RQR is new Scalar_Rows (QR, QR_REQUIRED_BITS_FOR_ACN_ENCODING, QR_Init, QR_ACN_Encode_aux, QR_ACN_Decode_aux,
      QR_Equal);
   package RQS is new Scalar_Rows (QS, QS_REQUIRED_BITS_FOR_ACN_ENCODING, QS_Init, QS_ACN_Encode_aux, QS_ACN_Decode_aux,
      QS_Equal);
   package RQI is new Scalar_Rows (QI, QI_REQUIRED_BITS_FOR_ACN_ENCODING, QI_Init, QI_ACN_Encode_aux, QI_ACN_Decode_aux,
      QI_Equal);
   package RQV is new Scalar_Rows (QV, QV_REQUIRED_BITS_FOR_ACN_ENCODING, QV_Init, QV_ACN_Encode_aux, QV_ACN_Decode_aux,
      QV_Equal);
   package RKA is new Scalar_Rows (KA, KA_REQUIRED_BITS_FOR_ACN_ENCODING, KA_Init, KA_ACN_Encode_aux, KA_ACN_Decode_aux,
      KA_Equal);
   package RN is new Scalar_Rows (N, N_REQUIRED_BITS_FOR_ACN_ENCODING, N_Init, N_ACN_Encode_aux, N_ACN_Decode_aux,
      N_Equal);
   package RS is new Rows (S, S_REQUIRED_BITS_FOR_ACN_ENCODING, S_Init, S_ACN_Encode_aux, S_ACN_Decode_aux,
      S_Equal);
   package RT1 is new Rows (T1, T1_REQUIRED_BITS_FOR_ACN_ENCODING, T1_Init, T1_ACN_Encode_aux, T1_ACN_Decode_aux,
      T1_Equal);
   package RT2 is new Rows (T2, T2_REQUIRED_BITS_FOR_ACN_ENCODING, T2_Init, T2_ACN_Encode_aux, T2_ACN_Decode_aux,
      T2_Equal);
   package RT4 is new Rows (T4, T4_REQUIRED_BITS_FOR_ACN_ENCODING, T4_Init, T4_ACN_Encode_aux, T4_ACN_Decode_aux,
      T4_Equal);
   package RT5 is new Rows (T5, T5_REQUIRED_BITS_FOR_ACN_ENCODING, T5_Init, T5_ACN_Encode_aux, T5_ACN_Decode_aux,
      T5_Equal);
   package RT3 is new Rows (T3, T3_REQUIRED_BITS_FOR_ACN_ENCODING, T3_Init, T3_ACN_Encode_aux, T3_ACN_Decode_aux,
      T3_Equal);

begin
   --  P not named in the .acn: 1 bit, p2 0, p1 1
   RP.Row ("P p1", p1, "1");
   RP.Row ("P p2", p2, "0");
   --  Q []: q2 0, q3 1, q1 2
   RQ.Row ("Q q1", q1, "10");
   RQ.Row ("Q q2", q2, "00");
   RQ.Row ("Q q3", q3, "01");
   RQ.Reject ("Q index 3", "11", ERR_ACN_DECODE_Q, 2);
   RQR.Row ("QR q1", q1, "10");
   RQR.Row ("QR q2", q2, "00");
   RQR.Row ("QR q3", q3, "01");
   --  QS [encoding pos-int, size 8]: the index in 8 bits
   RQS.Row ("QS s1", s1, "00000010");
   RQS.Row ("QS s2", s2, "00000000");
   RQS.Row ("QS s3", s3, "00000001");
   RQS.Reject ("QS 3", "00000011", ERR_ACN_DECODE_QS, 8);
   --  QI: item numbers without encode-values are ignored
   RQI.Row ("QI i1", i1, "00000010");
   RQI.Row ("QI i2", i2, "00000000");
   RQI.Row ("QI i3", i3, "00000001");
   --  QV [encode-values]: the values
   RQV.Row ("QV v1", v1, "00000101");
   RQV.Row ("QV v2", v2, "00000001");
   RQV.Row ("QV v3", v3, "00000011");
   --  KA: automatic numbering
   RKA.Row ("KA k1", k1, "00");
   RKA.Row ("KA k2", k2, "10");
   RKA.Row ("KA k3", k3, "01");
   --  N: the index counts the excluded n4
   RN.Row ("N n1", n1, "11");
   RN.Row ("N n2", n2, "00");
   RN.Row ("N n3", n3, "10");
   --  S: a P, b inline without a child specification, c QR, d QS
   RS.Row ("S 1", S'(a => p1, b => z1, c => q1, d => s1), "1 1 10 00000010");
   RS.Row ("S 2", S'(a => p2, b => z2, c => q2, d => s3), "0 0 00 00000001");
   --  T1: k Q [] determinant of item
   RT1.Row ("T1 q1", T1'(item => (kind => q1_PRESENT, q1 => 3), x => q1), "10 00000011 10");
   RT1.Row ("T1 q2", T1'(item => (kind => q2_PRESENT, q2 => 6), x => q3), "00 00000110 01");
   RT1.Row ("T1 q3", T1'(item => (kind => q3_PRESENT, q3 => 7), x => q2), "01 00000111 00");
   RT1.Reject ("T1 k index 3", "11 00000011 10", ERR_ACN_DECODE_T1_K, 2);
   --  T2: k Q [encoding pos-int, size 8]
   RT2.Row ("T2 q1", T2'(item => (kind => q1_PRESENT, q1 => 3), x => q1), "00000010 00000011 10");
   RT2.Row ("T2 q3", T2'(item => (kind => q3_PRESENT, q3 => 6), x => q3), "00000001 00000110 01");
   --  T3: k QR [] through the chain
   RT3.Row ("T3 q1", T3'(item => (kind => q1_PRESENT, q1 => 3), x => q1), "10 00000011 10");
   RT3.Row ("T3 q2", T3'(item => (kind => q2_PRESENT, q2 => 6), x => q2), "00 00000110 00");
   --  T4 / T5: the determinant of an OPTIONAL item; absent, k writes the number of Q's first declared item (index 2)
   declare
      V4 : T4 := T4_Init;
      V5 : T5 := T5_Init;
   begin
      V4.Exist.item := 0;
      V4.x := q1;
      RT4.Row ("T4 absent", V4, "0 10 10");
      RT4.Row ("T4 q3", T4'(item => (kind => q3_PRESENT, q3 => 6), x => q2, Exist => (item => 1)), "1 01 00000110 00");
      V5.Exist.item := 0;
      V5.x := q3;
      RT5.Row ("T5 absent", V5, "0 00000010 01");
      RT5.Row ("T5 q1", T5'(item => (kind => q1_PRESENT, q1 => 3), x => q1, Exist => (item => 1)), "1 00000010 00000011 10");
   end;
   if not Failed then
      Ada.Text_IO.Put_Line ("044 wire rows OK");
   end if;
end Wire_Test;

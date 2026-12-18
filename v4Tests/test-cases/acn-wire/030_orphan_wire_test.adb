--  Checks of 030_orphan.asn1 / 030_orphan.acn in Ada (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only, with
--  and without -gnata; Issues 398 / 335 / 325): the rows of 030_orphan_wire_test.c. An ACN field of a referenced
--  component consumed inside the component (S: in an inline child, Issue 335; S2: beside the field; S3: in the
--  intermediate type Mid, Issue 325) and outside it; before Issue 398 this package did not build (the inside consumer
--  read the AcnInsertedFieldRef formal as the value). Expected bytes = the legacy compiler's on the inline twins. Each
--  row is encoded from bits 0 and 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and
--  bytes pinned, nothing after the end; decoded from the written octets only (Equal, end bit). Rejection rows (the two
--  consumers want other values): failure, ERR_ACN_DET_CONSISTENCY_MISMATCH, the stream position, the bytes written.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_orphan; use acn_wire_orphan;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the expected bytes from bit 0 moved to start at bit Off
   function Shifted (B : OctetBuffer; N_Bits : Natural; Off : Natural) return OctetBuffer is
      R : OctetBuffer (1 .. (Off + N_Bits + 7) / 8) := (others => 0);
   begin
      for I in 0 .. N_Bits - 1 loop
         if (B (B'First + I / 8) and Interfaces.Shift_Right (16#80#, I mod 8)) /= 0 then
            R (1 + (I + Off) / 8) := R (1 + (I + Off) / 8) or Interfaces.Shift_Right (16#80#, (I + Off) mod 8);
         end if;
      end loop;
      return R;
   end Shifted;

   generic
      type T is private;
      Required_Bits : Natural;
      with procedure Encode
        (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
      with function Init return T;
   package Rows is
      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural);
      procedure Reject (Name : String; V : T; Pos : Natural; Bytes : OctetBuffer);
   end Rows;

   package body Rows is

      procedure Row1 (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         D : T := Init;
         R : ASN1_RESULT;
         Ctx : constant String := Name & " from bit" & Natural'Image (Off);
      begin
         if Expected'Length /= (End_Bit + 7) / 8 or else End_Bit > Off + Required_Bits then
            Fail (Ctx & ": row");
            return;
         end if;
         S.Current_Bit_Pos := Off;
         Encode (V, S, R);
         if not R.Success or else R.ErrorCode /= 0 then
            Fail (Ctx & ": encode");
            return;
         end if;
         if S.Current_Bit_Pos /= End_Bit or else S.Buffer (1 .. Expected'Length) /= Expected then
            Fail (Ctx & ": encoded bytes, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if (for some K in Expected'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Ctx & ": octets after the end");
         end if;
         S.Buffer := (others => 0);
         S.Buffer (1 .. Expected'Length) := Expected;
         S.Current_Bit_Pos := Off;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= End_Bit then
            Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Ctx & ": exception");
      end Row1;

      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural) is
      begin
         Row1 (Name, V, 0, Bytes, N_Bits);
         Row1 (Name, V, 3, Shifted (Bytes, N_Bits, 3), N_Bits + 3);
      end Row;

      procedure Reject (Name : String; V : T; Pos : Natural; Bytes : OctetBuffer) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8 + 1);
         R : ASN1_RESULT;
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= ERR_ACN_DET_CONSISTENCY_MISMATCH or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if S.Buffer (1 .. Bytes'Length) /= Bytes
           or else (for some K in Bytes'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0)
         then
            Fail (Name & ": bytes written before the rejection");
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Reject;

   end Rows;

   procedure Dec_S (V : in out S; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      S_ACN_Decode_aux (V, St, R);
   end Dec_S;
   package P_S is new Rows (S, S_REQUIRED_BITS_FOR_ACN_ENCODING, S_ACN_Encode_aux, Dec_S, S_Equal, S_Init);
   procedure Dec_S2 (V : in out S2; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      S2_ACN_Decode_aux (V, St, R);
   end Dec_S2;
   package P_S2 is new Rows (S2, S2_REQUIRED_BITS_FOR_ACN_ENCODING, S2_ACN_Encode_aux, Dec_S2, S2_Equal, S2_Init);
   procedure Dec_Mid (V : in out Mid; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Mid_ACN_Decode_aux (V, St, R);
   end Dec_Mid;
   package P_Mid is new Rows (Mid, Mid_REQUIRED_BITS_FOR_ACN_ENCODING, Mid_ACN_Encode_aux, Dec_Mid, Mid_Equal, Mid_Init);
   procedure Dec_S3 (V : in out S3; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      S3_ACN_Decode_aux (V, St, R);
   end Dec_S3;
   package P_S3 is new Rows (S3, S3_REQUIRED_BITS_FOR_ACN_ENCODING, S3_ACN_Encode_aux, Dec_S3, S3_Equal, S3_Init);

begin
   --  (the Init functions set every OPTIONAL component present: each value starts from all absent)
   --  S: outerPart bit, inner bit, a, p (true '00', false '01'), [y], [x bit, x]
   declare
      V : S := S_Init;
   begin
      V.head.a := 5;
      V.head.Exist.inner := 0;
      V.head.inner.Exist.y := 0;
      V.Exist.outerPart := 0;
      V.outerPart.Exist.x := 0;
      V.head.inner.y := 2;
      V.outerPart.x := 1;
      P_S.Row ("S inner and outerPart absent", V, (1 => 16#2A#), 7);
      V.Exist.outerPart := 1;
      P_S.Row ("S x absent", V, (1 => 16#AA#), 7);
      V.outerPart.Exist.x := 1;
      P_S.Row ("S x present", V, (16#A8#, 16#80#), 9);
      V.head.Exist.inner := 1;
      P_S.Reject ("S y absent, x present", V, 9, (16#EA#, 16#80#));
      V.head.inner.Exist.y := 1;
      P_S.Row ("S y and x present", V, (16#E9#, 16#20#), 11);
      V.outerPart.Exist.x := 0;
      P_S.Reject ("S y present, x absent", V, 9, (16#E9#, 16#00#));
      V.Exist.outerPart := 0;
      P_S.Row ("S y present, outerPart absent", V, (16#69#, 16#00#), 9);
      V.head.inner.Exist.y := 0;
      P_S.Row ("S y absent, outerPart absent", V, (1 => 16#6A#), 7);
      V.Exist.outerPart := 1;
      P_S.Row ("S y absent, x absent", V, (1 => 16#EA#), 7);
   end;
   --  S2: outerPart bit, a, p (true '10', false '01'), [y], [x]
   declare
      V : S2 := S2_Init;
   begin
      V.head.a := 5;
      V.head.Exist.y := 0;
      V.Exist.outerPart := 0;
      V.outerPart.Exist.x := 0;
      V.head.y := 2;
      V.outerPart.x := 1;
      P_S2.Row ("S2 y and outerPart absent", V, (1 => 16#54#), 6);
      V.Exist.outerPart := 1;
      P_S2.Row ("S2 y absent, x absent", V, (1 => 16#D4#), 6);
      V.outerPart.Exist.x := 1;
      P_S2.Reject ("S2 y absent, x present", V, 8, (1 => 16#D5#));
      V.head.Exist.y := 1;
      P_S2.Row ("S2 y and x present", V, (16#DA#, 16#40#), 10);
      V.outerPart.Exist.x := 0;
      P_S2.Reject ("S2 y present, x absent", V, 8, (1 => 16#DA#));
      V.Exist.outerPart := 0;
      P_S2.Row ("S2 y present, outerPart absent", V, (1 => 16#5A#), 8);
   end;
   --  Mid (the field local to Mid): mo bit, a, p, [y bit, y]
   declare
      V : Mid := Mid_Init;
   begin
      V.h.a := 5;
      V.Exist.mo := 0;
      V.mo.Exist.y := 0;
      V.mo.y := 2;
      P_Mid.Row ("Mid mo absent", V, (1 => 16#54#), 6);
      V.Exist.mo := 1;
      P_Mid.Row ("Mid y absent", V, (1 => 16#D4#), 6);
      V.mo.Exist.y := 1;
      P_Mid.Row ("Mid y present", V, (1 => 16#DA#), 8);
   end;
   --  S3: pl bit, mo bit, a, p (true '10', false '01'), [y], [x]; y is consumed in Mid's function (Issue 325)
   declare
      V : S3 := S3_Init;
   begin
      V.w.m.h.a := 5;
      V.w.m.Exist.mo := 0;
      V.w.m.mo.Exist.y := 0;
      V.Exist.pl := 0;
      V.pl.Exist.x := 0;
      V.w.m.mo.y := 2;
      V.pl.x := 1;
      P_S3.Row ("S3 mo and pl absent", V, (1 => 16#2A#), 7);
      V.Exist.pl := 1;
      P_S3.Row ("S3 x absent", V, (1 => 16#AA#), 7);
      V.pl.Exist.x := 1;
      P_S3.Row ("S3 x present", V, (16#AC#, 16#80#), 9);
      V.w.m.Exist.mo := 1;
      P_S3.Reject ("S3 y absent, x present", V, 9, (16#EA#, 16#80#));
      V.w.m.mo.Exist.y := 1;
      P_S3.Row ("S3 y and x present", V, (16#ED#, 16#20#), 11);
      V.pl.Exist.x := 0;
      P_S3.Reject ("S3 y present, x absent", V, 9, (16#ED#, 16#00#));
      V.Exist.pl := 0;
      P_S3.Row ("S3 y present, pl absent", V, (16#6D#, 16#00#), 9);
      V.w.m.mo.Exist.y := 0;
      P_S3.Row ("S3 y absent, pl absent", V, (1 => 16#6A#), 7);
      V.Exist.pl := 1;
      P_S3.Row ("S3 y absent, x absent", V, (1 => 16#EA#), 7);
   end;
   if not Failed then
      Ada.Text_IO.Put_Line ("acn-wire 030 orphan (Ada): all rows passed");
   end if;
end Wire_Test;

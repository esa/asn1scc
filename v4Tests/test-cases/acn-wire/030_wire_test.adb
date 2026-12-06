--  Checks of 030.asn1 / 030.acn in Ada (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only, with and without
--  -gnata; Issue 309): the rows of 030_wire_test.c. An ACN field exposed upward by a referenced component whose every
--  consumer is absent gets its default (false pattern '01'B, ENUMERATED a(1), INTEGER (2..10) 2), not InitDet's zero
--  placeholder. Each row is encoded from bits 0 and 3 (TopA: 0) into a stream of exactly (Off + REQUIRED_BITS + 7) / 8
--  octets: success, end bit and bytes pinned, nothing after the end; decoded from the written octets only (Equal, end
--  bit). Rejection rows (holder absent, consumer present): failure, the consumer's error code, the stream position.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_exposed_fallback; use acn_wire_exposed_fallback;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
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
      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural; N_Offs : Positive := 2);
      procedure Reject (Name : String; V : T; Err : Integer; Pos : Natural; First : Asn1Byte);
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

      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural; N_Offs : Positive := 2) is
      begin
         Row1 (Name, V, 0, Bytes, N_Bits);
         if N_Offs > 1 then
            Row1 (Name, V, 3, Shifted (Bytes, N_Bits, 3), N_Bits + 3);
         end if;
      end Row;

      procedure Reject (Name : String; V : T; Err : Integer; Pos : Natural; First : Asn1Byte) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8 + 1);
         R : ASN1_RESULT;
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if S.Buffer (1) /= First or else (for some K in 2 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Name & ": bytes written before the rejection");
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Reject;

   end Rows;

   procedure Dec_TopN (V : in out TopN; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TopN_ACN_Decode_aux (V, S, R);
   end Dec_TopN;
   package P_TopN is new Rows (TopN, TopN_REQUIRED_BITS_FOR_ACN_ENCODING, TopN_ACN_Encode_aux, Dec_TopN, TopN_Equal, TopN_Init);
   procedure Dec_TopA (V : in out TopA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TopA_ACN_Decode_aux (V, S, R);
   end Dec_TopA;
   package P_TopA is new Rows (TopA, TopA_REQUIRED_BITS_FOR_ACN_ENCODING, TopA_ACN_Encode_aux, Dec_TopA, TopA_Equal, TopA_Init);
   procedure Dec_Top2 (V : in out Top2; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top2_ACN_Decode_aux (V, S, R);
   end Dec_Top2;
   package P_Top2 is new Rows (Top2, Top2_REQUIRED_BITS_FOR_ACN_ENCODING, Top2_ACN_Encode_aux, Dec_Top2, Top2_Equal, Top2_Init);
   procedure Dec_Top3 (V : in out Top3; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top3_ACN_Decode_aux (V, S, R);
   end Dec_Top3;
   package P_Top3 is new Rows (Top3, Top3_REQUIRED_BITS_FOR_ACN_ENCODING, Top3_ACN_Encode_aux, Dec_Top3, Top3_Equal, Top3_Init);
   procedure Dec_Top3o (V : in out Top3o; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top3o_ACN_Decode_aux (V, S, R);
   end Dec_Top3o;
   package P_Top3o is new Rows (Top3o, Top3o_REQUIRED_BITS_FOR_ACN_ENCODING, Top3o_ACN_Encode_aux, Dec_Top3o, Top3o_Equal, Top3o_Init);
   procedure Dec_Top4 (V : in out Top4; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top4_ACN_Decode_aux (V, S, R);
   end Dec_Top4;
   package P_Top4 is new Rows (Top4, Top4_REQUIRED_BITS_FOR_ACN_ENCODING, Top4_ACN_Encode_aux, Dec_Top4, Top4_Equal, Top4_Init);
   procedure Dec_Top4k (V : in out Top4k; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top4k_ACN_Decode_aux (V, S, R);
   end Dec_Top4k;
   package P_Top4k is new Rows (Top4k, Top4k_REQUIRED_BITS_FOR_ACN_ENCODING, Top4k_ACN_Encode_aux, Dec_Top4k, Top4k_Equal, Top4k_Init);
   procedure Dec_Top5 (V : in out Top5; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top5_ACN_Decode_aux (V, S, R);
   end Dec_Top5;
   package P_Top5 is new Rows (Top5, Top5_REQUIRED_BITS_FOR_ACN_ENCODING, Top5_ACN_Encode_aux, Dec_Top5, Top5_Equal, Top5_Init);
   procedure Dec_Top9 (V : in out Top9; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top9_ACN_Decode_aux (V, S, R);
   end Dec_Top9;
   package P_Top9 is new Rows (Top9, Top9_REQUIRED_BITS_FOR_ACN_ENCODING, Top9_ACN_Encode_aux, Dec_Top9, Top9_Equal, Top9_Init);
   procedure Dec_Top12 (V : in out Top12; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top12_ACN_Decode_aux (V, S, R);
   end Dec_Top12;
   package P_Top12 is new Rows (Top12, Top12_REQUIRED_BITS_FOR_ACN_ENCODING, Top12_ACN_Encode_aux, Dec_Top12, Top12_Equal, Top12_Init);
   procedure Dec_Top5w (V : in out Top5w; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top5w_ACN_Decode_aux (V, S, R);
   end Dec_Top5w;
   package P_Top5w is new Rows (Top5w, Top5w_REQUIRED_BITS_FOR_ACN_ENCODING, Top5w_ACN_Encode_aux, Dec_Top5w, Top5w_Equal, Top5w_Init);
   procedure Dec_TopL (V : in out TopL; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TopL_ACN_Decode_aux (V, S, R);
   end Dec_TopL;
   package P_TopL is new Rows (TopL, TopL_REQUIRED_BITS_FOR_ACN_ENCODING, TopL_ACN_Encode_aux, Dec_TopL, TopL_Equal, TopL_Init);
   procedure Dec_Top14 (V : in out Top14; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top14_ACN_Decode_aux (V, S, R);
   end Dec_Top14;
   package P_Top14 is new Rows (Top14, Top14_REQUIRED_BITS_FOR_ACN_ENCODING, Top14_ACN_Encode_aux, Dec_Top14, Top14_Equal, Top14_Init);

   procedure Check_TopN is
      V : TopN := TopN_Init;
   begin
      V.head.a := 5; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_TopN.Row ("TopN payload absent", V, (1 => 16#54#), 6);
      V.Exist.payload := 1;
      P_TopN.Row ("TopN x absent", V, (1 => 16#D4#), 6);
      V.payload.Exist.x := 1; V.payload.x := 2;
      P_TopN.Row ("TopN x present", V, (1 => 16#DA#), 8);
   end Check_TopN;

   procedure Check_TopA is
      V : TopA := TopA_Init;
   begin
      V.head.a := 5; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_TopA.Row ("TopA payload absent", V, (16#50#, 16#00#, 16#40#), 18, 1);
      V.Exist.payload := 1; V.payload.Exist.x := 1; V.payload.x := 2;
      P_TopA.Row ("TopA x present", V, (16#D0#, 16#00#, 16#A0#), 20, 1);
   end Check_TopA;

   procedure Check_Top2 is
      V : Top2 := Top2_Init;
   begin
      V.m.h.a := 5; V.m.q := 3; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_Top2.Row ("Top2 payload absent", V, (1 => 16#57#), 8);
      V.Exist.payload := 1; V.payload.Exist.x := 1; V.payload.x := 1;
      P_Top2.Row ("Top2 x present", V, (16#DB#, 16#40#), 10);
   end Check_Top2;

   procedure Check_Top3 is
      V : Top3 := Top3_Init;
   begin
      V.w.head.a := 5; V.w.k := 3; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_Top3.Row ("Top3 payload absent", V, (1 => 16#57#), 8);
      V.Exist.payload := 1; V.payload.Exist.x := 1; V.payload.x := 1;
      P_Top3.Row ("Top3 x present", V, (16#DB#, 16#40#), 10);
   end Check_Top3;

   procedure Check_Top3o is
      V : Top3o := Top3o_Init;
   begin
      V.Exist.w := 1; V.w.head.a := 5; V.w.k := 3; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_Top3o.Row ("Top3o payload absent", V, (16#AB#, 16#80#), 9);
      V.Exist.w := 0;
      P_Top3o.Row ("Top3o w absent", V, (1 => 16#00#), 2);
      V.Exist.payload := 1;
      P_Top3o.Row ("Top3o w absent, x absent", V, (1 => 16#40#), 2);
      V.payload.Exist.x := 1; V.payload.x := 1;
      P_Top3o.Reject ("Top3o w absent, x present", V, ERR_ACN_ENCODE_TOP3O_PAYLOAD_X, 2, 16#40#);
   end Check_Top3o;

   procedure Check_Top4 is
      V : Top4 := Top4_Init;
   begin
      V.head.a := 5; V.Exist.payload := 0;
      P_Top4.Row ("Top4 payload absent", V, (16#50#, 16#10#), 12);
      V.Exist.payload := 1; V.payload := (kind => b_PRESENT, b => 2);
      P_Top4.Row ("Top4 payload b", V, (16#D0#, 16#28#), 14);
      V.payload := (kind => a_PRESENT, a => 0);
      P_Top4.Row ("Top4 payload a", V, (16#D0#, 16#10#), 12);
   end Check_Top4;

   procedure Check_Top4k is
      V : Top4k := Top4k_Init;
   begin
      V.head.a := 5; V.Exist.payload := 0;
      P_Top4k.Row ("Top4k payload absent", V, (16#50#, 16#10#), 12);
      V.Exist.payload := 1; V.payload := (kind => other_PRESENT, other => 2);
      P_Top4k.Row ("Top4k payload other", V, (16#D0#, 16#28#), 14);
   end Check_Top4k;

   procedure Check_Top5 is
      V : Top5 := Top5_Init;
   begin
      V.head.a := 5; V.Exist.payload := 0;
      P_Top5.Row ("Top5 payload absent", V, (16#50#, 16#20#), 12);
      V.Exist.payload := 1; V.payload.d.Length := 2; V.payload.d.Data (1 .. 2) := (16#AB#, 16#CD#);
      P_Top5.Row ("Top5 payload present", V, (16#D0#, 16#2A#, 16#BC#, 16#D0#), 28);
   end Check_Top5;

   procedure Check_Top9 is
      V : Top9 := Top9_Init;
   begin
      V.Exist.head := 1; V.head.a := 5; V.Exist.payload := 0; V.payload.Exist.x := 0;
      P_Top9.Row ("Top9 payload absent", V, (1 => 16#AA#), 7);
      V.Exist.head := 0;
      P_Top9.Row ("Top9 head absent", V, (1 => 16#00#), 2);
      V.Exist.payload := 1; V.payload.Exist.x := 1; V.payload.x := 3;
      P_Top9.Reject ("Top9 head absent, x present", V, ERR_ACN_ENCODE_TOP9_PAYLOAD_X, 2, 16#40#);
   end Check_Top9;

   procedure Check_Top12 is
      V : Top12 := Top12_Init;
   begin
      V.w.head.a := 5; V.w.k := 3; V.Exist.u := 0; V.Exist.payload := 0; V.u.Exist.x := 0; V.payload.Exist.y := 0;
      P_Top12.Row ("Top12 both absent", V, (16#2B#, 16#80#), 9);
      V.Exist.payload := 1;
      P_Top12.Row ("Top12 y absent", V, (16#6B#, 16#80#), 9);
      V.Exist.u := 1; V.u.Exist.x := 1; V.u.x := 1; V.payload.Exist.y := 1; V.payload.y := 1;
      P_Top12.Row ("Top12 both present", V, (16#ED#, 16#A8#), 13);
   end Check_Top12;

   procedure Check_Top5w is
      V : Top5w := Top5w_Init;
   begin
      V.z := 3; V.Exist.w := 0;
      P_Top5w.Row ("Top5w w absent", V, (1 => 16#60#), 3);
      V.Exist.w := 1; V.w.head.a := 5; V.w.Exist.pay := 0;
      P_Top5w.Row ("Top5w pay absent", V, (16#AB#, 16#80#), 9);
      V.w.Exist.pay := 1; V.w.pay.Exist.x := 1; V.w.pay.x := 2;
      P_Top5w.Row ("Top5w x present", V, (16#ED#, 16#60#), 11);
   end Check_Top5w;

   procedure Check_TopL is
      V : TopL := TopL_Init;
   begin
      V.list.Length := 2;
      V.list.Data (1).head.a := 1; V.list.Data (1).Exist.pay := 1;
      V.list.Data (1).pay.Exist.x := 1; V.list.Data (1).pay.x := 3;
      V.list.Data (2).head.a := 2; V.list.Data (2).Exist.pay := 0;
      P_TopL.Row ("TopL second pay absent", V, (16#A6#, 16#C9#), 16);
      V.list.Data (1).Exist.pay := 0;
      V.list.Data (2).Exist.pay := 1; V.list.Data (2).pay.Exist.x := 1; V.list.Data (2).pay.x := 3;
      P_TopL.Row ("TopL first pay absent", V, (16#85#, 16#AB#), 16);
   end Check_TopL;

   procedure Check_Top14 is
      V : Top14 := Top14_Init;
   begin
      V.w.head.a := 5; V.z := 3; V.w.Exist.x := 0;
      P_Top14.Row ("Top14 x absent", V, (1 => 16#AE#), 7);
      V.w.Exist.x := 1; V.w.x := 2;
      P_Top14.Row ("Top14 x present", V, (16#B5#, 16#80#), 9);
   end Check_Top14;
begin
   Check_TopN;
   Check_TopA;
   Check_Top2;
   Check_Top3;
   Check_Top3o;
   Check_Top4;
   Check_Top4k;
   Check_Top5;
   Check_Top9;
   Check_Top12;
   Check_Top5w;
   Check_TopL;
   Check_Top14;
end Wire_Test;

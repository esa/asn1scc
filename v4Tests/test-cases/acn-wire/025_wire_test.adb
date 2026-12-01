--  Checks of 025.asn1 / 025.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 246): the rows of 025_wire_test.c with the same expected bytes (Ada and C write the same ACN bits).
--  Each value is encoded with the _aux encoder from bit 0 into a stream of exactly REQUIRED_BYTES and from bit 3 into
--  one of (3 + REQUIRED_BITS + 7) / 8 octets: success, end bit position and bytes pinned (from bit 3 the bit-0 bytes
--  shifted by 3; the octets after the end stay zero), REQUIRED_BITS pinned; then decoded from the same stream holding
--  only the written octets (Equal, end position). Rejected rows: a value that selects an ABSENT alternative; the Ada
--  _aux encoder validates its value first, so it fails with the validator's code and writes nothing (position 0).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_choice_withcons; use acn_wire_choice_withcons;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  Src (Bits bits) shifted right by Off bits, (Off + Bits + 7) / 8 octets
   function Shifted (Src : OctetBuffer; Bits : Natural; Off : Natural) return OctetBuffer is
      R : OctetBuffer (1 .. (Off + Bits + 7) / 8) := (others => 0);
   begin
      for I in 0 .. Bits - 1 loop
         if (Src (Src'First + I / 8) and Asn1Byte (2 ** (7 - I mod 8))) /= 0 then
            R (1 + (Off + I) / 8) := R (1 + (Off + I) / 8) or Asn1Byte (2 ** (7 - (Off + I) mod 8));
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
      procedure Row (Name : String; V : T; Req_Bits : Natural; Expected : OctetBuffer; Bits : Natural);
      procedure Reject (Name : String; V : T; Err : Integer);
   end Rows;

   package body Rows is

      procedure Round_Trip (Name : String; V : T; Expected : OctetBuffer; Bits : Natural; Off : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         E : constant OctetBuffer := Shifted (Expected, Bits, Off);
         D : T := Init;
         R : ASN1_RESULT;
      begin
         S.Current_Bit_Pos := Off;
         Encode (V, S, R);
         if not R.Success then
            Fail (Name & Natural'Image (Off) & ": encode");
            return;
         end if;
         if S.Current_Bit_Pos /= Off + Bits or else S.Buffer (1 .. E'Length) /= E then
            Fail (Name & Natural'Image (Off) & ": encoded bytes" & Natural'Image (S.Current_Bit_Pos));
         end if;
         --  nothing written after the end position
         if (for some K in E'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Name & Natural'Image (Off) & ": octets after the end");
         end if;
         S.Buffer := (others => 0);
         S.Buffer (1 .. E'Length) := E;
         S.Current_Bit_Pos := Off;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= Off + Bits then
            Fail (Name & Natural'Image (Off) & ": decode");
         end if;
      exception
         when others =>
            Fail (Name & Natural'Image (Off) & ": exception");
      end Round_Trip;

      procedure Row (Name : String; V : T; Req_Bits : Natural; Expected : OctetBuffer; Bits : Natural) is
      begin
         if Required_Bits /= Req_Bits then
            Fail (Name & ": REQUIRED_BITS" & Natural'Image (Required_Bits));
         end if;
         if Expected'Length /= (Bits + 7) / 8 then
            Fail (Name & ": row length");
         end if;
         Round_Trip (Name, V, Expected, Bits, 0);
         Round_Trip (Name, V, Expected, Bits, 3);
      end Row;

      procedure Reject (Name : String; V : T; Err : Integer) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8);
         R : ASN1_RESULT;
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= 0 then
            Fail (Name & ": reject" & Integer'Image (R.ErrorCode) & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": reject exception");
      end Reject;
   end Rows;

   --  WS's decoder writes the whole value (`val` is out): adapt it to the in out formal
   procedure WS_Decode (V : in out WS; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      WS_ACN_Decode_aux (V, S, R);
   end WS_Decode;

   package W1_Rows is new Rows (W1, W1_REQUIRED_BITS_FOR_ACN_ENCODING, W1_ACN_Encode_aux, W1_ACN_Decode_aux,
                                W1_Equal, W1_Init);
   package InA_Rows is new Rows (InA, InA_REQUIRED_BITS_FOR_ACN_ENCODING, InA_ACN_Encode_aux, InA_ACN_Decode_aux,
                                 InA_Equal, InA_Init);
   package WS_Rows is new Rows (WS, WS_REQUIRED_BITS_FOR_ACN_ENCODING, WS_ACN_Encode_aux, WS_Decode,
                                WS_Equal, WS_Init);
   package W3L_Rows is new Rows (W3L, W3L_REQUIRED_BITS_FOR_ACN_ENCODING, W3L_ACN_Encode_aux, W3L_ACN_Decode_aux,
                                 W3L_Equal, W3L_Init);
   package WCC_Rows is new Rows (WCC, WCC_REQUIRED_BITS_FOR_ACN_ENCODING, WCC_ACN_Encode_aux, WCC_ACN_Decode_aux,
                                 WCC_Equal, WCC_Init);
   package WL_Rows is new Rows (WL, WL_REQUIRED_BITS_FOR_ACN_ENCODING, WL_ACN_Encode_aux, WL_ACN_Decode_aux,
                                WL_Equal, WL_Init);
   package WR_Rows is new Rows (WR, WR_REQUIRED_BITS_FOR_ACN_ENCODING, WR_ACN_Encode_aux, WR_ACN_Decode_aux,
                                WR_Equal, WR_Init);
   package WU_Rows is new Rows (WU, WU_REQUIRED_BITS_FOR_ACN_ENCODING, WU_ACN_Encode_aux, WU_ACN_Decode_aux,
                                WU_Equal, WU_Init);
   package WB_Rows is new Rows (WB, WB_REQUIRED_BITS_FOR_ACN_ENCODING, WB_ACN_Encode_aux, WB_ACN_Decode_aux,
                                WB_Equal, WB_Init);
   package Pdu_Rows is new Rows (Pdu, Pdu_REQUIRED_BITS_FOR_ACN_ENCODING, Pdu_ACN_Encode_aux, Pdu_ACN_Decode_aux,
                                 Pdu_Equal, Pdu_Init);

   WB_Value : constant WB := (c => (kind => x_PRESENT, x => 4), k => 3);
begin
   W1_Rows.Row ("W1", (c => (kind => y_PRESENT, y => True), k => 5), 5, (1 => 16#A8#), 5);
   InA_Rows.Row ("InA", (c => (kind => y_PRESENT, y => True), k => 5), 5, (1 => 16#A8#), 5);
   W1_Rows.Reject ("W1 x", (c => (kind => x_PRESENT, x => 3), k => 5), ERR_W1_2);

   WS_Rows.Row ("WS", (c => (kind => o_PRESENT, o => (Length => 2, Data => (16#AB#, 16#CD#, 0, 0))), k => 5),
                21, (16#55#, 16#E6#, 16#A8#), 21);

   W3L_Rows.Row ("W3L", (i => (c => (kind => y_PRESENT, y => False), k => 9), z => True), 6, (1 => 16#4C#), 6);
   W3L_Rows.Reject ("W3L x", (i => (c => (kind => x_PRESENT, x => 0), k => 9), z => True), ERR_W3L_2);

   WCC_Rows.Row ("WCC u", (kind => u_PRESENT, u => (kind => y_PRESENT, y => True)), 3, (1 => 16#40#), 2);
   WCC_Rows.Row ("WCC v", (kind => v_PRESENT, v => 2), 3, (1 => 16#C0#), 3);

   WL_Rows.Row ("WL", (Length => 2, Data => ((kind => y_PRESENT, y => True), (kind => y_PRESENT, y => False))),
                3, (1 => 16#C0#), 3);
   WL_Rows.Reject ("WL x", (Length => 2, Data => ((kind => y_PRESENT, y => True), (kind => x_PRESENT, x => 1))),
                   ERR_WL_2);

   WR_Rows.Row ("WR w", (h => 7, c => (kind => w_PRESENT, w => 2)), 6, (1 => 16#F8#), 6);
   WR_Rows.Row ("WR y", (h => 1, c => (kind => y_PRESENT, y => True)), 6, (1 => 16#28#), 5);
   WR_Rows.Reject ("WR x", (h => 5, c => (kind => x_PRESENT, x => 1)), ERR_WR_2);

   WU_Rows.Row ("WU y", (h => 2, c => (kind => y_PRESENT, y => True)), 7, (1 => 16#58#), 5);
   WU_Rows.Row ("WU x", (h => 0, c => (kind => x_PRESENT, x => 5)), 7, (1 => 16#0A#), 7);
   WU_Rows.Reject ("WU w", (h => 0, c => (kind => w_PRESENT, w => 3)), ERR_WU_2);

   WB_Rows.Row ("WB", WB_Value, 7, (1 => 16#86#), 7);
   Pdu_Rows.Row ("Pdu", (o => WB_Value, z => True), 9, (16#86#, 16#80#), 9);
   WB_Rows.Reject ("WB big", (c => (kind => big_PRESENT, big => (Length => 1, Data => (others => 16#11#))), k => 3),
                   ERR_WB_2);
   Ada.Text_IO.Put_Line ("025 wire test (Ada) done");
end Wire_Test;

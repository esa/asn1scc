--  Checks of 025.asn1 / 025.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 246): the rows of 025_wire_test.c with the same expected bytes (Ada and C write the same ACN bits).
--  Each value is encoded with the _aux encoder from bit 0 into a stream of exactly REQUIRED_BYTES and from bit 3 into
--  one of (3 + REQUIRED_BITS + 7) / 8 octets: success, end bit position and bytes pinned (from bit 3 the bit-0 bytes
--  shifted by 3; the octets after the end stay zero), REQUIRED_BITS pinned; then decoded from the same stream holding
--  only the written octets (Equal, end position). Rejected rows: a value that selects an ABSENT alternative; the Ada
--  _aux encoder validates its value first, so it fails with the validator's code and writes nothing (position 0);
--  streams whose determinant / index / size field selects an ABSENT alternative or a size outside the pushed SIZE:
--  the CHOICE's code, the position right after that field. Argument: the mode (--acn-v2 or none).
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
      procedure Decode_Reject (Name : String; Src : OctetBuffer; Err : Integer; Pos : Natural);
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

      --  decode Src, zero-padded to exactly REQUIRED_BYTES: failure, error code Err, position Pos
      procedure Decode_Reject (Name : String; Src : OctetBuffer; Err : Integer; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8);
         D : T := Init;
         R : ASN1_RESULT;
      begin
         S.Buffer (1 .. Src'Length) := Src;
         Decode (D, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": decode reject" & Integer'Image (R.ErrorCode) & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": decode reject exception");
      end Decode_Reject;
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
   package WD_Rows is new Rows (WD, WD_REQUIRED_BITS_FOR_ACN_ENCODING, WD_ACN_Encode_aux, WD_ACN_Decode_aux,
                                WD_Equal, WD_Init);
   package WP_Rows is new Rows (WP, WP_REQUIRED_BITS_FOR_ACN_ENCODING, WP_ACN_Encode_aux, WP_ACN_Decode_aux,
                                WP_Equal, WP_Init);
   package WZ_Rows is new Rows (WZ, WZ_REQUIRED_BITS_FOR_ACN_ENCODING, WZ_ACN_Encode_aux, WZ_ACN_Decode_aux,
                                WZ_Equal, WZ_Init);
   package WQ_Rows is new Rows (WQ, WQ_REQUIRED_BITS_FOR_ACN_ENCODING, WQ_ACN_Encode_aux, WQ_ACN_Decode_aux,
                                WQ_Equal, WQ_Init);
   package WF_Rows is new Rows (WF, WF_REQUIRED_BITS_FOR_ACN_ENCODING, WF_ACN_Encode_aux, WF_ACN_Decode_aux,
                                WF_Equal, WF_Init);
   package W2P_Rows is new Rows (W2P, W2P_REQUIRED_BITS_FOR_ACN_ENCODING, W2P_ACN_Encode_aux, W2P_ACN_Decode_aux,
                                 W2P_Equal, W2P_Init);

   --  runWireTests.sh passes the mode. The CHOICE's decode error codes: ERR_ACN_DECODE_WD_C, _WP_C, _WZ_C_O (legacy
   --  607 / 702 / 772); --acn-v2 declares them in the package body (specialised functions): 599 / 700 / 776. Ada keeps
   --  the arm of the ABSENT alternative x with the CHOICE's code (C drops it: ERR_INVALID_ENUM_VALUE for WD)
   V2 : constant Boolean := Ada.Command_Line.Argument_Count > 0 and then Ada.Command_Line.Argument (1) = "--acn-v2";
   function M (Legacy, Acn_V2 : Integer) return Integer is (if V2 then Acn_V2 else Legacy);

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

   --  WD: ENUMERATED determinant (tag), x ABSENT: the bytes of valid values stay, REQUIRED_BITS 9 -> 8; a tag that
   --  selects x is rejected right after the tag (was decoded, then rejected by the validator at the end)
   WD_Rows.Row ("WD y", (c => (kind => y_PRESENT, y => True), k => 5), 8, (1 => 16#6A#), 7);
   WD_Rows.Row ("WD w", (c => (kind => w_PRESENT, w => 2), k => 3), 8, (1 => 16#A3#), 8);
   WD_Rows.Decode_Reject ("WD tag x", (1 => 16#0A#), M (607, 599), 2);
   WD_Rows.Reject ("WD x", (c => (kind => x_PRESENT, x => 1), k => 5), ERR_WD_2);
   --  WP: present-when on an ACN field s, x ABSENT: REQUIRED_BITS 10 -> 9; s = 1 (x) and s = 4 (none) rejected after s
   WP_Rows.Row ("WP y", (c => (kind => y_PRESENT, y => True), k => 5), 9, (1 => 16#55#), 8);
   WP_Rows.Row ("WP w", (c => (kind => w_PRESENT, w => 1), k => 9), 9, (16#6C#, 16#80#), 9);
   WP_Rows.Decode_Reject ("WP s=1", (16#25#, 0), M (702, 700), 3);
   WP_Rows.Decode_Reject ("WP s=4", (16#85#, 0), M (702, 700), 3);
   --  WZ: size determinant n of an alternative whose SIZE the push fixes to 2: REQUIRED_BITS 41 -> 25; n = 3 rejected
   WZ_Rows.Row ("WZ o", (c => (kind => o_PRESENT, o => (Length => 2, Data => (16#AB#, 16#CD#, 0, 0))), k => 5), 25,
                (16#25#, 16#5E#, 16#6A#, 16#80#), 25);
   WZ_Rows.Row ("WZ y", (c => (kind => y_PRESENT, y => True), k => 2), 25, (16#0C#, 16#80#), 10);
   WZ_Rows.Decode_Reject ("WZ n=3", (16#30#, 0, 0, 0), M (772, 776), 5);
   --  WQ: four alternatives, x ABSENT: y / w / v renumbered 0 / 1 / 2 (2 bits; were 01 / 10 / 11), index 3 rejected
   WQ_Rows.Row ("WQ v", (c => (kind => v_PRESENT, v => 0), k => 7), 8, (1 => 16#9C#), 6);
   WQ_Rows.Row ("WQ w", (c => (kind => w_PRESENT, w => 3), k => 0), 8, (1 => 16#70#), 8);
   WQ_Rows.Decode_Reject ("WQ index 3", (1 => 16#C0#), ERR_ACN_DECODE_WQ_C, 2);
   --  WF: alternative a merged as before (pushed opt PRESENT vs ACN present-when), y ABSENT / o (SIZE(2)) applied:
   --  REQUIRED_BITS 21 (master 40)
   WF_Rows.Row ("WF o", (c => (kind => o_PRESENT, o => (Length => 2, Data => (16#AB#, 16#CD#, 0, 0))), k => 5), 21,
                (16#D5#, 16#E6#, 16#A8#), 21);
   WF_Rows.Row ("WF a", (c => (kind => a_PRESENT, a => (opt => 2, b => True, Exist => (opt => 1))), k => 3), 21,
                (16#69#, 16#80#), 9);
   WF_Rows.Reject ("WF y", (c => (kind => y_PRESENT, y => True), k => 3), ERR_WF_2);
   --  W2P: x PRESENT and y PRESENT in one clause: c keeps master's encoding (REQUIRED_BITS 10)
   W2P_Rows.Row ("W2P absent", (c => (kind => z_PRESENT, z => 0), Exist => (c => 0)), 10, (1 => 16#00#), 1);
   W2P_Rows.Reject ("W2P x", (c => (kind => x_PRESENT, x => 3), Exist => (c => 1)), ERR_W2P_2);
   --  WDD [size deduced]: the element keeps master's merge (index + 7 bits): {y:127} = FF in 8 bits, REQUIRED_BITS 27
   --  (encode only: a 'size deduced' decoder takes the count from the end of a stream of exactly the encoded length,
   --  which the _aux precondition does not admit)
   declare
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((WDD_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8);
      R : ASN1_RESULT;
      V : WDD := WDD_Init;
   begin
      V.Length := 1;
      V.Data (1) := (kind => y_PRESENT, y => 127);
      WDD_ACN_Encode_aux (V, S, R);
      if WDD_REQUIRED_BITS_FOR_ACN_ENCODING /= 27 or else not R.Success or else S.Current_Bit_Pos /= 8
        or else S.Buffer (1) /= 16#FF#
      then
         Fail ("WDD");
      end if;
   end;
   Ada.Text_IO.Put_Line ("025 wire test (Ada) done");
end Wire_Test;

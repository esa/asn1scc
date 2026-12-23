--  Checks of 060.asn1 with 060_lib and 060_mid in Ada (run by v4Tests/scripts/runWireTests.sh, with -typePrefix T_ and, without
--  the T_ of the names below, without a prefix; legacy and --acn-v2; Issue 510): the rows of 060_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_64;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_names; use acn_wire_names;
with acn_wire_names_lib; use acn_wire_names_lib;
with acn_wire_names_mid; use acn_wire_names_mid;
procedure Wire_Test is

   A20 : constant String := (1 .. 20 => 'A');
   Z   : constant Character := Character'Val (0);

   procedure Check (Row : String; Good : Boolean) is
   begin
      if not Good then
         Ada.Text_IO.Put_Line ("FAILED: " & Row);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   --  the octets of the characters of Str
   function Msg (Str : String) return OctetBuffer is
      R : OctetBuffer (1 .. Str'Length);
   begin
      for I in R'Range loop
         R (I) := Character'Pos (Str (Str'First + I - 1));
      end loop;
      return R;
   end Msg;

   function C (V : Natural) return Character is (Character'Val (V));

   --  decodes the message, encodes the value: the same message
   generic
      type TT is private;
      Req_Bytes : Positive;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   function Get (Row, Str : String) return TT;

   function Get (Row, Str : String) return TT is
      V  : TT := Init;
      S  : adaasn1rtl.encoding.Bitstream :=
        (Size_In_Bytes => Str'Length, Buffer => Msg (Str), Current_Bit_Pos => 0, End_Bit_Pos => 8 * Str'Length, Align_Origin => 0,
         others => <>);
      S2 : adaasn1rtl.encoding.Bitstream :=
        (Size_In_Bytes => Req_Bytes, Buffer => (others => 0), Current_Bit_Pos => 0, End_Bit_Pos => 8 * Req_Bytes, Align_Origin => 0,
         others => <>);
      R  : ASN1_RESULT;
   begin
      Dec (V, S, R);
      Check (Row & ": decoding", R.Success and then S.Current_Bit_Pos = 8 * Str'Length);
      Enc (V, S2, R);
      Check (Row & ": encoding", R.Success and then S2.Current_Bit_Pos = 8 * Str'Length
             and then S2.Buffer (1 .. Str'Length) = Msg (Str));
      return V;
   end Get;

   function A1 is new Get (T_A1, T_A1_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A1_Init, T_A1_ACN_Encode_aux, T_A1_ACN_Decode_aux);
   function A2 is new Get (T_A2, T_A2_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A2_Init, T_A2_ACN_Encode_aux, T_A2_ACN_Decode_aux);
   function A3 is new Get (T_A3, T_A3_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A3_Init, T_A3_ACN_Encode_aux, T_A3_ACN_Decode_aux);
   function A4 is new Get (T_A4, T_A4_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A4_Init, T_A4_ACN_Encode_aux, T_A4_ACN_Decode_aux);
   function A5 is new Get (T_A5, T_A5_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A5_Init, T_A5_ACN_Encode_aux, T_A5_ACN_Decode_aux);
   function A6 is new Get (T_A6, T_A6_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A6_Init, T_A6_ACN_Encode_aux, T_A6_ACN_Decode_aux);
   function A7 is new Get (T_A7, T_A7_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A7_Init, T_A7_ACN_Encode_aux, T_A7_ACN_Decode_aux);
   function A8 is new Get (T_A8, T_A8_REQUIRED_BYTES_FOR_ACN_ENCODING, T_A8_Init, T_A8_ACN_Encode_aux, T_A8_ACN_Decode_aux);
   function L1 is new Get (T_L1, T_L1_REQUIRED_BYTES_FOR_ACN_ENCODING, T_L1_Init, T_L1_ACN_Encode_aux, T_L1_ACN_Decode_aux);
   function L2 is new Get (T_L2, T_L2_REQUIRED_BYTES_FOR_ACN_ENCODING, T_L2_Init, T_L2_ACN_Encode_aux, T_L2_ACN_Decode_aux);
   function L3 is new Get (T_L3, T_L3_REQUIRED_BYTES_FOR_ACN_ENCODING, T_L3_Init, T_L3_ACN_Encode_aux, T_L3_ACN_Decode_aux);
   function L4 is new Get (T_L4, T_L4_REQUIRED_BYTES_FOR_ACN_ENCODING, T_L4_Init, T_L4_ACN_Encode_aux, T_L4_ACN_Decode_aux);
   function M1 is new Get (T_M1, T_M1_REQUIRED_BYTES_FOR_ACN_ENCODING, T_M1_Init, T_M1_ACN_Encode_aux, T_M1_ACN_Decode_aux);

   B102 : constant String := C (1) & C (2);
begin
   Check ("A1 x", A1 ("A1 x", C (0) & C (5) & C (2)).v.x = 5);
   Check ("A1 y", A1 ("A1 y", C (1) & B102 & C (0)).v.y = 16#102#);
   Check ("A1 z", T_A1_v_selection'Pos (A1 ("A1 z", C (2) & C (1)).v.kind) = 2);
   Check ("L1 a", L1 ("L1 a", C (3) & C (5)).v.a = 5);
   Check ("L1 b", L1 ("L1 b", C (9) & B102).v.b = 16#102#);
   Check ("L2 a", L2 ("L2 a", A20 & Z & C (5)).v.a = 5);
   Check ("L2 b", L2 ("L2 b", 'B' & Z & B102).v.b = 16#102#);
   Check ("M1 c", M1 ("M1 c", C (0) & C (0) & C (5)).v.c = 5);
   Check ("M1 d", T_M1_v_selection'Pos (M1 ("M1 d", C (0) & C (1)).v.kind) = 1);
   Check ("A2 a", A2 ("A2 a", C (3) & C (5) & C (2)).v.a = 5);
   Check ("A2 b", A2 ("A2 b", C (9) & B102 & C (1)).v.b = 16#102#);
   Check ("A3 a", A3 ("A3 a", C (3) & C (5) & C (2)).v.a = 5);
   Check ("A3 b", A3 ("A3 b", C (9) & B102 & C (1)).v.b = 16#102#);
   Check ("A4 c", A4 ("A4 c", C (3) & C (0) & C (0) & C (5) & C (6) & C (2)).w.c = 6);
   Check ("A4 d", A4 ("A4 d", C (9) & C (0) & C (1) & B102 & C (1)).v.b = 16#102#);
   Check ("A5 a", A5 ("A5 a", C (3) & C (5)).v.a = 5);
   Check ("A5 b", A5 ("A5 b", C (9) & B102).v.b = 16#102#);
   Check ("A6 a", A6 ("A6 a", A20 & Z & C (5) & "XYZ" & Z).k = "XYZ" & Z);
   Check ("A6 b", A6 ("A6 b", 'B' & Z & B102 & 'X' & Z).v.b = 16#102#);
   Check ("A7 a", A7 ("A7 a", "AAA" & Z & C (5) & A20 & Z).k = A20 & Z);
   Check ("A7 b", A7 ("A7 b", 'B' & Z & B102 & 'X' & Z).v.b = 16#102#);
   Check ("A8", A8 ("A8", C (1) & C (5) & C (6)).v.a = 5);
   Check ("L3", L3 ("L3", C (3) & C (5) & B102).v.b = 16#102#);
   Check ("L4 lo", L4 ("L4 lo", C (0) & C (5)).v.lo = 5);
   Check ("L4 hi", T_L4_v_selection'Pos (L4 ("L4 hi", (1 => C (1))).v.kind) = 1);
   Ada.Text_IO.Put_Line ("acn-wire/060 (Ada) done");
end Wire_Test;

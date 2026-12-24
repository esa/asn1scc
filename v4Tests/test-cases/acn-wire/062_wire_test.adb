--  Checks of 062.asn1 with 062_lib and 062_spec.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, with -typePrefix T_ and, without
--  the T_ of the names below, without a prefix; legacy and --acn-v2; Issues 514, 517, 519, 522): the rows of 062_wire_test.c. The lines
--  marked SPEC (--acn-v2 only) are removed for legacy ACN.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_64;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_modules; use acn_wire_modules;
with acn_wire_modules_lib;
with acn_wire_modules_top; use acn_wire_modules_top;
with acn_wire_spec;  --  SPEC
with acn_wire_spec_lib;  --  SPEC
procedure Wire_Test is

   package Lib renames acn_wire_modules_lib;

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

   function Rec is new Get
     (acn_wire_modules.T_Rec, acn_wire_modules.T_Rec_REQUIRED_BYTES_FOR_ACN_ENCODING, acn_wire_modules.T_Rec_Init, acn_wire_modules.T_Rec_ACN_Encode_aux, acn_wire_modules.T_Rec_ACN_Decode_aux);
   function Rec_L is new Get
     (Lib.T_Rec, Lib.T_Rec_REQUIRED_BYTES_FOR_ACN_ENCODING, Lib.T_Rec_Init, Lib.T_Rec_ACN_Encode_aux, Lib.T_Rec_ACN_Decode_aux);
   function P1 is new Get
     (T_P1, T_P1_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P1_Init, T_P1_ACN_Encode_aux, T_P1_ACN_Decode_aux);
   function P2 is new Get
     (T_P2, T_P2_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P2_Init, T_P2_ACN_Encode_aux, T_P2_ACN_Decode_aux);
   function P3 is new Get
     (T_P3, T_P3_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P3_Init, T_P3_ACN_Encode_aux, T_P3_ACN_Decode_aux);
   function P4 is new Get
     (T_P4, T_P4_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P4_Init, T_P4_ACN_Encode_aux, T_P4_ACN_Decode_aux);
   function P5 is new Get
     (T_P5, T_P5_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P5_Init, T_P5_ACN_Encode_aux, T_P5_ACN_Decode_aux);
   function T1 is new Get
     (T_T1, T_T1_REQUIRED_BYTES_FOR_ACN_ENCODING, T_T1_Init, T_T1_ACN_Encode_aux, T_T1_ACN_Decode_aux);
   procedure Spc_Dec (V : in out acn_wire_spec.T_Spc; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is  --  SPEC
   begin  --  SPEC
      acn_wire_spec.T_Spc_ACN_Decode_aux (V, S, R);  --  SPEC
   end Spc_Dec;  --  SPEC
   function Spc is new Get  --  SPEC
     (acn_wire_spec.T_Spc, acn_wire_spec.T_Spc_REQUIRED_BYTES_FOR_ACN_ENCODING, acn_wire_spec.T_Spc_Init, acn_wire_spec.T_Spc_ACN_Encode_aux, Spc_Dec);  --  SPEC
   procedure Spc_L_Dec (V : in out acn_wire_spec_lib.T_Spc; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is  --  SPEC
   begin  --  SPEC
      acn_wire_spec_lib.T_Spc_ACN_Decode_aux (V, S, R);  --  SPEC
   end Spc_L_Dec;  --  SPEC
   function Spc_L is new Get  --  SPEC
     (acn_wire_spec_lib.T_Spc, acn_wire_spec_lib.T_Spc_REQUIRED_BYTES_FOR_ACN_ENCODING, acn_wire_spec_lib.T_Spc_Init, acn_wire_spec_lib.T_Spc_ACN_Encode_aux, Spc_L_Dec);  --  SPEC

   B102 : constant String := C (1) & C (2);
   B304 : constant String := C (3) & C (4);
begin
   Check ("Rec v", Rec ("Rec", C (2) & C (1) & B102 & C (5)).v.Data (2) = 2);
   Check ("Rec w", Rec ("Rec", C (2) & C (1) & B102 & C (5)).w.k = 5);
   Check ("LIB Rec v", Rec_L ("LIB Rec", B102 & B102 & B304).v.Data (1) = 16#102#);
   Check ("LIB Rec w", Rec_L ("LIB Rec", B102 & B102 & B304).w.k = 16#304#);
   Check ("P1 x", P1 ("P1 x", C (0) & C (5) & C (6)).u.x = 6);
   Check ("P1 y", P1 ("P1 y", C (1) & B102 & B304).u.y = 16#304#);
   Check ("P2 a", P2 ("P2 a", C (3) & C (5) & C (2)).v.a = 5);
   Check ("P2 b", P2 ("P2 b", C (9) & B102 & C (0)).v.b = 16#102#);
   Check ("P3 x", P3 ("P3 x", 'A' & Z & C (2) & C (5) & C (7) & C (8)).l.Data (2) = 8);
   Check ("P3 y", P3 ("P3 y", 'B' & Z & C (0) & B102).v.y = 16#102#);
   Check ("P4 x", P4 ("P4 x", C (0) & C (5) & C (6)).w.v.x = 5);
   Check ("P4 y", P4 ("P4 y", C (1) & B102 & C (6)).w.v.y = 16#102#);
   Check ("T1 x", T1 ("T1 x", C (0) & C (5) & C (6) & C (7)).w.v.x = 7);
   Check ("T1 y", T1 ("T1 y", C (1) & B102 & C (6) & B304).w.v.y = 16#304#);
   Check ("Disc", T_Disc'Pos (own_disc) = 2 and then Lib.T_Disc'Pos (Lib.lib_disc) = 0);
   Check ("P5 lo", P5 ("P5 lo", C (0) & C (5)).v.lo = 5);
   Check ("P5 hi", P5 ("P5 hi", C (1) & B102).v.hi = 16#102#);
   Check ("Spc", Spc ("Spc", C (0) & C (5)).z.k = 5);  --  SPEC
   Check ("SPEC-LIB Spc", Spc_L ("SPEC-LIB Spc", C (0) & B102).z.k = 16#102#);  --  SPEC
   Ada.Text_IO.Put_Line ("acn-wire/062 (Ada) done");
end Wire_Test;

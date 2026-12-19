--  Checks of 043.asn1 / 043.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 449): the rows of 043_wire_test.c. An ACN-inserted ENUMERATED field without properties of its own is
--  written as the component x of the same type next to it. Every row is encoded from bit 0 and from bit 3 (8 for the
--  types that align) into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and bits pinned,
--  nothing after the end; decoded from those octets (Equal, end bit). Rejection rows: failure, the error code and the
--  stream position. Wire_Mode (written by runWireTests.sh) names the code of an encoder that rejects consumers wanting
--  different values of one field (legacy: the field's update code, --acn-v2: ERR_ACN_DET_CONSISTENCY_MISMATCH).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_enum_field; use acn_wire_enum_field;
with Wire_Mode;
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

   package R1 is new Rows (T1, T1_REQUIRED_BITS_FOR_ACN_ENCODING, T1_Init, T1_ACN_Encode_aux, T1_ACN_Decode_aux, T1_Equal);
   package R2 is new Rows (T2, T2_REQUIRED_BITS_FOR_ACN_ENCODING, T2_Init, T2_ACN_Encode_aux, T2_ACN_Decode_aux, T2_Equal);
   package R2B is new Rows (T2B, T2B_REQUIRED_BITS_FOR_ACN_ENCODING, T2B_Init, T2B_ACN_Encode_aux, T2B_ACN_Decode_aux, T2B_Equal);
   package R2C is new Rows (T2C, T2C_REQUIRED_BITS_FOR_ACN_ENCODING, T2C_Init, T2C_ACN_Encode_aux, T2C_ACN_Decode_aux, T2C_Equal);
   package R2D is new Rows (T2D, T2D_REQUIRED_BITS_FOR_ACN_ENCODING, T2D_Init, T2D_ACN_Encode_aux, T2D_ACN_Decode_aux, T2D_Equal);
   package R3 is new Rows (T3, T3_REQUIRED_BITS_FOR_ACN_ENCODING, T3_Init, T3_ACN_Encode_aux, T3_ACN_Decode_aux, T3_Equal);
   package R3B is new Rows (T3B, T3B_REQUIRED_BITS_FOR_ACN_ENCODING, T3B_Init, T3B_ACN_Encode_aux, T3B_ACN_Decode_aux, T3B_Equal);
   package R3C is new Rows (T3C, T3C_REQUIRED_BITS_FOR_ACN_ENCODING, T3C_Init, T3C_ACN_Encode_aux, T3C_ACN_Decode_aux, T3C_Equal);
   package R4 is new Rows (T4, T4_REQUIRED_BITS_FOR_ACN_ENCODING, T4_Init, T4_ACN_Encode_aux, T4_ACN_Decode_aux, T4_Equal);
   package R5 is new Rows (T5, T5_REQUIRED_BITS_FOR_ACN_ENCODING, T5_Init, T5_ACN_Encode_aux, T5_ACN_Decode_aux, T5_Equal);
   package R5B is new Rows (T5B, T5B_REQUIRED_BITS_FOR_ACN_ENCODING, T5B_Init, T5B_ACN_Encode_aux, T5B_ACN_Decode_aux, T5B_Equal);
   package R6 is new Rows (T6, T6_REQUIRED_BITS_FOR_ACN_ENCODING, T6_Init, T6_ACN_Encode_aux, T6_ACN_Decode_aux, T6_Equal);
   package R6B is new Rows (T6B, T6B_REQUIRED_BITS_FOR_ACN_ENCODING, T6B_Init, T6B_ACN_Encode_aux, T6B_ACN_Decode_aux, T6B_Equal);
   package R7 is new Rows (T7, T7_REQUIRED_BITS_FOR_ACN_ENCODING, T7_Init, T7_ACN_Encode_aux, T7_ACN_Decode_aux, T7_Equal);
   package R8 is new Rows (T8, T8_REQUIRED_BITS_FOR_ACN_ENCODING, T8_Init, T8_ACN_Encode_aux, T8_ACN_Decode_aux, T8_Equal);
   package R9 is new Rows (T9, T9_REQUIRED_BITS_FOR_ACN_ENCODING, T9_Init, T9_ACN_Encode_aux, T9_ACN_Decode_aux, T9_Equal);
   package R10 is new Rows (T10, T10_REQUIRED_BITS_FOR_ACN_ENCODING, T10_Init, T10_ACN_Encode_aux, T10_ACN_Decode_aux,
                            T10_Equal);
   package R10B is new Rows (T10B, T10B_REQUIRED_BITS_FOR_ACN_ENCODING, T10B_Init, T10B_ACN_Encode_aux,
                             T10B_ACN_Decode_aux, T10B_Equal);
   package R11 is new Rows (T11, T11_REQUIRED_BITS_FOR_ACN_ENCODING, T11_Init, T11_ACN_Encode_aux, T11_ACN_Decode_aux,
                            T11_Equal);
   package R12 is new Rows (T12, T12_REQUIRED_BITS_FOR_ACN_ENCODING, T12_Init, T12_ACN_Encode_aux, T12_ACN_Decode_aux,
                            T12_Equal);

begin
   --  T1: k E [] is the determinant of item; E [encode-values, pos-int 8] { e1 [5], e2 [7] }: k = x
   declare
      V : T1 := T1_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R1.Row ("T1 e1", V, "00000101 00000011 00000101");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R1.Row ("T1 e2", V, "00000111 00000110 00000111");
      --  k holding the old numbers 0 / 1, a gap and other values: the field's decoder rejects them
      for K of Natural_Array'(0, 1, 6, 8, 255) loop
         declare
            KB : String (1 .. 8);
         begin
            for I in 0 .. 7 loop
               KB (I + 1) := (if (K / 2 ** (7 - I)) mod 2 = 1 then '1' else '0');
            end loop;
            R1.Reject ("T1 k=" & Natural'Image (K), KB & " 00000011 00000101", ERR_ACN_DECODE_T1_K, 8);
         end;
      end loop;
   end;
   --  T2: one k for item <k> (parameter of type E), item2 [determinant k] and inner <k> (forwarded to cc <p>)
   declare
      V : T2 := T2_Init;
   begin
      V.item := C2'(kind => e1_PRESENT, e1 => 1); V.item2 := C'(kind => e1_PRESENT, e1 => 2);
      V.inner.cc := C2'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R2.Row ("T2 e1", V, "00000101 00000001 00000010 00000011 00000101");
      V.item := C2'(kind => e2_PRESENT, e2 => 4); V.item2 := C'(kind => e2_PRESENT, e2 => 5);
      V.inner.cc := C2'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R2.Row ("T2 e2", V, "00000111 00000100 00000101 00000110 00000111");
      --  consumers that want different values of k: the encoder rejects the value
      V.item2 := C'(kind => e1_PRESENT, e1 => 2);
      declare
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (16);
         R : ASN1_RESULT;
      begin
         T2_ACN_Encode_aux (V, S, R);
         if R.Success or else R.ErrorCode /= Wire_Mode.Inconsistent_Code then
            Fail ("T2 inconsistent: success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode));
         end if;
      exception
         when others =>
            Fail ("T2 inconsistent: exception");
      end;
   end;
   --  T2B: k ED [] (ED ::= E, ED [] { e1 [9], e2 [11] }) passed to a parameter of type E: k holds ED's numbers
   declare
      V : T2B := T2B_Init;
   begin
      V.item := C2'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R2B.Row ("T2B e1", V, "00001001 00000011 00001001");
      V.item := C2'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R2B.Row ("T2B e2", V, "00001011 00000110 00001011");
   end;
   --  T2C: k E [] passed to a parameter of type ED: k holds E's numbers
   declare
      V : T2C := T2C_Init;
   begin
      V.item := C3'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R2C.Row ("T2C e1", V, "00000101 00000011 00000101");
      V.item := C3'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R2C.Row ("T2C e2", V, "00000111 00000110 00000111");
   end;
   --  T2D: k ED [] read from inside the component deep (deep [] { item [determinant k] })
   declare
      V : T2D := T2D_Init;
   begin
      V.deep.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R2D.Row ("T2D e1", V, "00001001 00000011 00001001");
      V.deep.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R2D.Row ("T2D e2", V, "00001011 00000110 00001011");
   end;
   --  T3: k EB [], EB ::= E without ACN of its own: E's numbers
   declare
      V : T3 := T3_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R3.Row ("T3 e1", V, "00000101 00000011 00000101");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R3.Row ("T3 e2", V, "00000111 00000110 00000111");
   end;
   --  T3B: k EP [], EP [] { e1 [9] }: the item list of EP replaces E's, e2 is written as its ASN.1 value 1
   declare
      V : T3B := T3B_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R3B.Row ("T3B e1", V, "00001001 00000011 00001001");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R3B.Row ("T3B e2", V, "00000001 00000110 00000001");
   end;
   --  T3C: k GX [], GX ::= GY ::= G, GX [] { g1 [] }, GY [] { g2 [11] }, G [...] { g1 [5], g2 [7] }: merged from the
   --  outer link down (GX's list replaces GY's, its g1 then takes G's 5; g2 is written as its ASN.1 value 1)
   declare
      V : T3C := T3C_Init;
   begin
      V.item := CG'(kind => g1_PRESENT, g1 => 3); V.x := g1;
      R3C.Row ("T3C g1", V, "00000101 00000011 00000101");
      V.item := CG'(kind => g2_PRESENT, g2 => 6); V.x := g2;
      R3C.Row ("T3C g2", V, "00000001 00000110 00000001");
   end;
   --  T4: k EC [], EC [encoding pos-int, size 16] over E's pos-int 8: the outer link's size wins
   declare
      V : T4 := T4_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R4.Row ("T4 e1", V, "00000000 00000101 00000011 00000000 00000101");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R4.Row ("T4 e2", V, "00000000 00000111 00000110 00000000 00000111");
   end;
   --  T5: k PB [] after a BOOLEAN, PB [align-to-next byte] over P [encoding pos-int, size 8] (no encode-values: the
   --  enumeration indexes, X.691 13.1, p2(0) = 0, p1(1) = 1; cycle en1, before the declaration positions): k is
   --  aligned and 8 bits wide
   declare
      V : T5 := T5_Init;
   begin
      V.b := True; V.item := CP'(kind => p1_PRESENT, p1 => 3); V.x := p1;
      R5.Row ("T5 p1", V, "10000000 00000001 00000011 00000001", 8);
      V.b := False; V.item := CP'(kind => p2_PRESENT, p2 => 6); V.x := p2;
      R5.Row ("T5 p2", V, "00000000 00000000 00000110 00000000", 8);
   end;
   --  T5B: k A [] after a BOOLEAN, A [encode-values, pos-int 8, align-to-next byte] { a1 [5], a2 [7] }: aligned
   declare
      V : T5B := T5B_Init;
   begin
      V.b := True; V.item := CA'(kind => a1_PRESENT, a1 => 3); V.x := a1;
      R5B.Row ("T5B a1", V, "10000000 00000101 00000011 00000101", 8);
      V.b := False; V.item := CA'(kind => a2_PRESENT, a2 => 6); V.x := a2;
      R5B.Row ("T5B a2", V, "00000000 00000111 00000110 00000111", 8);
   end;
   --  T6: k E [encoding pos-int, size 8]: properties of its own, nothing of E's ACN (the indexes 0 / 1)
   declare
      V : T6 := T6_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R6.Row ("T6 e1", V, "00000000 00000011 00000101");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R6.Row ("T6 e2", V, "00000001 00000110 00000111");
   end;
   --  T6B: k E [align-to-next byte] after a BOOLEAN: an alignment alone is a property of its own too: aligned 1-bit
   --  index, nothing of E's ACN
   declare
      V : T6B := T6B_Init;
   begin
      V.b := True; V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R6B.Row ("T6B e1", V, "10000000 0 00000011 00000101", 8);
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e2;
      R6B.Row ("T6B e2", V, "10000000 1 00000110 00000111", 8);
   end;
   --  T7: H ::= ENUMERATED { h1(5), h2(1) }, H [encoding pos-int, size 8]: the enumeration indexes h2 = 0, h1 = 1
   declare
      V : T7 := T7_Init;
   begin
      V.item := CH'(kind => h1_PRESENT, h1 => 3); V.x := h1;
      R7.Row ("T7 h1", V, "00000001 00000011 00000001");
      V.item := CH'(kind => h2_PRESENT, h2 => 6); V.x := h2;
      R7.Row ("T7 h2", V, "00000000 00000110 00000000");
   end;
   --  T8: J ::= ENUMERATED { j1(5), j2(9) }, J [encode-values, encoding pos-int, size 8]: the ASN.1 values
   declare
      V : T8 := T8_Init;
   begin
      V.item := CJ'(kind => j1_PRESENT, j1 => 3); V.x := j1;
      R8.Row ("T8 j1", V, "00000101 00000011 00000101");
      V.item := CJ'(kind => j2_PRESENT, j2 => 6); V.x := j2;
      R8.Row ("T8 j2", V, "00001001 00000110 00001001");
   end;
   --  T9: k EK [], EK ::= E (e1): the field has E's items (only the component x is constrained), E's numbers
   declare
      V : T9 := T9_Init;
   begin
      V.item := C'(kind => e1_PRESENT, e1 => 3); V.x := e1;
      R9.Row ("T9 e1", V, "00000101 00000011 00000101");
      V.item := C'(kind => e2_PRESENT, e2 => 6); V.x := e1;
      R9.Row ("T9 e2", V, "00000111 00000110 00000101");
   end;
   --  T10: M ::= ENUMERATED { m1, m2, m3 } (m1 | m2), M [encoding pos-int, size 8]: the indexes; the field holds m3
   declare
      V : T10 := T10_Init;
   begin
      V.item := CM'(kind => m1_PRESENT, m1 => 3); V.x := m1;
      R10.Row ("T10 m1", V, "00000000 00000011 00000000");
      V.item := CM'(kind => m3_PRESENT, m3 => 6); V.x := m2;
      R10.Row ("T10 m3", V, "00000010 00000110 00000001");
      R10.Reject ("T10 k=3", "00000011 00000110 00000001", ERR_ACN_DECODE_T10_K, 8);
   end;
   --  T10B: MV ::= ENUMERATED { v1(0), v2(1), v3(2) } (v1 | v2), MV [encode-values, encoding pos-int, size 8]: the
   --  values; the field holds v3
   declare
      V : T10B := T10B_Init;
   begin
      V.item := CMV'(kind => v1_PRESENT, v1 => 3); V.x := v1;
      R10B.Row ("T10B v1", V, "00000000 00000011 00000000");
      V.item := CMV'(kind => v3_PRESENT, v3 => 6); V.x := v2;
      R10B.Row ("T10B v3", V, "00000010 00000110 00000001");
      R10B.Reject ("T10B k=3", "00000011 00000110 00000001", ERR_ACN_DECODE_T10B_K, 8);
   end;
   --  T11: O ::= ENUMERATED { o1(4) }, O [encode-values] { o1 [3] }: one number, 0 bits for k and x
   declare
      V : T11 := T11_Init;
   begin
      V.item := CO'(kind => o1_PRESENT, o1 => 3); V.x := o1;
      R11.Row ("T11 o1", V, "00000011");
   end;
   --  T12: HU ::= ENUMERATED { u1(5), u2(1) } without ACN properties: the enumeration indexes in 1 bit (u2 0, u1 1)
   declare
      V : T12 := T12_Init;
   begin
      V.item := CU'(kind => u1_PRESENT, u1 => 3); V.x := u1;
      R12.Row ("T12 u1", V, "1 00000011 1");
      V.item := CU'(kind => u2_PRESENT, u2 => 6); V.x := u2;
      R12.Row ("T12 u2", V, "0 00000110 0");
   end;
   if not Failed then
      Ada.Text_IO.Put_Line ("043 wire rows OK");
   end if;
end Wire_Test;

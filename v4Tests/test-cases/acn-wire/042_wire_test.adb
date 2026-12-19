--  Checks of 042.asn1 / 042.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 435): the rows of 042_wire_test.c. The field k holds the position of the selected item (e1 = 0,
--  e2 = 1). Every value of e1 / e2 is encoded from bits 0 and 3 into a stream of exactly (Off + REQUIRED_BITS + 7) / 8
--  octets: success, end bit and bytes pinned, nothing after the end; decoded from those octets (Equal, end bit).
--  Rejection rows: every k = 2 .. 255 followed by valid bits fails with ERR_ACN_DECODE_T_ITEM, the stream after k
--  (every alternative of C cannot fail and the empty SEQUENCE mm after it writes the result: only the decoder's own
--  check after its `when others` stops such a k).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_enum_int; use acn_wire_enum_int;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the first N_Bits bits of B moved to start at bit Off of a buffer of Size octets
   function Shifted (B : OctetBuffer; N_Bits : Natural; Off : Natural; Size : Positive) return OctetBuffer is
      R : OctetBuffer (1 .. Size) := (others => 0);
   begin
      for I in 0 .. N_Bits - 1 loop
         if (B (B'First + I / 8) and Interfaces.Shift_Right (16#80#, I mod 8)) /= 0 then
            R (1 + (I + Off) / 8) := R (1 + (I + Off) / 8) or Interfaces.Shift_Right (16#80#, (I + Off) mod 8);
         end if;
      end loop;
      return R;
   end Shifted;

   --  ERR_ACN_DECODE_T_ITEM (with --acn-v2 it is declared in the package body only, so the number is pinned here)
   Err_Item : constant Integer := 42;

   function Size_For (Off : Natural) return Positive is ((Off + T_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8);

   procedure Row1 (Name : String; V : T; Off : Natural; Bytes : OctetBuffer; N_Bits : Natural) is
      Size : constant Positive := Size_For (Off);
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
      Expected : constant OctetBuffer := Shifted (Bytes, N_Bits, Off, Size);
      D : T := T_Init;
      R : ASN1_RESULT;
      Ctx : constant String := Name & " from bit" & Natural'Image (Off);
   begin
      S.Current_Bit_Pos := Off;
      T_ACN_Encode_aux (V, S, R);
      if not R.Success or else R.ErrorCode /= 0 then
         Fail (Ctx & ": encode");
         return;
      end if;
      if S.Current_Bit_Pos /= Off + N_Bits or else S.Buffer (1 .. Size) /= Expected then
         Fail (Ctx & ": encoded bytes, end" & Natural'Image (S.Current_Bit_Pos));
      end if;
      S.Buffer := (others => 0);
      S.Buffer (1 .. Size) := Expected;
      S.Current_Bit_Pos := Off;
      T_ACN_Decode_aux (D, S, R);
      if not R.Success or else not T_Equal (D, V) or else S.Current_Bit_Pos /= Off + N_Bits then
         Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
      end if;
   exception
      when others =>
         Fail (Ctx & ": exception");
   end Row1;

   procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural) is
   begin
      Row1 (Name, V, 0, Bytes, N_Bits);
      Row1 (Name, V, 3, Bytes, N_Bits);
   end Row;

   type Natural_Array is array (Positive range <>) of Natural;

   --  k followed by 3 bits B (a valid value of either alternative)
   procedure Reject (K : Natural; B : Natural) is
   begin
      for Off of Natural_Array'(0, 3) loop
         declare
            Size : constant Positive := Size_For (Off);
            S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
            D : T := T_Init;
            R : ASN1_RESULT;
            Ctx : constant String := "k=" & Natural'Image (K) & " b=" & Natural'Image (B) & " from bit" & Natural'Image (Off);
         begin
            S.Buffer (1 .. Size) := Shifted ((Asn1Byte (K), Asn1Byte (B * 32)), 11, Off, Size);
            S.Current_Bit_Pos := Off;
            T_ACN_Decode_aux (D, S, R);
            if R.Success or else R.ErrorCode /= Err_Item or else S.Current_Bit_Pos /= Off + 8 then
               Fail (Ctx & ": rejection, success " & Boolean'Image (R.Success) & ", code" & Integer'Image (R.ErrorCode)
                     & ", position" & Natural'Image (S.Current_Bit_Pos));
            end if;
         exception
            when others =>
               Fail (Ctx & ": exception");
         end;
      end loop;
   end Reject;

   V : T;
begin
   for X in 0 .. 3 loop
      V := T_Init;
      V.item := C'(kind => e1_PRESENT, e1 => C_e1 (X));
      Row ("e1" & Natural'Image (X), V, (0, Asn1Byte (X * 64)), 10);
   end loop;
   for X in 0 .. 7 loop
      V := T_Init;
      V.item := C'(kind => e2_PRESENT, e2 => C_e2 (X));
      Row ("e2" & Natural'Image (X), V, (1, Asn1Byte (X * 32)), 11);
   end loop;
   for K in 2 .. 255 loop
      Reject (K, 0);
      Reject (K, 7);
   end loop;
   if not Failed then
      Ada.Text_IO.Put_Line ("042 wire rows OK");
   end if;
end Wire_Test;

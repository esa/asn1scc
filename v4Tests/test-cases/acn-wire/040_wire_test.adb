--  Present-when expressions of 040.acn (Issues 425 / 432; run by v4Tests/scripts/runWireTests.sh, plain, -gnata and
--  the msp430 board (-wordSize 4), legacy and --acn-v2): the checks of 040_wire_test.c. For every value of d, kk
--  (0 .. 15), f, g the encoder alone decides the presence of x1 .. x17 (starting with every component absent, the
--  component whose PRESENT_WHEN_EXP_FAILED code the encoder returns is made present); the accepted value is checked
--  (bytes, decode of the bytes, every single presence flip rejected with that component's code, the encoder after the
--  component). Prints "d u f g <x1 .. x17 presence>", compared with the output of 040_model.py.
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with PWPRINT; use PWPRINT;
procedure Wire_Test is
   use type adaasn1rtl.Asn1Byte;
   use type adaasn1rtl.BIT;
   use type adaasn1rtl.OctetBuffer;
   N : constant := 17;
   type Presence is array (1 .. N) of Boolean;
   Codes : constant array (1 .. N) of Integer :=
     (ERR_ACN_ENCODE_P_X1_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X2_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X3_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X4_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X5_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X6_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X7_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X8_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X9_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X10_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X11_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X12_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X13_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X14_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X15_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X16_PRESENT_WHEN_EXP_FAILED,
      ERR_ACN_ENCODE_P_X17_PRESENT_WHEN_EXP_FAILED);
   Nbytes : constant := P_REQUIRED_BYTES_FOR_ACN_ENCODING;

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   function Img (I : Integer) return String is
      S : constant String := Integer'Image (I);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Bit (B : Boolean) return adaasn1rtl.BIT is (if B then 1 else 0);

   --  the value with presence Pr; a present component is TRUE
   function Make (D, U : Integer; F, G : Boolean; Pr : Presence) return P is
      V : P := P_Init;
   begin
      V.d := P_d (D);
      V.kk := P_kk (U);
      V.f := F;
      V.g := G;
      V.x1 := Pr (1);   V.Exist.x1 := Bit (Pr (1));
      V.x2 := Pr (2);   V.Exist.x2 := Bit (Pr (2));
      V.x3 := Pr (3);   V.Exist.x3 := Bit (Pr (3));
      V.x4 := Pr (4);   V.Exist.x4 := Bit (Pr (4));
      V.x5 := Pr (5);   V.Exist.x5 := Bit (Pr (5));
      V.x6 := Pr (6);   V.Exist.x6 := Bit (Pr (6));
      V.x7 := Pr (7);   V.Exist.x7 := Bit (Pr (7));
      V.x8 := Pr (8);   V.Exist.x8 := Bit (Pr (8));
      V.x9 := Pr (9);   V.Exist.x9 := Bit (Pr (9));
      V.x10 := Pr (10); V.Exist.x10 := Bit (Pr (10));
      V.x11 := Pr (11); V.Exist.x11 := Bit (Pr (11));
      V.x12 := Pr (12); V.Exist.x12 := Bit (Pr (12));
      V.x13 := Pr (13); V.Exist.x13 := Bit (Pr (13));
      V.x14 := Pr (14); V.Exist.x14 := Bit (Pr (14));
      V.x15 := Pr (15); V.Exist.x15 := Bit (Pr (15));
      V.x16 := Pr (16); V.Exist.x16 := Bit (Pr (16));
      V.x17 := Pr (17); V.Exist.x17 := Bit (Pr (17));
      return V;
   end Make;

   function Present (V : P) return Presence is
     (V.Exist.x1 = 1, V.Exist.x2 = 1, V.Exist.x3 = 1, V.Exist.x4 = 1, V.Exist.x5 = 1, V.Exist.x6 = 1,
      V.Exist.x7 = 1, V.Exist.x8 = 1, V.Exist.x9 = 1, V.Exist.x10 = 1, V.Exist.x11 = 1, V.Exist.x12 = 1,
      V.Exist.x13 = 1, V.Exist.x14 = 1, V.Exist.x15 = 1, V.Exist.x16 = 1,
      V.Exist.x17 = 1);

   --  encode V into S; Err = 0 on success, else the error code
   procedure Encode (V : P; S : out adaasn1rtl.encoding.Bitstream; Err : out Integer) is
      R : adaasn1rtl.ASN1_RESULT;
   begin
      S := adaasn1rtl.encoding.BitStream_init (Nbytes);
      --  (the Ada result carries the code of the last check also on success: only Success is read then)
      P_ACN_Encode_aux (V, S, R);
      Err := (if R.Success then 0 elsif R.ErrorCode = 0 then -1 else R.ErrorCode);
   end Encode;

   procedure Row (D, U : Integer; F, G : Boolean) is
      Name  : constant String := Img (D) & " " & Img (U) & " " & Img (Boolean'Pos (F)) & " " & Img (Boolean'Pos (G));
      Pr    : Presence := (others => False);
      Tried : Presence := (others => False);
      S     : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Nbytes);
      Exp   : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Nbytes);
      V     : P;
      Err   : Integer;
      K     : Integer;
      Nbits : Natural;
      Line  : String (1 .. N);

      procedure Put_Bit (B : Boolean) is
         I : constant Natural := Exp.Buffer'First + Nbits / 8;
      begin
         if B then
            Exp.Buffer (I) := Exp.Buffer (I) or adaasn1rtl.Asn1Byte (2 ** (7 - Nbits mod 8));
         end if;
         Nbits := Nbits + 1;
      end Put_Bit;
   begin
      loop
         V := Make (D, U, F, G, Pr);
         Encode (V, S, Err);
         exit when Err = 0;
         K := 0;
         for I in Codes'Range loop
            if Codes (I) = Err then
               K := I;
            end if;
         end loop;
         if K = 0 or else Tried (K) then
            Fail (Name & ": error code" & Integer'Image (Err) & " (component rejected both ways)");
            return;
         end if;
         Tried (K) := True;
         Pr (K) := True;
      end loop;
      --  the bytes
      Exp.Buffer := (others => 0);
      Nbits := 0;
      for I in reverse 0 .. 3 loop
         Put_Bit ((D / 2 ** I) mod 2 = 1);
      end loop;
      for I in reverse 0 .. 3 loop
         Put_Bit ((U / 2 ** I) mod 2 = 1);
      end loop;
      Put_Bit (F);
      Put_Bit (G);
      for I in Pr'Range loop
         if Pr (I) then
            Put_Bit (True);
         end if;
      end loop;
      if S.Current_Bit_Pos /= Nbits or else S.Buffer /= Exp.Buffer then
         Fail (Name & ": encoded" & Natural'Image (S.Current_Bit_Pos) & " bits, expected" & Natural'Image (Nbits));
      end if;
      --  the decode of the bytes
      declare
         W : P := P_Init;
         R : adaasn1rtl.ASN1_RESULT;
      begin
         Exp.Current_Bit_Pos := 0;
         P_ACN_Decode_aux (W, Exp, R);
         if not R.Success then
            Fail (Name & ": decode error" & Integer'Image (R.ErrorCode));
         elsif Exp.Current_Bit_Pos /= Nbits or else Present (W) /= Pr or else Integer (W.d) /= D
           or else Integer (W.kk) /= U or else W.f /= F or else W.g /= G or else not P_Equal (V, W)
         then
            Fail (Name & ": decoded another value, end bit" & Natural'Image (Exp.Current_Bit_Pos));
         end if;
      end;
      --  each flip of one presence is rejected with that component's code, the encoder after the component
      for I in Pr'Range loop
         declare
            Q      : Presence := Pr;
            Before : Natural := 10;
         begin
            Q (I) := not Q (I);
            for J in 1 .. I loop
               if Q (J) then
                  Before := Before + 1;
               end if;
            end loop;
            Encode (Make (D, U, F, G, Q), S, Err);
            if Err /= Codes (I) or else S.Current_Bit_Pos /= Before then
               Fail (Name & ": x" & Img (I) & " flipped: error code" & Integer'Image (Err) & " at bit" &
                     Natural'Image (S.Current_Bit_Pos));
            end if;
         end;
      end loop;
      for I in Pr'Range loop
         Line (I) := (if Pr (I) then '1' else '0');
      end loop;
      Ada.Text_IO.Put_Line (Name & " " & Line);
   exception
      when others => Fail (Name & ": exception");
   end Row;
begin
   for D in 0 .. 15 loop
      for U in 0 .. 15 loop
         for F in Boolean loop
            for G in Boolean loop
               Row (D, U, F, G);
            end loop;
         end loop;
      end loop;
   end loop;
end Wire_Test;

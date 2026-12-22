--  acn-wire/056: rows of 056_model.py on stdin (see 056.asn1 and 056_wire_test.c). The encoder accepts exactly the
--  presence of the model (every single flip is rejected); the decoder finds it again.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_int_real; use acn_wire_int_real;
procedure Wire_Test is

   package Int_IO is new Ada.Text_IO.Integer_IO (Integer_64);
   package UInt_IO is new Ada.Text_IO.Modular_IO (Unsigned_64);

   function Real (M, E : Integer_64) return Long_Float is (Long_Float (M) * 2.0 ** Integer (E));

   --  q and q2: Standard.Float with -slim, else Asn1Real (Long_Float)
   procedure Put (X : out Standard.Float; V : Long_Float) is
   begin
      X := Standard.Float (V);
   end Put;
   procedure Put (X : out Long_Float; V : Long_Float) is
   begin
      X := V;
   end Put;

   procedure Set_Presence (V : in out S; Mask : Unsigned_64) is
      function Bit (K : Natural) return adaasn1rtl.bit is (if (Shift_Right (Mask, K) and 1) = 1 then 1 else 0);
   begin
      V.exist := (x0 => Bit (0), x1 => Bit (1), x2 => Bit (2), x3 => Bit (3), x4 => Bit (4), x5 => Bit (5), x6 => Bit (6),
                  x7 => Bit (7), x8 => Bit (8), x9 => Bit (9), x10 => Bit (10), x11 => Bit (11), x12 => Bit (12), x13 => Bit (13));
   end Set_Presence;

   A, I, M1, E1, M2, E2, M3, E3 : Integer_64;
   U, Mask : Unsigned_64;
   Rows, Failed : Natural := 0;
   V, D : S;
   R : ASN1_RESULT;
begin
   while not Ada.Text_IO.End_Of_File loop
      Int_IO.Get (A);
      Int_IO.Get (I);
      UInt_IO.Get (U);
      Int_IO.Get (M1);
      Int_IO.Get (E1);
      Int_IO.Get (M2);
      Int_IO.Get (E2);
      Int_IO.Get (M3);
      Int_IO.Get (E3);
      UInt_IO.Get (Mask);
      Ada.Text_IO.Skip_Line;
      Rows := Rows + 1;
      V := S_Init;
      V.a := S_a (A);
      V.i := I;
      V.u := U;
      Put (V.q, Real (M1, E1));
      Put (V.q2, Real (M2, E2));
      V.r := Real (M3, E3);
      Set_Presence (V, Mask);
      declare
         BS : adaasn1rtl.encoding.Bitstream (S_REQUIRED_BYTES_FOR_ACN_ENCODING);
      begin
         S_ACN_Encode (V, BS, R);
         if not R.Success then
            Failed := Failed + 1;
            Ada.Text_IO.Put_Line ("row" & Integer'Image (Rows) & " FAILED: encode" & Integer'Image (R.ErrorCode));
         else
            BS.Current_Bit_Pos := 0;
            S_ACN_Decode (D, BS, R);
            if not R.Success or else D.exist /= V.exist then
               Failed := Failed + 1;
               Ada.Text_IO.Put_Line ("row" & Integer'Image (Rows) & " FAILED: decode");
            end if;
         end if;
      end;
      for K in 0 .. 13 loop
         declare
            BS : adaasn1rtl.encoding.Bitstream (S_REQUIRED_BYTES_FOR_ACN_ENCODING);
         begin
            Set_Presence (V, Mask xor Shift_Left (1, K));
            S_ACN_Encode (V, BS, R);
            if R.Success then
               Failed := Failed + 1;
               Ada.Text_IO.Put_Line ("row" & Integer'Image (Rows) & " FAILED: flip" & Integer'Image (K) & " is accepted");
            end if;
         end;
      end loop;
   end loop;
   Ada.Text_IO.Put_Line ("acn-wire/056 (Ada):" & Integer'Image (Rows) & " rows," & Integer'Image (Failed) & " failed");
   if Failed /= 0 or else Rows = 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Wire_Test;

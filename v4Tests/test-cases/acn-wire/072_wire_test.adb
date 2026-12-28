--  Checks of 072.asn1 (run by v4Tests/scripts/runWireTests.sh): every stream has exactly the declared size
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use type Interfaces.Unsigned_64;
with adaasn1rtl; use adaasn1rtl; use type adaasn1rtl.Asn1Int; use type adaasn1rtl.Asn1UInt;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with ACN_WIRE_BOARD; use ACN_WIRE_BOARD;

procedure wire_test is
   Octets : constant Integer := Asn1UInt'Size / 8;
   Failed : Boolean := False;

   procedure Check (Name : String; OK : Boolean) is
   begin
      if not OK then
         Failed := True;
         Put_Line (Name & " FAILED");
      end if;
   end Check;

   procedure Row_I (V : I; Length : Integer) is
      St : Bitstream := BitStream_init (I_REQUIRED_BYTES_FOR_ACN_ENCODING);
      W : I := 0;
      Res : ASN1_RESULT;
   begin
      I_ACN_Encode (V, St, Res);
      Check ("I" & V'Image & ": encoding", Res.Success and St.Current_Bit_Pos = 8 * Length);
      St.Current_Bit_Pos := 0;
      I_ACN_Decode (W, St, Res);
      Check ("I" & V'Image & ": decoding", Res.Success and W = V);
   end Row_I;

   procedure Row_U (V : U; Length : Integer) is
      St : Bitstream := BitStream_init (U_REQUIRED_BYTES_FOR_ACN_ENCODING);
      W : U := 0;
      Res : ASN1_RESULT;
   begin
      U_ACN_Encode (V, St, Res);
      Check ("U" & V'Image & ": encoding", Res.Success and St.Current_Bit_Pos = 8 * Length);
      St.Current_Bit_Pos := 0;
      U_ACN_Decode (W, St, Res);
      Check ("U" & V'Image & ": decoding", Res.Success and W = V);
   end Row_U;

   procedure Row_R (V : R) is
      St : Bitstream := BitStream_init (R_REQUIRED_BYTES_FOR_ACN_ENCODING);
      W : R := 0.0;
      Res : ASN1_RESULT;
   begin
      R_ACN_Encode (V, St, Res);
      Check ("R" & V'Image & ": encoding", Res.Success and St.Current_Bit_Pos <= 8 * R_REQUIRED_BYTES_FOR_ACN_ENCODING);
      St.Current_Bit_Pos := 0;
      R_ACN_Decode (W, St, Res);
      Check ("R" & V'Image & ": decoding", Res.Success and W = V);
   end Row_R;

   procedure Row_B (V : B) is
      St : Bitstream := BitStream_init (B_REQUIRED_BYTES_FOR_ACN_ENCODING);
      W : B := 0;
      Res : ASN1_RESULT;
   begin
      B_ACN_Encode (V, St, Res);
      Check ("B" & V'Image & ": encoding", Res.Success);
      St.Current_Bit_Pos := 0;
      B_ACN_Decode (W, St, Res);
      Check ("B" & V'Image & ": decoding", Res.Success and W = V);
   end Row_B;

   --  Message: the 64 bits of the field; f_decode adds 10
   procedure Row_D (Message : Interfaces.Unsigned_64; Accepted : Boolean; V : D) is
      St : Bitstream := BitStream_init (D_REQUIRED_BYTES_FOR_ACN_ENCODING);
      W : D := (y => 0);
      Res : ASN1_RESULT;
   begin
      for K in 1 .. 8 loop
         St.Buffer (K) := Asn1Byte (Interfaces.Shift_Right (Message, 64 - 8 * K) and 255);
      end loop;
      D_ACN_Decode (W, St, Res);
      Check ("D" & Message'Image & (if Accepted then ": decoding" else ": accepted,"),
             (Res.Success = Accepted) and (if Accepted then D_Equal (W, V)));
   end Row_D;

   --  f_encode doubles the value: more than the 32 bits of the field hold from 2 ** 31 on
   procedure Row_E (V : E; Accepted : Boolean) is
      St : Bitstream := BitStream_init (E_REQUIRED_BYTES_FOR_ACN_ENCODING);
      Res : ASN1_RESULT;
   begin
      E_ACN_Encode (V, St, Res);
      Check ("E" & V.y'Image & (if Accepted then ": encoding" else ": accepted,"), Res.Success = Accepted);
   end Row_E;
begin
   Check ("declared size of I", I_REQUIRED_BYTES_FOR_ACN_ENCODING = 1 + Octets);
   Check ("declared size of U", U_REQUIRED_BYTES_FOR_ACN_ENCODING = 1 + Octets);
   Row_I (5, 2);
   Row_I (I'First, 1 + Octets);
   Row_I (I'Last, 1 + Octets);
   Row_U (5, 2);
   Row_U (U'Last, 1 + Octets);
   Row_R (1.0);
   Row_R (1.0 / 3.0);
   Row_R (-R'Base'Last);
   Row_B (5);
   Row_B (B'Last);
   Row_D (5, True, (y => 15));
   Row_D (4294967285, True, (y => 4294967295));
   Row_D (2 ** 32, False, (y => 0));
   Row_E ((y => 5), True);
   if Octets = 8 then   --  32 bits: Asn1UInt itself does not hold more, in the mapping functions either
      Row_D (4294967286, False, (y => 0));
      Row_D (4294967295, False, (y => 0));
      Row_E ((y => 2 ** 31), False);
   end if;
   Put_Line ("acn-wire/072 (Ada," & Octets'Image & " octets): " & (if Failed then "FAILED" else "passed"));
   if Failed then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end wire_test;

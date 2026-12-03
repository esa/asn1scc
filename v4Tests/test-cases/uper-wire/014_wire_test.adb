--  Issue 249 (cycle i268b): the uPER and ACN decoders of an absent BIT STRING DEFAULT set the DEFAULT (run by
--  v4Tests/scripts/runWireTests.sh with -gnata, legacy and --acn-v2; the rows of 014_wire_test.c). Each row encodes a
--  value whose DEFAULT components are absent (byte-exact: the presence bits are 0), decodes it and checks the decoded
--  DEFAULT, its length in bits and its bits (master printed one byte per Data element, which did not compile).
with Ada.Text_IO;
with Ada.Command_Line;
with Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with init_residue; use init_residue;
procedure Wire_Test is
   use type Interfaces.Unsigned_8;
   Failed : Boolean := False;

   procedure Fail (Row, What : String; Got, Expected : Integer) is
   begin
      Ada.Text_IO.Put_Line
        ("FAILED " & Row & ": " & What & " (got" & Got'Image & ", expected" & Expected'Image & ")");
      Failed := True;
   end Fail;

   type Bits is array (Positive range <>) of adaasn1rtl.BIT;

   function Same (Data : adaasn1rtl.BitArray; Expected : Bits) return Boolean is
      Ok : Boolean := True;
   begin
      for I in Expected'Range loop
         if Data (Data'First + I - Expected'First) /= Expected (I) then
            Ok := False;
         end if;
      end loop;
      return Ok;
   end Same;

   --  encode V (Acn: the ACN codec, else uPER), check the first byte and the number of bits, decode into D
   generic
      type T is private;
      Name : String;
      Cap : Positive;
      with procedure Enc (val : T; bs : in out adaasn1rtl.encoding.Bitstream; result : out ASN1_RESULT);
      with procedure Dec (val : in out T; bs : in out adaasn1rtl.encoding.Bitstream; result : out ASN1_RESULT);
   procedure Round (V : T; D : in out T; Byte0 : Interfaces.Unsigned_8; N_Bits : Natural);

   procedure Round (V : T; D : in out T; Byte0 : Interfaces.Unsigned_8; N_Bits : Natural) is
      Bs  : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Cap);
      Res : ASN1_RESULT;
   begin
      Enc (V, Bs, Res);
      if not Res.Success then
         Fail (Name, "encode", Res.ErrorCode, 0);
      end if;
      if Bs.Current_Bit_Pos /= N_Bits then
         Fail (Name, "encoded bits", Bs.Current_Bit_Pos, N_Bits);
      end if;
      if Bs.Buffer (Bs.Buffer'First) /= Byte0 then
         Fail (Name, "encoded byte 0", Integer (Bs.Buffer (Bs.Buffer'First)), Integer (Byte0));
      end if;
      Bs.Current_Bit_Pos := 0;
      Dec (D, Bs, Res);
      if not Res.Success then
         Fail (Name, "decode", Res.ErrorCode, 0);
      end if;
      if Bs.Current_Bit_Pos /= N_Bits then
         Fail (Name, "decoded bits", Bs.Current_Bit_Pos, N_Bits);
      end if;
   end Round;

   Cap_SB : constant Positive := Natural'Max (SB_REQUIRED_BYTES_FOR_ENCODING, SB_REQUIRED_BYTES_FOR_ACN_ENCODING);
   Cap_SB2 : constant Positive := Natural'Max (SB2_REQUIRED_BYTES_FOR_ENCODING, SB2_REQUIRED_BYTES_FOR_ACN_ENCODING);
   Cap_SB3 : constant Positive := Natural'Max (SB3_REQUIRED_BYTES_FOR_ENCODING, SB3_REQUIRED_BYTES_FOR_ACN_ENCODING);
   Cap_SBH : constant Positive := Natural'Max (SBH_REQUIRED_BYTES_FOR_ENCODING, SBH_REQUIRED_BYTES_FOR_ACN_ENCODING);

   procedure SB_Uper is new Round (SB, "SB uPER", Cap_SB, SB_Encode_aux, SB_Decode_aux);
   procedure SB_Acn is new Round (SB, "SB ACN", Cap_SB, SB_ACN_Encode_aux, SB_ACN_Decode_aux);
   procedure SB2_Uper is new Round (SB2, "SB2 uPER", Cap_SB2, SB2_Encode_aux, SB2_Decode_aux);
   procedure SB2_Acn is new Round (SB2, "SB2 ACN", Cap_SB2, SB2_ACN_Encode_aux, SB2_ACN_Decode_aux);
   procedure SB3_Uper is new Round (SB3, "SB3 uPER", Cap_SB3, SB3_Encode_aux, SB3_Decode_aux);
   procedure SB3_Acn is new Round (SB3, "SB3 ACN", Cap_SB3, SB3_ACN_Encode_aux, SB3_ACN_Decode_aux);
   procedure SBH_Uper is new Round (SBH, "SBH uPER", Cap_SBH, SBH_Encode_aux, SBH_Decode_aux);
   procedure SBH_Acn is new Round (SBH, "SBH ACN", Cap_SBH, SBH_ACN_Encode_aux, SBH_ACN_Decode_aux);

   B101 : constant Bits := (1, 0, 1);
   B1011001110 : constant Bits := (1, 0, 1, 1, 0, 0, 1, 1, 1, 0);
   B101100111 : constant Bits := (1, 0, 1, 1, 0, 0, 1, 1, 1);
   BA5 : constant Bits := (1, 0, 1, 0, 0, 1, 0, 1);
begin
   for Acn in Boolean loop
      declare
         Codec : constant String := (if Acn then "ACN" else "uPER");
      begin
         declare
            V : SB := SB_Init;
            D : SB := SB_Init;
         begin
            V.k := 5;
            V.Exist.b := 0;
            D.b.Length := 16;
            D.b.Data := (others => 0);
            if Acn then SB_Acn (V, D, 16#28#, 5); else SB_Uper (V, D, 16#28#, 5); end if;
            if D.b.Length /= 3 then
               Fail ("SB " & Codec, "b length", D.b.Length, 3);
            elsif not Same (D.b.Data, B101) then
               Fail ("SB " & Codec, "b bits (101)", Integer (D.b.Data (1)), 1);
            end if;
         end;
         declare
            V : SB2 := SB2_Init;
            D : SB2 := SB2_Init;
         begin
            V.Exist.b := 0;
            V.Exist.o := 0;
            D.b.Length := 20;
            D.b.Data := (others => 0);
            if Acn then SB2_Acn (V, D, 0, 2); else SB2_Uper (V, D, 0, 2); end if;
            if D.b.Length /= 10 then
               Fail ("SB2 " & Codec, "b length", D.b.Length, 10);
            elsif not Same (D.b.Data, B1011001110) then
               Fail ("SB2 " & Codec, "b bits (1011001110)", Integer (D.b.Data (1)), 1);
            end if;
            if D.o.Length /= 2 or else D.o.Data (1) /= 16#A1# or else D.o.Data (2) /= 16#B2# then
               Fail ("SB2 " & Codec, "o (A1B2)", D.o.Length, 2);
            end if;
         end;
         declare
            V : SB3 := SB3_Init;
            D : SB3 := SB3_Init;
         begin
            V.Exist.b := 0;
            D.b.Data := (others => 0);
            if Acn then SB3_Acn (V, D, 0, 1); else SB3_Uper (V, D, 0, 1); end if;
            if not Same (D.b.Data, B101100111) then
               Fail ("SB3 " & Codec, "b bits (101100111)", Integer (D.b.Data (1)), 1);
            end if;
         end;
         declare
            V : SBH := SBH_Init;
            D : SBH := SBH_Init;
         begin
            V.Exist.b := 0;
            D.b.Length := 12;
            D.b.Data := (others => 0);
            if Acn then SBH_Acn (V, D, 0, 1); else SBH_Uper (V, D, 0, 1); end if;
            if D.b.Length /= 8 then
               Fail ("SBH " & Codec, "b length ('A5'H)", D.b.Length, 8);
            elsif not Same (D.b.Data, BA5) then
               Fail ("SBH " & Codec, "b bits (A5)", Integer (D.b.Data (1)), 1);
            end if;
         end;
      end;
   end loop;
   if Failed then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Ada.Text_IO.Put_Line ("uper-wire 014 (Ada): absent BIT STRING DEFAULTs decode to the DEFAULT (uPER, ACN) OK");
   end if;
end Wire_Test;

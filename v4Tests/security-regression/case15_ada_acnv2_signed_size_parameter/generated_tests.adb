--  Decodes streams whose twos-complement size field is negative while the field it sizes takes its size through
--  an ACN parameter (or through a field of another SEQUENCE). Every such stream must fail with a non-zero error
--  code and without an exception (with run-time checks and with -gnatp); the encoding of each type's initial
--  value must decode.
with Ada.Text_IO;
with Ada.Exceptions;
with adaasn1rtl;
with TEST_CASE; use TEST_CASE;

procedure Generated_Tests is
   Failures : Natural := 0;
   Fill     : constant adaasn1rtl.Asn1Byte := 16#AB#;

   procedure Report (Name : String; Expect_Ok : Boolean; Res : adaasn1rtl.ASN1_RESULT) is
      Ok : constant Boolean :=
        (if Expect_Ok then Res.Success else not Res.Success and then Res.ErrorCode /= 0);
   begin
      Ada.Text_IO.Put_Line ((if Ok then "PASS " else "FAIL ") & Name & ": Success=" & Boolean'Image (Res.Success)
                            & " ErrorCode=" & Integer'Image (Res.ErrorCode));
      if not Ok then
         Failures := Failures + 1;
      end if;
   end Report;

   procedure Report_Exception (Name : String; E : Ada.Exceptions.Exception_Occurrence) is
   begin
      Ada.Text_IO.Put_Line ("FAIL " & Name & ": exception " & Ada.Exceptions.Exception_Name (E) & " "
                            & Ada.Exceptions.Exception_Message (E));
      Failures := Failures + 1;
   end Report_Exception;

   --  OctP: an OCTET STRING (SIZE(0..127)) sized by a parameter
   procedure Decode_OctP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : OctP_ACN_Stream := (Size_In_Bytes => OctP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => OctP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : OctP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      OctP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_OctP;

   procedure Round_Trip_OctP is
      S   : OctP_ACN_Stream;
      V   : OctP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      OctP_ACN_Encode (OctP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         OctP_ACN_Decode (V, S, Res);
      end if;
      Report ("OctP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("OctP initial value round trip", E);
   end Round_Trip_OctP;

   --  OctMP: an OCTET STRING (SIZE(1..127)) sized by a parameter
   procedure Decode_OctMP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : OctMP_ACN_Stream := (Size_In_Bytes => OctMP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => OctMP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : OctMP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      OctMP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_OctMP;

   procedure Round_Trip_OctMP is
      S   : OctMP_ACN_Stream;
      V   : OctMP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      OctMP_ACN_Encode (OctMP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         OctMP_ACN_Decode (V, S, Res);
      end if;
      Report ("OctMP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("OctMP initial value round trip", E);
   end Round_Trip_OctMP;

   --  OctWP: an OCTET STRING (SIZE(0..32767)) sized by a parameter (16-bit field)
   procedure Decode_OctWP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : OctWP_ACN_Stream := (Size_In_Bytes => OctWP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => OctWP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : OctWP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      OctWP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_OctWP;

   procedure Round_Trip_OctWP is
      S   : OctWP_ACN_Stream;
      V   : OctWP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      OctWP_ACN_Encode (OctWP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         OctWP_ACN_Decode (V, S, Res);
      end if;
      Report ("OctWP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("OctWP initial value round trip", E);
   end Round_Trip_OctWP;

   --  BitP: a BIT STRING (SIZE(0..127)) sized by a parameter
   procedure Decode_BitP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : BitP_ACN_Stream := (Size_In_Bytes => BitP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => BitP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : BitP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      BitP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_BitP;

   procedure Round_Trip_BitP is
      S   : BitP_ACN_Stream;
      V   : BitP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      BitP_ACN_Encode (BitP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         BitP_ACN_Decode (V, S, Res);
      end if;
      Report ("BitP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("BitP initial value round trip", E);
   end Round_Trip_BitP;

   --  BitMP: a BIT STRING (SIZE(2..127)) sized by a parameter
   procedure Decode_BitMP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : BitMP_ACN_Stream := (Size_In_Bytes => BitMP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => BitMP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : BitMP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      BitMP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_BitMP;

   procedure Round_Trip_BitMP is
      S   : BitMP_ACN_Stream;
      V   : BitMP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      BitMP_ACN_Encode (BitMP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         BitMP_ACN_Decode (V, S, Res);
      end if;
      Report ("BitMP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("BitMP initial value round trip", E);
   end Round_Trip_BitMP;

   --  OctL: an OCTET STRING inside a referenced SEQUENCE, sized by a field of the outer SEQUENCE
   procedure Decode_OctL (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : OctL_ACN_Stream := (Size_In_Bytes => OctL_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => OctL_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : OctL;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      OctL_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_OctL;

   procedure Round_Trip_OctL is
      S   : OctL_ACN_Stream;
      V   : OctL;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      OctL_ACN_Encode (OctL_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         OctL_ACN_Decode (V, S, Res);
      end if;
      Report ("OctL initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("OctL initial value round trip", E);
   end Round_Trip_OctL;

   --  OctX: an OCTET STRING sized by a field of a referenced header SEQUENCE
   procedure Decode_OctX (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : OctX_ACN_Stream := (Size_In_Bytes => OctX_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => OctX_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : OctX;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      OctX_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_OctX;

   procedure Round_Trip_OctX is
      S   : OctX_ACN_Stream;
      V   : OctX;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      OctX_ACN_Encode (OctX_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         OctX_ACN_Decode (V, S, Res);
      end if;
      Report ("OctX initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("OctX initial value round trip", E);
   end Round_Trip_OctX;

   --  SqOfP: a SEQUENCE OF sized by a parameter (rejected before the fix too)
   procedure Decode_SqOfP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : SqOfP_ACN_Stream := (Size_In_Bytes => SqOfP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => SqOfP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : SqOfP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      SqOfP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_SqOfP;

   procedure Round_Trip_SqOfP is
      S   : SqOfP_ACN_Stream;
      V   : SqOfP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      SqOfP_ACN_Encode (SqOfP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         SqOfP_ACN_Decode (V, S, Res);
      end if;
      Report ("SqOfP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("SqOfP initial value round trip", E);
   end Round_Trip_SqOfP;

   --  StrP: an IA5String sized by a parameter (rejected before the fix too)
   procedure Decode_StrP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : StrP_ACN_Stream := (Size_In_Bytes => StrP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => StrP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : StrP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      StrP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_StrP;

   procedure Round_Trip_StrP is
      S   : StrP_ACN_Stream;
      V   : StrP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      StrP_ACN_Encode (StrP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         StrP_ACN_Decode (V, S, Res);
      end if;
      Report ("StrP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("StrP initial value round trip", E);
   end Round_Trip_StrP;

   --  ConP: an OCTET STRING (CONTAINING) sized by a parameter (rejected before the fix too)
   procedure Decode_ConP (Name : String; Bytes : adaasn1rtl.OctetBuffer) is
      S   : ConP_ACN_Stream := (Size_In_Bytes => ConP_ACN_STREAM_SIZE, Current_Bit_Pos => 0,
                                pushDataPrm => 0, fetchDataPrm => 0, End_Bit_Pos => ConP_ACN_STREAM_SIZE * 8, Buffer => (others => Fill));
      V   : ConP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      S.Buffer (1 .. Bytes'Length) := Bytes;
      ConP_ACN_Decode (V, S, Res);
      Report (Name, False, Res);
   exception
      when E : others => Report_Exception (Name, E);
   end Decode_ConP;

   procedure Round_Trip_ConP is
      S   : ConP_ACN_Stream;
      V   : ConP;
      Res : adaasn1rtl.ASN1_RESULT;
   begin
      ConP_ACN_Encode (ConP_Init, S, Res);
      if Res.Success then
         S.Current_Bit_Pos := 0;
         ConP_ACN_Decode (V, S, Res);
      end if;
      Report ("ConP initial value round trip", True, Res);
   exception
      when E : others => Report_Exception ("ConP initial value round trip", E);
   end Round_Trip_ConP;
begin
   Round_Trip_OctP;
   Decode_OctP ("OctP size field = -1", (1 => 16#FF#));
   Decode_OctP ("OctP size field = -128", (1 => 16#80#));
   Round_Trip_OctMP;
   Decode_OctMP ("OctMP size field = -1", (1 => 16#FF#));
   Decode_OctMP ("OctMP size field = -128", (1 => 16#80#));
   Round_Trip_OctWP;
   Decode_OctWP ("OctWP size field = -1", (16#FF#, 16#FF#));
   Decode_OctWP ("OctWP size field = -32768", (16#80#, 16#00#));
   Round_Trip_BitP;
   Decode_BitP ("BitP size field = -1", (1 => 16#FF#));
   Decode_BitP ("BitP size field = -128", (1 => 16#80#));
   Round_Trip_BitMP;
   Decode_BitMP ("BitMP size field = -1", (1 => 16#FF#));
   Decode_BitMP ("BitMP size field = -128", (1 => 16#80#));
   Round_Trip_OctL;
   Decode_OctL ("OctL size field = -1", (1 => 16#FF#));
   Decode_OctL ("OctL size field = -128", (1 => 16#80#));
   Round_Trip_OctX;
   Decode_OctX ("OctX size field = -1", (16#00#, 16#FF#));
   Decode_OctX ("OctX size field = -128", (16#00#, 16#80#));
   Round_Trip_SqOfP;
   Decode_SqOfP ("SqOfP size field = -1", (1 => 16#FF#));
   Decode_SqOfP ("SqOfP size field = -128", (1 => 16#80#));
   Round_Trip_StrP;
   Decode_StrP ("StrP size field = -1", (1 => 16#FF#));
   Decode_StrP ("StrP size field = -128", (1 => 16#80#));
   Round_Trip_ConP;
   Decode_ConP ("ConP size field = -1", (1 => 16#FF#));
   Decode_ConP ("ConP size field = -128", (1 => 16#80#));
   if Failures > 0 then
      Ada.Text_IO.Put_Line (Natural'Image (Failures) & " FAILED");
      raise Program_Error with "case 15 failed";
   end if;
   Ada.Text_IO.Put_Line ("All tests passed");
end Generated_Tests;

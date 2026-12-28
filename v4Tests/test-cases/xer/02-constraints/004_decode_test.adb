--  XER decoding of right and wrong messages, 004_rows.txt (run by v4Tests/scripts/runWireTests.sh): a wrong message
--  gives Success => False and an error code, a right one the value whose uPER encoding is in the row.
with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with adaasn1rtl.encoding.xer;
with TEST_CASE;
procedure Decode_Test is
   Rows, Failed : Natural := 0;

   function Hex (B : adaasn1rtl.encoding.Bitstream) return String is
      use type adaasn1rtl.Asn1Byte;
      Digit : constant String := "0123456789abcdef";
      N     : constant Natural := adaasn1rtl.encoding.BitStream_Current_Length_In_Bytes (B);
      S     : String (1 .. 2 * N);
   begin
      for I in 1 .. N loop
         S (2 * I - 1) := Digit (Integer (B.Buffer (I) / 16) + 1);
         S (2 * I)     := Digit (Integer (B.Buffer (I) mod 16) + 1);
      end loop;
      return S;
   end Hex;

   generic
      type T is private;
      Xer_Size, Uper_Size : Positive;
      with procedure Decode
        (V : out T; S : in out adaasn1rtl.encoding.xer.CharStream; R : out adaasn1rtl.ASN1_RESULT);
      with procedure Encode
        (V : T; B : out adaasn1rtl.encoding.Bitstream; R : out adaasn1rtl.ASN1_RESULT);
   procedure Check (Row, Expected, Text : String);

   procedure Check (Row, Expected, Text : String) is
      At_End : constant Boolean := Text (Text'Last) = '~';
      Xml    : constant String := (if At_End then Text (Text'First .. Text'Last - 1) else Text);
      S      : adaasn1rtl.encoding.xer.CharStream (Xer_Size);
      B      : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Uper_Size);
      V      : T;
      R, R2  : adaasn1rtl.ASN1_RESULT;
   begin
      if At_End then
         S.Data := (others => ' ');
         S.Data (Xer_Size - Xml'Length + 1 .. Xer_Size) := Xml;
      else
         S.Data := (others => Character'Val (0));
         S.Data (1 .. Xml'Length) := Xml;
      end if;
      S.CurrentByte := 1;
      Decode (V, S, R);
      if R.Success then
         Encode (V, B, R2);
      end if;
      if (if R.Success then not R2.Success or else "ok " & Hex (B) /= Expected
          else R.ErrorCode = 0 or else Expected /= "fail")
      then
         Put_Line (Row & ": " & (if R.Success then "ok " & Hex (B) else "fail" & R.ErrorCode'Img));
         Failed := Failed + 1;
      end if;
   exception
      when E : others =>
         Put_Line (Row & ": " & Ada.Exceptions.Exception_Name (E));
         Failed := Failed + 1;
   end Check;
   procedure Check_Int is new Check
     (TEST_CASE.Int, TEST_CASE.Int_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Int_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Int_XER_Decode, TEST_CASE.Int_Encode);
   procedure Check_Pos is new Check
     (TEST_CASE.Pos, TEST_CASE.Pos_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Pos_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Pos_XER_Decode, TEST_CASE.Pos_Encode);
   procedure Check_Low is new Check
     (TEST_CASE.Low, TEST_CASE.Low_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Low_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Low_XER_Decode, TEST_CASE.Low_Encode);
   procedure Check_Neg is new Check
     (TEST_CASE.Neg, TEST_CASE.Neg_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Neg_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Neg_XER_Decode, TEST_CASE.Neg_Encode);
   procedure Check_Gap is new Check
     (TEST_CASE.Gap, TEST_CASE.Gap_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Gap_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Gap_XER_Decode, TEST_CASE.Gap_Encode);
   procedure Check_Num is new Check
     (TEST_CASE.Num, TEST_CASE.Num_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Num_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Num_XER_Decode, TEST_CASE.Num_Encode);
   procedure Check_Oid is new Check
     (TEST_CASE.Oid, TEST_CASE.Oid_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Oid_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Oid_XER_Decode, TEST_CASE.Oid_Encode);
   procedure Check_Col is new Check
     (TEST_CASE.Col, TEST_CASE.Col_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Col_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Col_XER_Decode, TEST_CASE.Col_Encode);
   procedure Check_Oct3 is new Check
     (TEST_CASE.Oct3, TEST_CASE.Oct3_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Oct3_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Oct3_XER_Decode, TEST_CASE.Oct3_Encode);
   procedure Check_Bit5 is new Check
     (TEST_CASE.Bit5, TEST_CASE.Bit5_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Bit5_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Bit5_XER_Decode, TEST_CASE.Bit5_Encode);
   procedure Check_Flg is new Check
     (TEST_CASE.Flg, TEST_CASE.Flg_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Flg_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Flg_XER_Decode, TEST_CASE.Flg_Encode);
   procedure Check_Lst is new Check
     (TEST_CASE.Lst, TEST_CASE.Lst_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Lst_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Lst_XER_Decode, TEST_CASE.Lst_Encode);
   procedure Check_Msg is new Check
     (TEST_CASE.Msg, TEST_CASE.Msg_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Msg_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Msg_XER_Decode, TEST_CASE.Msg_Encode);
   procedure Check_Any is new Check
     (TEST_CASE.Any, TEST_CASE.Any_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Any_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Any_XER_Decode, TEST_CASE.Any_Encode);
   procedure Check_Oct4 is new Check
     (TEST_CASE.Oct4, TEST_CASE.Oct4_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Oct4_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Oct4_XER_Decode, TEST_CASE.Oct4_Encode);
   procedure Check_Bit4 is new Check
     (TEST_CASE.Bit4, TEST_CASE.Bit4_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Bit4_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Bit4_XER_Decode, TEST_CASE.Bit4_Encode);
   procedure Check_Two is new Check
     (TEST_CASE.Two, TEST_CASE.Two_REQUIRED_BYTES_FOR_XER_ENCODING, TEST_CASE.Two_REQUIRED_BYTES_FOR_ENCODING,
      TEST_CASE.Two_XER_Decode, TEST_CASE.Two_Encode);

   F : File_Type;
begin
   Open (F, In_File, Ada.Command_Line.Argument (1));
   while not End_Of_File (F) loop
      declare
         Row : constant String := Get_Line (F);
      begin
         if Row (Row'First) /= '#' then
            declare
               First    : constant Natural := Ada.Strings.Fixed.Index (Row, "|");
               Second   : constant Natural := Ada.Strings.Fixed.Index (Row, "|", First + 1);
               Name     : constant String := Row (Row'First .. First - 1);
               Expected : constant String := Row (First + 1 .. Second - 1);
               Text     : constant String :=
                 Ada.Strings.Fixed.Translate (Row (Second + 1 .. Row'Last), Ada.Strings.Maps.To_Mapping ("^", (1 => ASCII.LF)));
            begin
               Rows := Rows + 1;
               if Name = "Int" then
                  Check_Int (Row, Expected, Text);
               elsif Name = "Pos" then
                  Check_Pos (Row, Expected, Text);
               elsif Name = "Low" then
                  Check_Low (Row, Expected, Text);
               elsif Name = "Neg" then
                  Check_Neg (Row, Expected, Text);
               elsif Name = "Gap" then
                  Check_Gap (Row, Expected, Text);
               elsif Name = "Num" then
                  Check_Num (Row, Expected, Text);
               elsif Name = "Oid" then
                  Check_Oid (Row, Expected, Text);
               elsif Name = "Col" then
                  Check_Col (Row, Expected, Text);
               elsif Name = "Oct3" then
                  Check_Oct3 (Row, Expected, Text);
               elsif Name = "Bit5" then
                  Check_Bit5 (Row, Expected, Text);
               elsif Name = "Flg" then
                  Check_Flg (Row, Expected, Text);
               elsif Name = "Lst" then
                  Check_Lst (Row, Expected, Text);
               elsif Name = "Msg" then
                  Check_Msg (Row, Expected, Text);
               elsif Name = "Any" then
                  Check_Any (Row, Expected, Text);
               elsif Name = "Oct4" then
                  Check_Oct4 (Row, Expected, Text);
               elsif Name = "Bit4" then
                  Check_Bit4 (Row, Expected, Text);
               elsif Name = "Two" then
                  Check_Two (Row, Expected, Text);
               else
                  Put_Line (Row & ": unknown type");
                  Failed := Failed + 1;
               end if;
            end;
         end if;
      end;
   end loop;
   Close (F);
   Put_Line (Rows'Img & " rows," & Failed'Img & " failed");
   if Failed > 0 or else Rows < 100 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Decode_Test;

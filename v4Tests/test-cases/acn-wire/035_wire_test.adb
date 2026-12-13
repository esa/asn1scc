--  HEX / BIT literals as present-when values where the number is the determinant's wire bits (cycle h1; run by
--  v4Tests/scripts/runWireTests.sh, plain and -gnata, legacy and --acn-v2): the rows of 035_wire_test.c. Fixed streams
--  select the alternative whose HEX value is their determinant bits, the alternatives encode to exactly these bits,
--  and a determinant matching no alternative is rejected with the CHOICE's error code at its end.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces;
with adaasn1rtl;
with adaasn1rtl.encoding;
with HEXWIRE; use HEXWIRE;
procedure Wire_Test is
   use type adaasn1rtl.Asn1Byte;
   use type Interfaces.Unsigned_64;
   type Bytes is array (Positive range <>) of adaasn1rtl.Asn1Byte;

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  BePDU
   procedure Decode_BePDU (Name : String; B : Bytes; K : BePDU_item_selection; Exp_Err : Integer; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (BePDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : BePDU := BePDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
      BePDU_ACN_Decode_aux (V, S, R);
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else V.item.kind /= K or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         case V.item.kind is
            when a_PRESENT => if V.item.a /= 9 then Fail (Name & ": value"); end if;
            when b_PRESENT => if V.item.b /= 9 then Fail (Name & ": value"); end if;
            when c_PRESENT => if V.item.c /= 9 then Fail (Name & ": value"); end if;
         end case;
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Decode_BePDU;

   procedure Encode_BePDU (Name : String; K : BePDU_item_selection; B : Bytes; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (BePDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : BePDU := BePDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      case K is
         when a_PRESENT => V.item := BePDU_item'(kind => a_PRESENT, a => 7);
         when b_PRESENT => V.item := BePDU_item'(kind => b_PRESENT, b => 7);
         when c_PRESENT => V.item := BePDU_item'(kind => c_PRESENT, c => 7);
      end case;
      BePDU_ACN_Encode_aux (V, S, R);
      if not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         return;
      end if;
      for I in B'Range loop
         if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
            Fail (Name & ": encoded byte" & Integer'Image (I));
         end if;
      end loop;
   exception
      when others => Fail (Name & ": exception");
   end Encode_BePDU;

   --  SgnPDU
   procedure Decode_SgnPDU (Name : String; B : Bytes; K : SgnPDU_item_selection; Exp_Err : Integer; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (SgnPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : SgnPDU := SgnPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
      SgnPDU_ACN_Decode_aux (V, S, R);
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else V.item.kind /= K or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         case V.item.kind is
            when a_PRESENT => if V.item.a /= 9 then Fail (Name & ": value"); end if;
            when b_PRESENT => if V.item.b /= 9 then Fail (Name & ": value"); end if;
            when c_PRESENT => if V.item.c /= 9 then Fail (Name & ": value"); end if;
         end case;
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Decode_SgnPDU;

   procedure Encode_SgnPDU (Name : String; K : SgnPDU_item_selection; B : Bytes; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (SgnPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : SgnPDU := SgnPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      case K is
         when a_PRESENT => V.item := SgnPDU_item'(kind => a_PRESENT, a => 7);
         when b_PRESENT => V.item := SgnPDU_item'(kind => b_PRESENT, b => 7);
         when c_PRESENT => V.item := SgnPDU_item'(kind => c_PRESENT, c => 7);
      end case;
      SgnPDU_ACN_Encode_aux (V, S, R);
      if not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         return;
      end if;
      for I in B'Range loop
         if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
            Fail (Name & ": encoded byte" & Integer'Image (I));
         end if;
      end loop;
   exception
      when others => Fail (Name & ": exception");
   end Encode_SgnPDU;

   --  N12PDU
   procedure Decode_N12PDU (Name : String; B : Bytes; K : N12PDU_item_selection; Exp_Err : Integer; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (N12PDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : N12PDU := N12PDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
      N12PDU_ACN_Decode_aux (V, S, R);
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else V.item.kind /= K or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         case V.item.kind is
            when a_PRESENT => if V.item.a /= 9 then Fail (Name & ": value"); end if;
            when b_PRESENT => if V.item.b /= 9 then Fail (Name & ": value"); end if;
            when c_PRESENT => if V.item.c /= 9 then Fail (Name & ": value"); end if;
         end case;
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Decode_N12PDU;

   procedure Encode_N12PDU (Name : String; K : N12PDU_item_selection; B : Bytes; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (N12PDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : N12PDU := N12PDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      case K is
         when a_PRESENT => V.item := N12PDU_item'(kind => a_PRESENT, a => 7);
         when b_PRESENT => V.item := N12PDU_item'(kind => b_PRESENT, b => 7);
         when c_PRESENT => V.item := N12PDU_item'(kind => c_PRESENT, c => 7);
      end case;
      N12PDU_ACN_Encode_aux (V, S, R);
      if not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         return;
      end if;
      for I in B'Range loop
         if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
            Fail (Name & ": encoded byte" & Integer'Image (I));
         end if;
      end loop;
   exception
      when others => Fail (Name & ": exception");
   end Encode_N12PDU;

   --  UperPDU
   procedure Decode_UperPDU (Name : String; B : Bytes; K : UperPDU_item_selection; Exp_Err : Integer; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (UperPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : UperPDU := UperPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
      UperPDU_ACN_Decode_aux (V, S, R);
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else V.item.kind /= K or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         case V.item.kind is
            when a_PRESENT => if V.item.a /= 9 then Fail (Name & ": value"); end if;
            when b_PRESENT => if V.item.b /= 9 then Fail (Name & ": value"); end if;
            when c_PRESENT => if V.item.c /= 9 then Fail (Name & ": value"); end if;
         end case;
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Decode_UperPDU;

   procedure Encode_UperPDU (Name : String; K : UperPDU_item_selection; B : Bytes; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (UperPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : UperPDU := UperPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      case K is
         when a_PRESENT => V.item := UperPDU_item'(kind => a_PRESENT, a => 7);
         when b_PRESENT => V.item := UperPDU_item'(kind => b_PRESENT, b => 7);
         when c_PRESENT => V.item := UperPDU_item'(kind => c_PRESENT, c => 7);
      end case;
      UperPDU_ACN_Encode_aux (V, S, R);
      if not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         return;
      end if;
      for I in B'Range loop
         if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
            Fail (Name & ": encoded byte" & Integer'Image (I));
         end if;
      end loop;
   exception
      when others => Fail (Name & ": exception");
   end Encode_UperPDU;

   --  ParPDU
   procedure Decode_ParPDU (Name : String; B : Bytes; K : Alt_selection; Exp_Err : Integer; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (ParPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : ParPDU := ParPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      for I in B'Range loop
         S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
      end loop;
      ParPDU_ACN_Decode_aux (V, S, R);
      if Exp_Err /= 0 then
         if R.Success or else R.ErrorCode /= Exp_Err or else S.Current_Bit_Pos /= Exp_Bit then
            Fail (Name & ": reject: Success=" & Boolean'Image (R.Success) & " ErrorCode=" &
                  Integer'Image (R.ErrorCode) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         end if;
      elsif not R.Success or else V.item.kind /= K or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": decode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
      else
         case V.item.kind is
            when a_PRESENT => if V.item.a /= 9 then Fail (Name & ": value"); end if;
            when b_PRESENT => if V.item.b /= 9 then Fail (Name & ": value"); end if;
            when c_PRESENT => if V.item.c /= 9 then Fail (Name & ": value"); end if;
         end case;
      end if;
   exception
      when others => Fail (Name & ": exception");
   end Decode_ParPDU;

   procedure Encode_ParPDU (Name : String; K : Alt_selection; B : Bytes; Exp_Bit : Natural) is
      S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (ParPDU_REQUIRED_BYTES_FOR_ACN_ENCODING);
      V : ParPDU := ParPDU_Init;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      case K is
         when a_PRESENT => V.item := Alt'(kind => a_PRESENT, a => 7);
         when b_PRESENT => V.item := Alt'(kind => b_PRESENT, b => 7);
         when c_PRESENT => V.item := Alt'(kind => c_PRESENT, c => 7);
      end case;
      ParPDU_ACN_Encode_aux (V, S, R);
      if not R.Success or else S.Current_Bit_Pos /= Exp_Bit then
         Fail (Name & ": encode: Success=" & Boolean'Image (R.Success) & " at bit" & Natural'Image (S.Current_Bit_Pos));
         return;
      end if;
      for I in B'Range loop
         if S.Buffer (S.Buffer'First + (I - B'First)) /= B (I) then
            Fail (Name & ": encoded byte" & Integer'Image (I));
         end if;
      end loop;
   exception
      when others => Fail (Name & ": exception");
   end Encode_ParPDU;
begin
   Decode_BePDU ("BePDU decode a", (1 => 16#01#, 2 => 16#02#, 3 => 16#09#), a_PRESENT, 0, 24);
   Decode_BePDU ("BePDU decode b", (1 => 16#02#, 2 => 16#01#, 3 => 16#09#), b_PRESENT, 0, 24);
   Decode_BePDU ("BePDU decode c", (1 => 16#FF#, 2 => 16#FE#, 3 => 16#09#), c_PRESENT, 0, 24);
   Encode_BePDU ("BePDU encode a", a_PRESENT, (1 => 16#01#, 2 => 16#02#, 3 => 16#07#), 24);
   Encode_BePDU ("BePDU encode b", b_PRESENT, (1 => 16#02#, 2 => 16#01#, 3 => 16#07#), 24);
   Encode_BePDU ("BePDU encode c", c_PRESENT, (1 => 16#FF#, 2 => 16#FE#, 3 => 16#07#), 24);
   Decode_BePDU ("BePDU reject", (1 => 16#01#, 2 => 16#01#, 3 => 16#09#), a_PRESENT, ERR_ACN_DECODE_BEPDU_ITEM, 16);
   Decode_SgnPDU ("SgnPDU decode a", (1 => 16#00#, 2 => 16#01#, 3 => 16#09#), a_PRESENT, 0, 24);
   Decode_SgnPDU ("SgnPDU decode b", (1 => 16#7F#, 2 => 16#FF#, 3 => 16#09#), b_PRESENT, 0, 24);
   Decode_SgnPDU ("SgnPDU decode c", (1 => 16#01#, 2 => 16#00#, 3 => 16#09#), c_PRESENT, 0, 24);
   Encode_SgnPDU ("SgnPDU encode a", a_PRESENT, (1 => 16#00#, 2 => 16#01#, 3 => 16#07#), 24);
   Encode_SgnPDU ("SgnPDU encode b", b_PRESENT, (1 => 16#7F#, 2 => 16#FF#, 3 => 16#07#), 24);
   Encode_SgnPDU ("SgnPDU encode c", c_PRESENT, (1 => 16#01#, 2 => 16#00#, 3 => 16#07#), 24);
   Decode_SgnPDU ("SgnPDU reject", (1 => 16#FF#, 2 => 16#FF#, 3 => 16#09#), a_PRESENT, ERR_ACN_DECODE_SGNPDU_ITEM, 16);
   Decode_N12PDU ("N12PDU decode a", (1 => 16#AB#, 2 => 16#C0#, 3 => 16#90#), a_PRESENT, 0, 20);
   Decode_N12PDU ("N12PDU decode b", (1 => 16#00#, 2 => 16#F0#, 3 => 16#90#), b_PRESENT, 0, 20);
   Decode_N12PDU ("N12PDU decode c", (1 => 16#80#, 2 => 16#00#, 3 => 16#90#), c_PRESENT, 0, 20);
   Encode_N12PDU ("N12PDU encode a", a_PRESENT, (1 => 16#AB#, 2 => 16#C0#, 3 => 16#70#), 20);
   Encode_N12PDU ("N12PDU encode b", b_PRESENT, (1 => 16#00#, 2 => 16#F0#, 3 => 16#70#), 20);
   Encode_N12PDU ("N12PDU encode c", c_PRESENT, (1 => 16#80#, 2 => 16#00#, 3 => 16#70#), 20);
   Decode_N12PDU ("N12PDU reject", (1 => 16#00#, 2 => 16#10#, 3 => 16#90#), a_PRESENT, ERR_ACN_DECODE_N12PDU_ITEM, 12);
   Decode_UperPDU ("UperPDU decode a", (1 => 16#F0#, 2 => 16#90#), a_PRESENT, 0, 12);
   Decode_UperPDU ("UperPDU decode b", (1 => 16#A0#, 2 => 16#90#), b_PRESENT, 0, 12);
   Decode_UperPDU ("UperPDU decode c", (1 => 16#10#, 2 => 16#90#), c_PRESENT, 0, 12);
   Encode_UperPDU ("UperPDU encode a", a_PRESENT, (1 => 16#F0#, 2 => 16#70#), 12);
   Encode_UperPDU ("UperPDU encode b", b_PRESENT, (1 => 16#A0#, 2 => 16#70#), 12);
   Encode_UperPDU ("UperPDU encode c", c_PRESENT, (1 => 16#10#, 2 => 16#70#), 12);
   Decode_UperPDU ("UperPDU reject", (1 => 16#20#, 2 => 16#90#), a_PRESENT, ERR_ACN_DECODE_UPERPDU_ITEM, 4);
   Decode_ParPDU ("ParPDU decode a", (1 => 16#01#, 2 => 16#02#, 3 => 16#09#), a_PRESENT, 0, 24);
   Decode_ParPDU ("ParPDU decode b", (1 => 16#02#, 2 => 16#01#, 3 => 16#09#), b_PRESENT, 0, 24);
   Decode_ParPDU ("ParPDU decode c", (1 => 16#FF#, 2 => 16#FE#, 3 => 16#09#), c_PRESENT, 0, 24);
   Encode_ParPDU ("ParPDU encode a", a_PRESENT, (1 => 16#01#, 2 => 16#02#, 3 => 16#07#), 24);
   Encode_ParPDU ("ParPDU encode b", b_PRESENT, (1 => 16#02#, 2 => 16#01#, 3 => 16#07#), 24);
   Encode_ParPDU ("ParPDU encode c", c_PRESENT, (1 => 16#FF#, 2 => 16#FE#, 3 => 16#07#), 24);
   Ada.Text_IO.Put_Line ("035 checks done");
end Wire_Test;

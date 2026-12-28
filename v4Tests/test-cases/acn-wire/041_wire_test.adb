--  Checks of 041.asn1 / 041.acn in Ada (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only, with and without
--  -gnata; Issues 398 / 325): the rows of 041_wire_test.c. An ACN field of a referenced type consumed inside that type
--  and outside it (Top1, Top3, Top4 three levels, TopX14 an OCTET STRING CONTAINING sized by the field beside b2) and
--  the inline twins (Top1i, Top3i, Top4i, TopX14i) with the same values and
--  bytes (= the legacy compiler's for the twins). Before Issue 398 the referenced forms did not build in Ada (the inside
--  consumer read the AcnInsertedFieldRef formal as the value). Each row is encoded from bits 0 and 3 into a stream of
--  exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit and bytes pinned, nothing after the end; decoded from
--  the written octets only (Equal, end bit). Rejection rows (consumers that want other values): failure, the error
--  code, the stream position.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_producer_inner; use acn_wire_producer_inner;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the expected bytes from bit 0 moved to start at bit Off
   function Shifted (B : OctetBuffer; N_Bits : Natural; Off : Natural) return OctetBuffer is
      R : OctetBuffer (1 .. (Off + N_Bits + 7) / 8) := (others => 0);
   begin
      for I in 0 .. N_Bits - 1 loop
         if (B (B'First + I / 8) and Interfaces.Shift_Right (16#80#, I mod 8)) /= 0 then
            R (1 + (I + Off) / 8) := R (1 + (I + Off) / 8) or Interfaces.Shift_Right (16#80#, (I + Off) mod 8);
         end if;
      end loop;
      return R;
   end Shifted;

   generic
      type T is private;
      Required_Bits : Natural;
      with procedure Encode
        (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
      with function Init return T;
      --  False for Top3i: master's update of a local BOOLEAN field leaves its error code in the result on success
      --  (Ada, as before Issue 398; the code is meaningful only on failure)
      Zero_Code : Boolean := True;
   package Rows is
      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural);
      procedure Reject (Name : String; V : T; Err : Integer; Pos : Natural);
   end Rows;

   package body Rows is

      procedure Row1 (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Off + Required_Bits + 7) / 8);
         D : T := Init;
         R : ASN1_RESULT;
         Ctx : constant String := Name & " from bit" & Natural'Image (Off);
      begin
         if Expected'Length /= (End_Bit + 7) / 8 or else End_Bit > Off + Required_Bits then
            Fail (Ctx & ": row");
            return;
         end if;
         S.Current_Bit_Pos := Off;
         Encode (V, S, R);
         if not R.Success or else (Zero_Code and then R.ErrorCode /= 0) then
            Fail (Ctx & ": encode");
            return;
         end if;
         if S.Current_Bit_Pos /= End_Bit or else S.Buffer (1 .. Expected'Length) /= Expected then
            Fail (Ctx & ": encoded bytes, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
         if (for some K in Expected'Length + 1 .. S.Buffer'Last => S.Buffer (K) /= 0) then
            Fail (Ctx & ": octets after the end");
         end if;
         S.Buffer := (others => 0);
         S.Buffer (1 .. Expected'Length) := Expected;
         S.Current_Bit_Pos := Off;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= End_Bit then
            Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Ctx & ": exception");
      end Row1;

      procedure Row (Name : String; V : T; Bytes : OctetBuffer; N_Bits : Natural) is
      begin
         Row1 (Name, V, 0, Bytes, N_Bits);
         Row1 (Name, V, 3, Shifted (Bytes, N_Bits, 3), N_Bits + 3);
      end Row;

      procedure Reject (Name : String; V : T; Err : Integer; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init ((Required_Bits + 7) / 8 + 1);
         R : ASN1_RESULT;
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": rejection, code" & Integer'Image (R.ErrorCode) & ", position" & Natural'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Reject;

   end Rows;

   procedure Dec_Top1 (V : in out Top1; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top1_ACN_Decode_aux (V, St, R);
   end Dec_Top1;
   package P_Top1 is new Rows (Top1, Top1_REQUIRED_BITS_FOR_ACN_ENCODING, Top1_ACN_Encode_aux, Dec_Top1, Top1_Equal, Top1_Init);
   procedure Dec_Top1i (V : in out Top1i; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top1i_ACN_Decode_aux (V, St, R);
   end Dec_Top1i;
   package P_Top1i is new Rows (Top1i, Top1i_REQUIRED_BITS_FOR_ACN_ENCODING, Top1i_ACN_Encode_aux, Dec_Top1i, Top1i_Equal, Top1i_Init);
   procedure Dec_Top3 (V : in out Top3; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top3_ACN_Decode_aux (V, St, R);
   end Dec_Top3;
   package P_Top3 is new Rows (Top3, Top3_REQUIRED_BITS_FOR_ACN_ENCODING, Top3_ACN_Encode_aux, Dec_Top3, Top3_Equal, Top3_Init);
   procedure Dec_Top3i (V : in out Top3i; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top3i_ACN_Decode_aux (V, St, R);
   end Dec_Top3i;
   package P_Top3i is new Rows (Top3i, Top3i_REQUIRED_BITS_FOR_ACN_ENCODING, Top3i_ACN_Encode_aux, Dec_Top3i, Top3i_Equal, Top3i_Init, False);
   procedure Dec_Top4 (V : in out Top4; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top4_ACN_Decode_aux (V, St, R);
   end Dec_Top4;
   package P_Top4 is new Rows (Top4, Top4_REQUIRED_BITS_FOR_ACN_ENCODING, Top4_ACN_Encode_aux, Dec_Top4, Top4_Equal, Top4_Init);
   procedure Dec_Top4i (V : in out Top4i; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Top4i_ACN_Decode_aux (V, St, R);
   end Dec_Top4i;
   package P_Top4i is new Rows (Top4i, Top4i_REQUIRED_BITS_FOR_ACN_ENCODING, Top4i_ACN_Encode_aux, Dec_Top4i, Top4i_Equal, Top4i_Init);
   procedure Dec_TopX14 (V : in out TopX14; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TopX14_ACN_Decode_aux (V, St, R);
   end Dec_TopX14;
   package P_TopX14 is new Rows (TopX14, TopX14_REQUIRED_BITS_FOR_ACN_ENCODING, TopX14_ACN_Encode_aux, Dec_TopX14, TopX14_Equal, TopX14_Init);
   procedure Dec_TopX14i (V : in out TopX14i; St : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      TopX14i_ACN_Decode_aux (V, St, R);
   end Dec_TopX14i;
   package P_TopX14i is new Rows (TopX14i, TopX14i_REQUIRED_BITS_FOR_ACN_ENCODING, TopX14i_ACN_Encode_aux, Dec_TopX14i, TopX14i_Equal, TopX14i_Init);
   function Fill_TopX14 (Ns, Nb2, Np : Natural) return TopX14 is
      V : TopX14 := TopX14_Init;
   begin
      V.hdr.v := 5;
      V.hdr.buf.a := 16#81#;
      V.hdr.buf.s.Length := Ns;
      for I in 1 .. Ns loop
         V.hdr.buf.s.Data (I) := InnerX14_s_elem (16#11# * I);
      end loop;
      V.hdr.b2.Length := Nb2;
      for I in 1 .. Nb2 loop
         V.hdr.b2.Data (I) := Asn1Byte (16#C0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_TopX14;
   function Fill_TopX14i (Ns, Nb2, Np : Natural) return TopX14i is
      V : TopX14i := TopX14i_Init;
   begin
      V.hdr.v := 5;
      V.hdr.buf.a := 16#81#;
      V.hdr.buf.s.Length := Ns;
      for I in 1 .. Ns loop
         V.hdr.buf.s.Data (I) := InnerX14_s_elem (16#11# * I);
      end loop;
      V.hdr.b2.Length := Nb2;
      for I in 1 .. Nb2 loop
         V.hdr.b2.Data (I) := Asn1Byte (16#C0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_TopX14i;
   function Fill_Top1 (Nb, Np : Natural) return Top1 is
      V : Top1 := Top1_Init;
   begin
      V.hdr.v := 5;
      V.hdr.buf.Length := Nb;
      for I in 1 .. Nb loop
         V.hdr.buf.Data (I) := Asn1Byte (16#A0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_Top1;
   function Fill_Top1i (Nb, Np : Natural) return Top1i is
      V : Top1i := Top1i_Init;
   begin
      V.hdr.v := 5;
      V.hdr.buf.Length := Nb;
      for I in 1 .. Nb loop
         V.hdr.buf.Data (I) := Asn1Byte (16#A0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_Top1i;
   function Fill_Top3 (Y, X : adaasn1rtl.bit) return Top3 is
      V : Top3 := Top3_Init;
   begin
      V.head.a := 5;
      V.head.Exist.y := Y;
      V.head.y := 16#5A#;
      V.Exist.x := X;
      V.x := 16#3C#;
      return V;
   end Fill_Top3;
   function Fill_Top3i (Y, X : adaasn1rtl.bit) return Top3i is
      V : Top3i := Top3i_Init;
   begin
      V.head.a := 5;
      V.head.Exist.y := Y;
      V.head.y := 16#5A#;
      V.Exist.x := X;
      V.x := 16#3C#;
      return V;
   end Fill_Top3i;
   function Fill_Top4 (Nb, Nm, Np : Natural) return Top4 is
      V : Top4 := Top4_Init;
   begin
      V.m.hdr.v := 3;
      V.m.hdr.buf.Length := Nb;
      for I in 1 .. Nb loop
         V.m.hdr.buf.Data (I) := Asn1Byte (16#A0# + I - 1);
      end loop;
      V.m.mb.Length := Nm;
      for I in 1 .. Nm loop
         V.m.mb.Data (I) := Asn1Byte (16#C0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_Top4;
   function Fill_Top4i (Nb, Nm, Np : Natural) return Top4i is
      V : Top4i := Top4i_Init;
   begin
      V.m.hdr.v := 3;
      V.m.hdr.buf.Length := Nb;
      for I in 1 .. Nb loop
         V.m.hdr.buf.Data (I) := Asn1Byte (16#A0# + I - 1);
      end loop;
      V.m.mb.Length := Nm;
      for I in 1 .. Nm loop
         V.m.mb.Data (I) := Asn1Byte (16#C0# + I - 1);
      end loop;
      V.data.p.Length := Np;
      for I in 1 .. Np loop
         V.data.p.Data (I) := Asn1Byte (16#B0# + I - 1);
      end loop;
      return V;
   end Fill_Top4i;

   B1_33 : constant OctetBuffer := (16#03#, 16#B4#, 16#14#, 16#34#, 16#56#, 16#16#, 16#36#, 16#40#);
   B1_10 : constant OctetBuffer :=
     (16#0A#, 16#B4#, 16#14#, 16#34#, 16#54#, 16#74#, 16#94#, 16#B4#, 16#D4#, 16#F5#, 16#15#,
      16#36#, 16#16#, 16#36#, 16#56#, 16#76#, 16#96#, 16#B6#, 16#D6#, 16#F7#, 16#17#, 16#20#);
   B4_33 : constant OctetBuffer :=
     (16#03#, 16#74#, 16#14#, 16#34#, 16#58#, 16#18#, 16#38#, 16#56#, 16#16#, 16#36#, 16#40#);
   B4_10 : constant OctetBuffer :=
     (16#0A#, 16#74#, 16#14#, 16#34#, 16#54#, 16#74#, 16#94#, 16#B4#, 16#D4#, 16#F5#, 16#15#, 16#38#, 16#18#, 16#38#,
      16#58#, 16#78#, 16#98#, 16#B8#, 16#D8#, 16#F9#, 16#19#, 16#36#, 16#16#, 16#36#, 16#56#, 16#76#, 16#96#, 16#B6#,
      16#D6#, 16#F7#, 16#17#, 16#20#);
   BX_0 : constant OctetBuffer := (16#02#, 16#B0#, 16#20#, 16#18#, 16#18#, 16#36#, 16#16#, 16#20#);
   BX_1 : constant OctetBuffer :=
     (16#03#, 16#B0#, 16#24#, 16#44#, 16#18#, 16#18#, 16#38#, 16#56#, 16#16#, 16#36#, 16#40#);
   BX_4 : constant OctetBuffer :=
     (16#06#, 16#B0#, 16#30#, 16#44#, 16#88#, 16#CD#, 16#10#, 16#18#, 16#18#, 16#38#, 16#58#, 16#78#, 16#98#, 16#B6#,
      16#16#, 16#36#, 16#56#, 16#76#, 16#96#, 16#A0#);
   Mismatch : constant Integer := ERR_ACN_DET_CONSISTENCY_MISMATCH;
begin
   --  Top1: kind (8 bits), v (3), buf (kind octets), p (kind octets)
   P_Top1.Row ("Top1 3/3", Fill_Top1 (3, 3), B1_33, 59);
   P_Top1i.Row ("Top1i 3/3", Fill_Top1i (3, 3), B1_33, 59);
   P_Top1.Row ("Top1 0/0", Fill_Top1 (0, 0), (16#00#, 16#A0#), 11);
   P_Top1i.Row ("Top1i 0/0", Fill_Top1i (0, 0), (16#00#, 16#A0#), 11);
   P_Top1.Row ("Top1 1/1", Fill_Top1 (1, 1), (16#01#, 16#B4#, 16#16#, 16#00#), 27);
   P_Top1i.Row ("Top1i 1/1", Fill_Top1i (1, 1), (16#01#, 16#B4#, 16#16#, 16#00#), 27);
   P_Top1.Row ("Top1 10/10", Fill_Top1 (10, 10), B1_10, 171);
   P_Top1i.Row ("Top1i 10/10", Fill_Top1i (10, 10), B1_10, 171);
   P_Top1.Reject ("Top1 3/2", Fill_Top1 (3, 2), Mismatch, 51);
   P_Top1.Reject ("Top1 2/3", Fill_Top1 (2, 3), Mismatch, 51);
   P_Top1.Reject ("Top1 0/1", Fill_Top1 (0, 1), Mismatch, 19);
   P_Top1i.Reject ("Top1i 3/2", Fill_Top1i (3, 2), Mismatch, 51);
   P_Top1i.Reject ("Top1i 2/3", Fill_Top1i (2, 3), Mismatch, 51);
   P_Top1i.Reject ("Top1i 0/1", Fill_Top1i (0, 1), Mismatch, 19);
   --  Top3: p (1 bit), a (3), [y (8)], [x (8)]
   P_Top3.Row ("Top3 y and x absent", Fill_Top3 (0, 0), (1 => 16#50#), 4);
   P_Top3i.Row ("Top3i y and x absent", Fill_Top3i (0, 0), (1 => 16#50#), 4);
   P_Top3.Row ("Top3 y and x present", Fill_Top3 (1, 1), (16#D5#, 16#A3#, 16#C0#), 20);
   P_Top3i.Row ("Top3i y and x present", Fill_Top3i (1, 1), (16#D5#, 16#A3#, 16#C0#), 20);
   P_Top3.Reject ("Top3 y absent, x present", Fill_Top3 (0, 1), Mismatch, 12);
   P_Top3.Reject ("Top3 y present, x absent", Fill_Top3 (1, 0), Mismatch, 12);
   P_Top3i.Reject ("Top3i y absent, x present", Fill_Top3i (0, 1), ERR_ACN_ENCODE_UPDATE_TOP3I_HEAD_P, 0);
   P_Top3i.Reject ("Top3i y present, x absent", Fill_Top3i (1, 0), ERR_ACN_ENCODE_UPDATE_TOP3I_HEAD_P, 0);
   --  Top4: kind (8 bits), v (3), buf, mb, p (kind octets each)
   P_Top4.Row ("Top4 3/3/3", Fill_Top4 (3, 3, 3), B4_33, 83);
   P_Top4i.Row ("Top4i 3/3/3", Fill_Top4i (3, 3, 3), B4_33, 83);
   P_Top4.Row ("Top4 0/0/0", Fill_Top4 (0, 0, 0), (16#00#, 16#60#), 11);
   P_Top4i.Row ("Top4i 0/0/0", Fill_Top4i (0, 0, 0), (16#00#, 16#60#), 11);
   P_Top4.Row ("Top4 1/1/1", Fill_Top4 (1, 1, 1), (16#01#, 16#74#, 16#18#, 16#16#, 16#00#), 35);
   P_Top4i.Row ("Top4i 1/1/1", Fill_Top4i (1, 1, 1), (16#01#, 16#74#, 16#18#, 16#16#, 16#00#), 35);
   P_Top4.Row ("Top4 10/10/10", Fill_Top4 (10, 10, 10), B4_10, 251);
   P_Top4i.Row ("Top4i 10/10/10", Fill_Top4i (10, 10, 10), B4_10, 251);
   P_Top4.Reject ("Top4 2/3/3", Fill_Top4 (2, 3, 3), Mismatch, 51);
   P_Top4.Reject ("Top4 3/2/3", Fill_Top4 (3, 2, 3), Mismatch, 51);
   P_Top4.Reject ("Top4 3/2/2", Fill_Top4 (3, 2, 2), Mismatch, 51);
   P_Top4.Reject ("Top4 3/3/2", Fill_Top4 (3, 3, 2), Mismatch, 75);
   P_Top4.Reject ("Top4 2/2/3", Fill_Top4 (2, 2, 3), Mismatch, 67);
   P_Top4i.Reject ("Top4i 2/3/3", Fill_Top4i (2, 3, 3), Mismatch, 75);
   P_Top4i.Reject ("Top4i 3/2/3", Fill_Top4i (3, 2, 3), Mismatch, 75);
   P_Top4i.Reject ("Top4i 3/2/2", Fill_Top4i (3, 2, 2), Mismatch, 67);
   P_Top4i.Reject ("Top4i 3/3/2", Fill_Top4i (3, 3, 2), Mismatch, 75);
   P_Top4i.Reject ("Top4i 2/2/3", Fill_Top4i (2, 2, 3), Mismatch, 67);
   --  TopX14: kind (8 bits), v (3), buf (kind octets of InnerX14), b2, p (kind octets each)
   P_TopX14.Row ("TopX14 0/2/2", Fill_TopX14 (0, 2, 2), BX_0, 59);
   P_TopX14i.Row ("TopX14i 0/2/2", Fill_TopX14i (0, 2, 2), BX_0, 59);
   P_TopX14.Row ("TopX14 1/3/3", Fill_TopX14 (1, 3, 3), BX_1, 83);
   P_TopX14i.Row ("TopX14i 1/3/3", Fill_TopX14i (1, 3, 3), BX_1, 83);
   P_TopX14.Row ("TopX14 4/6/6", Fill_TopX14 (4, 6, 6), BX_4, 155);
   P_TopX14i.Row ("TopX14i 4/6/6", Fill_TopX14i (4, 6, 6), BX_4, 155);
   P_TopX14.Reject ("TopX14 1/2/3", Fill_TopX14 (1, 2, 3), Mismatch, 51);
   P_TopX14.Reject ("TopX14 1/2/2", Fill_TopX14 (1, 2, 2), Mismatch, 51);
   P_TopX14.Reject ("TopX14 0/3/2", Fill_TopX14 (0, 3, 2), Mismatch, 51);
   P_TopX14.Reject ("TopX14 1/3/2", Fill_TopX14 (1, 3, 2), Mismatch, 75);
   P_TopX14i.Reject ("TopX14i 1/2/3", Fill_TopX14i (1, 2, 3), Mismatch, 75);
   P_TopX14i.Reject ("TopX14i 1/2/2", Fill_TopX14i (1, 2, 2), Mismatch, 67);
   P_TopX14i.Reject ("TopX14i 0/3/2", Fill_TopX14i (0, 3, 2), Mismatch, 67);
   P_TopX14i.Reject ("TopX14i 1/3/2", Fill_TopX14i (1, 3, 2), Mismatch, 75);
   if not Failed then
      Ada.Text_IO.Put_Line ("acn-wire 041 (Ada): all rows passed");
   end if;
end Wire_Test;

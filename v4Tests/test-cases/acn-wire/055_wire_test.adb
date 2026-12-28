--  Checks of 055.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, cycle fe1; Issue 481): the rows of 055_wire_test.c.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_negative_items; use acn_wire_negative_items;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      type V_Type is private;
      with procedure Encode (V : V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode (V : in out V_Type; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Row (Name : String; V : V_Type; Bits : Natural; B0 : Asn1Byte);

   procedure Row (Name : String; V : V_Type; Bits : Natural; B0 : Asn1Byte) is
      BS : adaasn1rtl.encoding.Bitstream (4);
      D  : V_Type := V;
      R  : ASN1_RESULT;
   begin
      BS.Buffer := (others => 0);
      BS.Current_Bit_Pos := 0;
      Encode (V, BS, R);
      if not R.Success or else BS.Current_Bit_Pos /= Bits or else BS.Buffer (1) /= B0 then
         Fail (Name & ": encode" & Integer'Image (BS.Current_Bit_Pos) & Asn1Byte'Image (BS.Buffer (1)));
      end if;
      BS.Current_Bit_Pos := 0;
      Decode (D, BS, R);
      if not R.Success or else D /= V then
         Fail (Name & ": decode");
      end if;
   end Row;

   procedure Ee_Dec (V : in out Ee; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Ee_ACN_Decode_aux (V, BS, R);
   end Ee_Dec;
   procedure Dd_Dec (V : in out Dd; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Dd_ACN_Decode_aux (V, BS, R);
   end Dd_Dec;
   procedure Nn_Dec (V : in out Nn; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Nn_ACN_Decode_aux (V, BS, R);
   end Nn_Dec;
   procedure Oo_Dec (V : in out Oo; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Oo_ACN_Decode_aux (V, BS, R);
   end Oo_Dec;
   procedure Ee_Row is new Row (Ee, Ee_ACN_Encode_aux, Ee_Dec);
   procedure Dd_Row is new Row (Dd, Dd_ACN_Encode_aux, Dd_Dec);
   procedure Nn_Row is new Row (Nn, Nn_ACN_Encode_aux, Nn_Dec);
   procedure Oo_Row is new Row (Oo, Oo_ACN_Encode_aux, Oo_Dec);
   procedure T_Row is new Row (T, T_ACN_Encode_aux, T_ACN_Decode_aux);
   procedure S_Row is new Row (S, S_ACN_Encode_aux, S_ACN_Decode_aux);

   --  a code that is no item number
   procedure Reject (B0 : Asn1Byte) is
      BS : adaasn1rtl.encoding.Bitstream (4);
      V  : Ee;
      R  : ASN1_RESULT;
   begin
      BS.Buffer := (1 => B0, others => 0);
      BS.Current_Bit_Pos := 0;
      Ee_ACN_Decode_aux (V, BS, R);
      if R.Success or else R.ErrorCode /= ERR_ACN_DECODE_EE then
         Fail ("Ee: accepted" & Asn1Byte'Image (B0));
      end if;
   end Reject;

begin
   Ee_Row ("e1", e1, 3, 16#00#);
   Ee_Row ("e2", e2, 3, 16#C0#);
   Ee_Row ("e3", e3, 3, 16#60#);
   Reject (16#20#);
   Reject (16#A0#);
   Reject (16#E0#);
   Dd_Row ("d1", d1, 2, 16#00#);
   Dd_Row ("d2", d2, 2, 16#40#);
   Dd_Row ("d3", d3, 2, 16#80#);
   Dd_Row ("d4", d4, 2, 16#C0#);
   Nn_Row ("n1", n1, 3, 16#00#);
   Nn_Row ("n2", n2, 3, 16#80#);
   Nn_Row ("n3", n3, 3, 16#E0#);
   Oo_Row ("o1", o1, 0, 16#00#);
   T_Row ("T", (e => e2, d => d2, n => n2, o => o1), 8, 16#CC#);
   S_Row ("S e1", (c => (kind => e1_PRESENT, e1 => 0), z => 2), 5, 16#10#);
   S_Row ("S e2", (c => (kind => e2_PRESENT, e2 => 5), z => 2), 8, 16#D6#);
   S_Row ("S e3", (c => (kind => e3_PRESENT, e3 => True), z => 2), 6, 16#78#);
   Ada.Text_IO.Put_Line ("acn-wire/055 (Ada) done");
end Wire_Test;

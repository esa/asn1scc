--  Checks of 017.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, with and without -gnata; Issue 461): the rows of
--  017_wire_test.c. The Ada types already list the items in value order (type B is (b2, b3, b1)), but the codecs
--  wrote the declaration position of the item (B b1 00, expected 80); now the enumeration index of X.691 13.1, bytes
--  cross-checked with asn1tools 0.169. Streams of one octet (REQUIRED_BYTES; O: 0 bits in a stream of one octet).
--  Where Ada differs from C it is the place of the check, not the number: a component of a referenced type is decoded
--  without its validator, which runs on the whole SEQUENCE at the end (S2 rows y / v: position 8, C 6 for y).
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with enum_index; use enum_index;
procedure Wire_Test is

   procedure Fail (Msg : String) is
   begin
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      type T is private;
      Required_Bits : Natural;
      with procedure Encode
        (V : T; S : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
   package Rows is
      --  encode V: Bits bits, the octet B0; decoded back: V, position Bits
      procedure OK (Name : String; V : T; Bits : Natural; B0 : Asn1Byte);
      --  encode V: rejected with the code Err
      procedure Enc (Name : String; V : T; Err : Integer);
      --  decode the octet B0: V at position Pos
      procedure Dec_OK (Name : String; B0 : Asn1Byte; V : T; Pos : Natural);
      --  decode the octet B0: FALSE with the code Err at position Pos
      procedure Dec_Rej (Name : String; B0 : Asn1Byte; Err : Integer; Pos : Natural);
   end Rows;

   package body Rows is
      procedure OK (Name : String; V : T; Bits : Natural; B0 : Asn1Byte) is
         S : adaasn1rtl.encoding.Bitstream (1);
         D : T;
         R : ASN1_RESULT;
      begin
         if Bits > Required_Bits then
            Fail (Name & ": REQUIRED_BITS");
         end if;
         Encode (V, S, R);
         if not R.Success then
            Fail (Name & ": encode" & Integer'Image (R.ErrorCode));
            return;
         end if;
         if S.Current_Bit_Pos /= Bits or else S.Buffer (1) /= B0 then
            Fail (Name & ": encoded" & Integer'Image (S.Current_Bit_Pos) & Asn1Byte'Image (S.Buffer (1)));
         end if;
         S.Current_Bit_Pos := 0;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= Bits then
            Fail (Name & ": decode");
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end OK;

      procedure Enc (Name : String; V : T; Err : Integer) is
         S : adaasn1rtl.encoding.Bitstream (1);
         R : ASN1_RESULT;
      begin
         Encode (V, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= 0 then
            Fail (Name & ": encode" & Boolean'Image (R.Success) & Integer'Image (R.ErrorCode));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Enc;

      procedure Dec_OK (Name : String; B0 : Asn1Byte; V : T; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream (1);
         D : T;
         R : ASN1_RESULT;
      begin
         S.Buffer := (1 => B0);
         S.Current_Bit_Pos := 0;
         Decode (D, S, R);
         if not R.Success or else not Equal (D, V) or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": decode" & Boolean'Image (R.Success) & Integer'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Dec_OK;

      procedure Dec_Rej (Name : String; B0 : Asn1Byte; Err : Integer; Pos : Natural) is
         S : adaasn1rtl.encoding.Bitstream (1);
         D : T;
         R : ASN1_RESULT;
      begin
         S.Buffer := (1 => B0);
         S.Current_Bit_Pos := 0;
         Decode (D, S, R);
         if R.Success or else R.ErrorCode /= Err or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": decode" & Boolean'Image (R.Success) & Integer'Image (R.ErrorCode) &
                  Integer'Image (S.Current_Bit_Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Dec_Rej;
   end Rows;

   package RB is new Rows (B, B_REQUIRED_BITS_FOR_ENCODING, B_Encode, B_Decode, B_Equal);
   package RN is new Rows (N, N_REQUIRED_BITS_FOR_ENCODING, N_Encode, N_Decode, N_Equal);
   package RK is new Rows (K, K_REQUIRED_BITS_FOR_ENCODING, K_Encode, K_Decode, K_Equal);
   package RA is new Rows (A, A_REQUIRED_BITS_FOR_ENCODING, A_Encode, A_Decode, A_Equal);
   package RD is new Rows (D, D_REQUIRED_BITS_FOR_ENCODING, D_Encode, D_Decode, D_Equal);
   package RG is new Rows (G, G_REQUIRED_BITS_FOR_ENCODING, G_Encode, G_Decode, G_Equal);
   package RC is new Rows (C, C_REQUIRED_BITS_FOR_ENCODING, C_Encode, C_Decode, C_Equal);
   package RF is new Rows (F, F_REQUIRED_BITS_FOR_ENCODING, F_Encode, F_Decode, F_Equal);
   package RF2 is new Rows (F2, F2_REQUIRED_BITS_FOR_ENCODING, F2_Encode, F2_Decode, F2_Equal);
   package RD2 is new Rows (D2, D2_REQUIRED_BITS_FOR_ENCODING, D2_Encode, D2_Decode, D2_Equal);
   package RO is new Rows (O, O_REQUIRED_BITS_FOR_ENCODING, O_Encode, O_Decode, O_Equal);
   package RS is new Rows (S, S_REQUIRED_BITS_FOR_ENCODING, S_Encode, S_Decode, S_Equal);
   package RS2 is new Rows (S2, S2_REQUIRED_BITS_FOR_ENCODING, S2_Encode, S2_Decode, S2_Equal);
   package RCH is new Rows (CH, CH_REQUIRED_BITS_FOR_ENCODING, CH_Encode, CH_Decode, CH_Equal);
   package RSO is new Rows (SO, SO_REQUIRED_BITS_FOR_ENCODING, SO_Encode, SO_Decode, SO_Equal);

begin
   --  values out of declaration order: index = position after sorting by value
   RB.OK ("B b1", b1, 2, 16#80#);
   RB.OK ("B b2", b2, 2, 16#00#);
   RB.OK ("B b3", b3, 2, 16#40#);
   RB.Dec_Rej ("B index 3", 16#C0#, ERR_UPER_DECODE_B, 2);
   RN.OK ("N n1", n1, 2, 16#C0#);
   RN.OK ("N n2", n2, 2, 16#00#);
   RN.OK ("N n3", n3, 2, 16#80#);
   RN.OK ("N n4", n4, 2, 16#40#);
   RK.OK ("K k1", k1, 2, 16#00#);
   RK.OK ("K k2", k2, 2, 16#80#);
   RK.OK ("K k3", k3, 2, 16#40#);
   RK.Dec_Rej ("K index 3", 16#C0#, ERR_UPER_DECODE_K, 2);

   --  constrained new types: the index counts every item
   RA.OK ("A a1", a1, 2, 16#00#);
   RA.OK ("A a2", a2, 2, 16#40#);
   RA.Enc ("A a3", a3, ERR_A);
   RA.Dec_OK ("A index 0", 16#00#, a1, 2);
   RA.Dec_OK ("A index 1", 16#40#, a2, 2);
   RA.Dec_Rej ("A index 2", 16#80#, ERR_A, 2);
   RA.Dec_Rej ("A index 3", 16#C0#, ERR_UPER_DECODE_A, 2);
   RD.OK ("D a1", a1, 2, 16#00#);
   RD.OK ("D a2", a2, 2, 16#40#);
   RD.Enc ("D a3", a3, ERR_A);
   RD.Dec_OK ("D index 0", 16#00#, a1, 2);
   RD.Dec_OK ("D index 1", 16#40#, a2, 2);
   RD.Dec_Rej ("D index 2", 16#80#, ERR_A, 2);
   RD.Dec_Rej ("D index 3", 16#C0#, ERR_UPER_DECODE_A, 2);
   RG.OK ("G g2", g2, 2, 16#40#);
   RG.OK ("G g3", g3, 2, 16#80#);
   RG.Enc ("G g1", g1, ERR_G);
   RG.Enc ("G g4", g4, ERR_G);
   RG.Dec_Rej ("G index 0", 16#00#, ERR_G, 2);
   RG.Dec_OK ("G index 1", 16#40#, g2, 2);
   RG.Dec_OK ("G index 2", 16#80#, g3, 2);
   RG.Dec_Rej ("G index 3", 16#C0#, ERR_G, 2);
   RC.OK ("C c1", c1, 2, 16#C0#);
   RC.OK ("C c3", c3, 2, 16#80#);
   RC.Enc ("C c2", c2, ERR_C);
   RC.Enc ("C c4", c4, ERR_C);
   RC.Dec_Rej ("C index 0", 16#00#, ERR_C, 2);
   RC.Dec_Rej ("C index 1", 16#40#, ERR_C, 2);
   RC.Dec_OK ("C index 2", 16#80#, c3, 2);
   RC.Dec_OK ("C index 3", 16#C0#, c1, 2);

   --  subtypes: rejected with the code of the type whose constraint excludes the item
   RF.OK ("F b1", b1, 2, 16#80#);
   RF.OK ("F b2", b2, 2, 16#00#);
   RF.Enc ("F b3", b3, ERR_F_2);
   RF.Dec_OK ("F index 0", 16#00#, b2, 2);
   RF.Dec_Rej ("F index 1", 16#40#, ERR_F_2, 2);
   RF.Dec_OK ("F index 2", 16#80#, b1, 2);
   RF.Dec_Rej ("F index 3", 16#C0#, ERR_UPER_DECODE_F, 2);
   RF2.OK ("F2 b1", b1, 2, 16#80#);
   RF2.Enc ("F2 b2", b2, ERR_F2_2_2);
   RF2.Enc ("F2 b3", b3, ERR_F_2);
   RF2.Dec_Rej ("F2 index 0", 16#00#, ERR_F2_2_2, 2);
   RF2.Dec_Rej ("F2 index 1", 16#40#, ERR_F_2, 2);
   RF2.Dec_OK ("F2 index 2", 16#80#, b1, 2);
   RF2.Dec_Rej ("F2 index 3", 16#C0#, ERR_UPER_DECODE_F2, 2);
   RD2.OK ("D2 a1", a1, 2, 16#00#);
   RD2.Enc ("D2 a2", a2, ERR_D2_2);
   RD2.Enc ("D2 a3", a3, ERR_A);
   RD2.Dec_OK ("D2 index 0", 16#00#, a1, 2);
   RD2.Dec_Rej ("D2 index 1", 16#40#, ERR_D2_2, 2);
   RD2.Dec_Rej ("D2 index 2", 16#80#, ERR_A, 2);
   RD2.Dec_Rej ("D2 index 3", 16#C0#, ERR_UPER_DECODE_D2, 2);

   --  one item: no bits
   RO.OK ("O o1", o1, 0, 16#00#);
   RO.Dec_OK ("O", 16#FF#, o1, 0);

   --  components
   RS.OK ("S 1", S'(flag => True, x => b1, y => n1, z => k2), 7, 16#DC#);
   RS.OK ("S 2", S'(flag => False, x => b2, y => n2, z => k3), 7, 16#02#);
   RS.OK ("S 3", S'(flag => True, x => b3, y => n4, z => k1), 7, 16#A8#);
   RS2.OK ("S2 1", S2'(x => a1, z => zp, y => a2, v => a1), 8, 16#24#);
   RS2.OK ("S2 2", S2'(x => a1, z => zq, y => a1, v => a2), 8, 16#01#);
   RS2.Enc ("S2 x a2", S2'(x => a2, z => zp, y => a1, v => a1), ERR_S2_X_2);
   RS2.Enc ("S2 z zr", S2'(x => a1, z => zr, y => a1, v => a1), ERR_S2_Z);
   RS2.Enc ("S2 y a3", S2'(x => a1, z => zp, y => a3, v => a1), ERR_A);
   RS2.Enc ("S2 v a3", S2'(x => a1, z => zp, y => a1, v => a3), ERR_A);
   RS2.Dec_Rej ("S2 x index 1", 16#40#, ERR_S2_X_2, 8);
   RS2.Dec_Rej ("S2 z index 1", 16#10#, ERR_S2_Z, 8);
   RS2.Dec_Rej ("S2 z index 3", 16#30#, ERR_UPER_DECODE_S2_Z, 4);
   RS2.Dec_Rej ("S2 y index 2", 16#08#, ERR_A, 8);
   RS2.Dec_Rej ("S2 v index 2", 16#02#, ERR_A, 8);
   RCH.OK ("CH cb b1", CH'(kind => cb_PRESENT, cb => b1), 3, 16#40#);
   RCH.OK ("CH cb b3", CH'(kind => cb_PRESENT, cb => b3), 3, 16#20#);
   RCH.OK ("CH cn n1", CH'(kind => cn_PRESENT, cn => n1), 3, 16#E0#);
   RCH.OK ("CH cn n2", CH'(kind => cn_PRESENT, cn => n2), 3, 16#80#);
   RCH.Dec_Rej ("CH cb index 3", 16#60#, ERR_UPER_DECODE_B, 3);
   RSO.OK ("SO 1", SO'(Length => 1, Data => (others => n1)), 4, 16#30#);
   RSO.OK ("SO 3", SO'(Length => 3, Data => (n2, n3, n4)), 8, 16#89#);
   RSO.OK ("SO 2", SO'(Length => 2, Data => (n4, n1, n1)), 6, 16#5C#);
end Wire_Test;

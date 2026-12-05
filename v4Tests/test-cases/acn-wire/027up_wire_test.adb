--  Checks of 027up.asn1 / 027up.acn in Ada (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only (legacy rejects a
--  field that determines a component outside its type), with and without -gnata; Issue 302): an aligned ACN field
--  exposed upward from a referenced type (a BOOLEAN present-when flag aligned to a byte, an INTEGER size aligned to a
--  word, also in an OPTIONAL holder), the rows of 027_wire_test.c built with -DWIRE_ACNV2, from bits 0, 2, 3, 10, 11
--  and 19 (2 / 10: the field starts exactly on its byte / word boundary). Same row checks as 027_wire_test.adb.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_deferred_align_up; use acn_wire_deferred_align_up;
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
        (V : T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Decode
        (V : in out T; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Equal (V1, V2 : T) return Boolean;
      with function Init return T;
   package Rows is
      procedure Row (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural);
   end Rows;

   package body Rows is

      --  encode V from bit Off into a stream of exactly (Off + REQUIRED_BITS + 7) / 8 octets: success, end bit position
      --  and bytes pinned, nothing after the end; decode from the same stream holding only the written octets
      procedure Row (Name : String; V : T; Off : Natural; Expected : OctetBuffer; End_Bit : Natural) is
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
         if not R.Success then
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
      end Row;

   end Rows;

   procedure Dec_Chain (V : in out Chain; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Chain_ACN_Decode_aux (V, S, R);
   end Dec_Chain;
   package P_Chain is new Rows (Chain, Chain_REQUIRED_BITS_FOR_ACN_ENCODING, Chain_ACN_Encode_aux, Dec_Chain, Chain_Equal, Chain_Init);

   procedure Dec_ChainW (V : in out ChainW; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      ChainW_ACN_Decode_aux (V, S, R);
   end Dec_ChainW;
   package P_ChainW is new Rows (ChainW, ChainW_REQUIRED_BITS_FOR_ACN_ENCODING, ChainW_ACN_Encode_aux, Dec_ChainW, ChainW_Equal, ChainW_Init);

   procedure Dec_OptX (V : in out OptX; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      OptX_ACN_Decode_aux (V, S, R);
   end Dec_OptX;
   package P_OptX is new Rows (OptX, OptX_REQUIRED_BITS_FOR_ACN_ENCODING, OptX_ACN_Encode_aux, Dec_OptX, OptX_Equal, OptX_Init);

   procedure Check_chain is
      V : Chain := Chain_Init;
   begin
      V.pre := 5; V.first.bits := 3; V.Exist.second := 1; V.second.bits := 16#55#;
      P_Chain.Row ("chain", V, 0, (16#AC#, 16#D5#), 16);
      P_Chain.Row ("chain", V, 2, (16#2B#, 16#D5#), 16);
      P_Chain.Row ("chain", V, 3, (16#15#, 16#80#, 16#D5#), 24);
      P_Chain.Row ("chain", V, 10, (16#00#, 16#2B#, 16#D5#), 24);
      P_Chain.Row ("chain", V, 11, (16#00#, 16#15#, 16#80#, 16#D5#), 32);
      P_Chain.Row ("chain", V, 19, (16#00#, 16#00#, 16#15#, 16#80#, 16#D5#), 40);
   end Check_chain;

   procedure Check_chainabs is
      V : Chain := Chain_Init;
   begin
      V.pre := 2; V.first.bits := 6; V.Exist.second := 0;
      P_Chain.Row ("chainabs", V, 0, (16#58#, 16#00#), 9);
      P_Chain.Row ("chainabs", V, 2, (16#16#, 16#00#), 9);
      P_Chain.Row ("chainabs", V, 3, (16#0B#, 16#00#, 16#00#), 17);
      P_Chain.Row ("chainabs", V, 10, (16#00#, 16#16#, 16#00#), 17);
      P_Chain.Row ("chainabs", V, 11, (16#00#, 16#0B#, 16#00#, 16#00#), 25);
      P_Chain.Row ("chainabs", V, 19, (16#00#, 16#00#, 16#0B#, 16#00#, 16#00#), 33);
   end Check_chainabs;

   procedure Check_chainw is
      V : ChainW := ChainW_Init;
   begin
      V.pre := 5; V.hd.a := 2; V.l.Length := 2; V.l.Data (1 .. 2) := (1, 7);
      P_ChainW.Row ("chainw", V, 0, (16#A8#, 16#00#, 16#47#, 16#80#), 25);
      P_ChainW.Row ("chainw", V, 2, (16#2A#, 16#00#, 16#47#, 16#80#), 25);
      P_ChainW.Row ("chainw", V, 3, (16#15#, 16#00#, 16#47#, 16#80#), 25);
      P_ChainW.Row ("chainw", V, 10, (16#00#, 16#2A#, 16#47#, 16#80#), 25);
      P_ChainW.Row ("chainw", V, 11, (16#00#, 16#15#, 16#00#, 16#00#, 16#47#, 16#80#), 41);
      P_ChainW.Row ("chainw", V, 19, (16#00#, 16#00#, 16#15#, 16#00#, 16#47#, 16#80#), 41);
   end Check_chainw;

   procedure Check_optx is
      V : OptX := OptX_Init;
   begin
      V.pre := 5; V.Exist.g := 1; V.g.hd.a := 2; V.g.l.Length := 1; V.g.l.Data (1) := 6; V.z := 3;
      P_OptX.Row ("optx", V, 0, (16#D4#, 16#00#, 16#3B#), 24);
      P_OptX.Row ("optx", V, 2, (16#35#, 16#00#, 16#3B#), 24);
      P_OptX.Row ("optx", V, 3, (16#1A#, 16#80#, 16#3B#), 24);
      P_OptX.Row ("optx", V, 10, (16#00#, 16#35#, 16#00#, 16#00#, 16#3B#), 40);
      P_OptX.Row ("optx", V, 11, (16#00#, 16#1A#, 16#80#, 16#00#, 16#3B#), 40);
      P_OptX.Row ("optx", V, 19, (16#00#, 16#00#, 16#1A#, 16#80#, 16#3B#), 40);
   end Check_optx;

   procedure Check_optxabs is
      V : OptX := OptX_Init;
   begin
      V.pre := 4; V.Exist.g := 0; V.z := 1;
      P_OptX.Row ("optxabs", V, 0, (1 => 16#44#), 6);
      P_OptX.Row ("optxabs", V, 2, (1 => 16#11#), 8);
      P_OptX.Row ("optxabs", V, 3, (16#08#, 16#80#), 9);
      P_OptX.Row ("optxabs", V, 10, (16#00#, 16#11#), 16);
      P_OptX.Row ("optxabs", V, 11, (16#00#, 16#08#, 16#80#), 17);
      P_OptX.Row ("optxabs", V, 19, (16#00#, 16#00#, 16#08#, 16#80#), 25);
   end Check_optxabs;
begin
   Check_chain;
   Check_chainabs;
   Check_chainw;
   Check_optx;
   Check_optxabs;
end Wire_Test;

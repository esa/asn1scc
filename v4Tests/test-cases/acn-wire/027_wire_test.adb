--  Checks of 027.asn1 / 027.acn in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and without
--  -gnata; Issue 302): the full rows of 027_wire_test.c. An ACN inserted field with align-to-next (byte / word /
--  dword) that --acn-v2 defers (InitDet / PatchDet) lost its alignment in the --acn-v2 encoder (the decoder kept it);
--  an aligned field of an INTEGER type (uPER-like, PrmW / PwD / SibB) was not deferred at all and failed to encode.
--  MA / MB / MS: a mapping-function on such a field, which its own encoder and decoder ignore (legacy too), was
--  applied by the --acn-v2 PatchDet; NA / NB: a range below 0 printed the offset as `- -1` (Ada did not compile).
--  Each value is encoded with the _aux encoder from bits 0, 3, 5, 11, 13, 19 and 29 (5 / 13 / 29: the field starts
--  exactly on its byte / word / dword boundary, no padding) into a stream of exactly
--  (start + REQUIRED_BITS + 7) / 8 octets: success, end bit position and bytes pinned (legacy's bytes; nothing written
--  after the end), then decoded from the same stream holding only the written octets (Equal, end position). No short
--  buffers: a stream shorter than REQUIRED_BITS violates the encoder precondition.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_deferred_align; use acn_wire_deferred_align;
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

   procedure Dec_T1 (V : in out T1; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      T1_ACN_Decode_aux (V, S, R);
   end Dec_T1;
   package P_T1 is new Rows (T1, T1_REQUIRED_BITS_FOR_ACN_ENCODING, T1_ACN_Encode_aux, Dec_T1, T1_Equal, T1_Init);

   procedure Dec_T2 (V : in out T2; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      T2_ACN_Decode_aux (V, S, R);
   end Dec_T2;
   package P_T2 is new Rows (T2, T2_REQUIRED_BITS_FOR_ACN_ENCODING, T2_ACN_Encode_aux, Dec_T2, T2_Equal, T2_Init);

   procedure Dec_T4 (V : in out T4; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      T4_ACN_Decode_aux (V, S, R);
   end Dec_T4;
   package P_T4 is new Rows (T4, T4_REQUIRED_BITS_FOR_ACN_ENCODING, T4_ACN_Encode_aux, Dec_T4, T4_Equal, T4_Init);

   procedure Dec_T6 (V : in out T6; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      T6_ACN_Decode_aux (V, S, R);
   end Dec_T6;
   package P_T6 is new Rows (T6, T6_REQUIRED_BITS_FOR_ACN_ENCODING, T6_ACN_Encode_aux, Dec_T6, T6_Equal, T6_Init);

   procedure Dec_Prm (V : in out Prm; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Prm_ACN_Decode_aux (V, S, R);
   end Dec_Prm;
   package P_Prm is new Rows (Prm, Prm_REQUIRED_BITS_FOR_ACN_ENCODING, Prm_ACN_Encode_aux, Dec_Prm, Prm_Equal, Prm_Init);

   procedure Dec_Le (V : in out Le; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Le_ACN_Decode_aux (V, S, R);
   end Dec_Le;
   package P_Le is new Rows (Le, Le_REQUIRED_BITS_FOR_ACN_ENCODING, Le_ACN_Encode_aux, Dec_Le, Le_Equal, Le_Init);

   procedure Dec_Opt (V : in out Opt; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Opt_ACN_Decode_aux (V, S, R);
   end Dec_Opt;
   package P_Opt is new Rows (Opt, Opt_REQUIRED_BITS_FOR_ACN_ENCODING, Opt_ACN_Encode_aux, Dec_Opt, Opt_Equal, Opt_Init);

   procedure Dec_Els (V : in out Els; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      Els_ACN_Decode_aux (V, S, R);
   end Dec_Els;
   package P_Els is new Rows (Els, Els_REQUIRED_BITS_FOR_ACN_ENCODING, Els_ACN_Encode_aux, Dec_Els, Els_Equal, Els_Init);

   procedure Dec_PrmW (V : in out PrmW; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      PrmW_ACN_Decode_aux (V, S, R);
   end Dec_PrmW;
   package P_PrmW is new Rows (PrmW, PrmW_REQUIRED_BITS_FOR_ACN_ENCODING, PrmW_ACN_Encode_aux, Dec_PrmW, PrmW_Equal, PrmW_Init);

   procedure Dec_PwD (V : in out PwD; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      PwD_ACN_Decode_aux (V, S, R);
   end Dec_PwD;
   package P_PwD is new Rows (PwD, PwD_REQUIRED_BITS_FOR_ACN_ENCODING, PwD_ACN_Encode_aux, Dec_PwD, PwD_Equal, PwD_Init);

   procedure Dec_SibB (V : in out SibB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      SibB_ACN_Decode_aux (V, S, R);
   end Dec_SibB;
   package P_SibB is new Rows (SibB, SibB_REQUIRED_BITS_FOR_ACN_ENCODING, SibB_ACN_Encode_aux, Dec_SibB, SibB_Equal, SibB_Init);

   procedure Dec_MA (V : in out MA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      MA_ACN_Decode_aux (V, S, R);
   end Dec_MA;
   package P_MA is new Rows (MA, MA_REQUIRED_BITS_FOR_ACN_ENCODING, MA_ACN_Encode_aux, Dec_MA, MA_Equal, MA_Init);

   procedure Dec_MB (V : in out MB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      MB_ACN_Decode_aux (V, S, R);
   end Dec_MB;
   package P_MB is new Rows (MB, MB_REQUIRED_BITS_FOR_ACN_ENCODING, MB_ACN_Encode_aux, Dec_MB, MB_Equal, MB_Init);

   procedure Dec_MS (V : in out MS; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      MS_ACN_Decode_aux (V, S, R);
   end Dec_MS;
   package P_MS is new Rows (MS, MS_REQUIRED_BITS_FOR_ACN_ENCODING, MS_ACN_Encode_aux, Dec_MS, MS_Equal, MS_Init);

   procedure Dec_NA (V : in out NA; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      NA_ACN_Decode_aux (V, S, R);
   end Dec_NA;
   package P_NA is new Rows (NA, NA_REQUIRED_BITS_FOR_ACN_ENCODING, NA_ACN_Encode_aux, Dec_NA, NA_Equal, NA_Init);

   procedure Dec_NB (V : in out NB; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT) is
   begin
      NB_ACN_Decode_aux (V, S, R);
   end Dec_NB;
   package P_NB is new Rows (NB, NB_REQUIRED_BITS_FOR_ACN_ENCODING, NB_ACN_Encode_aux, Dec_NB, NB_Equal, NB_Init);

   procedure Check_t1 is
      V : T1 := T1_Init;
   begin
      V.b := 5; V.h.ch := (kind => only_PRESENT, only => 0); V.z := 2;
      P_T1.Row ("t1", V, 0, (16#A0#, 16#80#), 10);
      P_T1.Row ("t1", V, 3, (16#14#, 16#80#), 10);
      P_T1.Row ("t1", V, 5, (16#05#, 16#80#), 10);
      P_T1.Row ("t1", V, 11, (16#00#, 16#14#, 16#80#), 18);
      P_T1.Row ("t1", V, 13, (16#00#, 16#05#, 16#80#), 18);
      P_T1.Row ("t1", V, 19, (16#00#, 16#00#, 16#14#, 16#80#), 26);
      P_T1.Row ("t1", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#80#), 34);
   end Check_t1;

   procedure Check_t2 is
      V : T2 := T2_Init;
   begin
      V.b := 5; V.ch := (kind => b_PRESENT, b => 3); V.z := 2;
      P_T2.Row ("t2", V, 0, (16#A0#, 16#00#, 16#F0#), 21);
      P_T2.Row ("t2", V, 3, (16#14#, 16#00#, 16#F0#), 21);
      P_T2.Row ("t2", V, 5, (16#05#, 16#00#, 16#F0#), 21);
      P_T2.Row ("t2", V, 11, (16#00#, 16#14#, 16#F0#), 21);
      P_T2.Row ("t2", V, 13, (16#00#, 16#05#, 16#F0#), 21);
      P_T2.Row ("t2", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#F0#), 37);
      P_T2.Row ("t2", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#F0#), 37);
   end Check_t2;

   procedure Check_t2a is
      V : T2 := T2_Init;
   begin
      V.b := 1; V.ch := (kind => a_PRESENT, a => 0); V.z := 3;
      P_T2.Row ("t2a", V, 0, (16#20#, 16#00#, 16#60#), 19);
      P_T2.Row ("t2a", V, 3, (16#04#, 16#00#, 16#60#), 19);
      P_T2.Row ("t2a", V, 5, (16#01#, 16#00#, 16#60#), 19);
      P_T2.Row ("t2a", V, 11, (16#00#, 16#04#, 16#60#), 19);
      P_T2.Row ("t2a", V, 13, (16#00#, 16#01#, 16#60#), 19);
      P_T2.Row ("t2a", V, 19, (16#00#, 16#00#, 16#04#, 16#00#, 16#60#), 35);
      P_T2.Row ("t2a", V, 29, (16#00#, 16#00#, 16#00#, 16#01#, 16#60#), 35);
   end Check_t2a;

   procedure Check_t4 is
      V : T4 := T4_Init;
   begin
      V.b := 5; V.o.Exist.v := 1; V.o.v := 3; V.z := 2;
      P_T4.Row ("t4", V, 0, (16#A0#, 16#00#, 16#00#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 3, (16#14#, 16#00#, 16#00#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 5, (16#05#, 16#00#, 16#00#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 11, (16#00#, 16#14#, 16#00#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 13, (16#00#, 16#05#, 16#00#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#F0#), 37);
      P_T4.Row ("t4", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#F0#), 37);
   end Check_t4;

   procedure Check_t4abs is
      V : T4 := T4_Init;
   begin
      V.b := 6; V.o.Exist.v := 0; V.z := 1;
      P_T4.Row ("t4abs", V, 0, (16#C0#, 16#00#, 16#00#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 3, (16#18#, 16#00#, 16#00#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 5, (16#06#, 16#00#, 16#00#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 11, (16#00#, 16#18#, 16#00#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 13, (16#00#, 16#06#, 16#00#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 19, (16#00#, 16#00#, 16#18#, 16#00#, 16#20#), 35);
      P_T4.Row ("t4abs", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#20#), 35);
   end Check_t4abs;

   procedure Check_t6 is
      V : T6 := T6_Init;
   begin
      V.b := 5; V.c.a := 16#A5#; V.z := 2;
      P_T6.Row ("t6", V, 0, (16#A0#, 16#0D#, 16#2C#), 23);
      P_T6.Row ("t6", V, 3, (16#14#, 16#0D#, 16#2C#), 23);
      P_T6.Row ("t6", V, 5, (16#05#, 16#0D#, 16#2C#), 23);
      P_T6.Row ("t6", V, 11, (16#00#, 16#14#, 16#0D#, 16#2C#), 31);
      P_T6.Row ("t6", V, 13, (16#00#, 16#05#, 16#0D#, 16#2C#), 31);
      P_T6.Row ("t6", V, 19, (16#00#, 16#00#, 16#14#, 16#0D#, 16#2C#), 39);
      P_T6.Row ("t6", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#0D#, 16#2C#), 47);
   end Check_t6;

   procedure Check_prm is
      V : Prm := Prm_Init;
   begin
      V.b := 5; V.p.l.Length := 3; V.p.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_Prm.Row ("prm", V, 0, (16#A0#, 16#67#, 16#A8#), 22);
      P_Prm.Row ("prm", V, 3, (16#14#, 16#67#, 16#A8#), 22);
      P_Prm.Row ("prm", V, 5, (16#05#, 16#67#, 16#A8#), 22);
      P_Prm.Row ("prm", V, 11, (16#00#, 16#14#, 16#67#, 16#A8#), 30);
      P_Prm.Row ("prm", V, 13, (16#00#, 16#05#, 16#67#, 16#A8#), 30);
      P_Prm.Row ("prm", V, 19, (16#00#, 16#00#, 16#14#, 16#67#, 16#A8#), 38);
      P_Prm.Row ("prm", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#67#, 16#A8#), 46);
   end Check_prm;

   procedure Check_le is
      V : Le := Le_Init;
   begin
      V.b := 6; V.p.l.Length := 2; V.p.l.Data (1 .. 2) := (3, 4); V.z := 1;
      P_Le.Row ("le", V, 0, (16#C0#, 16#00#, 16#02#, 16#00#, 16#71#), 40);
      P_Le.Row ("le", V, 3, (16#18#, 16#00#, 16#02#, 16#00#, 16#71#), 40);
      P_Le.Row ("le", V, 5, (16#06#, 16#00#, 16#02#, 16#00#, 16#71#), 40);
      P_Le.Row ("le", V, 11, (16#00#, 16#18#, 16#02#, 16#00#, 16#71#), 40);
      P_Le.Row ("le", V, 13, (16#00#, 16#06#, 16#02#, 16#00#, 16#71#), 40);
      P_Le.Row ("le", V, 19, (16#00#, 16#00#, 16#18#, 16#00#, 16#02#, 16#00#, 16#71#), 56);
      P_Le.Row ("le", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#02#, 16#00#, 16#71#), 56);
   end Check_le;

   procedure Check_opt is
      V : Opt := Opt_Init;
   begin
      V.b := 5; V.Exist.h := 1; V.h.w.l.Length := 1; V.h.w.l.Data (1) := 6; V.z := 3;
      P_Opt.Row ("opt", V, 0, (16#D0#, 16#3B#), 16);
      P_Opt.Row ("opt", V, 3, (16#1A#, 16#3B#), 16);
      P_Opt.Row ("opt", V, 5, (16#06#, 16#80#, 16#3B#), 24);
      P_Opt.Row ("opt", V, 11, (16#00#, 16#1A#, 16#3B#), 24);
      P_Opt.Row ("opt", V, 13, (16#00#, 16#06#, 16#80#, 16#3B#), 32);
      P_Opt.Row ("opt", V, 19, (16#00#, 16#00#, 16#1A#, 16#3B#), 32);
      P_Opt.Row ("opt", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#80#, 16#3B#), 48);
   end Check_opt;

   procedure Check_optabs is
      V : Opt := Opt_Init;
   begin
      V.b := 5; V.Exist.h := 0; V.z := 3;
      P_Opt.Row ("optabs", V, 0, (1 => 16#5C#), 6);
      P_Opt.Row ("optabs", V, 3, (16#0B#, 16#80#), 9);
      P_Opt.Row ("optabs", V, 5, (16#02#, 16#E0#), 11);
      P_Opt.Row ("optabs", V, 11, (16#00#, 16#0B#, 16#80#), 17);
      P_Opt.Row ("optabs", V, 13, (16#00#, 16#02#, 16#E0#), 19);
      P_Opt.Row ("optabs", V, 19, (16#00#, 16#00#, 16#0B#, 16#80#), 25);
      P_Opt.Row ("optabs", V, 29, (16#00#, 16#00#, 16#00#, 16#02#, 16#E0#), 35);
   end Check_optabs;

   procedure Check_els is
      V : Els := Els_Init;
   begin
      V.b := 5; V.items.Length := 2; V.items.Data (1).w.l.Length := 2; V.items.Data (1).w.l.Data (1 .. 2) := (1, 2); V.items.Data (2).w.l.Length := 1; V.items.Data (2).w.l.Data (1) := 7;
      P_Els.Row ("els", V, 0, (16#A8#, 16#45#, 16#00#, 16#3C#), 30);
      P_Els.Row ("els", V, 3, (16#15#, 16#45#, 16#00#, 16#3C#), 30);
      P_Els.Row ("els", V, 5, (16#05#, 16#40#, 16#45#, 16#00#, 16#3C#), 38);
      P_Els.Row ("els", V, 11, (16#00#, 16#15#, 16#45#, 16#00#, 16#3C#), 38);
      P_Els.Row ("els", V, 13, (16#00#, 16#05#, 16#40#, 16#45#, 16#00#, 16#3C#), 46);
      P_Els.Row ("els", V, 19, (16#00#, 16#00#, 16#15#, 16#45#, 16#00#, 16#3C#), 46);
      P_Els.Row ("els", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#40#, 16#45#, 16#00#, 16#3C#), 62);
   end Check_els;

   procedure Check_prmw is
      V : PrmW := PrmW_Init;
   begin
      V.b := 5; V.p.l.Length := 3; V.p.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_PrmW.Row ("prmw", V, 0, (16#A0#, 16#00#, 16#67#, 16#A8#), 30);
      P_PrmW.Row ("prmw", V, 3, (16#14#, 16#00#, 16#67#, 16#A8#), 30);
      P_PrmW.Row ("prmw", V, 5, (16#05#, 16#00#, 16#67#, 16#A8#), 30);
      P_PrmW.Row ("prmw", V, 11, (16#00#, 16#14#, 16#67#, 16#A8#), 30);
      P_PrmW.Row ("prmw", V, 13, (16#00#, 16#05#, 16#67#, 16#A8#), 30);
      P_PrmW.Row ("prmw", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#67#, 16#A8#), 46);
      P_PrmW.Row ("prmw", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#67#, 16#A8#), 46);
   end Check_prmw;

   procedure Check_pwd is
      V : PwD := PwD_Init;
   begin
      V.b := 5; V.o := (kind => ib_PRESENT, ib => 3); V.z := 2;
      P_PwD.Row ("pwd", V, 0, (16#A0#, 16#00#, 16#00#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 3, (16#14#, 16#00#, 16#00#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 5, (16#05#, 16#00#, 16#00#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 11, (16#00#, 16#14#, 16#00#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 13, (16#00#, 16#05#, 16#00#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#78#), 38);
      P_PwD.Row ("pwd", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#78#), 38);
   end Check_pwd;

   procedure Check_pwda is
      V : PwD := PwD_Init;
   begin
      V.b := 6; V.o := (kind => ia_PRESENT, ia => 0); V.z := 1;
      P_PwD.Row ("pwda", V, 0, (16#C0#, 16#00#, 16#00#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 3, (16#18#, 16#00#, 16#00#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 5, (16#06#, 16#00#, 16#00#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 11, (16#00#, 16#18#, 16#00#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 13, (16#00#, 16#06#, 16#00#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 19, (16#00#, 16#00#, 16#18#, 16#00#, 16#10#), 36);
      P_PwD.Row ("pwda", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#10#), 36);
   end Check_pwda;

   procedure Check_ma is
      V : MA := MA_Init;
   begin
      V.b := 5; V.p.l.Length := 3; V.p.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_MA.Row ("ma", V, 0, (16#AC#, 16#F5#, 16#00#), 17);
      P_MA.Row ("ma", V, 3, (16#15#, 16#9E#, 16#A0#), 20);
      P_MA.Row ("ma", V, 5, (16#05#, 16#67#, 16#A8#), 22);
      P_MA.Row ("ma", V, 11, (16#00#, 16#15#, 16#9E#, 16#A0#), 28);
      P_MA.Row ("ma", V, 13, (16#00#, 16#05#, 16#67#, 16#A8#), 30);
      P_MA.Row ("ma", V, 19, (16#00#, 16#00#, 16#15#, 16#9E#, 16#A0#), 36);
      P_MA.Row ("ma", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#67#, 16#A8#), 46);
   end Check_ma;

   procedure Check_mb is
      V : MB := MB_Init;
   begin
      V.b := 5; V.p.l.Length := 3; V.p.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_MB.Row ("mb", V, 0, (16#A0#, 16#00#, 16#67#, 16#A8#), 30);
      P_MB.Row ("mb", V, 3, (16#14#, 16#00#, 16#67#, 16#A8#), 30);
      P_MB.Row ("mb", V, 5, (16#05#, 16#00#, 16#67#, 16#A8#), 30);
      P_MB.Row ("mb", V, 11, (16#00#, 16#14#, 16#67#, 16#A8#), 30);
      P_MB.Row ("mb", V, 13, (16#00#, 16#05#, 16#67#, 16#A8#), 30);
      P_MB.Row ("mb", V, 19, (16#00#, 16#00#, 16#14#, 16#00#, 16#67#, 16#A8#), 46);
      P_MB.Row ("mb", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#67#, 16#A8#), 46);
   end Check_mb;

   procedure Check_ms is
      V : MS := MS_Init;
   begin
      V.b := 5; V.l.Length := 2; V.l.Data (1 .. 2) := (3, 4); V.z := 1;
      P_MS.Row ("ms", V, 0, (16#A9#, 16#C4#), 14);
      P_MS.Row ("ms", V, 3, (16#15#, 16#38#, 16#80#), 17);
      P_MS.Row ("ms", V, 5, (16#05#, 16#4E#, 16#20#), 19);
      P_MS.Row ("ms", V, 11, (16#00#, 16#15#, 16#38#, 16#80#), 25);
      P_MS.Row ("ms", V, 13, (16#00#, 16#05#, 16#4E#, 16#20#), 27);
      P_MS.Row ("ms", V, 19, (16#00#, 16#00#, 16#15#, 16#38#, 16#80#), 33);
      P_MS.Row ("ms", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#4E#, 16#20#), 43);
   end Check_ms;

   procedure Check_na is
      V : NA := NA_Init;
   begin
      V.b := 5; V.p.l.Length := 3; V.p.l.Data (1 .. 3) := (1, 7, 2); V.z := 2;
      P_NA.Row ("na", V, 0, (16#B0#, 16#F5#, 16#00#), 17);
      P_NA.Row ("na", V, 3, (16#16#, 16#1E#, 16#A0#), 20);
      P_NA.Row ("na", V, 5, (16#05#, 16#87#, 16#A8#), 22);
      P_NA.Row ("na", V, 11, (16#00#, 16#16#, 16#1E#, 16#A0#), 28);
      P_NA.Row ("na", V, 13, (16#00#, 16#05#, 16#87#, 16#A8#), 30);
      P_NA.Row ("na", V, 19, (16#00#, 16#00#, 16#16#, 16#1E#, 16#A0#), 36);
      P_NA.Row ("na", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#87#, 16#A8#), 46);
   end Check_na;

   procedure Check_nb is
      V : NB := NB_Init;
   begin
      V.b := 6; V.p.l.Length := 0; V.z := 1;
      P_NB.Row ("nb", V, 0, (16#C0#, 16#00#, 16#28#), 21);
      P_NB.Row ("nb", V, 3, (16#18#, 16#00#, 16#28#), 21);
      P_NB.Row ("nb", V, 5, (16#06#, 16#00#, 16#28#), 21);
      P_NB.Row ("nb", V, 11, (16#00#, 16#18#, 16#28#), 21);
      P_NB.Row ("nb", V, 13, (16#00#, 16#06#, 16#28#), 21);
      P_NB.Row ("nb", V, 19, (16#00#, 16#00#, 16#18#, 16#00#, 16#28#), 37);
      P_NB.Row ("nb", V, 29, (16#00#, 16#00#, 16#00#, 16#06#, 16#28#), 37);
   end Check_nb;

   procedure Check_sibb is
      V : SibB := SibB_Init;
   begin
      V.b := 5; V.l.Length := 2; V.l.Data (1 .. 2) := (3, 4); V.z := 1;
      P_SibB.Row ("sibb", V, 0, (16#A0#, 16#4E#, 16#20#), 19);
      P_SibB.Row ("sibb", V, 3, (16#14#, 16#4E#, 16#20#), 19);
      P_SibB.Row ("sibb", V, 5, (16#05#, 16#4E#, 16#20#), 19);
      P_SibB.Row ("sibb", V, 11, (16#00#, 16#14#, 16#4E#, 16#20#), 27);
      P_SibB.Row ("sibb", V, 13, (16#00#, 16#05#, 16#4E#, 16#20#), 27);
      P_SibB.Row ("sibb", V, 19, (16#00#, 16#00#, 16#14#, 16#4E#, 16#20#), 35);
      P_SibB.Row ("sibb", V, 29, (16#00#, 16#00#, 16#00#, 16#05#, 16#4E#, 16#20#), 43);
   end Check_sibb;
begin
   Check_t1;
   Check_t2;
   Check_t2a;
   Check_t4;
   Check_t4abs;
   Check_t6;
   Check_prm;
   Check_le;
   Check_opt;
   Check_optabs;
   Check_els;
   Check_prmw;
   Check_pwd;
   Check_pwda;
   Check_sibb;
   Check_ma;
   Check_mb;
   Check_ms;
   Check_na;
   Check_nb;
end Wire_Test;

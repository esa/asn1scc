--  Checks of 022.asn1 with 022b.asn1 in Ada (run by v4Tests/scripts/runWireTests.sh, with -typePrefix T_ and, without the T_ of the
--  names below, without a prefix; both orders of the modules, legacy and --acn-v2; Issues 169, 515, 516, 523): the rows of
--  CHARS in 022_wire_test.c: for every character the validator and both encoders accept the string of two of it exactly when it is in
--  the set, and it decodes to itself.
with Ada.Command_Line;
with Ada.Strings.Fixed;
with Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with UPER_WIRE_FROM;
with UPER_WIRE_FROM_LIB;
procedure Wire_Test is
   package F renames UPER_WIRE_FROM;
   package L renames UPER_WIRE_FROM_LIB;

   Failures : Natural := 0;

   procedure Bad (Name, What : String; C : Character) is
   begin
      Failures := Failures + 1;
      if Failures <= 40 then
         Ada.Text_IO.Put_Line ("FAILED: " & Name & Integer'Image (Character'Pos (C)) & ": " & What);
      end if;
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Bad;

   --  the string of two C in an array of Len characters
   function S2 (C : Character; Len : Positive) return String is ((1 .. 2 => C) & (3 .. Len => NUL));

   generic
      Name : String;
      type TT is private;
      Bytes, Acn_Bytes : Positive;
      with function Make (C : Character) return TT;
      with function Valid (V : TT) return ASN1_RESULT;
      with function Same (A, B : TT) return Boolean;
      with procedure Enc (V : TT; BS : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : out TT; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Acn_Enc (V : TT; BS : out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Acn_Dec (V : out TT; BS : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
   procedure Chars (Set : String; Complement : Boolean := False);

   procedure Chars (Set : String; Complement : Boolean := False) is
   begin
      for C in Character'Val (1) .. Character'Val (127) loop
         declare
            V, D : TT := Make (C);
            Ok   : constant Boolean := (Ada.Strings.Fixed.Index (Set, (1 => C)) > 0) /= Complement;
            BS   : adaasn1rtl.encoding.Bitstream (Bytes);
            BS2  : adaasn1rtl.encoding.Bitstream (Acn_Bytes);
            R    : ASN1_RESULT;
         begin
            if Valid (V).Success /= Ok then
               Bad (Name, "validator", C);
            end if;
            Enc (V, BS, R);
            if R.Success /= Ok then
               Bad (Name, "uPER encoder", C);
            elsif Ok then
               BS.Current_Bit_Pos := 0;
               Dec (D, BS, R);
               if not (R.Success and then Same (D, V)) then
                  Bad (Name, "uPER decoder", C);
               end if;
            end if;
            Acn_Enc (V, BS2, R);
            if R.Success /= Ok then
               Bad (Name, "ACN encoder", C);
            elsif Ok then
               BS2.Current_Bit_Pos := 0;
               Acn_Dec (D, BS2, R);
               if not (R.Success and then Same (D, V)) then
                  Bad (Name, "ACN decoder", C);
               end if;
            end if;
         end;
      end loop;
   end Chars;

   function MR01 (C : Character) return F.T_D1 is
      V : F.T_D1 := F.T_D1_Init;
   begin
      V.t := S2 ('q', V.t'Length);
      V.s := S2 (C, V.s'Length);
      return V;
   end MR01;
   procedure R01 is new Chars
     ("F.D1 s", F.T_D1, F.T_D1_REQUIRED_BYTES_FOR_ENCODING, F.T_D1_REQUIRED_BYTES_FOR_ACN_ENCODING, MR01, F.T_D1_IsConstraintValid,
      F.T_D1_Equal, F.T_D1_Encode, F.T_D1_Decode, F.T_D1_ACN_Encode, F.T_D1_ACN_Decode);

   function MR02 (C : Character) return F.T_Uu is
      V : F.T_Uu := F.T_Uu_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR02;
   procedure R02 is new Chars
     ("F.Uu u", F.T_Uu, F.T_Uu_REQUIRED_BYTES_FOR_ENCODING, F.T_Uu_REQUIRED_BYTES_FOR_ACN_ENCODING, MR02, F.T_Uu_IsConstraintValid,
      F.T_Uu_Equal, F.T_Uu_Encode, F.T_Uu_Decode, F.T_Uu_ACN_Encode, F.T_Uu_ACN_Decode);

   function MR03 (C : Character) return F.T_Uu_u is (F.T_Uu_u (S2 (C, F.T_Uu_u'Length)));
   procedure R03 is new Chars
     ("F.Uu_u ", F.T_Uu_u, F.T_Uu_u_REQUIRED_BYTES_FOR_ENCODING, F.T_Uu_u_REQUIRED_BYTES_FOR_ACN_ENCODING, MR03, F.T_Uu_u_IsConstraintValid,
      F.T_Uu_u_Equal, F.T_Uu_u_Encode, F.T_Uu_u_Decode, F.T_Uu_u_ACN_Encode, F.T_Uu_u_ACN_Decode);

   function MR04 (C : Character) return F.T_Arr_elm is (F.T_Arr_elm (S2 (C, F.T_Arr_elm'Length)));
   procedure R04 is new Chars
     ("F.Arr_elm ", F.T_Arr_elm, F.T_Arr_elm_REQUIRED_BYTES_FOR_ENCODING, F.T_Arr_elm_REQUIRED_BYTES_FOR_ACN_ENCODING, MR04, F.T_Arr_elm_IsConstraintValid,
      F.T_Arr_elm_Equal, F.T_Arr_elm_Encode, F.T_Arr_elm_Decode, F.T_Arr_elm_ACN_Encode, F.T_Arr_elm_ACN_Decode);

   function MR05 (C : Character) return F.T_Arr is
      V : F.T_Arr := F.T_Arr_Init;
   begin
      V.Length := 1;
      V.Data (1) := S2 (C, V.Data (1)'Length);
      return V;
   end MR05;
   procedure R05 is new Chars
     ("F.Arr Data (1)", F.T_Arr, F.T_Arr_REQUIRED_BYTES_FOR_ENCODING, F.T_Arr_REQUIRED_BYTES_FOR_ACN_ENCODING, MR05, F.T_Arr_IsConstraintValid,
      F.T_Arr_Equal, F.T_Arr_Encode, F.T_Arr_Decode, F.T_Arr_ACN_Encode, F.T_Arr_ACN_Decode);

   function MR06 (C : Character) return F.T_Aa is
      V : F.T_Aa := F.T_Aa_Init;
   begin
      V.s := S2 (C, V.s'Length);
      return V;
   end MR06;
   procedure R06 is new Chars
     ("F.Aa s", F.T_Aa, F.T_Aa_REQUIRED_BYTES_FOR_ENCODING, F.T_Aa_REQUIRED_BYTES_FOR_ACN_ENCODING, MR06, F.T_Aa_IsConstraintValid,
      F.T_Aa_Equal, F.T_Aa_Encode, F.T_Aa_Decode, F.T_Aa_ACN_Encode, F.T_Aa_ACN_Decode);

   function MR07 (C : Character) return F.T_AA_s is (F.T_AA_s (S2 (C, F.T_AA_s'Length)));
   procedure R07 is new Chars
     ("F.AA_s ", F.T_AA_s, F.T_AA_s_REQUIRED_BYTES_FOR_ENCODING, F.T_AA_s_REQUIRED_BYTES_FOR_ACN_ENCODING, MR07, F.T_AA_s_IsConstraintValid,
      F.T_AA_s_Equal, F.T_AA_s_Encode, F.T_AA_s_Decode, F.T_AA_s_ACN_Encode, F.T_AA_s_ACN_Decode);

   function MR08 (C : Character) return F.T_Str is (F.T_Str (S2 (C, F.T_Str'Length)));
   procedure R08 is new Chars
     ("F.Str ", F.T_Str, F.T_Str_REQUIRED_BYTES_FOR_ENCODING, F.T_Str_REQUIRED_BYTES_FOR_ACN_ENCODING, MR08, F.T_Str_IsConstraintValid,
      F.T_Str_Equal, F.T_Str_Encode, F.T_Str_Decode, F.T_Str_ACN_Encode, F.T_Str_ACN_Decode);

   function MR09 (C : Character) return F.T_A1 is (F.T_A1 (S2 (C, F.T_A1'Length)));
   procedure R09 is new Chars
     ("F.A1 ", F.T_A1, F.T_A1_REQUIRED_BYTES_FOR_ENCODING, F.T_A1_REQUIRED_BYTES_FOR_ACN_ENCODING, MR09, F.T_A1_IsConstraintValid,
      F.T_A1_Equal, F.T_A1_Encode, F.T_A1_Decode, F.T_A1_ACN_Encode, F.T_A1_ACN_Decode);

   function MR10 (C : Character) return F.T_A2 is (F.T_A2 (S2 (C, F.T_A2'Length)));
   procedure R10 is new Chars
     ("F.A2 ", F.T_A2, F.T_A2_REQUIRED_BYTES_FOR_ENCODING, F.T_A2_REQUIRED_BYTES_FOR_ACN_ENCODING, MR10, F.T_A2_IsConstraintValid,
      F.T_A2_Equal, F.T_A2_Encode, F.T_A2_Decode, F.T_A2_ACN_Encode, F.T_A2_ACN_Decode);

   function MR11 (C : Character) return F.T_A3 is (F.T_A3 (S2 (C, F.T_A3'Length)));
   procedure R11 is new Chars
     ("F.A3 ", F.T_A3, F.T_A3_REQUIRED_BYTES_FOR_ENCODING, F.T_A3_REQUIRED_BYTES_FOR_ACN_ENCODING, MR11, F.T_A3_IsConstraintValid,
      F.T_A3_Equal, F.T_A3_Encode, F.T_A3_Decode, F.T_A3_ACN_Encode, F.T_A3_ACN_Decode);

   function MR12 (C : Character) return F.T_Pl is
      V : F.T_Pl := F.T_Pl_Init;
   begin
      V.u := S2 ('A', V.u'Length); V.w := S2 ('x', V.w'Length); V.y := S2 ('0', V.y'Length);
      V.u := S2 (C, V.u'Length);
      return V;
   end MR12;
   procedure R12 is new Chars
     ("F.Pl u", F.T_Pl, F.T_Pl_REQUIRED_BYTES_FOR_ENCODING, F.T_Pl_REQUIRED_BYTES_FOR_ACN_ENCODING, MR12, F.T_Pl_IsConstraintValid,
      F.T_Pl_Equal, F.T_Pl_Encode, F.T_Pl_Decode, F.T_Pl_ACN_Encode, F.T_Pl_ACN_Decode);

   function MR13 (C : Character) return F.T_Pl is
      V : F.T_Pl := F.T_Pl_Init;
   begin
      V.u := S2 ('A', V.u'Length); V.w := S2 ('x', V.w'Length); V.y := S2 ('0', V.y'Length);
      V.w := S2 (C, V.w'Length);
      return V;
   end MR13;
   procedure R13 is new Chars
     ("F.Pl w", F.T_Pl, F.T_Pl_REQUIRED_BYTES_FOR_ENCODING, F.T_Pl_REQUIRED_BYTES_FOR_ACN_ENCODING, MR13, F.T_Pl_IsConstraintValid,
      F.T_Pl_Equal, F.T_Pl_Encode, F.T_Pl_Decode, F.T_Pl_ACN_Encode, F.T_Pl_ACN_Decode);

   function MR14 (C : Character) return F.T_Pl is
      V : F.T_Pl := F.T_Pl_Init;
   begin
      V.u := S2 ('A', V.u'Length); V.w := S2 ('x', V.w'Length); V.y := S2 ('0', V.y'Length);
      V.y := S2 (C, V.y'Length);
      return V;
   end MR14;
   procedure R14 is new Chars
     ("F.Pl y", F.T_Pl, F.T_Pl_REQUIRED_BYTES_FOR_ENCODING, F.T_Pl_REQUIRED_BYTES_FOR_ACN_ENCODING, MR14, F.T_Pl_IsConstraintValid,
      F.T_Pl_Equal, F.T_Pl_Encode, F.T_Pl_Decode, F.T_Pl_ACN_Encode, F.T_Pl_ACN_Decode);

   function MR15 (C : Character) return F.T_El is
      V : F.T_El := F.T_El_Init;
   begin
      V.Length := 1;
      V.Data (1) := S2 (C, V.Data (1)'Length);
      return V;
   end MR15;
   procedure R15 is new Chars
     ("F.El Data (1)", F.T_El, F.T_El_REQUIRED_BYTES_FOR_ENCODING, F.T_El_REQUIRED_BYTES_FOR_ACN_ENCODING, MR15, F.T_El_IsConstraintValid,
      F.T_El_Equal, F.T_El_Encode, F.T_El_Decode, F.T_El_ACN_Encode, F.T_El_ACN_Decode);

   function MR16 (C : Character) return F.T_Cc is
      V : F.T_Cc (F.T_Cc_selection'Val (0));
   begin
      V.c1 := S2 (C, V.c1'Length);
      return V;
   end MR16;
   procedure R16 is new Chars
     ("F.Cc c1", F.T_Cc, F.T_Cc_REQUIRED_BYTES_FOR_ENCODING, F.T_Cc_REQUIRED_BYTES_FOR_ACN_ENCODING, MR16, F.T_Cc_IsConstraintValid,
      F.T_Cc_Equal, F.T_Cc_Encode, F.T_Cc_Decode, F.T_Cc_ACN_Encode, F.T_Cc_ACN_Decode);

   function MR17 (C : Character) return F.T_Cc is
      V : F.T_Cc (F.T_Cc_selection'Val (1));
   begin
      V.c2 := S2 (C, V.c2'Length);
      return V;
   end MR17;
   procedure R17 is new Chars
     ("F.Cc c2", F.T_Cc, F.T_Cc_REQUIRED_BYTES_FOR_ENCODING, F.T_Cc_REQUIRED_BYTES_FOR_ACN_ENCODING, MR17, F.T_Cc_IsConstraintValid,
      F.T_Cc_Equal, F.T_Cc_Encode, F.T_Cc_Decode, F.T_Cc_ACN_Encode, F.T_Cc_ACN_Decode);

   function MR18 (C : Character) return F.T_Ss is
      V : F.T_Ss := F.T_Ss_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR18;
   procedure R18 is new Chars
     ("F.Ss u", F.T_Ss, F.T_Ss_REQUIRED_BYTES_FOR_ENCODING, F.T_Ss_REQUIRED_BYTES_FOR_ACN_ENCODING, MR18, F.T_Ss_IsConstraintValid,
      F.T_Ss_Equal, F.T_Ss_Encode, F.T_Ss_Decode, F.T_Ss_ACN_Encode, F.T_Ss_ACN_Decode);

   function MR19 (C : Character) return F.T_Wq is
      V : F.T_Wq := F.T_Wq_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR19;
   procedure R19 is new Chars
     ("F.Wq u", F.T_Wq, F.T_Wq_REQUIRED_BYTES_FOR_ENCODING, F.T_Wq_REQUIRED_BYTES_FOR_ACN_ENCODING, MR19, F.T_Wq_IsConstraintValid,
      F.T_Wq_Equal, F.T_Wq_Encode, F.T_Wq_Decode, F.T_Wq_ACN_Encode, F.T_Wq_ACN_Decode);

   function MR20 (C : Character) return F.T_Ll is
      V : F.T_Ll := F.T_Ll_Init;
   begin
      V.Length := 1;
      V.Data (1) := S2 (C, V.Data (1)'Length);
      return V;
   end MR20;
   procedure R20 is new Chars
     ("F.Ll Data (1)", F.T_Ll, F.T_Ll_REQUIRED_BYTES_FOR_ENCODING, F.T_Ll_REQUIRED_BYTES_FOR_ACN_ENCODING, MR20, F.T_Ll_IsConstraintValid,
      F.T_Ll_Equal, F.T_Ll_Encode, F.T_Ll_Decode, F.T_Ll_ACN_Encode, F.T_Ll_ACN_Decode);

   function MR21 (C : Character) return F.T_Lw is
      V : F.T_Lw := F.T_Lw_Init;
   begin
      V.Length := 1;
      V.Data (1) := S2 (C, V.Data (1)'Length);
      return V;
   end MR21;
   procedure R21 is new Chars
     ("F.Lw Data (1)", F.T_Lw, F.T_Lw_REQUIRED_BYTES_FOR_ENCODING, F.T_Lw_REQUIRED_BYTES_FOR_ACN_ENCODING, MR21, F.T_Lw_IsConstraintValid,
      F.T_Lw_Equal, F.T_Lw_Encode, F.T_Lw_Decode, F.T_Lw_ACN_Encode, F.T_Lw_ACN_Decode);

   function MR22 (C : Character) return F.T_Ns is
      V : F.T_Ns := F.T_Ns_Init;
   begin
      V.p.Length := 1; V.p.Data (1) := S2 ('x', V.p.Data (1)'Length); V.q.r.u := S2 ('K', V.q.r.u'Length);
      V.p.Data (1) := S2 (C, V.p.Data (1)'Length);
      return V;
   end MR22;
   procedure R22 is new Chars
     ("F.Ns p.Data (1)", F.T_Ns, F.T_Ns_REQUIRED_BYTES_FOR_ENCODING, F.T_Ns_REQUIRED_BYTES_FOR_ACN_ENCODING, MR22, F.T_Ns_IsConstraintValid,
      F.T_Ns_Equal, F.T_Ns_Encode, F.T_Ns_Decode, F.T_Ns_ACN_Encode, F.T_Ns_ACN_Decode);

   function MR23 (C : Character) return F.T_Ns is
      V : F.T_Ns := F.T_Ns_Init;
   begin
      V.p.Length := 1; V.p.Data (1) := S2 ('x', V.p.Data (1)'Length); V.q.r.u := S2 ('K', V.q.r.u'Length);
      V.q.r.u := S2 (C, V.q.r.u'Length);
      return V;
   end MR23;
   procedure R23 is new Chars
     ("F.Ns q.r.u", F.T_Ns, F.T_Ns_REQUIRED_BYTES_FOR_ENCODING, F.T_Ns_REQUIRED_BYTES_FOR_ACN_ENCODING, MR23, F.T_Ns_IsConstraintValid,
      F.T_Ns_Equal, F.T_Ns_Encode, F.T_Ns_Decode, F.T_Ns_ACN_Encode, F.T_Ns_ACN_Decode);

   function MR24 (C : Character) return F.T_P1 is
      V : F.T_P1 := F.T_P1_Init;
   begin
      V.u := S2 ('b', V.u'Length); V.w := S2 ('f', V.w'Length);
      V.u := S2 (C, V.u'Length);
      return V;
   end MR24;
   procedure R24 is new Chars
     ("F.P1 u", F.T_P1, F.T_P1_REQUIRED_BYTES_FOR_ENCODING, F.T_P1_REQUIRED_BYTES_FOR_ACN_ENCODING, MR24, F.T_P1_IsConstraintValid,
      F.T_P1_Equal, F.T_P1_Encode, F.T_P1_Decode, F.T_P1_ACN_Encode, F.T_P1_ACN_Decode);

   function MR25 (C : Character) return F.T_P1 is
      V : F.T_P1 := F.T_P1_Init;
   begin
      V.u := S2 ('b', V.u'Length); V.w := S2 ('f', V.w'Length);
      V.w := S2 (C, V.w'Length);
      return V;
   end MR25;
   procedure R25 is new Chars
     ("F.P1 w", F.T_P1, F.T_P1_REQUIRED_BYTES_FOR_ENCODING, F.T_P1_REQUIRED_BYTES_FOR_ACN_ENCODING, MR25, F.T_P1_IsConstraintValid,
      F.T_P1_Equal, F.T_P1_Encode, F.T_P1_Decode, F.T_P1_ACN_Encode, F.T_P1_ACN_Decode);

   function MR26 (C : Character) return F.T_P2 is
      V : F.T_P2 := F.T_P2_Init;
   begin
      V.u := S2 ('b', V.u'Length); V.w := S2 ('f', V.w'Length);
      V.u := S2 (C, V.u'Length);
      return V;
   end MR26;
   procedure R26 is new Chars
     ("F.P2 u", F.T_P2, F.T_P2_REQUIRED_BYTES_FOR_ENCODING, F.T_P2_REQUIRED_BYTES_FOR_ACN_ENCODING, MR26, F.T_P2_IsConstraintValid,
      F.T_P2_Equal, F.T_P2_Encode, F.T_P2_Decode, F.T_P2_ACN_Encode, F.T_P2_ACN_Decode);

   function MR27 (C : Character) return F.T_P2 is
      V : F.T_P2 := F.T_P2_Init;
   begin
      V.u := S2 ('b', V.u'Length); V.w := S2 ('f', V.w'Length);
      V.w := S2 (C, V.w'Length);
      return V;
   end MR27;
   procedure R27 is new Chars
     ("F.P2 w", F.T_P2, F.T_P2_REQUIRED_BYTES_FOR_ENCODING, F.T_P2_REQUIRED_BYTES_FOR_ACN_ENCODING, MR27, F.T_P2_IsConstraintValid,
      F.T_P2_Equal, F.T_P2_Encode, F.T_P2_Decode, F.T_P2_ACN_Encode, F.T_P2_ACN_Decode);

   function MR28 (C : Character) return F.T_Dead is
      V : F.T_Dead := F.T_Dead_Init;
   begin
      V.Length := 1;
      V.Data (1) := S2 (C, V.Data (1)'Length);
      return V;
   end MR28;
   procedure R28 is new Chars
     ("F.Dead Data (1)", F.T_Dead, F.T_Dead_REQUIRED_BYTES_FOR_ENCODING, F.T_Dead_REQUIRED_BYTES_FOR_ACN_ENCODING, MR28, F.T_Dead_IsConstraintValid,
      F.T_Dead_Equal, F.T_Dead_Encode, F.T_Dead_Decode, F.T_Dead_ACN_Encode, F.T_Dead_ACN_Decode);

   function MR29 (C : Character) return F.T_Ext is (F.T_Ext (S2 (C, F.T_Ext'Length)));
   procedure R29 is new Chars
     ("F.Ext ", F.T_Ext, F.T_Ext_REQUIRED_BYTES_FOR_ENCODING, F.T_Ext_REQUIRED_BYTES_FOR_ACN_ENCODING, MR29, F.T_Ext_IsConstraintValid,
      F.T_Ext_Equal, F.T_Ext_Encode, F.T_Ext_Decode, F.T_Ext_ACN_Encode, F.T_Ext_ACN_Decode);

   function MR30 (C : Character) return F.T_Ex2 is (F.T_Ex2 (S2 (C, F.T_Ex2'Length)));
   procedure R30 is new Chars
     ("F.Ex2 ", F.T_Ex2, F.T_Ex2_REQUIRED_BYTES_FOR_ENCODING, F.T_Ex2_REQUIRED_BYTES_FOR_ACN_ENCODING, MR30, F.T_Ex2_IsConstraintValid,
      F.T_Ex2_Equal, F.T_Ex2_Encode, F.T_Ex2_Decode, F.T_Ex2_ACN_Encode, F.T_Ex2_ACN_Decode);

   function MR31 (C : Character) return F.T_Ex3 is (F.T_Ex3 (S2 (C, F.T_Ex3'Length)));
   procedure R31 is new Chars
     ("F.Ex3 ", F.T_Ex3, F.T_Ex3_REQUIRED_BYTES_FOR_ENCODING, F.T_Ex3_REQUIRED_BYTES_FOR_ACN_ENCODING, MR31, F.T_Ex3_IsConstraintValid,
      F.T_Ex3_Equal, F.T_Ex3_Encode, F.T_Ex3_Decode, F.T_Ex3_ACN_Encode, F.T_Ex3_ACN_Decode);

   function MR32 (C : Character) return F.T_Ex4 is
      V : F.T_Ex4 := F.T_Ex4_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR32;
   procedure R32 is new Chars
     ("F.Ex4 u", F.T_Ex4, F.T_Ex4_REQUIRED_BYTES_FOR_ENCODING, F.T_Ex4_REQUIRED_BYTES_FOR_ACN_ENCODING, MR32, F.T_Ex4_IsConstraintValid,
      F.T_Ex4_Equal, F.T_Ex4_Encode, F.T_Ex4_Decode, F.T_Ex4_ACN_Encode, F.T_Ex4_ACN_Decode);

   function MR33 (C : Character) return F.T_S8 is (F.T_S8 (S2 (C, F.T_S8'Length)));
   procedure R33 is new Chars
     ("F.S8 ", F.T_S8, F.T_S8_REQUIRED_BYTES_FOR_ENCODING, F.T_S8_REQUIRED_BYTES_FOR_ACN_ENCODING, MR33, F.T_S8_IsConstraintValid,
      F.T_S8_Equal, F.T_S8_Encode, F.T_S8_Decode, F.T_S8_ACN_Encode, F.T_S8_ACN_Decode);

   function MR34 (C : Character) return F.T_S11 is (F.T_S11 (S2 (C, F.T_S11'Length)));
   procedure R34 is new Chars
     ("F.S11 ", F.T_S11, F.T_S11_REQUIRED_BYTES_FOR_ENCODING, F.T_S11_REQUIRED_BYTES_FOR_ACN_ENCODING, MR34, F.T_S11_IsConstraintValid,
      F.T_S11_Equal, F.T_S11_Encode, F.T_S11_Decode, F.T_S11_ACN_Encode, F.T_S11_ACN_Decode);

   function MR35 (C : Character) return F.T_S12 is
      V : F.T_S12 := F.T_S12_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR35;
   procedure R35 is new Chars
     ("F.S12 u", F.T_S12, F.T_S12_REQUIRED_BYTES_FOR_ENCODING, F.T_S12_REQUIRED_BYTES_FOR_ACN_ENCODING, MR35, F.T_S12_IsConstraintValid,
      F.T_S12_Equal, F.T_S12_Encode, F.T_S12_Decode, F.T_S12_ACN_Encode, F.T_S12_ACN_Decode);

   function MR36 (C : Character) return F.T_Eal is (F.T_Eal (S2 (C, F.T_Eal'Length)));
   procedure R36 is new Chars
     ("F.Eal ", F.T_Eal, F.T_Eal_REQUIRED_BYTES_FOR_ENCODING, F.T_Eal_REQUIRED_BYTES_FOR_ACN_ENCODING, MR36, F.T_Eal_IsConstraintValid,
      F.T_Eal_Equal, F.T_Eal_Encode, F.T_Eal_Decode, F.T_Eal_ACN_Encode, F.T_Eal_ACN_Decode);

   function MR37 (C : Character) return F.T_Ex5 is (F.T_Ex5 (S2 (C, F.T_Ex5'Length)));
   procedure R37 is new Chars
     ("F.Ex5 ", F.T_Ex5, F.T_Ex5_REQUIRED_BYTES_FOR_ENCODING, F.T_Ex5_REQUIRED_BYTES_FOR_ACN_ENCODING, MR37, F.T_Ex5_IsConstraintValid,
      F.T_Ex5_Equal, F.T_Ex5_Encode, F.T_Ex5_Decode, F.T_Ex5_ACN_Encode, F.T_Ex5_ACN_Decode);

   function MR38 (C : Character) return F.T_Own is (F.T_Own (S2 (C, F.T_Own'Length)));
   procedure R38 is new Chars
     ("F.Own ", F.T_Own, F.T_Own_REQUIRED_BYTES_FOR_ENCODING, F.T_Own_REQUIRED_BYTES_FOR_ACN_ENCODING, MR38, F.T_Own_IsConstraintValid,
      F.T_Own_Equal, F.T_Own_Encode, F.T_Own_Decode, F.T_Own_ACN_Encode, F.T_Own_ACN_Decode);

   function MR39 (C : Character) return F.T_Ow2 is (F.T_Ow2 (S2 (C, F.T_Ow2'Length)));
   procedure R39 is new Chars
     ("F.Ow2 ", F.T_Ow2, F.T_Ow2_REQUIRED_BYTES_FOR_ENCODING, F.T_Ow2_REQUIRED_BYTES_FOR_ACN_ENCODING, MR39, F.T_Ow2_IsConstraintValid,
      F.T_Ow2_Equal, F.T_Ow2_Encode, F.T_Ow2_Decode, F.T_Ow2_ACN_Encode, F.T_Ow2_ACN_Decode);

   function MR40 (C : Character) return L.T_Str is (L.T_Str (S2 (C, L.T_Str'Length)));
   procedure R40 is new Chars
     ("L.Str ", L.T_Str, L.T_Str_REQUIRED_BYTES_FOR_ENCODING, L.T_Str_REQUIRED_BYTES_FOR_ACN_ENCODING, MR40, L.T_Str_IsConstraintValid,
      L.T_Str_Equal, L.T_Str_Encode, L.T_Str_Decode, L.T_Str_ACN_Encode, L.T_Str_ACN_Decode);

   function MR41 (C : Character) return L.T_A1 is (L.T_A1 (S2 (C, L.T_A1'Length)));
   procedure R41 is new Chars
     ("L.A1 ", L.T_A1, L.T_A1_REQUIRED_BYTES_FOR_ENCODING, L.T_A1_REQUIRED_BYTES_FOR_ACN_ENCODING, MR41, L.T_A1_IsConstraintValid,
      L.T_A1_Equal, L.T_A1_Encode, L.T_A1_Decode, L.T_A1_ACN_Encode, L.T_A1_ACN_Decode);

   function MR42 (C : Character) return L.T_Uu is
      V : L.T_Uu := L.T_Uu_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR42;
   procedure R42 is new Chars
     ("L.Uu u", L.T_Uu, L.T_Uu_REQUIRED_BYTES_FOR_ENCODING, L.T_Uu_REQUIRED_BYTES_FOR_ACN_ENCODING, MR42, L.T_Uu_IsConstraintValid,
      L.T_Uu_Equal, L.T_Uu_Encode, L.T_Uu_Decode, L.T_Uu_ACN_Encode, L.T_Uu_ACN_Decode);

   function MR43 (C : Character) return L.T_Im is (L.T_Im (S2 (C, L.T_Im'Length)));
   procedure R43 is new Chars
     ("L.Im ", L.T_Im, L.T_Im_REQUIRED_BYTES_FOR_ENCODING, L.T_Im_REQUIRED_BYTES_FOR_ACN_ENCODING, MR43, L.T_Im_IsConstraintValid,
      L.T_Im_Equal, L.T_Im_Encode, L.T_Im_Decode, L.T_Im_ACN_Encode, L.T_Im_ACN_Decode);

   function MR44 (C : Character) return L.T_Imx is
      V : L.T_Imx := L.T_Imx_Init;
   begin
      V.u := S2 (C, V.u'Length);
      return V;
   end MR44;
   procedure R44 is new Chars
     ("L.Imx u", L.T_Imx, L.T_Imx_REQUIRED_BYTES_FOR_ENCODING, L.T_Imx_REQUIRED_BYTES_FOR_ACN_ENCODING, MR44, L.T_Imx_IsConstraintValid,
      L.T_Imx_Equal, L.T_Imx_Encode, L.T_Imx_Decode, L.T_Imx_ACN_Encode, L.T_Imx_ACN_Decode);

begin
   R01 ("ab");
   R02 ("abc");
   R03 ("xyz");
   R04 ("xy");
   R05 ("ab");
   R06 ("ab");
   R07 ("xy");
   R08 ("", Complement => True);
   R09 ("ABCDEFGHIJKLMNOPQRSTUVWXYZ");
   R10 ("ABCDEF");
   R11 ("ABCDEF");
   R12 ("ABCDEFGHIJKLMNOPQRSTUVWXYZ");
   R13 ("abcx");
   R14 ("0123456789");
   R15 ("pqr");
   R16 ("mn");
   R17 ("mn", Complement => True);
   R18 ("ABCDEFGHIJKLMNOPQRSTUVWXYZ");
   R19 ("ABCDEF");
   R20 ("", Complement => True);
   R21 ("ABCDEF");
   R22 ("xyz");
   R23 ("KLM");
   R24 ("abcd");
   R25 ("ef");
   R26 ("bcd");
   R27 ("ef");
   R28 ("", Complement => True);
   R29 ("abe");
   R30 ("ab");
   R31 ("ab");
   R32 ("ab");
   R33 ("abce");
   R34 ("abc");
   R35 ("abc");
   R36 ("abe");
   R37 ("ab");
   R38 ("abe");
   R39 ("abe");
   R40 ("ABCD");
   R41 ("BC");
   R42 ("CD");
   R43 ("CDE");
   R44 ("ab");
   if Failures = 0 then
      Ada.Text_IO.Put_Line ("uper-wire/022 (Ada) OK");
   end if;
end Wire_Test;

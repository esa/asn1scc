--  Checks of 053.asn1 / 053.acn with 053_types in Ada (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with and
--  without -gnata; cycle ch1, code review r1, R1): the rows of 053_wire_test.c. An ACN-inserted field whose type is imported
--  from another module is encoded like a component of the type.
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with acn_wire_imp_types; use acn_wire_imp_types;
with acn_wire_imp_deep; use acn_wire_imp_deep;
with acn_wire_imported_field; use acn_wire_imported_field;
procedure Wire_Test is

   Failed : Boolean := False;

   procedure Fail (Msg : String) is
   begin
      Failed := True;
      Ada.Text_IO.Put_Line ("FAILED: " & Msg);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   --  the bits of Str ("0101 1...", blanks ignored) from bit Off of a buffer of Size octets
   function Bits (Str : String; Off : Natural; Size : Positive) return OctetBuffer is
      R : OctetBuffer (1 .. Size) := (others => 0);
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch = '1' then
            R (1 + (Off + N) / 8) := R (1 + (Off + N) / 8) or Interfaces.Shift_Right (16#80#, (Off + N) mod 8);
         end if;
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return R;
   end Bits;

   function Count (Str : String) return Natural is
      N : Natural := 0;
   begin
      for Ch of Str loop
         if Ch /= ' ' then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Count;

   type Natural_Array is array (Positive range <>) of Natural;

   generic
      type TT is private;
      Req_Bits : Natural;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out adaasn1rtl.encoding.Bitstream; R : out ASN1_RESULT);
      with function Eq (A, B : TT) return Boolean;
   package Rows is
      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural);
      --  the received message In_Bits is rejected with Code at bit Pos (Code < 0: any code)
      procedure Reject (Name : String; In_Bits : String; Code : Integer; Pos : Natural);
   end Rows;

   package body Rows is

      function Size_For (Off : Natural) return Positive is ((Off + Req_Bits + 7) / 8);

      procedure Row (Name : String; V : TT; Exp : String; Off2 : Natural) is
      begin
         for Off of Natural_Array'(0, Off2) loop
            declare
               Size : constant Positive := Size_For (Off);
               S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Size);
               Expected : constant OctetBuffer := Bits (Exp, Off, Size);
               N_Bits : constant Natural := Count (Exp);
               D : TT := Init;
               R : ASN1_RESULT;
               Ctx : constant String := Name & " from bit" & Natural'Image (Off);
            begin
               S.Current_Bit_Pos := Off;
               Enc (V, S, R);
               if not R.Success then
                  Fail (Ctx & ": encode, code" & Integer'Image (R.ErrorCode));
               elsif S.Current_Bit_Pos /= Off + N_Bits or else S.Buffer (1 .. Size) /= Expected then
                  Fail (Ctx & ": encoded bits, end" & Natural'Image (S.Current_Bit_Pos));
               else
                  S.Buffer := (others => 0);
                  S.Buffer (1 .. Size) := Expected;
                  S.Current_Bit_Pos := Off;
                  Dec (D, S, R);
                  if not R.Success or else not Eq (D, V) or else S.Current_Bit_Pos /= Off + N_Bits then
                     Fail (Ctx & ": decode, end" & Natural'Image (S.Current_Bit_Pos));
                  end if;
               end if;
            exception
               when others =>
                  Fail (Ctx & ": exception");
            end;
         end loop;
      end Row;

      procedure Reject (Name : String; In_Bits : String; Code : Integer; Pos : Natural) is
         Size : constant Positive := (Count (In_Bits) + 7) / 8;
         S : adaasn1rtl.encoding.Bitstream := adaasn1rtl.encoding.BitStream_init (Integer'Max (Size, Size_For (0)));
         D : TT := Init;
         R : ASN1_RESULT;
      begin
         S.Buffer (1 .. Size) := Bits (In_Bits, 0, Size);
         Dec (D, S, R);
         if R.Success or else (Code >= 0 and then R.ErrorCode /= Code) or else S.Current_Bit_Pos /= Pos then
            Fail (Name & ": " & Boolean'Image (R.Success) & " code" & Integer'Image (R.ErrorCode) & " at bit" &
                  Natural'Image (S.Current_Bit_Pos) & ", expected code" & Integer'Image (Code) & " at bit" & Natural'Image (Pos));
         end if;
      exception
         when others =>
            Fail (Name & ": exception");
      end Reject;

   end Rows;

   package R_U is new Rows (U, U_REQUIRED_BITS_FOR_ACN_ENCODING, U_Init, U_ACN_Encode_aux, U_ACN_Decode_aux, U_Equal);
   package R_V is new Rows (V, V_REQUIRED_BITS_FOR_ACN_ENCODING, V_Init, V_ACN_Encode_aux, V_ACN_Decode_aux, V_Equal);
   package R_Y is new Rows (Y, Y_REQUIRED_BITS_FOR_ACN_ENCODING, Y_Init, Y_ACN_Encode_aux, Y_ACN_Decode_aux, Y_Equal);
   package R_Y2 is new Rows (Y2, Y2_REQUIRED_BITS_FOR_ACN_ENCODING, Y2_Init, Y2_ACN_Encode_aux, Y2_ACN_Decode_aux, Y2_Equal);
   package R_Y3 is new Rows (Y3, Y3_REQUIRED_BITS_FOR_ACN_ENCODING, Y3_Init, Y3_ACN_Encode_aux, Y3_ACN_Decode_aux, Y3_Equal);
   package R_EP is new Rows (EP, EP_REQUIRED_BITS_FOR_ACN_ENCODING, EP_Init, EP_ACN_Encode_aux, EP_ACN_Decode_aux, EP_Equal);
   package R_EQ is new Rows (EQ, EQ_REQUIRED_BITS_FOR_ACN_ENCODING, EQ_Init, EQ_ACN_Encode_aux, EQ_ACN_Decode_aux, EQ_Equal);
   package R_G is new Rows (G, G_REQUIRED_BITS_FOR_ACN_ENCODING, G_Init, G_ACN_Encode_aux, G_ACN_Decode_aux, G_Equal);
   package R_KA is new Rows (KA, KA_REQUIRED_BITS_FOR_ACN_ENCODING, KA_Init, KA_ACN_Encode_aux, KA_ACN_Decode_aux, KA_Equal);
   package R_F is new Rows (F, F_REQUIRED_BITS_FOR_ACN_ENCODING, F_Init, F_ACN_Encode_aux, F_ACN_Decode_aux, F_Equal);
   package R_EA is new Rows (EA, EA_REQUIRED_BITS_FOR_ACN_ENCODING, EA_Init, EA_ACN_Encode_aux, EA_ACN_Decode_aux, EA_Equal);
   package R_EO is new Rows (EO, EO_REQUIRED_BITS_FOR_ACN_ENCODING, EO_Init, EO_ACN_Encode_aux, EO_ACN_Decode_aux, EO_Equal);
   package R_EM is new Rows (EM, EM_REQUIRED_BITS_FOR_ACN_ENCODING, EM_Init, EM_ACN_Encode_aux, EM_ACN_Decode_aux, EM_Equal);
   package R_SA is new Rows (SA, SA_REQUIRED_BITS_FOR_ACN_ENCODING, SA_Init, SA_ACN_Encode_aux, SA_ACN_Decode_aux, SA_Equal);
   package R_NA is new Rows (NA, NA_REQUIRED_BITS_FOR_ACN_ENCODING, NA_Init, NA_ACN_Encode_aux, NA_ACN_Decode_aux, NA_Equal);
   package R_BA is new Rows (BA, BA_REQUIRED_BITS_FOR_ACN_ENCODING, BA_Init, BA_ACN_Encode_aux, BA_ACN_Decode_aux, BA_Equal);
   package R_ZA is new Rows (ZA, ZA_REQUIRED_BITS_FOR_ACN_ENCODING, ZA_Init, ZA_ACN_Encode_aux, ZA_ACN_Decode_aux, ZA_Equal);
   package R_PA is new Rows (PA, PA_REQUIRED_BITS_FOR_ACN_ENCODING, PA_Init, PA_ACN_Encode_aux, PA_ACN_Decode_aux, PA_Equal);
   package R_PB is new Rows (PB, PB_REQUIRED_BITS_FOR_ACN_ENCODING, PB_Init, PB_ACN_Encode_aux, PB_ACN_Decode_aux, PB_Equal);

   --  one octet AA
   Oct8 : constant String := "10101010 ";

begin
   declare
      X : U := U_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_U.Row ("U", X, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      X : V := V_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_V.Row ("V", X, "1 00000010 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : Y := Y_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_Y.Row ("Y", X, "1 0000000 00000010 00000010" & Oct8 & Oct8, 8);
   end;
   declare
      X : Y2 := Y2_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_Y2.Row ("Y2", X, "1 00000010 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : Y3 := Y3_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_Y3.Row ("Y3", X, "1 00000000 00000010 00000000 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : G := G_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_G.Row ("G", X, "1 00000010 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : KA := KA_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_KA.Row ("KA", X, "1 10 10" & Oct8 & Oct8, 3);
   end;
   declare
      X : F := F_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.data.Length := 2;
      X.data.Data := (others => 16#AA#);
      R_F.Row ("F", X, "1 00000010 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : PA := PA_Init;
   begin
      X.pre := True;
      X.c := 2;
      X.p.data.Length := 2;
      X.p.data.Data := (others => 16#AA#);
      R_PA.Row ("PA", X, "1 00000010 00000010" & Oct8 & Oct8, 3);
   end;
   declare
      X : EP := EP_Init;
   begin
      X.pre := True;
      X.c := e2;
      X.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_EP.Row ("EP e2", X, "1 00001001 00001001" & Oct8, 3);
   end;
   declare
      X : EQ := EQ_Init;
   begin
      X.pre := True;
      X.c := f2;
      X.alt := (kind => f2_PRESENT, f2 => 16#AA#);
      R_EQ.Row ("EQ f2", X, "1 00000100 00000100" & Oct8, 3);
   end;
   declare
      X : EA := EA_Init;
   begin
      X.pre := True;
      X.c := e2;
      X.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_EA.Row ("EA e2", X, "1 00000111 00000111" & Oct8, 3);
   end;
   declare
      X : EA := EA_Init;
   begin
      X.pre := True;
      X.c := e1;
      X.alt := (kind => e1_PRESENT, e1 => 16#AA#);
      R_EA.Row ("EA e1", X, "1 00000101 00000101" & Oct8, 3);
   end;
   declare
      X : EO := EO_Init;
   begin
      X.pre := True;
      X.c := e2;
      X.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_EO.Row ("EO e2", X, "1 0000000 00000111 00000111" & Oct8, 8);
   end;
   declare
      X : EM := EM_Init;
   begin
      X.pre := True;
      X.c := e2;
      X.alt := (kind => e2_PRESENT, e2 => 16#AA#);
      R_EM.Row ("EM e2", X, "1 0000000 00000111 00000111" & Oct8, 8);
   end;
   declare
      X : SA := SA_Init;
   begin
      X.pre := True;
      X.c := "bb" & ASCII.NUL;
      X.alt := (kind => cb_PRESENT, cb => 16#AA#);
      R_SA.Row ("SA cb", X, "1 01100010 01100010 01100010 01100010" & Oct8, 3);
   end;
   declare
      X : NA := NA_Init;
   begin
      X.pre := True;
      X.c := "22" & ASCII.NUL;
      X.alt := (kind => cb_PRESENT, cb => 16#AA#);
      R_NA.Row ("NA cb", X, "1 0011 0011 0011 0011" & Oct8, 3);
   end;
   declare
      X : PB := PB_Init;
   begin
      X.pre := True;
      X.c := e2;
      X.p := (kind => e2_PRESENT, e2 => 16#AA#);
      R_PB.Row ("PB e2", X, "1 00000111 00000111" & Oct8, 3);
   end;
   declare
      X : BA := BA_Init;
   begin
      X.pre := True;
      X.c := True;
      X.o := 16#AA#;
      X.Exist := (o => 1);
      R_BA.Row ("BA", X, "1 11 11" & Oct8, 3);
      X.c := False;
      X.Exist := (o => 0);
      R_BA.Row ("BA absent", X, "1 00 00", 3);
   end;
   declare
      X : ZA := ZA_Init;
   begin
      X.pre := True;
      X.x := 16#AA#;
      R_ZA.Row ("ZA", X, "1 1010 1010" & Oct8, 3);
   end;

   --  6 is no item number of E
   R_EA.Reject ("EA k 6", "1 00000110 00000111" & Oct8, ERR_ACN_DECODE_EA_K, 9);

   if not Failed then
      Ada.Text_IO.Put_Line ("053 wire rows (Ada) OK");
   end if;
end Wire_Test;

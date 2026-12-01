--  Issue 256 (cycle i256): the init value (T_Init) of every 011.asn1 type is accepted by its validator (IntUnsat: no
--  value exists, 4 keeps the package buildable) and pinned, with -gnata; run on the x86 board and on the msp430 board
--  (Asn1Real is Float there: value and bounds are both rounded, so the open bound of RealBig / RealTop needs a float
--  neighbour). The Ctl* types are master-valid controls.
with Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with prim_init; use prim_init;
procedure Wire_Test is
   Failed : Boolean := False;
   Float_Board : constant Boolean := Asn1Real'Digits <= Float'Digits;
   --  --allboards: code generated with -t allboards (one value valid on every board): the board-dependent pins of
   --  the new REAL values are off
   Pins_Off : constant Boolean :=
     Ada.Command_Line.Argument_Count > 0 and then Ada.Command_Line.Argument (1) = "--allboards";

   procedure Pin (Name : String; Ok : Boolean) is
   begin
      if not Ok then
         Ada.Text_IO.Put_Line ("FAILED " & Name & ": unexpected init value");
         Failed := True;
      end if;
   end Pin;

   procedure Valid (Name : String; R : ASN1_RESULT) is
   begin
      if not R.Success then
         Ada.Text_IO.Put_Line ("FAILED " & Name & ": init value rejected (error" & Integer'Image (R.ErrorCode) & ")");
         Failed := True;
      end if;
   end Valid;
begin
   declare V : constant RealOpen := RealOpen_Init; begin
      Valid ("RealOpen", RealOpen_IsConstraintValid (V)); Pin ("RealOpen", V = 1.5); end;
   declare V : constant RealNotZero := RealNotZero_Init; begin
      Valid ("RealNotZero", RealNotZero_IsConstraintValid (V)); Pin ("RealNotZero", V = 1.0); end;
   declare V : constant RealRounded := RealRounded_Init; begin
      Valid ("RealRounded", RealRounded_IsConstraintValid (V)); Pin ("RealRounded", V = 0.7); end;
   declare V : constant RealBig := RealBig_Init; begin
      Valid ("RealBig", RealBig_IsConstraintValid (V));
      Pin ("RealBig", Pins_Off or else (if Float_Board then V = -1.0000000567641112625E+037 else V = -1.0000000000000000719E+037));
   end;
   declare V : constant RealTop := RealTop_Init; begin
      Valid ("RealTop", RealTop_IsConstraintValid (V));
      Pin ("RealTop", Pins_Off or else (if Float_Board then V = 3.0000002083218517943E+038 else V = 3.0000000000000004991E+038));
   end;
   --  GNAT converts the static 1.0E-45 to Float as 0.0 (below the smallest subnormal): 0.0 is excluded on msp430
   declare V : constant RealTiny := RealTiny_Init; begin
      Valid ("RealTiny", RealTiny_IsConstraintValid (V));
      Pin ("RealTiny", Pins_Off or else (if Float_Board then V = -1.0 else V = 0.0));
   end;
   --  round 2: GNAT converts the printed text of a literal to Float, truncating in the subnormal range; master's
   --  valid values are kept (FltKeep, FltTieKeep), the others get a value of the right cell
   declare V : constant FltKeep := FltKeep_Init; begin
      Valid ("FltKeep", FltKeep_IsConstraintValid (V)); Pin ("FltKeep", V = 2.9000000000000001250E-045); end;
   declare V : constant FltTieKeep := FltTieKeep_Init; begin
      Valid ("FltTieKeep", FltTieKeep_IsConstraintValid (V));
      Pin ("FltTieKeep", V = 1.0000000596046447754E+000);
   end;
   declare V : constant FltSub := FltSub_Init; begin
      Valid ("FltSub", FltSub_IsConstraintValid (V));
      Pin ("FltSub", Pins_Off or else
           (if Float_Board then V = 7.5250000000000001099E-045 else V = 3.9999999999999999364E-045));
   end;
   declare V : constant FltSubBig := FltSubBig_Init; begin
      Valid ("FltSubBig", FltSubBig_IsConstraintValid (V));
      Pin ("FltSubBig", Pins_Off or else (if Float_Board then V = 1.0 else V = 1.0000200000000000482E-040));
   end;
   declare V : constant FltTie := FltTie_Init; begin
      Valid ("FltTie", FltTie_IsConstraintValid (V));
      Pin ("FltTie", Pins_Off or else (if Float_Board then V = 2.0 else V = 1.0000000596046447754E+000));
   end;
   declare V : constant RUnion := RUnion_Init; begin
      Valid ("RUnion", RUnion_IsConstraintValid (V)); Pin ("RUnion", V.fa = 9.0000000000000002220E-001); end;
   declare V : constant IntNotZero := IntNotZero_Init; begin
      Valid ("IntNotZero", IntNotZero_IsConstraintValid (V)); Pin ("IntNotZero", V = 1); end;
   declare V : constant IntHole := IntHole_Init; begin
      Valid ("IntHole", IntHole_IsConstraintValid (V)); Pin ("IntHole", V = 2); end;
   declare V : constant IntNeg := IntNeg_Init; begin
      Valid ("IntNeg", IntNeg_IsConstraintValid (V)); Pin ("IntNeg", V = -1); end;
   declare V : constant IntUnsat := IntUnsat_Init; begin
      Pin ("IntUnsat", V = 4 and not IntUnsat_IsConstraintValid (V).Success); end;
   declare V : constant OctNotZero := OctNotZero_Init; begin
      Valid ("OctNotZero", OctNotZero_IsConstraintValid (V)); Pin ("OctNotZero", V.Data (1) = 16#01#); end;
   declare V : constant BitNotZero := BitNotZero_Init; begin
      Valid ("BitNotZero", BitNotZero_IsConstraintValid (V)); Pin ("BitNotZero", V.Data (1) = 0 and V.Data (2) = 1); end;
   declare V : constant StrMixed := StrMixed_Init; begin
      Valid ("StrMixed", StrMixed_IsConstraintValid (V)); Pin ("StrMixed", V (1 .. 2) = "AB"); end;
   declare V : constant StrNoFill := StrNoFill_Init; begin
      Valid ("StrNoFill", StrNoFill_IsConstraintValid (V)); Pin ("StrNoFill", V (1 .. 2) = "AB"); end;
   declare V : constant StrPos := StrPos_Init; begin
      Valid ("StrPos", StrPos_IsConstraintValid (V)); Pin ("StrPos", V (1 .. 3) = "ABA"); end;
   declare V : constant StrDouble := StrDouble_Init; begin
      Valid ("StrDouble", StrDouble_IsConstraintValid (V)); Pin ("StrDouble", V (1 .. 4) = "ACCB"); end;
   declare V : constant OidDouble := OidDouble_Init; begin
      Valid ("OidDouble", OidDouble_IsConstraintValid (V));
      Pin ("OidDouble", V.Length = 2 and then V.values (1) = 0 and then V.values (2) = 2);
   end;

   --  scope cut: an unsigned typedef whose constraints name a negative value keeps master's 0
   declare V : constant JCut := JCut_Init; begin
      Pin ("JCut", V = 0); end;
   declare V : constant CutA := CutA_Init; begin
      Valid ("CutA", CutA_IsConstraintValid (V)); Pin ("CutA", V = 1); end;
   --  a union over such a component keeps master's choice: fa absent (valid)
   declare V : constant CutU := CutU_Init; begin
      Valid ("CutU", CutU_IsConstraintValid (V)); Pin ("CutU", V.Exist.fa = 0); end;
   declare V : constant CutU2 := CutU2_Init; begin
      Valid ("CutU2", CutU2_IsConstraintValid (V)); Pin ("CutU2", V.Exist.fa = 0); end;

   --  controls: master's values
   declare V : constant CtlInt := CtlInt_Init; begin
      Valid ("CtlInt", CtlInt_IsConstraintValid (V)); Pin ("CtlInt", V = 0); end;
   declare V : constant CtlIntAuto := CtlIntAuto_Init; begin
      Valid ("CtlIntAuto", CtlIntAuto_IsConstraintValid (V)); Pin ("CtlIntAuto", V = 5); end;
   declare V : constant CtlReal := CtlReal_Init; begin
      Valid ("CtlReal", CtlReal_IsConstraintValid (V)); Pin ("CtlReal", V = 0.0); end;
   declare V : constant CtlOct := CtlOct_Init; begin
      Valid ("CtlOct", CtlOct_IsConstraintValid (V)); Pin ("CtlOct", V.Data (1) = 0); end;
   declare V : constant CtlBit := CtlBit_Init; begin
      Valid ("CtlBit", CtlBit_IsConstraintValid (V)); Pin ("CtlBit", V.Data (1) = 0 and V.Data (2) = 0); end;
   declare V : constant CtlStr := CtlStr_Init; begin
      Valid ("CtlStr", CtlStr_IsConstraintValid (V)); Pin ("CtlStr", V (1 .. 2) = "AA"); end;
   declare V : constant CtlOid := CtlOid_Init; begin
      Valid ("CtlOid", CtlOid_IsConstraintValid (V));
      Pin ("CtlOid", V.Length = 2 and then V.values (1) = 0 and then V.values (2) = 1);
   end;

   if Failed then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Ada.Text_IO.Put_Line ("uper-wire 011 (Ada): all init values valid and pinned");
   end if;
end Wire_Test;

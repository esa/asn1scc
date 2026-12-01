--  Issue 247 (cycle i246b): the init value (T_Init) of every 010.asn1 type is accepted by its validator, with -gnata
--  (run by v4Tests/scripts/runWireTests.sh); Pinned keeps master's value (i 0), UAbs leaves o absent.
with Ada.Text_IO;
with Ada.Command_Line;
with Interfaces;
with adaasn1rtl; use adaasn1rtl;
with union_init; use union_init;
procedure Wire_Test is
   use type Interfaces.Unsigned_64;
   Failed : Boolean := False;

   generic
      type T is private;
      Name : String;
      with function Init return T;
      with function Is_Valid (val : T) return ASN1_RESULT;
   procedure Check;

   procedure Check is
      V : constant T := Init;
      R : constant ASN1_RESULT := Is_Valid (V);
   begin
      if not R.Success then
         Ada.Text_IO.Put_Line ("FAILED " & Name & ": init value rejected (error" & Integer'Image (R.ErrorCode) & ")");
         Failed := True;
      end if;
   end Check;

   procedure Check_UInt is new Check (UInt, "UInt", UInt_Init, UInt_IsConstraintValid);
   procedure Check_UReal is new Check (UReal, "UReal", UReal_Init, UReal_IsConstraintValid);
   procedure Check_UBool is new Check (UBool, "UBool", UBool_Init, UBool_IsConstraintValid);
   procedure Check_UEnum is new Check (UEnum, "UEnum", UEnum_Init, UEnum_IsConstraintValid);
   procedure Check_UStr is new Check (UStr, "UStr", UStr_Init, UStr_IsConstraintValid);
   procedure Check_UStrSz is new Check (UStrSz, "UStrSz", UStrSz_Init, UStrSz_IsConstraintValid);
   procedure Check_UOctV is new Check (UOctV, "UOctV", UOctV_Init, UOctV_IsConstraintValid);
   procedure Check_UOctS is new Check (UOctS, "UOctS", UOctS_Init, UOctS_IsConstraintValid);
   procedure Check_UBitV is new Check (UBitV, "UBitV", UBitV_Init, UBitV_IsConstraintValid);
   procedure Check_UBitS is new Check (UBitS, "UBitS", UBitS_Init, UBitS_IsConstraintValid);
   procedure Check_UDef is new Check (UDef, "UDef", UDef_Init, UDef_IsConstraintValid);
   procedure Check_UMark is new Check (UMark, "UMark", UMark_Init, UMark_IsConstraintValid);
   procedure Check_UAbs is new Check (UAbs, "UAbs", UAbs_Init, UAbs_IsConstraintValid);
   procedure Check_Pinned is new Check (Pinned, "Pinned", Pinned_Init, Pinned_IsConstraintValid);
   procedure Check_Direct is new Check (Direct, "Direct", Direct_Init, Direct_IsConstraintValid);
   procedure Check_RefC is new Check (RefC, "RefC", RefC_Init, RefC_IsConstraintValid);
   procedure Check_Holder is new Check (Holder, "Holder", Holder_Init, Holder_IsConstraintValid);
   procedure Check_Titi is new Check (Titi, "Titi", Titi_Init, Titi_IsConstraintValid);
   procedure Check_Tata is new Check (Tata, "Tata", Tata_Init, Tata_IsConstraintValid);
   procedure Check_Outer is new Check (Outer, "Outer", Outer_Init, Outer_IsConstraintValid);
   procedure Check_Sub is new Check (Sub, "Sub", Sub_Init, Sub_IsConstraintValid);
   procedure Check_Narrow is new Check (Narrow, "Narrow", Narrow_Init, Narrow_IsConstraintValid);
   procedure Check_U1 is new Check (U1, "U1", U1_Init, U1_IsConstraintValid);
   procedure Check_U2 is new Check (U2, "U2", U2_Init, U2_IsConstraintValid);
   procedure Check_U3 is new Check (U3, "U3", U3_Init, U3_IsConstraintValid);
   procedure Check_A9 is new Check (A9, "A9", A9_Init, A9_IsConstraintValid);
   procedure Check_MySeq is new Check (MySeq, "MySeq", MySeq_Init, MySeq_IsConstraintValid);
   procedure Check_DefT is new Check (DefT, "DefT", DefT_Init, DefT_IsConstraintValid);
   procedure Check_DefA is new Check (DefA, "DefA", DefA_Init, DefA_IsConstraintValid);
   procedure Check_UOctUnt is new Check (UOctUnt, "UOctUnt", UOctUnt_Init, UOctUnt_IsConstraintValid);
   procedure Check_RepSeven is new Check (RepSeven, "RepSeven", RepSeven_Init, RepSeven_IsConstraintValid);
   procedure Check_Cross is new Check (Cross, "Cross", Cross_Init, Cross_IsConstraintValid);
   procedure Check_F2Base is new Check (F2Base, "F2Base", F2Base_Init, F2Base_IsConstraintValid);
   procedure Check_F2T is new Check (F2T, "F2T", F2T_Init, F2T_IsConstraintValid);
   procedure Check_F3T is new Check (F3T, "F3T", F3T_Init, F3T_IsConstraintValid);
   procedure Check_G6B is new Check (G6B, "G6B", G6B_Init, G6B_IsConstraintValid);
begin
   Check_UInt;
   Check_UReal;
   Check_UBool;
   Check_UEnum;
   Check_UStr;
   Check_UStrSz;
   Check_UOctV;
   Check_UOctS;
   Check_UBitV;
   Check_UBitS;
   Check_UDef;
   Check_UMark;
   Check_UAbs;
   Check_Pinned;
   Check_Direct;
   Check_RefC;
   Check_Holder;
   Check_Titi;
   Check_Tata;
   Check_Outer;
   Check_Sub;
   Check_Narrow;
   Check_U1;
   Check_U2;
   Check_U3;
   Check_A9;
   Check_MySeq;
   Check_DefT;
   Check_DefA;
   Check_UOctUnt;
   Check_RepSeven;
   Check_Cross;
   Check_F2Base;
   Check_F2T;
   Check_F3T;
   Check_G6B;
   declare
      P : constant Pinned := Pinned_Init;
      A : constant UAbs := UAbs_Init;
      F2B : constant F2Base := F2Base_Init;
      F2 : constant F2T := F2T_Init;
      F3 : constant F3T := F3T_Init;
      G6 : constant G6B := G6B_Init;
   begin
      if G6.Exist.c1 /= 1 then
         Ada.Text_IO.Put_Line ("FAILED G6B: master's valid value changed");
         Failed := True;
      end if;
      if F2B.x /= 1 or else F2.x /= 3 then
         Ada.Text_IO.Put_Line ("FAILED F2: parameterised union values");
         Failed := True;
      end if;
      if F3.Exist.a /= 1 or else F3.a.Length /= 1 then
         Ada.Text_IO.Put_Line ("FAILED F3T: master's valid value changed");
         Failed := True;
      end if;
      if P.i /= 0 then
         Ada.Text_IO.Put_Line ("FAILED Pinned: master's valid value changed");
         Failed := True;
      end if;
      if A.Exist.o /= 0 then
         Ada.Text_IO.Put_Line ("FAILED UAbs: o present");
         Failed := True;
      end if;
   end;
   if Failed then
      Ada.Command_Line.Set_Exit_Status (1);
   else
      Ada.Text_IO.Put_Line ("uper-wire 010 (Ada): every init value accepted");
   end if;
end Wire_Test;

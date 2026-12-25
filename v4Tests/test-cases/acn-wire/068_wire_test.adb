--  acn-wire/068: see 068.asn1
with Ada.Command_Line;
with Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with WIRE068; use WIRE068;
procedure Wire_Test is
   procedure Check (Name : String; Ok : Boolean) is
   begin
      if not Ok then
         Ada.Text_IO.Put_Line ("FAILED: " & Name);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end Check;

   Expected : constant OctetBuffer (1 .. 8) := (16#11#, 16#22#, 16#04#, 16#03#, 16#AA#, 16#BB#, 16#CC#, 16#6B#);
   V : constant T := (a => 16#11#, i => (x => 16#22#, len => 0), o => (Length => 3, Data => (16#AA#, 16#BB#, 16#CC#, 0)));
   U : T;
   S : T_ACN_Stream;
   R : ASN1_RESULT;
   Q  : WIRE068.W;
   SQ : W_ACN_Stream;
begin
   T_ACN_Encode (V, S, R);
   Check ("encoder", R.Success and then S.Current_Bit_Pos = 64 and then S.Buffer (1 .. 8) = Expected);
   S.Buffer (1 .. 8) := Expected;
   T_ACN_Decode (U, S, R);
   Check ("decoder", R.Success and then T_Equal (V, U));
   --  a wrong octet in either field is refused with the code of the function
   for K in 1 .. 2 loop
      S.Buffer (1 .. 8) := Expected;
      S.Buffer (if K = 1 then 3 else 8) := 0;
      T_ACN_Decode (U, S, R);
      Check ("wrong field" & K'Image, not R.Success and then R.ErrorCode = 6868);
   end loop;
   W_ACN_Encode ((i => (x => 16#10#, len => 0)), SQ, R);
   Check ("W encoder", R.Success and then SQ.Buffer = (16#10#, 16#11#));
   W_ACN_Decode (Q, SQ, R);
   Check ("W decoder", R.Success and then Integer (Q.i.x) = 16#10#);
   SQ.Buffer (2) := 16#12#;
   W_ACN_Decode (Q, SQ, R);
   Check ("W wrong field", not R.Success and then R.ErrorCode = 6868);
   Ada.Text_IO.Put_Line ("acn-wire/068 (Ada) done");
end Wire_Test;

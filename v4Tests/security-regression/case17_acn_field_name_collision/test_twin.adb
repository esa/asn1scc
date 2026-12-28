--  Encodes a valid value of TWIN's Top (d1: 3 octets, sized by the 8-bit field; d2: 300 octets, sized by the 16-bit
--  field), decodes the encoder's output into a record followed by a guard area and checks the decoded value and the
--  guard. Built with run-time checks and with checks suppressed (-gnatp).
with Ada.Text_IO;
with Ada.Command_Line;
with adaasn1rtl;
with twin;

procedure Test_Twin is
   use type adaasn1rtl.OctetBuffer;
   type Guarded is record
      T     : twin.Top;
      Guard : adaasn1rtl.OctetBuffer (1 .. 64);
   end record;
   type Guarded_Access is access Guarded;
   type Stream_Access is access twin.Top_ACN_Stream;
   V : constant Guarded_Access := new Guarded'(T => twin.Top_Init, Guard => (others => 16#AA#));
   D : constant Guarded_Access := new Guarded'(T => twin.Top_Init, Guard => (others => 16#AA#));
   S : constant Stream_Access := new twin.Top_ACN_Stream;
   R : adaasn1rtl.ASN1_RESULT;
begin
   V.T.d1.Length := 3;
   V.T.d1.Data (1 .. 3) := (others => 16#11#);
   V.T.d2.Length := 300;
   V.T.d2.Data (1 .. 300) := (others => 16#22#);
   twin.Top_ACN_Encode (V.T, S.all, R);
   Ada.Text_IO.Put_Line ("encode success=" & Boolean'Image (R.Success));
   twin.Top_ACN_Decode (D.T, S.all, R);
   Ada.Text_IO.Put_Line ("decode success=" & Boolean'Image (R.Success) & " d1.Length=" & Integer'Image (D.T.d1.Length)
                         & " d2.Length=" & Integer'Image (D.T.d2.Length)
                         & " guard intact=" & Boolean'Image (D.Guard = (1 .. 64 => 16#AA#)));
   if not (R.Success and then D.T.d1.Length = 3 and then D.T.d2.Length = 300 and then D.Guard = (1 .. 64 => 16#AA#)) then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Twin;

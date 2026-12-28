--  uper-wire/025: see 025.asn1. Prints the rows of the C program (without Rec). For 025b.asn1 the script replaces the name of the
--  package and the integer type, and deletes the lines that end with SIGNED.
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use type Interfaces.Unsigned_8;
with adaasn1rtl; use adaasn1rtl; use type adaasn1rtl.Asn1Int;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with ALIAS; use ALIAS;
procedure Wire_Test is
   Vals : constant array (1 .. 11) of Asn1Int :=
     (7, 127, 128, 255, 256, 65535, 65536, 2147483647, 2147483648, 4294967296, 9223372036854775807);
   Hex  : constant String := "0123456789ABCDEF";

   procedure Fail (Name : String) is
   begin
      Put_Line (Name & " FAILED");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end Fail;

   generic
      Name : String;
      Size : Positive;
      with procedure Encode (val : Asn1Int; Stream : out Bitstream; result : out ASN1_RESULT);
      with procedure Decode (val : out Asn1Int; Stream : in out Bitstream; result : out ASN1_RESULT);
   procedure Rows;

   procedure Rows is
      S : Bitstream (Size);
      R : ASN1_RESULT;
      Y : Asn1Int;
   begin
      for V of Vals loop
         Encode (V, S, R);
         Put (Name & V'Image & (if R.Success then " 1 0 " else " 0 "));
         for I in 1 .. (S.Current_Bit_Pos + 7) / 8 loop
            Put (Hex (Integer (S.Buffer (I)) / 16 + 1) & Hex (Integer (S.Buffer (I)) mod 16 + 1));
         end loop;
         New_Line;
         Decode (Y, S, R);
         if not R.Success or else Y /= V then
            Fail (Name & V'Image & " not decoded");
         end if;
      end loop;
   end Rows;

   procedure Pos_U is new Rows ("Pos_", T_Pos_REQUIRED_BYTES_FOR_ENCODING, T_Pos_Encode, T_Pos_Decode);
   procedure Pos_A is new Rows ("Pos_ACN_", T_Pos_REQUIRED_BYTES_FOR_ACN_ENCODING, T_Pos_ACN_Encode, T_Pos_ACN_Decode);
   procedure P5_U is new Rows ("P5_", T_P5_REQUIRED_BYTES_FOR_ENCODING, T_P5_Encode, T_P5_Decode);
   procedure P5_A is new Rows ("P5_ACN_", T_P5_REQUIRED_BYTES_FOR_ACN_ENCODING, T_P5_ACN_Encode, T_P5_ACN_Decode);
   procedure Pn_U is new Rows ("Pn_", T_Pn_REQUIRED_BYTES_FOR_ENCODING, T_Pn_Encode, T_Pn_Decode);
   procedure Pn_A is new Rows ("Pn_ACN_", T_Pn_REQUIRED_BYTES_FOR_ACN_ENCODING, T_Pn_ACN_Encode, T_Pn_ACN_Decode);
   procedure Pc_U is new Rows ("Pc_", T_Pc_REQUIRED_BYTES_FOR_ENCODING, T_Pc_Encode, T_Pc_Decode);
   procedure Pc_A is new Rows ("Pc_ACN_", T_Pc_REQUIRED_BYTES_FOR_ACN_ENCODING, T_Pc_ACN_Encode, T_Pc_ACN_Decode);
   procedure Px_U is new Rows ("Px_", T_Px_REQUIRED_BYTES_FOR_ENCODING, T_Px_Encode, T_Px_Decode);
   procedure Px_A is new Rows ("Px_ACN_", T_Px_REQUIRED_BYTES_FOR_ACN_ENCODING, T_Px_ACN_Encode, T_Px_ACN_Decode);

   --  the largest value is 2^63 - 1: larger numbers are refused, also when the lower bound is added to them
   procedure Above (First, Last : Asn1Byte; Pos_Ok, P5_Ok : Boolean) is    --  SIGNED
      S  : T_Pos_uPER_Stream;                                              --  SIGNED
      S5 : T_P5_uPER_Stream;                                               --  SIGNED
      P  : T_Pos;                                                          --  SIGNED
      Q  : T_P5;                                                           --  SIGNED
      R  : ASN1_RESULT;                                                    --  SIGNED
   begin                                                                   --  SIGNED
      S.Buffer := (8, First, 255, 255, 255, 255, 255, 255, Last);          --  SIGNED
      S5.Buffer := S.Buffer;                                               --  SIGNED
      T_Pos_Decode (P, S, R);                                              --  SIGNED
      if R.Success /= Pos_Ok then Fail ("Pos" & First'Image & Last'Image); end if;   --  SIGNED
      T_P5_Decode (Q, S5, R);                                              --  SIGNED
      if R.Success /= P5_Ok then Fail ("P5" & First'Image & Last'Image); end if;     --  SIGNED
   end Above;                                                              --  SIGNED
begin
   Above (16#FF#, 16#FF#, False, False);                                   --  SIGNED
   Above (16#80#, 16#00#, False, False);                                   --  SIGNED
   Above (16#7F#, 16#FF#, True, False);                                    --  SIGNED
   Above (16#7F#, 16#FB#, True, False);                                    --  SIGNED
   Above (16#7F#, 16#FA#, True, True);                                     --  SIGNED
   Pos_U;
   Pos_A;
   P5_U;
   P5_A;
   Pn_U;
   Pn_A;
   Pc_U;
   Pc_A;
   Px_U;
   Px_A;
end Wire_Test;

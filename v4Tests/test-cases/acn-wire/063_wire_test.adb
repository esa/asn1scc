--  063.asn1 / 063w.asn1 in Ada (cycle dp1, q/issues.md Issue 470), run by v4Tests/scripts/runWireTests.sh: the rows of
--  063_model.py and the output of 063_wire_test.c (its header has the format), byte by byte. The lines marked W need 063w
--  (word size 8): the runner drops them for the msp430 board. With -gnata a failed precondition of an encoder is printed
--  as PRE (the 20-digit fields OB80 and OU20, q/issues.md Issue 483).
with Ada.Assertions;
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding; use adaasn1rtl.encoding;
with acn_wire_063; use acn_wire_063;
with acn_wire_063w; use acn_wire_063w;  --  W
procedure Wire_Test is
   Digit : constant String := "0123456789ABCDEF";
   Flip : constant OctetBuffer (1 .. 24) :=
     (16#01#, 16#02#, 16#04#, 16#08#, 16#10#, 16#20#, 16#40#, 16#80#, 16#FF#, 16#03#, 16#06#, 16#0F#,
      16#F0#, 16#10#, 16#11#, 16#12#, 16#13#, 16#18#, 16#81#, 16#90#, 16#99#, 16#30#, 16#07#, 16#70#);

   function Img (N : Integer) return String is
      S : constant String := Integer'Image (N);
   begin
      return (if N < 0 then S else S (2 .. S'Last));
   end Img;

   --  the octets that Bits bits fill, as put of the C twin
   procedure Put_Octets (B : OctetBuffer; Bits : Natural) is
      Sum : Natural := 0;
   begin
      for K in 1 .. (Bits + 7) / 8 loop
         if K <= 24 then
            Put (Digit (Natural (B (K) / 16) + 1) & Digit (Natural (B (K) mod 16) + 1));
         end if;
         Sum := Sum + Natural (B (K));
      end loop;
      Put ("#" & Img (Sum));
   end Put_Octets;

   --  the octets of a row: a D row, or the output of an encoder
   Bytes : OctetBuffer (1 .. 40000) := (others => 0);

   generic
      type TT is private;
      Req : Natural;
      with procedure Enc (V : TT; S : in out Bitstream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out Bitstream; R : out ASN1_RESULT);
      with function Eq (A, B : TT) return Boolean;
      with function Init return TT;
      with function Value (A, B, C : Integer) return TT;
   package Codec is
      procedure Decode (Len, Off : Natural; Sent : TT; Has_Sent : Boolean; Tag : String);
      procedure Encode (A, B, C : Integer; Tag : String);
      procedure Hostile (Len, Off : Natural; Tag : String);
   end Codec;

   package body Codec is
      --  the octets Bytes (1 .. Len) from bit Off
      procedure Decode (Len, Off : Natural; Sent : TT; Has_Sent : Boolean; Tag : String) is
         S : Bitstream := BitStream_init ((Off + Req + 7) / 8);  --  the room the decoder requires
         V : TT := Init;
         R : ASN1_RESULT;
      begin
         S.Buffer (1 .. Len) := Bytes (1 .. Len);
         S.Current_Bit_Pos := Off;
         Dec (V, S, R);
         if R.Success then
            Put (Tag & " 1 " & Img (S.Current_Bit_Pos) & (if Has_Sent and then Eq (V, Sent) then " equal " else " other "));
            declare
               E : Bitstream := BitStream_init ((Req + 7) / 8);
            begin
               Enc (V, E, R);
               if R.Success then
                  Put_Octets (E.Buffer, E.Current_Bit_Pos);
               else
                  Put ("FAILED");
               end if;
            end;
            New_Line;
         else
            Put_Line (Tag & " 0 " & Img (S.Current_Bit_Pos));
         end if;
      end Decode;

      procedure Encode (A, B, C : Integer; Tag : String) is
         V : constant TT := Value (A, B, C);
      begin
         for K in 0 .. 1 loop
            declare
               Off : constant Natural := K * 3;
               S : Bitstream := BitStream_init ((Off + Req + 7) / 8);
               R : ASN1_RESULT;
               Len : Natural := 0;
               Pre : Boolean := False;
            begin
               for J in 1 .. Off loop
                  BitStream_AppendBit (S, 1);
               end loop;
               begin
                  Enc (V, S, R);
               exception
                  when Ada.Assertions.Assertion_Error =>
                     Pre := True;
               end;
               Put ("E " & Tag & " +" & Img (Off) & " ");
               if Pre then
                  Put_Line ("PRE");
               elsif not R.Success then
                  Put_Line ("FAILED");
               else
                  Put (Img (S.Current_Bit_Pos) & " ");
                  Put_Octets (S.Buffer, S.Current_Bit_Pos);
                  New_Line;
                  Len := (S.Current_Bit_Pos + 7) / 8;
                  Bytes (1 .. Len) := S.Buffer (1 .. Len);
                  Decode (Len, Off, V, True, "same");
                  if Len < 2000 then
                     for P in 0 .. Integer'Min (Len, 24) * 24 - 1 loop
                        Bytes (P / 24 + 1) := Bytes (P / 24 + 1) xor Flip (P mod 24 + 1);
                        Decode (Len, Off, V, True, Img (P));
                        Bytes (P / 24 + 1) := Bytes (P / 24 + 1) xor Flip (P mod 24 + 1);
                     end loop;
                  end if;
               end if;
            end;
         end loop;
      end Encode;

      procedure Hostile (Len, Off : Natural; Tag : String) is
      begin
         Decode (Len, Off, Init, False, Tag);
      end Hostile;
   end Codec;

   --  the value (a, b, c) of each type (most use fewer of them)
   pragma Warnings (Off, "formal parameter*not referenced");
   function Octets (N : Natural) return Lo is
      R : Lo := Lo_Init;
   begin
      R.data.Length := N;
      for K in 1 .. N loop
         R.data.Data (K) := Asn1Byte ((16#A0# + (K - 1) * 7) mod 256);
      end loop;
      return R;
   end Octets;
   function Alt (K : Natural) return Ch is
     (case K is when 0 => (kind => a_PRESENT, a => 9), when 1 => (kind => b_PRESENT, b => 16#C5#),
                when others => (kind => c_PRESENT, c => 0));
   function Item (K : Natural) return C3 is
     (case K is when 0 => (kind => ia_PRESENT, ia => 16#C5#), when 1 => (kind => ib_PRESENT, ib => 16#C5#),
                when others => (kind => ic_PRESENT, ic => 16#C5#));
   function OB8_Value (A, B, C : Integer) return OB8 is ((x => 5, p => Octets (A), z => 21));
   function MB8_Value (A, B, C : Integer) return MB8 is ((x => 5, p => Octets (A), z => 21));
   function MS3_Value (A, B, C : Integer) return MS3 is ((x => 5, p => Octets (A), z => 21));
   function SB12_Value (A, B, C : Integer) return SB12 is ((x => 5, p => Octets (A), q => Octets (B), z => 21));
   function SU2_Value (A, B, C : Integer) return SU2 is ((x => 5, p => Octets (A), q => Octets (B), z => 21));
   function SS3_Value (A, B, C : Integer) return SS3 is ((x => 5, p => Octets (A), q => Octets (B), z => 21));
   function SL32_Value (A, B, C : Integer) return SL32 is ((x => 5, p => Octets (A), q => Octets (B), z => 21));
   function AU2_Value (A, B, C : Integer) return AU2 is
     ((x => 5, h => (y => 3), p => Octets (A), z => 21, Exist => (h => BIT (B), p => BIT (C))));
   function AB12_Value (A, B, C : Integer) return AB12 is
     ((x => 5, h => (y => 3), p => Octets (A), z => 21, Exist => (h => BIT (B), p => BIT (C))));
   function AS3_Value (A, B, C : Integer) return AS3 is
     ((x => 5, h => (y => 3), p => Octets (A), z => 21, Exist => (h => BIT (B), p => BIT (C))));
   function AL32_Value (A, B, C : Integer) return AL32 is
     ((x => 5, h => (y => 3), p => Octets (A), z => 21, Exist => (h => BIT (B), p => BIT (C))));
   function OL16_Value (A, B, C : Integer) return OL16 is
      R : OL16 := OL16_Init;
   begin
      R.x := 5; R.z := 21; R.p.data.Length := A;
      for K in 1 .. A loop
         R.p.data.Data (K) := Asn1Byte ((16#A0# + (K - 1) * 7) mod 256);
      end loop;
      return R;
   end OL16_Value;
   function QU2_Value (A, B, C : Integer) return QU2 is
      R : QU2 := QU2_Init;
   begin
      R.x := 5; R.z := 21; R.p.data.Length := A;
      for K in 1 .. A loop
         R.p.data.Data (K) := Lq_data_elem ((K - 1) mod 16);
      end loop;
      return R;
   end QU2_Value;
   function IL16_Value (A, B, C : Integer) return IL16 is
      R : IL16 := IL16_Init;
   begin
      R.x := 5; R.z := 21; R.p.data := (others => NUL);
      for K in 1 .. A loop
         R.p.data (K) := Character'Val (65 + (K - 1) mod 26);
      end loop;
      return R;
   end IL16_Value;
   function TS3_Value (A, B, C : Integer) return TS3 is
      R : TS3 := TS3_Init;
   begin
      R.x := 5; R.z := 21; R.p.data.Length := A;
      for K in 1 .. A loop
         R.p.data.Data (K) := (if (K - 1) mod 3 /= 0 then 1 else 0);
      end loop;
      return R;
   end TS3_Value;
   function CB12_Value (A, B, C : Integer) return CB12 is
      R : CB12 := CB12_Init;
   begin
      R.x := 5; R.z := 21; R.p.data.v.Length := A;
      for K in 1 .. A loop
         R.p.data.v.Data (K) := Asn1Byte ((16#A0# + (K - 1) * 7) mod 256);
      end loop;
      return R;
   end CB12_Value;
   function FB1_Value (A, B, C : Integer) return FB1 is
      R : FB1 := FB1_Init;
   begin
      R.x := 5; R.z := 21; R.Exist.p := BIT (B); R.p.data.Length := A;
      for K in 1 .. A loop
         R.p.data.Data (K) := Asn1Byte ((16#A0# + (K - 1) * 7) mod 256);
      end loop;
      return R;
   end FB1_Value;
   function EL64_Value (A, B, C : Integer) return EL64 is
      R : EL64 := EL64_Init;
   begin
      R.x := 5; R.z := 21; R.arr.Length := 3;
      R.arr.Data (1).p := Octets (A); R.arr.Data (2).p := Octets (B); R.arr.Data (3).p := Octets (C);
      return R;
   end EL64_Value;
   function PS3_Value (A, B, C : Integer) return PS3 is ((x => 5, p => (item => Alt (A)), z => 21));
   function PL32_Value (A, B, C : Integer) return PL32 is ((x => 5, p => (item => Alt (A)), z => 21));
   function PL64_Value (A, B, C : Integer) return PL64 is ((x => 5, p => (item => Alt (A)), z => 21));
   function FS2_Value (A, B, C : Integer) return FS2 is
     ((x => 5, p => (item => Alt (A)), z => 21, Exist => (p => BIT (B))));
   function FL16_Value (A, B, C : Integer) return FL16 is
     ((x => 5, p => (item => Alt (A)), z => 21, Exist => (p => BIT (B))));
   function NL16_Value (A, B, C : Integer) return NL16 is
     ((x => 5, p => (item => (kind => eo_PRESENT, eo => 16#C5#)), z => 21));
   function NS3_Value (A, B, C : Integer) return NS3 is
     ((x => 5, p => (item => (kind => eo_PRESENT, eo => 16#C5#)), z => 21));
   function NL64_Value (A, B, C : Integer) return NL64 is ((x => 5, p => (item => Item (A)), z => 21));
   function NB36_Value (A, B, C : Integer) return NB36 is ((x => 5, p => (item => Item (A)), z => 21));
   function Wide (N : Natural) return Wo is  --  W
     (data => (Length => N, Data => Octets (N).data.Data));  --  W
   function OB76_Value (A, B, C : Integer) return OB76 is ((x => 5, p => Wide (A), z => 21));  --  W
   function OB80_Value (A, B, C : Integer) return OB80 is ((x => 5, p => Wide (A), z => 21));  --  W
   function OU19_Value (A, B, C : Integer) return OU19 is ((x => 5, p => Wide (A), z => 21));  --  W
   function OU20_Value (A, B, C : Integer) return OU20 is ((x => 5, p => Wide (A), z => 21));  --  W
   function PS20_Value (A, B, C : Integer) return PS20 is  --  W
     ((x => 5, z => 21, p => (item =>  --  W
        (case A is when 0 => (kind => wa_PRESENT, wa => 9), when 1 => (kind => wb_PRESENT, wb => 16#C5#),  --  W
                   when others => (kind => wc_PRESENT, wc => 0)))));  --  W
   function Item_W (K : Natural) return Cj is  --  W
     (case K is when 0 => (kind => ja_PRESENT, ja => 16#C5#), when 1 => (kind => jb_PRESENT, jb => 16#C5#),  --  W
                when others => (kind => jc_PRESENT, jc => 16#C5#));  --  W
   function NB68_Value (A, B, C : Integer) return NB68 is ((x => 5, p => (item => Item_W (A)), z => 21));  --  W
   function NU10_Value (A, B, C : Integer) return NU10 is ((x => 5, p => (item => Item_W (A)), z => 21));  --  W

   package OB8_Rows is new Codec (OB8, OB8_REQUIRED_BITS_FOR_ACN_ENCODING, OB8_ACN_Encode_aux, OB8_ACN_Decode_aux,
      OB8_Equal, OB8_Init, OB8_Value);
   package QU2_Rows is new Codec (QU2, QU2_REQUIRED_BITS_FOR_ACN_ENCODING, QU2_ACN_Encode_aux, QU2_ACN_Decode_aux,
      QU2_Equal, QU2_Init, QU2_Value);
   package IL16_Rows is new Codec (IL16, IL16_REQUIRED_BITS_FOR_ACN_ENCODING, IL16_ACN_Encode_aux, IL16_ACN_Decode_aux,
      IL16_Equal, IL16_Init, IL16_Value);
   package TS3_Rows is new Codec (TS3, TS3_REQUIRED_BITS_FOR_ACN_ENCODING, TS3_ACN_Encode_aux, TS3_ACN_Decode_aux,
      TS3_Equal, TS3_Init, TS3_Value);
   package CB12_Rows is new Codec (CB12, CB12_REQUIRED_BITS_FOR_ACN_ENCODING, CB12_ACN_Encode_aux, CB12_ACN_Decode_aux,
      CB12_Equal, CB12_Init, CB12_Value);
   package OL16_Rows is new Codec (OL16, OL16_REQUIRED_BITS_FOR_ACN_ENCODING, OL16_ACN_Encode_aux, OL16_ACN_Decode_aux,
      OL16_Equal, OL16_Init, OL16_Value);
   package PS3_Rows is new Codec (PS3, PS3_REQUIRED_BITS_FOR_ACN_ENCODING, PS3_ACN_Encode_aux, PS3_ACN_Decode_aux,
      PS3_Equal, PS3_Init, PS3_Value);
   package PL32_Rows is new Codec (PL32, PL32_REQUIRED_BITS_FOR_ACN_ENCODING, PL32_ACN_Encode_aux, PL32_ACN_Decode_aux,
      PL32_Equal, PL32_Init, PL32_Value);
   package PL64_Rows is new Codec (PL64, PL64_REQUIRED_BITS_FOR_ACN_ENCODING, PL64_ACN_Encode_aux, PL64_ACN_Decode_aux,
      PL64_Equal, PL64_Init, PL64_Value);
   package SB12_Rows is new Codec (SB12, SB12_REQUIRED_BITS_FOR_ACN_ENCODING, SB12_ACN_Encode_aux, SB12_ACN_Decode_aux,
      SB12_Equal, SB12_Init, SB12_Value);
   package SU2_Rows is new Codec (SU2, SU2_REQUIRED_BITS_FOR_ACN_ENCODING, SU2_ACN_Encode_aux, SU2_ACN_Decode_aux,
      SU2_Equal, SU2_Init, SU2_Value);
   package SS3_Rows is new Codec (SS3, SS3_REQUIRED_BITS_FOR_ACN_ENCODING, SS3_ACN_Encode_aux, SS3_ACN_Decode_aux,
      SS3_Equal, SS3_Init, SS3_Value);
   package SL32_Rows is new Codec (SL32, SL32_REQUIRED_BITS_FOR_ACN_ENCODING, SL32_ACN_Encode_aux, SL32_ACN_Decode_aux,
      SL32_Equal, SL32_Init, SL32_Value);
   package FB1_Rows is new Codec (FB1, FB1_REQUIRED_BITS_FOR_ACN_ENCODING, FB1_ACN_Encode_aux, FB1_ACN_Decode_aux,
      FB1_Equal, FB1_Init, FB1_Value);
   package FS2_Rows is new Codec (FS2, FS2_REQUIRED_BITS_FOR_ACN_ENCODING, FS2_ACN_Encode_aux, FS2_ACN_Decode_aux,
      FS2_Equal, FS2_Init, FS2_Value);
   package FL16_Rows is new Codec (FL16, FL16_REQUIRED_BITS_FOR_ACN_ENCODING, FL16_ACN_Encode_aux, FL16_ACN_Decode_aux,
      FL16_Equal, FL16_Init, FL16_Value);
   package AU2_Rows is new Codec (AU2, AU2_REQUIRED_BITS_FOR_ACN_ENCODING, AU2_ACN_Encode_aux, AU2_ACN_Decode_aux,
      AU2_Equal, AU2_Init, AU2_Value);
   package AB12_Rows is new Codec (AB12, AB12_REQUIRED_BITS_FOR_ACN_ENCODING, AB12_ACN_Encode_aux, AB12_ACN_Decode_aux,
      AB12_Equal, AB12_Init, AB12_Value);
   package AS3_Rows is new Codec (AS3, AS3_REQUIRED_BITS_FOR_ACN_ENCODING, AS3_ACN_Encode_aux, AS3_ACN_Decode_aux,
      AS3_Equal, AS3_Init, AS3_Value);
   package AL32_Rows is new Codec (AL32, AL32_REQUIRED_BITS_FOR_ACN_ENCODING, AL32_ACN_Encode_aux, AL32_ACN_Decode_aux,
      AL32_Equal, AL32_Init, AL32_Value);
   package EL64_Rows is new Codec (EL64, EL64_REQUIRED_BITS_FOR_ACN_ENCODING, EL64_ACN_Encode_aux, EL64_ACN_Decode_aux,
      EL64_Equal, EL64_Init, EL64_Value);
   package MB8_Rows is new Codec (MB8, MB8_REQUIRED_BITS_FOR_ACN_ENCODING, MB8_ACN_Encode_aux, MB8_ACN_Decode_aux,
      MB8_Equal, MB8_Init, MB8_Value);
   package MS3_Rows is new Codec (MS3, MS3_REQUIRED_BITS_FOR_ACN_ENCODING, MS3_ACN_Encode_aux, MS3_ACN_Decode_aux,
      MS3_Equal, MS3_Init, MS3_Value);
   package NL16_Rows is new Codec (NL16, NL16_REQUIRED_BITS_FOR_ACN_ENCODING, NL16_ACN_Encode_aux, NL16_ACN_Decode_aux,
      NL16_Equal, NL16_Init, NL16_Value);
   package NS3_Rows is new Codec (NS3, NS3_REQUIRED_BITS_FOR_ACN_ENCODING, NS3_ACN_Encode_aux, NS3_ACN_Decode_aux,
      NS3_Equal, NS3_Init, NS3_Value);
   package NL64_Rows is new Codec (NL64, NL64_REQUIRED_BITS_FOR_ACN_ENCODING, NL64_ACN_Encode_aux, NL64_ACN_Decode_aux,
      NL64_Equal, NL64_Init, NL64_Value);
   package NB36_Rows is new Codec (NB36, NB36_REQUIRED_BITS_FOR_ACN_ENCODING, NB36_ACN_Encode_aux, NB36_ACN_Decode_aux,
      NB36_Equal, NB36_Init, NB36_Value);
   package OB76_Rows is new Codec (OB76, OB76_REQUIRED_BITS_FOR_ACN_ENCODING, OB76_ACN_Encode_aux, OB76_ACN_Decode_aux,  --  W
      OB76_Equal, OB76_Init, OB76_Value);  --  W
   package OB80_Rows is new Codec (OB80, OB80_REQUIRED_BITS_FOR_ACN_ENCODING, OB80_ACN_Encode_aux, OB80_ACN_Decode_aux,  --  W
      OB80_Equal, OB80_Init, OB80_Value);  --  W
   package OU19_Rows is new Codec (OU19, OU19_REQUIRED_BITS_FOR_ACN_ENCODING, OU19_ACN_Encode_aux, OU19_ACN_Decode_aux,  --  W
      OU19_Equal, OU19_Init, OU19_Value);  --  W
   package OU20_Rows is new Codec (OU20, OU20_REQUIRED_BITS_FOR_ACN_ENCODING, OU20_ACN_Encode_aux, OU20_ACN_Decode_aux,  --  W
      OU20_Equal, OU20_Init, OU20_Value);  --  W
   package PS20_Rows is new Codec (PS20, PS20_REQUIRED_BITS_FOR_ACN_ENCODING, PS20_ACN_Encode_aux, PS20_ACN_Decode_aux,  --  W
      PS20_Equal, PS20_Init, PS20_Value);  --  W
   package NB68_Rows is new Codec (NB68, NB68_REQUIRED_BITS_FOR_ACN_ENCODING, NB68_ACN_Encode_aux, NB68_ACN_Decode_aux,  --  W
      NB68_Equal, NB68_Init, NB68_Value);  --  W
   package NU10_Rows is new Codec (NU10, NU10_REQUIRED_BITS_FOR_ACN_ENCODING, NU10_ACN_Encode_aux, NU10_ACN_Decode_aux,  --  W
      NU10_Equal, NU10_Init, NU10_Value);  --  W

   Line : String (1 .. 600);
   Last : Natural;

   --  the word number N of the row
   function Word (N : Positive) return String is
      From, To : Natural := 0;
   begin
      for J in 1 .. N loop
         From := To + 1;
         To := From;
         while To <= Last and then Line (To) /= ' ' loop
            To := To + 1;
         end loop;
      end loop;
      return Line (From .. To - 1);
   end Word;
   function Nibble (C : Character) return Unsigned_8 is
     (if C in '0' .. '9' then Character'Pos (C) - 48 else Character'Pos (C) - 55);

begin
   while not End_Of_File loop
      Get_Line (Line, Last);
      if Line (1) = 'E' then
         declare
            T : constant String := Word (2);
            Tag : constant String := T & " " & Word (3) & " " & Word (4) & " " & Word (5);
            A : constant Integer := Integer'Value (Word (3));
            B : constant Integer := Integer'Value (Word (4));
            C : constant Integer := Integer'Value (Word (5));
         begin
            if T = "OB8" then OB8_Rows.Encode (A, B, C, Tag);
            elsif T = "QU2" then QU2_Rows.Encode (A, B, C, Tag);
            elsif T = "IL16" then IL16_Rows.Encode (A, B, C, Tag);
            elsif T = "TS3" then TS3_Rows.Encode (A, B, C, Tag);
            elsif T = "CB12" then CB12_Rows.Encode (A, B, C, Tag);
            elsif T = "OL16" then OL16_Rows.Encode (A, B, C, Tag);
            elsif T = "PS3" then PS3_Rows.Encode (A, B, C, Tag);
            elsif T = "PL32" then PL32_Rows.Encode (A, B, C, Tag);
            elsif T = "PL64" then PL64_Rows.Encode (A, B, C, Tag);
            elsif T = "SB12" then SB12_Rows.Encode (A, B, C, Tag);
            elsif T = "SU2" then SU2_Rows.Encode (A, B, C, Tag);
            elsif T = "SS3" then SS3_Rows.Encode (A, B, C, Tag);
            elsif T = "SL32" then SL32_Rows.Encode (A, B, C, Tag);
            elsif T = "FB1" then FB1_Rows.Encode (A, B, C, Tag);
            elsif T = "FS2" then FS2_Rows.Encode (A, B, C, Tag);
            elsif T = "FL16" then FL16_Rows.Encode (A, B, C, Tag);
            elsif T = "AU2" then AU2_Rows.Encode (A, B, C, Tag);
            elsif T = "AB12" then AB12_Rows.Encode (A, B, C, Tag);
            elsif T = "AS3" then AS3_Rows.Encode (A, B, C, Tag);
            elsif T = "AL32" then AL32_Rows.Encode (A, B, C, Tag);
            elsif T = "EL64" then EL64_Rows.Encode (A, B, C, Tag);
            elsif T = "MB8" then MB8_Rows.Encode (A, B, C, Tag);
            elsif T = "MS3" then MS3_Rows.Encode (A, B, C, Tag);
            elsif T = "NL16" then NL16_Rows.Encode (A, B, C, Tag);
            elsif T = "NS3" then NS3_Rows.Encode (A, B, C, Tag);
            elsif T = "NL64" then NL64_Rows.Encode (A, B, C, Tag);
            elsif T = "NB36" then NB36_Rows.Encode (A, B, C, Tag);
            elsif T = "OB76" then OB76_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "OB80" then OB80_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "OU19" then OU19_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "OU20" then OU20_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "PS20" then PS20_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "NB68" then NB68_Rows.Encode (A, B, C, Tag);  --  W
            elsif T = "NU10" then NU10_Rows.Encode (A, B, C, Tag);  --  W
            else
               Put_Line ("no type " & T);
            end if;
         end;
      else
         declare
            T : constant String := Word (2);
            H : constant String (1 .. Word (3)'Length) := Word (3);
            Len : constant Natural := H'Length / 2;
            Off : constant Natural := Integer'Value (Word (4));
            Tag : constant String := "D " & T & " " & H & " " & Word (4);
         begin
            for K in 1 .. Len loop
               Bytes (K) := Nibble (H (2 * K - 1)) * 16 + Nibble (H (2 * K));
            end loop;
            if T = "OB8" then OB8_Rows.Hostile (Len, Off, Tag);
            elsif T = "QU2" then QU2_Rows.Hostile (Len, Off, Tag);
            elsif T = "IL16" then IL16_Rows.Hostile (Len, Off, Tag);
            elsif T = "TS3" then TS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "CB12" then CB12_Rows.Hostile (Len, Off, Tag);
            elsif T = "OL16" then OL16_Rows.Hostile (Len, Off, Tag);
            elsif T = "PS3" then PS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "PL32" then PL32_Rows.Hostile (Len, Off, Tag);
            elsif T = "PL64" then PL64_Rows.Hostile (Len, Off, Tag);
            elsif T = "SB12" then SB12_Rows.Hostile (Len, Off, Tag);
            elsif T = "SU2" then SU2_Rows.Hostile (Len, Off, Tag);
            elsif T = "SS3" then SS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "SL32" then SL32_Rows.Hostile (Len, Off, Tag);
            elsif T = "FB1" then FB1_Rows.Hostile (Len, Off, Tag);
            elsif T = "FS2" then FS2_Rows.Hostile (Len, Off, Tag);
            elsif T = "FL16" then FL16_Rows.Hostile (Len, Off, Tag);
            elsif T = "AU2" then AU2_Rows.Hostile (Len, Off, Tag);
            elsif T = "AB12" then AB12_Rows.Hostile (Len, Off, Tag);
            elsif T = "AS3" then AS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "AL32" then AL32_Rows.Hostile (Len, Off, Tag);
            elsif T = "EL64" then EL64_Rows.Hostile (Len, Off, Tag);
            elsif T = "MB8" then MB8_Rows.Hostile (Len, Off, Tag);
            elsif T = "MS3" then MS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "NL16" then NL16_Rows.Hostile (Len, Off, Tag);
            elsif T = "NS3" then NS3_Rows.Hostile (Len, Off, Tag);
            elsif T = "NL64" then NL64_Rows.Hostile (Len, Off, Tag);
            elsif T = "NB36" then NB36_Rows.Hostile (Len, Off, Tag);
            elsif T = "OB76" then OB76_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "OB80" then OB80_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "OU19" then OU19_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "OU20" then OU20_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "PS20" then PS20_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "NB68" then NB68_Rows.Hostile (Len, Off, Tag);  --  W
            elsif T = "NU10" then NU10_Rows.Hostile (Len, Off, Tag);  --  W
            else
               Put_Line ("no type " & T);
            end if;
         end;
      end if;
   end loop;
exception
   when others =>
      Put_Line ("exception");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      raise;
end Wire_Test;

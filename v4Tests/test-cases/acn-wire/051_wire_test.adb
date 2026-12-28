--  acn-wire/051 (cycle ad1, q/issues.md Issues 460, 311, 472): Ada twin of 051_wire_test.c. Reads the rows of
--  051_model.py (input) on stdin and prints the same lines; the values of the encode rows are the table of the C
--  driver. The same source builds for the x86 and msp430 boards, legacy and --acn-v2, with and without -gnata.
with Ada.Text_IO; use Ada.Text_IO;
with adaasn1rtl; use adaasn1rtl;
with adaasn1rtl.encoding;
with Interfaces; use Interfaces;
with ACN_WIRE_051; use ACN_WIRE_051;
procedure Wire_Test is
   type Bytes is array (Positive range <>) of Asn1Byte;
   subtype Stream is adaasn1rtl.encoding.Bitstream;

   function Img (V : Long_Long_Integer) return String is
     (Long_Long_Integer'Image (V) ((if V < 0 then 1 else 2) .. Long_Long_Integer'Image (V)'Last));
   function Img (V : Asn1UInt) return String is
     (Asn1UInt'Image (V) (2 .. Asn1UInt'Image (V)'Last));

   function Hex (S : Stream) return String is
      D : constant String := "0123456789ABCDEF";
      N : constant Natural := (S.Current_Bit_Pos + 7) / 8;
      R : String (1 .. 2 * N);
   begin
      for I in 0 .. N - 1 loop
         R (2 * I + 1) := D (Integer (S.Buffer (S.Buffer'First + I) / 16) + 1);
         R (2 * I + 2) := D (Integer (S.Buffer (S.Buffer'First + I) mod 16) + 1);
      end loop;
      return R;
   end Hex;

   --  the codes both modes define (a CHOICE without an alternative for its determinant: named per mode, OTHER)
   function CName (C : Integer) return String is
   begin
      if C = ERR_ACN_DECODE_D8_K then return "ERR_ACN_DECODE_D8_K"; end if;
      if C = ERR_ACN_DECODE_P8_K then return "ERR_ACN_DECODE_P8_K"; end if;
      if C = ERR_ACN_DECODE_S8_K then return "ERR_ACN_DECODE_S8_K"; end if;
      if C = ERR_ACN_DECODE_F8_K then return "ERR_ACN_DECODE_F8_K"; end if;
      if C = ERR_ACN_DECODE_P16_K then return "ERR_ACN_DECODE_P16_K"; end if;
      if C = ERR_ACN_DECODE_D5_K then return "ERR_ACN_DECODE_D5_K"; end if;
      if C = ERR_ACN_DECODE_P5_K then return "ERR_ACN_DECODE_P5_K"; end if;
      if C = ERR_ACN_DECODE_SO_D then return "ERR_ACN_DECODE_SO_D"; end if;
      if C = ERR_ACN_DECODE_SP_V then return "ERR_ACN_DECODE_SP_V"; end if;
      if C = ERR_ACN_DECODE_S10_V then return "ERR_ACN_DECODE_S10_V"; end if;
      if C = ERR_ACN_DECODE_SB_V then return "ERR_ACN_DECODE_SB_V"; end if;
      if C = ERR_ACN_DECODE_S12_V then return "ERR_ACN_DECODE_S12_V"; end if;
      if C = ERR_ACN_DECODE_S13_V then return "ERR_ACN_DECODE_S13_V"; end if;
      if C = ERR_ACN_DECODE_NC_N then return "ERR_ACN_DECODE_NC_N"; end if;
      if C = ERR_ACN_DECODE_NB_N then return "ERR_ACN_DECODE_NB_N"; end if;
      if C = ERR_ACN_DECODE_NB_DATA then return "ERR_ACN_DECODE_NB_DATA"; end if;
      if C = ERR_ACN_DECODE_U9 then return "ERR_ACN_DECODE_U9"; end if;
      if C = ERR_ACN_DECODE_T9_A_2 then return "ERR_ACN_DECODE_T9_A_2"; end if;
      if C = ERR_ACN_DECODE_TN_A then return "ERR_ACN_DECODE_TN_A"; end if;
      if C = ERR_ACN_DECODE_TM_A then return "ERR_ACN_DECODE_TM_A"; end if;
      return "OTHER";
   end CName;

   --  printers of a decoded value
   function SC4 (C : ACN_WIRE_051.C4) return String is
     (case C.kind is
         when m2_PRESENT => "m2:" & Img (Asn1UInt (C.m2)),
         when m1_PRESENT => "m1:" & Img (Asn1UInt (C.m1)),
         when zr_PRESENT => "zr:" & Img (Asn1UInt (C.zr)),
         when p1_PRESENT => "p1:" & Img (Asn1UInt (C.p1)));
   function SC16 (C : ACN_WIRE_051.C16) return String is
     (case C.kind is
         when n300_PRESENT => "n300:" & Img (Asn1UInt (C.n300)),
         when f5_PRESENT => "f5:" & Img (Asn1UInt (C.f5)));
   function SC5 (C : ACN_WIRE_051.C5) return String is
     (case C.kind is
         when e1_PRESENT => "e1:" & Img (Asn1UInt (C.e1)),
         when e2_PRESENT => "e2:" & Img (Asn1UInt (C.e2)));
   function SCP (C : ACN_WIRE_051.CP) return String is
     (case C.kind is
         when pa_PRESENT => "pa:" & Img (Asn1UInt (C.pa)),
         when pb_PRESENT => "pb:" & Img (Asn1UInt (C.pb)));

   function Show_D8 (V : D8) return String is (SC4 (V.item));
   function Show_P8 (V : P8) return String is (SC4 (V.pp.item));
   function Show_S8 (V : S8) return String is (SC4 (V.item) & "," & SC4 (V.item2));
   function Show_F8 (V : F8) return String is
     ((if V.Exist.item = 1 then SC4 (V.item) else "-") & "," & Img (Asn1UInt (V.z)));
   function Show_P16 (V : P16) return String is (SC16 (V.pp.item));
   function Show_D5 (V : D5) return String is (SC5 (V.item) & "," & Img (Asn1UInt (V.z)));
   function Show_P5 (V : P5) return String is (SC5 (V.pp.item) & "," & Img (Asn1UInt (V.z)));
   function Show_SO (V : SO) return String is
     ("eo:" & Img (Asn1UInt (V.p.c1.eo)) & ",eo:" & Img (Asn1UInt (V.p.c2.eo)));
   function Show_SP (V : SP) return String is (SCP (V.ch));
   function Show_S10 (V : S10) return String is (SCP (V.w.ch));
   function Show_SM (V : SM) return String is (SCP (V.ch));
   function Show_SB (V : SB) return String is
     (case V.ch.kind is
         when ba_PRESENT => "ba:" & Img (Asn1UInt (V.ch.ba)),
         when bb_PRESENT => "bb:" & Img (Asn1UInt (V.ch.bb)));
   function Show_S12 (V : S12) return String is
     (if V.Exist.ch = 0 then "-"
      else (case V.ch.kind is
               when qa_PRESENT => "qa:" & Img (Asn1UInt (V.ch.qa)),
               when qb_PRESENT => "qb:" & Img (Asn1UInt (V.ch.qb))));
   function Show_S13 (V : S13) return String is
     (case V.ch.kind is
         when ra_PRESENT => "ra:" & Img (Asn1UInt (V.ch.ra)),
         when rb_PRESENT => "rb:" & Img (Asn1UInt (V.ch.rb)));
   function Show_NC (V : NC) return String is (Img (Asn1UInt (V.c.a)) & "," & Img (Asn1UInt (V.z)));
   function Show_NB (V : NB) return String is
      D : constant String := "0123456789ABCDEF";
      R : String (1 .. 2 * V.data.Length);
   begin
      for I in 1 .. V.data.Length loop
         R (2 * I - 1) := D (Integer (V.data.Data (I) / 16) + 1);
         R (2 * I) := D (Integer (V.data.Data (I) mod 16) + 1);
      end loop;
      return Img (Long_Long_Integer (V.data.Length)) & ":" & R;
   end Show_NB;
   function Show_T9 (V : T9) return String is (Img (Asn1UInt (V.a)) & "," & Img (Asn1UInt (V.b)));
   function Show_TN (V : TN) return String is (Img (Asn1UInt (V.a)) & "," & Img (Asn1UInt (V.b)));
   function Show_TM (V : TM) return String is (Img (Asn1UInt (V.a)) & "," & Img (Asn1UInt (V.b)));

   --  the values of the encode rows (051_wire_test.c has the same table)
   function C4_Of (Alt : Positive; V : Asn1UInt) return ACN_WIRE_051.C4 is
     (case Alt is
         when 1 => (kind => m2_PRESENT, m2 => V),
         when 2 => (kind => m1_PRESENT, m1 => V),
         when 3 => (kind => zr_PRESENT, zr => V),
         when others => (kind => p1_PRESENT, p1 => V));
   procedure Set_D8 (V : in out D8; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 4;
      if Ok then V.item := C4_Of (C, Asn1UInt (C + 2)); end if;
   end Set_D8;
   procedure Set_P8 (V : in out P8; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 4;
      if Ok then V.pp.item := C4_Of (C, Asn1UInt (C + 2)); end if;
   end Set_P8;
   procedure Set_S8 (V : in out S8; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.item := C4_Of (1, 1); V.item2 := C4_Of (1, 2);
         when 2 => V.item := C4_Of (2, 1); V.item2 := C4_Of (2, 2);
         when 3 => V.item := C4_Of (2, 1); V.item2 := C4_Of (3, 2);   --  two CHOICEs that disagree
         when others => Ok := False;
      end case;
   end Set_S8;
   procedure Set_F8 (V : in out F8; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      V.z := 7;
      case C is
         when 1 => V.Exist.item := 0;
         when 2 => V.Exist.item := 1; V.item := C4_Of (4, 9);
         when 3 => V.Exist.item := 1; V.item := C4_Of (1, 9);
         when others => Ok := False;
      end case;
   end Set_F8;
   procedure Set_P16 (V : in out P16; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.pp.item := (kind => n300_PRESENT, n300 => 3);
         when 2 => V.pp.item := (kind => f5_PRESENT, f5 => 4);
         when others => Ok := False;
      end case;
   end Set_P16;
   function C5_Of (C : Integer) return ACN_WIRE_051.C5 is
     (if C = 1 then (kind => e1_PRESENT, e1 => 3) else (kind => e2_PRESENT, e2 => 4));
   procedure Set_D5 (V : in out D5; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 2;
      if Ok then V.item := C5_Of (C); V.z := (if C = 1 then 5 else 1); end if;
   end Set_D5;
   procedure Set_P5 (V : in out P5; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 2;
      if Ok then V.pp.item := C5_Of (C); V.z := (if C = 1 then 5 else 1); end if;
   end Set_P5;
   procedure Set_SO (V : in out SO; C : Integer; Ok : out Boolean) is
   begin
      Ok := C = 1;
      if Ok then V.p.c1 := (kind => eo_PRESENT, eo => 1); V.p.c2 := (kind => eo_PRESENT, eo => 2); end if;
   end Set_SO;
   function CP_Of (C : Integer) return ACN_WIRE_051.CP is
     (if C = 1 then (kind => pa_PRESENT, pa => 5) else (kind => pb_PRESENT, pb => 6));
   procedure Set_SP (V : in out SP; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 2;
      if Ok then V.ch := CP_Of (C); end if;
   end Set_SP;
   procedure Set_S10 (V : in out S10; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 2;
      if Ok then V.w.ch := CP_Of (C); end if;
   end Set_S10;
   procedure Set_SM (V : in out SM; C : Integer; Ok : out Boolean) is
   begin
      Ok := C in 1 .. 2;
      if Ok then V.ch := CP_Of (C); end if;
   end Set_SM;
   procedure Set_SB (V : in out SB; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.ch := (kind => ba_PRESENT, ba => 7);
         when 2 => V.ch := (kind => bb_PRESENT, bb => 8);
         when others => Ok := False;
      end case;
   end Set_SB;
   procedure Set_S12 (V : in out S12; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.Exist.ch := 0;
         when 2 => V.Exist.ch := 1; V.ch := (kind => qa_PRESENT, qa => 5);
         when 3 => V.Exist.ch := 1; V.ch := (kind => qb_PRESENT, qb => 6);
         when others => Ok := False;
      end case;
   end Set_S12;
   procedure Set_S13 (V : in out S13; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.ch := (kind => ra_PRESENT, ra => 5);
         when 2 => V.ch := (kind => rb_PRESENT, rb => 6);
         when others => Ok := False;
      end case;
   end Set_S13;
   procedure Set_NC (V : in out NC; C : Integer; Ok : out Boolean) is
   begin
      Ok := C = 1;
      if Ok then V.c.a := 16#41#; V.z := 2; end if;
   end Set_NC;
   procedure Set_NB (V : in out NB; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.data.Length := 2; V.data.Data (1) := 16#41#; V.data.Data (2) := 16#42#;
         when 2 => V.data.Length := 20; V.data.Data := (others => 16#5A#);
         when others => Ok := False;
      end case;
   end Set_NB;
   procedure Set_T9 (V : in out T9; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.a := 7; V.b := 1;
         when 2 => V.a := 0; V.b := 2;
         when 3 => V.a := 9; V.b := 3;
         when others => Ok := False;
      end case;
   end Set_T9;
   procedure Set_TN (V : in out TN; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.a := 4294967295; V.b := 1;
         when 2 => V.a := 12; V.b := 3;
         when others => Ok := False;
      end case;
   end Set_TN;
   procedure Set_TM (V : in out TM; C : Integer; Ok : out Boolean) is
   begin
      Ok := True;
      case C is
         when 1 => V.a := 15; V.b := 5;
         when 2 => V.a := 1000; V.b := 6;
         when others => Ok := False;
      end case;
   end Set_TM;

   generic
      type TT is private;
      Name : String;
      Req_Bytes : Natural;
      with function Init return TT;
      with procedure Enc (V : TT; S : in out Stream; R : out ASN1_RESULT);
      with procedure Dec (V : in out TT; S : in out Stream; R : out ASN1_RESULT);
      with function Valid (V : TT) return ASN1_RESULT;
      with function Show (V : TT) return String;
      with procedure Set (V : in out TT; C : Integer; Ok : out Boolean);
   package Codec is
      procedure Decode (Label : String; B : Bytes);
      procedure Encode (C : Integer);
   end Codec;

   package body Codec is
      procedure Decode (Label : String; B : Bytes) is
         S : Stream := adaasn1rtl.encoding.BitStream_init (Req_Bytes + 16);
         D : TT := Init;
         R : ASN1_RESULT;
      begin
         S.Buffer := (others => 0);
         for I in B'Range loop
            S.Buffer (S.Buffer'First + (I - B'First)) := B (I);
         end loop;
         Dec (D, S, R);
         if R.Success then
            R := Valid (D);
         end if;
         if R.Success then
            Put_Line ("D " & Name & " " & Label & " 1 " & Img (Long_Long_Integer (S.Current_Bit_Pos)) & " " & Show (D));
         else
            Put_Line ("D " & Name & " " & Label & " 0 " & CName (R.ErrorCode) & " "
                      & Img (Long_Long_Integer (S.Current_Bit_Pos)));
         end if;
      exception
         when others =>
            Put_Line ("D " & Name & " " & Label & " FAILED exception");
      end Decode;

      procedure Encode (C : Integer) is
         S : Stream := adaasn1rtl.encoding.BitStream_init (Req_Bytes + 16);
         V : TT := Init;
         R : ASN1_RESULT;
         Ok : Boolean;
      begin
         Set (V, C, Ok);
         if not Ok then
            Put_Line ("FAILED bad case " & Name & Integer'Image (C));
            return;
         end if;
         Enc (V, S, R);
         if R.Success then
            Put_Line ("E " & Name & " " & Img (Long_Long_Integer (C)) & " " & Hex (S));
         else
            Put_Line ("E " & Name & " " & Img (Long_Long_Integer (C)) & " FAILED");
         end if;
      exception
         when others =>
            Put_Line ("E " & Name & " " & Img (Long_Long_Integer (C)) & " FAILED exception");
      end Encode;
   end Codec;

   package K_D8 is new Codec (D8, "D8", D8_REQUIRED_BYTES_FOR_ACN_ENCODING, D8_Init, D8_ACN_Encode_aux,
                              D8_ACN_Decode_aux, D8_IsConstraintValid, Show_D8, Set_D8);
   package K_P8 is new Codec (P8, "P8", P8_REQUIRED_BYTES_FOR_ACN_ENCODING, P8_Init, P8_ACN_Encode_aux,
                              P8_ACN_Decode_aux, P8_IsConstraintValid, Show_P8, Set_P8);
   package K_S8 is new Codec (S8, "S8", S8_REQUIRED_BYTES_FOR_ACN_ENCODING, S8_Init, S8_ACN_Encode_aux,
                              S8_ACN_Decode_aux, S8_IsConstraintValid, Show_S8, Set_S8);
   package K_F8 is new Codec (F8, "F8", F8_REQUIRED_BYTES_FOR_ACN_ENCODING, F8_Init, F8_ACN_Encode_aux,
                              F8_ACN_Decode_aux, F8_IsConstraintValid, Show_F8, Set_F8);
   package K_P16 is new Codec (P16, "P16", P16_REQUIRED_BYTES_FOR_ACN_ENCODING, P16_Init, P16_ACN_Encode_aux,
                               P16_ACN_Decode_aux, P16_IsConstraintValid, Show_P16, Set_P16);
   package K_D5 is new Codec (D5, "D5", D5_REQUIRED_BYTES_FOR_ACN_ENCODING, D5_Init, D5_ACN_Encode_aux,
                              D5_ACN_Decode_aux, D5_IsConstraintValid, Show_D5, Set_D5);
   package K_P5 is new Codec (P5, "P5", P5_REQUIRED_BYTES_FOR_ACN_ENCODING, P5_Init, P5_ACN_Encode_aux,
                              P5_ACN_Decode_aux, P5_IsConstraintValid, Show_P5, Set_P5);
   package K_SO is new Codec (SO, "SO", SO_REQUIRED_BYTES_FOR_ACN_ENCODING, SO_Init, SO_ACN_Encode_aux,
                              SO_ACN_Decode_aux, SO_IsConstraintValid, Show_SO, Set_SO);
   package K_SP is new Codec (SP, "SP", SP_REQUIRED_BYTES_FOR_ACN_ENCODING, SP_Init, SP_ACN_Encode_aux,
                              SP_ACN_Decode_aux, SP_IsConstraintValid, Show_SP, Set_SP);
   package K_S10 is new Codec (S10, "S10", S10_REQUIRED_BYTES_FOR_ACN_ENCODING, S10_Init, S10_ACN_Encode_aux,
                               S10_ACN_Decode_aux, S10_IsConstraintValid, Show_S10, Set_S10);
   package K_SM is new Codec (SM, "SM", SM_REQUIRED_BYTES_FOR_ACN_ENCODING, SM_Init, SM_ACN_Encode_aux,
                              SM_ACN_Decode_aux, SM_IsConstraintValid, Show_SM, Set_SM);
   package K_SB is new Codec (SB, "SB", SB_REQUIRED_BYTES_FOR_ACN_ENCODING, SB_Init, SB_ACN_Encode_aux,
                              SB_ACN_Decode_aux, SB_IsConstraintValid, Show_SB, Set_SB);
   package K_S12 is new Codec (S12, "S12", S12_REQUIRED_BYTES_FOR_ACN_ENCODING, S12_Init, S12_ACN_Encode_aux,
                               S12_ACN_Decode_aux, S12_IsConstraintValid, Show_S12, Set_S12);
   package K_S13 is new Codec (S13, "S13", S13_REQUIRED_BYTES_FOR_ACN_ENCODING, S13_Init, S13_ACN_Encode_aux,
                               S13_ACN_Decode_aux, S13_IsConstraintValid, Show_S13, Set_S13);
   package K_NC is new Codec (NC, "NC", NC_REQUIRED_BYTES_FOR_ACN_ENCODING, NC_Init, NC_ACN_Encode_aux,
                              NC_ACN_Decode_aux, NC_IsConstraintValid, Show_NC, Set_NC);
   package K_NB is new Codec (NB, "NB", NB_REQUIRED_BYTES_FOR_ACN_ENCODING, NB_Init, NB_ACN_Encode_aux,
                              NB_ACN_Decode_aux, NB_IsConstraintValid, Show_NB, Set_NB);
   package K_T9 is new Codec (T9, "T9", T9_REQUIRED_BYTES_FOR_ACN_ENCODING, T9_Init, T9_ACN_Encode_aux,
                              T9_ACN_Decode_aux, T9_IsConstraintValid, Show_T9, Set_T9);
   package K_TN is new Codec (TN, "TN", TN_REQUIRED_BYTES_FOR_ACN_ENCODING, TN_Init, TN_ACN_Encode_aux,
                              TN_ACN_Decode_aux, TN_IsConstraintValid, Show_TN, Set_TN);
   package K_TM is new Codec (TM, "TM", TM_REQUIRED_BYTES_FOR_ACN_ENCODING, TM_Init, TM_ACN_Encode_aux,
                              TM_ACN_Decode_aux, TM_IsConstraintValid, Show_TM, Set_TM);

   --  the next blank-separated word of Line from P
   procedure Word (Line : String; P : in out Positive; First, Last : out Natural) is
   begin
      while P <= Line'Last and then Line (P) = ' ' loop
         P := P + 1;
      end loop;
      First := P;
      while P <= Line'Last and then Line (P) /= ' ' loop
         P := P + 1;
      end loop;
      Last := P - 1;
   end Word;

   function Hex_Bytes (H : String) return Bytes is
      R : Bytes (1 .. H'Length / 2);
   begin
      for I in R'Range loop
         R (I) := Asn1Byte'Value ("16#" & H (H'First + 2 * (I - 1) .. H'First + 2 * I - 1) & "#");
      end loop;
      return R;
   end Hex_Bytes;

begin
   while not End_Of_File loop
      declare
         Line : constant String := Get_Line;
         P : Positive := Line'First;
         K1, K2, T1, T2, L1, L2, H1, H2 : Natural;
      begin
         Word (Line, P, K1, K2);
         Word (Line, P, T1, T2);
         Word (Line, P, L1, L2);
         Word (Line, P, H1, H2);
         declare
            Kind : constant String := Line (K1 .. K2);
            T : constant String := Line (T1 .. T2);
            L : constant String := Line (L1 .. L2);
            H : constant String := Line (H1 .. H2);
            procedure Run (Dec : not null access procedure (Label : String; B : Bytes);
                           Enc : not null access procedure (C : Integer)) is
            begin
               if Kind = "D" then
                  Dec (L, Hex_Bytes (H));
               else
                  Enc (Integer'Value (L));
               end if;
            end Run;
         begin
            if T = "D8" then Run (K_D8.Decode'Access, K_D8.Encode'Access);
            elsif T = "P8" then Run (K_P8.Decode'Access, K_P8.Encode'Access);
            elsif T = "S8" then Run (K_S8.Decode'Access, K_S8.Encode'Access);
            elsif T = "F8" then Run (K_F8.Decode'Access, K_F8.Encode'Access);
            elsif T = "P16" then Run (K_P16.Decode'Access, K_P16.Encode'Access);
            elsif T = "D5" then Run (K_D5.Decode'Access, K_D5.Encode'Access);
            elsif T = "P5" then Run (K_P5.Decode'Access, K_P5.Encode'Access);
            elsif T = "SO" then Run (K_SO.Decode'Access, K_SO.Encode'Access);
            elsif T = "SP" then Run (K_SP.Decode'Access, K_SP.Encode'Access);
            elsif T = "S10" then Run (K_S10.Decode'Access, K_S10.Encode'Access);
            elsif T = "SB" then Run (K_SB.Decode'Access, K_SB.Encode'Access);
            elsif T = "SM" then Run (K_SM.Decode'Access, K_SM.Encode'Access);
            elsif T = "S12" then Run (K_S12.Decode'Access, K_S12.Encode'Access);
            elsif T = "S13" then Run (K_S13.Decode'Access, K_S13.Encode'Access);
            elsif T = "NC" then Run (K_NC.Decode'Access, K_NC.Encode'Access);
            elsif T = "NB" then Run (K_NB.Decode'Access, K_NB.Encode'Access);
            elsif T = "T9" then Run (K_T9.Decode'Access, K_T9.Encode'Access);
            elsif T = "TN" then Run (K_TN.Decode'Access, K_TN.Encode'Access);
            elsif T = "TM" then Run (K_TM.Decode'Access, K_TM.Encode'Access);
            else Put_Line ("FAILED unknown type: " & Line);
            end if;
         end;
      end;
   end loop;
end Wire_Test;

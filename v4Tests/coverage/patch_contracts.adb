with Ada.Assertions;
with Ada.Text_IO;
with adaasn1rtl;
with adaasn1rtl.encoding;
with adaasn1rtl.encoding.acn;

procedure Patch_Contracts is
   use adaasn1rtl;
   use adaasn1rtl.encoding;
   use adaasn1rtl.encoding.acn;
   use type Asn1UInt;

   type Init_Proc is access procedure
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef);
   type Patch_Proc is access procedure
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT);

   procedure Check (Condition : Boolean; Message : String);
   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         raise Program_Error with Message;
      end if;
   end Check;

   procedure Check_Patch
     (Initialize : Init_Proc; Patch : Patch_Proc;
      Value : Asn1UInt; Width : Positive; Expected : OctetBuffer);
   procedure Check_Patch
     (Initialize : Init_Proc; Patch : Patch_Proc;
      Value : Asn1UInt; Width : Positive; Expected : OctetBuffer)
   is
      Bs : Bitstream := BitStream_init (Expected'Length);
      Det : AcnInsertedFieldRef;
      Result : ASN1_RESULT;
      Rejected : Boolean := False;
   begin
      --  A ref whose field is not in the stream (no InitDet ran: the
      --  component holding the field is absent) is patched by nothing:
      --  the patch succeeds and writes no bit (q/issues.md Issue 107).
      Bs.Buffer := (others => 165);
      Bs.Current_Bit_Pos := Bs.Size_In_Bytes * 8;
      Patch (Value, Bs, Det, Result);
      Check (Result.Success and then Result.ErrorCode = 0
        and then not Det.Is_Set and then not Det.In_Stream
        and then Bs.Buffer = (Bs.Buffer'Range => 165)
        and then Bs.Current_Bit_Pos = Bs.Size_In_Bytes * 8,
        "patch of a never-reserved ref");

      --  The slot lies between sentinel bytes. Initialization/patching of
      --  a partial byte must preserve the other bits in that byte as well.
      Bs.Buffer := (others => 165);
      Bs.Current_Bit_Pos := 8;
      Initialize (Bs, Det);
      Check (Bs.Current_Bit_Pos = 8 + Width, "reserved slot length");
      Bs.Current_Bit_Pos := Bs.Size_In_Bytes * 8;
      Patch (Value, Bs, Det, Result);
      Check (Result.Success and then Det.Is_Set, "patch at end cursor");
      Check (Bs.Buffer = Expected, "patched wire bytes and sentinels");
      Check (Bs.Current_Bit_Pos = Bs.Size_In_Bytes * 8 and then
        Det.Pos.Bit_Pos = 8, "patch must restore end cursor");
      Patch (Value, Bs, Det, Result);
      Check (Result.Success, "same determinant value twice");
      Patch (0, Bs, Det, Result);
      Check (not Result.Success and then
        Result.ErrorCode = ERR_ACN_DET_CONSISTENCY_MISMATCH,
        "different determinant value must be rejected");
      Check (Bs.Buffer = Expected and then
        Bs.Current_Bit_Pos = Bs.Size_In_Bytes * 8, "repeat patch unchanged");

      Det.Is_Set := False;
      Det.Pos.Bit_Pos := Bs.Size_In_Bytes * 8;
      begin
         Patch (Value, Bs, Det, Result);
      exception
         when Ada.Assertions.Assertion_Error => Rejected := True;
      end;
      Check (Rejected and then Bs.Buffer = Expected, "invalid slot bound");
      Rejected := False;
      Det.Pos.Bit_Pos := 8;
      Bs.Current_Bit_Pos := Bs.Size_In_Bytes * 8 + 1;
      begin
         Patch (Value, Bs, Det, Result);
      exception
         when Ada.Assertions.Assertion_Error => Rejected := True;
      end;
      Check (Rejected and then Bs.Buffer = Expected, "invalid saved cursor");
   end Check_Patch;

   procedure Init_Unsigned
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef);
   procedure Init_Unsigned
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef) is
   begin
      Acn_InitDet_ConstSize (Bs, Det, 5);
   end Init_Unsigned;

   procedure Patch_Unsigned
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT);
   procedure Patch_Unsigned
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT) is
   begin
      Acn_PatchDet_ConstSize (V, Bs, Det, 5, Result);
   end Patch_Unsigned;

   procedure Init_Signed
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef);
   procedure Init_Signed
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef) is
   begin
      Acn_InitDet_TwosComplement_ConstSize (Bs, Det, 5);
   end Init_Signed;

   procedure Patch_Signed
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT);
   procedure Patch_Signed
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT) is
   begin
      Acn_PatchDet_TwosComplement_ConstSize (V, Bs, Det, 5, Result);
   end Patch_Signed;

   procedure Init_String
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef);
   procedure Init_String
     (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef) is
   begin
      Acn_InitDet_IA5String_FixSize (Bs, Det, 1);
   end Init_String;

   procedure Patch_String
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT);
   procedure Patch_String
     (V : Asn1UInt; Bs : in out Bitstream;
      Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT) is
      Text : constant String (1 .. 1) :=
        (1 => Character'Val (Integer (V)));
   begin
      Acn_PatchDet_IA5String_FixSize (Text, Bs, 1, Det, Result);
   end Patch_String;

   --  The encodings patched by the field's own encoder (cycle dp1, Issue 470);
   --  Acn_InitDet_Bits reserves their bits.
   generic
      Width : Positive;
      with procedure Patch_Slot
        (V : Asn1UInt; Bs : in out Bitstream;
         Det : in out AcnInsertedFieldRef; NBits : Integer;
         Result : out ASN1_RESULT);
   package Own_Encoder is
      procedure Init (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef);
      procedure Patch
        (V : Asn1UInt; Bs : in out Bitstream;
         Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT);
   end Own_Encoder;
   package body Own_Encoder is
      procedure Init (Bs : in out Bitstream; Det : in out AcnInsertedFieldRef)
      is
      begin
         Acn_InitDet_Bits (Bs, Det, Width);
      end Init;
      procedure Patch
        (V : Asn1UInt; Bs : in out Bitstream;
         Det : in out AcnInsertedFieldRef; Result : out ASN1_RESULT) is
      begin
         Patch_Slot (V, Bs, Det, Width, Result);
      end Patch;
   end Own_Encoder;
   package BCD is new Own_Encoder (12, Acn_PatchDet_BCD_ConstSize);
   package UInt_ASCII is new Own_Encoder (16, Acn_PatchDet_UInt_ASCII_ConstSize);
   package Int_ASCII is new Own_Encoder (24, Acn_PatchDet_Int_ASCII_ConstSize);
   package LE_16 is new Own_Encoder (16, Acn_PatchDet_TwosComplement_LE);
   package LE_32 is new Own_Encoder (32, Acn_PatchDet_TwosComplement_LE);
   package LE_64 is new Own_Encoder (64, Acn_PatchDet_TwosComplement_LE);
begin
   Check_Patch (Acn_InitDet_U8'Access, Acn_PatchDet_U8'Access,
                16#12#, 8, (165, 16#12#, 165));
   Check_Patch (Acn_InitDet_U16_BE'Access, Acn_PatchDet_U16_BE'Access,
                16#1234#, 16, (165, 16#12#, 16#34#, 165));
   Check_Patch (Acn_InitDet_U16_LE'Access, Acn_PatchDet_U16_LE'Access,
                16#1234#, 16, (165, 16#34#, 16#12#, 165));
   Check_Patch (Acn_InitDet_U32_BE'Access, Acn_PatchDet_U32_BE'Access,
                16#12345678#, 32,
                (165, 16#12#, 16#34#, 16#56#, 16#78#, 165));
   Check_Patch (Acn_InitDet_U32_LE'Access, Acn_PatchDet_U32_LE'Access,
                16#12345678#, 32,
                (165, 16#78#, 16#56#, 16#34#, 16#12#, 165));
   Check_Patch (Acn_InitDet_U64_BE'Access, Acn_PatchDet_U64_BE'Access,
                16#0123456789ABCDEF#, 64,
                (165, 1, 16#23#, 16#45#, 16#67#,
                 16#89#, 16#AB#, 16#CD#, 16#EF#, 165));
   Check_Patch (Acn_InitDet_U64_LE'Access, Acn_PatchDet_U64_LE'Access,
                16#0123456789ABCDEF#, 64,
                (165, 16#EF#, 16#CD#, 16#AB#, 16#89#,
                 16#67#, 16#45#, 16#23#, 1, 165));
   Check_Patch (Acn_InitDet_I8'Access, Acn_PatchDet_I8'Access,
                Asn1UInt'Last - 1, 8, (165, 254, 165));
   Check_Patch (Acn_InitDet_I16_BE'Access, Acn_PatchDet_I16_BE'Access,
                Asn1UInt'Last - 1, 16, (165, 255, 254, 165));
   Check_Patch (Acn_InitDet_I32_BE'Access, Acn_PatchDet_I32_BE'Access,
                Asn1UInt'Last - 1, 32, (165, 255, 255, 255, 254, 165));
   Check_Patch (Acn_InitDet_I64_BE'Access, Acn_PatchDet_I64_BE'Access,
                Asn1UInt'Last - 1, 64,
                (165, 255, 255, 255, 255, 255, 255, 255, 254, 165));
   Check_Patch (Acn_InitDet_BOOL1'Access, Acn_PatchDet_BOOL1'Access,
                1, 1, (165, 165, 165));
   Check_Patch (Init_Unsigned'Access, Patch_Unsigned'Access,
                21, 5, (165, 16#AD#, 165));
   Check_Patch (Init_Signed'Access, Patch_Signed'Access,
                Asn1UInt'Last - 2, 5, (165, 16#ED#, 165));
   Check_Patch (Init_String'Access, Patch_String'Access,
                65, 7, (165, 16#83#, 165));
   Check_Patch (BCD.Init'Access, BCD.Patch'Access,
                427, 12, (165, 16#42#, 16#75#, 165));
   Check_Patch (UInt_ASCII.Init'Access, UInt_ASCII.Patch'Access,
                42, 16, (165, 16#34#, 16#32#, 165));
   Check_Patch (Int_ASCII.Init'Access, Int_ASCII.Patch'Access,
                Asn1UInt'Last - 41, 24, (165, 16#2D#, 16#34#, 16#32#, 165));
   Check_Patch (LE_16.Init'Access, LE_16.Patch'Access,
                Asn1UInt'Last - 299, 16, (165, 16#D4#, 16#FE#, 165));
   Check_Patch (LE_32.Init'Access, LE_32.Patch'Access,
                Asn1UInt'Last - 69999, 32,
                (165, 16#90#, 16#EE#, 16#FE#, 16#FF#, 165));
   Check_Patch (LE_64.Init'Access, LE_64.Patch'Access,
                Asn1UInt'Last - 69999, 64,
                (165, 16#90#, 16#EE#, 16#FE#, 16#FF#,
                 16#FF#, 16#FF#, 16#FF#, 16#FF#, 165));
   Ada.Text_IO.Put_Line ("21 patch contracts: bytes, cursor, guards OK");
end Patch_Contracts;

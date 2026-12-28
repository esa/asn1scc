with Ada.Unchecked_Conversion;

package body adaasn1rtl.encoding.acn with
   Spark_Mode
is

   --  ============================================================
   --  ACN Deferred Patching — bodies
   --  ============================================================

   procedure Acn_BitStream_SetPos
     (bs : in out Bitstream; p : AcnBitStreamPos)
   is
   begin
      bs.Current_Bit_Pos := p.Bit_Pos;
   end Acn_BitStream_SetPos;

   procedure Acn_InitDet_U8
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_8 (bs, 0);
   end Acn_InitDet_U8;

   procedure Acn_PatchDet_U8
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_8 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U8;

   --  --- Batch A: U16/U32/U64 big-endian and little-endian pairs ---

   procedure Acn_InitDet_U16_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16 (bs, 0);
   end Acn_InitDet_U16_BE;

   procedure Acn_PatchDet_U16_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U16_BE;

   procedure Acn_InitDet_U32_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32 (bs, 0);
   end Acn_InitDet_U32_BE;

   procedure Acn_PatchDet_U32_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U32_BE;

   procedure Acn_InitDet_U64_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64 (bs, 0);
   end Acn_InitDet_U64_BE;

   procedure Acn_PatchDet_U64_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U64_BE;

   procedure Acn_InitDet_U16_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16 (bs, 0);
   end Acn_InitDet_U16_LE;

   procedure Acn_PatchDet_U16_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U16_LE;

   procedure Acn_InitDet_U32_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32 (bs, 0);
   end Acn_InitDet_U32_LE;

   procedure Acn_PatchDet_U32_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U32_LE;

   procedure Acn_InitDet_U64_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64 (bs, 0);
   end Acn_InitDet_U64_LE;

   procedure Acn_PatchDet_U64_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64 (bs, V);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_U64_LE;

   --  --- Batch B: signed two's complement big-endian pairs ---

   procedure Acn_InitDet_I8
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_TwosComplement_ConstSize_8 (bs, 0);
   end Acn_InitDet_I8;

   procedure Acn_PatchDet_I8
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_TwosComplement_ConstSize_8 (bs, To_Int (V));
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_I8;

   procedure Acn_InitDet_I16_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16 (bs, 0);
   end Acn_InitDet_I16_BE;

   procedure Acn_PatchDet_I16_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16 (bs, To_Int (V));
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_I16_BE;

   procedure Acn_InitDet_I32_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32 (bs, 0);
   end Acn_InitDet_I32_BE;

   procedure Acn_PatchDet_I32_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32 (bs, To_Int (V));
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_I32_BE;

   procedure Acn_InitDet_I64_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64 (bs, 0);
   end Acn_InitDet_I64_BE;

   procedure Acn_PatchDet_I64_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64 (bs, To_Int (V));
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_I64_BE;

   --  --- Batch C: BOOL1 single-bit pair ---

   procedure Acn_InitDet_BOOL1
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      BitStream_AppendBit (bs, 0);
   end Acn_InitDet_BOOL1;

   procedure Acn_PatchDet_BOOL1
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         BitStream_AppendBit (bs, (if V = 0 then 0 else 1));
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_BOOL1;

   --  --- Batch D: parametric ConstSize and TwosComplement_ConstSize pairs ---

   procedure Acn_InitDet_ConstSize
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      for i in 0 .. nBits - 1 loop
         pragma Loop_Invariant
           (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
            and then bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + i);
         BitStream_AppendBit (bs, 0);
      end loop;
   end Acn_InitDet_ConstSize;

   procedure Acn_PatchDet_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         for i in 0 .. nBits - 1 loop
            pragma Loop_Invariant
              (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
               and then bs.Current_Bit_Pos =
                 bs.Current_Bit_Pos'Loop_Entry + i
               and then bs.Current_Bit_Pos'Loop_Entry = det.Pos.Bit_Pos);
            BitStream_AppendBit
              (bs, BIT (Shift_Right (V, nBits - 1 - i) and 1));
         end loop;
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_ConstSize;

   procedure Acn_InitDet_TwosComplement_ConstSize
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      for i in 0 .. nBits - 1 loop
         pragma Loop_Invariant
           (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
            and then bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + i);
         BitStream_AppendBit (bs, 0);
      end loop;
   end Acn_InitDet_TwosComplement_ConstSize;

   procedure Acn_PatchDet_TwosComplement_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         for i in 0 .. nBits - 1 loop
            pragma Loop_Invariant
              (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
               and then bs.Current_Bit_Pos =
                 bs.Current_Bit_Pos'Loop_Entry + i
               and then bs.Current_Bit_Pos'Loop_Entry = det.Pos.Bit_Pos);
            BitStream_AppendBit
              (bs, BIT (Shift_Right (V, nBits - 1 - i) and 1));
         end loop;
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_TwosComplement_ConstSize;

   --  --- Batch E: IA5String_FixSize (7 bits per char) ---

   procedure Acn_InitDet_IA5String_FixSize
     (bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nChars :        Natural)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      --  det.Str_Value is irrelevant while Is_Set = False; PatchDet sets it.
      for i in 0 .. nChars * 7 - 1 loop
         pragma Loop_Invariant
           (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
            and then bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + i);
         BitStream_AppendBit (bs, 0);
      end loop;
   end Acn_InitDet_IA5String_FixSize;

   procedure Acn_PatchDet_IA5String_FixSize
     (strVal :        String;
      bs     : in out Bitstream;
      nChars :        Natural;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         for i in 0 .. nChars - 1 loop
            pragma Loop_Invariant
              (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
               and then bs.Current_Bit_Pos =
                 bs.Current_Bit_Pos'Loop_Entry + i * 7
               and then bs.Current_Bit_Pos'Loop_Entry = det.Pos.Bit_Pos);
            declare
               Ch : constant Asn1Byte :=
                 Character'Pos (strVal (strVal'First + i));
            begin
               for b in reverse 0 .. 6 loop
                  pragma Loop_Invariant
                    (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
                     and then bs.Current_Bit_Pos =
                       bs.Current_Bit_Pos'Loop_Entry + (6 - b));
                  BitStream_AppendBit
                    (bs, BIT (Shift_Right (Asn1UInt (Ch), b) and 1));
               end loop;
            end;
         end loop;
         Acn_BitStream_SetPos (bs, Cur);
         det.Str_Value := (others => NUL);
         for i in 1 .. nChars loop
            pragma Loop_Invariant
              (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
               and then bs.Current_Bit_Pos =
                 bs.Current_Bit_Pos'Loop_Entry);
            det.Str_Value (i) := strVal (strVal'First + i - 1);
         end loop;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Str_Value (1 .. nChars) /=
            strVal (strVal'First .. strVal'First + nChars - 1)
      then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_IA5String_FixSize;

   --  --- Batch F (Issue 306): encoding computed by the generated code ---

   procedure Acn_InitDet_Bits
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer)
   is
   begin
      det.Pos    := Acn_BitStream_GetPos (bs);
      det.Is_Set := False;
      det.In_Stream := True;
      det.Value  := 0;
      for i in 0 .. nBits - 1 loop
         pragma Loop_Invariant
           (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
            and then bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + i);
         BitStream_AppendBit (bs, 0);
      end loop;
   end Acn_InitDet_Bits;

   procedure Acn_PatchDet_Bits
     (tag      :        Asn1UInt;
      encTable :        OctetBuffer;
      nBits    :        Integer;
      bs       : in out Bitstream;
      det      : in out AcnInsertedFieldRef;
      result   :    out ASN1_RESULT)
   is
      NBytes : constant Natural := (nBits + 7) / 8;
      Base   : Natural;
      Cur    : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Is_Set then
         if det.Value /= tag then
            result :=
              ASN1_RESULT'(Success   => False,
                           ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
         else
            result := ASN1_RESULT'(Success => True, ErrorCode => 0);
         end if;
      else
         Base := Natural (tag) * NBytes;
         pragma Assert (Base + NBytes <= encTable'Length);
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         for i in 0 .. nBits - 1 loop
            pragma Loop_Invariant
              (bs.Size_In_Bytes = bs.Size_In_Bytes'Loop_Entry
               and then bs.Current_Bit_Pos =
                 bs.Current_Bit_Pos'Loop_Entry + i
               and then bs.Current_Bit_Pos'Loop_Entry = det.Pos.Bit_Pos);
            pragma Assert (i / 8 < NBytes);
            BitStream_AppendBit
              (bs, BIT (Shift_Right (Asn1UInt (encTable (Base + i / 8)),
                                     7 - i mod 8) and 1));
         end loop;
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := tag;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_Bits;

   --  --- Batch G (Issue 470): the field's own encoder writes the slot ---

   procedure Acn_PatchDet_BCD_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_BCD_ConstSize (bs, V, nBits / 4);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_BCD_ConstSize;

   procedure Acn_PatchDet_UInt_ASCII_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_UInt_ASCII_ConstSize (bs, V, nBits / 8);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_UInt_ASCII_ConstSize;

   procedure Acn_PatchDet_Int_ASCII_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         Acn_Enc_Int_ASCII_ConstSize (bs, To_Int (V), nBits / 8);
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_Int_ASCII_ConstSize;

   procedure Acn_PatchDet_TwosComplement_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT)
   is
      Cur : AcnBitStreamPos;
   begin
      if not det.In_Stream then
         --  the component holding the field is absent: not in the stream
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif not det.Is_Set then
         Cur := Acn_BitStream_GetPos (bs);
         Acn_BitStream_SetPos (bs, det.Pos);
         case nBits is
            when 16 =>
               Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16
                 (bs, To_Int (V));
            when 32 =>
               Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32
                 (bs, To_Int (V));
            when 64 =>
               Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64
                 (bs, To_Int (V));
            when others =>
               null;
         end case;
         Acn_BitStream_SetPos (bs, Cur);
         det.Value  := V;
         det.Is_Set := True;
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      elsif det.Value /= V then
         result := ASN1_RESULT'(Success   => False,
                                ErrorCode => ERR_ACN_DET_CONSISTENCY_MISMATCH);
      else
         result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      end if;
   end Acn_PatchDet_TwosComplement_LE;

   --  ============================================================
   --  Original ACN encoder/decoder bodies follow.
   --  ============================================================

   procedure Acn_Enc_Int_PositiveInteger_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; sizeInBits : Integer)
   is
   begin
      BitStream_Encode_Non_Negative_Integer (bs, IntVal, sizeInBits);
   end Acn_Enc_Int_PositiveInteger_ConstSize;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_8
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      BitStream_AppendByte (bs, Asn1Byte (IntVal), False);
   end Acn_Enc_Int_PositiveInteger_ConstSize_8;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Enc_UInt (bs, IntVal, 2);
   end Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Enc_UInt (bs, IntVal, 4);
   end Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      pragma Warnings (Off, "loop range is null, loop will not execute");
      pragma Warnings (Off, "this statement is never reached");
      pragma Warnings (Off, "statement has no effect");

      for i in 1 .. 8 - Asn1UInt'Size / 8 loop
         BitStream_AppendByte (bs, 0, False);
      end loop;
      pragma Warnings (On, "loop range is null, loop will not execute");
      pragma Warnings (On, "this statement is never reached");
      pragma Warnings (On, "statement has no effect");

      Enc_UInt (bs, IntVal, Asn1UInt'Size / 8);
   end Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
     (bs : in out Bitstream; IntVal : Asn1UInt; total_bytes : Integer) with
      Depends => (bs => (bs, IntVal, total_bytes)),
      Pre     => total_bytes >= 0 and then total_bytes <= Asn1UInt'Size / 8
      and then bs.Current_Bit_Pos < Natural'Last - total_bytes * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - total_bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + total_bytes * 8;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
     (bs : in out Bitstream; IntVal : Asn1UInt; total_bytes : Integer)
   is
      byteValue : Asn1Byte;
      tmp       : Asn1UInt := IntVal;
   begin
      for i in 1 .. total_bytes loop
         byteValue := Asn1Byte (tmp mod 256);
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, byteValue, False);
         tmp := tmp / 256;
      end loop;
   end Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N (bs, IntVal, 2);
   end Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N (bs, IntVal, 4);
   end Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, IntVal, Asn1UInt'Size / 8);
      pragma Warnings (Off, "loop range is null, loop will not execute");
      pragma Warnings (Off, "this statement is never reached");
      pragma Warnings (Off, "statement has no effect");
      for i in 1 .. 8 - Asn1UInt'Size / 8 loop
         BitStream_AppendByte (bs, 0, False);
      end loop;
      pragma Warnings (On, "loop range is null, loop will not execute");
      pragma Warnings (On, "this statement is never reached");
      pragma Warnings (On, "statement has no effect");

   end Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64;

   procedure Acn_Enc_Int_PositiveInteger_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
   begin
      Enc_SemiConstraintPosWholeNumber (bs, IntVal, 0);
   end Acn_Enc_Int_PositiveInteger_VarSize_LengthEmbedded;

   procedure Acn_Enc_Int_TwosComplement_ConstSize
     (bs : in out Bitstream; IntVal : Asn1Int; sizeInBits : Natural)
   is
   begin
      BitStream_Encode_Non_Negative_Integer (bs, To_UInt (IntVal), sizeInBits);
   end Acn_Enc_Int_TwosComplement_ConstSize;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_8
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      BitStream_AppendByte (bs, Asn1Byte (To_UInt (IntVal) and 16#FF#), False);
   end Acn_Enc_Int_TwosComplement_ConstSize_8;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Enc_UInt (bs, To_UInt (IntVal), 2);
   end Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Enc_UInt (bs, To_UInt (IntVal), 4);
   end Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      pragma Warnings (Off, "loop range is null, loop will not execute");
      pragma Warnings (Off, "this statement is never reached");
      pragma Warnings (Off, "statement has no effect");
      for i in 1 .. 8 - Asn1UInt'Size / 8 loop
         BitStream_AppendByte (bs, (if IntVal >= 0 then 0 else 255), False);
      end loop;
      pragma Warnings (On, "loop range is null, loop will not execute");
      pragma Warnings (On, "this statement is never reached");
      pragma Warnings (On, "statement has no effect");
      Enc_UInt (bs, To_UInt (IntVal), Asn1UInt'Size / 8);
   end Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, To_UInt (IntVal), 2);
   end Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, To_UInt (IntVal), 4);
   end Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, To_UInt (IntVal), Asn1UInt'Size / 8);

      pragma Warnings (Off, "loop range is null, loop will not execute");
      pragma Warnings (Off, "this statement is never reached");
      pragma Warnings (Off, "statement has no effect");

      for i in 1 .. 8 - Asn1UInt'Size / 8 loop
         BitStream_AppendByte (bs, (if IntVal >= 0 then 0 else 255), False);
      end loop;

      pragma Warnings (On, "loop range is null, loop will not execute");
      pragma Warnings (On, "this statement is never reached");
      pragma Warnings (On, "statement has no effect");

   end Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64;

   procedure Acn_Enc_Int_TwosComplement_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
   begin
      Enc_UnConstraintWholeNumber (bs, IntVal);
   end Acn_Enc_Int_TwosComplement_VarSize_LengthEmbedded;

--   subtype OctetArray100 is OctetBuffer (1..100);

   procedure Acn_Enc_Int_BCD_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; nNibbles : Integer)
   is
      intValCopy : Asn1UInt := IntVal;
      powOf10    : Asn1UInt;
      curNibble  : Asn1Byte;
   begin
      for i in 1 .. nNibbles loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 4);
         if nNibbles - i < Max_Int_Digits then
            powOf10    := Powers_of_10 (nNibbles - i);
            curNibble  := Asn1Byte (intValCopy / powOf10 and 16#FF#);
            intValCopy := intValCopy mod powOf10;
         else
            curNibble := 0;
         end if;
         BitStream_AppendPartialByte (bs, curNibble, 4, False);
      end loop;
   end Acn_Enc_Int_BCD_ConstSize;

   procedure Acn_Enc_Int_BCD_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
      totalNibbles : Integer;
   begin
      totalNibbles := Get_number_of_digits (IntVal);
      Acn_Enc_Int_BCD_ConstSize (bs, IntVal, totalNibbles);
      BitStream_AppendPartialByte (bs, 16#F#, 4, False);
   end Acn_Enc_Int_BCD_VarSize_NullTerminated;

   procedure Get_integer_digits
     (IntVal      :     Asn1UInt; digits_array : out Digits_Buffer;
      totalDigits : out Asn1Byte) with
      Post => totalDigits >= 1 and totalDigits <= 20 and
      totalDigits = Asn1Byte (Get_number_of_digits (IntVal));

   procedure Get_integer_digits
     (IntVal      :     Asn1UInt; digits_array : out Digits_Buffer;
      totalDigits : out Asn1Byte)
   is
      intValCopy : Asn1UInt := IntVal;
      powOf10    : Asn1UInt;
      curNibble  : Asn1Byte;
   begin
      digits_array := (others => 0);
      totalDigits  := Asn1Byte (Get_number_of_digits (IntVal));
      for i in 1 .. Integer (totalDigits) loop
         powOf10          := Powers_of_10 (Integer (totalDigits) - i);
         curNibble        := Asn1Byte (intValCopy / powOf10 and 16#F#);
         intValCopy       := intValCopy mod powOf10;
         digits_array (i) := Asn1Byte (Character'Pos ('0') + curNibble);
      end loop;
   end Get_integer_digits;

   procedure Acn_Enc_Int_ASCII_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1Int)
   is
      digits_array : Digits_Buffer;
      nChars       : Asn1Byte;
      sing         : Asn1Byte;
      absIntVal    : Asn1UInt;

   begin

      absIntVal := Asn1UInt (abs IntVal);
      sing      :=
        (if IntVal >= 0 then Character'Pos ('+') else Character'Pos ('-'));
      Get_integer_digits (absIntVal, digits_array, nChars);
      pragma Assert (nChars <= 18);

      --  encode length, plus 1 for sign
      BitStream_AppendByte (bs, nChars + 1, False);

      --  encode sign
      BitStream_AppendByte (bs, sing, False);

      for i in 1 .. Integer (nChars) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;

   end Acn_Enc_Int_ASCII_VarSize_LengthEmbedded;

   procedure Acn_Enc_UInt_ASCII_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1UInt)
   is
      digits_array : Digits_Buffer;
      nChars       : Asn1Byte;
   begin
      Get_integer_digits (IntVal, digits_array, nChars);

      --  encode length
      BitStream_AppendByte (bs, nChars, False);

      for i in 1 .. Integer (nChars) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;

   end Acn_Enc_UInt_ASCII_VarSize_LengthEmbedded;

   procedure Acn_Enc_Int_ASCII_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1Int; nullChars : OctetBuffer)
   is
      digits_array : Digits_Buffer;
      nChars       : Asn1Byte;
      sing         : Asn1Byte;
      absIntVal    : Asn1UInt;
   begin
      absIntVal :=
        (if IntVal >= 0 then Asn1UInt (IntVal)
         else (Asn1UInt (-(IntVal + 1)) + 1));
      sing :=
        (if IntVal >= 0 then Character'Pos ('+') else Character'Pos ('-'));
      Get_integer_digits (absIntVal, digits_array, nChars);

      --  encode sign
      BitStream_AppendByte (bs, sing, False);

      --  encode digits
      for i in 1 .. Integer (nChars) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;

      --  encode nullChar
      for i in nullChars'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - nullChars'First) * 8);
         BitStream_AppendByte (bs, nullChars (i), False);
      end loop;

   end Acn_Enc_Int_ASCII_VarSize_NullTerminated;

   procedure Acn_Enc_UInt_ASCII_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1UInt; nullChars : OctetBuffer)
   is
      digits_array : Digits_Buffer;
      nChars       : Asn1Byte;
   begin
      Get_integer_digits (IntVal, digits_array, nChars);

      --   encode digits
      for i in 1 .. Integer (nChars) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;

      --   encode nullChar
      for i in nullChars'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - nullChars'First) * 8);
         BitStream_AppendByte (bs, nullChars (i), False);
      end loop;

   end Acn_Enc_UInt_ASCII_VarSize_NullTerminated;

   --  -------------------- Decoding functions --------------------------------

   procedure Acn_Dec_Int_PositiveInteger_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :    Asn1UInt; nSizeInBits : Integer; Result : out ASN1_RESULT)
   is
      encVal : Asn1UInt;
   begin
      Result.ErrorCode := 0;
      BitStream_Decode_Non_Negative_Integer
        (bs, encVal, nSizeInBits, Result.Success);
      pragma Assert (Result.Success);
      IntVal := encVal;

      Result.Success := IntVal >= minVal and IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize
        (bs, IntVal, minVal, maxVal, 8, Result);
   end Acn_Dec_Int_PositiveInteger_ConstSize_8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize
        (bs, IntVal, minVal, maxVal, 16, Result);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize
        (bs, IntVal, minVal, maxVal, 32, Result);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
      --  bytes of the 64-bit field above Asn1UInt: 4 on a 32-bit board, else 0
      Upper_Bytes    : constant Integer  := 8 - Asn1UInt'Size / 8;
      Upper          : Asn1UInt;
      Upper_Ok       : Boolean;
   begin
      Result.ErrorCode   := 0;
      --  the upper bytes must be 0: a larger value does not fit in Asn1UInt
      Dec_UInt (bs, Upper_Bytes, Upper, Upper_Ok);
      Dec_UInt (bs, Asn1UInt'Size / 8, IntVal, Result.Success);
      Result.Success :=
        Result.Success and then Upper_Ok and then Upper = 0
        and then IntVal >= minVal and then IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
     (bs : in out Bitstream; IntVal : out Asn1UInt; total_bytes : Integer) with
      Pre => total_bytes >= 0 and then total_bytes <= Asn1UInt'Size / 8
      and then bs.Current_Bit_Pos < Natural'Last - total_bytes * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - total_bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + total_bytes * 8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
     (bs : in out Bitstream; IntVal : out Asn1UInt; total_bytes : Integer)
   is
      byteValue : Asn1Byte;
      result    : Asn1Boolean;
      tmp       : Asn1UInt;
   begin
      IntVal := 0;
      for i in 1 .. total_bytes loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_DecodeByte (bs, byteValue, result);
         pragma Assert (result);
         tmp    := Shift_Left (Asn1UInt (byteValue), (i - 1) * 8);
         IntVal := IntVal or tmp;
      end loop;
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal : Asn1UInt; Result : out ASN1_RESULT; total_bytes : Integer) with
      Pre => total_bytes >= 0 and then total_bytes <= Asn1UInt'Size / 8
      and then bs.Current_Bit_Pos < Natural'Last - total_bytes * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - total_bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + total_bytes * 8 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :    Asn1UInt; Result : out ASN1_RESULT; total_bytes : Integer)
   is
   begin
      Result.ErrorCode := 0;
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, IntVal, total_bytes);
      Result.Success := IntVal >= minVal and IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, IntVal, minVal, maxVal, Result, 2);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N
        (bs, IntVal, minVal, maxVal, Result, 4);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
      --  bytes of the 64-bit field above Asn1UInt: 4 on a 32-bit board, else 0
      Upper_Bytes    : constant Integer  := 8 - Asn1UInt'Size / 8;
      Upper          : Asn1UInt;
      Upper_Ok       : Boolean;
   begin
      Result.ErrorCode := 0;
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, IntVal, Asn1UInt'Size / 8);
      --  the upper bytes must be 0: a larger value does not fit in Asn1UInt
      Dec_UInt (bs, Upper_Bytes, Upper, Upper_Ok);
      Result.Success :=
        Upper_Ok and then Upper = 0 and then IntVal >= minVal
        and then IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64;

   procedure Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      Result :    out ASN1_RESULT)
   is
      NBytes : Asn1Byte;
      Ret    : Asn1UInt;
   begin

      IntVal           := minVal;
      Result.ErrorCode := 0;
      BitStream_DecodeByte (bs, NBytes, Result.Success);

      if Result.Success and NBytes >= 1 and NBytes <= Asn1UInt'Size / 8 then
         Dec_UInt (bs, Integer (NBytes), Ret, Result.Success);
         pragma Assert (Result.Success);
         IntVal         := Ret;
         Result.Success := IntVal >= minVal;
         if not Result.Success then
            IntVal           := minVal;
            Result.ErrorCode := ERR_INCORRECT_STREAM;
         end if;
      else
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         Result.Success   := False;
      end if;
   end Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded;

   procedure Acn_Dec_Int_TwosComplement_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; nSizeInBits : Integer; Result : out ASN1_RESULT)
   is
      encVal : Asn1UInt;
   begin
      Result.ErrorCode := 0;
      BitStream_Decode_Non_Negative_Integer
        (bs, encVal, nSizeInBits, Result.Success);
      if Result.Success then
         IntVal :=
           (if nSizeInBits = 0 then 0 else To_Int_n (encVal, nSizeInBits));
         Result.Success := IntVal >= minVal and IntVal <= maxVal;
         if not Result.Success then
            IntVal           := minVal;
            Result.ErrorCode := ERR_INCORRECT_STREAM;
         end if;
      else
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_TwosComplement_ConstSize;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize
        (bs, IntVal, minVal, maxVal, 8, Result);
   end Acn_Dec_Int_TwosComplement_ConstSize_8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize
        (bs, IntVal, minVal, maxVal, 16, Result);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize
        (bs, IntVal, minVal, maxVal, 32, Result);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
      encVal : Asn1UInt;
      --  bytes of the 64-bit field above Asn1UInt: 4 on a 32-bit board, else 0
      Upper_Bytes    : constant Integer  := 8 - Asn1UInt'Size / 8;
      Upper          : Asn1UInt;
      Upper_Ok       : Boolean;
      --  the upper bytes of a negative value: all bits set (none on a
      --  64-bit board)
      Upper_Negative : constant Asn1UInt :=
        (if Upper_Bytes = 0 then 0 else Asn1UInt'Last);
   begin
      Result.ErrorCode   := 0;
      Dec_UInt (bs, Upper_Bytes, Upper, Upper_Ok);
      Dec_UInt (bs, Asn1UInt'Size / 8, encVal, Result.Success);
      pragma Assert (Result.Success);
      IntVal         := To_Int (encVal);
      --  the upper bytes must be the sign extension of the value: else it
      --  does not fit in Asn1Int
      Result.Success :=
        Upper_Ok
        and then Upper = (if IntVal < 0 then Upper_Negative else 0)
        and then IntVal >= minVal and then IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_N
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal : Asn1Int; Result : out ASN1_RESULT; total_bytes : Integer) with
      Pre => total_bytes > 0 and then total_bytes <= Asn1Int'Size / 8
      and then bs.Current_Bit_Pos < Natural'Last - total_bytes * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - total_bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + total_bytes * 8 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_N
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT; total_bytes : Integer)
   is
      encValue : Asn1UInt;

   begin
      Result.ErrorCode := 0;
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, encValue, total_bytes);
      IntVal :=
        (if total_bytes = 8 then To_Int (encValue)
         else To_Int_n (encValue, total_bytes * 8));
      Result.Success := IntVal >= minVal and IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_N;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_N
        (bs, IntVal, minVal, maxVal, Result, 2);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_N
        (bs, IntVal, minVal, maxVal, Result, 4);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT)
   is
      encVal : Asn1UInt;
      --  bytes of the 64-bit field above Asn1UInt: 4 on a 32-bit board, else 0
      Upper_Bytes    : constant Integer  := 8 - Asn1UInt'Size / 8;
      Upper          : Asn1UInt;
      Upper_Ok       : Boolean;
      --  the upper bytes of a negative value: all bits set (none on a
      --  64-bit board)
      Upper_Negative : constant Asn1UInt :=
        (if Upper_Bytes = 0 then 0 else Asn1UInt'Last);
   begin
      Result.ErrorCode := 0;
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, encVal, Asn1UInt'Size / 8);
      IntVal := To_Int (encVal);
      Dec_UInt (bs, Upper_Bytes, Upper, Upper_Ok);
      --  the upper bytes must be the sign extension of the value: else it
      --  does not fit in Asn1Int
      Result.Success :=
        Upper_Ok
        and then Upper = (if IntVal < 0 then Upper_Negative else 0)
        and then IntVal >= minVal and then IntVal <= maxVal;
      if not Result.Success then
         IntVal           := minVal;
         Result.ErrorCode := ERR_INCORRECT_STREAM;
      end if;
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64;

   procedure Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : out Asn1Int; Result : out ASN1_RESULT)
   is
   begin
      Result.ErrorCode := ERR_INCORRECT_STREAM;
      Dec_UnConstraintWholeNumber (bs, IntVal, Result.Success);
   end Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded;

   procedure Acn_Dec_Int_BCD_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; nNibbles : Integer; Result : out ASN1_RESULT)
   is
      digit : Asn1Byte;
   begin
      IntVal := 0;
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);

      for i in 1 .. nNibbles loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 4);
         BitStream_ReadNibble (bs, digit, Result.Success);
         pragma Assert (Result.Success);
         --  IntVal * 10 + digit must not wrap around (Asn1UInt is modular)
         Result.Success :=
           digit <= 9
           and then IntVal <= (Asn1UInt'Last - Asn1UInt (digit)) / 10;
         if Result.Success then
            IntVal := IntVal * 10;
            IntVal := IntVal + Asn1UInt (digit);
         end if;
         exit when not Result.Success;
      end loop;

      Result.Success :=
        Result.Success and then ((IntVal >= minVal) and (IntVal <= maxVal));
      if not Result.Success then
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;
   end Acn_Dec_Int_BCD_ConstSize;

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT)
   is
      digit : Asn1Byte;
   begin
      IntVal := 0;
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);

      for i in 1 .. Max_Int_Digits loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 4);
         BitStream_ReadNibble (bs, digit, Result.Success);
         pragma Assert (Result.Success);
         --  IntVal * 10 + digit must not wrap around (Asn1UInt is modular)
         Result.Success :=
           digit = 16#F#
           or else
           (digit <= 9
            and then IntVal <= (Asn1UInt'Last - Asn1UInt (digit)) / 10);
         if Result.Success and digit /= 16#F# then
            IntVal := IntVal * 10;
            IntVal := IntVal + Asn1UInt (digit);
         end if;
         exit when digit = 16#F# or not Result.Success;
      end loop;

      if Result.Success and (not (digit = 16#F#)) then
         BitStream_ReadNibble (bs, digit, Result.Success);
         Result.Success :=
           Result.Success and then digit = 16#F#
           and then ((IntVal >= minVal) and (IntVal <= maxVal));
      else
         Result.Success :=
           Result.Success and then ((IntVal >= minVal) and (IntVal <= maxVal));
      end if;

      if not Result.Success then
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;
   end Acn_Dec_Int_BCD_VarSize_NullTerminated;

   procedure Acn_Enc_Int_ASCII_ConstSize
     (bs : in out Bitstream; IntVal : Asn1Int; nChars : Integer)
   is
      digits_array : Digits_Buffer;
      nDigits      : Asn1Byte;
      sing         : Asn1Byte;
      absIntVal    : Asn1UInt;
   begin

      absIntVal := abs_value (IntVal);
      sing      :=
        (if IntVal >= 0 then Character'Pos ('+') else Character'Pos ('-'));
      Get_integer_digits (absIntVal, digits_array, nDigits);
      pragma Assert (Integer (nDigits) = Get_number_of_digits (absIntVal));
      pragma Assert (Integer (nDigits) <= nChars);
      --  encode sign
      BitStream_AppendByte (bs, sing, False);

      --  encode trailing zeros
      for i in 1 .. (nChars - Integer (nDigits)) - 1 loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, Character'Pos ('0'), False);
      end loop;

      --  encode digits
      for i in 1 .. Integer (nDigits) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;
   end Acn_Enc_Int_ASCII_ConstSize;

   procedure Acn_Dec_Int_ASCII_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; nChars : Integer; Result : out ASN1_RESULT)
   is
      digit    : Asn1Byte;
      intDigit : Integer;
      Ch       : Character;
      negative : Boolean;
      uval     : Asn1UInt;
   begin
      uval := 0;
      BitStream_DecodeByte (bs, digit, Result.Success);

      Result :=
        ASN1_RESULT'
          (Success =>
             Result.Success
             and then
             (digit = Character'Pos ('+') or else digit = Character'Pos ('-')),
           ErrorCode => ERR_INCORRECT_STREAM);
      if Result.Success then

         negative := digit = Character'Pos ('-');
         for i in 1 .. nChars - 1 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
            pragma Loop_Invariant (uval <= abs_value (Asn1Int'First));

            BitStream_DecodeByte (bs, digit, Result.Success);
            pragma Assert (Result.Success);
            Ch       := Character'Val (digit);
            intDigit := Character'Pos (Ch) - Character'Pos ('0');

            --  uval * 10 + intDigit must not wrap around
            Result.Success :=
              intDigit >= 0 and then intDigit <= 9
              and then uval <= (Asn1UInt'Last - Asn1UInt (intDigit)) / 10;
            if Result.Success then
               uval := uval * 10;
               uval := uval + Asn1UInt (intDigit);
            end if;
            Result.Success :=
              Result.Success and then
                 (
                    (negative and then uval <= abs_value (Asn1Int'First))
                       or else
                    (not negative and then uval <= Asn1UInt (Asn1Int'Last)));
            exit when not Result.Success;
         end loop;
         if Result.Success then
            IntVal := (
                       if uval = 0 then Asn1Int (0)
                       elsif negative then (-Asn1Int (uval - 1) - 1)
                       else Asn1Int (uval)
                      );

            Result.Success :=
              Result.Success
              and then ((IntVal >= minVal) and (IntVal <= maxVal));
            if not Result.Success then
               Result.ErrorCode := ERR_INCORRECT_STREAM;
               IntVal           := minVal;
            end if;
         else
            Result.ErrorCode := ERR_INCORRECT_STREAM;
            IntVal           := minVal;
         end if;
      else
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;

   end Acn_Dec_Int_ASCII_ConstSize;

   procedure Acn_Enc_UInt_ASCII_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; nChars : Integer)
   is
      digits_array : Digits_Buffer;
      nDigits      : Asn1Byte;
   begin
      Get_integer_digits (IntVal, digits_array, nDigits);
      pragma Assert (Integer (nDigits) = Get_number_of_digits (IntVal));
      pragma Assert (Integer (nDigits) <= nChars);

      --  encode trailing zeros
      for i in 1 .. (nChars - Integer (nDigits)) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, Character'Pos ('0'), False);
      end loop;

      --  encode digits
      for i in 1 .. Integer (nDigits) loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_AppendByte (bs, digits_array (i), False);
      end loop;
   end Acn_Enc_UInt_ASCII_ConstSize;

   procedure Acn_Dec_UInt_ASCII_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; nChars : Integer; Result : out ASN1_RESULT)
   is
      digit    : Asn1Byte;
      intDigit : Integer;
      Ch       : Character;
   begin
      IntVal := 0;
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);

      for i in 1 .. nChars loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
         BitStream_DecodeByte (bs, digit, Result.Success);
         pragma Assert (Result.Success);
         Ch       := Character'Val (digit);
         intDigit := Character'Pos (Ch) - Character'Pos ('0');

         --  IntVal * 10 + intDigit must not wrap around
         Result.Success :=
           intDigit >= 0 and then intDigit <= 9
           and then IntVal <= (Asn1UInt'Last - Asn1UInt (intDigit)) / 10;
         if Result.Success then
            IntVal := IntVal * 10;
            IntVal := IntVal + Asn1UInt (intDigit);
         end if;
         exit when not Result.Success;
      end loop;

      Result.Success :=
        Result.Success and then ((IntVal >= minVal) and (IntVal <= maxVal));

      if not Result.Success then
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;

   end Acn_Dec_UInt_ASCII_ConstSize;

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      digit    : Asn1Byte;
      intDigit : Integer;
      Ch       : Character;
      tmp      : OctetBuffer :=
        OctetBuffer'
          (1 => 0, 2 => 0, 3 => 0, 4 => 0, 5 => 0, 6 => 0, 7 => 0, 8 => 0,
           9 => 0, 10 => 0);
   begin
      IntVal := 0;
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      --  read null_character_size characters into the tmp buffer
      for i in nullChars'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - nullChars'First) * 8);
         BitStream_DecodeByte (bs, digit, Result.Success);
         pragma Assert (Result.Success);
         tmp (i + tmp'First - nullChars'First) := digit;
      end loop;

      pragma Assert (tmp'First = 1);
      pragma Assert (tmp'Last = 10);

      for i in 1 .. Max_Int_Digits loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8 and
            nullChars'First = 1 and tmp'First = 1);
         digit := tmp (tmp'First);

         for j in nullChars'First .. nullChars'Last - 1 loop
            tmp (j + tmp'First - nullChars'First) :=
              tmp (j + 1 + tmp'First - nullChars'First);
         end loop;

         BitStream_DecodeByte
           (bs, tmp (tmp'First + (nullChars'Last - nullChars'First)),
            Result.Success);
         pragma Assert (Result.Success);

         Ch       := Character'Val (digit);
         intDigit := Character'Pos (Ch) - Character'Pos ('0');

         --  IntVal * 10 + intDigit must not wrap around (Asn1UInt is
         --  modular): 20 digits on x86, 10 on msp430 can exceed it
         Result.Success :=
           intDigit >= 0 and then intDigit <= 9
           and then IntVal < Powers_of_10 (i - 1)
           and then IntVal <= (Asn1UInt'Last - Asn1UInt (intDigit)) / 10;
         if Result.Success then
            IntVal := IntVal * 10;
            IntVal := IntVal + Asn1UInt (intDigit);
         end if;
         exit when not Result.Success;
         exit when nullChars (nullChars'First .. nullChars'Last) =
           tmp (tmp'First .. tmp'First + (nullChars'Last - nullChars'First));
      end loop;

      --  after Max_Int_Digits digits the next bytes must be the terminator;
      --  the value must be in minVal .. maxVal (the range of the field)
      Result.Success :=
        Result.Success
        and then nullChars (nullChars'First .. nullChars'Last) =
          tmp (tmp'First .. tmp'First + (nullChars'Last - nullChars'First))
        and then IntVal >= minVal and then IntVal <= maxVal;

      if not Result.Success then
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;
   end Acn_Dec_UInt_ASCII_VarSize_NullTerminated;

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      digitAscii : Asn1Byte;
      Ch         : Character;
      absIntVal  : Asn1UInt;
   begin
      IntVal := 0;
      Result :=
        ASN1_RESULT'(Success => True, ErrorCode => ERR_INCORRECT_STREAM);
      --  decode sign
      BitStream_DecodeByte (bs, digitAscii, Result.Success);

      Ch := Character'Val (digitAscii);

      Result.Success := Result.Success and (Ch = '+' or Ch = '-');
      if Result.Success then
         Acn_Dec_UInt_ASCII_VarSize_NullTerminated
           (bs, absIntVal, 0, Asn1UInt'Last, nullChars, Result);

         if Result.Success then
            if absIntVal = 0 then
               IntVal := 0;
            elsif Ch = '+' and absIntVal <= Asn1UInt (Asn1Int'Last) then
               IntVal := Asn1Int (absIntVal);
            elsif Ch = '-' and absIntVal <= Asn1UInt (Asn1Int'Last) + 1 then
               IntVal := -Asn1Int (absIntVal - 1) - 1;
            else
               Result :=
                 ASN1_RESULT'
                   (Success => False, ErrorCode => ERR_INCORRECT_STREAM);
            end if;
         end if;
      end if;

      --  the value must be in minVal .. maxVal (the range of the field)
      Result.Success :=
        Result.Success and then IntVal >= minVal and then IntVal <= maxVal;
      if not Result.Success then
         Result.ErrorCode := ERR_INCORRECT_STREAM;
         IntVal           := minVal;
      end if;
   end Acn_Dec_Int_ASCII_VarSize_NullTerminated;

   function Float_to_OctetArray4 (x : Float) return OctetArray4;

   function Float_to_OctetArray4 (x : Float) return OctetArray4 is
      function do_it is new Ada.Unchecked_Conversion (Float, OctetArray4);
   begin
      return do_it (x);
   end Float_to_OctetArray4;

   --  Unchecked conversion of wire bytes to a floating-point type: body
   --  outside SPARK, since any bit pattern (NaN, infinity) can arrive.
   function OctetArray4_to_Float (x : OctetArray4) return Float;

   function OctetArray4_to_Float (x : OctetArray4) return Float with
      SPARK_Mode => Off
   is
      function do_it is new Ada.Unchecked_Conversion (OctetArray4, Float);
   begin
      return do_it (x);
   end OctetArray4_to_Float;

   function Long_Float_to_OctetArray8 (x : Long_Float) return OctetArray8;

   function Long_Float_to_OctetArray8 (x : Long_Float) return OctetArray8 is
      function do_it is new Ada.Unchecked_Conversion (Long_Float, OctetArray8);
   begin
      return do_it (x);
   end Long_Float_to_OctetArray8;

   --  Unchecked conversion of wire bytes to a floating-point type: body
   --  outside SPARK, since any bit pattern (NaN, infinity) can arrive.
   function OctetArray8_to_Long_Float (x : OctetArray8) return Long_Float;

   function OctetArray8_to_Long_Float (x : OctetArray8) return Long_Float with
      SPARK_Mode => Off
   is
      function do_it is new Ada.Unchecked_Conversion (OctetArray8, Long_Float);
   begin
      return do_it (x);
   end OctetArray8_to_Long_Float;

   procedure Acn_Enc_Real_IEEE754_32_big_endian
     (bs : in out Bitstream; RealVal : Asn1Real)
   is
      tmp : OctetArray4;
   begin
      tmp := Float_to_OctetArray4 (Long_Float_to_Float (RealVal));
      if RequiresReverse then
         for i in reverse 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (4 - i) * 8);
            BitStream_AppendByte (bs, tmp (i), False);
         end loop;
      else
         for i in 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
            BitStream_AppendByte (bs, tmp (i), False);
         end loop;
      end if;
   end Acn_Enc_Real_IEEE754_32_big_endian;

   procedure Acn_Dec_Real_IEEE754_32_big_endian
     (bs : in out Bitstream; RealVal : out Asn1Real; Result : out ASN1_RESULT)
   is
      tmp : OctetArray4;
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      if RequiresReverse then
         for i in reverse 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (4 - i) * 8);
            BitStream_DecodeByte (bs, tmp (i), Result.Success);
            pragma Assert (Result.Success);
         end loop;
      else
         for i in 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
            BitStream_DecodeByte (bs, tmp (i), Result.Success);
            pragma Assert (Result.Success);
         end loop;
      end if;
      RealVal := Asn1Real (OctetArray4_to_Float (tmp));
   end Acn_Dec_Real_IEEE754_32_big_endian;

   procedure Acn_Dec_Real_IEEE754_32_big_endian_fp32
     (bs : in out Bitstream; RealVal : out Standard.Float;
       Result : out ASN1_RESULT)
   is
      v : Asn1Real;
   begin
      Acn_Dec_Real_IEEE754_32_big_endian (bs, v, Result);

      pragma Warnings
        (Off, "condition can only be False if invalid values present");
      pragma Warnings
        (Off, "condition can only be True if invalid values present");
      pragma Warnings
        (Off, "condition is always True");
      pragma Warnings
        (Off, "condition is always False");

      --  a value outside the Float range (or a NaN) is an incorrect stream
      if Result.Success and then
        not (Asn1Real (Standard.Float'First) <= v and then
             v <= Asn1Real (Standard.Float'Last))
      then
         Result := ASN1_RESULT'(Success => False,
                                ErrorCode => ERR_INCORRECT_STREAM);
      end if;

      pragma Warnings
        (On, "condition can only be False if invalid values present");
      pragma Warnings
        (On, "condition can only be True if invalid values present");
      pragma Warnings
        (On, "condition is always True");
      pragma Warnings
        (On, "condition is always False");

      if Result.Success then
         RealVal := Standard.Float (v);
      else
         RealVal := 0.0;
      end if;
   end Acn_Dec_Real_IEEE754_32_big_endian_fp32;

   procedure Acn_Enc_Real_IEEE754_64_big_endian
     (bs : in out Bitstream; RealVal : Asn1Real)
   is
      tmp : OctetArray8;
   begin
      tmp := Long_Float_to_OctetArray8 (Long_Float (RealVal));
      if RequiresReverse then
         for I in reverse 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (8 - I) * 8);
            BitStream_AppendByte (bs, tmp (I), False);
         end loop;
      else
         for I in 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (I - 1) * 8);
            BitStream_AppendByte (bs, tmp (I), False);
         end loop;
      end if;
   end Acn_Enc_Real_IEEE754_64_big_endian;

   --  A decoded 64-bit REAL into Asn1Real. Where Asn1Real is Float (msp430
   --  board), a value outside the Float range or a NaN is an incorrect stream;
   --  where it is Long_Float, every value is kept.
   procedure Long_Float_To_Asn1Real
     (r8      :        Long_Float; RealVal : out Asn1Real;
      Result  : in out ASN1_RESULT) with
      Post => (if Asn1Real'Digits >= Long_Float'Digits then
                 Result = Result'Old);

   procedure Long_Float_To_Asn1Real
     (r8      :        Long_Float; RealVal : out Asn1Real;
      Result  : in out ASN1_RESULT)
   is
   begin
      pragma Warnings (Off, "redundant conversion");
      pragma Warnings
        (Off, "condition can only be False if invalid values present");
      pragma Warnings
        (Off, "condition can only be True if invalid values present");
      pragma Warnings
        (Off, "condition is always True");
      pragma Warnings
        (Off, "condition is always False");

      if Asn1Real'Digits >= Long_Float'Digits
        or else (Long_Float (Asn1Real'First) <= r8 and then
                 r8 <= Long_Float (Asn1Real'Last))
      then
         RealVal := Asn1Real (r8);
      else
         RealVal := 0.0;
         Result  := ASN1_RESULT'(Success => False,
                                 ErrorCode => ERR_INCORRECT_STREAM);
      end if;

      pragma Warnings
        (On, "condition can only be False if invalid values present");
      pragma Warnings
        (On, "condition can only be True if invalid values present");
      pragma Warnings
        (On, "condition is always True");
      pragma Warnings
        (On, "condition is always False");
      pragma Warnings (On, "redundant conversion");
   end Long_Float_To_Asn1Real;

   procedure Acn_Dec_Real_IEEE754_64_big_endian
     (bs : in out Bitstream; RealVal : out Asn1Real; Result : out ASN1_RESULT)
   is
      tmp : OctetArray8;
      r8  : Long_Float;
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      if RequiresReverse then
         for I in reverse 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (8 - I) * 8);
            BitStream_DecodeByte (bs, tmp (I), Result.Success);
         end loop;
      else
         for I in 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (I - 1) * 8);
            BitStream_DecodeByte (bs, tmp (I), Result.Success);
         end loop;
      end if;
      pragma Assert (Result.Success);
      r8 := OctetArray8_to_Long_Float (tmp);
      Long_Float_To_Asn1Real (r8, RealVal, Result);
   end Acn_Dec_Real_IEEE754_64_big_endian;

   procedure Acn_Enc_Real_IEEE754_32_little_endian
     (bs : in out Bitstream; RealVal : Asn1Real)
   is
      tmp : OctetArray4;
   begin
      tmp := Float_to_OctetArray4 (Long_Float_to_Float (RealVal));
      if not RequiresReverse then
         for i in reverse 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (4 - i) * 8);
            BitStream_AppendByte (bs, tmp (i), False);
         end loop;
      else
         for i in 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
            BitStream_AppendByte (bs, tmp (i), False);
         end loop;
      end if;
   end Acn_Enc_Real_IEEE754_32_little_endian;

   procedure Acn_Dec_Real_IEEE754_32_little_endian
     (bs : in out Bitstream; RealVal : out Asn1Real; Result : out ASN1_RESULT)
   is
      tmp : OctetArray4;
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      if not RequiresReverse then
         for i in reverse 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (4 - i) * 8);
            BitStream_DecodeByte (bs, tmp (i), Result.Success);
            pragma Assert (Result.Success);
         end loop;
      else
         for i in 1 .. 4 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (i - 1) * 8);
            BitStream_DecodeByte (bs, tmp (i), Result.Success);
            pragma Assert (Result.Success);
         end loop;
      end if;
      RealVal := Asn1Real (OctetArray4_to_Float (tmp));
   end Acn_Dec_Real_IEEE754_32_little_endian;

   procedure Acn_Dec_Real_IEEE754_32_little_endian_fp32
     (bs : in out Bitstream; RealVal : out Standard.Float;
       Result : out ASN1_RESULT)
   is
      v : Asn1Real;
   begin
      Acn_Dec_Real_IEEE754_32_little_endian (bs, v, Result);

      pragma Warnings
        (Off, "condition can only be False if invalid values present");
      pragma Warnings
        (Off, "condition can only be True if invalid values present");
      pragma Warnings
        (Off, "condition is always True");
      pragma Warnings
        (Off, "condition is always False");

      --  a value outside the Float range (or a NaN) is an incorrect stream
      if Result.Success and then
        not (Asn1Real (Standard.Float'First) <= v and then
             v <= Asn1Real (Standard.Float'Last))
      then
         Result := ASN1_RESULT'(Success => False,
                                ErrorCode => ERR_INCORRECT_STREAM);
      end if;

      pragma Warnings
        (On, "condition can only be False if invalid values present");
      pragma Warnings
        (On, "condition can only be True if invalid values present");
      pragma Warnings
        (On, "condition is always True");
      pragma Warnings
        (On, "condition is always False");

      if Result.Success then
         RealVal := Standard.Float (v);
      else
         RealVal := 0.0;
      end if;
   end Acn_Dec_Real_IEEE754_32_little_endian_fp32;

   procedure Acn_Enc_Real_IEEE754_64_little_endian
     (bs : in out Bitstream; RealVal : Asn1Real)
   is
      tmp : OctetArray8;
   begin
      tmp := Long_Float_to_OctetArray8 (Long_Float (RealVal));
      if not RequiresReverse then
         for I in reverse 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (8 - I) * 8);
            BitStream_AppendByte (bs, tmp (I), False);
         end loop;
      else
         for I in 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (I - 1) * 8);
            BitStream_AppendByte (bs, tmp (I), False);
         end loop;
      end if;
   end Acn_Enc_Real_IEEE754_64_little_endian;

   procedure Acn_Dec_Real_IEEE754_64_little_endian
     (bs : in out Bitstream; RealVal : out Asn1Real; Result : out ASN1_RESULT)
   is
      tmp : OctetArray8;
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      if not RequiresReverse then
         for I in reverse 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (8 - I) * 8);
            BitStream_DecodeByte (bs, tmp (I), Result.Success);
         end loop;
      else
         for I in 1 .. 8 loop
            pragma Loop_Invariant
              (bs.Current_Bit_Pos =
               bs.Current_Bit_Pos'Loop_Entry + (I - 1) * 8);
            BitStream_DecodeByte (bs, tmp (I), Result.Success);
         end loop;
      end if;
      pragma Assert (Result.Success);
      Long_Float_To_Asn1Real
        (OctetArray8_to_Long_Float (tmp), RealVal, Result);
   end Acn_Dec_Real_IEEE754_64_little_endian;

   function Acn_Real2ScaledUInt
     (RealVal : Asn1Real; Low : Asn1Real; Scale : Asn1Real;
      UIntMax : Asn1UInt) return Asn1UInt
   is
      pragma SPARK_Mode (Off);
      --  floating-point to integer conversions with clamping are not
      --  practically provable; the Post contract is enforced by the clamps
      X : Asn1Real;
   begin
      X := (RealVal - Low) / Scale;
      if not (X > 0.0) then
         return 0;
      end if;
      X := Asn1Real'Rounding (X);   --  round half away from zero
      if X >= Asn1Real (UIntMax) then
         return UIntMax;
      end if;
      return Asn1UInt (X);
   end Acn_Real2ScaledUInt;

   function Acn_Real2ScaledSInt
     (RealVal : Asn1Real; Low : Asn1Real; Scale : Asn1Real; IntMin : Asn1Int;
      IntMax  : Asn1Int) return Asn1Int
   is
      pragma SPARK_Mode (Off);
      --  the wrap-around modular arithmetic below is exact but not
      --  practically provable; the Post contract is enforced by the clamps
      --  performed in Acn_Real2ScaledUInt
      --  modular arithmetic on Asn1UInt: exact for the full 64-bit range
      Range_UInt : constant Asn1UInt := To_UInt (IntMax) - To_UInt (IntMin);
      Delta_UInt : Asn1UInt;
   begin
      Delta_UInt := Acn_Real2ScaledUInt (RealVal, Low, Scale, Range_UInt);
      return To_Int (To_UInt (IntMin) + Delta_UInt);
   end Acn_Real2ScaledSInt;

   function Acn_ScaledUInt2Real
     (IntVal : Asn1UInt; Low : Asn1Real; Scale : Asn1Real) return Asn1Real
   is
      pragma SPARK_Mode (Off);
      --  floating-point overflow checks on unconstrained operands are not
      --  practically provable
   begin
      return Low + Asn1Real (IntVal) * Scale;
   end Acn_ScaledUInt2Real;

   function Acn_ScaledSInt2Real
     (IntVal : Asn1Int; Low : Asn1Real; Scale : Asn1Real; IntMin : Asn1Int)
      return Asn1Real
   is
      pragma SPARK_Mode (Off);
      --  see Acn_ScaledUInt2Real
      Delta_UInt : constant Asn1UInt := To_UInt (IntVal) - To_UInt (IntMin);
   begin
      return Low + Asn1Real (Delta_UInt) * Scale;
   end Acn_ScaledSInt2Real;

   procedure Acn_Enc_Boolean_true_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; pattern : BitArray)
   is
   begin
      for I in Integer range pattern'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (I - pattern'First));
         BitStream_AppendBit
           (bs, (if BoolVal then pattern (I) else not pattern (I)));
      end loop;
   end Acn_Enc_Boolean_true_pattern;

   procedure Acn_Dec_Boolean_true_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean; pattern : BitArray;
      Result :    out ASN1_RESULT)
   is
      bit_val : BIT;
   begin
      BoolVal := True;
      for I in Integer range pattern'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (I - pattern'First));
         BitStream_ReadBit (bs, bit_val, Result.Success);
         BoolVal := Result.Success and BoolVal and bit_val = pattern (I);
      end loop;
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
   end Acn_Dec_Boolean_true_pattern;

   procedure Acn_Enc_Boolean_false_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; pattern : BitArray)
   is
   begin
      for I in Integer range pattern'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (I - pattern'First));
         BitStream_AppendBit
           (bs, (if not BoolVal then pattern (I) else not pattern (I)));
      end loop;
   end Acn_Enc_Boolean_false_pattern;

   procedure Acn_Dec_Boolean_false_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean; pattern : BitArray;
      Result :    out ASN1_RESULT)
   is
   begin
      Acn_Dec_Boolean_true_pattern (bs, BoolVal, pattern, Result);
      BoolVal := not BoolVal;
   end Acn_Dec_Boolean_false_pattern;

   procedure Acn_Enc_Boolean_true_false_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; true_pattern : BitArray;
      false_pattern : BitArray)
   is
   begin
      for I in Integer range true_pattern'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry +
                   (I - true_pattern'First));
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry +
                   (I - false_pattern'First));
         BitStream_AppendBit
           (bs, (if BoolVal then true_pattern (I) else false_pattern (I)));
      end loop;
   end Acn_Enc_Boolean_true_false_pattern;

   procedure Acn_Dec_Boolean_true_false_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean;
      true_pattern : BitArray;
      false_pattern : BitArray;
      Result :    out ASN1_RESULT)
   is
      bit_val : BIT;
      true_value : Asn1Boolean := True;
      false_value : Asn1Boolean := True;

   begin
      for I in Integer range true_pattern'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry +
                    (I - true_pattern'First));
         pragma Loop_Invariant
           (bs.Current_Bit_Pos = bs.Current_Bit_Pos'Loop_Entry +
                    (I - false_pattern'First));
         BitStream_ReadBit (bs, bit_val, Result.Success);
         true_value := Result.Success and true_value and
            bit_val = true_pattern (I);
         false_value := Result.Success and false_value and
            bit_val = false_pattern (I);
      end loop;
      BoolVal := (
                   if true_value and not false_value then True
                elsif false_value and not true_value then False
                else False);

      Result :=
          ASN1_RESULT'(Success =>
            (true_value and not false_value) or
            (false_value and not true_value),
                ErrorCode => 0);
   end Acn_Dec_Boolean_true_false_pattern;

   procedure Acn_Enc_NullType_pattern
     (bs : in out Bitstream; encVal : Asn1NullType; pattern : BitArray)
   is
      pragma Unreferenced (encVal);
   begin
      Acn_Enc_Boolean_true_pattern (bs, True, pattern);
   end Acn_Enc_NullType_pattern;

   procedure Acn_Dec_NullType_pattern
     (bs : in out Bitstream; decValue : out Asn1NullType; pattern : BitArray;
      Result :    out ASN1_RESULT)
   is
      BoolVal : Boolean;
   begin
      Acn_Dec_Boolean_true_pattern (bs, BoolVal, pattern, Result);
      Result.Success := BoolVal;
      decValue       := (if BoolVal then 0 else 1);
   end Acn_Dec_NullType_pattern;

   procedure Acn_Enc_NullType_pattern2
     (bs : in out Bitstream; pattern : BitArray)
   is
   begin
      Acn_Enc_Boolean_true_pattern (bs, True, pattern);
   end Acn_Enc_NullType_pattern2;

   procedure Acn_Dec_NullType_pattern2
     (bs : in out Bitstream; pattern : BitArray; Result : out ASN1_RESULT)
   is
      BoolVal : Boolean;
   begin
      Acn_Dec_Boolean_true_pattern (bs, BoolVal, pattern, Result);
      Result.Success := BoolVal;
   end Acn_Dec_NullType_pattern2;

   procedure Acn_Enc_NullType (bs : in out Bitstream; encVal : Asn1NullType) is
      pragma Unreferenced (bs);
      pragma Unreferenced (encVal);
   begin
      null;
   end Acn_Enc_NullType;

   procedure Acn_Dec_NullType
     (bs     : in out Bitstream; decValue : out Asn1NullType;
      Result :    out ASN1_RESULT)
   is
      pragma Unreferenced (bs);
   begin
      decValue := 0;
      Result   := ASN1_RESULT'(Success => True, ErrorCode => 0);
   end Acn_Dec_NullType;

   procedure Acn_Enc_String_Ascii_FixSize
     (bs : in out Bitstream; strVal : String)
   is
   begin
      for i in strVal'First .. strVal'Last - 1 loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - strVal'First) * 8);
         BitStream_AppendByte
           (bs, Asn1Byte (CharacterPos (strVal (i))), False);
      end loop;

   end Acn_Enc_String_Ascii_FixSize;

   procedure Acn_Dec_String_Ascii_FixSize
     (bs : in out Bitstream; strVal : in out String; Result : out ASN1_RESULT)
   is
      charIndex : Asn1Byte;
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);
      for i in strVal'First .. strVal'Last - 1 loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - strVal'First) * 8);
         BitStream_DecodeByte (bs, charIndex, Result.Success);
         pragma Assert (Result.Success);
         strVal (i) := Character'Val (Integer (charIndex));
      end loop;
      strVal (strVal'Last) := Standard.Ascii.NUL;
   end Acn_Dec_String_Ascii_FixSize;

   procedure Acn_Enc_String_Ascii_Null_Terminated
     (bs : in out Bitstream; null_characters : OctetBuffer; strVal : String)
   is
      i : Integer := strVal'First;
   begin
      while i <= strVal'Last - 1 and then strVal (i) /= Standard.Ascii.NUL loop
         pragma Loop_Invariant
           (i >= strVal'First and i <= strVal'Last - 1 and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (i - strVal'First) * 8);
         BitStream_AppendByte
           (bs, Asn1Byte (CharacterPos (strVal (i))), False);
         i := i + 1;
      end loop;
      --  encode nullChar
      for i in null_characters'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - null_characters'First) * 8);
         BitStream_AppendByte (bs, null_characters (i), False);
      end loop;
   end Acn_Enc_String_Ascii_Null_Terminated;

   procedure Acn_Dec_String_Ascii_Null_Terminated
     (bs     : in out Bitstream; null_characters : OctetBuffer;
      strVal : in out String; Result : out ASN1_RESULT)
   is
      I : Integer := strVal'First;
      --  ascii code of 'A'. Let's hope that 'A' will never be null Character
      charIndex : Asn1Byte;
      tmp       : OctetBuffer :=
        OctetBuffer'
          (1 => 0, 2 => 0, 3 => 0, 4 => 0, 5 => 0, 6 => 0, 7 => 0, 8 => 0,
           9 => 0, 10 => 0);
   begin
      Result := ASN1_RESULT'(Success => True, ErrorCode => 0);

      --  read null_character_size characters into the tmp buffer
      pragma Assert (tmp'First = 1);
      pragma Assert (tmp'Last = 10);
      pragma Assert (null_characters'First = 1);
      pragma Assert (null_characters'Last <= 10);

      for i in null_characters'Range loop
         pragma Loop_Invariant
           (bs.Current_Bit_Pos =
            bs.Current_Bit_Pos'Loop_Entry + (i - null_characters'First) * 8 and
            i >= 1 and i <= 10);
         BitStream_DecodeByte (bs, charIndex, Result.Success);
         pragma Assert (Result.Success);
         tmp (i + tmp'First - null_characters'First) := charIndex;
      end loop;

      while I <= strVal'Last - 1
        and then
          null_characters (null_characters'First .. null_characters'Last) /=
          tmp
            (tmp'First ..
                 tmp'First + (null_characters'Last - null_characters'First))
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * 8);

         charIndex := tmp (tmp'First);
         for j in null_characters'First .. null_characters'Last - 1 loop
            --  pragma Loop_Invariant (j >= null_characters'First);
            tmp (j + tmp'First - null_characters'First) :=
              tmp (j + 1 + tmp'First - null_characters'First);
         end loop;

         --  BitStream_DecodeByte (bs, digit, Result.Success);
         pragma Assert (null_characters'Last - null_characters'First <= 9);
         BitStream_DecodeByte
           (bs,
            tmp (tmp'First + (null_characters'Last - null_characters'First)),
            Result.Success);
         pragma Assert (Result.Success);

         strVal (I) := Character'Val (Integer (charIndex));

         I := I + 1;
      end loop;

      --  after the longest string the next bytes must be the terminator
      if null_characters (null_characters'First .. null_characters'Last) /=
        tmp (tmp'First ..
             tmp'First + (null_characters'Last - null_characters'First))
      then
         Result :=
           ASN1_RESULT'(Success => False, ErrorCode => ERR_INCORRECT_STREAM);
      end if;

      while I <= strVal'Last loop
         pragma Loop_Invariant (I >= strVal'First and I <= strVal'Last);
         strVal (I) := Standard.Ascii.NUL;
         I          := I + 1;
      end loop;

   end Acn_Dec_String_Ascii_Null_Terminated;

   procedure Acn_Enc_String_Ascii_Internal_Field_Determinant
     (bs                           : in out Bitstream; asn1Min : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : String)
   is
      I : Integer := strVal'First;
   begin
      Enc_ConstraintWholeNumber
        (bs, Asn1Int (getStringSize (strVal)), asn1Min,
         nLengthDeterminantSizeInBits);
      while I <= strVal'Last - 1 and then strVal (I) /= Standard.Ascii.NUL loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * 8);
         BitStream_AppendByte
           (bs, Asn1Byte (CharacterPos (strVal (I))), False);

         I := I + 1;
      end loop;

   end Acn_Enc_String_Ascii_Internal_Field_Determinant;

   procedure Acn_Dec_String_Ascii_Internal_Field_Determinant
     (bs : in out Bitstream; asn1Min : Asn1Int; asn1Max : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : in out String;
      Result                       :    out ASN1_RESULT)
   is
      I         : Integer := strVal'First;
      nSize     : Integer;
      charIndex : Asn1Byte;
   begin
      Result :=
        ASN1_RESULT'(Success => True, ErrorCode => ERR_INCORRECT_STREAM);

      Dec_ConstraintWholeNumberInt
        (bs, nSize, Integer (asn1Min), Integer (asn1Max),
         nLengthDeterminantSizeInBits, Result.Success);

      while Result.Success and then I <= strVal'Last - 1 and then I <= nSize
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * 8);
         BitStream_DecodeByte (bs, charIndex, Result.Success);
         strVal (I) := Character'Val (charIndex);

         I := I + 1;
      end loop;
      while I <= strVal'Last loop
         pragma Loop_Invariant (I >= strVal'First and I <= strVal'Last);
         strVal (I) := Standard.Ascii.NUL;
         I          := I + 1;
      end loop;

   end Acn_Dec_String_Ascii_Internal_Field_Determinant;

   procedure Acn_Enc_String_Ascii_External_Field_Determinant
     (bs : in out Bitstream; strVal : String)
   is
      I : Integer := strVal'First;
   begin
      while I <= strVal'Last - 1 and then strVal (I) /= Standard.Ascii.NUL loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * 8);
         BitStream_AppendByte
           (bs, Asn1Byte (CharacterPos (strVal (I))), False);

         I := I + 1;
      end loop;

   end Acn_Enc_String_Ascii_External_Field_Determinant;

   procedure Acn_Dec_String_Ascii_External_Field_Determinant
     (bs     : in out Bitstream; extSizeDeterminantFld : Asn1Int;
      strVal : in out String; Result : out ASN1_RESULT)
   is
      I         : Integer := strVal'First;
      charIndex : Asn1Byte;
   begin
      Result :=
        ASN1_RESULT'(Success => True, ErrorCode => ERR_INCORRECT_STREAM);

      while Result.Success and then I <= strVal'Last - 1
        and then I <= Integer (extSizeDeterminantFld)
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * 8);
         BitStream_DecodeByte (bs, charIndex, Result.Success);
         strVal (I) := Character'Val (Integer (charIndex));

         I := I + 1;
      end loop;
      while I <= strVal'Last loop
         pragma Loop_Invariant (I >= strVal'First and I <= strVal'Last);
         strVal (I) := Standard.Ascii.NUL;
         I          := I + 1;
      end loop;

   end Acn_Dec_String_Ascii_External_Field_Determinant;

   procedure Acn_Enc_String_CharIndex_External_Field_Determinant
     (bs     : in out Bitstream; charSet : String; nCharSize : Integer;
      strVal :        String)
   is
      I         : Integer := strVal'First;
      charIndex : Integer;
   begin
      while I <= strVal'Last - 1 and then strVal (I) /= Standard.Ascii.NUL loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * nCharSize);

         charIndex := GetZeroBasedCharIndex (strVal (I), charSet);
         Enc_ConstraintWholeNumber (bs, Asn1Int (charIndex), 0, nCharSize);

         I := I + 1;
      end loop;

   end Acn_Enc_String_CharIndex_External_Field_Determinant;

   procedure Acn_Dec_String_CharIndex_External_Field_Determinant
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      extSizeDeterminantFld :        Asn1Int; strVal : out String;
      Result               :    out ASN1_RESULT)
   is
      I         : Integer          := strVal'First;
      charIndex : Integer;
      asn1Max   : constant Integer := charSet'Last - charSet'First;
   begin
      Result :=
        ASN1_RESULT'(Success => True, ErrorCode => ERR_INCORRECT_STREAM);
      strVal := (others => Standard.Ascii.NUL);
      while Result.Success and then I <= strVal'Last - 1
        and then I <= Integer (extSizeDeterminantFld)
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * nCharSize);

         Dec_ConstraintWholeNumberInt
           (bs, charIndex, 0, asn1Max, nCharSize, Result.Success);
         strVal (I) := charSet (charIndex + charSet'First);

         I := I + 1;
      end loop;

      while I <= strVal'Last loop
         pragma Loop_Invariant (I >= strVal'First and I <= strVal'Last);
         strVal (I) := Standard.Ascii.NUL;
         I          := I + 1;
      end loop;

   end Acn_Dec_String_CharIndex_External_Field_Determinant;

   procedure Acn_Enc_String_CharIndex_Internal_Field_Determinant
     (bs      : in out Bitstream; charSet : String; nCharSize : Integer;
      asn1Min :        Asn1Int; nLengthDeterminantSizeInBits : Integer;
      strVal  :        String)
   is
      I         : Integer := strVal'First;
      charIndex : Integer;
   begin
      Enc_ConstraintWholeNumber
        (bs, Asn1Int (getStringSize (strVal)), asn1Min,
         nLengthDeterminantSizeInBits);

      while I <= strVal'Last - 1 and then strVal (I) /= Standard.Ascii.NUL loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * nCharSize);

         charIndex := GetZeroBasedCharIndex (strVal (I), charSet);
         Enc_ConstraintWholeNumber (bs, Asn1Int (charIndex), 0, nCharSize);

         I := I + 1;
      end loop;

   end Acn_Enc_String_CharIndex_Internal_Field_Determinant;

   procedure Acn_Dec_String_CharIndex_Internal_Field_Determinant
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      asn1Min                      :        Asn1Int; asn1Max : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : in out String;
      Result                       :    out ASN1_RESULT)
   is
      I         : Integer := strVal'First;
      nSize     : Integer;
      charIndex : Integer;
   begin
      Result :=
        ASN1_RESULT'(Success => True, ErrorCode => ERR_INCORRECT_STREAM);

      Dec_ConstraintWholeNumberInt
        (bs, nSize, Integer (asn1Min), Integer (asn1Max),
         nLengthDeterminantSizeInBits, Result.Success);

      while Result.Success and then I <= strVal'Last - 1 and then I <= nSize
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * nCharSize);

         Dec_ConstraintWholeNumberInt
           (bs, charIndex, 0, Integer (asn1Max), nCharSize, Result.Success);
         if Result.Success and charIndex + charSet'First <= charSet'Last then
            strVal (I) := charSet (charIndex + charSet'First);
         else
            Result.Success := False;
            strVal (I)     := Standard.Ascii.NUL;
         end if;

         I := I + 1;
      end loop;

      while I <= strVal'Last loop
         pragma Loop_Invariant (I >= strVal'First and I <= strVal'Last);
         strVal (I) := Standard.Ascii.NUL;
         I          := I + 1;
      end loop;

   end Acn_Dec_String_CharIndex_Internal_Field_Determinant;

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize (bs, v, Asn1UInt (MinVal),
             Asn1UInt (MaxVal), nBits, Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSizeUInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize (bs, v, Asn1UInt (MinVal),
             Asn1UInt (MaxVal), nBits, Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSizeUInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize (bs, v, Asn1UInt (MinVal),
             Asn1UInt (MaxVal), nBits, Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSizeUInt32;

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize (bs, v, Asn1Int (MinVal),
             Asn1Int (MaxVal), nBits, Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSizeInt8;

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize (bs, v, Asn1Int (MinVal),
             Asn1Int (MaxVal), nBits, Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSizeInt16;

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; nBits : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize (bs, v, Asn1Int (MinVal),
             Asn1Int (MaxVal), nBits, Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSizeInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_8 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_8UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64 (bs, v,
         Asn1UInt (MinVal), Asn1UInt (MaxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_8 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_8Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64 (bs, v,
         Asn1Int (MinVal), Asn1Int (MaxVal), Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int8;

   procedure Acn_Dec_Int_BCD_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; nNibbles : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nNibbles, Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_BCD_ConstSizeUInt8;

   procedure Acn_Dec_Int_BCD_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; nNibbles : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nNibbles, Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_BCD_ConstSizeUInt16;

   procedure Acn_Dec_Int_BCD_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; nNibbles : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nNibbles, Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_BCD_ConstSizeUInt32;

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt8;

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt16;

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_BCD_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt32;

   procedure Acn_Dec_Int_ASCII_ConstSizeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; minVal : Integer_8;
      maxVal : Integer_8; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_ASCII_ConstSize (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nChars, Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_ASCII_ConstSizeInt8;

   procedure Acn_Dec_Int_ASCII_ConstSizeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; minVal : Integer_16;
      maxVal : Integer_16; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_ASCII_ConstSize (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nChars, Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_ASCII_ConstSizeInt16;

   procedure Acn_Dec_Int_ASCII_ConstSizeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; minVal : Integer_32;
      maxVal : Integer_32; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_ASCII_ConstSize (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nChars, Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_ASCII_ConstSizeInt32;

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_UInt_ASCII_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nChars, Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_UInt_ASCII_ConstSizeUInt8;

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_UInt_ASCII_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nChars, Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_UInt_ASCII_ConstSizeUInt16;

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; nChars : Integer; Result : out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_UInt_ASCII_ConstSize (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nChars, Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_UInt_ASCII_ConstSizeUInt32;

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt8
     (bs : in out Bitstream; IntVal : out Integer_8; minVal : Integer_8;
      maxVal : Integer_8; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Integer_8
      Acn_Dec_Int_ASCII_VarSize_NullTerminated (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nullChars, Result);

      IntVal := Integer_8 (v);
   end Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt8;

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt16
     (bs : in out Bitstream; IntVal : out Integer_16; minVal : Integer_16;
      maxVal : Integer_16; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Integer_16
      Acn_Dec_Int_ASCII_VarSize_NullTerminated (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nullChars, Result);

      IntVal := Integer_16 (v);
   end Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt16;

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt32
     (bs : in out Bitstream; IntVal : out Integer_32; minVal : Integer_32;
      maxVal : Integer_32; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1Int;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Integer_32
      Acn_Dec_Int_ASCII_VarSize_NullTerminated (bs, v, Asn1Int (minVal),
             Asn1Int (maxVal), nullChars, Result);

      IntVal := Integer_32 (v);
   end Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt32;

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Unsigned_8
      Acn_Dec_UInt_ASCII_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nullChars, Result);

      IntVal := Unsigned_8 (v);
   end Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt8;

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Unsigned_16
      Acn_Dec_UInt_ASCII_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nullChars, Result);

      IntVal := Unsigned_16 (v);
   end Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt16;

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT)
   is
      v : Asn1UInt;
   begin
      --  v is in minVal .. maxVal (Post), so it fits Unsigned_32
      Acn_Dec_UInt_ASCII_VarSize_NullTerminated (bs, v, Asn1UInt (minVal),
             Asn1UInt (maxVal), nullChars, Result);

      IntVal := Unsigned_32 (v);
   end Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt; total_bytes : Integer) with
      Pre => total_bytes >= 0 and then total_bytes <= Asn1UInt'Size / 8
      and then bs.Current_Bit_Pos < Natural'Last - total_bytes * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - total_bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + total_bytes * 8
      and then (if total_bytes * 8 < Asn1UInt'Size then
                  IntVal < Shift_Left (Asn1UInt (1), total_bytes * 8));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt; total_bytes : Integer)
   is
      encVal : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, encVal, total_bytes);
      if total_bytes * 8 < Asn1UInt'Size then
         IntVal :=
           encVal and (Shift_Left (Asn1UInt (1), total_bytes * 8) - 1);
      else
         IntVal := encVal;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange;

   --  Two's complement value of the nBits-bit pattern raw.
   function Twos_Complement_Value
     (raw : Asn1UInt; nBits : Integer) return Asn1Int with
      Pre => nBits > 0 and then nBits <= Asn1UInt'Size
      and then (if nBits < Asn1UInt'Size then
                  raw < Shift_Left (Asn1UInt (1), nBits)),
      Post => (if nBits < Asn1UInt'Size then
                 Twos_Complement_Value'Result >=
                   -Asn1Int (Shift_Left (Asn1UInt (1), nBits - 1))
                 and then Twos_Complement_Value'Result <
                   Asn1Int (Shift_Left (Asn1UInt (1), nBits - 1)));

   function Twos_Complement_Value
     (raw : Asn1UInt; nBits : Integer) return Asn1Int
   is
      half : Asn1UInt;
   begin
      if nBits = Asn1UInt'Size then
         return To_Int (raw);
      end if;
      half := Shift_Left (Asn1UInt (1), nBits - 1);
      pragma Assert (Shift_Left (Asn1UInt (1), nBits) = half + half);
      if raw < half then
         return Asn1Int (raw);
      end if;
      return Asn1Int (raw - half) - Asn1Int (half);
   end Twos_Complement_Value;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt;
      nSizeInBits : Integer)
   is
      encVal  : Asn1UInt;
      success : Boolean;
   begin
      BitStream_Decode_Non_Negative_Integer
        (bs, encVal, nSizeInBits, success);
      pragma Assert (success);
      --  the value has nSizeInBits bits; the mask states it for the
      --  prover
      if nSizeInBits < Asn1UInt'Size then
         IntVal := encVal and (Shift_Left (Asn1UInt (1), nSizeInBits) - 1);
      else
         IntVal := encVal;
      end if;
   end Acn_Dec_Int_PositiveInteger_ConstSize_FullRange;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, IntVal, 8);
   end Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRangeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange (bs, v);
      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRangeUInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, IntVal, 16);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRange;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRange (bs, v);
      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRangeUInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
        (bs, IntVal, 2);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRange;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRange (bs, v);
      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRangeUInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, IntVal, 32);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRange;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRange (bs, v);
      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRangeUInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
        (bs, IntVal, 4);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRange;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRange (bs, v);
      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRangeUInt32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
      success : Boolean;
   begin
      bs.Current_Bit_Pos := bs.Current_Bit_Pos + (64 - Asn1UInt'Size);
      Dec_UInt (bs, Asn1UInt'Size / 8, IntVal, success);
      pragma Assert (success);
   end Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64_FullRange;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt)
   is
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, IntVal, Asn1UInt'Size / 8);
      bs.Current_Bit_Pos := bs.Current_Bit_Pos + (64 - Asn1UInt'Size);
   end Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64_FullRange;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; nBits : Integer)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, v, nBits);
      IntVal := Unsigned_8 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; nBits : Integer)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, v, nBits);
      IntVal := Unsigned_16 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; nBits : Integer)
   is
      v : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, v, nBits);
      IntVal := Unsigned_32 (v);
   end Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int;
      nSizeInBits : Integer)
   is
      raw : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_FullRange (bs, raw, nSizeInBits);
      IntVal := Twos_Complement_Value (raw, nSizeInBits);
   end Acn_Dec_Int_TwosComplement_ConstSize_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, IntVal, 8);
   end Acn_Dec_Int_TwosComplement_ConstSize_8_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8_FullRangeInt8
     (bs : in out Bitstream; IntVal : out Integer_8)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_8_FullRange (bs, v);
      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_8_FullRangeInt8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, IntVal, 16);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRange (bs, v);
      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRangeInt16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
      raw : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
        (bs, raw, 2);
      IntVal := Twos_Complement_Value (raw, 16);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRange;

   procedure
     Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRange (bs, v);
      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRangeInt16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, IntVal, 32);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRange (bs, v);
      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRangeInt32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
      raw : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N_FullRange
        (bs, raw, 4);
      IntVal := Twos_Complement_Value (raw, 32);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRange;

   procedure
     Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRange (bs, v);
      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRangeInt32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
      raw     : Asn1UInt;
      success : Boolean;
   begin
      bs.Current_Bit_Pos := bs.Current_Bit_Pos + (64 - Asn1UInt'Size);
      Dec_UInt (bs, Asn1UInt'Size / 8, raw, success);
      pragma Assert (success);
      IntVal := To_Int (raw);
   end Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int)
   is
      raw : Asn1UInt;
   begin
      Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N0
        (bs, raw, Asn1UInt'Size / 8);
      IntVal := To_Int (raw);
      bs.Current_Bit_Pos := bs.Current_Bit_Pos + (64 - Asn1UInt'Size);
   end Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64_FullRange;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; nBits : Integer)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, v, nBits);
      IntVal := Integer_8 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; nBits : Integer)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, v, nBits);
      IntVal := Integer_16 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; nBits : Integer)
   is
      v : Asn1Int;
   begin
      Acn_Dec_Int_TwosComplement_ConstSize_FullRange (bs, v, nBits);
      IntVal := Integer_32 (v);
   end Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt32;

   procedure Acn_Dec_String_CharIndex_External_Field_Determinant_FullRange
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      extSizeDeterminantFld :        Asn1Int; strVal : out String)
   is
      I         : Integer          := strVal'First;
      charIndex : Asn1UInt;
   begin
      strVal := (others => Standard.Ascii.NUL);
      while I <= strVal'Last - 1
        and then I <= Integer (extSizeDeterminantFld)
      loop
         pragma Loop_Invariant
           (I >= strVal'First and I <= strVal'Last and
            bs.Current_Bit_Pos =
              bs.Current_Bit_Pos'Loop_Entry + (I - strVal'First) * nCharSize);
         Acn_Dec_Int_PositiveInteger_ConstSize_FullRange
           (bs, charIndex, nCharSize);
         strVal (I) := charSet (Integer (charIndex) + charSet'First);
         I := I + 1;
      end loop;
   end Acn_Dec_String_CharIndex_External_Field_Determinant_FullRange;
end adaasn1rtl.encoding.acn;

with Board_Config; use Board_Config;

package adaasn1rtl.encoding.acn with
   Spark_Mode
is

   --  ============================================================
   --  ACN Deferred Patching — types and helpers
   --  Used when --acn-v2 is enabled. Mirrors the C runtime in
   --  asn1crt/asn1crt_encoding_acn.h: AcnBitStreamPos,
   --  AcnInsertedFieldRef, Acn_BitStream_GetPos/SetPos,
   --  Acn_BitStream_DistanceInBytes/DistanceInBits.
   --  ============================================================

   --  Position in a Bitstream: just the bit-position (Ada Bitstream
   --  uses a single Current_Bit_Pos field, simpler than C's
   --  byte+bit pair).
   type AcnBitStreamPos is record
      Bit_Pos : Natural := 0;
   end record;

   --  Reference to an ACN-inserted field that will be patched later.
   --  Is_Set + Value enable consistency checking for shared
   --  determinants (the same determinant patched by multiple sites
   --  must produce the same value).
   --  In_Stream: the field is in the stream (encode: set by InitDet;
   --  decode: set by the generated code where the field is read).
   --  False (the default) when the component holding the field is
   --  absent: a PatchDet then writes nothing.
   AcnDet_Str_Max : constant := 256;
   subtype AcnDet_Str_Index is Positive range 1 .. AcnDet_Str_Max;
   subtype AcnDet_Str is String (AcnDet_Str_Index);

   type AcnInsertedFieldRef is record
      Pos       : AcnBitStreamPos := (Bit_Pos => 0);
      Is_Set    : Boolean         := False;
      In_Stream : Boolean         := False;
      Value     : Asn1UInt        := 0;
      Str_Value : AcnDet_Str      := (others => NUL);
   end record;

   function Acn_BitStream_GetPos (bs : Bitstream) return AcnBitStreamPos is
     ((Bit_Pos => bs.Current_Bit_Pos))
   with
      Post => Acn_BitStream_GetPos'Result.Bit_Pos = bs.Current_Bit_Pos;

   procedure Acn_BitStream_SetPos
     (bs : in out Bitstream; p : AcnBitStreamPos) with
      Depends => (bs => (bs, p)),
      Pre     => bs.Size_In_Bytes < Positive'Last / 8
      and then p.Bit_Pos <= bs.Size_In_Bytes * 8,
      Post    => bs.Current_Bit_Pos = p.Bit_Pos
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old;

   function Acn_BitStream_DistanceInBytes
     (Start_Pos, End_Pos : AcnBitStreamPos) return Asn1UInt is
     (Asn1UInt ((End_Pos.Bit_Pos - Start_Pos.Bit_Pos + 7) / 8))
   with
      Pre => End_Pos.Bit_Pos >= Start_Pos.Bit_Pos
      and then End_Pos.Bit_Pos <= Natural'Last - 7;

   function Acn_BitStream_DistanceInBits
     (Start_Pos, End_Pos : AcnBitStreamPos) return Asn1UInt is
     (Asn1UInt (End_Pos.Bit_Pos - Start_Pos.Bit_Pos))
   with
      Pre => End_Pos.Bit_Pos >= Start_Pos.Bit_Pos;

   --  --- Deferred Init/Patch encoders (representative U8 pair) ---
   --  PatchDet writes at det.Pos, then restores Current_Bit_Pos. The saved
   --  cursor may be at stream end; only the slot needs write space.

   procedure Acn_InitDet_U8
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U8
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => V <= Asn1UInt (Asn1Byte'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  --- Batch A: U16/U32/U64 big-endian and little-endian pairs ---

   procedure Acn_InitDet_U16_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U16_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => V <= Asn1UInt (Interfaces.Unsigned_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 16
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_U32_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U32_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => V <= Asn1UInt (Interfaces.Unsigned_32'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 32
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_U64_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U64_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 64
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_U16_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U16_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => V <= Asn1UInt (Interfaces.Unsigned_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 16
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_U32_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U32_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => V <= Asn1UInt (Interfaces.Unsigned_32'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 32
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_U64_LE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_U64_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 64
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  --- Batch B: I8/I16/I32/I64 BE (signed two's complement) pairs ---
   --  PatchDet takes V : Asn1UInt; the bit pattern is reinterpreted via To_Int
   --  before calling the signed inner encoder.

   procedure Acn_InitDet_I8
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_I8
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => To_Int (V) >= NV (8) and then To_Int (V) <= PV (8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_I16_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_I16_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => To_Int (V) >= NV (16) and then To_Int (V) <= PV (16)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 16
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_I32_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_I32_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => To_Int (V) >= NV (32) and then To_Int (V) <= PV (32)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 32
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_I64_BE
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_I64_BE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - 64
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  --- Batch C: BOOL1 (single-bit) pair ---
   --  Inner primitive is BitStream_AppendBit; Pre/Post operate on a 1-bit
   --  granularity. PatchDet encodes (V /= 0) as the bit value.

   procedure Acn_InitDet_BOOL1
     (bs : in out Bitstream; det : in out AcnInsertedFieldRef) with
      Depends => (bs => bs, det => (det, bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < bs.Size_In_Bytes * 8,
      Post    => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 1
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_BOOL1
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos < bs.Size_In_Bytes * 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  --- Batch D: parametric ConstSize and TwosComplement_ConstSize pairs ---
   --  PatchDet writes bit-by-bit via BitStream_AppendBit (loop), to avoid
   --  AppendPartialByte clobbering adjacent bits already written by the
   --  encoders that ran between the matching InitDet and PatchDet sites.

   --  nBits = 0: a determinant encoded in 0 bits (a one-item ENUMERATED,
   --  a [size 0] length); nothing is written, PatchDet records V only.

   procedure Acn_InitDet_ConstSize
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer) with
      Pre  => nBits >= 0 and then nBits < Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => nBits >= 0 and then nBits < Asn1UInt'Size
      and then (nBits = 0 or else V <= max_value_with_n_bits (nBits))
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_InitDet_TwosComplement_ConstSize
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer) with
      Pre  => nBits >= 2 and then nBits < Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_TwosComplement_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => nBits >= 2 and then nBits < Asn1UInt'Size
      and then To_Int (V) >= NV (nBits)
      and then To_Int (V) <= PV (nBits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  --- Batch E: IA5String_FixSize pair (7 bits per char, nested loops) ---
   --  Saves the encoded string in det.Str_Value for consistency check.

   procedure Acn_InitDet_IA5String_FixSize
     (bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nChars :        Natural) with
      Pre  => nChars >= 1
      and then nChars <= AcnDet_Str_Max
      and then nChars < Natural'Last / 7
      and then bs.Current_Bit_Pos < Natural'Last - nChars * 7
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nChars * 7,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nChars * 7
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_IA5String_FixSize
     (strVal :        String;
      bs     : in out Bitstream;
      nChars :        Natural;
      det    : in out AcnInsertedFieldRef;
      result :    out ASN1_RESULT) with
      Pre  => nChars >= 1
      and then nChars <= AcnDet_Str_Max
      and then nChars < Natural'Last / 7
      and then strVal'First >= 1
      and then strVal'Last < Natural'Last
      and then strVal'Length >= nChars
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nChars * 7
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old then result.Success);

   --  --- Batch F (Issue 306): a determinant written from an encoding the
   --  generated code computed (an IA5String field of any class but uPER
   --  fixed size with the full alphabet). encTable holds one entry of
   --  (nBits + 7) / 8 octets per value of the field, the bits MSB first;
   --  tag (the index of the value) is kept in det.Value for the consistency
   --  check: a later patch with another tag fails.

   AcnDet_Bits_Max : constant := 16_384;
   AcnDet_Tag_Max  : constant := 65_535;

   procedure Acn_InitDet_Bits
     (bs    : in out Bitstream;
      det   : in out AcnInsertedFieldRef;
      nBits :        Integer) with
      Pre  => nBits >= 0 and then nBits <= AcnDet_Bits_Max
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos.Bit_Pos = bs.Current_Bit_Pos'Old
      and then det.Is_Set = False
      and then det.In_Stream
      and then det.Value = 0;

   procedure Acn_PatchDet_Bits
     (tag      :        Asn1UInt;
      encTable :        OctetBuffer;
      nBits    :        Integer;
      bs       : in out Bitstream;
      det      : in out AcnInsertedFieldRef;
      result   :    out ASN1_RESULT) with
      Pre  => nBits >= 0 and then nBits <= AcnDet_Bits_Max
      and then tag <= AcnDet_Tag_Max
      and then encTable'First = 0
      and then encTable'Last < Natural'Last
      and then Natural (tag) * ((nBits + 7) / 8) + (nBits + 7) / 8 <=
        encTable'Length
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = tag
                then result.Success
                  and then (not det.Is_Set or else det.Value = tag));

   --  --- Batch G (Issue 470): fixed-size encodings patched by the field's own
   --  encoder at det.Pos: BCD, ASCII (unsigned, signed), two's complement
   --  little-endian. The slot is reserved by Acn_InitDet_Bits; nBits is its
   --  width.

   procedure Acn_PatchDet_BCD_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => nBits >= 4 and then nBits mod 4 = 0
      and then nBits / 4 < Max_Int_Digits
      and then V < Powers_of_10 (nBits / 4)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_PatchDet_UInt_ASCII_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => nBits >= 8 and then nBits mod 8 = 0
      and then nBits / 8 < Max_Int_Digits
      and then V < Powers_of_10 (nBits / 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_PatchDet_Int_ASCII_ConstSize
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => nBits >= 16 and then nBits <= 400 and then nBits mod 8 = 0
      and then Get_number_of_digits (abs_value (To_Int (V))) < nBits / 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   procedure Acn_PatchDet_TwosComplement_LE
     (V      :        Asn1UInt;
      bs     : in out Bitstream;
      det    : in out AcnInsertedFieldRef;
      nBits  :        Integer;
      result :    out ASN1_RESULT) with
      Pre  => (nBits = 16 or else nBits = 32 or else nBits = 64)
      and then (nBits > Asn1UInt'Size
                or else (To_Int (V) >= NV (nBits)
                         and then To_Int (V) <= PV (nBits)))
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then det.Pos.Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old
      and then bs.Size_In_Bytes = bs.Size_In_Bytes'Old
      and then det.Pos = det.Pos'Old
      and then (if not det.Is_Set'Old or else det.Value'Old = V
                then result.Success
                  and then (not det.Is_Set or else det.Value = V));

   --  ============================================================
   --  Original ACN encoders/decoders follow.
   --  ============================================================

   procedure Acn_Enc_Int_PositiveInteger_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; sizeInBits : Integer) with
      Depends => (bs => (bs, IntVal, sizeInBits)),
      --  a field of 0 bits writes nothing whatever the value (Issue 478: the
      --  mapping-function result of a pos-int, size 0 field), as in C
      Pre     => sizeInBits >= 0 and then sizeInBits < Asn1UInt'Size
      and then (sizeInBits = 0 or else IntVal <= 2**sizeInBits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - sizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - sizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + sizeInBits;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_8
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 8
      and then IntVal <= Asn1UInt (Asn1Byte'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then IntVal <= Asn1UInt (Interfaces.Unsigned_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then IntVal <= Asn1UInt (Interfaces.Unsigned_32'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then IntVal <= Asn1UInt (Interfaces.Unsigned_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then IntVal <= Asn1UInt (Interfaces.Unsigned_32'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Enc_Int_PositiveInteger_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8);

   type Asn1Int_ARRAY_2_64 is array (2 .. 64) of Asn1Int;

   function PV (i : Integer) return Asn1Int is
     (Asn1Int (Shift_Left (Asn1UInt (1), i - 1) - 1)) with
      Pre => i >= 2 and i <= Asn1UInt'Size;

   function NV (i : Integer) return Asn1Int is (-PV (i) - 1) with
      Pre => i >= 2 and i <= Asn1UInt'Size;

--     PV : constant Asn1Int_ARRAY_2_64 :=
--       Asn1Int_ARRAY_2_64'
--         (2  => Asn1Int (1),
--          3  => Asn1Int (3),
--          4  => Asn1Int (7),
--          5  => Asn1Int (15),
--          6  => Asn1Int (31),
--          7  => Asn1Int (63),
--          8  => Asn1Int (127),
--          9  => Asn1Int (255),
--          10 => Asn1Int (511),
--          11 => Asn1Int (1023),
--          12 => Asn1Int (2047),
--          13 => Asn1Int (4095),
--          14 => Asn1Int (8191),
--          15 => Asn1Int (16383),
--          16 => Asn1Int (32767),
--          17 => Asn1Int (65535),
--          18 => Asn1Int (131071),
--          19 => Asn1Int (262143),
--          20 => Asn1Int (524287),
--          21 => Asn1Int (1048575),
--          22 => Asn1Int (2097151),
--          23 => Asn1Int (4194303),
--          24 => Asn1Int (8388607),
--          25 => Asn1Int (16777215),
--          26 => Asn1Int (33554431),
--          27 => Asn1Int (67108863),
--          28 => Asn1Int (134217727),
--          29 => Asn1Int (268435455),
--          30 => Asn1Int (536870911),
--          31 => Asn1Int (1073741823),
--          32 => Asn1Int (2147483647),
--          33 => Asn1Int (4294967295),
--          34 => Asn1Int (8589934591),
--          35 => Asn1Int (17179869183),
--          36 => Asn1Int (34359738367),
--          37 => Asn1Int (68719476735),
--          38 => Asn1Int (137438953471),
--          39 => Asn1Int (274877906943),
--          40 => Asn1Int (549755813887),
--          41 => Asn1Int (1099511627775),
--          42 => Asn1Int (2199023255551),
--          43 => Asn1Int (4398046511103),
--          44 => Asn1Int (8796093022207),
--          45 => Asn1Int (17592186044415),
--          46 => Asn1Int (35184372088831),
--          47 => Asn1Int (70368744177663),
--          48 => Asn1Int (140737488355327),
--          49 => Asn1Int (281474976710655),
--          50 => Asn1Int (562949953421311),
--          51 => Asn1Int (1125899906842623),
--          52 => Asn1Int (2251799813685247),
--          53 => Asn1Int (4503599627370495),
--          54 => Asn1Int (9007199254740991),
--          55 => Asn1Int (18014398509481983),
--          56 => Asn1Int (36028797018963967),
--          57 => Asn1Int (72057594037927935),
--          58 => Asn1Int (144115188075855871),
--          59 => Asn1Int (288230376151711743),
--          60 => Asn1Int (576460752303423487),
--          61 => Asn1Int (1152921504606846975),
--          62 => Asn1Int (2305843009213693951),
--          63 => Asn1Int (4611686018427387903),
--          64 => Asn1Int (9223372036854775807));
--     NV : constant Asn1Int_ARRAY_2_64 :=
--       Asn1Int_ARRAY_2_64'
--         (2  => Asn1Int (-2),
--          3  => Asn1Int (-4),
--          4  => Asn1Int (-8),
--          5  => Asn1Int (-16),
--          6  => Asn1Int (-32),
--          7  => Asn1Int (-64),
--          8  => Asn1Int (-128),
--          9  => Asn1Int (-256),
--          10 => Asn1Int (-512),
--          11 => Asn1Int (-1024),
--          12 => Asn1Int (-2048),
--          13 => Asn1Int (-4096),
--          14 => Asn1Int (-8192),
--          15 => Asn1Int (-16384),
--          16 => Asn1Int (-32768),
--          17 => Asn1Int (-65536),
--          18 => Asn1Int (-131072),
--          19 => Asn1Int (-262144),
--          20 => Asn1Int (-524288),
--          21 => Asn1Int (-1048576),
--          22 => Asn1Int (-2097152),
--          23 => Asn1Int (-4194304),
--          24 => Asn1Int (-8388608),
--          25 => Asn1Int (-16777216),
--          26 => Asn1Int (-33554432),
--          27 => Asn1Int (-67108864),
--          28 => Asn1Int (-134217728),
--          29 => Asn1Int (-268435456),
--          30 => Asn1Int (-536870912),
--          31 => Asn1Int (-1073741824),
--          32 => Asn1Int (-2147483648),
--          33 => Asn1Int (-4294967296),
--          34 => Asn1Int (-8589934592),
--          35 => Asn1Int (-17179869184),
--          36 => Asn1Int (-34359738368),
--          37 => Asn1Int (-68719476736),
--          38 => Asn1Int (-137438953472),
--          39 => Asn1Int (-274877906944),
--          40 => Asn1Int (-549755813888),
--          41 => Asn1Int (-1099511627776),
--          42 => Asn1Int (-2199023255552),
--          43 => Asn1Int (-4398046511104),
--          44 => Asn1Int (-8796093022208),
--          45 => Asn1Int (-17592186044416),
--          46 => Asn1Int (-35184372088832),
--          47 => Asn1Int (-70368744177664),
--          48 => Asn1Int (-140737488355328),
--          49 => Asn1Int (-281474976710656),
--          50 => Asn1Int (-562949953421312),
--          51 => Asn1Int (-1125899906842624),
--          52 => Asn1Int (-2251799813685248),
--          53 => Asn1Int (-4503599627370496),
--          54 => Asn1Int (-9007199254740992),
--          55 => Asn1Int (-18014398509481984),
--          56 => Asn1Int (-36028797018963968),
--          57 => Asn1Int (-72057594037927936),
--          58 => Asn1Int (-144115188075855872),
--          59 => Asn1Int (-288230376151711744),
--          60 => Asn1Int (-576460752303423488),
--          61 => Asn1Int (-1152921504606846976),
--          62 => Asn1Int (-2305843009213693952),
--          63 => Asn1Int (-4611686018427387904),
--          64 => Asn1Int (-9223372036854775808));

   procedure Acn_Enc_Int_TwosComplement_ConstSize
     (bs : in out Bitstream; IntVal : Asn1Int; sizeInBits : Natural) with
      Depends => (bs => (bs, IntVal, sizeInBits)),
      Pre     => sizeInBits >= 2 and then sizeInBits < Asn1UInt'Size
      and then IntVal >= NV (sizeInBits) and then IntVal <= PV (sizeInBits)
      and then bs.Current_Bit_Pos < Natural'Last - sizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - sizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + sizeInBits;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_8
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal >= NV (8) and then IntVal <= PV (8)
      and then bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal >= NV (16) and then IntVal <= PV (16)
      and then bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal >= NV (32) and then IntVal <= PV (32)
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 16
      and then IntVal <= Asn1Int (Interfaces.Unsigned_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Enc_Int_TwosComplement_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1Int'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - (Asn1Int'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1Int'Size + 8);

   procedure Acn_Enc_Int_BCD_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; nNibbles : Integer) with
      Depends => (bs => (bs, IntVal, nNibbles)),
      Pre     => nNibbles >= 1 and then nNibbles < Max_Int_Digits
      and then IntVal < Powers_of_10 (nNibbles)
      and then bs.Current_Bit_Pos < Natural'Last - 4 * nNibbles
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 4 * nNibbles,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 4 * nNibbles;

   procedure Acn_Enc_Int_BCD_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 4 * (Max_Int_Digits + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 4 * (Max_Int_Digits + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * (Max_Int_Digits + 1);

   procedure Acn_Enc_Int_ASCII_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal > -Asn1Int (Powers_of_10 (Max_Int_Digits - 2))
      and then Asn1UInt (abs IntVal) < Powers_of_10 (Max_Int_Digits - 2)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (Max_Int_Digits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits);

   procedure Acn_Enc_UInt_ASCII_VarSize_LengthEmbedded
     (bs : in out Bitstream; IntVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal)),
      Pre     => IntVal < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (Max_Int_Digits + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + 1);

   procedure Acn_Enc_Int_ASCII_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1Int; nullChars : OctetBuffer) with
      Depends => (bs => (bs, IntVal, nullChars)),
      Pre     => nullChars'Length <= 100
      and then bs.Current_Bit_Pos <
        Natural'Last -
          8 *
            (Get_number_of_digits (abs_value (IntVal)) + nullChars'Length + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          8 *
            (Get_number_of_digits (abs_value (IntVal)) + nullChars'Length + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          8 *
            (Get_number_of_digits (abs_value (IntVal)) + nullChars'Length + 1);

   procedure Acn_Enc_UInt_ASCII_VarSize_NullTerminated
     (bs : in out Bitstream; IntVal : Asn1UInt; nullChars : OctetBuffer) with
      Depends => (bs => (bs, IntVal, nullChars)),
      Pre     => nullChars'Length <= 100
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Get_number_of_digits (IntVal) + nullChars'Length)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          8 * (Get_number_of_digits (IntVal) + nullChars'Length),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          8 * (Get_number_of_digits (IntVal) + nullChars'Length);

   procedure Acn_Dec_Int_PositiveInteger_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal : Asn1UInt; nSizeInBits : Integer; Result : out ASN1_RESULT) with
      Pre => nSizeInBits >= 0 and then nSizeInBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nSizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nSizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nSizeInBits and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));
   procedure Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      Result :    out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - (8 * 8 + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - (8 * 8 + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (8 * 8 + 8) and
      ((Result.Success and IntVal >= minVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal : Asn1Int; nSizeInBits : Integer; Result : out ASN1_RESULT) with
      Pre => nSizeInBits >= 0 and then nSizeInBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nSizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nSizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nSizeInBits and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; Result : out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded
     (bs     : in out Bitstream; IntVal : out Asn1Int;
      Result :    out ASN1_RESULT) with
      Pre => bs.Current_Bit_Pos < Natural'Last - (Asn1Int'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - (Asn1Int'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1Int'Size + 8);

   procedure Acn_Dec_Int_BCD_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :    Asn1UInt; nNibbles : Integer; Result : out ASN1_RESULT) with
      Pre => nNibbles >= 1 and then nNibbles <= Max_Int_Digits - 1
      and then minVal <= maxVal and then maxVal <= Powers_of_10 (nNibbles) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * nNibbles
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 4 * nNibbles,
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * nNibbles and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; Result : out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then maxVal <= Powers_of_10 (Max_Int_Digits - 1) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * (Max_Int_Digits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 4 * (Max_Int_Digits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * (Max_Int_Digits) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Enc_Int_ASCII_ConstSize
     (bs : in out Bitstream; IntVal : Asn1Int; nChars : Integer) with
      Depends => (bs => (bs, IntVal, nChars)),
      Pre     => nChars >= Get_number_of_digits (abs_value (IntVal)) + 1
      and then nChars <= 50
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars);

   procedure Acn_Dec_Int_ASCII_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 2 and then nChars <= Max_Int_Digits
      and then minVal <= maxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Enc_UInt_ASCII_ConstSize
     (bs : in out Bitstream; IntVal : Asn1UInt; nChars : Integer) with
      Depends => (bs => (bs, IntVal, nChars)),
      Pre     => nChars >= 1 and then nChars <= Max_Int_Digits - 1
      and then IntVal < Powers_of_10 (nChars)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars);

   procedure Acn_Dec_UInt_ASCII_ConstSize
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :    Asn1UInt; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 1 and then nChars <= 20 and then minVal <= maxVal
      and then maxVal < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1UInt; minVal : Asn1UInt;
      maxVal :        Asn1UInt; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length <= 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminated
     (bs     : in out Bitstream; IntVal : out Asn1Int; minVal : Asn1Int;
      maxVal :        Asn1Int; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length < 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length + 1)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Enc_Real_IEEE754_32_big_endian
     (bs : in out Bitstream; RealVal : Asn1Real) with
      Depends => (bs => (bs, RealVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Real_IEEE754_32_big_endian
     (bs     : in out Bitstream; RealVal : out Asn1Real;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => Result.Success and
      bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Real_IEEE754_32_big_endian_fp32
     (bs     : in out Bitstream; RealVal : out Standard.Float;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Real_IEEE754_64_big_endian
     (bs : in out Bitstream; RealVal : Asn1Real) with
      Depends => (bs => (bs, RealVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   --  Fails (ERR_INCORRECT_STREAM) only where Asn1Real is Float and the value
   --  does not fit (msp430 board).
   procedure Acn_Dec_Real_IEEE754_64_big_endian
     (bs     : in out Bitstream; RealVal : out Asn1Real;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => (if Asn1Real'Digits >= Long_Float'Digits then Result.Success)
      and
      bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Enc_Real_IEEE754_32_little_endian
     (bs : in out Bitstream; RealVal : Asn1Real) with
      Depends => (bs => (bs, RealVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Real_IEEE754_32_little_endian
     (bs     : in out Bitstream; RealVal : out Asn1Real;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => Result.Success and
      bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Real_IEEE754_32_little_endian_fp32
     (bs     : in out Bitstream; RealVal : out Standard.Float;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Enc_Real_IEEE754_64_little_endian
     (bs : in out Bitstream; RealVal : Asn1Real) with
      Depends => (bs => (bs, RealVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   --  Fails (ERR_INCORRECT_STREAM) only where Asn1Real is Float and the value
   --  does not fit (msp430 board).
   procedure Acn_Dec_Real_IEEE754_64_little_endian
     (bs     : in out Bitstream; RealVal : out Asn1Real;
      Result :    out ASN1_RESULT) with
      Depends => ((Result, bs, RealVal) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => (if Asn1Real'Digits >= Long_Float'Digits then Result.Success)
      and
      bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   --  REAL encoded as scaled integer.
   --  The REAL range [a, b] is mapped linearly onto the integer range
   --  [IntMin, IntMax]:
   --     encoded = round((RealVal - Low) / Scale) + IntMin
   --     real    = Low + (encoded - IntMin) * Scale
   --  where Low = a and Scale = (b - a) / (IntMax - IntMin) are computed by
   --  the compiler.  Rounding is half away from zero ('Rounding attribute).
   --  Out-of-range inputs are clamped to the integer range (constraint
   --  validity is checked separately by the generated code).

   function Acn_Real2ScaledUInt
     (RealVal : Asn1Real; Low : Asn1Real; Scale : Asn1Real;
      UIntMax : Asn1UInt) return Asn1UInt with
      Pre  => Scale > 0.0,
      Post => Acn_Real2ScaledUInt'Result <= UIntMax;

   function Acn_Real2ScaledSInt
     (RealVal : Asn1Real; Low : Asn1Real; Scale : Asn1Real; IntMin : Asn1Int;
      IntMax  : Asn1Int) return Asn1Int with
      Pre  => Scale > 0.0 and then IntMin <= IntMax,
      Post => Acn_Real2ScaledSInt'Result >= IntMin
      and Acn_Real2ScaledSInt'Result <= IntMax;

   function Acn_ScaledUInt2Real
     (IntVal : Asn1UInt; Low : Asn1Real; Scale : Asn1Real) return Asn1Real;

   function Acn_ScaledSInt2Real
     (IntVal : Asn1Int; Low : Asn1Real; Scale : Asn1Real; IntMin : Asn1Int)
      return Asn1Real;

   procedure Acn_Enc_Boolean_true_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; pattern : BitArray) with
      Depends => (bs => (bs, BoolVal, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Dec_Boolean_true_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean; pattern : BitArray;
      Result :    out ASN1_RESULT) with
      Pre => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => Result.Success and
      bs.Current_Bit_Pos =
        bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Enc_Boolean_false_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; pattern : BitArray) with
      Depends => (bs => (bs, BoolVal, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Dec_Boolean_false_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean; pattern : BitArray;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, BoolVal, Result) => (bs, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => Result.Success and
      bs.Current_Bit_Pos =
        bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Enc_Boolean_true_false_pattern
     (bs : in out Bitstream; BoolVal : Asn1Boolean; true_pattern :
      BitArray; false_pattern : BitArray) with
      Depends => (bs => (bs, BoolVal, true_pattern, false_pattern)),
      Pre     => true_pattern'Last >= true_pattern'First
      and then true_pattern'First = false_pattern'First
      and then true_pattern'Last = false_pattern'Last
      and then true_pattern'Last - true_pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (true_pattern'Last - true_pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (true_pattern'Last - true_pattern'First + 1),
      Post => bs.Current_Bit_Pos =
       bs.Current_Bit_Pos'Old + (true_pattern'Last - true_pattern'First + 1);

   procedure Acn_Dec_Boolean_true_false_pattern
     (bs     : in out Bitstream; BoolVal : out Asn1Boolean;
      true_pattern : BitArray;
      false_pattern : BitArray;
      Result :    out ASN1_RESULT) with
      Pre => true_pattern'Last >= true_pattern'First
      and then true_pattern'First = false_pattern'First
      and then true_pattern'Last = false_pattern'Last
      and then true_pattern'Last - true_pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (true_pattern'Last - true_pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (true_pattern'Last - true_pattern'First + 1),
      Post =>
      bs.Current_Bit_Pos =
        bs.Current_Bit_Pos'Old + (true_pattern'Last - true_pattern'First + 1);

   procedure Acn_Enc_NullType_pattern
     (bs : in out Bitstream; encVal : Asn1NullType; pattern : BitArray) with
      Pre => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Dec_NullType_pattern
     (bs : in out Bitstream; decValue : out Asn1NullType; pattern : BitArray;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, decValue, Result) => (bs, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Enc_NullType_pattern2
     (bs : in out Bitstream; pattern : BitArray) with
      Depends => (bs => (bs, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Dec_NullType_pattern2
     (bs : in out Bitstream; pattern : BitArray; Result : out ASN1_RESULT) with
      Depends => ((bs, Result) => (bs, pattern)),
      Pre     => pattern'Last >= pattern'First
      and then pattern'Last - pattern'First < Natural'Last
      and then bs.Current_Bit_Pos <
        Natural'Last - (pattern'Last - pattern'First + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (pattern'Last - pattern'First + 1),
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (pattern'Last - pattern'First + 1);

   procedure Acn_Enc_NullType
     (bs : in out Bitstream; encVal : Asn1NullType) with
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old;

   procedure Acn_Dec_NullType
     (bs     : in out Bitstream; decValue : out Asn1NullType;
      Result :    out ASN1_RESULT) with
      Post => Result.Success and decValue = 0 and
      bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old;

   procedure Acn_Enc_String_Ascii_FixSize
     (bs : in out Bitstream; strVal : String) with
      Depends => (bs => (bs, strVal)),
      Pre     => strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then bs.Current_Bit_Pos <
        Natural'Last - (strVal'Last - strVal'First) * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (strVal'Last - strVal'First) * 8,
      Post => bs.Current_Bit_Pos =
      bs.Current_Bit_Pos'Old + (strVal'Last - strVal'First) * 8;

   procedure Acn_Dec_String_Ascii_FixSize
     (bs     : in out Bitstream; strVal : in out String;
      Result :    out ASN1_RESULT) with
      Pre => strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then bs.Current_Bit_Pos <
        Natural'Last - (strVal'Last - strVal'First) * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (strVal'Last - strVal'First) * 8,
      Post => Result.Success and
      bs.Current_Bit_Pos =
        bs.Current_Bit_Pos'Old + (strVal'Last - strVal'First) * 8;

   procedure Acn_Enc_String_Ascii_Null_Terminated
     (bs     : in out Bitstream; null_characters : OctetBuffer;
      strVal :        String) with
      Depends => (bs => (bs, strVal, null_characters)),
      Pre => null_characters'Length >= 1 and then null_characters'Length <= 10
      and then null_characters'First = 1 and then strVal'Last >= strVal'First
      and then strVal'Last - strVal'First <
        Natural'Last / 8 - null_characters'Length
      and then bs.Current_Bit_Pos <
        Natural'Last - (strVal'Length - 1 + null_characters'Length) * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (strVal'Length - 1 + null_characters'Length) * 8,
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          (strVal'Length - 1 + null_characters'Length) * 8;

   procedure Acn_Dec_String_Ascii_Null_Terminated
     (bs     : in out Bitstream; null_characters : OctetBuffer;
      strVal : in out String; Result : out ASN1_RESULT) with
      Pre => null_characters'Length >= 1 and then null_characters'Length <= 10
      and then null_characters'First = 1 and then strVal'Last < Natural'Last
      and then strVal'Last >= strVal'First
      and then strVal'Length < Natural'Last / 8 - null_characters'Length
      and then bs.Current_Bit_Pos <
        Natural'Last - (strVal'Length - 1 + null_characters'Length) * 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (strVal'Length - 1 + null_characters'Length) * 8,
      --  fails (ERR_INCORRECT_STREAM) when strVal'Length - 1 characters are
      --  not followed by the terminator, as the C decoder
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          (strVal'Length - 1 + null_characters'Length) * 8;

   procedure Acn_Enc_String_Ascii_Internal_Field_Determinant
     (bs                           : in out Bitstream; asn1Min : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : String) with
      Depends => (bs => (bs, asn1Min, strVal, nLengthDeterminantSizeInBits)),
      Pre     => nLengthDeterminantSizeInBits >= 0
      and then nLengthDeterminantSizeInBits < Asn1UInt'Size
      and then asn1Min >= 0 and then strVal'Last < Natural'Last
      and then strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then asn1Min <= Asn1Int (getStringSize (strVal))
      and then bs.Current_Bit_Pos <
        Natural'Last -
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits);

   procedure Acn_Dec_String_Ascii_Internal_Field_Determinant
     (bs : in out Bitstream; asn1Min : Asn1Int; asn1Max : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : in out String;
      Result                       :    out ASN1_RESULT) with
      Pre => asn1Min >= 0 and then asn1Max <= Asn1Int (Integer'Last)
      and then asn1Min <= asn1Max and then nLengthDeterminantSizeInBits >= 0
      and then nLengthDeterminantSizeInBits < Asn1UInt'Size
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then bs.Current_Bit_Pos <
        Natural'Last -
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          ((strVal'Last - strVal'First) * 8 + nLengthDeterminantSizeInBits);

   procedure Acn_Enc_String_Ascii_External_Field_Determinant
     (bs : in out Bitstream; strVal : String) with
      Depends => (bs => (bs, strVal)),
      Pre => strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then bs.Current_Bit_Pos <
        Natural'Last - ((strVal'Last - strVal'First) * 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - ((strVal'Last - strVal'First) * 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + ((strVal'Last - strVal'First) * 8);

   procedure Acn_Dec_String_Ascii_External_Field_Determinant
     (bs     : in out Bitstream; extSizeDeterminantFld : Asn1Int;
      strVal : in out String; Result : out ASN1_RESULT) with
      Pre => extSizeDeterminantFld >= 0
      and then extSizeDeterminantFld <= Asn1Int (Integer'Last)
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then strVal'Last - strVal'First < Natural'Last / 8 - 8
      and then bs.Current_Bit_Pos <
        Natural'Last - ((strVal'Last - strVal'First) * 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - ((strVal'Last - strVal'First) * 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + ((strVal'Last - strVal'First) * 8);

   procedure Acn_Enc_String_CharIndex_External_Field_Determinant
     (bs     : in out Bitstream; charSet : String; nCharSize : Integer;
      strVal :        String) with
      Depends => (bs => (bs, strVal, nCharSize, charSet)),
      Pre     => nCharSize >= 1 and then nCharSize <= 8
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then charSet'Last < Natural'Last
      and then charSet'Last >= charSet'First
      and then charSet'Last - charSet'First <= 255
      and then strVal'Last - strVal'First < Natural'Last / 8 - nCharSize
      and then bs.Current_Bit_Pos <
        Natural'Last - ((strVal'Last - strVal'First) * nCharSize)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - ((strVal'Last - strVal'First) * nCharSize),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + ((strVal'Last - strVal'First) * nCharSize);

   procedure Acn_Dec_String_CharIndex_External_Field_Determinant
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      extSizeDeterminantFld :        Asn1Int; strVal : out String;
      Result               :    out ASN1_RESULT) with
      Pre => extSizeDeterminantFld >= 0
      and then extSizeDeterminantFld <= Asn1Int (Integer'Last)
      and then nCharSize >= 1 and then nCharSize <= 8
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then charSet'Last < Natural'Last
      and then charSet'Last >= charSet'First
      and then charSet'Last - charSet'First <= 255
      and then strVal'Last - strVal'First < Natural'Last / 8 - nCharSize
      and then bs.Current_Bit_Pos <
        Natural'Last - ((strVal'Last - strVal'First) * nCharSize)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - ((strVal'Last - strVal'First) * nCharSize),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + ((strVal'Last - strVal'First) * nCharSize);

   procedure Acn_Enc_String_CharIndex_Internal_Field_Determinant
     (bs      : in out Bitstream; charSet : String; nCharSize : Integer;
      asn1Min :        Asn1Int; nLengthDeterminantSizeInBits : Integer;
      strVal  :        String) with
      Pre => nLengthDeterminantSizeInBits >= 0
      and then nLengthDeterminantSizeInBits < Asn1UInt'Size
      and then asn1Min >= 0 and then nCharSize >= 1 and then nCharSize <= 8
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then charSet'Last < Natural'Last
      and then charSet'Last >= charSet'First
      and then charSet'Last - charSet'First <= 255
      and then strVal'Last - strVal'First < Natural'Last / 8 - nCharSize
      and then asn1Min <= Asn1Int (getStringSize (strVal))
      and then bs.Current_Bit_Pos <
        Natural'Last -
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits);

   procedure Acn_Dec_String_CharIndex_Internal_Field_Determinant
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      asn1Min                      :        Asn1Int; asn1Max : Asn1Int;
      nLengthDeterminantSizeInBits :        Integer; strVal : in out String;
      Result                       :    out ASN1_RESULT) with
      Pre => asn1Min >= 0 and then asn1Max <= Asn1Int (Integer'Last)
      and then asn1Min <= asn1Max and then nLengthDeterminantSizeInBits >= 0
      and then nLengthDeterminantSizeInBits < Asn1UInt'Size
      and then nCharSize >= 1 and then nCharSize <= 8
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then charSet'Last < Natural'Last
      and then charSet'Last >= charSet'First
      and then charSet'Last - charSet'First <= 255
      and then asn1Max < Asn1Int (Integer'Last) - Asn1Int (charSet'First)
      and then strVal'Last - strVal'First < Natural'Last / 8 - nCharSize
      and then bs.Current_Bit_Pos <
        Natural'Last -
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          ((strVal'Last - strVal'First) * nCharSize +
           nLengthDeterminantSizeInBits);

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1Int'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1Int'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSizeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; nBits : Integer; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1Int'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal : Unsigned_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int32
     (bs : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal : Integer_32; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int16
     (bs : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal : Integer_16; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int8
     (bs : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal : Integer_8; Result : out ASN1_RESULT) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal)),
      Pre     => MinVal <= MaxVal
      and then bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64 and
      ((Result.Success and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
         (not Result.Success and (IntVal = MinVal)));

   procedure Acn_Dec_Int_BCD_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; nNibbles : Integer; Result : out ASN1_RESULT) with
      Pre => nNibbles >= 1 and then nNibbles <= Max_Int_Digits - 1
      and then minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (nNibbles) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * nNibbles
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 4 * nNibbles,
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * nNibbles and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; nNibbles : Integer; Result : out ASN1_RESULT) with
      Pre => nNibbles >= 1 and then nNibbles <= Max_Int_Digits - 1
      and then minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (nNibbles) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * nNibbles
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 4 * nNibbles,
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * nNibbles and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; nNibbles : Integer; Result : out ASN1_RESULT) with
      Pre => nNibbles >= 1 and then nNibbles <= Max_Int_Digits - 1
      and then minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (nNibbles) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * nNibbles
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 4 * nNibbles,
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * nNibbles and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; Result : out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (Max_Int_Digits - 1) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * (Max_Int_Digits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 4 * (Max_Int_Digits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * (Max_Int_Digits) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; Result : out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (Max_Int_Digits - 1) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * (Max_Int_Digits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 4 * (Max_Int_Digits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * (Max_Int_Digits) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; Result : out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then Asn1UInt (maxVal) <= Powers_of_10 (Max_Int_Digits - 1) - 1
      and then bs.Current_Bit_Pos < Natural'Last - 4 * (Max_Int_Digits)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 4 * (Max_Int_Digits),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 4 * (Max_Int_Digits) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
           (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_ConstSizeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; minVal : Integer_8;
      maxVal : Integer_8; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 2 and then nChars <= Max_Int_Digits
      and then minVal <= maxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_ConstSizeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; minVal : Integer_16;
      maxVal : Integer_16; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 2 and then nChars <= Max_Int_Digits
      and then minVal <= maxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_ConstSizeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; minVal : Integer_32;
      maxVal : Integer_32; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 2 and then nChars <= Max_Int_Digits
      and then minVal <= maxVal
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
           (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal : Unsigned_8; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 1 and then nChars <= 20 and then minVal <= maxVal
      and then Asn1UInt (maxVal) < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal : Unsigned_16; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 1 and then nChars <= 20 and then minVal <= maxVal
      and then Asn1UInt (maxVal) < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_ConstSizeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal : Unsigned_32; nChars : Integer; Result : out ASN1_RESULT) with
      Pre => nChars >= 1 and then nChars <= 20 and then minVal <= maxVal
      and then Asn1UInt (maxVal) < Powers_of_10 (Max_Int_Digits - 1)
      and then bs.Current_Bit_Pos < Natural'Last - 8 * (nChars)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * (nChars),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + 8 * (nChars) and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt8
     (bs     : in out Bitstream; IntVal : out Integer_8; minVal : Integer_8;
      maxVal :        Integer_8; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length < 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length + 1)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt16
     (bs     : in out Bitstream; IntVal : out Integer_16; minVal : Integer_16;
      maxVal :        Integer_16; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length < 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length + 1)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_Int_ASCII_VarSize_NullTerminatedInt32
     (bs     : in out Bitstream; IntVal : out Integer_32; minVal : Integer_32;
      maxVal :        Integer_32; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length < 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length + 1)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length + 1),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length + 1)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt8
     (bs     : in out Bitstream; IntVal : out Unsigned_8; minVal : Unsigned_8;
      maxVal :        Unsigned_8; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length <= 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; minVal : Unsigned_16;
      maxVal :        Unsigned_16; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length <= 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   procedure Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; minVal : Unsigned_32;
      maxVal :        Unsigned_32; nullChars : OctetBuffer;
      Result :    out ASN1_RESULT) with
      Pre => minVal <= maxVal
      and then nullChars'Length >= 1 and then nullChars'Length <= 10
      and then nullChars'First = 1
      and then bs.Current_Bit_Pos <
        Natural'Last - 8 * (Max_Int_Digits + nullChars'Length)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - 8 * (Max_Int_Digits + nullChars'Length),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + 8 * (Max_Int_Digits + nullChars'Length)
      and
      ((Result.Success and IntVal >= minVal and IntVal <= maxVal) or
       (not Result.Success and IntVal = minVal));

   --  Full-range decoders (coverage step 10b): used instead of the checked
   --  procedures above when every bit pattern of the field is a valid
   --  value. The decode cannot fail, so they have no Result; the Post
   --  bounds the value, so a target subtype narrower than the field fails
   --  the caller's proof. Names: <checked procedure>_FullRange<suffix>.

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt;
      nSizeInBits : Integer) with
      Pre => nSizeInBits >= 0 and then nSizeInBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nSizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nSizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nSizeInBits
      and then (if nSizeInBits < Asn1UInt'Size then
                  IntVal < Shift_Left (Asn1UInt (1), nSizeInBits));

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8
      and then IntVal <= 16#FF#;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_8_FullRangeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then IntVal <= 16#FFFF#;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then IntVal <= 16#FFFF#;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then IntVal <= 16#FFFF_FFFF#;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then IntVal <= 16#FFFF_FFFF#;

   procedure
     Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 8
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 16
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure Acn_Dec_Int_PositiveInteger_ConstSize_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 32
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int;
      nSizeInBits : Integer) with
      Pre => nSizeInBits >= 1 and then nSizeInBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nSizeInBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nSizeInBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nSizeInBits
      and then (if nSizeInBits < Asn1UInt'Size then
                  IntVal >=
                    -Asn1Int (Shift_Left (Asn1UInt (1), nSizeInBits - 1))
                  and then
                  IntVal <
                    Asn1Int (Shift_Left (Asn1UInt (1), nSizeInBits - 1)));

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8
      and then IntVal >= -128 and then IntVal <= 127;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_8_FullRangeInt8
     (bs : in out Bitstream; IntVal : out Integer_8) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then IntVal >= -32768 and then IntVal <= 32767;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16
      and then IntVal >= -32768 and then IntVal <= 32767;

   procedure
     Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 16,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 16;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then IntVal >= -16#7FFF_FFFF# - 1 and then IntVal <= 16#7FFF_FFFF#;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32
      and then IntVal >= -16#7FFF_FFFF# - 1 and then IntVal <= 16#7FFF_FFFF#;

   procedure
     Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 32
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 32,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 32;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int) with
      Pre => bs.Current_Bit_Pos < Natural'Last - 64
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 64,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 64;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt8
     (bs : in out Bitstream; IntVal : out Integer_8; nBits : Integer) with
      Pre => nBits >= 1 and then nBits <= 8
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16; nBits : Integer) with
      Pre => nBits >= 1 and then nBits <= 16
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure Acn_Dec_Int_TwosComplement_ConstSize_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32; nBits : Integer) with
      Pre => nBits >= 1 and then nBits <= 32
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   --  Cycle 15t-a: the twin of
   --  Acn_Dec_String_CharIndex_External_Field_Determinant for an alphabet
   --  of exactly 2**nCharSize characters: every character index of the
   --  field is a character, so the read cannot fail (no Result). The
   --  length is not checked: the caller's size field (unsigned, all its
   --  values within the SIZE range) cannot exceed the string, as the Pre
   --  states. The loop counts characters from strVal'First = 1, as every
   --  generated string type does. Called outside its Pre, the loop still
   --  writes only strVal.
   procedure Acn_Dec_String_CharIndex_External_Field_Determinant_FullRange
     (bs : in out Bitstream; charSet : String; nCharSize : Integer;
      extSizeDeterminantFld :        Asn1Int; strVal : out String) with
      Pre => extSizeDeterminantFld >= 0
      and then extSizeDeterminantFld <= Asn1Int (Integer'Last)
      and then strVal'First = 1
      and then strVal'Last < Natural'Last and then strVal'Last >= strVal'First
      and then extSizeDeterminantFld <=
        Asn1Int (strVal'Last - strVal'First)
      and then nCharSize >= 1 and then nCharSize <= 8
      and then charSet'Last < Natural'Last
      and then charSet'Last >= charSet'First
      and then Asn1UInt (charSet'Last - charSet'First) =
        Shift_Left (Asn1UInt (1), nCharSize) - 1
      and then strVal'Last - strVal'First < Natural'Last / 8 - nCharSize
      and then bs.Current_Bit_Pos <
        Natural'Last - ((strVal'Last - strVal'First) * nCharSize)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - ((strVal'Last - strVal'First) * nCharSize),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old + ((strVal'Last - strVal'First) * nCharSize);

end adaasn1rtl.encoding.acn;

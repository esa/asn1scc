package adaasn1rtl.encoding.uper with
   Spark_Mode
is

   subtype OctetArray1K is OctetBuffer (1 .. 1024);

   procedure UPER_Enc_Boolean (bs : in out Bitstream; Val : Asn1Boolean) with
      Depends => (bs => (bs, Val)),
      Pre     => bs.Current_Bit_Pos < Natural'Last
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < bs.Size_In_Bytes * 8,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 1;

   procedure UPER_Dec_boolean
     (bs : in out Bitstream; val : out Asn1Boolean; result : out Boolean) with
      Depends => (bs => (bs), val => bs, result => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < bs.Size_In_Bytes * 8,
      Post => result and bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 1;

      --  UPER encode functions
   procedure UPER_Enc_SemiConstraintWholeNumber
     (bs : in out Bitstream; IntVal : Asn1Int; MinVal : Asn1Int) with
      Depends => (bs => (bs, IntVal, MinVal)),
      Pre     => IntVal >= MinVal
      and then bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8);

   procedure UPER_Dec_SemiConstraintWholeNumber
     (bs     : in out Bitstream; IntVal : out Asn1Int; MinVal : Asn1Int;
      Result :    out Boolean) with
      Depends => ((IntVal, Result) => (bs, MinVal), bs => (bs, MinVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8) and
      IntVal >= MinVal;

   procedure UPER_Enc_SemiConstraintPosWholeNumber
     (bs : in out Bitstream; IntVal : Asn1UInt; MinVal : Asn1UInt) with
      Depends => (bs => (bs, IntVal, MinVal)),
      Pre     => IntVal >= MinVal
      and then bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8);

   procedure UPER_Dec_SemiConstraintPosWholeNumber
     (bs     : in out Bitstream; IntVal : out Asn1UInt; MinVal : Asn1UInt;
      Result :    out Boolean) with
      Depends => ((IntVal, Result) => (bs, MinVal), bs => (bs, MinVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8) and
      IntVal >= MinVal;

   procedure UPER_Enc_ConstraintWholeNumber
     (bs    : in out Bitstream; IntVal : Asn1Int; MinVal : Asn1Int;
      nBits :        Integer) with
      Depends => (bs => (bs, IntVal, MinVal, nBits)),
      Pre     => IntVal >= MinVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Enc_ConstraintPosWholeNumber
     (bs    : in out Bitstream; IntVal : Asn1UInt; MinVal : Asn1UInt;
      nBits :        Integer) with
      Depends => (bs => (bs, IntVal, MinVal, nBits)),
      Pre     => IntVal >= MinVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintWholeNumber
     (bs     : in out Bitstream; IntVal : out Asn1Int; MinVal : Asn1Int;
      MaxVal :        Asn1Int; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
         (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintWholeNumberInt8
     (bs     : in out Bitstream; IntVal : out Integer_8; MinVal : Integer_8;
      MaxVal :        Integer_8; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Integer_8'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintWholeNumberInt16
     (bs     : in out Bitstream; IntVal : out Integer_16; MinVal : Integer_16;
      MaxVal :        Integer_16; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Integer_16'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintWholeNumberInt32
     (bs     : in out Bitstream; IntVal : out Integer_32; MinVal : Integer_32;
      MaxVal :        Integer_32; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Integer_32'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintPosWholeNumberUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8; MinVal : Unsigned_8;
      MaxVal :        Unsigned_8; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Unsigned_8'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintPosWholeNumberUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16; MinVal : Unsigned_16;
      MaxVal :        Unsigned_16; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Unsigned_16'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintPosWholeNumberUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32; MinVal : Unsigned_32;
      MaxVal :        Unsigned_32; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Unsigned_32'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Dec_ConstraintPosWholeNumber
     (bs     : in out Bitstream; IntVal : out Asn1UInt; MinVal : Asn1UInt;
      MaxVal :        Asn1UInt; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));
   procedure UPER_Dec_ConstraintWholeNumberInt
     (bs     : in out Bitstream; IntVal : out Integer; MinVal : Integer;
      MaxVal :        Integer; nBits : Integer; Result : out Boolean) with
      Depends => ((bs, IntVal, Result) => (bs, MinVal, MaxVal, nBits)),
      Pre     => MinVal <= MaxVal and then nBits >= 0
      and then nBits <= Asn1UInt'Size
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits and
      ((Result and (((IntVal >= MinVal) and (IntVal <= MaxVal)))) or
       (not Result and (IntVal = MinVal)));

   procedure UPER_Enc_UnConstraintWholeNumber
     (bs : in out Bitstream; IntVal : Asn1Int) with
      Depends => (bs => (bs, IntVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8);

   procedure UPER_Dec_UnConstraintWholeNumber
     (bs : in out Bitstream; IntVal : out Asn1Int; Result : out Boolean) with
      Depends => ((IntVal, bs, Result) => bs),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8);

   procedure UPER_Dec_UnConstraintWholeNumberMax
     (bs     : in out Bitstream; IntVal : out Asn1Int; MaxVal : Asn1Int;
      Result :    out Boolean) with
      Pre => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 8)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 8),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 8) and
      IntVal <= MaxVal;

      --  REAL FUNCTIONS

   function CalcReal
     (Factor : Asn1UInt; N : Asn1UInt; base : Integer; Exp : Integer)
      return Asn1Real with
      Pre => (Factor = 1 or Factor = 2 or Factor = 4 or Factor = 8)
      and then (base = 2 or base = 8 or base = 16)
      and then Exp > Integer'First / 8 and then Exp < Integer'Last / 8;

   procedure UPER_Enc_Real (bs : in out Bitstream; RealVal : Asn1Real) with
      Depends => (bs => (bs, RealVal)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 40)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 40),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 40);

   procedure UPER_Dec_Real
     (bs     : in out Bitstream; RealVal : out Asn1Real;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, RealVal, Result) => (bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 40)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 40),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 40);

   procedure UPER_Dec_Real_fp32
     (bs     : in out Bitstream; RealVal : out Standard.Float;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, RealVal, Result) => (bs)),
      Pre     => bs.Current_Bit_Pos < Natural'Last - (Asn1UInt'Size + 40)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (Asn1UInt'Size + 40),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old + (Asn1UInt'Size + 40);

   procedure ObjectIdentifier_uper_encode
     (bs : in out Bitstream; val : Asn1ObjectIdentifier) with
      Depends => (bs => (bs, val)),
      Pre     => bs.Current_Bit_Pos <
      Natural'Last -
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last);

   procedure RelativeOID_uper_encode
     (bs : in out Bitstream; val : Asn1ObjectIdentifier) with
      Depends => (bs => (bs, val)),
      Pre     => bs.Current_Bit_Pos <
      Natural'Last -
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      bs.Current_Bit_Pos <=
        bs.Current_Bit_Pos'Old +
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last);

   procedure ObjectIdentifier_uper_decode
     (bs     : in out Bitstream; val : out Asn1ObjectIdentifier;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, val, Result) => (bs)),
      Pre     => bs.Current_Bit_Pos <
      Natural'Last -
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last),
      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old +
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old;

   procedure RelativeOID_uper_decode
     (bs     : in out Bitstream; val : out Asn1ObjectIdentifier;
      Result :    out ASN1_RESULT) with
      Depends => ((bs, val, Result) => (bs)),
      Pre     => bs.Current_Bit_Pos <
      Natural'Last -
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last)
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 -
          (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last),
      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old +
        (16 + 8 * OBJECT_IDENTIFIER_MAX_LENGTH * OctetBuffer_16'Last) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old;

   procedure BitStream_EncodeOctetString_no_length
     (bs : in out Bitstream; data : OctetBuffer; data_length : Integer) with
      Pre => data_length >= 0 and then data'Last >= data'First
      and then data'Last < Positive'Last / 8
      and then data'Last - data'First < Positive'Last / 8
      and then data_length <= data'Last - data'First + 1
      and then data_length < Positive'Last / 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < Natural'Last - 8 * data_length
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * data_length,
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 * data_length;

   procedure BitStream_DecodeOctetString_no_length
     (bs : in out Bitstream; data : in out OctetBuffer; data_length : Integer;
      success :    out Boolean) with
      Pre => data_length >= 0 and then data'Last >= data'First
      and then data'Last < Positive'Last / 8
      and then data'Last - data'First < Positive'Last / 8
      and then data_length <= data'Last - data'First + 1
      and then data_length < Positive'Last / 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < Natural'Last - 8 * data_length
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - 8 * data_length,
      Post => success
      and then bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + 8 * data_length;

   procedure BitStream_EncodeOctetString
     (bs    : in out Bitstream; data : OctetBuffer; data_length : Integer;
      nBits :    Integer; asn1SizeMin : Integer; asn1SizeMax : Integer) with
      Pre => asn1SizeMin >= 0 and then asn1SizeMin <= asn1SizeMax
      and then nBits >= 0 and then nBits <= Asn1UInt'Size
      and then
      ((asn1SizeMax <= 65536 and asn1SizeMin = asn1SizeMax and nBits = 0)
       or else
       (asn1SizeMax <= 65536 and asn1SizeMin /= asn1SizeMax and nBits > 0)
       or else (asn1SizeMax > 65536))
      and then data_length >= 0 and then data_length >= asn1SizeMin
      and then data'Last >= data'First and then data'Last < Positive'Last / 8
      and then data'Last - data'First < Positive'Last / 8
      and then data_length <= data'Last - data'First + 1
      and then data_length < Positive'Last / 8 - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < Natural'Last - (8 * data_length + nBits)
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (8 * data_length + nBits),
      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old + (8 * data_length + nBits) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old;

   procedure BitStream_DecodeOctetString
     (bs          : in out Bitstream; data : in out OctetBuffer;
      data_length :    out Integer; nBits : Integer; asn1SizeMin : Integer;
      asn1SizeMax :        Integer; success : out Boolean) with
      Pre => asn1SizeMin >= 0 and then asn1SizeMin <= asn1SizeMax
      and then asn1SizeMax < Positive'Last and then nBits >= 0
      and then nBits <= Asn1UInt'Size and then data'Last >= data'First
      and then data'Last < Positive'Last / 8
      and then data'Last - data'First < Positive'Last / 8
      and then asn1SizeMax <= data'Last - data'First + 1
      and then asn1SizeMax < Positive'Last / 8 - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < Natural'Last - (8 * asn1SizeMax + nBits)
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (8 * asn1SizeMax + nBits),
      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old + (8 * asn1SizeMax + nBits) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      data_length >= asn1SizeMin and data_length <= asn1SizeMax;

   procedure BitStream_EncodeBitString
     (bs    : in out Bitstream; data : OctetBuffer; data_length : Integer;
      nBits :    Integer; asn1SizeMin : Integer; asn1SizeMax : Integer) with
      Pre => asn1SizeMin >= 0 and then asn1SizeMin <= asn1SizeMax
      and then nBits >= 0 and then nBits <= Asn1UInt'Size
      and then data_length >= 0 and then data_length >= asn1SizeMin
      and then data'Last < Positive'Last / 8
      and then data'Length < Positive'Last / 8
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then data_length >= (data'Length - 1) * 8
      and then data_length <= (data'Length) * 8

      and then data'Last >= data'First
      and then data_length < Positive'Last - nBits
      and then bs.Current_Bit_Pos < Natural'Last - (data_length + nBits)
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (data_length + nBits),
      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old + (data_length + nBits) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old;

--        Pre     => bitMaskAsByteArray'First >= 0
--        and then bitMaskAsByteArray'Last < Natural'Last / 8
--        and then bits_to_read >= (bitMaskAsByteArray'Length - 1) * 8
--        and then bits_to_read <= (bitMaskAsByteArray'Length) * 8
--        and then bs.Current_Bit_Pos < Natural'Last - bits_to_read
--        and then bs.Size_In_Bytes < Positive'Last / 8
--        and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - bits_to_read,

   procedure BitStream_DecodeBitString
     (bs          : in out Bitstream; data : in out OctetBuffer;
      data_length :    out Integer; nBits : Integer; asn1SizeMin : Integer;
      asn1SizeMax :        Integer; success : out Boolean) with
      Pre => asn1SizeMin >= 0 and then asn1SizeMin <= asn1SizeMax
      and then asn1SizeMax < Positive'Last and then nBits >= 0
      and then nBits <= Asn1UInt'Size and then data'First >= 0
      and then data'Last < Natural'Last / 8 and then data'Last >= data'First
      and then data'Last - data'First < Positive'Last / 8
--      and then asn1SizeMax <= (data'Last - data'First + 1) * 8

      and then asn1SizeMax <= data'Length * 8

      and then asn1SizeMax < Positive'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos < Natural'Last - (asn1SizeMax + nBits)
      and then bs.Current_Bit_Pos <=
        bs.Size_In_Bytes * 8 - (asn1SizeMax + nBits),

      Post => bs.Current_Bit_Pos <=
      bs.Current_Bit_Pos'Old + (asn1SizeMax + nBits) and
      bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old and
      data_length >= asn1SizeMin and data_length <= asn1SizeMax;

   --  OCTET / BIT STRING (CONTAINING X), X.691 10.1.3 and 10.9 (Issue 94):
   --  a general length of n units (octets, or bits for a BIT STRING) and the
   --  encoding of X padded to whole octets, one zero octet when it is empty.
   --  data is the buffer of the encoding of X (data'First = 1); nMax*: the
   --  most units (bits: a multiple of 8). The decoders accept 0 .. nMax*
   --  units; the X decoder decides on the contents.

   --  The most bits of a general length of up to nMax units: one octet below
   --  128 units, two below 16K, from 16K one octet per part of 16K .. 64K
   --  units and one or two for the last part.
   function Containing_Length_Max_Bits (nMax : Natural) return Natural is
     (if nMax < 128 then 8 elsif nMax < 16#4000# then 16
      else (nMax / 16#10000# + 3) * 8);

   procedure BitStream_EncodeContainingOctets
     (bs         : in out Bitstream; data : OctetBuffer; nBits : Natural;
      nMaxOctets :        Positive) with
      Pre => data'First = 1 and then nMaxOctets <= data'Length
      and then data'Length < Positive'Last / 16
      and then nBits <= 8 * nMaxOctets
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 -
        (8 * nMaxOctets + Containing_Length_Max_Bits (nMaxOctets)),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old
      and then bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old +
        (8 * nMaxOctets + Containing_Length_Max_Bits (nMaxOctets));

   procedure BitStream_DecodeContainingOctets
     (bs          : in out Bitstream; data : in out OctetBuffer;
      data_length :    out Natural; nMaxOctets : Positive;
      success     :    out Boolean) with
      Pre => data'First = 1 and then nMaxOctets <= data'Length
      and then data'Length < Positive'Last / 16
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 -
        (8 * nMaxOctets + Containing_Length_Max_Bits (nMaxOctets)),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old
      and then bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old +
        (8 * nMaxOctets + Containing_Length_Max_Bits (nMaxOctets))
      and then (if success then data_length <= nMaxOctets);

   procedure BitStream_EncodeContainingBits
     (bs       : in out Bitstream; data : OctetBuffer; nBits : Natural;
      nMaxBits :        Positive) with
      Pre => data'First = 1 and then nMaxBits mod 8 = 0
      and then data'Length < Positive'Last / 16
      and then nMaxBits <= 8 * data'Length
      and then nBits <= nMaxBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 -
        (nMaxBits + Containing_Length_Max_Bits (nMaxBits)),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old
      and then bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old +
        (nMaxBits + Containing_Length_Max_Bits (nMaxBits));

   procedure BitStream_DecodeContainingBits
     (bs          : in out Bitstream; data : in out OctetBuffer;
      data_length :    out Natural; nMaxBits : Positive;
      success     :    out Boolean) with
      Pre => data'First = 1 and then nMaxBits mod 8 = 0
      and then data'Length < Positive'Last / 16
      and then nMaxBits <= 8 * data'Length
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 -
        (nMaxBits + Containing_Length_Max_Bits (nMaxBits)),
      Post => bs.Current_Bit_Pos >= bs.Current_Bit_Pos'Old
      and then bs.Current_Bit_Pos <= bs.Current_Bit_Pos'Old +
        (nMaxBits + Containing_Length_Max_Bits (nMaxBits))
      and then (if success then data_length <= nMaxBits);

   --  Full-range decoders (coverage step 10b): used instead of the checked
   --  procedures above when every bit pattern of the field is a valid
   --  value. The decode cannot fail, so they have no Result; the Post
   --  bounds the value, so a target subtype narrower than the field fails
   --  the caller's proof. Names: <checked procedure>_FullRange<suffix>.

   procedure UPER_Dec_ConstraintPosWholeNumber_FullRange
     (bs : in out Bitstream; IntVal : out Asn1UInt; MinVal : Asn1UInt;
      nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= Asn1UInt'Size - 1
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then MinVal <=
        Asn1UInt'Last - (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then IntVal >= MinVal
      and then IntVal - MinVal < Shift_Left (Asn1UInt (1), nBits);

   procedure UPER_Dec_ConstraintPosWholeNumber_FullRangeUInt8
     (bs : in out Bitstream; IntVal : out Unsigned_8;
      MinVal : Unsigned_8; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 8
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits < Asn1UInt'Size
      and then Shift_Left (Asn1UInt (1), nBits) - 1 <=
                 Asn1UInt (Unsigned_8'Last) - Asn1UInt (MinVal),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintPosWholeNumber_FullRangeUInt16
     (bs : in out Bitstream; IntVal : out Unsigned_16;
      MinVal : Unsigned_16; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 16
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits < Asn1UInt'Size
      and then Shift_Left (Asn1UInt (1), nBits) - 1 <=
                 Asn1UInt (Unsigned_16'Last) - Asn1UInt (MinVal),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintPosWholeNumber_FullRangeUInt32
     (bs : in out Bitstream; IntVal : out Unsigned_32;
      MinVal : Unsigned_32; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 32
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits < Asn1UInt'Size
      and then Shift_Left (Asn1UInt (1), nBits) - 1 <=
                 Asn1UInt (Unsigned_32'Last) - Asn1UInt (MinVal),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintWholeNumber_FullRange
     (bs : in out Bitstream; IntVal : out Asn1Int; MinVal : Asn1Int;
      nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= Asn1UInt'Size - 2
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then MinVal <=
        Asn1Int'Last - Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then IntVal >= MinVal
      and then IntVal <=
        MinVal + Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1);

   procedure UPER_Dec_ConstraintWholeNumber_FullRangeInt8
     (bs : in out Bitstream; IntVal : out Integer_8;
      MinVal : Integer_8; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 8
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits <= Asn1UInt'Size - 2
      and then Asn1Int (MinVal) <=
        Asn1Int (Integer_8'Last) -
          Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintWholeNumber_FullRangeInt16
     (bs : in out Bitstream; IntVal : out Integer_16;
      MinVal : Integer_16; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 16
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits <= Asn1UInt'Size - 2
      and then Asn1Int (MinVal) <=
        Asn1Int (Integer_16'Last) -
          Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   procedure UPER_Dec_ConstraintWholeNumber_FullRangeInt32
     (bs : in out Bitstream; IntVal : out Integer_32;
      MinVal : Integer_32; nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 32
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then nBits <= Asn1UInt'Size - 2
      and then Asn1Int (MinVal) <=
        Asn1Int (Integer_32'Last) -
          Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits;

   --  Coverage step 14c2b: the full-range twin of
   --  UPER_Dec_ConstraintWholeNumberInt (lengths, character indexes),
   --  for a range MinVal .. MinVal + 2**nBits - 1 that fills the field.
   procedure UPER_Dec_ConstraintWholeNumberInt_FullRange
     (bs : in out Bitstream; IntVal : out Integer; MinVal : Integer;
      nBits : Integer) with
      Pre => nBits >= 0 and then nBits <= 30
      and then nBits <= Asn1UInt'Size - 2
      and then bs.Current_Bit_Pos < Natural'Last - nBits
      and then bs.Size_In_Bytes < Positive'Last / 8
      and then bs.Current_Bit_Pos <= bs.Size_In_Bytes * 8 - nBits
      and then Asn1Int (MinVal) <=
        Asn1Int (Integer'Last) -
          Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1),
      Post => bs.Current_Bit_Pos = bs.Current_Bit_Pos'Old + nBits
      and then IntVal >= MinVal
      and then Asn1Int (IntVal) <=
        Asn1Int (MinVal) + Asn1Int (Shift_Left (Asn1UInt (1), nBits) - 1);

end adaasn1rtl.encoding.uper;

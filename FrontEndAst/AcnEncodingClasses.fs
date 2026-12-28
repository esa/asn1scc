module AcnEncodingClasses

open System
open System.Numerics
open FsUtils
open Asn1AcnAst
open Asn1Fold
open Asn1AcnAstUtilFunctions
open AcnGenericTypes

let getAlignmentSize (alignment: AcnAlignment option) =
    match alignment with
    | None              -> 0I
    | Some NextByte     -> 7I
    | Some NextWord     -> 15I
    | Some NextDWord    -> 31I

let alignedToBits (alignment: bigint) (bits: bigint) =
    assert (1I < alignment)
    let rem = bits % alignment
    if rem <> 0I then bits + (alignment - rem)
    else bits
let alignedToByte (b: bigint): bigint = alignedToBits 8I b
let alignedToWord (b: bigint): bigint = alignedToBits 16I b
let alignedToDWord (b: bigint): bigint = alignedToBits 32I b

let alignedTo (alignment: AcnAlignment option) (b: bigint): bigint =
    match alignment with
    | None -> b
    | Some NextByte -> alignedToByte b
    | Some NextWord -> alignedToWord b
    | Some NextDWord -> alignedToDWord b

/// Writes a located warning of the front end to stderr.
let printWarning (loc:SrcLoc) (msg:string) = Console.Error.WriteLine(AntlrParse.formatSemanticWarning loc msg)

/// GetIntEncodingClass with the warnings of the ACN specification (an endianness without effect) sent to `warn`: a build
/// that is only compared with another one prints none (AcnCreateFromAntlr, cycle ch1).
let GetIntEncodingClassWith (warn:SrcLoc -> string -> unit) (integerSizeInBytes:BigInteger) (alignment: AcnAlignment option) errLoc (p  : IntegerAcnProperties) (uperMinSizeInBits:BigInteger) (uperMaxSizeInBits:BigInteger) isUnsigned=
    let maxDigitsInInteger =
        match integerSizeInBytes with
        | _ when integerSizeInBytes = 8I && isUnsigned      -> UInt64.MaxValue.ToString().Length
        | _ when integerSizeInBytes = 8I && not(isUnsigned) -> Int64.MaxValue.ToString().Length
        | _ when integerSizeInBytes = 4I && isUnsigned      -> UInt32.MaxValue.ToString().Length
        | _ when integerSizeInBytes = 4I && not(isUnsigned) -> Int32.MaxValue.ToString().Length
        | _                                                 -> raise(SemanticError(errLoc, (sprintf "Unsupported integer size :%A" integerSizeInBytes)))
    let maxDigitsInInteger = BigInteger maxDigitsInInteger


    let encClass, minSizeInBits, maxSizeInBits =
        match p.encodingProp.IsNone && p.sizeProp.IsNone && p.endiannessProp.IsNone with
        | true -> Integer_uPER, uperMinSizeInBits, uperMaxSizeInBits
        | false  ->
            let endianness =
                match p.endiannessProp with
                | Some e -> e
                | None   -> BigEndianness
            let encProp =
                match p.encodingProp with
                | Some e -> e
                | None   -> raise(SemanticError(errLoc, "Mandatory ACN property 'encoding' is missing"))

            let sizeProp =
                match p.sizeProp with
                | Some e    -> e
                | None   -> raise(SemanticError(errLoc, "Mandatory ACN property 'size' is missing"))
            let bUINT = isUnsigned
            let maxFxVal = integerSizeInBytes*8I
            match encProp, sizeProp, endianness with
            | PosInt, _,_              when not bUINT       ->  raise(SemanticError(errLoc, "Acn property pos-int cannot be applied to signed INTEGER types"))
            | PosInt, Fixed(fixedSizeInBits) , BigEndianness     when fixedSizeInBits = 8I              ->
                match p.endiannessProp with
                | Some BigEndianness ->
                    let errMsg = "endianness property has no effect here.\nLittle/big endian can be applied only for fixed size encodings and size must be 16 or 32 or 64\n"
                    warn errLoc errMsg
                | _                 -> ()
                PositiveInteger_ConstSize_8, 8I, 8I
            | PosInt, Fixed(fixedSizeInBits) , LittleEndianness     when fixedSizeInBits = 8I              ->
                let errMsg = "endianness property has no effect here.\nLittle/big endian can be applied only for fixed size encodings and size must be 16 or 32 or 64\n"
                warn errLoc errMsg
                PositiveInteger_ConstSize_8, 8I, 8I
            | PosInt, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 16I->  PositiveInteger_ConstSize_big_endian_16, 16I, 16I
            | PosInt, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 16I->  PositiveInteger_ConstSize_little_endian_16, 16I, 16I
            | PosInt, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 32I->  PositiveInteger_ConstSize_big_endian_32, 32I, 32I
            | PosInt, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 32I->  PositiveInteger_ConstSize_little_endian_32, 32I, 32I
            | PosInt, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 64I->  PositiveInteger_ConstSize_big_endian_64, 64I, 64I
            | PosInt, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 64I->  PositiveInteger_ConstSize_little_endian_64, 64I, 64I
            | PosInt, Fixed(fxVal) , BigEndianness  when fxVal > maxFxVal ->  raise(SemanticError(errLoc, (sprintf "Size must be less than %A" maxFxVal)))
            | PosInt, Fixed(fxVal) , BigEndianness            ->  PositiveInteger_ConstSize fxVal, fxVal, fxVal
            | PosInt, IntNullTerminated _, _                    ->  raise(SemanticError(errLoc, "Acn properties pos-int and null-terminated are mutually exclusive"))
            | TwosComplement, _,_              when bUINT       ->  raise(SemanticError(errLoc, "Acn property twos-complement cannot be applied to non negative INTEGER types"))
            | TwosComplement, Fixed(fixedSizeInBits) , BigEndianness      when fixedSizeInBits = 8I  ->
                match p.endiannessProp with
                | Some BigEndianness ->
                    let errMsg = "endianness property has no effect here.\nLittle/big endian can be applied only for fixed size encodings and size must be 16 or 32 or 64\n"
                    warn errLoc errMsg
                | _                 -> ()
                TwosComplement_ConstSize_8, 8I, 8I
            | TwosComplement, Fixed(fixedSizeInBits) , LittleEndianness   when fixedSizeInBits = 8I  ->
                let errMsg = "endianness property has no effect here.\nLittle/big endian can be applied only for fixed size encodings and size must be 16 or 32 or 64\n"
                warn errLoc errMsg
                TwosComplement_ConstSize_8, 8I, 8I
            | TwosComplement, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 16I ->  TwosComplement_ConstSize_big_endian_16, 16I, 16I
            | TwosComplement, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 16I ->  TwosComplement_ConstSize_little_endian_16, 16I, 16I
            | TwosComplement, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 32I ->  TwosComplement_ConstSize_big_endian_32, 32I, 32I
            | TwosComplement, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 32I ->  TwosComplement_ConstSize_little_endian_32, 32I, 32I
            | TwosComplement, Fixed(fixedSizeInBits), BigEndianness      when fixedSizeInBits = 64I ->  TwosComplement_ConstSize_big_endian_64, 64I, 64I
            | TwosComplement, Fixed(fixedSizeInBits), LittleEndianness   when fixedSizeInBits = 64I ->  TwosComplement_ConstSize_little_endian_64, 64I, 64I
            | TwosComplement, Fixed(fxVal) , BigEndianness when fxVal > maxFxVal   ->  raise(SemanticError(errLoc, (sprintf "Size must be less than %A" maxFxVal)))
            | TwosComplement, Fixed(fxVal) , BigEndianness   ->  TwosComplement_ConstSize fxVal, fxVal, fxVal
            | TwosComplement, IntNullTerminated _, _         ->  raise(SemanticError(errLoc, "Acn properties twos-complement and null-terminated are mutually exclusive"))
            | IntAscii, Fixed(fxVal) , BigEndianness  when fxVal > maxDigitsInInteger*8I+8I       ->  raise(SemanticError(errLoc, (sprintf "Size must be less than %A" (maxDigitsInInteger*8I+8I))))
            | IntAscii, Fixed(fxVal) , BigEndianness  when fxVal % 8I <> 0I       ->  raise(SemanticError(errLoc, "size value should be multiple of 8"))
            // q/issues.md Issue 360 (pw6): a signed ASCII INTEGER writes a sign character and at least one digit, an
            // unsigned one at least one digit (the Ada RTL writes one digit for 0): smaller sizes are rejected. A
            // signed one of 0 characters keeps its earlier errors (intEncodingValueRange: EncNoValue; with a
            // mapping-function checkIntHasEnoughSpace)
            | IntAscii, Fixed(fxVal) , BigEndianness  when not bUINT && fxVal = 8I ->  raise(SemanticError(errLoc, "A signed ASCII INTEGER encoding needs a size of at least 16 bits (a sign character and one digit)"))
            | IntAscii, Fixed(fxVal) , BigEndianness  when bUINT && fxVal < 8I      ->  raise(SemanticError(errLoc, "An ASCII INTEGER encoding needs a size of at least 8 bits (one digit)"))
            | IntAscii, Fixed(fxVal) , BigEndianness         ->
                match bUINT with
                | true                                          -> ASCII_UINT_ConstSize fxVal, fxVal, fxVal
                | false                                         -> ASCII_ConstSize  fxVal, fxVal, fxVal
            | BCD, _, _                                         when not bUINT       ->  raise(SemanticError(errLoc, "Acn property BCD cannot be applied to signed INTEGER types"))
            | BCD, Fixed(fxVal) , BigEndianness   when fxVal > maxDigitsInInteger*4I       ->  raise(SemanticError(errLoc, (sprintf "Size must be less than %A" (maxDigitsInInteger*4I))))
            | BCD, Fixed(fxVal) , BigEndianness   when fxVal % 4I <> 0I       ->  raise(SemanticError(errLoc, "size value should be multiple of 4"))
            | BCD, Fixed(fxVal) , BigEndianness                 ->  BCD_ConstSize fxVal, fxVal, fxVal
            | BCD, IntNullTerminated b, BigEndianness           ->  BCD_VarSize_NullTerminated b, 4I, 4I+maxDigitsInInteger*4I
            | IntAscii, IntNullTerminated nullBytes, BigEndianness         ->
                let nullBytesLength = BigInteger (nullBytes.Length*8)
                match bUINT with
                | true                                                            -> ASCII_UINT_VarSize_NullTerminated nullBytes, nullBytesLength, nullBytesLength + maxDigitsInInteger*8I
                | false                                                           -> ASCII_VarSize_NullTerminated nullBytes, nullBytesLength, nullBytesLength+8I+8I+maxDigitsInInteger*8I
            | _, IntNullTerminated _, _                                  ->  raise(SemanticError(errLoc, "null-terminated can be applied only for ASCII or BCD encodings"))
            | _, _ , LittleEndianness                           ->  raise(SemanticError(errLoc, "Little endian can be applied only for fixed size encodings and size must be 16 or 32 or 64"))

    encClass, minSizeInBits, maxSizeInBits + getAlignmentSize alignment

let GetIntEncodingClass integerSizeInBytes alignment errLoc p uperMinSizeInBits uperMaxSizeInBits isUnsigned =
    GetIntEncodingClassWith printWarning integerSizeInBytes alignment errLoc p uperMinSizeInBits uperMaxSizeInBits isUnsigned


/// Whether an ACN INTEGER encoding reads and writes the signed integer type of the runtime (the type the mapping functions of
/// the field take and return, AcnPrimitives.mappingRtlType); None: uPER, which calls no mapping function.
let intEncodingIsSigned (cls: IntEncodingClass) : bool option =
    match cls with
    | Integer_uPER                                  -> None
    | PositiveInteger_ConstSize_8 | PositiveInteger_ConstSize_big_endian_16 | PositiveInteger_ConstSize_little_endian_16
    | PositiveInteger_ConstSize_big_endian_32 | PositiveInteger_ConstSize_little_endian_32
    | PositiveInteger_ConstSize_big_endian_64 | PositiveInteger_ConstSize_little_endian_64 | PositiveInteger_ConstSize _
    | ASCII_UINT_ConstSize _ | ASCII_UINT_VarSize_NullTerminated _ | BCD_ConstSize _ | BCD_VarSize_NullTerminated _     -> Some false
    | TwosComplement_ConstSize_8 | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_little_endian_16
    | TwosComplement_ConstSize_big_endian_32 | TwosComplement_ConstSize_little_endian_32
    | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize_little_endian_64 | TwosComplement_ConstSize _
    | ASCII_ConstSize _ | ASCII_VarSize_NullTerminated _                                                                -> Some true

/// The values an ACN INTEGER encoding class can write (`intEncodingValueRange`).
type IntEncodingValueRange =
    /// fixed limits (min, max)
    | EncRange of BigInteger * BigInteger
    /// no fixed limit: uPER, null-terminated ASCII / BCD
    | EncNoFixedLimit
    /// a fixed size that holds no value: a negative size, a signed binary class of 0 bits, a signed ASCII class of
    /// 0 characters (the limit formulas would need a negative exponent there)
    | EncNoValue

/// Total over every class value the ACN parser builds (`GetIntEncodingClass` caps the sizes first: "Size must be less
/// than ...", ASCII / BCD digit caps; a size beyond `Int32.MaxValue` bits would overflow `int`). Single source of these
/// limits: `AcnCreateFromAntlr.checkIntHasEnoughSpace` (type range vs encoding) and the present-when INTEGER literal
/// check of `CheckLongReferences.checkChoicePresentWhen` (Issue 357).
/// Also the limit of the run-time check of a mapped value before the encoder writes it (AcnPrimitives.mappedEncodeRange,
/// q/issues.md Issue 475) and of the received-message domain of PresentWhenArithmetic. A signed fixed-size ASCII field
/// of d characters writes a sign character and d-1 digits: `-(10^(d-1)-1) .. 10^(d-1)-1` (Issue 360: the minimum was
/// `-10^(d-1)`, which needs d digits).
let intEncodingValueRange (cls: IntEncodingClass) : IntEncodingValueRange =
    let binary isUnsigned (nBits: BigInteger) =
        match isUnsigned with
        | true  when nBits >= 0I -> EncRange (0I, BigInteger.Pow(2I, int nBits) - 1I)
        | false when nBits >= 1I -> EncRange (-BigInteger.Pow(2I, int (nBits - 1I)), BigInteger.Pow(2I, int (nBits - 1I)) - 1I)
        | true | false           -> EncNoValue
    let ascii isUnsigned (nBits: BigInteger) =
        let digits = nBits / 8I
        match isUnsigned with
        | true  when digits >= 0I -> EncRange (0I, BigInteger.Pow(10I, int digits) - 1I)
        | false when digits >= 1I -> EncRange (-(BigInteger.Pow(10I, int (digits - 1I)) - 1I), BigInteger.Pow(10I, int (digits - 1I)) - 1I)
        | true | false            -> EncNoValue
    let bcd (nBits: BigInteger) =
        let digits = nBits / 4I
        match digits >= 0I with
        | true  -> EncRange (0I, BigInteger.Pow(10I, int digits) - 1I)
        | false -> EncNoValue
    match cls with
    | Integer_uPER                                  -> EncNoFixedLimit
    | PositiveInteger_ConstSize_8                   -> binary true 8I
    | PositiveInteger_ConstSize_big_endian_16       -> binary true 16I
    | PositiveInteger_ConstSize_little_endian_16    -> binary true 16I
    | PositiveInteger_ConstSize_big_endian_32       -> binary true 32I
    | PositiveInteger_ConstSize_little_endian_32    -> binary true 32I
    | PositiveInteger_ConstSize_big_endian_64       -> binary true 64I
    | PositiveInteger_ConstSize_little_endian_64    -> binary true 64I
    | PositiveInteger_ConstSize nBits               -> binary true nBits
    | TwosComplement_ConstSize_8                    -> binary false 8I
    | TwosComplement_ConstSize_big_endian_16        -> binary false 16I
    | TwosComplement_ConstSize_little_endian_16     -> binary false 16I
    | TwosComplement_ConstSize_big_endian_32        -> binary false 32I
    | TwosComplement_ConstSize_little_endian_32     -> binary false 32I
    | TwosComplement_ConstSize_big_endian_64        -> binary false 64I
    | TwosComplement_ConstSize_little_endian_64     -> binary false 64I
    | TwosComplement_ConstSize nBits                -> binary false nBits
    | ASCII_ConstSize nBits                         -> ascii false nBits
    | ASCII_VarSize_NullTerminated _                -> EncNoFixedLimit
    | ASCII_UINT_ConstSize nBits                    -> ascii true nBits
    | ASCII_UINT_VarSize_NullTerminated _           -> EncNoFixedLimit
    | BCD_ConstSize nBits                           -> bcd nBits
    | BCD_VarSize_NullTerminated _                  -> EncNoFixedLimit

let GetEnumeratedEncodingClassWith (warn:SrcLoc -> string -> unit) (integerSizeInBytes:BigInteger) (items:NamedItem list) (alignment: AcnAlignment option) errLoc (p  : IntegerAcnProperties) uperMinSizeInBits uperMaxSizeInBits encodeValues =
    match encodeValues with
    | false ->
        GetIntEncodingClassWith warn integerSizeInBytes alignment errLoc p uperMinSizeInBits uperMaxSizeInBits true
    | true  ->
        let minVal = items |> List.map(fun x -> x.acnEncodeValue) |> List.min
        let maxVal = items |> List.map(fun x -> x.acnEncodeValue) |> List.max
        let uperSizeForValues = GetNumberOfBitsForNonNegativeInteger(maxVal-minVal)
        GetIntEncodingClassWith warn integerSizeInBytes alignment errLoc p uperSizeForValues uperSizeForValues (minVal >= 0I)

(*
 ######
 #     # ######   ##   #
 #     # #       #  #  #
 ######  #####  #    # #
 #   #   #      ###### #
 #    #  #      #    # #
 #     # ###### #    # ######

*)

let GetRealEncodingClass (integerSizeInBytes:BigInteger) (alignment: AcnAlignment option) errLoc (p  : RealAcnProperties) uperMinSizeInBits uperMaxSizeInBits =
    match p.encodingProp.IsNone && p.endiannessProp.IsNone && p.sizeProp.IsNone with
    | true     -> Real_uPER, uperMinSizeInBits, uperMaxSizeInBits + getAlignmentSize alignment
    | false    ->
        let endianness =
            match p.endiannessProp with
            | Some e -> e
            | None   -> BigEndianness
        let encProp =
            match p.encodingProp with
            | Some e -> e
            | None   -> raise(SemanticError(errLoc, "Mandatory ACN property 'encoding' is missing"))
        let ieee754 encClass (nBits:BigInteger) =
            match p.sizeProp with
            | Some _ -> raise(SemanticError(errLoc, "Acn property 'size' cannot be applied to REAL types encoded as IEEE754-1985-32 or IEEE754-1985-64"))
            | None   -> encClass, nBits, nBits + getAlignmentSize alignment
        let scaledInt intEncProp isUnsigned =
            //REAL encoded as scaled integer: delegate size/endianness validation and class
            //selection to the INTEGER machinery, then wrap the resulting class.
            let intProps = {IntegerAcnProperties.encodingProp = Some intEncProp; sizeProp = p.sizeProp; endiannessProp = p.endiannessProp; mappingFunction = None}
            let intEncClass, minSizeInBits, maxSizeInBits = GetIntEncodingClass integerSizeInBytes alignment errLoc intProps uperMinSizeInBits uperMaxSizeInBits isUnsigned
            (if minSizeInBits > 52I then
                let errMsg = "The scaled-integer encoding uses more than 52 bits: the quantization step is below the resolution of double precision arithmetic over most of the REAL range\n"
                Console.Error.WriteLine(AntlrParse.formatSemanticWarning errLoc errMsg))
            //alignment size is already included by GetIntEncodingClass
            Real_ScaledInt intEncClass, minSizeInBits, maxSizeInBits
        match encProp, endianness with
        | IEEE754_32, BigEndianness     -> ieee754 Real_IEEE754_32_big_endian 32I
        | IEEE754_64, BigEndianness     -> ieee754 Real_IEEE754_64_big_endian 64I
        | IEEE754_32, LittleEndianness  -> ieee754 Real_IEEE754_32_little_endian 32I
        | IEEE754_64, LittleEndianness  -> ieee754 Real_IEEE754_64_little_endian 64I
        | AcnGenericTypes.Real_PosInt, _         -> scaledInt PosInt true
        | AcnGenericTypes.Real_TwosComplement, _ -> scaledInt TwosComplement false


(*
 ###    #    #######  #####
  #    # #   #       #     # ##### #####  # #    #  ####
  #   #   #  #       #         #   #    # # ##   # #    #
  #  #     # ######   #####    #   #    # # # #  # #
  #  #######       #       #   #   #####  # #  # # #  ###
  #  #     # #     # #     #   #   #   #  # #   ## #    #
 ### #     #  #####   #####    #   #    # # #    #  ####
*)



let GetStringEncodingClass (alignment: AcnAlignment option) errLoc (p  : StringAcnProperties) (uperMinSizeInBits:BigInteger) (uperMaxSizeInBits:BigInteger) (asn1Min:BigInteger) (asn1Max:BigInteger) alphaSet =
    let lengthDeterminantSize = GetNumberOfBitsForNonNegativeInteger (asn1Max-asn1Min)

    let bAsciiEncoding =
        match p.encodingProp with
        | Some StrAscii     -> true
        | None              -> false
    let charSizeInBits =
        match  bAsciiEncoding with
        | true      -> 8I
        | false     ->
            let allowedBytes = alphaSet |> Array.map(fun c -> (System.Text.Encoding.ASCII.GetBytes (c.ToString())).[0]) |> Set.ofArray
            GetNumberOfBitsForNonNegativeInteger (BigInteger(alphaSet.Length - 1))

    let encClass, minSizeInBits, maxSizeInBits =
        match  bAsciiEncoding, p.sizeProp with
        | false, None                                  ->       Acn_Enc_String_uPER charSizeInBits, uperMinSizeInBits, uperMaxSizeInBits
        | false, Some (StrExternalField longField)     ->       Acn_Enc_String_CharIndex_External_Field_Determinant (charSizeInBits, longField) , asn1Min*charSizeInBits,  asn1Max*charSizeInBits
        | false, Some (StrNullTerminated _)            ->       raise(SemanticError(errLoc, "'size null-terminated' on string types requires 'encoding ASCII'"))
        | false, Some StrDeduced                       ->       raise(SemanticError(errLoc, "'size deduced' on string types requires 'encoding ASCII'"))
        | true, None                                   ->       Acn_Enc_String_uPER_Ascii charSizeInBits, lengthDeterminantSize + asn1Min*charSizeInBits, lengthDeterminantSize + asn1Max*charSizeInBits
        | true, Some (StrExternalField longField)      ->       Acn_Enc_String_Ascii_External_Field_Determinant (charSizeInBits, longField), asn1Min*charSizeInBits,  asn1Max*charSizeInBits
        | true, Some (StrNullTerminated nullChars)             ->       Acn_Enc_String_Ascii_Null_Terminated (charSizeInBits, nullChars), asn1Min*charSizeInBits + (BigInteger (nullChars.Length * 8)),  asn1Max*charSizeInBits + (BigInteger (nullChars.Length * 8))
        | true, Some StrDeduced                        ->       Acn_Enc_String_Ascii_Deduced charSizeInBits, asn1Min*charSizeInBits, asn1Max*charSizeInBits

    encClass, minSizeInBits, maxSizeInBits + getAlignmentSize alignment

//banner text from this link
//http://patorjk.com/software/taag/#p=display&v=2&f=ANSI%20Shadow&t=Octet%20String%0A
(*
 ███████╗███████╗ ██████╗ ██╗   ██╗███████╗███╗   ██╗ ██████╗███████╗     ██████╗ ███████╗     ██████╗  ██████╗████████╗███████╗████████╗ ██╗██████╗ ██╗████████╗    ███████╗████████╗██████╗ ██╗███╗   ██╗ ██████╗
██╔════╝██╔════╝██╔═══██╗██║   ██║██╔════╝████╗  ██║██╔════╝██╔════╝    ██╔═══██╗██╔════╝    ██╔═══██╗██╔════╝╚══██╔══╝██╔════╝╚══██╔══╝██╔╝██╔══██╗██║╚══██╔══╝    ██╔════╝╚══██╔══╝██╔══██╗██║████╗  ██║██╔════╝
███████╗█████╗  ██║   ██║██║   ██║█████╗  ██╔██╗ ██║██║     █████╗      ██║   ██║█████╗      ██║   ██║██║        ██║   █████╗     ██║  ██╔╝ ██████╔╝██║   ██║       ███████╗   ██║   ██████╔╝██║██╔██╗ ██║██║  ███╗
╚════██║██╔══╝  ██║▄▄ ██║██║   ██║██╔══╝  ██║╚██╗██║██║     ██╔══╝      ██║   ██║██╔══╝      ██║   ██║██║        ██║   ██╔══╝     ██║ ██╔╝  ██╔══██╗██║   ██║       ╚════██║   ██║   ██╔══██╗██║██║╚██╗██║██║   ██║
███████║███████╗╚██████╔╝╚██████╔╝███████╗██║ ╚████║╚██████╗███████╗    ╚██████╔╝██║         ╚██████╔╝╚██████╗   ██║   ███████╗   ██║██╔╝   ██████╔╝██║   ██║       ███████║   ██║   ██║  ██║██║██║ ╚████║╚██████╔╝
╚══════╝╚══════╝ ╚══▀▀═╝  ╚═════╝ ╚══════╝╚═╝  ╚═══╝ ╚═════╝╚══════╝     ╚═════╝ ╚═╝          ╚═════╝  ╚═════╝   ╚═╝   ╚══════╝   ╚═╝╚═╝    ╚═════╝ ╚═╝   ╚═╝       ╚══════╝   ╚═╝   ╚═╝  ╚═╝╚═╝╚═╝  ╚═══╝ ╚═════╝
*)

let GetOctetBitSeqofEncodingClass (alignment: AcnAlignment option) errLoc (p  : SizeableAcnProperties) uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max internalMinSize internalMaxSize bOcteOrBitString hasNCount =
    let encClass, minSizeInBits, maxSizeInBits =
        match  p.sizeProp with
        | None                  ->
                // Minimum = minimum count x the element's MINIMUM size, as in the Some arms (Issue 208: the element's
                // maximum made the CONTAINING ranges of a SEQUENCE OF of variable-size elements too narrow or falsely fixed)
                match hasNCount with
                | false  -> SZ_EC_FIXED_SIZE, asn1Min*internalMinSize, asn1Max*internalMaxSize
                | true ->
                    let lenSize  = GetNumberOfBitsForNonNegativeInteger(asn1Max-asn1Min)
                    SZ_EC_LENGTH_EMBEDDED lenSize, asn1Min*internalMinSize + lenSize, asn1Max*internalMaxSize + lenSize
        | Some p                ->
            match p with
            | SzExternalField p     -> SZ_EC_ExternalField p, asn1Min*internalMinSize, asn1Max*internalMaxSize
            | SzNullTerminated tp   -> SZ_EC_TerminationPattern tp,  (BigInteger tp.Value.Length) +  asn1Min*internalMinSize, (BigInteger tp.Value.Length) +  asn1Max*internalMaxSize
            | SzDeduced             ->
                match internalMinSize >= 8I with
                | false -> raise(SemanticError(errLoc, sprintf "'size deduced' requires the SEQUENCE OF element to occupy at least 8 bits (its minimum ACN size is %A bits)" internalMinSize))
                | true  -> SZ_EC_Deduced, asn1Min*internalMinSize, asn1Max*internalMaxSize

    encClass, minSizeInBits, maxSizeInBits + getAlignmentSize alignment

let GetOctetStringEncodingClass (alignment: AcnAlignment option) errLoc (p  : SizeableAcnProperties) uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max hasNCount =
    GetOctetBitSeqofEncodingClass alignment errLoc p   uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max 8I 8I true hasNCount

let GetBitStringEncodingClass (alignment: AcnAlignment option) errLoc (p  : SizeableAcnProperties) uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max hasNCount =
    match p.sizeProp with
    | Some SzDeduced -> raise(SemanticError(errLoc, "'size deduced' is not applicable to BIT STRING (its element occupies a single bit, which is below the byte-padding resolution)"))
    | _              -> GetOctetBitSeqofEncodingClass alignment errLoc p   uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max 1I 1I true hasNCount

let GetSequenceOfEncodingClass (alignment: AcnAlignment option) errLoc (p  : SizeableAcnProperties) uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max internalMinSize internalMaxSize hasNCount =
    GetOctetBitSeqofEncodingClass alignment errLoc p   uperMinSizeInBits uperMaxSizeInBits asn1Min asn1Max internalMinSize internalMaxSize false hasNCount


let GetNullEncodingClass (alignment: AcnAlignment option) errLoc (p  : NullTypeAcnProperties) =
    let sz =
        match p.encodingPattern with
        | None -> 0I
        | Some (PATTERN_PROP_BITSTR_VALUE p) -> p.Value.Length.AsBigInt
        | Some (PATTERN_PROP_OCTSTR_VALUE p) -> (p.Length*8).AsBigInt
    sz, sz + getAlignmentSize alignment

let GetBooleanEncodingClass (alignment: AcnAlignment option) errLoc (p  : BooleanAcnProperties) =
    let sz =
        match p.encodingPattern with
        | None -> 1I
        | Some p -> p.bitValLength.AsBigInt
    sz, sz + getAlignmentSize alignment


let GetChoiceEncodingClass  (allChildren : ChChildInfo list) (alignment: AcnAlignment option) errLoc (p  : ChoiceAcnProperties) =
    // The encoding has no index and no contents for an ALWAYS ABSENT alternative (WITH COMPONENTS {x ABSENT}),
    // as the backend encodes it (AcnChoice.isAcnChild): counting it made the sizes one bit too large, and the
    // trailing constant of a 'size deduced' field before such a CHOICE wrong.
    let children =
        match allChildren |> List.filter (fun c -> c.Optionality <> Some ChoiceAlwaysAbsent) with
        | []       -> allChildren
        | encoded  -> encoded
    let maxChildSize = children |> List.map(fun c -> c.Type.acnMaxSizeInBits) |> Seq.max
    let minChildSize = children |> List.map(fun c -> c.Type.acnMinSizeInBits) |> Seq.min

    let presenceDeterminantByAcn =
        p.enumDeterminant.IsSome || (children |> Seq.exists(fun z -> not z.acnPresentWhenConditions.IsEmpty))

    match presenceDeterminantByAcn with
    | false      ->
        let indexSize = GetChoiceUperDeterminantLengthInBits(BigInteger(Seq.length children))
        indexSize + minChildSize, indexSize + maxChildSize + getAlignmentSize alignment
    | true   ->
        minChildSize, maxChildSize + getAlignmentSize alignment

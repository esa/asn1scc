module Asn1AcnAstUtilFunctions

open System.Numerics
open Antlr.Runtime.Tree
open Antlr.Runtime
open System
open FsUtils
open CommonTypes
open Asn1AcnAst



let toByte sizeInBits =
    sizeInBits/8I + (if sizeInBits % 8I = 0I then 0I else 1I)

type Asn1TypeKind with
    member this.ActualType =
        match this with
        | ReferenceType t -> t.resolvedType.Kind.ActualType
        | _ -> this

    member this.uperMinSizeInBits =
        match this with
        | Integer        x -> x.uperMinSizeInBits
        | Real           x -> x.uperMinSizeInBits
        | IA5String      x -> x.uperMinSizeInBits
        | NumericString  x -> x.uperMinSizeInBits
        | OctetString    x -> x.uperMinSizeInBits
        | TimeType       x -> x.uperMinSizeInBits
        | NullType       x -> x.uperMinSizeInBits
        | BitString      x -> x.uperMinSizeInBits
        | Boolean        x -> x.uperMinSizeInBits
        | Enumerated     x -> x.uperMinSizeInBits
        | SequenceOf     x -> x.uperMinSizeInBits
        | Sequence       x -> x.uperMinSizeInBits
        | Choice         x -> x.uperMinSizeInBits
        | ObjectIdentifier x -> x.uperMinSizeInBits
        | ReferenceType  x -> x.uperMinSizeInBits


    member this.uperMaxSizeInBits =
        match this with
        | Integer        x -> x.uperMaxSizeInBits
        | Real           x -> x.uperMaxSizeInBits
        | IA5String      x -> x.uperMaxSizeInBits
        | NumericString  x -> x.uperMaxSizeInBits
        | OctetString    x -> x.uperMaxSizeInBits
        | TimeType       x -> x.uperMaxSizeInBits
        | NullType       x -> x.uperMaxSizeInBits
        | BitString      x -> x.uperMaxSizeInBits
        | Boolean        x -> x.uperMaxSizeInBits
        | Enumerated     x -> x.uperMaxSizeInBits
        | SequenceOf     x -> x.uperMaxSizeInBits
        | Sequence       x -> x.uperMaxSizeInBits
        | Choice         x -> x.uperMaxSizeInBits
        | ObjectIdentifier x -> x.uperMaxSizeInBits
        | ReferenceType  x -> x.uperMaxSizeInBits

    member this.acnMinSizeInBits =
        match this with
        | Integer        x -> x.acnMinSizeInBits
        | Real           x -> x.acnMinSizeInBits
        | IA5String      x -> x.acnMinSizeInBits
        | NumericString  x -> x.acnMinSizeInBits
        | OctetString    x -> x.acnMinSizeInBits
        | TimeType       x -> x.acnMinSizeInBits
        | NullType       x -> x.acnMinSizeInBits
        | BitString      x -> x.acnMinSizeInBits
        | Boolean        x -> x.acnMinSizeInBits
        | Enumerated     x -> x.acnMinSizeInBits
        | SequenceOf     x -> x.acnMinSizeInBits
        | Sequence       x -> x.acnMinSizeInBits
        | Choice         x -> x.acnMinSizeInBits
        | ObjectIdentifier x -> x.acnMinSizeInBits
        | ReferenceType  x -> x.acnMinSizeInBits

    member this.acnMaxSizeInBits =
        match this with
        | Integer        x -> x.acnMaxSizeInBits
        | Real           x -> x.acnMaxSizeInBits
        | IA5String      x -> x.acnMaxSizeInBits
        | NumericString  x -> x.acnMaxSizeInBits
        | OctetString    x -> x.acnMaxSizeInBits
        | TimeType       x -> x.acnMaxSizeInBits
        | NullType       x -> x.acnMaxSizeInBits
        | BitString      x -> x.acnMaxSizeInBits
        | Boolean        x -> x.acnMaxSizeInBits
        | Enumerated     x -> x.acnMaxSizeInBits
        | SequenceOf     x -> x.acnMaxSizeInBits
        | Sequence       x -> x.acnMaxSizeInBits
        | Choice         x -> x.acnMaxSizeInBits
        | ObjectIdentifier x -> x.acnMaxSizeInBits
        | ReferenceType  x -> x.acnMaxSizeInBits

type Asn1Type with
    member this.uperMinSizeInBits = this.Kind.uperMinSizeInBits

    member this.uperMaxSizeInBits = this.Kind.uperMaxSizeInBits

    member this.acnMinSizeInBits = this.Kind.acnMinSizeInBits

    member this.acnMaxSizeInBits = this.Kind.acnMaxSizeInBits

    member this.maxSizeInBits (enc: Asn1Encoding): BigInteger =
        match enc with
        | UPER -> this.uperMaxSizeInBits
        | ACN -> this.acnMaxSizeInBits
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.ActualType =
        match this.Kind with
        | ReferenceType t-> t.resolvedType.ActualType
        | _ -> this


    member this.isComplexType =
        match this.Kind with
        | ReferenceType t-> t.resolvedType.isComplexType
        | Integer      _ -> false
        | Real         _ -> false
        | IA5String    _ -> false
        | NumericString _ -> false
        | OctetString  _ -> false
        | NullType     _ -> false
        | TimeType     _ -> false
        | BitString    _ -> false
        | Boolean      _ -> false
        | Enumerated   _ -> false
        | SequenceOf   _ -> true
        | Sequence     _ -> true
        | Choice       _ -> true
        | ObjectIdentifier _ -> false

    member this.isStringType =
        match this.Kind with
        | IA5String    _
        | NumericString _ -> true
        | ReferenceType t-> t.resolvedType.isStringType
        | _             -> false

    member this.typeDefinitionOrReference : Map<ProgrammingLanguage, TypeDefinitionOrReference> =
        match this.Kind with
        | Integer      t -> t.definitionOrRef
        | Real         t -> t.definitionOrRef
        | NumericString t -> t.definitionOrRef
        | IA5String    t -> t.definitionOrRef
        | OctetString  t -> t.definitionOrRef
        | NullType     t -> t.definitionOrRef
        | BitString    t -> t.definitionOrRef
        | Boolean      t -> t.definitionOrRef
        | Enumerated   t -> t.definitionOrRef
        | ObjectIdentifier t -> t.definitionOrRef
        | TimeType t      -> t.definitionOrRef
        | SequenceOf   t -> t.definitionOrRef
        | Sequence     t -> t.definitionOrRef
        | Choice       t -> t.definitionOrRef
        | ReferenceType t-> t.definitionOrRef

    member this.FT_TypeDefinition =
        match this.Kind with
        | Integer      o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | ObjectIdentifier      o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | Real         o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | IA5String    o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_StringTypeDefinition d)) |> Map.ofList
        | NumericString o -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_StringTypeDefinition d)) |> Map.ofList
        | OctetString  o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_SizeableTypeDefinition d)) |> Map.ofList
        | TimeType     o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | NullType     o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | BitString    o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_SizeableTypeDefinition d)) |> Map.ofList
        | Boolean      o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_PrimitiveTypeDefinition d)) |> Map.ofList
        | Enumerated   o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_EnumeratedTypeDefinition d)) |> Map.ofList
        | SequenceOf   o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_SizeableTypeDefinition d)) |> Map.ofList
        | Sequence     o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_SequenceTypeDefinition d)) |> Map.ofList
        | Choice       o  -> o.typeDef |> Map.toList |> List.map (fun (l, d) -> (l, FE_ChoiceTypeDefinition d)) |> Map.ofList
        | ReferenceType o->  o.typeDef

    member this.SaveBitStreamPosition =
        match this.Kind with
        | ReferenceType t-> t.resolvedType.SaveBitStreamPosition
        | Integer      _ -> false
        | Real         _ -> false
        | IA5String    _ -> false
        | NumericString _ ->false
        | OctetString  _ -> false
        | TimeType     _ -> false
        | NullType     o -> o.acnProperties.savePosition
        | BitString    _ -> false
        | Boolean      _ -> false
        | Enumerated   _ -> false
        | SequenceOf   _ -> false
        | Sequence     _ -> false
        | Choice       _ -> false
        | ObjectIdentifier _ -> false


//    member this.tasInfo =
//        match this.typeAssignmentInfo with
//        | Some (TypeAssignmentInfo tasInfo)  -> Some tasInfo
//        | Some (ValueAssignmentInfo tasInfo)  -> None
//        | None          ->
//            match this.inheritInfo with
//            | Some tasInfo  -> Some tasInfo.AsTasInfo
//            | None          -> None

type AcnInsertedType with
    member this.acnMinSizeInBits =
        match this with
        | AcnInteger        x -> x.acnMinSizeInBits
        | AcnNullType       x -> x.acnMinSizeInBits
        | AcnBoolean        x -> x.acnMinSizeInBits
        | AcnReferenceToEnumerated x -> x.enumerated.acnMinSizeInBits
        | AcnReferenceToIA5String x -> x.str.acnMinSizeInBits
    member this.acnMaxSizeInBits =
        match this with
        | AcnInteger        x -> x.acnMaxSizeInBits
        | AcnNullType       x -> x.acnMaxSizeInBits
        | AcnBoolean        x -> x.acnMaxSizeInBits
        | AcnReferenceToEnumerated x -> x.enumerated.acnMaxSizeInBits
        | AcnReferenceToIA5String x -> x.str.acnMaxSizeInBits
    member this.acnAlignment =
        match this with
        | AcnInteger        x -> x.acnAlignment
        | AcnNullType       x -> x.acnAlignment
        | AcnBoolean        x -> x.acnAlignment
        | AcnReferenceToEnumerated x -> x.acnAlignment
        | AcnReferenceToIA5String x -> x.acnAlignment
    member this.Location =
        match this with
        | AcnInteger        x -> x.Location
        | AcnNullType       x -> x.Location
        | AcnBoolean        x -> x.Location
        | AcnReferenceToEnumerated x -> x.tasName.Location
        | AcnReferenceToIA5String x -> x.tasName.Location

let getBitStringMaxOctets (maxSize:SIZE) =
    int (ceil ((double maxSize.uper)/8.0))

type BitString with
    member this.MaxOctets = getBitStringMaxOctets this.maxSize

type Asn1Child with
    member this.getBackendName0 l =
        match l with
        | CommonTypes.C         -> this._c_name
        | CommonTypes.Scala     -> this._scala_name
        | CommonTypes.Ada       -> this._ada_name
        | CommonTypes.Rust      -> this._rust_name
        | CommonTypes.Python    -> this._python_name

    member this.acnMinSizeInBits =
        match this.Optionality with
        | Some(AlwaysAbsent) -> 0I
        | _ -> this.Type.acnMinSizeInBits

    member this.acnMaxSizeInBits =
        match this.Optionality with
        | Some(AlwaysAbsent) -> 0I
        | _ -> this.Type.acnMaxSizeInBits

    member this.uperMinSizeInBits =
        match this.Optionality with
        | Some(AlwaysAbsent) -> 0I
        | _ -> this.Type.uperMinSizeInBits

    member this.uperMaxSizeInBits =
        match this.Optionality with
        | Some(AlwaysAbsent) -> 0I
        | _ -> this.Type.uperMaxSizeInBits

    member this.maxSizeInBits (enc: Asn1Encoding): BigInteger =
        match enc with
        | UPER -> this.uperMaxSizeInBits
        | ACN -> this.acnMaxSizeInBits
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

type SeqChildInfo with
    member this.Name =
        match this with
        | Asn1Child x   -> x.Name
        | AcnChild  x   -> x.Name

    member this.acnMinSizeInBits =
        match this with
        | Asn1Child x -> x.acnMinSizeInBits
        | AcnChild  x -> x.Type.acnMinSizeInBits
    member this.acnMaxSizeInBits =
        match this with
        | Asn1Child x -> x.acnMaxSizeInBits
        | AcnChild  x -> x.Type.acnMaxSizeInBits
    member this.acnAlignment =
        match this with
        | Asn1Child x   -> x.Type.acnAlignment
        | AcnChild  x   -> x.Type.acnAlignment
    member this.Optionality =
        match this with
        | Asn1Child x   -> x.Optionality
        | AcnChild  x   -> None

    member this.maxSizeInBits (enc: Asn1Encoding): BigInteger =
        match enc with
        | UPER ->
            match this with
            | Asn1Child x -> x.uperMaxSizeInBits
            | AcnChild x -> raise (BugErrorException $"Unexpected UPER encoding for ACN child {x.Name}")
        | ACN -> this.acnMaxSizeInBits
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")
    member this.savePosition =
        match this with
        | AcnChild z ->
            match z.Type with
            | Asn1AcnAst.AcnNullType nt when nt.acnProperties.savePosition   ->  true
            | _     -> false
        | Asn1Child z ->
            match z.Type.Kind with
            | Asn1AcnAst.NullType nt when nt.acnProperties.savePosition         -> true
            | _                     -> false


let rec getASN1Name  (t:Asn1Type) =
    match t.Kind with
    | Integer       _  -> "INTEGER"
    | Real          _  -> "REAL"
    | IA5String     _  -> "IA5String"
    | NumericString _  -> "NumericString"
    | OctetString   _  -> "OCTET STRING"
    | NullType      _  -> "NULL"
    | BitString     _  -> "BIT STRING"
    | Boolean       _  -> "BOOLEAN"
    | Enumerated    _  -> "ENUMERATED"
    | SequenceOf    _  -> "SEQUENCE OF"
    | Sequence      _  -> "SEQUENCE"
    | Choice        _  -> "CHOICE"
    | TimeType      _  -> "TIME"
    | ObjectIdentifier o when o.relativeObjectId    -> "RELATIVE-OID"
    | ObjectIdentifier _    -> "OBJECT IDENTIFIER"
    | ReferenceType r  -> getASN1Name r.resolvedType


type AcnReferenceToEnumerated with
    member this.getType (r:AstRoot) =
        match r.Files |> Seq.collect(fun f -> f.Modules) |> Seq.tryFind (fun m -> m.Name.Value = this.modName.Value) with
        | None  -> raise (SemanticError(this.modName.Location, (sprintf "No module defined with name '%s'" this.modName.Value)))
        | Some m ->
            match m.TypeAssignments |> Seq.tryFind(fun ts -> ts.Name.Value = this.tasName.Value) with
            | None -> raise (SemanticError(this.modName.Location, (sprintf "No type assignment with name '%s' is defined in mode '%s'" this.tasName.Value this.modName.Value)))
            | Some tas -> tas.Type


let getIntEncodingClassByUperRange (args:CommandLineSettings) (uperRange:BigIntegerUperRange) =
    let int64  = ASN1SCC_Int64 (BigInteger System.Int64.MinValue,  BigInteger System.Int64.MaxValue)
    let int32  = ASN1SCC_Int32 (BigInteger System.Int32.MinValue,  BigInteger System.Int32.MaxValue)
    let int16  = ASN1SCC_Int16 (BigInteger System.Int16.MinValue,  BigInteger System.Int16.MaxValue)
    let  int8  = ASN1SCC_Int8  (BigInteger System.SByte.MinValue,  BigInteger System.SByte.MaxValue)

    let uint64 = ASN1SCC_UInt64 (0I,  BigInteger System.UInt64.MaxValue)
    let uint32 = ASN1SCC_UInt32 (0I,  BigInteger System.UInt32.MaxValue)
    let uint16 = ASN1SCC_UInt16 (0I,  BigInteger System.UInt16.MaxValue)
    let  uint8 = ASN1SCC_UInt8  (0I,  BigInteger System.Byte.MaxValue)

    let fat_uint = ASN1SCC_UInt (0I,  args.UIntMax)
    let fat_int = ASN1SCC_Int (args.SIntMin,  args.SIntMax)

    let getUClass (x:BigInteger) =
        match args.slim with
        | true ->
            if   x > BigInteger System.UInt32.MaxValue then uint64
            elif x > BigInteger System.UInt16.MaxValue then uint32
            elif x > BigInteger System.Byte.MaxValue then   uint16
            else uint8
        | false -> fat_uint
    let getSClass (a:BigInteger) (b:BigInteger)=
        match args.slim with
        | true ->
            if   BigInteger System.SByte.MinValue <= a && b <= BigInteger System.SByte.MaxValue then int8
            elif BigInteger System.Int16.MinValue <= a && b <= BigInteger System.Int16.MaxValue then int16
            elif BigInteger System.Int32.MinValue <= a && b <= BigInteger System.Int32.MaxValue then int32
            else
                int64
        | false -> (ASN1SCC_Int (args.SIntMin,  args.SIntMax))

    let foo slim8 slim4 fat =
        match args.slim with
        | true -> if args.integerSizeInBytes = 8I then slim8 else slim4
        | false -> fat

    match uperRange with
    | Concrete  (a,b) when a >= 0I -> getUClass b
    | Concrete  (a,b)              -> getSClass a b
    | NegInf    _                  -> foo int64 int32 fat_int
    | PosInf   a when a >= 0I      -> foo uint64 uint32 fat_uint
    | PosInf  _                    -> foo int64 int32 fat_int
    | Full                         -> foo int64 int32 fat_int


type Integer with
    member this.AllCons  = this.cons@this.withcons
    //member this.getClass (args:CommandLineSettings)  =   getIntEncodingClassByUperRange args this.uperRange

type IntegerClass with
    member this.Min =
        match this with
        | ASN1SCC_Int8      (a,_) -> a
        | ASN1SCC_Int16     (a,_) -> a
        | ASN1SCC_Int32     (a,_) -> a
        | ASN1SCC_Int64     (a,_) -> a
        | ASN1SCC_Int       (a,_) -> a
        | ASN1SCC_UInt8     (a,_) -> a
        | ASN1SCC_UInt16    (a,_) -> a
        | ASN1SCC_UInt32    (a,_) -> a
        | ASN1SCC_UInt64    (a,_) -> a
        | ASN1SCC_UInt      (a,_) -> a
    member this.Max =
        match this with
        | ASN1SCC_Int8      (_,b) -> b
        | ASN1SCC_Int16     (_,b) -> b
        | ASN1SCC_Int32     (_,b) -> b
        | ASN1SCC_Int64     (_,b) -> b
        | ASN1SCC_Int       (_,b) -> b
        | ASN1SCC_UInt8     (_,b) -> b
        | ASN1SCC_UInt16    (_,b) -> b
        | ASN1SCC_UInt32    (_,b) -> b
        | ASN1SCC_UInt64    (_,b) -> b
        | ASN1SCC_UInt      (_,b) -> b
    member this.IsPositive =
        match this with
        | ASN1SCC_Int8      (_) -> false
        | ASN1SCC_Int16     (_) -> false
        | ASN1SCC_Int32     (_) -> false
        | ASN1SCC_Int64     (_) -> false
        | ASN1SCC_Int       (_) -> false
        | ASN1SCC_UInt8     (_) -> true
        | ASN1SCC_UInt16    (_) -> true
        | ASN1SCC_UInt32    (_) -> true
        | ASN1SCC_UInt64    (_) -> true
        | ASN1SCC_UInt      (_) -> true


/// The enumeration index of each item of an ENUMERATED (X.691 13.1, X.680 3.6.10): its position, from 0, after sorting
/// the items by value. It counts every item of the type: no constraint on an ENUMERATED is PER-visible (X.691 13.3 NOTE).
/// The number uPER writes for an item (q/issues.md Issue 461, cycle en1).
let enumerationIndexesOfValues (namesAndValues:(string * BigInteger) list) : Map<string, BigInteger> =
    namesAndValues |> List.sortBy snd |> List.mapi (fun j (name, _) -> name, BigInteger j) |> Map.ofList

let enumerationIndexes (items:NamedItem list) : Map<string, BigInteger> =
    items |> List.map (fun i -> i.Name.Value, i.definitionValue) |> enumerationIndexesOfValues

/// q/issues.md Issue 469 (cycle if1): how an --acn-v2 PatchDet writes an ENUMERATED determinant field whose encoding has
/// no InitDet / PatchDet pair of its own (C / Ada ILangGeneric.getDeferredDetFunctions). Its values are the items' ACN
/// numbers, known when the code is generated, so the PatchDet can write a precomputed form of each:
/// - EnumPatchBits nBits: BCD / ASCII of a fixed size, the bits of the item's encoding read as an unsigned integer (first
///   bit = most significant), written by Acn_PatchDet_ConstSize (at most word size - 1 bits: the AcnExternalField check);
/// - EnumPatchUnsignedLE16 / 32: two's complement little-endian of 16 / 32 bits, the item's number modulo 2^16 / 2^32
///   written by the unsigned little-endian pair Acn_PatchDet_U16_LE / U32_LE (the same octets; at most UINT32_MAX: a
///   literal of every word size);
/// - EnumPatchNone: a variable width (null-terminated BCD / ASCII), two's complement little-endian of 64 bits (an
///   ENUMERATED with this encoding has a negative number, whose modulus 2^64 is no C literal and which U64_LE does not
///   write at word size 4), or the classes with a pair of their own.
type EnumDeterminantPatch =
    | EnumPatchBits of BigInteger
    | EnumPatchUnsignedLE16
    | EnumPatchUnsignedLE32
    | EnumPatchNone

let enumDeterminantPatch (enc:IntEncodingClass) : EnumDeterminantPatch =
    match enc with
    | BCD_ConstSize nBits | ASCII_ConstSize nBits | ASCII_UINT_ConstSize nBits -> EnumPatchBits nBits
    | TwosComplement_ConstSize_little_endian_16 -> EnumPatchUnsignedLE16
    | TwosComplement_ConstSize_little_endian_32 -> EnumPatchUnsignedLE32
    | TwosComplement_ConstSize_little_endian_64
    | Integer_uPER | PositiveInteger_ConstSize_8 | PositiveInteger_ConstSize_big_endian_16
    | PositiveInteger_ConstSize_little_endian_16 | PositiveInteger_ConstSize_big_endian_32
    | PositiveInteger_ConstSize_little_endian_32 | PositiveInteger_ConstSize_big_endian_64
    | PositiveInteger_ConstSize_little_endian_64 | PositiveInteger_ConstSize _ | TwosComplement_ConstSize_8
    | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_big_endian_32
    | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize _ | ASCII_VarSize_NullTerminated _
    | ASCII_UINT_VarSize_NullTerminated _ | BCD_VarSize_NullTerminated _ -> EnumPatchNone

/// q/issues.md Issue 469 (cycle if1): the bits BCD / ASCII of a fixed size write for the number n, as an unsigned integer
/// of nBits bits (digits / characters most significant first, as Acn_Enc_Int_BCD_ConstSize, Acn_Enc_UInt_ASCII_ConstSize
/// and Acn_Enc_SInt_ASCII_ConstSize write them: zero digits on the left, ASCII_ConstSize a sign character first); None
/// when the encoding cannot hold n. The front end's limits do not exclude that: a signed ASCII field of d characters
/// accepts -10^(d-1) while it holds a sign and d - 1 digits (Issue 360; if1 code review R1: -100 in 24 bits).
let private constSizeDigitBits (enc:IntEncodingClass) (n:BigInteger) : BigInteger option =
    let digits (v:BigInteger) = (if v.IsZero then [] else (v.ToString(Globalization.CultureInfo.InvariantCulture) |> Seq.map (fun c -> BigInteger (int c - int '0')) |> Seq.toList))
    // the units (most significant first), each of unitBits bits, as one integer
    let pack (unitBits:int) (units:BigInteger list) = units |> List.fold (fun acc u -> acc * BigInteger.Pow (2I, unitBits) + u) 0I
    let padTo (count:BigInteger) (units:BigInteger list) =
        match BigInteger units.Length <= count with
        | true  -> Some (List.replicate (int count - units.Length) 0I @ units)
        | false -> None
    match enc with
    | BCD_ConstSize nBits when n >= 0I ->
        digits n |> padTo (nBits / 4I) |> Option.map (pack 4)
    | ASCII_UINT_ConstSize nBits when n >= 0I ->
        digits n |> padTo (nBits / 8I) |> Option.map (fun ds -> pack 8 (ds |> List.map (fun d -> d + 48I)))
    | ASCII_ConstSize nBits ->
        let sign = if n >= 0I then 43I else 45I    // '+' / '-'
        digits (BigInteger.Abs n) |> padTo (nBits / 8I - 1I)
        |> Option.map (fun ds -> pack 8 (sign :: (ds |> List.map (fun d -> d + 48I))))
    | BCD_ConstSize _ | ASCII_UINT_ConstSize _
    | Integer_uPER | PositiveInteger_ConstSize_8 | PositiveInteger_ConstSize_big_endian_16
    | PositiveInteger_ConstSize_little_endian_16 | PositiveInteger_ConstSize_big_endian_32
    | PositiveInteger_ConstSize_little_endian_32 | PositiveInteger_ConstSize_big_endian_64
    | PositiveInteger_ConstSize_little_endian_64 | PositiveInteger_ConstSize _ | TwosComplement_ConstSize_8
    | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_big_endian_32
    | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize _ | ASCII_VarSize_NullTerminated _
    | ASCII_UINT_VarSize_NullTerminated _ | BCD_VarSize_NullTerminated _
    | TwosComplement_ConstSize_little_endian_16 | TwosComplement_ConstSize_little_endian_32
    | TwosComplement_ConstSize_little_endian_64 -> None

/// q/issues.md Issue 469 (cycle if1): what an --acn-v2 PatchDet of an ENUMERATED determinant field writes for the field's
/// item (enumDeterminantPatch): the item's ACN number, its encoding's bits (BCD / ASCII), or the number modulo 2^N
/// (two's complement little-endian). Every value site uses it: the CHOICE consumer's switch, the fallback, the Ada
/// contract constant.
/// None for an item whose number a BCD / ASCII class cannot encode: AcnExternalField.checkDeferredDeterminantEncodings
/// rejects every deferred field with such an item (located error, if1 code review R1) before any code is built.
let tryEnumDeterminantPatchValue (enm:Enumerated) (itm:NamedItem) : BigInteger option =
    match enumDeterminantPatch enm.acnEncodingClass with
    | EnumPatchBits _       -> constSizeDigitBits enm.acnEncodingClass itm.acnEncodeValue
    | EnumPatchUnsignedLE16 -> Some (((itm.acnEncodeValue % 65536I) + 65536I) % 65536I)
    | EnumPatchUnsignedLE32 -> Some (((itm.acnEncodeValue % 4294967296I) + 4294967296I) % 4294967296I)
    | EnumPatchNone         -> Some itm.acnEncodeValue

let enumDeterminantPatchValue (enm:Enumerated) (itm:NamedItem) : BigInteger =
    match tryEnumDeterminantPatchValue enm itm with
    | Some v -> v
    | None   -> raise (BugErrorException (sprintf "--acn-v2: the item %s (number %O) cannot be encoded with %A (checkDeferredDeterminantEncodings rejects it)" itm.Name.Value itm.acnEncodeValue enm.acnEncodingClass))

/// q/issues.md Issue 449 (cycle pw4b), cycle en2: whether the ACN encoder / decoder of an ENUMERATED use the switch-free
/// code of `-eee` (C: StgC/acn_c.stg EnumeratedEncValues_no_switch_*) instead of the switch over the items: for every type
/// with at least the `-eee` number of items, as the uPER codecs and the validators (CommandLineSettings.isEnumEfficientEnabled).
/// The switch-free code writes every item's ACN number (acnEncodeValue), as the switch does (acnEnumNumbering).
let acnEnumEfficient (args:CommandLineSettings) (o:Enumerated) =
    args.isEnumEfficientEnabled o.items.Length

/// Cycle en2: how the switch-free ACN codec of an ENUMERATED (acnEnumEfficient) finds the number of an item and the item
/// of a number. The C value is searched in the values array of the type definition (every item sorted by value since
/// cycle en1, Issue 462; a subtype uses the array of its parent), giving the item's enumeration index.
/// - EnumNumberIsIndex: every item's ACN number is its enumeration index (no encode-values, enumerationIndexes);
/// - EnumNumberIsValue: every item's ACN number is its ASN.1 value (encode-values, no item number that differs);
/// - EnumNumberFromTable: other numbers (encode-values with item numbers `{ e1 [5] }`): the number of each item in the order of the
///   values array (the encoder), and the numbers sorted with the item of each (the decoder), in function-local tables.
type AcnEnumNumbering =
    | EnumNumberIsIndex
    | EnumNumberIsValue
    | EnumNumberFromTable

let acnEnumNumbering (o:Enumerated) : AcnEnumNumbering =
    let index = enumerationIndexes o.items
    match o.encodeValues with
    | true when o.items |> List.forall (fun i -> i.acnEncodeValue = i.definitionValue)   -> EnumNumberIsValue
    | false when o.items |> List.forall (fun i -> i.acnEncodeValue = index.[i.Name.Value]) -> EnumNumberIsIndex
    | true | false                                                                       -> EnumNumberFromTable

let getAcnIntegerClass (args:CommandLineSettings) (i:AcnInteger) =
    i.intClass

type ObjectIdentifier with
    member this.AllCons  = this.cons@this.withcons

type TimeType with
    member this.AllCons  = this.cons@this.withcons

let getRealEncodingClass (bSlim:bool) (acnEncodingClass:RealEncodingClass) =
    match bSlim with
    | true ->
        match acnEncodingClass with
        | Real_uPER                         -> ASN1SCC_REAL
        | Real_IEEE754_32_big_endian        -> ASN1SCC_FP32
        | Real_IEEE754_64_big_endian        -> ASN1SCC_FP64
        | Real_IEEE754_32_little_endian     -> ASN1SCC_FP32
        | Real_IEEE754_64_little_endian     -> ASN1SCC_FP64
        | Real_ScaledInt _                  -> ASN1SCC_REAL
    | false -> ASN1SCC_REAL

type Real             with
    member this.AllCons  = this.cons@this.withcons
    member this.getClass (_:CommandLineSettings)  = this.storageClass


type StringType       with
    member this.AllCons  = this.cons@this.withcons
    member this.isFixedSize = this.minSize.uper = this.maxSize.uper
    member this.isVariableSize = not this.isFixedSize


type OctetString      with
    member this.AllCons  = this.cons@this.withcons
    member this.isFixedSize = this.minSize.uper = this.maxSize.uper
    member this.isVariableSize = not this.isFixedSize

type NullType         with
    member this.AllCons  = []

type BitString        with
    member this.AllCons  = this.cons@this.withcons
    member this.isFixedSize = this.minSize.uper = this.maxSize.uper
    member this.isVariableSize = not this.isFixedSize

type Boolean          with
    member this.AllCons  = this.cons@this.withcons

type Enumerated       with
    member this.AllCons  = this.cons@this.withcons

type SequenceOf       with
    member this.AllCons  = this.cons@this.withcons
    member this.isFixedSize = this.minSize.uper = this.maxSize.uper
    member this.isVariableSize = not this.isFixedSize

type Sequence         with
    member this.AllCons  = this.cons@this.withcons

type Choice           with
    member this.AllCons  = this.cons@this.withcons

//type ReferenceType    with
//    member this.AllCons  = this.cons@this.withcons


type Asn1Value with
    member this.getBackendName () =
        "unnamed_variable"



type Asn1OrAcnOrPrmType =
    | ACN_INSERTED_TYPE of AcnInsertedType
    | ASN1_TYPE         of Asn1Type
    | ACN_PARAMETER     of Asn1Type*AcnGenericTypes.AcnParameter

(*
let locateTypeByRefId (r:AstRoot) (ReferenceToType nodes) =
    let origPath = ReferenceToType nodes
    let rec locateType (parent:Asn1OrAcnOrPrmType) (nodes:ScopeNode list) =
        match nodes with
        | []                        -> parent
        | (SEQ_CHILD chName)::rest  ->
            match parent with
            | ASN1_TYPE t ->
                match t.Kind with
                | Sequence  seq ->
                    match seq.children |> Seq.tryFind(fun ch -> ch.Name.Value = chName) with
                    | Some (Asn1Child x)   -> locateType (ASN1_TYPE x.Type) rest
                    | Some (AcnChild  x)   -> locateType (ACN_INSERTED_TYPE x.Type) rest
                    | None      -> raise(UserException(sprintf "Invalid child name '%s'" chName ))
                | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
            | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
        | (CH_CHILD (chName, _))::rest  ->
            match parent with
            | ASN1_TYPE t ->
                match t.Kind with
                | Choice  choice ->
                    match choice.children |> Seq.tryFind(fun ch -> ch.Name.Value = chName) with
                    | Some x   -> locateType (ASN1_TYPE x.Type) rest
                    | None     -> raise(UserException(sprintf "Invalid child name '%s'" chName ))
                | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
            | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
        | SQF::rest ->
            match parent with
            | ASN1_TYPE t ->
                match t.Kind with
                | SequenceOf sqof -> locateType (ASN1_TYPE sqof.child) rest
                | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
            | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
        | (PRM prmName)::[] ->
            match parent with
            | ASN1_TYPE t ->
                match t.acnParameters |> Seq.tryFind(fun p -> p.name = prmName) with
                | Some p    -> ACN_PARAMETER (t, p)
                | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
            | _  -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))
        | _     -> raise(UserException(sprintf "Invalid path '%s'" origPath.AsString ))

    match nodes with
    | (MD mdName)::(TA tasName)::restPath    ->
        let md =
            match r.Files |> List.collect(fun f -> f.Modules) |> Seq.tryFind (fun m -> m.Name.Value = mdName) with
            | Some md -> md
            | None    -> raise(UserException(sprintf "Invalid module name '%s'" mdName ))
        let tas =
            match md.TypeAssignments |> Seq.tryFind(fun tas -> tas.Name.Value = tasName) with
            | Some tas -> tas
            | None    -> raise(UserException(sprintf "Invalid tas name '%s'" tasName ))
        locateType (ASN1_TYPE tas.Type) restPath
    | _                 -> raise(UserException(sprintf "Invalid module name " ))

*)

type AstRoot with
    member r.Modules = r.Files |> List.collect(fun f -> f.Modules)
    member r.GetModuleByName(name:StringLoc)  =
        TL "GetModuleByName" (fun () ->
        let (n,loc) = name.AsTupple
        //match r.Modules |> Seq.tryFind( fun m -> m.Name = name)  with
        match r.modulesMap.TryFind n with
        | Some(m) -> m
        | None    -> raise(SemanticError(loc, sprintf "No Module Defined with name: %s" n )))

type Asn1Module with
    member this.ExportedTypes =
        match this.Exports with
        | Asn1Ast.All   ->
            let importedTypes = this.Imports |> List.collect(fun imp -> imp.Types) |> List.map(fun x -> x.Value)
            (this.TypeAssignments |> List.map(fun x -> x.Name.Value))@importedTypes
        | Asn1Ast.OnlySome(typesAndVars)    ->
            typesAndVars |> List.filter(fun x -> System.Char.IsUpper (x.Chars 0))
    member this.ExportedValues =
        match this.Exports with
        | Asn1Ast.All   -> this.ValueAssignments |> List.map(fun x -> x.Name.Value)
        | Asn1Ast.OnlySome(typesAndVars)    ->
            typesAndVars |> List.filter(fun x -> not (System.Char.IsUpper (x.Chars 0)))

    member m.TryGetTypeAssignmentByName (name:StringLoc) (r:AstRoot) =
        TL "TryGetTypeAssignmentByName" (fun () ->
        //match m.TypeAssignments|> Seq.tryFind(fun x -> x.Name = name) with
        match m.typeAssignmentsMap.TryFind name.Value with
        | Some t   -> Some t
        | None      ->
            (*
            let othMods = 
                m.Imports |> 
                Seq.filter(fun imp -> imp.Types |> Seq.exists((=) name)) |> 
                Seq.map(fun imp -> imp.Name) |> Seq.toList
            match othMods with
            | firstMod::_   ->
                //match r.Modules |> Seq.tryFind( fun m -> m.Name = firstMod)  with
                match r.modulesMap.TryFind firstMod.Value with
                | Some(m) -> m.TryGetTypeAssignmentByName name r
                | None    -> None
            | []            -> None)
            *)
            match m.typeImportMap.TryFind name.Value with
            | Some firstMod ->
                match r.modulesMap.TryFind firstMod.Name.Value with
                | Some(m) -> m.TryGetTypeAssignmentByName name r
                | None    -> None
            | None -> None)


    member m.GetTypeAssignmentByName (name:StringLoc) (r:AstRoot) =
        TL "GetTypeAssignmentByName" (fun () ->
        //match m.TypeAssignments|> Seq.tryFind(fun x -> x.Name = name) with
        match m.typeAssignmentsMap.TryFind name.Value with
        | Some(t)   -> t
        | None      ->
            (*
            let othMods = m.Imports |> Seq.filter(fun imp -> imp.Types |> Seq.exists((=) name))
                                |> Seq.map(fun imp -> imp.Name) |> Seq.toList
            match othMods with
            | firstMod::tail   -> r.GetModuleByName(firstMod).GetTypeAssignmentByName name r
            | []               ->
                let (n,loc) = name.AsTupple
                raise(SemanticError(loc, sprintf "No Type Assignment with name: %s is defined in Module %s" n m.Name.Value)))
                *)
            match m.typeImportMap.TryFind name.Value with
            | Some firstMod ->
                match r.modulesMap.TryFind firstMod.Name.Value with
                | Some(m) -> m.GetTypeAssignmentByName name r
                | None    -> let (n,loc) = name.AsTupple
                             raise(SemanticError(loc, sprintf "No Type Assignment with name: %s is defined in Module %s" n m.Name.Value))
            | None -> 
                let (n,loc) = name.AsTupple
                raise(SemanticError(loc, sprintf "No Type Assignment with name: %s is defined in Module %s" n m.Name.Value)))
    
    member m.GetValueAsigByName(name:StringLoc) (r:AstRoot) =
        TL "GetValueAsigByName" (fun () ->
        let (n,loc) = name.AsTupple
        //let value = m.ValueAssignments |> Seq.tryFind(fun x -> x.Name = name)
        let value = m.valueAssignmentsMap.TryFind n
        match value with
        | Some(v)       -> v
        | None          ->
            let othMods = m.Imports
                          |> Seq.filter(fun imp -> imp.Values |> Seq.exists(fun vname -> vname = name))
                          |> Seq.map(fun imp -> imp.Name) |> Seq.toList
            match othMods with
            | firstMod::tail   -> r.GetModuleByName(firstMod).GetValueAsigByName name r
            | []               -> raise (SemanticError(loc, sprintf "No value assignment with name '%s' exists" n)))

let rec GetActualType (t:Asn1Type) (r:AstRoot) =
    TL "GetActualType" (fun () ->
    match t.Kind with
    | ReferenceType ref ->
        let newmod = r.GetModuleByName(ref.modName)
        let tas = newmod.GetTypeAssignmentByName ref.tasName r
        GetActualType tas.Type r
    | _                         -> t)

let GetActualTypeByName (r:AstRoot) modName tasName  =
    TL "GetActualTypeByName" (fun () ->
    let mdl = r.GetModuleByName(modName)
    let tas = mdl.GetTypeAssignmentByName tasName r
    GetActualType tas.Type r)

type Asn1Type with
    member this.getBaseType  (r:AstRoot) =
        match this.inheritInfo with
        | None          -> None
        | Some inf      ->
            let mdl = r.GetModuleByName(inf.modName.AsLoc)
            let tas = mdl.GetTypeAssignmentByName inf.tasName.AsLoc r
            match tas.Type.inheritInfo with
            | None  -> Some tas.Type
            | Some _ -> tas.Type.getBaseType r

/// Whether the in-memory layout of a sizeable type (OCTET / BIT STRING, SEQUENCE OF) is the
/// fixed-size one (no length field). A subtype shares the typedef of the type at the end of its
/// chain of base types, so a fixed-size subtype of a variable-size type (ByteFlags ::= BitFlags
/// (SIZE(8))) keeps the length field, which its init expressions and fixed-size decoders must set.
let typedefIsFixedSize (r:AstRoot) (t:Asn1Type) =
    let isFixedSize (k:Asn1TypeKind) =
        match k with
        | OctetString o -> o.isFixedSize
        | BitString o   -> o.isFixedSize
        | SequenceOf o  -> o.isFixedSize
        | _             -> raise(BugErrorException "typedefIsFixedSize: not a sizeable type")
    match t.getBaseType r with
    | None      -> isFixedSize t.Kind
    | Some bs   -> isFixedSize bs.Kind

/// The maximum size of the in-memory array of a string type (IA5String, NumericString): a subtype
/// shares the typedef of the type at the end of its chain of base types, so VeryShortString ::=
/// ShortString (SIZE(1..16)) is an array of ShortString's size (Ada: an init aggregate of 17
/// elements for a String(1..65), "too few elements").
let typedefMaxSize (r:AstRoot) (t:Asn1Type) =
    let maxSize (k:Asn1TypeKind) =
        match k with
        | IA5String o
        | NumericString o   -> o.maxSize.uper
        | _                 -> raise(BugErrorException "typedefMaxSize: not a string type")
    match t.getBaseType r with
    | None      -> maxSize t.Kind
    | Some bs   -> maxSize bs.Kind

/// Cycle ch1 (Issue 190): the maximum size of the typedef of an ACN-inserted IA5String / NumericString field's local (the
/// type assignment at the end of the field's reference chain); larger than the field's own maximum (s.str.maxSize) when
/// a link of the chain has a SIZE constraint (`S2 ::= S (SIZE(2))`: Ada local String (1 .. 11) for a 2-character field).
let acnStringTypedefMaxSize (r:AstRoot) (s:AcnReferenceToIA5String) : BigInteger =
    typedefMaxSize r ((r.GetModuleByName s.modName).GetTypeAssignmentByName s.tasName r).Type

/// The maximum size of the shared typedef of a sizeable type (OCTET STRING, BIT STRING in bits,
/// SEQUENCE OF): ByteFlags ::= BitFlags (SIZE(8)) is an array of BitFlags' size (Rust constant
/// initializers must give the whole array).
let typedefSizeableMaxSize (r:AstRoot) (t:Asn1Type) =
    let maxSize (k:Asn1TypeKind) =
        match k with
        | OctetString o -> o.maxSize.uper
        | BitString o   -> o.maxSize.uper
        | SequenceOf o  -> o.maxSize.uper
        | _             -> raise(BugErrorException "typedefSizeableMaxSize: not a sizeable type")
    match t.getBaseType r with
    | None      -> maxSize t.Kind
    | Some bs   -> maxSize bs.Kind

// ///////////////////////////////////////////////////////////////////////////
// 'size deduced' helpers (Docs/deduced-size-spec.md)
// ///////////////////////////////////////////////////////////////////////////

//the type itself carries the 'size deduced' ACN property
let rec isSelfDeduced (t:Asn1Type) =
    match t.Kind with
    | IA5String s
    | NumericString s ->
        match s.acnEncodingClass with
        | Acn_Enc_String_Ascii_Deduced _ -> true
        | _                              -> false
    | OctetString o     -> o.acnEncodingClass = SZ_EC_Deduced
    | BitString o       -> o.acnEncodingClass = SZ_EC_Deduced
    | SequenceOf o      -> o.acnEncodingClass = SZ_EC_Deduced
    | ReferenceType rf  ->
        match rf.encodingOptions with
        | Some eo -> eo.acnEncodingClass = SZ_EC_Deduced
        | None    -> false
    | _ -> false

//true when decoding the type consumes "the rest of the enclosing decoding region",
//i.e. it is deduced itself or contains a deduced descendant that is not isolated
//behind a CONTAINING boundary
and isLiveDeduced (t:Asn1Type) =
    match isSelfDeduced t with
    | true  -> true
    | false ->
        match t.Kind with
        | Sequence sq       -> sq.children |> List.exists(fun c -> match c with Asn1Child a -> isLiveDeduced a.Type | AcnChild _ -> false)
        | Choice ch         -> ch.children |> List.exists(fun c -> isLiveDeduced c.Type)
        | SequenceOf sqf    -> isLiveDeduced sqf.child
        | ReferenceType rf  ->
            match rf.encodingOptions with
            | Some _    -> false        //CONTAINING boundary: the container size delimits the region
            | None      -> isLiveDeduced rf.resolvedType
        | _ -> false

/// The value an ACN INTEGER field takes when no consumer of it is in the value (q/issues.md Issues 105 / 123, legacy
/// initExpr) and that the --acn-v2 fallback patch writes (Issue 142): 0 when the field's range holds it, else the bound
/// nearest to 0. A field with a range not holding 0 rejects 0: uPER encoding asserts min <= v (wire value v - min), the
/// Ada ACN integer reads check the range.
let acnIntegerDefaultValue (a: AcnInteger) : BigInteger =
    match a.uperRange with
    | Concrete (lo, _) when lo > 0I -> lo
    | Concrete (_, hi) when hi < 0I -> hi
    | PosInf lo when lo > 0I        -> lo
    | NegInf hi when hi < 0I        -> hi
    | Concrete _ | PosInf _ | NegInf _ | Full -> 0I

/// q/issues.md Issues 132 / 141: --acn-v2 encodes a CHOICE whose own ACN parameter sizes CONTAINING alternatives
/// (`Payload <INTEGER:length> [] { value [size length], other [size length] }`) as one region around the whole CHOICE
/// body (index, alignment, every alternative), measured into that parameter (BackendAst/DAstACNDeferred.fs, CHOICE
/// wrapper). The region's kind is the one of the **last** declared CONTAINING alternative on the parameter, the kind the
/// backend has always used (the first match of the size dependencies, DAstACNDeferred.findContainingSizeParamInfo, is
/// the last alternative): an OCTET STRING region is padded to whole octets from its start, a BIT STRING one is exact.
/// Mixed kinds keep their wire (OCT, OCT, BIT: a BIT region; BIT, OCT, OCT: an OCTET one). The parameter and the
/// region's kind; None when no alternative is a CONTAINING sized by a parameter of the CHOICE. The single source for the
/// CHOICE's ACN sizes (AcnCreateFromAntlr: an OCTET region rounds them up to whole octets, else REQUIRED_BITS undercounts
/// the padding) and for the wrapper the backend emits.
let choiceContainingRegion (acnParameters: AcnGenericTypes.AcnParameter list) (children: ChChildInfo list) : (AcnGenericTypes.AcnParameter * ContainedInOctOrBitString) option =
    let regionKinds (prm: AcnGenericTypes.AcnParameter) =
        children |> List.choose (fun c ->
            match c.Type.Kind with
            | ReferenceType rf ->
                match rf.encodingOptions with
                | Some eo ->
                    match eo.acnEncodingClass with
                    | SZ_EC_ExternalField rp when rp.asStringList = [prm.name] -> Some eo.octOrBitStr
                    | SZ_EC_ExternalField _ | SZ_EC_FIXED_SIZE | SZ_EC_LENGTH_EMBEDDED _ | SZ_EC_TerminationPattern _
                    | SZ_EC_Deduced -> None
                | None -> None
            | Integer _ | Real _ | IA5String _ | NumericString _ | OctetString _ | NullType _ | BitString _ | Boolean _
            | Enumerated _ | ObjectIdentifier _ | SequenceOf _ | Sequence _ | Choice _ | TimeType _ -> None)
    acnParameters |> List.tryPick (fun prm ->
        regionKinds prm |> List.tryLast |> Option.map (fun kind -> prm, kind))

/// q/issues.md Issue 306 (--acn-v2): how a deferred IA5String determinant (an AcnReferenceToIA5String field held in an
/// AcnInsertedFieldRef) is reserved (InitDet) and written (PatchDet). The field's own decoder is the class decoder in
/// every case; the encoder must write the same bits.
type DeferredStringBitsClass =
    /// uPER-like (`Acn_Enc_String_uPER`): the length `len - min` in bits(max - min) when min < max, then per character
    /// its 7-bit code (an alphabet of 128 characters) or its index in the alphabet in bits(|alphabet| - 1)
    | DeferredUperChars of alphabet: char array * minLen: BigInteger * maxLen: BigInteger
    /// `[encoding ASCII]` (`Acn_Enc_String_uPER_Ascii`): the length as above (none for a fixed size), 8 bits per character
    | DeferredAsciiChars of minLen: BigInteger * maxLen: BigInteger
    /// `[encoding ASCII, size null-terminated]`: 8 bits per character, then the terminator octets
    | DeferredAsciiNullTerminated of terminator: byte list

type DeferredStringEncoding =
    /// uPER-like, fixed size, the full IA5 alphabet: `Acn_InitDet / PatchDet_IA5String_FixSize` (7 bits per character,
    /// master's path; the only class that worked before Issue 306)
    | DeferredStringFixSize7
    /// every other supported class: the encoding of each value the field can take is computed at compile time and
    /// written by `Acn_PatchDet_Bits` (DAstACNDeferred / AcnExternalField.deferredStringBitsField)
    | DeferredStringBits of DeferredStringBitsClass
    /// an external size or a deduced size: the field cannot be a determinant in these classes (Issue 326); master's
    /// FixSize path is kept
    | DeferredStringUnsupported

/// q/issues.md Issue 306: the class of a deferred IA5String determinant of type `str` (the decision of the field's own
/// encoder, AcnStrings.createAcnStringFunction).
let deferredStringEncoding (str: StringType) : DeferredStringEncoding =
    match str.acnEncodingClass with
    | Acn_Enc_String_uPER _ ->
        match str.uperCharSet.Length = 128 && str.minSize.uper = str.maxSize.uper with
        | true  -> DeferredStringFixSize7
        | false -> DeferredStringBits (DeferredUperChars (str.uperCharSet, str.minSize.uper, str.maxSize.uper))
    | Acn_Enc_String_uPER_Ascii _ ->
        // AcnStrings: a fixed size (uPER sizes) has no length, else the internal length over the ACN sizes
        match str.maxSize.uper = str.minSize.uper with
        | true  -> DeferredStringBits (DeferredAsciiChars (str.maxSize.uper, str.maxSize.uper))
        | false -> DeferredStringBits (DeferredAsciiChars (str.minSize.acn, str.maxSize.acn))
    | Acn_Enc_String_Ascii_Null_Terminated (_, terminator) -> DeferredStringBits (DeferredAsciiNullTerminated terminator)
    | Acn_Enc_String_Ascii_External_Field_Determinant _
    | Acn_Enc_String_CharIndex_External_Field_Determinant _
    | Acn_Enc_String_Ascii_Deduced _ -> DeferredStringUnsupported

/// q/issues.md Issue 306: the bits (MSB first) the field's own encoder writes for the value `lit`, or why `lit` cannot be
/// written by that encoder so that its decoder reads it back (a user error; never an exception). `alphabet` is the
/// type's effective alphabet (`uperCharSet`: FROM, else the whole IA5 set), checked for every class.
let deferredStringLiteralBits (alphabet: char array) (cls: DeferredStringBitsClass) (lit: string) : Result<bool list, string> =
    let bitsOf (nBits: int) (v: BigInteger) = [ for b in nBits - 1 .. -1 .. 0 -> (v >>> b) &&& 1I = 1I ]
    let len = BigInteger lit.Length
    let lengthBits (minLen: BigInteger) (maxLen: BigInteger) =
        match len < minLen || len > maxLen with
        | true  -> Error (sprintf "its length %O is outside %O .. %O" len minLen maxLen)
        | false -> Ok (bitsOf (int (FsUtils.GetNumberOfBitsForNonNegativeInteger (maxLen - minLen))) (len - minLen))
    let outside = lit |> Seq.tryFind (fun c -> not (Array.contains c alphabet))
    match outside with
    | Some c -> Error (sprintf "the character '%c' (code %d) is not in the alphabet of the type" c (int c))
    | None ->
        let chars8 () = lit |> Seq.collect (fun c -> bitsOf 8 (BigInteger (int c))) |> Seq.toList
        match cls with
        | DeferredUperChars (charSet, minLen, maxLen) ->
            lengthBits minLen maxLen |> Result.bind (fun lb ->
                let perChar (c: char) =
                    match charSet.Length = 128 with
                    | true  -> bitsOf 7 (BigInteger (int c))
                    | false ->
                        let nBits = int (FsUtils.GetNumberOfBitsForNonNegativeInteger (BigInteger (charSet.Length - 1)))
                        bitsOf nBits (BigInteger (Array.IndexOf (charSet, c)))
                match lit |> Seq.forall (fun c -> Array.contains c charSet && (charSet.Length <> 128 || int c < 128)) with
                | false -> Error "a character is not in the alphabet of the encoding"
                | true  -> Ok (lb @ (lit |> Seq.collect perChar |> Seq.toList)))
        | DeferredAsciiChars (minLen, maxLen) ->
            match lit |> Seq.forall (fun c -> int c < 256) with
            | false -> Error "a character does not fit an octet"
            | true  -> lengthBits minLen maxLen |> Result.map (fun lb -> lb @ chars8 ())
        | DeferredAsciiNullTerminated terminator ->
            match lit |> Seq.forall (fun c -> int c < 256) with
            | false -> Error "a character does not fit an octet"
            | true ->
                // the decoder stops at the first occurrence of the terminator octets (Acn_Dec_String_Ascii_Null_Terminated_mult):
                // the value followed by the terminator must contain it first right after the value
                let octets = (lit |> Seq.map byte |> Seq.toList) @ terminator
                let n = terminator.Length
                let firstMatch =
                    [0 .. octets.Length - n] |> List.tryFind (fun i -> octets.[i .. i + n - 1] = terminator)
                match firstMatch with
                | Some i when i = lit.Length -> Ok (chars8 () @ (terminator |> List.collect (fun b -> bitsOf 8 (BigInteger (int b)))))
                | Some _ | None -> Error "it contains the termination pattern of the field (the decoder would stop inside it)"


/// The field a present-when expression operand names (cycle i399, Issue 408): a non-optional INTEGER / REAL / BOOLEAN
/// ASN.1 component of the SEQUENCE that holds the OPTIONAL component.
type PresentWhenOperand =
    | IntOperand    of Asn1Child*Integer
    | RealOperand   of Asn1Child
    | BoolOperand   of Asn1Child
    member this.child =
        match this with
        | IntOperand (ch, _) | RealOperand ch | BoolOperand ch -> ch

/// Cycle i399 (Issue 408): the one resolver of a present-when expression operand, used by the front-end validation
/// (CheckLongReferences, also the HEX / BIT operand of cycle h1) and by the code generator (AcnExpression). An operand
/// is one component of this SEQUENCE: paths into a component are not supported (George 2026-12-14, option α).
/// Before, two copies of a resolver rejected every correct nested path ('h.m') but accepted a path with junk after a
/// leaf ('m.zzz', 'h.m.zzz', 'h.n.q.r') and compiled it as the leaf.
let resolvePresentWhenOperand (seq:Sequence) (AcnGenericTypes.RelativePath lp) : Result<PresentWhenOperand, SrcLoc*string> =
    let pathText = lp |> Seq.StrJoin "."
    match lp with
    | []    -> raise (BugErrorException "empty relative path")
    | x1::xs ->
        match seq.children |> Seq.tryFind (fun c -> c.Name = x1) with
        | None              -> Error (x1.Location, sprintf "Invalid reference '%s'" pathText)
        | Some (AcnChild _) -> Error (x1.Location, sprintf "Invalid reference '%s'. Expecting an ASN.1 child" pathText)
        | Some (Asn1Child ch) ->
            match ch.Optionality with
            | Some _ -> Error (x1.Location, sprintf "Optional component '%s' cannot be used in ACN present-when expressions" pathText)
            | None   ->
                match xs with
                | _::_ -> Error (x1.Location, sprintf "Invalid reference '%s': a present-when expression can use only components of this SEQUENCE by name; paths into a component (nested paths) are not supported" pathText)
                | []   ->
                    match ch.Type.ActualType.Kind with
                    | Integer intInfo   -> Ok (IntOperand (ch, intInfo))
                    | Real _            -> Ok (RealOperand ch)
                    | Boolean _         -> Ok (BoolOperand ch)
                    | IA5String _ | NumericString _ | OctetString _ | NullType _ | TimeType _ | BitString _
                    | Enumerated _ | SequenceOf _ | Sequence _ | Choice _ | ObjectIdentifier _ | ReferenceType _ ->
                        Error (x1.Location, sprintf "Invalid reference '%s'" pathText)

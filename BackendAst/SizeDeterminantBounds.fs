/// The bounds a decoder checks for a size read from an external ACN field (moved from Acn/AcnExternalField.fs in
/// coverage step 14c2b, unchanged: DecodeOutcome needs the same decision as the producers, AcnOctetBitStrings /
/// AcnSequenceOf, and is compiled before them).
module SizeDeterminantBounds

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions

/// Whether the expression getExternalField gives for the size determinant of asn1TypeIdWithDependency has a signed
/// type, so a decoded size may be negative and the decoder must check the lower bound also for SIZE(0..max)
/// (q/issues.md Issue 64: a twos-complement size field passed `len <= max` with a negative value; Ada then raised
/// Constraint_Error, or with -gnatp used the negative length). The local of a signed ACN INTEGER field (legacy follows
/// the parameter chain to it, as getExternalField0 does); an --acn-v2 parameter is an AcnInsertedFieldRef whose value
/// is unsigned (a negative field is stored as its two's complement and fails `<= max`, which externalSizeChecks keeps
/// for a signed argument: getSizeDeterminantWireMax, q/issues.md Issue 308).
let extFieldMayBeNegative (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (asn1TypeIdWithDependency: ReferenceToType) : bool =
    let rec rootField (det: Determinant) : Asn1AcnAst.AcnChild option =
        match det with
        | AcnChildDeterminant child -> Some child
        | AcnParameterDeterminant prm ->
            match r.args.acnDeferred with
            | true  -> None
            | false ->
                deps.acnDependencies
                |> List.tryPick (fun d ->
                    match d.dependencyKind with
                    | AcnDepRefTypeArgument p when p.id = prm.id -> Some d.determinant
                    | _ -> None)
                |> Option.bind rootField
    match deps.acnDependencies |> List.tryFind (fun d -> d.asn1Type = asn1TypeIdWithDependency) with
    | None -> false
    | Some dependency ->
        match rootField dependency.determinant |> Option.map (fun c -> c.Type) with
        | Some (AcnInsertedType.AcnInteger int) -> not int.isUnsigned
        | Some (AcnInsertedType.AcnNullType _ | AcnInsertedType.AcnBoolean _ | AcnInsertedType.AcnReferenceToEnumerated _ | AcnInsertedType.AcnReferenceToIA5String _)
        | None -> false

/// The lower bound a decoder checks for a size read from an external field: the SIZE minimum, or 0 when the field may
/// be negative (Issue 64); None when there is nothing to check.
let extFieldSizeMin (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (asn1TypeIdWithDependency: ReferenceToType) (minSize: System.Numerics.BigInteger) : System.Numerics.BigInteger option =
    match minSize = 0I, extFieldMayBeNegative r deps asn1TypeIdWithDependency with
    | false, _    -> Some minSize
    | true, true  -> Some 0I
    | true, false -> None

/// The values an ACN inserted INTEGER field can carry on the wire (minimum, maximum): unsigned fixed-size encodings
/// `0 .. 2^n - 1`, two's complement `-2^(n-1) .. 2^(n-1) - 1`; None for a mapping-function or an ASCII / BCD / uPER-class
/// encoding (no bound from the width). Cycle 15t-b1: also the fact a caller proves for an --acn-v2 size ref it reads
/// itself (the RTL read's Post bounds the value by the width).
let acnIntegerWireRange (field: Asn1AcnAst.AcnInteger) : (System.Numerics.BigInteger * System.Numerics.BigInteger) option =
    let unsignedRange (nBits:System.Numerics.BigInteger) = Some (0I, System.Numerics.BigInteger.Pow(2I, int nBits) - 1I)
    let signedRange (nBits:System.Numerics.BigInteger) =
        Some (-System.Numerics.BigInteger.Pow(2I, int nBits - 1), System.Numerics.BigInteger.Pow(2I, int nBits - 1) - 1I)
    match field.acnProperties.mappingFunction with
    | Some _ -> None
    | None   ->
        match field.acnEncodingClass with
        | PositiveInteger_ConstSize_8                  -> unsignedRange 8I
        | PositiveInteger_ConstSize_big_endian_16      -> unsignedRange 16I
        | PositiveInteger_ConstSize_little_endian_16   -> unsignedRange 16I
        | PositiveInteger_ConstSize_big_endian_32      -> unsignedRange 32I
        | PositiveInteger_ConstSize_little_endian_32   -> unsignedRange 32I
        | PositiveInteger_ConstSize_big_endian_64      -> unsignedRange 64I
        | PositiveInteger_ConstSize_little_endian_64   -> unsignedRange 64I
        | PositiveInteger_ConstSize nBits              -> unsignedRange nBits
        | TwosComplement_ConstSize_8                   -> signedRange 8I
        | TwosComplement_ConstSize_big_endian_16       -> signedRange 16I
        | TwosComplement_ConstSize_little_endian_16    -> signedRange 16I
        | TwosComplement_ConstSize_big_endian_32       -> signedRange 32I
        | TwosComplement_ConstSize_little_endian_32    -> signedRange 32I
        | TwosComplement_ConstSize_big_endian_64       -> signedRange 64I
        | TwosComplement_ConstSize_little_endian_64    -> signedRange 64I
        | TwosComplement_ConstSize nBits               -> signedRange nBits
        | Integer_uPER
        | ASCII_ConstSize _
        | ASCII_VarSize_NullTerminated _
        | ASCII_UINT_ConstSize _
        | ASCII_UINT_VarSize_NullTerminated _
        | BCD_ConstSize _
        | BCD_VarSize_NullTerminated _                 -> None

/// The range of values the decoder can return for the size determinant of asn1TypeIdWithDependency, minimum
/// included, or None when its encoding does not bound it. The bound comes from the encoding width, not from the ASN.1
/// constraint of the determinant (uperRange): the C and Rust fixed-size integer decoders return every value of the
/// width (ESACERT #74995); a twos-complement field gives -2^(n-1) .. 2^(n-1) - 1. When the determinant is an ACN
/// parameter, every argument passed to it must be bounded (the union of their ranges). The same in legacy and --acn-v2:
/// it reads the encodings of the fields, not the type of the expression that carries the value.
let getSizeDeterminantWireRange (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (asn1TypeIdWithDependency: ReferenceToType) : (System.Numerics.BigInteger * System.Numerics.BigInteger) option =
    let encodingRange = acnIntegerWireRange
    let determinantRange (det: Determinant) =
        match det with
        | AcnChildDeterminant child ->
            match child.Type with
            | AcnInsertedType.AcnInteger int              -> encodingRange int
            | AcnInsertedType.AcnNullType _
            | AcnInsertedType.AcnBoolean _
            | AcnInsertedType.AcnReferenceToEnumerated _
            | AcnInsertedType.AcnReferenceToIA5String _   -> None
        | AcnParameterDeterminant _ -> None
    let dependency = deps.acnDependencies |> List.find(fun d -> d.asn1Type = asn1TypeIdWithDependency)
    let nodes = match dependency.determinant.id with ReferenceToType nodes -> nodes
    let candidates =
        match nodes |> List.last with
        | PRM _ ->
            let args =
                deps.acnDependencies |>
                List.choose(fun d ->
                    match d.dependencyKind with
                    | AcnDepRefTypeArgument prm when prm.id = dependency.determinant.id -> Some d.determinant
                    | _ -> None)
            match args with
            | [] -> [dependency.determinant]
            | _  -> args
        | _ -> [dependency.determinant]
    candidates |> List.fold (fun acc det ->
        match acc, determinantRange det with
        | Some (lo1, hi1), Some (lo2, hi2) -> Some (min lo1 lo2, max hi1 hi2)
        | _                                -> None) (determinantRange candidates.Head)

//The largest value the decoder can return for the size determinant of asn1TypeIdWithDependency,
//or None when its encoding does not bound it (getSizeDeterminantWireRange). With --acn-v2 the decoder
//reads a parameter from an AcnInsertedFieldRef whose value is unsigned: a negative value of a signed
//(twos-complement) argument arrives as its two's complement, above every SIZE maximum, so the width
//bounds nothing there and the `<= max` check stays (it is the check that rejects a negative size;
//q/issues.md Issue 308).
let getSizeDeterminantWireMax (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (asn1TypeIdWithDependency: ReferenceToType) : System.Numerics.BigInteger option =
    let dependency = deps.acnDependencies |> List.find(fun d -> d.asn1Type = asn1TypeIdWithDependency)
    let nodes = match dependency.determinant.id with ReferenceToType nodes -> nodes
    match getSizeDeterminantWireRange deps asn1TypeIdWithDependency, r.args.acnDeferred, nodes |> List.last with
    | Some (lo, _), true, PRM _ when lo < 0I -> None      // the unsigned AcnInsertedFieldRef value (see above)
    | Some (_, hi), _, _                      -> Some hi
    | None, _, _                              -> None

/// The checks of an OCTET / BIT STRING whose size is an external field (oct_external_field / bit_string_external_field):
/// the lower bound (extFieldSizeMin) and the upper bound, omitted when the field's encoding cannot exceed the SIZE
/// maximum (issue #360, ESACERT #74995: the bound comes from the encoding width). (noSizeMin, noSizeMax).
let externalSizeChecks (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (asn1TypeIdWithDependency: ReferenceToType) (minSize: System.Numerics.BigInteger) (maxSize: System.Numerics.BigInteger) : System.Numerics.BigInteger option * System.Numerics.BigInteger option =
    let noSizeMin = extFieldSizeMin r deps asn1TypeIdWithDependency minSize
    let noSizeMax =
        match getSizeDeterminantWireMax r deps asn1TypeIdWithDependency with
        | Some detMax when detMax <= maxSize -> None
        | _ -> Some maxSize
    noSizeMin, noSizeMax

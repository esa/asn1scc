module AcnExternalField

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language


/// Name of the AcnInsertedFieldRef local variable called `name` in the caller (in the front end since q/issues.md
/// Issue 114: its name check uses the same names).
let deferredDetLocalName = AcnNameCollisions.deferredDetLocalName


// The identity of the field an ACN parameter stands for (Issue 52) lives in AbsentHolder.fs since Issue 106 (DecodeOutcome,
// compiled before this file, needs it).
let private paramLinks = AbsentHolder.paramLinks
let determinantIdentity = AbsentHolder.determinantIdentity
let private paramIdIdentity = AbsentHolder.paramIdIdentity

/// determinantIdentity of an ACN parameter.
let paramIdentity (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (prm: AcnParameter) : ReferenceToType =
    determinantIdentity r deps (AcnParameterDeterminant prm)

let private fieldParams = AbsentHolder.fieldParams

/// --acn-v2: whether the ACN field fieldId is held in an AcnInsertedFieldRef (InitDet / PatchDet) (AbsentHolder).
let isDeferredField = AbsentHolder.isDeferredField

/// --acn-v2: the most characters an IA5String determinant held in an AcnInsertedFieldRef may have (q/issues.md
/// Issue 324). Its string member has room for 255 characters and the terminating NUL: C `char str_value[256]`
/// (asn1crt_encoding_acn.h), Ada `Str_Value : String (1 .. AcnDet_Str_Max)` with `AcnDet_Str_Max = 256`
/// (adaasn1rtl-encoding-acn.ads; the decoder writes the NUL at max + 1, the consumers compare `1 .. length + 1`),
/// Rust `str_value: [u8; 256]` (acn.rs).
let deferredStringDeterminantMaxChars = 255I

/// --acn-v2 (q/issues.md Issue 324): an IA5String determinant held in an AcnInsertedFieldRef that may be longer than
/// deferredStringDeterminantMaxChars is a located error. The decoder of a deferred field reads its characters into
/// the ref's string member, InitDet / PatchDet reserve and write its maximum size, and every ACN parameter of
/// IA5String type is such a ref, compared with literals as long as its type allows. Checked for the deferred fields
/// (isDeferredField, the rule of DAstACNDeferred.createDeferredSequenceFunction) first, then for the parameters
/// (a field may be passed to a parameter of another, longer string type).
let checkDeferredStringDeterminantSizes (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) : unit =
    let concat2 (xs: ('a list * 'b list) list) = List.collect fst xs, List.collect snd xs
    let rec collect (t: Asn1AcnAst.Asn1Type) : Asn1AcnAst.AcnChild list * AcnParameter list =
        let fields, prms =
            match t.Kind with
            | Asn1AcnAst.Sequence sq ->
                sq.children |> List.map (fun c ->
                    match c with
                    | Asn1AcnAst.Asn1Child ch -> collect ch.Type
                    | Asn1AcnAst.AcnChild ac  -> [ac], [])
                |> concat2
            | Asn1AcnAst.Choice ch        -> ch.children |> List.map (fun c -> collect c.Type) |> concat2
            | Asn1AcnAst.SequenceOf sqf   -> collect sqf.child
            | Asn1AcnAst.ReferenceType rt -> collect rt.resolvedType
            | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
            | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> [], []
        fields, t.acnParameters @ prms
    let fields, prms =
        r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments)
        |> List.map (fun tas -> collect tas.Type) |> concat2
    let tooLong (kind: string) (name: string) (loc: SrcLoc) (maxChars: System.Numerics.BigInteger) =
        raise (SemanticError (loc,
                sprintf "--acn-v2: the IA5String %s '%s' has up to %O characters, which a deferred determinant does not support (use a SIZE of at most %O characters)." kind name maxChars deferredStringDeterminantMaxChars))
    fields |> List.iter (fun ac ->
        match ac.Type with
        | AcnReferenceToIA5String s when s.str.maxSize.acn > deferredStringDeterminantMaxChars && isDeferredField r deps ac.id ->
            tooLong "determinant" ac.Name.Value ac.Name.Location s.str.maxSize.acn
        | AcnReferenceToIA5String _ | AcnInteger _ | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ -> ())
    prms |> List.iter (fun p ->
        match p.asn1Type with
        | AcnPrmRefType (md, ts) ->
            match (GetActualTypeByName r md ts).Kind with
            | Asn1AcnAst.IA5String s when s.maxSize.acn > deferredStringDeterminantMaxChars -> tooLong "parameter" p.name p.loc s.maxSize.acn
            | Asn1AcnAst.IA5String _ | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.NumericString _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
            | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _
            | Asn1AcnAst.Choice _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.ReferenceType _ -> ()
        | AcnPrmInteger _ | AcnPrmBoolean _ | AcnPrmNullType _ -> ())

/// --acn-v2, q/issues.md Issue 469 (cycle if1): a deferred determinant (InitDet reserves its bits, its consumers patch
/// them) needs an encoding of a width known before its value, written by an RTL pair (ILangGeneric.getDeferredDetFunctions),
/// for an ENUMERATED also by a precomputed form of its items (Asn1AcnAstUtilFunctions.enumDeterminantPatch). Every other
/// deferred field is a located error, before code is built: kept as a field of the SEQUENCE, the decoder never copied it
/// to the ref its consumers read (they read 0) and the encoder failed with "uninitialised field" on every value, C and
/// Ada (Ada did not compile). Only deferred fields (isDeferredField, the rule of createDeferredSequenceFunction): a field
/// whose consumers are all encoded in its own function keeps the legacy-style update and any encoding. The BOOLEAN with
/// a pattern longer than 32 bits keeps its own error (DAstACNDeferred). George 2026-12-20 (if1 Q1 = a): INTEGER fields of
/// these encodings are rejected, runtime pairs for them are q/issues.md Issue 470.
let checkDeferredDeterminantEncodings (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: AcnInsertedFieldDependencies) : unit =
    let rec collect (t: Asn1AcnAst.Asn1Type) : Asn1AcnAst.AcnChild list =
        match t.Kind with
        | Asn1AcnAst.Sequence sq ->
            sq.children |> List.collect (fun c ->
                match c with
                | Asn1AcnAst.Asn1Child ch -> collect ch.Type
                | Asn1AcnAst.AcnChild ac  -> [ac])
        | Asn1AcnAst.Choice ch        -> ch.children |> List.collect (fun c -> collect c.Type)
        | Asn1AcnAst.SequenceOf sqf   -> collect sqf.child
        | Asn1AcnAst.ReferenceType rt -> collect rt.resolvedType
        | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
        | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
        | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> []
    let describe (enc: IntEncodingClass) =
        match enc with
        | ASCII_VarSize_NullTerminated _ | ASCII_UINT_VarSize_NullTerminated _ -> "a null-terminated ASCII encoding (variable width)"
        | BCD_VarSize_NullTerminated _   -> "a null-terminated BCD encoding (variable width)"
        | Integer_uPER                   -> "a uPER encoding of variable width (an unconstrained or semi-constrained range)"
        | BCD_ConstSize _                -> "BCD"
        | ASCII_ConstSize _ | ASCII_UINT_ConstSize _ -> "ASCII"
        | TwosComplement_ConstSize_little_endian_16 | TwosComplement_ConstSize_little_endian_32
        | TwosComplement_ConstSize_little_endian_64 -> "twos-complement little-endian"
        | PositiveInteger_ConstSize_8 | PositiveInteger_ConstSize_big_endian_16 | PositiveInteger_ConstSize_little_endian_16
        | PositiveInteger_ConstSize_big_endian_32 | PositiveInteger_ConstSize_little_endian_32
        | PositiveInteger_ConstSize_big_endian_64 | PositiveInteger_ConstSize_little_endian_64 | PositiveInteger_ConstSize _
        | TwosComplement_ConstSize_8 | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_big_endian_32
        | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize _ -> "this encoding"
    let workaround = "generate without --acn-v2, or encode it with pos-int or twos-complement big-endian"
    let reject (ac: Asn1AcnAst.AcnChild) (kind: string) (what: string) (advice: string) =
        raise (SemanticError (ac.Name.Location,
                sprintf "--acn-v2: the %s determinant '%s' is encoded with %s, which a deferred determinant does not support (it is written before its value is known): %s%s." kind ac.Name.Value what workaround advice))
    // Acn_PatchDet_ConstSize takes the bits as an unsigned integer of the word size (Ada Pre nBits < Asn1UInt'Size)
    let maxBits = r.args.integerSizeInBytes * 8I - 1I
    r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments)
    |> List.collect (fun tas -> collect tas.Type)
    |> List.filter (fun ac -> isDeferredField r deps ac.id)
    |> List.iter (fun ac ->
        match ac.Type, lm.lg.getDeferredDetFunctions ac.Type with
        | AcnReferenceToEnumerated enm, Some _ ->
            match Asn1AcnAstUtilFunctions.enumDeterminantPatch enm.enumerated.acnEncodingClass with
            | Asn1AcnAstUtilFunctions.EnumPatchBits nBits when nBits > maxBits ->
                raise (SemanticError (ac.Name.Location,
                        sprintf "--acn-v2: the ENUMERATED determinant '%s' is encoded in %O bits of %s, more than a deferred determinant of this word size supports (%O bits: BCD of at most %O digits, ASCII of at most %O characters): %s." ac.Name.Value nBits (describe enm.enumerated.acnEncodingClass) maxBits (maxBits / 4I) (maxBits / 8I) workaround))
            | Asn1AcnAstUtilFunctions.EnumPatchBits nBits ->
                // if1 code review R1: every value a patch of the field writes (enumDeterminantPatchValue) must exist, by
                // the same predicate, so its BugErrorException cannot be reached: a signed ASCII field of d characters
                // accepts -10^(d-1) (Issue 360) but holds only a sign and d - 1 digits
                match enm.enumerated.items |> List.tryFind (fun itm -> (Asn1AcnAstUtilFunctions.tryEnumDeterminantPatchValue enm.enumerated itm).IsNone) with
                | Some itm ->
                    raise (SemanticError (ac.Name.Location,
                            sprintf "--acn-v2: the ENUMERATED determinant '%s' is encoded in %O bits of %s, which cannot hold the number %O of its item '%s', so a deferred determinant cannot write it: %s, or use a larger size." ac.Name.Value nBits (describe enm.enumerated.acnEncodingClass) itm.acnEncodeValue itm.Name.Value workaround))
                | None -> ()
            | Asn1AcnAstUtilFunctions.EnumPatchUnsignedLE16 | Asn1AcnAstUtilFunctions.EnumPatchUnsignedLE32
            | Asn1AcnAstUtilFunctions.EnumPatchNone -> ()
        | _, Some _ -> ()
        | AcnInteger ai, None                   -> reject ac "INTEGER" (describe ai.acnEncodingClass) ""
        | AcnReferenceToEnumerated enm, None    ->
            match enm.enumerated.acnEncodingClass with
            | TwosComplement_ConstSize_little_endian_64 ->
                raise (SemanticError (ac.Name.Location,
                        sprintf "--acn-v2: the ENUMERATED determinant '%s' is encoded with twos-complement little-endian of 64 bits, which a deferred determinant does not support: %s, or use a size of 16 or 32 bits." ac.Name.Value workaround))
            // if1 code review R4: an ENUMERATED field may keep BCD / ASCII with a fixed size
            | BCD_VarSize_NullTerminated _ | ASCII_VarSize_NullTerminated _ | ASCII_UINT_VarSize_NullTerminated _ ->
                reject ac "ENUMERATED" (describe enm.enumerated.acnEncodingClass) ", or give it a fixed size"
            | enc -> reject ac "ENUMERATED" (describe enc) ""
        // the BOOLEAN with a pattern longer than 32 bits: its own error in DAstACNDeferred; no other kind lacks a pair
        | AcnBoolean _, None | AcnNullType _, None | AcnReferenceToIA5String _, None -> ())

/// --acn-v2: the formal parameter (id) that holds the ACN field fieldId in the function that encodes it: the
/// parameter standing for the field of the innermost reference boundary enclosing it, when the field is exposed to
/// an enclosing type (closure conversion adds such a parameter at every boundary on the way out).
let fieldOwnParam (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : ReferenceToType option =
    let fieldPath = fieldId.ToScopeNodeList
    (fieldParams r deps).TryFind fieldId
    |> Option.defaultValue []
    |> List.choose (fun prmId ->
        let boundary = prmId.ToScopeNodeList |> List.take (prmId.ToScopeNodeList.Length - 1)
        match boundary.Length < fieldPath.Length && List.take boundary.Length fieldPath = boundary with
        | true  -> Some (boundary.Length, prmId)
        | false -> None)
    |> List.sortByDescending fst
    |> List.tryHead
    |> Option.map snd

/// --acn-v2 (q/issues.md Issue 107): the formal parameter (id) standing for the ACN field fieldId in the function that
/// encodes the scope scopeId, i.e. of a boundary that encloses the scope (or is the scope); None when that function
/// holds the field in a local AcnInsertedFieldRef (deferredDetRefName) or does not hold it at all.
let fieldParamOfScope (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) (scopeId: ReferenceToType) : ReferenceToType option =
    let scopePath = scopeId.ToScopeNodeList
    (fieldParams r deps).TryFind fieldId
    |> Option.defaultValue []
    |> List.tryFind (fun prmId ->
        let boundary = prmId.ToScopeNodeList |> List.take (prmId.ToScopeNodeList.Length - 1)
        boundary.Length <= scopePath.Length && List.take boundary.Length scopePath = boundary)

/// The consumers of each ACN field (determinantIdentity): the dependencies that patch it (every kind but the
/// RefTypeArgument links that pass it on), built once per dependency list.
let private fieldConsumersCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<AcnInsertedFieldDependencies, Map<ReferenceToType, AcnDependency list>>()

let private fieldConsumers (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) : Map<ReferenceToType, AcnDependency list> =
    fieldConsumersCache.GetValue(deps, fun deps ->
        deps.acnDependencies
        |> List.filter (fun d -> match d.dependencyKind with AcnDepRefTypeArgument _ -> false | _ -> true)
        |> List.groupBy (fun d -> determinantIdentity r deps d.determinant)
        |> Map.ofList)

/// --acn-v2: the consumers of the ACN field fieldId (the dependencies that patch it).
let consumersOfField (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : AcnDependency list =
    (fieldConsumers r deps).TryFind fieldId |> Option.defaultValue []

/// --acn-v2, q/issues.md Issue 306: a deferred IA5String determinant written from encodings computed at compile time
/// (Asn1AcnAstUtilFunctions.DeferredStringBits): the class, the distinct values of the field sorted (ordinal; a value's
/// tag = its index, the same in every function since it comes from the field's identity), their common encoded width W,
/// the table the PatchDet reads (one entry of (W + 7) / 8 octets per value, in tag order, padded with zero octets to at
/// least two octets: an Ada positional aggregate needs two) and the tag the fallback writes when no consumer is present
/// (Q2: the first value of the first consumer in declaration order).
type DeferredStringBitsField = {
    values      : string list
    widthBits   : int
    table       : string list    // the octets in hexadecimal, two digits each
    fallbackTag : int
}

/// Issue 306 (review F3): keyed by the AstRoot and then by the dependency list, both by reference identity (weak: an
/// entry dies with its compilation), so two compilations in one process (LSP, tests) never share an entry; the
/// dictionary is filled only by deferredStringBitsFieldResult (construction is single-threaded).
let private deferredStringFieldCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, System.Runtime.CompilerServices.ConditionalWeakTable<AcnInsertedFieldDependencies, System.Collections.Generic.Dictionary<ReferenceToType, Result<DeferredStringBitsField, SrcLoc * string> option>>>()

/// The values of the string determinant fieldId (its consumers' present-when literals with their locations), in
/// declaration order: the dependency list holds the consumers in reverse declaration order (i309, Codex), each
/// consumer's alternatives in their order. A string determinant has present-when consumers only.
let private deferredStringValuesInOrder (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : StringLoc list =
    consumersOfField r deps fieldId |> List.rev |> List.collect (fun d ->
        match d.dependencyKind with
        | AcnDepPresenceStr (relPath, chc, _) ->
            chc.children |> List.choose (fun ch ->
                ch.acnPresentWhenConditions |> List.tryPick (fun pc ->
                    match pc with
                    | PresenceStr (rp, strVal) when rp = relPath -> Some strVal
                    | PresenceStr _ | PresenceInt _ -> None))
        | AcnDepPresence _ | AcnDepPresenceBool | AcnDepSizeDeterminant _ | AcnDepIA5StringSizeDeterminant _
        | AcnDepSizeDeterminant_bit_oct_str_contain _ | AcnDepChoiceDeterminant _ | AcnDepRefTypeArgument _ ->
            raise (BugErrorException (sprintf "Issue 306: the IA5String determinant %s has a consumer of kind %A" fieldId.AsString d.dependencyKind)))

/// --acn-v2, q/issues.md Issue 306: the DeferredStringBitsField of the ACN field fieldId of type fieldType, when the
/// language writes deferred strings by class (ILangGeneric.deferredStringByClass) and the field's class is
/// DeferredStringBits; Error (location, message) when the field cannot be written so (a value outside the alphabet,
/// containing the terminator, of another encoded width than the others: Q1, D-3). Cached per field.
let deferredStringBitsFieldResult (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) (fieldLoc: SrcLoc) (fieldName: string) (fieldType: AcnInsertedType) : Result<DeferredStringBitsField, SrcLoc * string> option =
    match lm.lg.deferredStringByClass, fieldType with
    | false, _ -> None
    | true, (AcnInteger _ | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _) -> None
    | true, AcnReferenceToIA5String s ->
        match deferredStringEncoding s.str with
        | DeferredStringFixSize7 | DeferredStringUnsupported -> None
        | DeferredStringBits cls ->
            let perRoot = deferredStringFieldCache.GetValue(r, fun _ -> System.Runtime.CompilerServices.ConditionalWeakTable<AcnInsertedFieldDependencies, System.Collections.Generic.Dictionary<ReferenceToType, Result<DeferredStringBitsField, SrcLoc * string> option>>())
            let perDeps = perRoot.GetValue(deps, fun _ -> System.Collections.Generic.Dictionary<ReferenceToType, Result<DeferredStringBitsField, SrcLoc * string> option>())
            match perDeps.TryGetValue fieldId with
            | true, res -> res
            | false, _ ->
                let literals = deferredStringValuesInOrder r deps fieldId
                let encoded =
                    literals |> List.map (fun lit ->
                        match deferredStringLiteralBits s.str.uperCharSet cls lit.Value with
                        | Ok bits -> Ok (lit, bits)
                        | Error why ->
                            Error (lit.Location, sprintf "--acn-v2: the value \"%s\" of the IA5String determinant '%s' cannot be encoded: %s." lit.Value fieldName why))
                let res =
                    match encoded |> List.tryPick (function Error e -> Some e | Ok _ -> None), literals with
                    | Some e, _ -> Error e
                    | None, [] -> Error (fieldLoc, sprintf "--acn-v2: the IA5String determinant '%s' has no present-when value." fieldName)
                    | None, firstLit :: _ ->
                        let ok = encoded |> List.choose (function Ok x -> Some x | Error _ -> None)
                        let byValue = ok |> List.map (fun (lit, bits) -> lit.Value, bits) |> List.distinctBy fst |> List.sortWith (fun (a, _) (b, _) -> System.String.CompareOrdinal (a, b))
                        let widths = byValue |> List.map (fun (_, bits) -> bits.Length) |> List.distinct
                        match widths with
                        | [w] ->
                            let entryOctets = (w + 7) / 8
                            let octetsOf (bits: bool list) =
                                let padded = bits @ List.replicate (entryOctets * 8 - bits.Length) false
                                padded |> List.chunkBySize 8 |> List.map (fun b8 -> b8 |> List.fold (fun acc bit -> acc * 2I + (if bit then 1I else 0I)) 0I)
                            let table = byValue |> List.collect (fun (_, bits) -> octetsOf bits)
                            let table = (table @ List.replicate (max 0 (2 - table.Length)) 0I) |> List.map (fun b -> (int b).ToString "X2")
                            let values = byValue |> List.map fst
                            Ok { values = values; widthBits = w; table = table; fallbackTag = values |> List.findIndex (fun v -> v = firstLit.Value) }
                        | _ ->
                            let detail = byValue |> List.map (fun (v, bits) -> sprintf "\"%s\": %d bits" v bits.Length) |> String.concat ", "
                            Error (fieldLoc, sprintf "--acn-v2: the present-when values of the IA5String determinant '%s' have different encoded widths (%s); a deferred IA5String determinant needs one width (use values of one length, or a fixed SIZE)." fieldName detail)
                perDeps.[fieldId] <- Some res
                Some res

/// --acn-v2, q/issues.md Issue 306: the DeferredStringBitsField of a field the front check (checkDeferredStringDeterminants)
/// accepted; None for the other fields.
let deferredStringBitsField (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: AcnInsertedFieldDependencies) (field: Asn1AcnAst.AcnChild) : DeferredStringBitsField option =
    match deferredStringBitsFieldResult r lm deps field.id field.Name.Location field.Name.Value field.Type with
    | None -> None
    | Some (Ok f) -> Some f
    | Some (Error (_, msg)) -> raise (BugErrorException (sprintf "Issue 306: %s (not rejected by the front check)" msg))

/// --acn-v2: the ACN field with identity fieldId (determinantIdentity): from a dependency naming it, else a walk of
/// its type assignment along the id's path (a field exposed upward is named by its usage path, e.g. `Top.head.t`, whose
/// node in the AST is the referenced type's child: the copy gets the usage id). Issue 309 (DAstACNDeferred), Issue 306.
let tryAcnFieldOfIdentity (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : Asn1AcnAst.AcnChild option =
    let fromDependency =
        deps.acnDependencies |> List.tryPick (fun d ->
            match d.determinant with
            | AcnChildDeterminant ac when ac.id = fieldId -> Some ac
            | AcnChildDeterminant _ | AcnParameterDeterminant _ -> None)
    let rec walk (t: Asn1AcnAst.Asn1Type) (nodes: ScopeNode list) : Asn1AcnAst.AcnChild option =
        match nodes, t.ActualType.Kind with
        | [SEQ_CHILD (name, _)], Asn1AcnAst.Sequence s ->
            s.children |> List.tryPick (function
                | Asn1AcnAst.AcnChild ac when ac.Name.Value = name -> Some { ac with id = fieldId }
                | Asn1AcnAst.AcnChild _ | Asn1AcnAst.Asn1Child _ -> None)
        | (SEQ_CHILD (name, _)) :: rest, Asn1AcnAst.Sequence s ->
            s.children
            |> List.tryPick (function
                | Asn1AcnAst.Asn1Child c when c.Name.Value = name -> Some c.Type
                | Asn1AcnAst.Asn1Child _ | Asn1AcnAst.AcnChild _ -> None)
            |> Option.bind (fun ct -> walk ct rest)
        | SQF :: rest, Asn1AcnAst.SequenceOf sqf -> walk sqf.child rest
        | (CH_CHILD (name, _, _)) :: rest, Asn1AcnAst.Choice ch ->
            ch.children |> List.tryFind (fun c -> c.Name.Value = name) |> Option.bind (fun c -> walk c.Type rest)
        | _ -> None
    match fromDependency with
    | Some ac -> Some ac
    | None ->
        match fieldId.ToScopeNodeList with
        | (MD md) :: (TA tas) :: rest -> r.typeAssignmentsMap.TryFind (md, tas) |> Option.bind (fun ts -> walk ts.Type rest)
        | _ -> None

/// tryAcnFieldOfIdentity of a field that must exist (Issue 309: an exposed field).
let acnFieldOfIdentity (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : Asn1AcnAst.AcnChild =
    match tryAcnFieldOfIdentity r deps fieldId with
    | Some ac -> ac
    | None -> failwithf "BUG: Issue 309: the exposed ACN field %s is not found in the AST" (fieldId.AcnAbsPath |> String.concat ".")

/// --acn-v2, q/issues.md Issue 306: deferredStringBitsField of the field with identity fieldId (determinantIdentity).
/// None also for an identity that is no field (an ACN parameter of a type assignment that no reference binds: its
/// consumers are never patched from a field).
let deferredStringBitsFieldById (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : DeferredStringBitsField option =
    match lm.lg.deferredStringByClass with
    | false -> None
    | true  -> tryAcnFieldOfIdentity r deps fieldId |> Option.bind (deferredStringBitsField r lm deps)

/// --acn-v2, q/issues.md Issue 306 (Q1, D-3): every deferred IA5String determinant written by class must have values
/// of one encoded width that its own encoder / decoder round-trip; else a located error, before any code is built.
/// Every field with a consumer, by identity (a field exposed upward is named by its usage path).
let checkDeferredStringDeterminants (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: AcnInsertedFieldDependencies) : unit =
    fieldConsumers r deps |> Map.toList |> List.map fst
    |> List.filter (fun fieldId -> isDeferredField r deps fieldId)
    |> List.choose (fun fieldId -> tryAcnFieldOfIdentity r deps fieldId)
    |> List.iter (fun ac ->
        match deferredStringBitsFieldResult r lm deps ac.id ac.Name.Location ac.Name.Value ac.Type with
        | Some (Error (loc, msg)) -> raise (SemanticError (loc, msg))
        | Some (Ok _) | None -> ())

/// --acn-v2, coverage step 13b: whether at most one PatchDet of the ACN field fieldId runs per InitDet, so none can
/// fail (Acn_PatchDet_* fails only on a ref already set with another value). True when the field has one consumer,
/// or consumers in different alternatives of one CHOICE (only one is encoded), and no consumer is under a SEQUENCE
/// OF that does not also hold the field (one patch per element).
let isOnlyPatchOfField (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : bool =
    let fieldPath = fieldId.ToScopeNodeList
    let commonPrefix (a: ScopeNode list) (b: ScopeNode list) =
        List.zip (List.truncate b.Length a) (List.truncate a.Length b) |> List.takeWhile (fun (x, y) -> x = y) |> List.length
    let belowSequenceOf (path: ScopeNode list) =
        path |> List.skip (commonPrefix fieldPath path) |> List.exists (function SQF -> true | _ -> false)
    let exclusive (a: ScopeNode list) (b: ScopeNode list) =
        let n = commonPrefix a b
        match List.tryItem n a, List.tryItem n b with
        | Some (CH_CHILD _), Some (CH_CHILD _) -> true
        | _ -> false
    match (fieldConsumers r deps).TryFind fieldId |> Option.defaultValue [] |> List.map (fun d -> d.asn1Type.ToScopeNodeList) with
    | [] -> false
    | paths ->
        not (paths |> List.exists belowSequenceOf)
        && (List.allPairs (List.indexed paths) (List.indexed paths)
            |> List.forall (fun ((i, a), (j, b)) -> i = j || exclusive a b))

/// --acn-v2, coverage step 14e (E6-C, q/issues.md Issue 79): whether every consumer of the ACN field fieldId writes one
/// and the same value, known at compile time: a size with SIZE min = max (not a CONTAINING length, which is measured),
/// a presence (present-when) or CHOICE determinant whose alternatives all write the same value (e.g. a CHOICE with one
/// alternative, an ENUMERATED field with one item). Then no PatchDet of the field can fail: Acn_PatchDet_* fails only on
/// a ref already set with another value, and the fallback patches only a ref that is not set. Any consumer whose value
/// the compiler does not know (a variable size, a presence flag, a measured length, a string length) keeps the checks.
/// Cycle 15t-b2: that value, as consumersWriteOneValue finds it (the value written: a size, an encode-value, a
/// present-when literal, before the wire mapping of DAstACNDeferred.patchDetWireValue).
let rec consumersOneValue (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : string option =
    match consumersWriteOneValueImpl r deps fieldId with
    | Some [v] -> Some v
    | Some _ | None -> None
and consumersWriteOneValue (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : bool =
    (consumersOneValue r deps fieldId).IsSome
and private consumersWriteOneValueImpl (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : string list option =
    let presentWhenValues (relPath: RelativePath) (chc: Asn1AcnAst.Choice) =
        chc.children |> List.map (fun ch ->
            match ch.acnPresentWhenConditions |> Seq.find (fun x -> x.relativePath = relPath) with
            | PresenceInt (_, intVal, _) -> intVal.Value.ToString()
            | PresenceStr (_, strVal) -> "\"" + strVal.Value + "\"")
    let valuesOf (d: AcnDependency) : string list option =
        match d.dependencyKind with
        | AcnDepSizeDeterminant (minSize, maxSize, _) when minSize.acn = maxSize.acn -> Some [minSize.acn.ToString()]
        | AcnDepSizeDeterminant _                         -> None
        | AcnDepPresence (relPath, chc)                   -> Some (presentWhenValues relPath chc)
        | AcnDepPresenceStr (relPath, chc, _)             -> Some (presentWhenValues relPath chc)
        | AcnDepChoiceDeterminant (enm, chc, _) ->
            let items = AcnHelpers.determinantEnumItems deps d.determinant enm.enm
            // q/issues.md Issue 469 (cycle if1): the value the PatchDet writes (Asn1AcnAstUtilFunctions
            // .enumDeterminantPatchValue: the bits of a BCD / ASCII field's encoding, a little-endian field's number mod 2^N)
            let written (itm: Asn1AcnAst.NamedItem) =
                match DecodeOutcome.originalDeterminantField deps d.determinant with
                | Some { Asn1AcnAst.AcnChild.Type = AcnReferenceToEnumerated fieldEnm } -> Asn1AcnAstUtilFunctions.enumDeterminantPatchValue fieldEnm.enumerated itm
                | _ -> itm.acnEncodeValue
            chc.children |> List.map (fun ch ->
                items |> List.tryFind (fun itm -> itm.Name.Value = ch.Name.Value) |> Option.map (fun itm -> (written itm).ToString()))
            |> fun vs -> match vs |> List.forall Option.isSome with
                         | true  -> Some (vs |> List.choose id)
                         | false -> None
        | AcnDepSizeDeterminant_bit_oct_str_contain _     -> None
        | AcnDepIA5StringSizeDeterminant _                -> None
        | AcnDepPresenceBool                              -> None
        | AcnDepRefTypeArgument _                         -> None
    match (fieldConsumers r deps).TryFind fieldId |> Option.defaultValue [] |> List.map valuesOf with
    | [] -> None
    | values ->
        match values |> List.forall Option.isSome with
        | true  -> Some (values |> List.choose id |> List.concat |> List.distinct)
        | false -> None

/// The nodes of a type assignment in encoding order (preorder, ACN children included, references not entered).
let private encodingOrderCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, System.Collections.Generic.Dictionary<ReferenceToType, Map<ReferenceToType, int>>>()

let private encodingOrder (r: Asn1AcnAst.AstRoot) (tasId: ReferenceToType) : Map<ReferenceToType, int> =
    let perTas = encodingOrderCache.GetValue(r, fun _ -> System.Collections.Generic.Dictionary<ReferenceToType, Map<ReferenceToType, int>>())
    match perTas.TryGetValue tasId with
    | true, order -> order
    | false, _ ->
        let rec walk (t: Asn1AcnAst.Asn1Type) (acc: ReferenceToType list) =
            let acc = t.id :: acc
            match t.Kind with
            | Asn1AcnAst.Sequence sq ->
                sq.children |> List.fold (fun acc (c: Asn1AcnAst.SeqChildInfo) ->
                    match c with
                    | Asn1AcnAst.Asn1Child ch -> walk ch.Type acc
                    | Asn1AcnAst.AcnChild ac  -> ac.id :: acc) acc
            | Asn1AcnAst.Choice ch      -> ch.children |> List.fold (fun acc (c: Asn1AcnAst.ChChildInfo) -> walk c.Type acc) acc
            | Asn1AcnAst.SequenceOf sqf -> walk sqf.child acc
            // coverage step 14e (E6-C): a reference site with node ids of its own (ACN fields or constraints at the
            // site, 12d: the merged type is keyed by the site) is entered; any other reference holds the referenced
            // type's ids, shared by every site
            | Asn1AcnAst.ReferenceType rf when rf.resolvedType.id = t.id -> walk rf.resolvedType (List.tail acc)
            | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
            | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.ReferenceType _ -> acc
        let order =
            r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments) |>
            List.tryFind (fun ts -> ts.Type.id = tasId) |>
            Option.map (fun ts -> walk ts.Type [] |> List.rev |> List.mapi (fun i id -> id, i) |> Map.ofList) |>
            Option.defaultValue Map.empty
        perTas.[tasId] <- order
        order

/// --acn-v2, coverage step 14d: whether the PatchDet at the reference site siteId (of its parameter paramId, which
/// stands for the ACN field fieldId) is the first patch of the field after its InitDet, so it cannot fail. True when
/// the site receives the field directly as an argument, its type does not pass the parameter on (no other patch of the
/// field inside the site), the site is not under a SEQUENCE OF relative to the field, and every other site that
/// receives the field comes later in encoding order, and no link of the same field (determinantIdentity) lies strictly
/// inside the site. Why this is the first patch: the site's InitDet (or the caller's, for a field local to the caller)
/// precedes the call; during the call the field can be patched only by callees inside the site that receive it (their
/// links lie strictly inside the site: excluded) or by the patches appended to the site's own body, in emission order,
/// the first of which is this one (k = 0; later appended patches are checked through isOnlyPatchOfField / the caller's
/// k > 0 rule). A consumer inside a producer of the field reads the producer's formal since Issues 398 / 335 / 325
/// (closure conversion), so the producer is a site with a link, ordered before the consumers outside it. The other
/// consumers that are not reference sites patch in the epilogue of a SEQUENCE that holds the site, after its children.
/// Links inside the site patch during its body: an explicit link (`inner <kind>` keeps AcnChildDeterminant, so passedOn
/// misses it; probe i398 p21s: without the nested link test the inner callee's patch precedes the site's "first"
/// patch, only this test catches it), and an OCTET / BIT STRING CONTAINING sized by the field (`buf OCTET STRING
/// (CONTAINING Inner) [size kind]` beside `b2 [size kind]`: its wrapper patches the field during the body, not in the
/// appended block, appendPatchDetCalls skips AcnDepSizeDeterminant_bit_oct_str_contain). The CONTAINING link is
/// rewritten to the site's parameter, so passedOn sees it too (removing the nested link test leaves that output
/// unchanged); b2's appended patch stays checked either way (acn-wire/041 TopX14 rejection rows). The nested link test
/// is conservative: a producer below the site also counts. A field exposed by a referenced child (no site with the field
/// as argument in its tree) keeps the check.
let isFirstPatchOfField (r: Asn1AcnAst.AstRoot) (deps: AcnInsertedFieldDependencies) (fieldId: ReferenceToType) (siteId: ReferenceToType) (paramId: ReferenceToType) : bool =
    let sites =
        deps.acnDependencies |> List.choose (fun d ->
            match d.dependencyKind, d.determinant with
            | AcnDepRefTypeArgument _, AcnChildDeterminant ac when ac.id = fieldId -> Some d.asn1Type
            | _ -> None)
    let passedOn =
        deps.acnDependencies |> List.exists (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument _ -> d.determinant.id = paramId
            | _ -> false)
    let fieldPath = fieldId.ToScopeNodeList
    let sitePath = siteId.ToScopeNodeList
    let belowSequenceOf =
        let common = List.zip (List.truncate sitePath.Length fieldPath) (List.truncate fieldPath.Length sitePath) |> List.takeWhile (fun (x, y) -> x = y) |> List.length
        sitePath |> List.skip common |> List.exists (function SQF -> true | _ -> false)
    // a link of the field strictly inside the site patches during the site's body, before the patches appended to
    // it: the site's patch is no first patch (Issue 398)
    let nestedLink =
        deps.acnDependencies |> List.exists (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument _ ->
                let p = d.asn1Type.ToScopeNodeList
                p.Length > sitePath.Length && List.take sitePath.Length p = sitePath
                && determinantIdentity r deps d.determinant = fieldId
            | _ -> false)
    match sites |> List.contains siteId, passedOn || nestedLink, belowSequenceOf, fieldPath with
    | true, false, false, md :: ta :: _ ->
        let order = encodingOrder r (ReferenceToType [md; ta])
        match order.TryFind siteId with
        | None   -> false
        | Some k ->
            sites |> List.forall (fun s ->
                s = siteId ||
                (match order.TryFind s with
                 | Some ks -> ks > k
                 | None    -> false))
    | _ -> false

/// --acn-v2: name of the AcnInsertedFieldRef local that holds the ACN field `identity` (determinantIdentity) in the
/// function that declares it (in the front end since q/issues.md Issue 114).
let deferredDetRefName = AcnNameCollisions.deferredDetRefName


let getExternalField0 (lm:LanguageMacros) (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency func1 (stopAtPrm: bool) =
    let dependency =
        match deps.acnDependencies |> List.tryFind (fun d -> d.asn1Type = asn1TypeIdWithDependency && func1 d ) with
        | Some d -> d
        | None   ->
            failwithf "getExternalField0: No dependency found for %A" asn1TypeIdWithDependency

    let rec resolveParam (prmId:ReferenceToType) =
        let nodes = match prmId with ReferenceToType nodes -> nodes
        let lastNode = nodes |> List.rev |> List.head
        match lastNode with
        | PRM prmName   ->
            if r.args.acnDeferred || stopAtPrm then
                // In deferred mode, the parameter IS the value — it arrives
                // as an AcnInsertedFieldRef* formal parameter.  Do NOT follow
                // RefTypeArgumentDependency chains; stop here.
                // When stopAtPrm=true (e.g. Python CEC_presWhen), the generated
                // code is a standalone method: use the formal parameter name, not
                // the caller's variable name.
                prmId
            else
                let newDeterminantId =
                    deps.acnDependencies |>
                    List.choose(fun d ->
                        match d.dependencyKind with
                        | AcnDepRefTypeArgument prm when prm.id = prmId -> Some d.determinant
                        | _                                             -> None)
                match newDeterminantId with
                | det1::_   -> resolveParam det1.id
                | _         -> prmId
        | _             -> prmId

    let resolvedId = resolveParam dependency.determinant.id
    // In deferred mode, a PRM determinant MUST resolve to a PRM node
    // (the parameter itself).  If it resolves to something else, it means
    // the dep rewrite is wrong or a RefTypeArgumentDependency was followed
    // when it shouldn't have been.
    if r.args.acnDeferred then
        match dependency.determinant with
        | Asn1AcnAst.AcnParameterDeterminant _ ->
            let resolvedNodes = match resolvedId with ReferenceToType nodes -> nodes
            let resolvedLastNode = resolvedNodes |> List.rev |> List.head
            match resolvedLastNode with
            | PRM _ -> ()  // correct — resolved to a parameter
            | _ -> failwithf "BUG: In deferred mode, parameter determinant %A resolved to non-PRM node %A" dependency.determinant.id resolvedId
        | _ -> ()  // AcnChildDeterminant — resolves to the ACN child, which is fine

    let baseName = AcnHelpers.getAcnDeterminantName resolvedId
    let isExposedProducer =
        r.args.acnDeferred
        && (match dependency.determinant with
            | AcnParameterDeterminant prm ->
                let (ReferenceToType paramNodes) = prm.id
                let boundaryPath = paramNodes |> List.rev |> List.tail |> List.rev
                let dependentPath = dependency.asn1Type.ToScopeNodeList
                not (boundaryPath.Length <= dependentPath.Length
                     && List.take boundaryPath.Length dependentPath = boundaryPath)
            | AcnChildDeterminant _ -> false)
    // In deferred mode, when the determinant resolved to a PRM (parameter),
    // the formal parameter is the language-specific deferred ref struct.
    // Use the abstract macros to access the value/str_value fields so the
    // syntax is correct for each backend (C: "det->value", Ada: "det.Value").
    if r.args.acnDeferred then
        let resolvedNodes = match resolvedId with ReferenceToType nodes -> nodes
        let resolvedLastNode = resolvedNodes |> List.rev |> List.head
        match resolvedLastNode, isExposedProducer with
        | _, true ->
            // the caller's local of the exposed field (DAstACNDeferred.buildCallerWrapper)
            let localName = deferredDetRefName r lm (determinantIdentity r deps dependency.determinant)
            let pointer = lm.lg.getPointer (AccessPath.valueEmptyPath localName)
            match dependency.dependencyKind with
            | Asn1AcnAst.AcnDepPresenceStr _ -> lm.acn.acn_deferred_det_access_str_ptr pointer
            | Asn1AcnAst.AcnDepPresenceBool  -> lm.acn.acn_deferred_det_access_bool_ptr pointer
            | _                              -> lm.acn.acn_deferred_det_access_ptr pointer
        | PRM _, false ->
            // Pick the access form by dependency kind.  String determinants
            // need the Str_Value field; Boolean determinants need a Boolean
            // expression (Ada is strictly typed and rejects Asn1UInt-as-Boolean
            // — see PresenceWhenBool decode in AcnSequence.fs).
            match dependency.dependencyKind with
            | Asn1AcnAst.AcnDepPresenceStr _ -> lm.acn.acn_deferred_det_access_str_ptr baseName
            | Asn1AcnAst.AcnDepPresenceBool  -> lm.acn.acn_deferred_det_access_bool_ptr baseName
            | _                              -> lm.acn.acn_deferred_det_access_ptr baseName
        | _, false -> baseName
    else
        baseName

let getExternalField0Type (r: Asn1AcnAst.AstRoot)
                          (deps:Asn1AcnAst.AcnInsertedFieldDependencies)
                          (asn1TypeIdWithDependency: ReferenceToType)
                          (filter: AcnDependency -> bool) : AcnInsertedType option =
    let dependency = deps.acnDependencies |> List.find(fun d -> d.asn1Type = asn1TypeIdWithDependency && filter d)
    let nodes = match dependency.determinant.id with ReferenceToType nodes -> nodes
    let lastNode = nodes |> List.rev |> List.head
    match lastNode with
    | PRM _   ->
        let tp =
            deps.acnDependencies |>
            List.choose(fun d ->
                match d.dependencyKind with
                | AcnDepRefTypeArgument prm when prm.id = dependency.determinant.id ->
                    match d.determinant with
                    | AcnChildDeterminant child -> Some child.Type
                    | _ -> None
                | _ -> None)
        match tp with
        | tp :: _ -> Some tp
        | _ ->
            match dependency.determinant with
            | AcnChildDeterminant child -> Some child.Type
            | _ -> None
    | _ ->
        match dependency.determinant with
        | AcnChildDeterminant child -> Some child.Type
        | _ -> None

/// Issue 353: the dependency of one present-when condition of a CHOICE alternative, chosen by the condition's path.
/// Before, every kind but AcnDepPresence matched any path, so an INTEGER condition could take an IA5String
/// determinant's local (or the BOOLEAN presence determinant of an OPTIONAL CHOICE) and a second string condition
/// the first string's.
let private isChoicePresentWhenDependency (relPath: RelativePath) (d: AcnDependency) =
    match d.dependencyKind with
    | AcnDepPresence (relPath0, _)
    | AcnDepPresenceStr (relPath0, _, _) -> relPath = relPath0
    | AcnDepIA5StringSizeDeterminant _ | AcnDepSizeDeterminant _ | AcnDepSizeDeterminant_bit_oct_str_contain _
    | AcnDepRefTypeArgument _ | AcnDepPresenceBool | AcnDepChoiceDeterminant _ -> false

let getExternalFieldChoicePresentWhen (lm:LanguageMacros) (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency  relPath=
    let filterDependency = isChoicePresentWhenDependency relPath
    // For Python, CHOICE present-when conditions live in standalone decode methods;
    // use the formal parameter name rather than chasing to the caller's variable.
    let stopAtPrm = lm.lg.stopAtPrmForChoicePresentWhen
    getExternalField0 lm r deps asn1TypeIdWithDependency filterDependency stopAtPrm

/// q/issues.md Issue 460 (cycle ad1): the determinant of a CHOICE present-when condition, as getExternalField0 reads it:
/// with --acn-v2 a parameter is the AcnInsertedFieldRef (its value unsigned: a literal through acnDetValueLiteral), a
/// field of the same function is its local (the literal as is).
let choicePresentWhenDeterminant (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency relPath : Asn1AcnAst.Determinant option =
    deps.acnDependencies
    |> List.tryFind (fun d -> d.asn1Type = asn1TypeIdWithDependency && isChoicePresentWhenDependency relPath d)
    |> Option.map (fun d -> d.determinant)

let getExternalFieldTypeChoicePresentWhen (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency  relPath=
    let filterDependency = isChoicePresentWhenDependency relPath
    getExternalField0Type r deps asn1TypeIdWithDependency filterDependency

let getExternalField (lm:LanguageMacros) (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency =
    getExternalField0 lm r deps asn1TypeIdWithDependency (fun z -> true) false

let getExternalFieldType (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency =
    getExternalField0Type r deps asn1TypeIdWithDependency (fun z -> true)

// Moved to SizeDeterminantBounds.fs (coverage step 14c2b: DecodeOutcome needs them, it is compiled first)
let extFieldMayBeNegative = SizeDeterminantBounds.extFieldMayBeNegative
let extFieldSizeMin = SizeDeterminantBounds.extFieldSizeMin
let getSizeDeterminantWireMax = SizeDeterminantBounds.getSizeDeterminantWireMax

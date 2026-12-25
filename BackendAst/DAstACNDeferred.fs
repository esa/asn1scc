/// ACN deferred patching backend module.
/// When --acn-deferred is active, ACN determinants reserve space (InitDet)
/// in the parent SEQUENCE and child functions patch values (PatchDet) via
/// AcnInsertedFieldRef* parameters.
/// When --acn-deferred is not active, delegates to the original inline versions.
module DAstACNDeferred

open System
open System.Numerics

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language

open AcnHelpers
open AcnDependencies


/// Name of the AcnInsertedFieldRef local that holds the ACN field `identity`
/// (AcnExternalField.determinantIdentity) in the function that declares it. Every
/// place that declares, patches or passes such a local must use this function
/// (q/issues.md Issue 52).
let deferredDetRefName (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (identity: ReferenceToType) : string =
    AcnExternalField.deferredDetRefName r lm identity


/// Which checks of the consumer's path (exist of an OPTIONAL component, kind of a CHOICE alternative) the PatchDet of a
/// fixed-size size consumer (SIZE min = max: the value is a constant) runs under. Never none (q/issues.md Issue 125):
/// an absent consumer must not write its constant, which rejected a valid value when another consumer was present with
/// another size (203) and replaced the field's default (the fallback, = legacy) when it was alone. Inside SEQUENCE OF
/// elements the constant is patched once only when nothing below the SEQUENCE OF can make the consumer absent
/// (appendPatchDetCalls placementOf); an empty list then keeps the constant.
type FixedSizePatchGuard =
    /// Patched once, not per element: under the checks of its path down to the first SEQUENCE OF on it (the whole path
    /// when there is none). Every element of that SEQUENCE OF needs the constant, and an empty list keeps it too, as
    /// legacy does, which updates the constant under the checks above the SEQUENCE OF (cycle i108, Fable C3: the same
    /// bytes in both modes).
    | FixedSizeAboveSequenceOf
    /// Patched per element (LoopConsumer, Issue 124): under the checks of its whole path, which patchLoopBlock places
    /// around and inside the loops.
    | FixedSizeWholePath

/// How many formal parameters of one specialised function stand for an ACN field (AcnExternalField.paramIdentity).
type private FieldBinding =
    /// One formal parameter: the per-consumer patches of Issue 121.
    | SingleFormal
    /// Two or more formal parameters bound to the same field (`pl <n, n>`): the patches of before Issue 121 (one per
    /// parameter, per-parameter first-patch rule); the fix is one ref per field, q/issues.md Issue 126.
    | AliasedField

/// Compute the value expression for a PatchDet call, based on the
/// dependency kind.  Returns (preBlock option, valueExpr) where preBlock
/// is an optional block of code to prepend (e.g., a switch/case that
/// computes the value into a local variable).
///
/// E.g., C   AcnDepSizeDeterminant: (None, "pVal->buffer.nCount")
///       Ada AcnDepSizeDeterminant: (None, "val.buffer.Length")
///       AcnDepPresence:            (Some "<switch block>", "patchDetVal")
///       AcnDepChoiceDeterminant:   (Some "<switch block>", "patchDetVal")
///
/// Identifier "patchDetVal" / "patchDetStrVal" must NOT start with an
/// underscore — Ada rejects leading-underscore identifiers and the same
/// names are emitted into both C and Ada output.
///
/// bAfterCheckedBody (coverage step 12e): the block runs only after the
/// encoding of the function body succeeded.  The switch on the kind of a
/// consumer CHOICE then cannot reach its default arm (ASN1SCC-COV-004) when
/// the CHOICE is encoded unconditionally in that body: every node from the
/// boundary to it is a mandatory SEQUENCE component, so its own switch,
/// whose default arm fails, ran on the same selector.
let computePatchDetValueExpr
    (r: Asn1AcnAst.AstRoot)
    (lm: LanguageMacros)
    (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
    (dep: Asn1AcnAst.AcnDependency)
    (boundaryPath: ScopeNode list)
    (specP: CodegenScope)
    (bAfterCheckedBody: bool)
    (fixedSizeGuard: FixedSizePatchGuard)
    : (string option * string * string list) =
    // backend names of the children (fields renamed by -fp AUTO)
    let backendType = withBackendChildNames r lm dep.asn1Type
    let fieldPath = backendType.ToScopeNodeList
    let relParts = fieldPath |> List.skip boundaryPath.Length
    // The access to the consumer and the checks of its path (exist of an OPTIONAL component, kind of a CHOICE
    // alternative), as the legacy update builds them (q/issues.md Issue 50): the patch runs only when the consumer
    // exists, else the fallback PatchDet of the producer writes the default.
    let relAccess (parts: ScopeNode list) (isString: bool) =
        match parts with
        // the scope itself: its whole access path (an inline child SEQUENCE's epilogue runs at `pVal->w`, Issue 309 F1;
        // the root of a function prints its id alone, as before)
        | [] -> (specP.accessPath.joined lm.lg, lm.lg.getAccess specP.accessPath), []
        | _  ->
            let p, checkPath = getAccessFromScopeNodeList (ReferenceToType (MD "" :: TA "" :: parts)) isString lm specP
            (p.accessPath.joined lm.lg, lm.lg.getAccess p.accessPath), checkPath
    // coverage step 12e: the switch on the kind of a consumer CHOICE after a checked body runs under the checks of the
    // path, which hold whenever the CHOICE's own switch ran (ASN1SCC-COV-004)
    let soCovExempt =
        let reachable = relParts |> List.forall (function SEQ_CHILD _ | CH_CHILD _ -> true | _ -> false)
        match bAfterCheckedBody, reachable with
        | true, true                -> Some (DAstACN.covExemptJustification "ASN1SCC-COV-004")
        | true, false | false, _    -> None
    match dep.dependencyKind with
    | Asn1AcnAst.AcnDepSizeDeterminant (minSize, maxSize, _) ->
        if minSize.acn = maxSize.acn then
            match fixedSizeGuard with
            | FixedSizeAboveSequenceOf ->
                let _, checks = relAccess (relParts |> List.takeWhile (function SQF -> false | _ -> true)) false
                (None, minSize.acn.ToString(), checks)
            | FixedSizeWholePath ->
                let _, checks = relAccess relParts false
                (None, minSize.acn.ToString(), checks)
        else
            let (fieldExpr, acc), checks = relAccess relParts false
            (None, lm.acn.getSizeableSize fieldExpr acc false, checks)

    | Asn1AcnAst.AcnDepIA5StringSizeDeterminant (_, maxSize, _) ->
        let (fieldExpr, _acc), checks = relAccess relParts true
        (None, lm.acn.getStringSize fieldExpr maxSize.uper, checks)

    | Asn1AcnAst.AcnDepPresenceBool ->
        // dep.asn1Type points to the OPTIONAL child; parent is one level up
        let parentRelParts = relParts |> List.rev |> List.tail |> List.rev
        let (parentExpr, pAcc), checks = relAccess parentRelParts false
        let childName = ToC (backendType.lastItem)
        (None, lm.acn.acn_deferred_det_value_presence_bool parentExpr pAcc childName, checks)

    | Asn1AcnAst.AcnDepPresence (relPath, chc) ->
        let (choiceExpr, acc), checks = relAccess relParts false
        let kindAccess = lm.acn.acn_deferred_det_kind_access choiceExpr acc
        let varName = lm.lg.acnDeferredTempVarName "patchDetVal"
        let switchItems = chc.children |> List.map (fun ch ->
            let pres = ch.acnPresentWhenConditions |> Seq.find (fun x -> x.relativePath = relPath)
            let presentWhenName = lm.lg.getChoiceChildPresentWhenName chc ch dep.asn1Type.ModName
            match pres with
            | AcnGenericTypes.PresenceInt (_, intVal, _) ->
                // q/issues.md Issue 460 (cycle ad1): a negative literal as the ref's unsigned value
                lm.acn.acn_deferred_det_switch_case_int presentWhenName varName (lm.lg.acnDetValueLiteral DetAssigned intVal.Value)
            | AcnGenericTypes.PresenceStr _ ->
                failwithf "BUG: PresenceStr in AcnDepPresence (should be AcnDepPresenceStr)")
        let switchBlock = lm.acn.acn_deferred_det_switch_int varName kindAccess switchItems soCovExempt
        (Some switchBlock, varName, checks)

    | Asn1AcnAst.AcnDepPresenceStr (relPath, chc, _strType) ->
        let (choiceExpr, acc), checks = relAccess relParts false
        let kindAccess = lm.acn.acn_deferred_det_kind_access choiceExpr acc
        match AcnExternalField.deferredStringBitsFieldById r lm deps (AcnExternalField.determinantIdentity r deps dep.determinant) with
        | Some field ->
            // q/issues.md Issue 306: the value's tag (its index among the field's values, deferredStringBitsField); the
            // patch call writes the table entry of that tag
            let varName = lm.lg.acnDeferredTempVarName "patchDetVal"
            let switchItems = chc.children |> List.map (fun ch ->
                let pres = ch.acnPresentWhenConditions |> Seq.find (fun x -> x.relativePath = relPath)
                let presentWhenName = lm.lg.getChoiceChildPresentWhenName chc ch dep.asn1Type.ModName
                match pres with
                | AcnGenericTypes.PresenceStr (_, strVal) ->
                    let tag = field.values |> List.findIndex (fun v -> v = strVal.Value)
                    lm.acn.acn_deferred_det_switch_case_int presentWhenName varName (string tag)
                | AcnGenericTypes.PresenceInt _ ->
                    failwithf "BUG: PresenceInt in AcnDepPresenceStr")
            let switchBlock = lm.acn.acn_deferred_det_switch_int varName kindAccess switchItems soCovExempt
            (Some switchBlock, varName, checks)
        | None ->
        let varName = lm.lg.acnDeferredTempVarName "patchDetStrVal"
        let switchItems = chc.children |> List.map (fun ch ->
            let pres = ch.acnPresentWhenConditions |> Seq.find (fun x -> x.relativePath = relPath)
            let presentWhenName = lm.lg.getChoiceChildPresentWhenName chc ch dep.asn1Type.ModName
            match pres with
            | AcnGenericTypes.PresenceStr (_, strVal) ->
                lm.acn.acn_deferred_det_switch_case_str presentWhenName varName strVal.Value
            | AcnGenericTypes.PresenceInt _ ->
                failwithf "BUG: PresenceInt in AcnDepPresenceStr")
        let switchBlock = lm.acn.acn_deferred_det_switch_str varName kindAccess switchItems soCovExempt
        (Some switchBlock, varName, checks)

    | Asn1AcnAst.AcnDepChoiceDeterminant (enm, chc, _isOptional) ->
        let (choiceExpr, acc), checks = relAccess relParts false
        let kindAccess = lm.acn.acn_deferred_det_kind_access choiceExpr acc
        let varName = lm.lg.acnDeferredTempVarName "patchDetVal"
        // The value the determinant field itself writes (its own acnEncodeValue): the
        // CHOICE parameter type may be encoded differently (e.g. encode-values on the field).
        let fieldItems = determinantEnumItems deps dep.determinant enm.enm
        let switchItems = chc.children |> List.map (fun ch ->
            let enmItem = fieldItems |> List.find (fun itm -> itm.Name.Value = ch.Name.Value)
            let presentWhenName = ch.presentWhenName
            // Emit the ACN-encoded integer value (not the enum literal name) so
            // the assignment target — det.Value of type Asn1UInt — accepts it
            // without an enum→uint cast (which Ada disallows).
            // q/issues.md Issue 460 (cycle ad1): a negative item number as the ref's unsigned value
            let enumIntVal = lm.lg.acnDetValueLiteral DetAssigned enmItem.acnEncodeValue
            lm.acn.acn_deferred_det_switch_case_int presentWhenName varName enumIntVal)
        let switchBlock = lm.acn.acn_deferred_det_switch_int varName kindAccess switchItems soCovExempt
        (Some switchBlock, varName, checks)

    | _ ->
        failwithf "BUG: PatchDet not yet implemented for dependency kind %A" dep.dependencyKind


/// q/issues.md Issue 306: the PatchDet of a deferred IA5String determinant written by class: the value's tag (valueExpr,
/// computePatchDetValueExpr) and the encodings of every value of the field (AcnExternalField.deferredStringBitsField).
/// bPtr: the ref is a formal parameter (a specialised function), else a local.
/// bProved (cycle 15t-b2): a first patch of a contracted specialised encoder, asserted (Ada).
let bitsPatchCall (lm: LanguageMacros) (bPtr: bool) (patchFn: string) (field: AcnExternalField.DeferredStringBitsField) (valueExpr: string) (detName: string) (errCode: string) (bCannotFail: bool) (bSameValue: bool) (bProved: bool) (codec: CommonTypes.Codec) : string =
    let nBits = System.Numerics.BigInteger field.widthBits
    match bPtr with
    | true  -> lm.acn.acn_deferred_det_patch_bits_ptr patchFn nBits valueExpr field.table detName errCode bCannotFail bSameValue bProved codec
    | false -> lm.acn.acn_deferred_det_patch_bits_value patchFn nBits valueExpr field.table detName errCode bCannotFail bSameValue bProved codec

/// Cycle 15t-b2: the bits of the slot a PatchDet writes at det.Pos (the `det.Pos.Bit_Pos <= Size_In_Bytes * 8 - <width>`
/// conjunct of the RTL Pre, adaasn1rtl-encoding-acn.ads): from the PatchDet function (ILangGeneric.getDeferredDetFunctions)
/// and its size argument, which is the width of the slot for every function that takes one except IA5String (characters).
let patchSlotWidth (patchFn: string) (nBitsOpt: System.Numerics.BigInteger option) (bitsField: AcnExternalField.DeferredStringBitsField option) : System.Numerics.BigInteger =
    let name = patchFn.Substring (patchFn.LastIndexOf '.' + 1)
    match bitsField, name, nBitsOpt with
    | Some field, _, _                                          -> System.Numerics.BigInteger field.widthBits
    | None, "Acn_PatchDet_IA5String_FixSize", Some nChars       -> nChars * 7I
    | None, _, Some nBits                                       -> nBits
    | None, ("Acn_PatchDet_U8" | "Acn_PatchDet_I8"), None        -> 8I
    | None, ("Acn_PatchDet_U16_BE" | "Acn_PatchDet_U16_LE" | "Acn_PatchDet_I16_BE"), None -> 16I
    | None, ("Acn_PatchDet_U32_BE" | "Acn_PatchDet_U32_LE" | "Acn_PatchDet_I32_BE"), None -> 32I
    | None, ("Acn_PatchDet_U64_BE" | "Acn_PatchDet_U64_LE" | "Acn_PatchDet_I64_BE"), None -> 64I
    | None, "Acn_PatchDet_BOOL1", None                          -> 1I
    | None, _, None                                             -> raise (BugErrorException (sprintf "patchSlotWidth: the width of the slot of %s is not known" patchFn))

/// Cycle 15t-b2: what the PatchDet calls of a specialised encoder tell its contract (appendPatchDetCalls): every patch is
/// the first one of its ref, of a single formal, outside loops (allFirstDirect: the Pre `not ref.Is_Set` proves it); the
/// refs patched with the width of their slots; whether a patched value is the size of an IA5String / NumericString of
/// val (the RTL Pre `V <= max` then needs the validator's Post: the site's validation goes into the Pre).
type PatchProofInfo = {
    allFirstDirect  : bool
    refs            : (string * System.Numerics.BigInteger * System.Numerics.BigInteger option) list
    readsStringSize : bool
    // cycle g101-c (ASN1SCC-COV-013): Some formals when every patch of the block is the first patch of its field
    // (isOnlyPatchOfField / isFirstPatchOfField, not a same-value patch), of a single formal, outside loops and not under
    // a path check: the block's last write of the result is then the first patch of one of these formals
    firstPatchRefs  : string list option
}

/// The patch block of a consumer, under the checks of its path (computePatchDetValueExpr).
let guardPatchBlock (lm: LanguageMacros) (checks: string list) (preBlock: string option) (patchCall: string) : string =
    let block =
        match preBlock with
        | None     -> patchCall
        | Some pre -> lm.acn.acn_deferred_det_preblock_wrap pre patchCall
    match checks with
    | []    -> block
    | _     -> lm.acn.checkAccessPath checks block "" "" false

/// Where the PatchDet of a consumer of a specialised encoder's ACN parameter runs (q/issues.md Issue 124).
type private ConsumerPlacement =
    /// Once, after the body, under the checks of the consumer's path.
    | DirectConsumer
    /// Below one or more SEQUENCE OFs of the specialised type: once per element (every element is encoded with the
    /// value the field holds, so all of them must agree: the patches are checked), in a loop over the elements of each
    /// SEQUENCE OF, each loop under the checks of the path above it. An empty list patches nothing (the fallback of
    /// the field's owner writes the default; no element reads the field).
    | LoopConsumer

/// q/issues.md Issue 124: the patch block of a consumer below SEQUENCE OFs of the specialised type (LoopConsumer).
/// `checks` are the checks of the consumer's whole path (computePatchDetValueExpr). The checks of a path prefix are a
/// list prefix of the checks of the whole path (getAccessFromScopeNodeList emits the outer nodes first), so each loop
/// goes under the checks of the nodes above its SEQUENCE OF: the bound (C nCount / Ada Length) of a SEQUENCE OF in an
/// absent OPTIONAL component or an unselected CHOICE alternative must not be read (Ada: discriminant check). The index
/// of the n-th SEQUENCE OF on the path is i<n>, the name getAccessFromScopeNodeList gives it in the value expression
/// and the body's own loops declare (returned for the declarations, in case a SEQUENCE OF of the path has no loop in
/// the body). A SEQUENCE OF whose typedef is fixed-size has no length field: its bound is the size.
let private patchLoopBlock
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (rootType: Asn1AcnAst.Asn1Type)
        (dep: Asn1AcnAst.AcnDependency)
        (boundaryPath: ScopeNode list)
        (specP: CodegenScope)
        (checks: string list)
        (preBlock: string option)
        (patchCall: string) : string * LocalVariable list =
    let backendParts = (withBackendChildNames r lm dep.asn1Type).ToScopeNodeList |> List.skip boundaryPath.Length
    let asn1Parts = dep.asn1Type.ToScopeNodeList |> List.skip boundaryPath.Length
    let rec typeAt (t: Asn1AcnAst.Asn1Type) (nodes: ScopeNode list) : Asn1AcnAst.Asn1Type =
        match nodes with
        | [] -> t
        | n :: rest ->
            match n, t.ActualType.Kind with
            | SEQ_CHILD (name, _), Asn1AcnAst.Sequence s ->
                let child = s.children |> List.pick (fun c -> match c with Asn1AcnAst.Asn1Child c when c.Name.Value = name -> Some c.Type | _ -> None)
                typeAt child rest
            | CH_CHILD (name, _, _), Asn1AcnAst.Choice ch ->
                let child = ch.children |> List.find (fun (c: Asn1AcnAst.ChChildInfo) -> c.Name.Value = name)
                typeAt child.Type rest
            | SQF, Asn1AcnAst.SequenceOf sqf -> typeAt sqf.child rest
            | _ -> raise (BugErrorException (sprintf "patchLoopBlock: no type at %A of %s" n dep.asn1Type.AsString))
    // (level of the index, bound, number of checks of the path above the SEQUENCE OF), outermost first
    let levels =
        backendParts |> List.indexed |> List.choose (fun (pos, n) -> match n with SQF -> Some pos | _ -> None)
        |> List.mapi (fun level pos ->
            let prefix = List.take pos backendParts
            let (seqOfExpr, seqOfAcc), prefixChecks =
                match prefix with
                | [] -> (specP.accessPath.joined lm.lg, lm.lg.getAccess specP.accessPath), []    // Issue 309 F1, as relAccess
                | _  ->
                    let p, prefixChecks = getAccessFromScopeNodeList (ReferenceToType (MD "" :: TA "" :: prefix)) false lm specP
                    (p.accessPath.joined lm.lg, lm.lg.getAccess p.accessPath), prefixChecks
            let seqOfType = (typeAt rootType (List.take pos asn1Parts)).ActualType
            let bound =
                match typedefIsFixedSize r seqOfType with
                | true  -> (typedefSizeableMaxSize r seqOfType).ToString()
                | false -> lm.acn.getSizeableSize seqOfExpr seqOfAcc false
            (level + 1, bound, prefixChecks.Length))
    let checksFrom n = checks |> List.skip (min n checks.Length)
    let nInnermost = levels |> List.last |> fun (_, _, n) -> n
    let inner = guardPatchBlock lm (checksFrom nInnermost) preBlock patchCall
    let outerCounts = 0 :: (levels |> List.map (fun (_, _, n) -> n)) |> List.truncate levels.Length
    let code =
        List.foldBack2 (fun (level, bound, nPrefix) nOuter body ->
            let loop = lm.acn.acn_deferred_det_patch_loop (sprintf "i%d" level) bound body
            guardPatchBlock lm (checksFrom nOuter |> List.truncate (nPrefix - nOuter)) None loop)
            levels outerCounts inner
    code, levels |> List.map (fun (level, _, _) -> SequenceOfIndex (level, None))

/// Follow the RefTypeArgumentDependency chain from a parameter upward
/// through intermediate boundaries until reaching the original
/// AcnChildDeterminant.  Returns the (InitDet, PatchDet, nBitsOpt) function names.
let private findOriginalDeterminantForParam
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (paramId: ReferenceToType) : Asn1AcnAst.AcnChild option =
    let rec follow (pid: ReferenceToType) =
        deps.acnDependencies |> List.tryPick (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument p when p.id = pid ->
                match d.determinant with
                | Asn1AcnAst.AcnChildDeterminant ac -> Some ac
                | Asn1AcnAst.AcnParameterDeterminant parentPrm ->
                    follow parentPrm.id
            | _ -> None)
    follow paramId

let findDetFunctionsForParam (lm: LanguageMacros) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (paramId: ReferenceToType) : DetFunctionNames option =
    findOriginalDeterminantForParam deps paramId
    |> Option.bind (fun determinant -> lm.lg.getDeferredDetFunctions determinant.Type)

/// The mapping-function of a deferred ACN field (name, module), with the declaration of its codec function, if it needs one.
let private fieldMappingFunction
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (codec: CommonTypes.Codec)
        (determinant: Asn1AcnAst.AcnChild) : (string * string option * UserDefinedFunction list) option =
    // q/issues.md Issue 436: declared with the RTL integer type of the encoding, as the field's own codec declares it
    // (AcnPrimitives.createAcnIntegerFunctionInternal), not with the field's type (-slim narrows it)
    let mapped (integer: Asn1AcnAst.AcnInteger) =
        match AcnPrimitives.getMappingFunction r lm integer.acnProperties.mappingFunction, AcnPrimitives.mappingRtlType r lm integer.acnEncodingClass with
        | (Some name, mappingModule), Some (sRtlType, _, _) ->
            Some (name, mappingModule, AcnPrimitives.declareMappingFunction lm codec name sRtlType)
        | (Some _, _), None
        | (None, _), _ -> None
    match determinant.Type with
    | Asn1AcnAst.AcnInteger integer ->
        match integer.acnEncodingClass with
        // Issue 302 (i302 r3): the field's own encoder and decoder ignore a mapping-function on a uPER-class INTEGER
        // (legacy and --acn-v2: AcnPrimitives.mappingRtlType has no RTL type for it), so its PatchDet must not map
        // the value either, else the patched bits are not the ones the decoder reads
        | Asn1AcnAst.Integer_uPER -> None
        | Asn1AcnAst.PositiveInteger_ConstSize_8
        | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_16
        | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_16
        | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_32
        | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_32
        | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_64
        | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_64
        | Asn1AcnAst.PositiveInteger_ConstSize _
        | Asn1AcnAst.TwosComplement_ConstSize_8
        | Asn1AcnAst.TwosComplement_ConstSize_big_endian_16
        | Asn1AcnAst.TwosComplement_ConstSize_little_endian_16
        | Asn1AcnAst.TwosComplement_ConstSize_big_endian_32
        | Asn1AcnAst.TwosComplement_ConstSize_little_endian_32
        | Asn1AcnAst.TwosComplement_ConstSize_big_endian_64
        | Asn1AcnAst.TwosComplement_ConstSize_little_endian_64
        | Asn1AcnAst.TwosComplement_ConstSize _
        | Asn1AcnAst.ASCII_ConstSize _
        | Asn1AcnAst.ASCII_VarSize_NullTerminated _
        | Asn1AcnAst.ASCII_UINT_ConstSize _
        | Asn1AcnAst.ASCII_UINT_VarSize_NullTerminated _
        | Asn1AcnAst.BCD_ConstSize _
        | Asn1AcnAst.BCD_VarSize_NullTerminated _ -> mapped integer
    | Asn1AcnAst.AcnNullType _
    | Asn1AcnAst.AcnBoolean _
    | Asn1AcnAst.AcnReferenceToEnumerated _
    | Asn1AcnAst.AcnReferenceToIA5String _ -> None

let private getDeferredMappingFunction
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (codec: CommonTypes.Codec)
        (paramId: ReferenceToType) : string option * string option * UserDefinedFunction list =
    match findOriginalDeterminantForParam deps paramId |> Option.bind (fieldMappingFunction r lm codec) with
    | Some (name, mappingModule, declarations) -> Some name, mappingModule, declarations
    | None -> None, None, []

/// q/issues.md Issue 65: the true and false wire values of a BOOLEAN field whose pattern is not the uPER bit (its
/// PatchDet is Acn_PatchDet_ConstSize of the pattern length, ILangGeneric.getDeferredDetFunctions).
let private boolPatternWireValues (determinant: Asn1AcnAst.AcnChild option) : (BigInteger * BigInteger) option =
    match determinant |> Option.map (fun d -> d.Type) with
    | Some (Asn1AcnAst.AcnBoolean b) ->
        match b.acnProperties.encodingPattern with
        | Some pattern when not pattern.isUperLike -> Some pattern.wireValues
        | Some _ | None -> None
    | Some (Asn1AcnAst.AcnInteger _ | Asn1AcnAst.AcnNullType _ | Asn1AcnAst.AcnReferenceToEnumerated _ | Asn1AcnAst.AcnReferenceToIA5String _)
    | None -> None

/// q/issues.md Issue 460 (cycle ad1 code review R2): what the value expression handed to a PatchDet is. A consumer's
/// length / count / presence bit / a default literal has the field's own sign; the switch value of a CHOICE consumer
/// (computePatchDetValueExpr: `patchDetVal`) has the type of the ref's value (Ada Asn1UInt), a negative present-when
/// constant held as its two's complement bits (Asn1UInt'Last - k), which a signed mapping-function takes back through
/// the RTL To_Int (Ada `Asn1Int'Base (patchDetVal)` raised Constraint_Error).
type private PatchValueKind =
    | PatchValueOfFieldSign
    | PatchValueRefBits

let private patchValueKindOf (dep: Asn1AcnAst.AcnDependency) : PatchValueKind =
    match dep.dependencyKind with
    | Asn1AcnAst.AcnDepPresence _
    | Asn1AcnAst.AcnDepPresenceStr _
    | Asn1AcnAst.AcnDepChoiceDeterminant _                  -> PatchValueRefBits
    | Asn1AcnAst.AcnDepSizeDeterminant _
    | Asn1AcnAst.AcnDepIA5StringSizeDeterminant _
    | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _
    | Asn1AcnAst.AcnDepPresenceBool
    | Asn1AcnAst.AcnDepRefTypeArgument _                    -> PatchValueOfFieldSign

/// The argument of a signed mapping-function (Issue 460 R2): a ref-typed switch value through the RTL To_Int.
let private mappedArgument (lm: LanguageMacros) (valueKind: PatchValueKind) (bSigned: bool) (valueExpr: string) =
    match valueKind, bSigned with
    | PatchValueRefBits, true                                           -> lm.acn.acn_deferred_det_ref_to_signed valueExpr
    | PatchValueRefBits, false | PatchValueOfFieldSign, (true | false)  -> valueExpr

/// The value a PatchDet writes for the field: the value of the field mapped by its mapping-function encode, as the
/// field's own encoder would write it (q/issues.md Issue 59), less the offset of a uPER-encoded field.
let private patchDetWireValue
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (determinant: Asn1AcnAst.AcnChild option)
        (uperMinOffset: BigInteger)
        (valueKind: PatchValueKind)
        (valueExpr: string) : string =
    let mapped =
        match determinant |> Option.bind (fieldMappingFunction r lm CommonTypes.Codec.Encode) with
        | Some (name, mappingModule, _) ->
            // the value converted to the integer type of the RTL the field's encoding takes (Issue 58)
            let sRtlType =
                match determinant |> Option.map (fun d -> d.Type) with
                | Some (Asn1AcnAst.AcnInteger integer) ->
                    match AcnPrimitives.mappingRtlType r lm integer.acnEncodingClass with
                    | Some (sType, _, _) -> sType
                    | None               -> lm.typeDef.Declare_PosInteger ()
                | Some (Asn1AcnAst.AcnNullType _ | Asn1AcnAst.AcnBoolean _ | Asn1AcnAst.AcnReferenceToEnumerated _ | Asn1AcnAst.AcnReferenceToIA5String _)
                | None -> lm.typeDef.Declare_PosInteger ()
            // q/issues.md Issue 475 (pw6): the result of a signed mapping-function goes to the patch's Asn1UInt through the
            // RTL To_UInt (Ada: Asn1UInt (<negative Asn1Int>) raised Constraint_Error)
            let bToUInt =
                match determinant |> Option.map (fun d -> d.Type) with
                | Some (Asn1AcnAst.AcnInteger integer) ->
                    match AcnPrimitives.mappingRtlType r lm integer.acnEncodingClass with
                    | Some (_, typeMin, _) -> typeMin < 0I
                    | None                 -> false
                | Some (Asn1AcnAst.AcnNullType _ | Asn1AcnAst.AcnBoolean _ | Asn1AcnAst.AcnReferenceToEnumerated _ | Asn1AcnAst.AcnReferenceToIA5String _)
                | None -> false
            lm.acn.acn_deferred_det_mapped_value (mappedArgument lm valueKind bToUInt valueExpr) name mappingModule sRtlType bToUInt
        | None                          ->
            // q/issues.md Issue 65: a BOOLEAN with a pattern other than the uPER bit writes its true- or false-pattern
            match boolPatternWireValues determinant with
            | Some (vTrue, vFalse) -> lm.acn.acn_deferred_det_bool_pattern_value valueExpr (vTrue.ToString()) (vFalse.ToString())
            | None                 -> valueExpr
    // Issue 302 (i302 r3) / q/issues.md Issue 311 (cycle ad1): a negative offset (a range below 0) by its magnitude
    // (acn_deferred_det_uper_offset_add): Ada adds it (`x - (-5)` on the modular Asn1UInt is a -gnatw.m error), C / Rust
    // keep `x - (-5)`
    if uperMinOffset = 0I then mapped
    elif uperMinOffset < 0I then lm.acn.acn_deferred_det_uper_offset_add mapped ((-uperMinOffset).ToString())
    else lm.acn.acn_deferred_det_uper_offset_sub mapped (uperMinOffset.ToString())

/// q/issues.md Issue 475: the check before a PatchDet of a field with a mapping-function whose encoding writes a
/// narrower range than the RTL type (AcnPrimitives.mappedEncodeRange): the mapped value in a temporary of the RTL type
/// (tmpType, mappedValue), its bounds narrower than that type (soMin / soMax), the value the patch writes (patchValue:
/// the temporary, Ada signed through To_UInt) and the field's ACN encode error code.
type private MappedPatchGuard = {
    tmpType     : string
    mappedValue : string
    patchValue  : string
    soMin       : string option
    soMax       : string option
    errCodeName : string
}

/// Issue 475: the guard of a PatchDet of a mapped field (None: the patch as before). The error code is the one the
/// field's own encoder function was given (State.acnMappedFieldEncodeErrCodes, the name its InitDet declares; a field
/// the map lacks gets the name AcnPrimitives.createAcnIntegerFunction gives a first allocation).
let private mappedPatchGuard
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (fieldErrCodes: Map<ReferenceToType, string>)
        (determinant: Asn1AcnAst.AcnChild option)
        (uperMinOffset: BigInteger)
        (valueKind: PatchValueKind)
        (rawValueExpr: string) : MappedPatchGuard option =
    match determinant with
    | None -> None
    | Some ac ->
        match ac.Type with
        | Asn1AcnAst.AcnInteger integer ->
            match fieldMappingFunction r lm CommonTypes.Codec.Encode ac, AcnPrimitives.mappedEncodeRange r lm integer.acnEncodingClass with
            // a uPER-encoded field (the only one with an offset) has no check (mappedEncodeRange)
            | Some (name, mappingModule, _), Some (sTmpType, soMin, soMax) when uperMinOffset = 0I ->
                // the mapped value in the RTL type of the encoding (signed: converted to the patch's unsigned value after
                // the check)
                let bSigned = match AcnPrimitives.mappingRtlType r lm integer.acnEncodingClass with Some (_, typeMin, _) -> typeMin < 0I | None -> false
                let errCodeName =
                    match fieldErrCodes.TryFind ac.id with
                    | Some errCodeName -> errCodeName
                    | None             -> (ToC ("ERR_ACN" + ((lm.lg.codecSuffix CommonTypes.Codec.Encode).ToUpper()) + "_" + ((ac.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")))).ToUpper()
                Some { tmpType = sTmpType
                       mappedValue = lm.acn.acn_deferred_det_mapped_value (mappedArgument lm valueKind bSigned rawValueExpr) name mappingModule sTmpType false
                       patchValue = lm.acn.acn_deferred_det_mapped_tmp sTmpType bSigned
                       soMin = soMin; soMax = soMax; errCodeName = errCodeName }
            | Some _, Some _
            | Some _, None
            | None, _ -> None
        | Asn1AcnAst.AcnNullType _ | Asn1AcnAst.AcnBoolean _ | Asn1AcnAst.AcnReferenceToEnumerated _
        | Asn1AcnAst.AcnReferenceToIA5String _ -> None

/// Issue 475: the patch statement under the guard: the mapped value is checked only when the field is in the stream
/// (sInStream; a patch of a field whose holder is absent writes nothing, the RTL PatchDet returns at once), then the
/// patch writes the temporary; out of range: the field's code, the encoder returns as after a failed patch.
let private guardMappedPatch (lm: LanguageMacros) (g: MappedPatchGuard) (sInStream: string) (sPatchCall: string) =
    lm.acn.acn_deferred_det_mapped_guard g.tmpType g.mappedValue g.soMin g.soMax g.errCodeName sInStream sPatchCall

/// The PatchDet of the size determinant of a CONTAINING region, as the other PatchDet sites build it (q/issues.md
/// Issue 62): the function, its width argument (the RTL functions of a ConstSize encoding of any width take one), the
/// wire value of the measured length `acn_nCount` (the local of the CONTAINING templates) and the declarations of the
/// field's mapping-function. Without the width a determinant of e.g. 4 bits called Acn_PatchDet_ConstSize with too few
/// arguments. The last item: the guarded patch statement of a mapped field (q/issues.md Issue 475, mappedPatchGuard),
/// given the region's error code (the code of a failed patch) and whether the patch itself cannot fail (its first /
/// only patch: unchecked form, the guard before it decides); None: the templates write the patch as before.
let private containingSizePatchDet
        (r: Asn1AcnAst.AstRoot)
        (lm: LanguageMacros)
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (codec: CommonTypes.Codec)
        (fieldErrCodes: Map<ReferenceToType, string>)
        (sizePrmId: ReferenceToType)
        (patchFnWhenMissing: unit -> string) : string * string option * string * UserDefinedFunction list * (string -> bool -> string) option =
    let _, _, mappingDeclarations = getDeferredMappingFunction r lm deps codec sizePrmId
    match findDetFunctionsForParam lm deps sizePrmId with
    | Some (_initFn, patchFn, nBitsOpt, uperMinOffset) ->
        let determinant = findOriginalDeterminantForParam deps sizePrmId
        let value = patchDetWireValue r lm determinant uperMinOffset PatchValueOfFieldSign "acn_nCount"
        let detParamName = DAstACN.getAcnDeterminantName sizePrmId
        let guardedPatch =
            mappedPatchGuard r lm fieldErrCodes determinant uperMinOffset PatchValueOfFieldSign "acn_nCount"
            |> Option.map (fun g -> fun (sRegionErrCode: string) (bPatchCannotFail: bool) ->
                let patchCall =
                    match nBitsOpt with
                    | Some nBits -> lm.acn.acn_deferred_det_patch_ptr_with_size patchFn nBits g.patchValue detParamName sRegionErrCode bPatchCannotFail false false codec
                    | None       -> lm.acn.acn_deferred_det_patch_ptr patchFn g.patchValue detParamName sRegionErrCode bPatchCannotFail false false codec
                guardMappedPatch lm g (lm.acn.acn_deferred_det_in_stream_ptr detParamName) patchCall)
        patchFn, nBitsOpt |> Option.map (fun nBits -> nBits.ToString()), value, mappingDeclarations, guardedPatch
    | None -> patchFnWhenMissing (), None, "acn_nCount", mappingDeclarations, None

/// The declaration of the mapping-function encode a PatchDet of the field calls (C: extern), if it has one.
let private patchDetMappingDeclarations (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (determinant: Asn1AcnAst.AcnChild option) =
    determinant
    |> Option.bind (fieldMappingFunction r lm CommonTypes.Codec.Encode)
    |> Option.map (fun (_, _, declarations) -> declarations)
    |> Option.defaultValue []


let private isScopePrefix (prefix: ScopeNode list) (full: ScopeNode list) =
    prefix.Length <= full.Length && List.take prefix.Length full = prefix

/// The boundaries (paths of the reference types) that take the ACN field detId as an ACN argument.
let private refArgumentBoundaries (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (detId: ReferenceToType) : ScopeNode list list =
    deps.acnDependencies |> List.choose (fun dep ->
        match dep.determinant, dep.dependencyKind with
        | AcnChildDeterminant d, AcnDepRefTypeArgument _ when d.id = detId -> Some dep.asn1Type.ToScopeNodeList
        | _ -> None)

/// The deferred determinants among the ACN children of a SEQUENCE, from the original AST (before the fold): the
/// children some ACN parameter stands for (AcnExternalField.isDeferredField, matched by id, q/issues.md Issue 52),
/// wherever the reference taking it is (#421): a reference child of the SEQUENCE, a reference inside an inline child
/// (`pl SEQUENCE { choice <detail> }`), beside an inline ancestor (`header SEQUENCE {...}, choice <header.detail>`),
/// or the reference of an enclosing type the field is exposed to. Used by preSeqFunc to provide parent context to
/// createAcnChild.
let collectDeferredDetIdsFromAst (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (seq: Asn1AcnAst.Sequence) : Set<ReferenceToType> =
    if not r.args.acnDeferred then Set.empty
    else
        seq.children
        |> List.choose (fun c -> match c with Asn1AcnAst.AcnChild ac when AcnExternalField.isDeferredField r deps ac.id -> Some ac.id | _ -> None)
        |> Set.ofList

/// Whether a child reference type of the SEQUENCE takes ACN arguments. A SEQUENCE
/// OF child passes the arguments of its element type (the element encoder patches
/// them, once per element), so look through SEQUENCE OF, nested ones included.
let private childrenPassArguments (children: SeqChildInfo list) : bool =
    let rec passesArguments (kind: DAst.Asn1TypeKind) =
        match kind with
        | DAst.ReferenceType rt -> not rt.baseInfo.acnArguments.IsEmpty
        | DAst.SequenceOf so -> passesArguments so.childType.Kind
        | _ -> false
    children |> List.exists (fun c ->
        match c with
        | DAst.Asn1Child ac -> passesArguments ac.Type.Kind
        | DAst.AcnChild _ -> false)


// ---------------------------------------------------------------------------
//  Deferred SEQUENCE function
// ---------------------------------------------------------------------------

/// Coverage step 13c: the consumers of a field that patch it on every path of the SEQUENCE t, i.e. whenever the
/// encoding of t's body succeeds; None when no such set exists. The node whose encoding patches (the dependent, or for
/// a presence flag its parent SEQUENCE) must be reached from t through mandatory SEQUENCE components (references
/// included; no OPTIONAL component or SEQUENCE OF element on the way), or through a CHOICE whose every alternative
/// (ALWAYS ABSENT ones included, conservatively) reaches a consumer by the same rule (step 14e, E2:
/// 15-PUS-ParameterPassing/004, a CHOICE of CONTAINING alternatives each sizing the field). Then the fallback PatchDet
/// of the field at the end of t can never run.
let private consumersOnEveryPath (t: Asn1AcnAst.Asn1Type) (consumers: Asn1AcnAst.AcnDependency list) : Asn1AcnAst.AcnDependency list option =
    let parentPath = t.id.ToScopeNodeList
    let relativePatchingNode (dep: Asn1AcnAst.AcnDependency) =
        let depPath = dep.asn1Type.ToScopeNodeList
        let patchingNode =
            match dep.dependencyKind with
            | AcnDepPresenceBool -> List.take (depPath.Length - 1) depPath
            | _ -> depPath
        if isScopePrefix parentPath patchingNode then Some (List.skip parentPath.Length patchingNode, dep) else None
    let rec cover (kind: Asn1AcnAst.Asn1TypeKind) (cands: (ScopeNode list * Asn1AcnAst.AcnDependency) list) =
        match cands |> List.tryFind (fun (rel, _) -> rel.IsEmpty) with
        | Some (_, dep) -> Some [dep]
        | None ->
            let below (step: ScopeNode -> string option) (name: string) =
                cands |> List.choose (fun (rel, dep) ->
                    match rel with
                    | node :: rest when step node = Some name -> Some (rest, dep)
                    | _ -> None)
            match kind with
            | Asn1AcnAst.ReferenceType rt -> cover rt.resolvedType.Kind cands
            | Asn1AcnAst.Sequence sq ->
                sq.children |> List.tryPick (fun c ->
                    match c with
                    | Asn1AcnAst.Asn1Child ch ->
                        match ch.Optionality with
                        | None
                        | Some Asn1AcnAst.AlwaysPresent ->
                            match below (function SEQ_CHILD (n, _) -> Some n | _ -> None) ch.Name.Value with
                            | [] -> None
                            | sub -> cover ch.Type.Kind sub
                        | Some Asn1AcnAst.AlwaysAbsent
                        | Some (Asn1AcnAst.Optional _) -> None
                    | Asn1AcnAst.AcnChild _ -> None)
            | Asn1AcnAst.Choice ch ->
                let perAlternative =
                    ch.children |> List.map (fun alt ->
                        match below (function CH_CHILD (n, _, _) -> Some n | _ -> None) alt.Name.Value with
                        | [] -> None
                        | sub -> cover alt.Type.Kind sub)
                match perAlternative with
                | [] -> None
                | _ when perAlternative |> List.forall Option.isSome -> Some (perAlternative |> List.choose id |> List.concat)
                | _ -> None
            | _ -> None
    cover t.Kind (consumers |> List.choose relativePatchingNode)

/// Coverage step 14e (E6 b): the deferred ACN fields of the mandatory SEQUENCE children (followed through references
/// without CONTAINING, at any depth) must also get a consistent value from an automatic test value of the enclosing
/// SEQUENCE. Such a field can be consumed by the enclosing SEQUENCE (`x [present-when b.more]`, `raw [size header.len]`),
/// whose own ACN children do not include it, so without this an inconsistent variant (x present, y absent) looked valid
/// and 14d's test_case_inconsistent_* never tested it. Not through OPTIONAL, CHOICE or SEQUENCE OF children: their part of
/// the test value may be absent or ambiguous (several elements).
let rec private nestedDeferredFieldsValid (children: SeqChildInfo list) (atc: AutomaticTestCase) : bool =
    children |> List.forall (fun c ->
        match c with
        | AcnChild _ -> true
        | Asn1Child ch ->
            match ch.Optionality with
            | Some _ -> true
            | None   -> nestedTypeFieldsValid ch.Type atc)

and private nestedTypeFieldsValid (t: Asn1Type) (atc: AutomaticTestCase) : bool =
    match t.Kind with
    | Sequence sq ->
        let ownFields =
            sq.children |> List.forall (fun c ->
                match c with
                | AcnChild ac ->
                    match ac.deferredTestCaseFnc with
                    | Some testCaseFnc -> (testCaseFnc atc).IsSome
                    | None             -> true
                | Asn1Child _ -> true)
        ownFields && nestedDeferredFieldsValid sq.children atc
    | ReferenceType rf ->
        match rf.baseInfo.encodingOptions with
        | Some _ -> true    // a CONTAINING region: its fields are its own
        | None   -> nestedTypeFieldsValid rf.resolvedType atc
    | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
    | ObjectIdentifier _ | SequenceOf _ | Choice _ | TimeType _ -> true

/// The ACN fields that a referenced child of the SEQUENCE parentPath exposes and a sibling consumes (patched in the
/// epilogue of this SEQUENCE): the child's boundary path, the field and the child's parameter that stands for it.
let private producerLinksOf (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (parentPath: ScopeNode list) =
    deps.acnDependencies
    |> List.choose (fun dep ->
        match dep.dependencyKind, dep.determinant with
        | AcnDepRefTypeArgument parameter, AcnChildDeterminant determinant ->
            let boundaryPath = dep.asn1Type.ToScopeNodeList
            if boundaryPath.Length = parentPath.Length + 1
               && List.isPrefixOf parentPath boundaryPath then
                Some (boundaryPath, determinant, parameter)
            else None
        | _ -> None)
    |> List.distinctBy (fun (_, determinant, _) -> determinant.id)

/// The consumers of a field exposed by the child at boundaryPath that are not inside the child.
let private producerConsumersOf (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (parentPath: ScopeNode list) (boundaryPath: ScopeNode list) (parameter: AcnParameter) =
    deps.acnDependencies |> List.filter (fun dep ->
        dep.determinant.id = parameter.id
        && List.isPrefixOf parentPath dep.asn1Type.ToScopeNodeList
        && not (List.isPrefixOf boundaryPath dep.asn1Type.ToScopeNodeList)
        && (match dep.dependencyKind with AcnDepRefTypeArgument _ -> false | _ -> true))

/// Issue 309: for each ACN field (determinantIdentity), the paths of its dependencies — its consumers and the
/// RefTypeArgument links passing it on — and its rank: the position in the dependency list of the RefTypeArgument link
/// that passes the field itself (master's producerLinksOf order, so the patches of the fields it linked keep their
/// order), else of its first dependency. Built once per dependency list (createDeferredSequenceFunction asks it for
/// every SEQUENCE of both codecs).
let private fieldDependencyPathsCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AcnInsertedFieldDependencies, Map<ReferenceToType, int * ScopeNode list list>>()

let private fieldDependencyPaths (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) : Map<ReferenceToType, int * ScopeNode list list> =
    fieldDependencyPathsCache.GetValue(deps, fun deps ->
        let indexed = deps.acnDependencies |> List.indexed
        indexed
        |> List.groupBy (fun (_, d) -> AcnExternalField.determinantIdentity r deps d.determinant)
        |> List.map (fun (fieldId, ds) ->
            let linkRank =
                ds |> List.tryPick (fun (i, d) ->
                    match d.dependencyKind, d.determinant with
                    | AcnDepRefTypeArgument _, AcnChildDeterminant ac when ac.id = fieldId -> Some i
                    | _ -> None)
            let rank = linkRank |> Option.defaultValue (fst (List.head ds))
            fieldId, (rank, ds |> List.map (fun (_, d) -> d.asn1Type.ToScopeNodeList)))
        |> Map.ofList)

/// Issue 309: the ACN field (as an AcnChild of the merged AST, with its usage id) at the path fieldId, found by
/// walking the type assignment through SEQUENCE components (references by their actual type). A dependency whose
/// determinant is the field itself is preferred (exact record); the walk covers a field that no dependency names
/// directly (every consumer reads it through a producer parameter).
let private exposedFieldChild (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (fieldId: ReferenceToType) : Asn1AcnAst.AcnChild =
    AcnExternalField.acnFieldOfIdentity r deps fieldId

/// Issue 309: the exposed fields by patch scope, built once per dependency list (review: per SEQUENCE the scan and sort
/// of every field was quadratic in SEQUENCEs × fields). For each field some parameter stands for
/// (AbsentHolder.fieldParams) and each reference boundary B enclosing it (the site of one of those parameters): S = the
/// longest common prefix of B and every dependency path of the field outside B (consumers, onward RefTypeArgument
/// links); kept when B is the outermost such boundary strictly below S, i.e. the producer as seen from S. Map S →
/// (rank, producer boundary, field id, producer parameter id), in rank order (fieldDependencyPaths).
let private exposedByScopeCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AcnInsertedFieldDependencies, Map<ScopeNode list, (int * ScopeNode list * ReferenceToType * ReferenceToType) list>>()

let private exposedByScope (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) =
    exposedByScopeCache.GetValue(deps, fun deps ->
        let commonPrefix (a: ScopeNode list) (b: ScopeNode list) =
            List.zip (List.truncate b.Length a) (List.truncate a.Length b) |> List.takeWhile (fun (x, y) -> x = y) |> List.map fst
        let dependencyPaths = fieldDependencyPaths r deps
        AbsentHolder.fieldParams r deps |> Map.toList |> List.collect (fun (fieldId, prmIds) ->
            let fieldPath = fieldId.ToScopeNodeList
            let rank, paths = dependencyPaths.TryFind fieldId |> Option.defaultValue (System.Int32.MaxValue, [])
            let boundaries =
                prmIds
                |> List.map (fun prmId -> prmId.ToScopeNodeList |> List.take (prmId.ToScopeNodeList.Length - 1), prmId)
                |> List.filter (fun (b, _) -> b.Length < fieldPath.Length && isScopePrefix b fieldPath)
            boundaries |> List.choose (fun (boundaryPath, prmId) ->
                let scope =
                    boundaryPath :: (paths |> List.filter (fun path -> not (isScopePrefix boundaryPath path)))
                    |> List.reduce commonPrefix
                let outermostBelow =
                    boundaries
                    |> List.filter (fun (b, _) -> b.Length > scope.Length && isScopePrefix scope b)
                    |> List.sortBy (fun (b, _) -> b.Length)
                    |> List.tryHead
                match outermostBelow with
                | Some (b, _) when b = boundaryPath -> Some (scope, (rank, boundaryPath, fieldId, prmId))
                | Some _ | None -> None))
        |> List.groupBy fst
        |> List.map (fun (scope, xs) -> scope, (xs |> List.map snd |> List.sortBy (fun (rank, _, _, _) -> rank)))
        |> Map.ofList)

/// Issue 309 (round 3): who patches a consumer of a field exposed upward by a referenced component (B = the outermost
/// reference boundary enclosing the field, "site" = a parameter's reference site):
/// - CalleePatched: it reads a parameter whose site encloses it (a reference the field is passed to: the callee's
///   PatchDet calls, appendPatchDetCalls);
/// - EpiloguePatched: it reads B's parameter and lies outside B (the epilogue of the patch scope, exposedHere);
/// - (no state) a consumer that no generated code would patch — the field itself read inside B (the producer's own
///   function, which holds the field in a formal: Issue 335) or a parameter of another site under B (an intermediate
///   function, Issue 325) — was the Orphan state of Issue 309, which kept master's code: a build error, or in C a decoder
///   that tests the AcnInsertedFieldRef pointer (wrong values). Since Issue 398 closure conversion
///   (AcnClosureConversion.applyDepRewrites) rewrites every consumer inside a producer boundary of its field to the
///   innermost such boundary's parameter, whose site encloses it (CalleePatched), so the classifier raises a
///   BugErrorException for such a consumer instead of falling back.
/// - KeepMaster (cut round): a consumer whose new patch the branch cannot emit right; its field keeps master's code: AliasedBinding (the field bound to two formals of one callee, `recip <head.p, head.p>`: the callee
///   emits one patch per formal, FieldBinding.AliasedField), UnsupportedKind (an epilogue consumer of a dependency kind
///   computePatchDetValueExpr has no patch for: a CONTAINING size), InsideSequenceOf (an epilogue consumer inside
///   SEQUENCE OF elements: one patch above the loop, also for an empty list), ChoiceSelection (an epilogue consumer
///   patched through a case on a CHOICE kind: the Ada case expression has a redundant `when others` outside the
///   suppressed regions, Issue 329).
type ExposedFieldConsumer =
    | CalleePatched
    | EpiloguePatched
    | KeepMaster of KeepMasterReason
and KeepMasterReason =
    | AliasedBinding
    | UnsupportedKind
    | InsideSequenceOf
    | ChoiceSelection

let private exposedConsumerStatesCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AcnInsertedFieldDependencies, Map<ReferenceToType, (Asn1AcnAst.AcnDependency * ExposedFieldConsumer) list>>()

/// Issue 309 (round 3): every consumer (AcnExternalField.consumersOfField: by field identity, RefTypeArgument links
/// excluded) of every field exposed upward, classified once per dependency list; a consumer of no known kind stops the
/// compiler (a new shape must get a state before the epilogue or the fallback may rely on it). Public for the cycle's
/// totality scan (an F# script over corpus / PUS-C / generator units).
let exposedConsumerStates (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) : Map<ReferenceToType, (Asn1AcnAst.AcnDependency * ExposedFieldConsumer) list> =
    exposedConsumerStatesCache.GetValue(deps, fun deps ->
        AbsentHolder.fieldParams r deps |> Map.toList |> List.choose (fun (fieldId, prmIds) ->
            let fieldPath = fieldId.ToScopeNodeList
            let boundaries =
                prmIds
                |> List.map (fun prmId -> prmId.ToScopeNodeList |> List.take (prmId.ToScopeNodeList.Length - 1))
                |> List.filter (fun b -> b.Length < fieldPath.Length && isScopePrefix b fieldPath)
            match boundaries with
            | [] -> None    // not exposed: a field of the function passed to references (CalleePatched / local patches)
            | _ ->
                let outer = boundaries |> List.minBy (fun b -> b.Length)
                // two or more parameters of one reference site stand for the field (an aliased binding)
                let aliasedSites =
                    prmIds
                    |> List.groupBy (fun prmId -> prmId.ToScopeNodeList |> List.take (prmId.ToScopeNodeList.Length - 1))
                    |> List.choose (fun (site, xs) -> match xs with _ :: _ :: _ -> Some site | [] | [_] -> None)
                let commonLength (a: ScopeNode list) (b: ScopeNode list) = Seq.zip a b |> Seq.takeWhile (fun (x, y) -> x = y) |> Seq.length
                // the epilogue's patch of a consumer of this kind: by value (Some false), by a case on a CHOICE kind
                // (Some true), none (computePatchDetValueExpr has no patch for it)
                let epilogueCase (kind: Asn1AcnAst.AcnDependencyKind) : bool option =
                    match kind with
                    | Asn1AcnAst.AcnDepSizeDeterminant _
                    | Asn1AcnAst.AcnDepIA5StringSizeDeterminant _
                    | Asn1AcnAst.AcnDepPresenceBool -> Some false
                    | Asn1AcnAst.AcnDepPresence _
                    | Asn1AcnAst.AcnDepPresenceStr _
                    | Asn1AcnAst.AcnDepChoiceDeterminant _ -> Some true
                    | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _
                    | Asn1AcnAst.AcnDepRefTypeArgument _ -> None
                // Issue 306: an IA5String field is no longer kept to master's code (i309 second cut, KeepMaster
                // StringField): its fallback writes the first value of its first consumer (Q2; the fixed-size 7-bit
                // class: spaces, in Ada too)
                let refine (d: Asn1AcnAst.AcnDependency) (st: ExposedFieldConsumer) =
                    let consumerPath = d.asn1Type.ToScopeNodeList
                    match st, d.determinant with
                    | CalleePatched, AcnParameterDeterminant prm
                        when aliasedSites |> List.contains (prm.id.ToScopeNodeList |> List.take (prm.id.ToScopeNodeList.Length - 1)) ->
                        KeepMaster AliasedBinding
                    | EpiloguePatched, _ ->
                        let belowSequenceOf =
                            consumerPath |> List.skip (commonLength fieldPath consumerPath) |> List.exists (function SQF -> true | _ -> false)
                        match epilogueCase d.dependencyKind, belowSequenceOf with
                        | None, _          -> KeepMaster UnsupportedKind
                        | Some _, true     -> KeepMaster InsideSequenceOf
                        | Some true, false -> KeepMaster ChoiceSelection
                        | Some false, false -> EpiloguePatched
                    | (CalleePatched | KeepMaster _), _ -> st
                let classify (d: Asn1AcnAst.AcnDependency) =
                    let consumerPath = d.asn1Type.ToScopeNodeList
                    match d.determinant with
                    | AcnChildDeterminant _ when isScopePrefix outer consumerPath ->
                        raise (BugErrorException (sprintf "Issue 398: the consumer %s of the field %s inside its producer still reads the ACN field, not the producer's parameter (closure conversion missed it)"
                                (d.asn1Type.AcnAbsPath |> String.concat ".") (fieldId.AcnAbsPath |> String.concat ".")))
                    | AcnParameterDeterminant prm ->
                        let site = prm.id.ToScopeNodeList |> List.take (prm.id.ToScopeNodeList.Length - 1)
                        if isScopePrefix site consumerPath then CalleePatched
                        elif isScopePrefix outer consumerPath then
                            raise (BugErrorException (sprintf "Issue 398: the consumer %s of the field %s reads the parameter of %s, a reference site that does not hold it (closure conversion missed the innermost producer)"
                                    (d.asn1Type.AcnAbsPath |> String.concat ".") (fieldId.AcnAbsPath |> String.concat ".") (prm.id.AcnAbsPath |> String.concat ".")))
                        elif site = outer then EpiloguePatched
                        else failwithf "BUG: Issue 309: unclassified consumer %s of the exposed field %s (parameter of %s)"
                                (d.asn1Type.AcnAbsPath |> String.concat ".") (fieldId.AcnAbsPath |> String.concat ".") (prm.id.AcnAbsPath |> String.concat ".")
                    | AcnChildDeterminant _ ->
                        failwithf "BUG: Issue 309: the exposed field %s is read directly by %s outside its producer"
                            (fieldId.AcnAbsPath |> String.concat ".") (d.asn1Type.AcnAbsPath |> String.concat ".")
                Some (fieldId, AcnExternalField.consumersOfField r deps fieldId |> List.map (fun d -> d, refine d (classify d))))
        |> Map.ofList)

/// q/issues.md Issue 306 (i306 r2, review F1): a deferred IA5String field written by class (any class but uPER fixed
/// size with the full alphabet, AcnExternalField.deferredStringBitsField) reserves the common width W of its values; a
/// field exposed upward with a consumer that keeps master's code (KeepMaster) gets
/// no fallback, so with that consumer absent the W zero bits stay on the wire, which a variable-size / null-terminated
/// decoder reads as a shorter value (the stream after it shifts). Such a field is a located error in --acn-v2 (C and
/// Ada, ILangGeneric.deferredStringByClass), before any code is built; the fixed-size 7-bit class keeps master's code.
let checkDeferredStringConsumerStates (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) : unit =
    exposedConsumerStates r deps |> Map.iter (fun fieldId consumers ->
        match AcnExternalField.deferredStringBitsFieldById r lm deps fieldId with
        | None -> ()
        | Some _ ->
            let reasons =
                consumers |> List.choose (fun (d, st) ->
                    let consumer = d.asn1Type.AcnAbsPath |> List.skip 2 |> String.concat "."
                    match st with
                    | CalleePatched | EpiloguePatched -> None
                    | KeepMaster AliasedBinding -> Some (sprintf "it is passed twice to one reference ('%s')" consumer)
                    | KeepMaster UnsupportedKind -> Some (sprintf "'%s' is a consumer kind the enclosing type cannot patch" consumer)
                    | KeepMaster InsideSequenceOf -> Some (sprintf "'%s' lies inside SEQUENCE OF elements" consumer)
                    | KeepMaster ChoiceSelection -> Some (sprintf "'%s' is a CHOICE selected by it outside its type" consumer))
                |> List.distinct
            match reasons with
            | [] -> ()
            | _ ->
                let field = AcnExternalField.acnFieldOfIdentity r deps fieldId
                raise (SemanticError (field.Name.Location,
                        sprintf "--acn-v2: the IA5String determinant '%s' is used outside its type where --acn-v2 cannot write its value when the consumer is absent (%s); only a fixed-size IA5String without FROM, encoded uPER-like, is supported there." field.Name.Value (String.concat "; " reasons))))

/// The children of the SEQUENCE that consume a field of an OPTIONAL producer and are checked against its absence
/// (acn_deferred_det_optional_producer_check): Some child for an OPTIONAL consumer, None for a mandatory one.
let private optionalProducerCheckedConsumers (children: SeqChildInfo list) (consumers: AcnDependency list) : DAst.Asn1Child option list =
    consumers
    |> List.choose (fun dep ->
        children |> List.tryPick (function
            | DAst.Asn1Child child when child.Type.id = dep.asn1Type ->
                match child.Optionality with
                | Some AlwaysAbsent -> None
                | Some (Optional _) -> Some (Some child)
                | _ -> Some None
            | _ -> None))
    |> List.distinctBy (Option.map (fun c -> c.Type.id))

/// Deferred version of createSequenceFunction.
/// Pre-processes the children list: for direct ACN children that are deferred
/// determinants (collectDeferredDetIdsFromAst), replaces their encoding with
/// InitDet into the AcnInsertedFieldRef that holds them and marks them as
/// NullType to bypass _is_initialized checks. The locals passed to child
/// references are declared by the references' callers (buildCallerWrapper).
/// Then delegates to the inline version with the modified children list.
let private createDeferredSequenceFunction
        (r:Asn1AcnAst.AstRoot)
        (deps:Asn1AcnAst.AcnInsertedFieldDependencies)
        (lm:LanguageMacros)
        (codec:CommonTypes.Codec)
        (t:Asn1AcnAst.Asn1Type)
        (o:Asn1AcnAst.Sequence)
        (typeDefinition:TypeDefinitionOrReference)
        (isValidFunc: IsValidFunction option)
        (children:SeqChildInfo list)
        (acnPrms:DastAcnParameter list)
        (us:State) =

    let astRoot = r
    // The deferred determinants, matched by id (q/issues.md Issue 52): the direct
    // ACN children some ACN parameter stands for (collectDeferredDetIdsFromAst).
    // One the function exposes to an enclosing type is held in the formal
    // parameter standing for it (fieldOwnParam, also for a field of an inline
    // child); every other one in a local of this function (deferredDetRefName).
    let isDeferred (detId: ReferenceToType) = AcnExternalField.isDeferredField r deps detId
    let ownParam (detId: ReferenceToType) = AcnExternalField.fieldOwnParam r deps detId
    let hasDeferredChildren =
        children |> List.exists (function DAst.AcnChild ac -> isDeferred ac.id | DAst.Asn1Child _ -> false)

    // The AcnInsertedFieldRef local of a deferred determinant lives in the encoding
    // function of its SEQUENCE, which also holds the inline SEQUENCE children. Its
    // fallback and sibling-consumer patches must run after every reference that
    // takes it as an argument, i.e. at the end of the innermost SEQUENCE holding
    // the determinant and all of them (#421): a determinant of an inline child
    // passed beside it is patched here, not at the end of that child.
    let parentPath = t.id.ToScopeNodeList
    let patchedHere (determinantParent: ScopeNode list) (detId: ReferenceToType) =
        let boundaries = refArgumentBoundaries deps detId
        boundaries |> List.forall (isScopePrefix parentPath)
        && (determinantParent = parentPath
            || not (boundaries |> List.forall (isScopePrefix (List.take (parentPath.Length + 1) determinantParent))))
    // ACN children of the inline SEQUENCE descendants (through SEQUENCE components
    // only: a reference is its own function, which receives the field as a parameter)
    let rec inlineDescendantAcnChildren (seq: Asn1AcnAst.Sequence) : (ScopeNode list * Asn1AcnAst.AcnChild) list =
        seq.children |> List.collect (fun c ->
            match c with
            | Asn1AcnAst.Asn1Child ch ->
                match ch.Type.Kind with
                | Asn1AcnAst.Sequence inner ->
                    let innerPath = ch.Type.id.ToScopeNodeList
                    (inner.children |> List.choose (function Asn1AcnAst.AcnChild ac -> Some (innerPath, ac) | _ -> None))
                    @ inlineDescendantAcnChildren inner
                | _ -> []
            | Asn1AcnAst.AcnChild _ -> [])
    let adoptedDeterminants =
        inlineDescendantAcnChildren o
        |> List.filter (fun (determinantParent, ac) ->
            not (List.isEmpty (refArgumentBoundaries deps ac.id)) && (ownParam ac.id).IsNone && patchedHere determinantParent ac.id)
        |> List.map snd

    // Issue 309: the ACN fields that a referenced descendant exposes upward and this function holds in a local (no
    // formal parameter of this function stands for them, AcnExternalField.fieldParamOfScope), whose fallback and
    // outside-consumer patches belong to this SEQUENCE: the patch scope S = the innermost SEQUENCE holding the producer
    // (the outermost reference boundary below S that encloses the field) and every dependency of the field outside it
    // (consumers, onward RefTypeArgument links). Before, only a producer that is a direct child of the SEQUENCE and
    // passes the field through a RefTypeArgument link got patches (producerLinksOf), and no exposed field ever got a
    // fallback: with every consumer absent, InitDet's zero placeholder stayed on the wire.
    // Each item: the producer's boundary path, the field, the producer parameter standing for it.
    // Issue 309 (cut round): a field with a KeepMaster consumer (one whose new patch cannot be emitted right) keeps
    // master's code: no new consumer patch, no fallback. Classifying here checks every exposed field's consumers (a
    // consumer no function would patch, Issues 335 / 325, is a BUG since Issue 398: exposedConsumerStates).
    let consumerStates = exposedConsumerStates r deps
    let keepsMasterCode (fieldId: ReferenceToType) =
        consumerStates.TryFind fieldId |> Option.defaultValue [] |> List.exists (fun (_, st) ->
            match st with
            | KeepMaster _ -> true    // cut round: KeepMaster fields keep master's code
            | CalleePatched | EpiloguePatched -> false)
    let exposedHere : (int * ScopeNode list * Asn1AcnAst.AcnChild * ReferenceToType) list =
        // a component on the way from this SEQUENCE to the producer is ALWAYS ABSENT: the producer is never called,
        // so this function declares no local for the field (its caller wrapper does) and the stream never holds it;
        // nothing to patch (as master's producer links: `Some AlwaysAbsent -> None`). acn-wire/003 AbsPDU.
        let rec absentOnTheWay (kind: Asn1AcnAst.Asn1TypeKind) (nodes: ScopeNode list) =
            match nodes, kind with
            | (SEQ_CHILD (name, _)) :: rest, Asn1AcnAst.Sequence sq ->
                sq.children |> List.exists (function
                    | Asn1AcnAst.Asn1Child ch when ch.Name.Value = name ->
                        match ch.Optionality with
                        | Some Asn1AcnAst.AlwaysAbsent -> true
                        | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _) | None ->
                            not rest.IsEmpty && absentOnTheWay ch.Type.Kind rest
                    | Asn1AcnAst.Asn1Child _ | Asn1AcnAst.AcnChild _ -> false)
            | (SQF :: rest), Asn1AcnAst.SequenceOf sqf -> absentOnTheWay sqf.child.Kind rest
            | _ -> false
        (exposedByScope r deps).TryFind parentPath |> Option.defaultValue [] |> List.choose (fun (rank, boundaryPath, fieldId, prmId) ->
            match absentOnTheWay t.Kind (List.skip parentPath.Length boundaryPath),
                  AcnExternalField.fieldParamOfScope r deps fieldId t.id, keepsMasterCode fieldId with
            | true, _, _        -> None
            | false, Some _, _  -> None    // a formal of this function stands for the field: an enclosing function owns it
            | false, None, true -> None    // a KeepMaster consumer: master's code (producer links below)
            | false, None, false -> Some (rank, boundaryPath, exposedFieldChild r deps fieldId, prmId))
    let exposedField (acId: ReferenceToType) =
        exposedHere |> List.tryPick (fun (_, _, ac, _) -> if ac.id = acId then Some ac else None)

    // If no deferred determinants, use the inline version as-is
    if not (childrenPassArguments children) && t.acnParameters.IsEmpty && not hasDeferredChildren && adoptedDeterminants.IsEmpty
       && exposedHere.IsEmpty then
        DAstACN.createSequenceFunction_inline r deps lm codec t o typeDefinition isValidFunc children acnPrms None us
    else
        // Consumers of a determinant other than the reference arguments that
        // make it deferred: siblings in this SEQUENCE sized, selected or made
        // present by it.
        let siblingConsumers (detId: ReferenceToType) =
            deps.acnDependencies |> List.filter (fun dep ->
                match dep.determinant, dep.dependencyKind with
                | AcnChildDeterminant d, kind when d.id = detId ->
                    (match kind with AcnDepRefTypeArgument _ -> false | _ -> true)
                | _ -> false)
        let hasSiblingConsumers detId = not (List.isEmpty (siblingConsumers detId))

        // The local deferred determinants whose fallback and sibling-consumer
        // patches this SEQUENCE emits: its own (not formal parameters, not
        // passed beside it) and the adopted ones of its inline children.
        let localPatchedFields : Asn1AcnAst.AcnChild list =
            (children |> List.choose (fun child ->
                match child with
                | DAst.AcnChild ac when isDeferred ac.id
                                     && (ownParam ac.id).IsNone
                                     && patchedHere parentPath ac.id ->
                    Some ac.toAsn1AcnAst
                | _ -> None))
            @ adoptedDeterminants
        let localPatchedDets : (ReferenceToType * Asn1AcnAst.AcnInsertedType) list =
            localPatchedFields |> List.map (fun ac -> (ac.id, ac.Type))
        let localPatchedField (acId: ReferenceToType) = localPatchedFields |> List.tryFind (fun ac -> ac.id = acId)

        // Modify direct ACN children that are deferred determinants
        let modifiedChildren =
            children |> List.map (fun child ->
                match child with
                | DAst.AcnChild ac when isDeferred ac.id ->
                    let detFuncs = lm.lg.getDeferredDetFunctions ac.Type
                    match detFuncs with
                    | Some (initFuncName, _patchFuncName, nBitsOpt, _uperMinOffset) ->
                        // Replace encoding with InitDet, keep original decode:
                        // - Encode: emits Acn_InitDet_XXX call
                        // - Decode: keeps original funcBody but redirects target
                        //   to det->value (so decode writes into the struct's
                        //   value field, not into a nonexistent local variable)
                        // - funcUpdateStatement = None (value patched by consumer)
                        // - Type = AcnNullType (bypasses _is_initialized check)
                        // A field exposed to an enclosing type is held in the formal
                        // AcnInsertedFieldRef* standing for it; any other one in the
                        // local named after it (matches buildCallerWrapper).
                        let isOwnParam, detVarName =
                            match ownParam ac.id with
                            | Some prmId -> true, DAstACN.getAcnDeterminantName prmId
                            | None       -> false, deferredDetRefName r lm ac.id
                        let originalFuncBody = ac.funcBody
                        // Determinant ICD comment(s) ("size determinant for ...",
                        // "reference determinant for ...") normally reach the row via
                        // funcUpdateStatement.icdComments, but a deferred child carries
                        // no funcUpdateStatement (its value is patched later).
                        // Recompute them here from the dependency list — the same
                        // comment text the legacy inline path uses — and graft them
                        // onto the borrowed icd row so the --acn-v2 ICD matches legacy
                        // (roadmap B8).  ICD-only; no codegen effect.
                        //
                        // Closure conversion may have rewritten a CONTAINING
                        // external-field size determinant (legacy: a direct
                        // AcnDepSizeDeterminant_bit_oct_str_contain) into a
                        // RefTypeArgument pointing at a synthesized size parameter.
                        // Follow that one hop back so the comment reads "size
                        // determinant for <payload>" exactly like legacy, while
                        // leaving genuine reference determinants (arguments the user
                        // wrote for real ACN parameters, e.g. buffer-len) as
                        // "reference determinant for ...".
                        let commentFor (d: AcnDependency) =
                            match d.dependencyKind with
                            | AcnDepRefTypeArgument prm ->
                                let containingSizeDep =
                                    deps.acnDependencies |> List.tryFind (fun d2 ->
                                        d2.determinant.id = prm.id &&
                                        (match d2.dependencyKind with AcnDepSizeDeterminant_bit_oct_str_contain _ -> true | _ -> false))
                                match containingSizeDep with
                                | Some d2 -> AcnDependencies.icdCommentsForDependency d2
                                | None    -> AcnDependencies.icdCommentsForDependency d
                            | _ -> AcnDependencies.icdCommentsForDependency d
                        let detComments =
                            deps.acnDependencies
                            |> List.filter (fun d -> d.determinant.id = ac.id)
                            |> List.collect commentFor
                        let deferredFuncBody : CommonTypes.Codec -> ((AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) -> NestingScope -> CodegenScope -> string -> (AcnFuncBodyResult option) =
                            fun innerCodec acnArgs nestingScope p bsPos ->
                                match innerCodec with
                                | CommonTypes.Codec.Encode ->
                                    // "value" variant: det is a local variable → pass &name
                                    // "ptr" variant: det is a formal parameter → pass name as-is
                                    let initCode =
                                        // q/issues.md Issue 306: a string field written by class reserves the common
                                        // width of its values' encodings
                                        let nBitsOpt =
                                            match AcnExternalField.deferredStringBitsFieldById r lm deps ac.id with
                                            | Some f -> Some (System.Numerics.BigInteger f.widthBits)
                                            | None   -> nBitsOpt
                                        match nBitsOpt with
                                        | Some nBits ->
                                            if isOwnParam then
                                                lm.acn.acn_deferred_det_init_ptr_with_size initFuncName nBits detVarName innerCodec
                                            else
                                                lm.acn.acn_deferred_det_init_value_with_size initFuncName nBits detVarName innerCodec
                                        | None ->
                                            if isOwnParam then
                                                lm.acn.acn_deferred_det_init_ptr initFuncName detVarName innerCodec
                                            else
                                                lm.acn.acn_deferred_det_init_value initFuncName detVarName innerCodec
                                    // Borrow the original encode body's icd
                                    // entry so the determinant still shows up
                                    // as a row in the parent SEQUENCE's ICD —
                                    // the wire format is unchanged (still N
                                    // bits at the same position), only the
                                    // computation timing differs (InitDet
                                    // reserves, PatchDet fills in later).
                                    // The second funcBody evaluation exists solely to
                                    // harvest the icd row; skip it entirely when the ICD
                                    // is not requested (roadmap B8 perf note).
                                    let originalIcd =
                                        match r.args.generateAcnIcd with
                                        | false -> None
                                        | true  ->
                                            originalFuncBody innerCodec acnArgs nestingScope p bsPos
                                            |> Option.bind (fun rr -> rr.icdResult)
                                            |> Option.map (fun aux ->
                                                match detComments with
                                                | [] -> aux
                                                | _  -> { aux with rowsFunc = fun n pres extra -> aux.rowsFunc n pres (extra @ detComments) })
                                    // q/issues.md Issue 475: the patches of a mapped field check its value and fail with the
                                    // field's ACN encode error code (mappedPatchGuard): declared here, with the field (a
                                    // specialised function declares it before the functions of its children that patch the
                                    // field, emitSpecializedFunctionDecl)
                                    let mappedErrCodes =
                                        match mappedPatchGuard r lm us.acnMappedFieldEncodeErrCodes (Some ac.toAsn1AcnAst) 0I PatchValueOfFieldSign "" with
                                        | None   -> []
                                        | Some _ ->
                                            originalFuncBody innerCodec acnArgs nestingScope p bsPos
                                            |> Option.map (fun rr -> rr.errCodes) |> Option.defaultValue []
                                    let initResult = {
                                        AcnFuncBodyResult.funcBody = initCode
                                        errCodes = mappedErrCodes
                                        localVariables =
                                            if isOwnParam then []
                                            else [GenericLocalVariable { name = detVarName; varType = lm.acn.acn_deferred_det_type_name(); arrSize = None; isStatic = false; initExp = Some (lm.acn.acn_deferred_det_init_expr()) }]
                                        bValIsUnReferenced = false
                                        bBsIsUnReferenced = false
                                        resultExpr = None
                                        auxiliaries = []
                                        icdResult = originalIcd
                                        // the mapping-function encode of the field, called by the patches of this SEQUENCE (Issue 59)
                                        userDefinedFunctions = patchDetMappingDeclarations r lm (Some ac.toAsn1AcnAst)
                                        // coverage step 14b: InitDet reserves the bits, it writes no ret / result
                                        encOutcome = lm.lg.encodeTemplateOutcome EncRtlWritesOnly
                                    }
                                    // q/issues.md Issue 302: the field's align-to-next runs before InitDet, as in the
                                    // decoder (originalFuncBody keeps the wrapper of DAstConstruction.createAcnChild) and
                                    // in legacy, so InitDet reserves (and every PatchDet later writes) the aligned
                                    // position. Read the alignment from the field's own type (ac.Type), never from the
                                    // dummy child below (acnAlignment = None). The alignment writes no ret / result, so
                                    // encOutcome and errCodes stay. Its padding ICD row is already in originalIcd
                                    // (borrowed from the aligned original body): keep originalIcd, not the wrapper's.
                                    let initOnly : AcnAlignment.FuncBodyStateless = fun _ _ _ _ _ -> Some initResult
                                    DAstACN.handleAlignmentForAcnTypes r lm ac.Type.acnAlignment initOnly innerCodec acnArgs nestingScope p bsPos
                                    |> Option.map (fun aligned -> { aligned with icdResult = originalIcd })
                                | CommonTypes.Codec.Decode ->
                                    // Keep original decode funcBody but redirect
                                    // the target to det->value.  The original
                                    // funcBody generates e.g.
                                    //   Acn_Dec_Int_...(pBitStrm, &(<childP>))
                                    // By changing childP's accessPath to "det->value",
                                    // the decode writes into the struct's value field:
                                    //   Acn_Dec_Int_...(pBitStrm, &(det->value))
                                    //
                                    // For AcnInteger with fat types (asn1SccUint/asn1SccSint)
                                    // this works directly.  Slim types (uint8_t, uint16_t, etc.)
                                    // need temp_copy because the decode function suffix
                                    // selects a variant expecting the slim pointer type.
                                    // For AcnBoolean and AcnReferenceToEnumerated, the
                                    // funcBody generates intermediate variables with names
                                    // derived from the target path.  A path containing
                                    // "->" or "." corrupts those variable names, so we
                                    // decode to a clean temp variable and copy afterward.
                                    // A determinant that siblings of this SEQUENCE
                                    // also consume (e.g. the size of a direct
                                    // OCTET STRING child) must stay readable under
                                    // the name those siblings' decoders use,
                                    // ac.c_name: decode into that variable and copy
                                    // it to det.value (temp_copy).
                                    let redirectKind =
                                        match ac.Type with
                                        | _ when not isOwnParam && hasSiblingConsumers ac.id -> "temp_copy"
                                        | Asn1AcnAst.AcnInsertedType.AcnInteger ai ->
                                            let intClass = Asn1AcnAstUtilFunctions.getAcnIntegerClass r.args ai
                                            match intClass with
                                            | Asn1AcnAst.ASN1SCC_UInt _
                                            | Asn1AcnAst.ASN1SCC_UInt64 _ -> "direct_value"
                                            // signed: the value field is unsigned (det.value is asn1SccUint /
                                            // Asn1UInt), so decode to a signed temp and copy its bits
                                            | _ -> "temp_copy"
                                        | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String _ -> "direct_str_value"
                                        | _ -> "temp_copy"
                                    // the AST root's arguments, for the integer class of the determinant
                                    // below (r is shadowed by the function body result there)
                                    let astArgs = r.args
                                    // q/issues.md Issue 107: a dependent that reads this field through a ref while
                                    // the component holding it may be absent tests the ref's in_stream (AbsentHolder,
                                    // the same list decides the guards): set it where the field is read
                                    let markInStream (body: string) =
                                        match lm.lg.deferredRefTracksStream && (AbsentHolder.fieldsReadThroughRef astRoot deps (fun ft -> (lm.lg.getDeferredDetFunctions ft).IsSome)).Contains ac.id with
                                        | false -> body
                                        | true  ->
                                            let inStream =
                                                if isOwnParam then lm.acn.acn_deferred_det_in_stream_ptr detVarName
                                                else lm.acn.acn_deferred_det_in_stream_value detVarName
                                            let fieldText = (ac.id.AcnAbsPath |> List.skip 2 |> String.concat ".").Replace("#", "elm")
                                            lm.acn.acn_deferred_det_mark_in_stream inStream fieldText + "\n" + body
                                    match redirectKind with
                                    | "direct_value" ->
                                        let valueTarget =
                                            if isOwnParam then lm.acn.acn_deferred_det_access_ptr detVarName
                                            else lm.acn.acn_deferred_det_access_value detVarName
                                        let modifiedP = {p with accessPath = p.accessPath.localAtSameLevel valueTarget ByValue}
                                        let result = originalFuncBody innerCodec acnArgs nestingScope modifiedP bsPos
                                        match result with
                                        | Some r ->
                                            let extraLvars =
                                                if isOwnParam then []
                                                else [GenericLocalVariable { name = detVarName; varType = lm.acn.acn_deferred_det_type_name(); arrSize = None; isStatic = false; initExp = Some (lm.acn.acn_deferred_det_init_expr()) }]
                                            Some { r with funcBody = markInStream r.funcBody; localVariables = extraLvars @ r.localVariables }
                                        | None -> None
                                    | "direct_str_value" ->
                                        // IA5String: decode directly into det.str_value / det->str_value
                                        // q/issues.md Issue 324: the member holds deferredStringDeterminantMaxChars
                                        // characters + NUL; AcnExternalField.checkDeferredStringDeterminantSizes
                                        // rejects longer fields before code is built (DoWork), so this never fires
                                        match ac.Type with
                                        | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String s when s.str.maxSize.acn > AcnExternalField.deferredStringDeterminantMaxChars ->
                                            raise (BugErrorException (sprintf "deferred IA5String determinant %s of up to %O characters reached the decoder into the AcnInsertedFieldRef string member" ac.Name.Value s.str.maxSize.acn))
                                        | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String _ | Asn1AcnAst.AcnInsertedType.AcnInteger _
                                        | Asn1AcnAst.AcnInsertedType.AcnBoolean _ | Asn1AcnAst.AcnInsertedType.AcnNullType _
                                        | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated _ -> ()
                                        let strTarget =
                                            if isOwnParam then lm.acn.acn_deferred_det_access_str_ptr detVarName
                                            else lm.acn.acn_deferred_det_access_str_value detVarName
                                        // q/issues.md Issue 306: the Ada ASCII decoders take their maximum from the
                                        // length of the target (the fixed-size one reads 'Length - 1 characters; the
                                        // internal-length and null-terminated ones require stream room for 'Length - 1
                                        // characters in their Pre); the member holds 256: pass the field's characters
                                        // + 1 (as AcnStrings ppSub for a subtype on a wider typedef; C prints the member)
                                        let strTarget =
                                            match ac.Type with
                                            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String s ->
                                                match s.str.acnEncodingClass with
                                                | Asn1AcnAst.Acn_Enc_String_uPER_Ascii _ when s.str.maxSize.uper = s.str.minSize.uper ->
                                                    lm.acn.Acn_String_Ascii_FixSize_prefix strTarget s.str.maxSize.uper
                                                | Asn1AcnAst.Acn_Enc_String_uPER_Ascii _
                                                | Asn1AcnAst.Acn_Enc_String_Ascii_Null_Terminated _ ->
                                                    lm.acn.Acn_String_Ascii_FixSize_prefix strTarget s.str.maxSize.acn
                                                | Asn1AcnAst.Acn_Enc_String_uPER _
                                                | Asn1AcnAst.Acn_Enc_String_Ascii_External_Field_Determinant _
                                                | Asn1AcnAst.Acn_Enc_String_CharIndex_External_Field_Determinant _
                                                | Asn1AcnAst.Acn_Enc_String_Ascii_Deduced _ -> strTarget
                                            | Asn1AcnAst.AcnInsertedType.AcnInteger _ | Asn1AcnAst.AcnInsertedType.AcnBoolean _
                                            | Asn1AcnAst.AcnInsertedType.AcnNullType _ | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated _ -> strTarget
                                        // q/issues.md Issue 306: a character array (C `char str_value[256]`), as the
                                        // field's local in AcnSequence: its address is its name (C getPointer)
                                        let modifiedP = {p with accessPath = p.accessPath.localAtSameLevel strTarget ArrayElem}
                                        let result = originalFuncBody innerCodec acnArgs nestingScope modifiedP bsPos
                                        match result with
                                        | Some r ->
                                            let extraLvars =
                                                if isOwnParam then []
                                                else [GenericLocalVariable { name = detVarName; varType = lm.acn.acn_deferred_det_type_name(); arrSize = None; isStatic = false; initExp = Some (lm.acn.acn_deferred_det_init_expr()) }]
                                            Some { r with funcBody = markInStream r.funcBody; localVariables = extraLvars @ r.localVariables }
                                        | None -> None
                                    | _ ->
                                        // Decode to a clean temp variable, then copy to det.value
                                        let tmpName =
                                            if not isOwnParam && hasSiblingConsumers ac.id then ac.c_name
                                            else ac.c_name + "_tmp"
                                        let tmpVarDecl =
                                            match ac.Type with
                                            | Asn1AcnAst.AcnInsertedType.AcnBoolean _ ->
                                                // Boolean tmp var: emits "flag" in C, "Boolean" in Ada.
                                                // FlagLocalVariable emits adaasn1rtl.BIT (modular type)
                                                // which is wrong here — UPER_Dec_boolean expects
                                                // Asn1Boolean.  BooleanLocalVariable maps to flag/Boolean
                                                // which both decoders accept.
                                                BooleanLocalVariable (tmpName, None)
                                            | _ ->
                                                // q/issues.md Issue 106: a dependent may read this local while the component
                                                // holding the field is absent (its guard makes the read exact): initial value
                                                // for gnatprove flow (AcnSequence does the same for the other fields; a
                                                // BOOLEAN read by a present-when is set at the start of the enclosing SEQUENCE)
                                                let initExp =
                                                    match lm.lg.decodeFailsWhenHolderAbsent && (AbsentHolder.fieldsReadWhenHolderAbsent astRoot deps).Contains ac.id with
                                                    | true  -> Some (AcnHelpers.decodeLocalInitExpr lm ac)
                                                    | false -> None
                                                GenericLocalVariable { name = tmpName; varType = ac.typeDefinitionBodyWithinSeq; arrSize = None; isStatic = false; initExp = initExp }
                                        let modifiedP = {p with accessPath = p.accessPath.localAtSameLevel tmpName ByValue}
                                        let result = originalFuncBody innerCodec acnArgs nestingScope modifiedP bsPos
                                        match result with
                                        | Some r ->
                                            let detAccess =
                                                if isOwnParam then lm.acn.acn_deferred_det_access_ptr detVarName
                                                else lm.acn.acn_deferred_det_access_value detVarName
                                            // coverage step 14c2b: after a read that cannot fail the copy needs no check
                                            // (DecodeOutcome.acnInsertedFieldPart; Ada). Cycle 15q (C): a one-item
                                            // ENUMERATED field is assigned, not read (acnInsertedFieldOneValue, C only:
                                            // decodeOneValueWithoutRead), when the text of its part agrees (a word /
                                            // dword alignment in it can fail, Issue 301: the check stays then)
                                            let readCannotFail =
                                                match fst (DecodeOutcome.acnInsertedFieldPart astRoot lm ac.Type) with
                                                | AlwaysSucceeds _ -> true
                                                | MayFail          ->
                                                    DecodeOutcome.acnInsertedFieldOneValue astRoot lm ac.Type &&
                                                        DAstUtilFunctions.decoderBodyCannotFail lm r.funcBody
                                            let assignStmt =
                                                match ac.Type with
                                                | Asn1AcnAst.AcnInsertedType.AcnBoolean _ ->
                                                    lm.acn.acn_deferred_det_copy_bool_tmp detAccess tmpName readCannotFail CommonTypes.Codec.Decode
                                                // q/issues.md Issue 460 (cycle ad1): the representation value is the ref's value
                                                // only when a negative number's literal is the number (acnDetNegativeLiteral; Ada: it is
                                                // Asn1UInt'Last - k, Asn1UInt (Enum_Rep) raised Constraint_Error)
                                                | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm
                                                        when enm.enumerated.items |> List.forall (fun itm ->
                                                                itm.acnEncodeValue = itm.definitionValue &&
                                                                (match lm.lg.acnDetNegativeLiteral with
                                                                 | DetNegativeAsNumber          -> true
                                                                 | DetNegativeAsUnsignedValue   -> itm.acnEncodeValue >= 0I)) ->
                                                    // For enum tmp, Ada needs <EnumType>'Enum_Rep(tmp).
                                                    // The local var declaration above uses
                                                    // ac.typeDefinitionBodyWithinSeq as the enum type
                                                    // name; reuse it here.
                                                    let enumTypeName = ac.typeDefinitionBodyWithinSeq
                                                    lm.acn.acn_deferred_det_copy_enum_tmp detAccess tmpName enumTypeName readCannotFail CommonTypes.Codec.Decode
                                                | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm when acnEnumEfficient astArgs enm.enumerated ->
                                                    // cycle en2 (Fable review F2): the switch-free decoder of -eee (AcnEnum.createEnumCommon)
                                                    // keeps the number it read and accepted in its integer local (intVal_<tmp>):
                                                    // det.value is that number, no switch over the items back to it
                                                    let intVal = lm.lg.getEnumIntLocalVarName (ToC (modifiedP.accessPath.asIdentifier lm.lg))
                                                    lm.acn.acn_deferred_det_copy_enum_number_tmp detAccess tmpName intVal readCannotFail CommonTypes.Codec.Decode
                                                | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm ->
                                                    // det.value holds what the field writes (its acnEncodeValue, e.g.
                                                    // the item index), which here differs from the enum value: map it.
                                                    let defOrRef = refToEnumerated lm p.modName enm.enumerated
                                                    let cases = enm.enumerated.items |> List.map (fun itm ->
                                                        lm.acn.acn_deferred_det_enum_wire_case (lm.lg.getNamedItemBackendName (Some defOrRef) (enm.enumerated.itemsUnitIn p.modName) itm) detAccess (lm.lg.acnDetValueLiteral DetAssigned itm.acnEncodeValue))
                                                    lm.acn.acn_deferred_det_copy_enum_wire_tmp detAccess tmpName cases readCannotFail CommonTypes.Codec.Decode
                                                | Asn1AcnAst.AcnInsertedType.AcnInteger ai ->
                                                    // det.value is unsigned: a signed determinant is copied with
                                                    // its two's complement bits
                                                    match Asn1AcnAstUtilFunctions.getAcnIntegerClass astArgs ai with
                                                    | Asn1AcnAst.ASN1SCC_Int8 _
                                                    | Asn1AcnAst.ASN1SCC_Int16 _
                                                    | Asn1AcnAst.ASN1SCC_Int32 _
                                                    | Asn1AcnAst.ASN1SCC_Int64 _
                                                    | Asn1AcnAst.ASN1SCC_Int _ ->
                                                        lm.acn.acn_deferred_det_copy_signed_tmp detAccess tmpName readCannotFail CommonTypes.Codec.Decode
                                                    | Asn1AcnAst.ASN1SCC_UInt8 _
                                                    | Asn1AcnAst.ASN1SCC_UInt16 _
                                                    | Asn1AcnAst.ASN1SCC_UInt32 _
                                                    | Asn1AcnAst.ASN1SCC_UInt64 _
                                                    | Asn1AcnAst.ASN1SCC_UInt _ ->
                                                        lm.acn.acn_deferred_det_copy_tmp detAccess tmpName readCannotFail CommonTypes.Codec.Decode
                                                | _ ->
                                                    lm.acn.acn_deferred_det_copy_tmp detAccess tmpName readCannotFail CommonTypes.Codec.Decode
                                            let extraLvars =
                                                [tmpVarDecl] @
                                                (if isOwnParam then []
                                                 else [GenericLocalVariable { name = detVarName; varType = lm.acn.acn_deferred_det_type_name(); arrSize = None; isStatic = false; initExp = Some (lm.acn.acn_deferred_det_init_expr()) }])
                                            Some { r with
                                                        funcBody = markInStream (r.funcBody + "\n" + assignStmt)
                                                        localVariables = extraLvars @ r.localVariables }
                                        | None -> None
                        let dummyNullType = Asn1AcnAst.AcnInsertedType.AcnNullType {
                            Asn1AcnAst.AcnNullType.acnProperties = { NullTypeAcnProperties.encodingPattern = None; savePosition = false }
                            acnAlignment = None
                            acnMaxSizeInBits = ac.Type.acnMaxSizeInBits
                            acnMinSizeInBits = ac.Type.acnMinSizeInBits
                            Location = ac.Name.Location
                            defaultValue = ""
                        }
                        let modifiedAcnChild = {
                            ac with
                                funcBody = deferredFuncBody
                                funcUpdateStatement = None
                                Type = dummyNullType
                        }
                        DAst.AcnChild modifiedAcnChild
                    | None ->
                        match ac.Type with
                        | Asn1AcnAst.AcnInsertedType.AcnBoolean b when b.acnProperties.encodingPattern |> Option.exists (fun pt -> pt.bitValLength > 32) ->
                            // q/issues.md Issue 65: kept as is it would reach its consumers unset (broken code)
                            raise (SemanticError (ac.Name.Location,
                                    sprintf "--acn-v2: the BOOLEAN determinant '%s' has a pattern longer than 32 bits, which a deferred determinant does not support (use a pattern of at most 32 bits)." ac.Name.Value))
                        | _ ->
                            // q/issues.md Issue 469 (cycle if1): kept as it was, the field reached its consumers unset (the
                            // decoder never copied it to the ref, the encoder failed with "uninitialised"):
                            // AcnExternalField.checkDeferredDeterminantEncodings rejects every such field before code is built
                            raise (BugErrorException (sprintf "--acn-v2: the deferred determinant %s has no InitDet / PatchDet" ac.Name.Value))
                | _ -> child)

        // Determinants that live inside a child reference type are declared
        // as AcnInsertedFieldRef locals by the deferred reference's caller
        // funcBody (createDeferredReferenceFunction), via its localVariables
        // result.  Nothing to do here.

        // Patch determinants exposed by a referenced child and consumed by a
        // sibling in this SEQUENCE. The child reserved their wire position;
        // this scope owns both the local AcnInsertedFieldRef and the value that
        // determines it.
        let producerPatchEpilogue =
            match codec with
            | CommonTypes.Codec.Decode -> None
            | CommonTypes.Codec.Encode ->
                let parentPath = t.id.ToScopeNodeList
                // Issue 309: the patches of the exposed fields this SEQUENCE owns (exposedHere); master's producer
                // links (a direct child passing the field by a RefTypeArgument link) are a subset. The epilogue stays
                // present wherever such a link exists, also when it renders nothing: the join after the body then
                // keeps its check (an empty epilogue is a part of unknown outcome), as before.
                match producerLinksOf deps parentPath, exposedHere with
                | [], [] -> None
                | _ ->
                    // the EpiloguePatched consumers of each exposed field of this scope; a KeepMaster field keeps
                    // master's producer link here (a producer child passing the field by a RefTypeArgument link, its
                    // consumers by master's filter), so its code and bytes are master's
                    let epiloguePatched (fieldId: ReferenceToType) (boundaryPath: ScopeNode list) =
                        consumerStates.TryFind fieldId |> Option.defaultValue [] |> List.choose (fun (dep, st) ->
                            match st with
                            | EpiloguePatched ->
                                match List.isPrefixOf parentPath dep.asn1Type.ToScopeNodeList && not (List.isPrefixOf boundaryPath dep.asn1Type.ToScopeNodeList) with
                                | true  -> Some dep
                                | false -> failwithf "BUG: Issue 309: the epilogue consumer %s lies outside the patch scope" (dep.asn1Type.AcnAbsPath |> String.concat ".")
                            | CalleePatched | KeepMaster _ -> None)
                    let rankOf (fieldId: ReferenceToType) =
                        (fieldDependencyPaths r deps).TryFind fieldId |> Option.map fst |> Option.defaultValue System.Int32.MaxValue
                    let items =
                        (exposedHere |> List.map (fun (rank, boundaryPath, determinant, parameter) ->
                            rank, boundaryPath, determinant, parameter, epiloguePatched determinant.id boundaryPath))
                        @ (producerLinksOf deps parentPath |> List.choose (fun (boundaryPath, determinant, parameter) ->
                            match keepsMasterCode determinant.id with
                            | true  -> Some (rankOf determinant.id, boundaryPath, determinant, parameter.id, producerConsumersOf deps parentPath boundaryPath parameter)
                            | false -> None))
                        |> List.sortBy (fun (rank, _, _, _, _) -> rank)
                    // cycle 15t-b2 (Fable C3): whether this epilogue patches nothing (no consumer to patch here): it renders
                    // "" (a part without text, of unknown outcome before 15t-b2), see `epilogue` below
                    let rendersNothing =
                        items |> List.forall (fun (_, _, determinant, _, consumers) ->
                            consumers.IsEmpty || (lm.lg.getDeferredDetFunctions determinant.Type).IsNone)
                    Some (rendersNothing, fun root ->
                        items |> List.choose (fun (_, boundaryPath, determinant, parameter, consumers) ->
                            // the producer is a child of this SEQUENCE, or lies below an inline child: then no OPTIONAL
                            // wrap here (a never-reserved ref is not in the stream: its patches write nothing, Issue 107;
                            // the encoder guard rejects "holder absent, consumer present", Issue 108)
                            let producerChild =
                                children |> List.tryPick (function
                                    | DAst.Asn1Child child when child.Type.id.ToScopeNodeList = boundaryPath -> Some child
                                    | _ -> None)
                            // coverage step 14e (E6 a): the producer only reserves the field (InitDet in its encoder, no
                            // consumer inside it) and every patch of the field is in this epilogue: the first one runs
                            // first after the InitDet, so it cannot fail (an unset ref takes any value). A consumer
                            // inside the producer (Issue 398) reads `parameter` and is counted in `others` (not one of
                            // `consumers`); under nested producers it reads the inner formal, which onField does not
                            // see, and the rule stays false through links.Length = 2 (the inner site's link is
                            // rewritten to this parameter, AcnClosureConversion.applyDepRewrites step 3)
                            let firstPatchCannotFail =
                                let onField (d: AcnDependency) = d.determinant.id = determinant.id || d.determinant.id = parameter
                                let links, others =
                                    deps.acnDependencies |> List.filter onField |> List.partition (fun d ->
                                        match d.dependencyKind with AcnDepRefTypeArgument _ -> true | _ -> false)
                                let belowSequenceOf (d: AcnDependency) =
                                    d.asn1Type.ToScopeNodeList |> List.skip parentPath.Length |> List.exists (function SQF -> true | _ -> false)
                                links.Length = 1 &&
                                others.Length = consumers.Length &&
                                others |> List.forall (fun d -> consumers |> List.exists (fun c -> c.asn1Type = d.asn1Type)) &&
                                not (consumers |> List.exists belowSequenceOf)
                            let patches = consumers |> List.mapi (fun i dep -> i, dep) |> List.choose (fun (i, dep) ->
                                match lm.lg.getDeferredDetFunctions determinant.Type with
                                | None -> None
                                | Some (_initFn, patchFn, nBitsOpt, uperMinOffset) ->
                                    let preBlock, rawValueExpr, checks = computePatchDetValueExpr r lm deps dep parentPath root true FixedSizeAboveSequenceOf
                                    let valueExpr = patchDetWireValue r lm (Some determinant) uperMinOffset (patchValueKindOf dep) rawValueExpr
                                    // Issue 475: a mapped field checks its value first (the patch is then checked: it may fail)
                                    let mappedCheck = mappedPatchGuard r lm us.acnMappedFieldEncodeErrCodes (Some determinant) uperMinOffset (patchValueKindOf dep) rawValueExpr
                                    let valueExpr = match mappedCheck with Some g -> g.patchValue | None -> valueExpr
                                    let detName = deferredDetRefName r lm determinant.id
                                    let errCode = "ERR_ACN_DET_CONSISTENCY_MISMATCH"
                                    // coverage step 13b: the only patch of the field cannot fail; 14e (E6 a): nor the first one
                                    // of the epilogue when the producer only reserves the field
                                    // E6-C (Issue 79): nor a patch of a field whose consumers all write the same value
                                    let bFirstPatch = AcnExternalField.isOnlyPatchOfField r deps determinant.id || (i = 0 && firstPatchCannotFail)
                                    let bSameValue = not bFirstPatch && AcnExternalField.consumersWriteOneValue r deps determinant.id
                                    // Issue 475 (pw6 r2): a guarded patch is still the field's first / only patch, so it
                                    // cannot fail itself (the guard before it may): the template keeps the unchecked form
                                    let bCannotFail = bFirstPatch || bSameValue
                                    let patchCall =
                                        match AcnExternalField.deferredStringBitsFieldById r lm deps determinant.id with
                                        | Some field -> bitsPatchCall lm false patchFn field valueExpr detName errCode bCannotFail bSameValue false codec
                                        | None ->
                                        if patchFn.Contains("IA5String") then
                                            match nBitsOpt with
                                            | Some nBits -> lm.acn.acn_deferred_det_patch_value_str patchFn nBits valueExpr detName errCode bCannotFail bSameValue false codec
                                            | None -> failwithf "BUG: IA5String PatchDet requires nChars (nBits) parameter"
                                        else
                                            match nBitsOpt with
                                            | Some nBits -> lm.acn.acn_deferred_det_patch_value_with_size patchFn nBits valueExpr detName errCode bCannotFail bSameValue false codec
                                            | None -> lm.acn.acn_deferred_det_patch_value patchFn valueExpr detName errCode bCannotFail bSameValue false codec
                                    let patchCall = match mappedCheck with Some g -> guardMappedPatch lm g (lm.acn.acn_deferred_det_in_stream_value detName) patchCall | None -> patchCall
                                    Some (guardPatchBlock lm checks preBlock patchCall))
                            match patches with
                            | [] -> None
                            | _ ->
                                let patchBody = String.concat "\n" patches
                                match producerChild with
                                | None -> Some patchBody
                                | Some producer ->
                                match producer.Optionality with
                                | Some (Optional _) ->
                                    let parent = root.accessPath.joined lm.lg
                                    let access = lm.lg.getAccess root.accessPath
                                    let name = lm.lg.getAsn1ChildBackendName producer
                                    let checks =
                                        optionalProducerCheckedConsumers children consumers
                                        |> List.map (Option.map lm.lg.getAsn1ChildBackendName >> Option.defaultValue "")
                                        |> List.distinct
                                        |> List.map (fun consumer ->
                                            lm.acn.acn_deferred_det_optional_producer_check parent access name consumer "ERR_ACN_DET_CONSISTENCY_MISMATCH")
                                    let guarded =
                                        lm.acn.acn_deferred_det_optional_producer_wrap parent access name patchBody
                                    Some (String.concat "\n" (checks @ [guarded]))
                                | Some AlwaysAbsent -> None
                                | _ -> Some patchBody)
                        |> String.concat "\n")

        // Patch local deferred determinants from their sibling consumers
        // (encode only). The reference arguments' consumers patch them inside
        // the referenced types; a sibling consumer, e.g. `data [size len]`
        // beside `item <len> []`, is encoded here and must set the value too,
        // or be checked against it (ERR_ACN_DET_CONSISTENCY_MISMATCH).
        let localSiblingEpilogue =
            match codec with
            | CommonTypes.Codec.Decode -> None
            | CommonTypes.Codec.Encode ->
                let patches =
                    localPatchedDets |> List.collect (fun (acId, acType) ->
                            match lm.lg.getDeferredDetFunctions acType with
                            | None -> []
                            | Some (_initFn, patchFn, nBitsOpt, uperMinOffset) ->
                                siblingConsumers acId |> List.map (fun dep root ->
                                    let preBlock, rawValueExpr, checks = computePatchDetValueExpr r lm deps dep parentPath root true FixedSizeAboveSequenceOf
                                    let valueExpr = patchDetWireValue r lm (localPatchedField acId) uperMinOffset (patchValueKindOf dep) rawValueExpr
                                    // Issue 475: a mapped field checks its value first (the patch is then checked: it may fail)
                                    let mappedCheck = mappedPatchGuard r lm us.acnMappedFieldEncodeErrCodes (localPatchedField acId) uperMinOffset (patchValueKindOf dep) rawValueExpr
                                    let valueExpr = match mappedCheck with Some g -> g.patchValue | None -> valueExpr
                                    let detName = deferredDetRefName r lm acId
                                    let errCode = "ERR_ACN_DET_CONSISTENCY_MISMATCH"
                                    // coverage step 13b: the only patch of the field cannot fail; E6-C (Issue 79): nor a patch of a
                                    // field whose consumers all write the same value
                                    let bFirstPatch = AcnExternalField.isOnlyPatchOfField r deps acId
                                    let bSameValue = not bFirstPatch && AcnExternalField.consumersWriteOneValue r deps acId
                                    // Issue 475 (pw6 r2): a guarded patch is still the field's first / only patch, so it
                                    // cannot fail itself (the guard before it may): the template keeps the unchecked form
                                    let bCannotFail = bFirstPatch || bSameValue
                                    let patchCall =
                                        match AcnExternalField.deferredStringBitsFieldById r lm deps acId with
                                        | Some field -> bitsPatchCall lm false patchFn field valueExpr detName errCode bCannotFail bSameValue false codec
                                        | None ->
                                        if patchFn.Contains("IA5String") then
                                            match nBitsOpt with
                                            | Some nBits -> lm.acn.acn_deferred_det_patch_value_str patchFn nBits valueExpr detName errCode bCannotFail bSameValue false codec
                                            | None -> failwithf "BUG: IA5String PatchDet requires nChars (nBits) parameter"
                                        else
                                            match nBitsOpt with
                                            | Some nBits -> lm.acn.acn_deferred_det_patch_value_with_size patchFn nBits valueExpr detName errCode bCannotFail bSameValue false codec
                                            | None -> lm.acn.acn_deferred_det_patch_value patchFn valueExpr detName errCode bCannotFail bSameValue false codec
                                    let patchCall = match mappedCheck with Some g -> guardMappedPatch lm g (lm.acn.acn_deferred_det_in_stream_value detName) patchCall | None -> patchCall
                                    guardPatchBlock lm checks preBlock patchCall))
                match patches with
                | [] -> None
                | _ -> Some (fun root -> patches |> List.map (fun patch -> patch root) |> String.concat "\n")

        // Compute fallback PatchDet code for local deferred dets (encode only).
        // When all consumers of a shared determinant are absent at runtime
        // (e.g., present-when booleans are false, or a CHOICE branch was not
        // taken), no PatchDet is called and the InitDet placeholder (zeros)
        // remains.  The fallback patches with a valid default so the decoder
        // does not reject the bitstream.  See computeFallbackDetValue for
        // detailed rationale.
        //
        // The string is passed to createSequenceFunction_inline via its
        // fallbackEpilogue parameter — appended verbatim inside the encode
        // body's nested if(ret) chain.
        let localFallbackEpilogue =
            match codec with
            | CommonTypes.Codec.Encode ->
                // coverage step 13c: no fallback when a consumer patches the field on every path (comment instead)
                let alwaysPatchedBy (acId: ReferenceToType) =
                    consumersOnEveryPath t (AcnExternalField.consumersOfField r deps acId)
                let omitted =
                    localPatchedDets |> List.choose (fun (acId, _) ->
                        alwaysPatchedBy acId |> Option.map (fun covering ->
                            let consumer =
                                covering
                                |> List.map (fun dep -> dep.asn1Type.AcnAbsPath |> List.skip (parentPath.Length) |> String.concat ".")
                                |> List.distinct |> String.concat " or "
                            lm.acn.acn_deferred_det_fallback_omitted (deferredDetRefName r lm acId) consumer))
                // Issue 309: the exposed fields this SEQUENCE owns get the same fallback as its own fields (no comment
                // when a consumer covers every path: the comment names the fields of this function only)
                let fallbackFieldsHere =
                    localPatchedDets @ (exposedHere |> List.map (fun (_, _, ac, _) -> (ac.id, ac.Type)))
                let fallbackDets =
                    fallbackFieldsHere |> List.choose (fun (acId, acType) ->
                            match alwaysPatchedBy acId, lm.lg.getDeferredDetFunctions acType with
                            | None, Some (_initFn, patchFn, nBitsOpt, uperMinOffset) ->
                                let detVarName = deferredDetRefName r lm acId
                                let field = match localPatchedField acId with Some f -> Some f | None -> exposedField acId
                                let fieldDefault =
                                    match acType with
                                    | Asn1AcnAst.AcnInsertedType.AcnInteger ai -> acnIntegerDefaultValue ai
                                    | Asn1AcnAst.AcnInsertedType.AcnBoolean _ | Asn1AcnAst.AcnInsertedType.AcnNullType _
                                    | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated _
                                    | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String _ -> 0I
                                let defaultVal =
                                    // a field with a mapping-function (an INTEGER) carries the mapped value of its default
                                    // (Issue 59)
                                    match field |> Option.bind (fieldMappingFunction r lm codec), boolPatternWireValues field with
                                    | Some _, _            -> patchDetWireValue r lm field uperMinOffset PatchValueOfFieldSign (fieldDefault.ToString())
                                    | None, Some (_, vFalse) -> vFalse.ToString()    // Issue 65: the false-pattern
                                    // Issue 142: the wire value of the field's default (a uPER-encoded field: less its minimum)
                                    | None, None           -> lm.lg.computeDeferredFallbackValue acType uperMinOffset
                                // Issue 475: the mapped default is checked like the value of a consumer patch, inside the
                                // fallback and only when the field is in the stream (an exposed field whose holder is absent
                                // is not: its fallback writes nothing)
                                let guard = mappedPatchGuard r lm us.acnMappedFieldEncodeErrCodes field uperMinOffset PatchValueOfFieldSign (fieldDefault.ToString())
                                Some (acId, detVarName, patchFn, nBitsOpt, defaultVal, acType, guard)
                            | Some _, _
                            | None, None -> None)
                match fallbackDets, omitted with
                | [], [] -> None
                | _ ->
                    let fallbackCode =
                        (fallbackDets |> List.map (fun (acId, detVarName, patchFn, nBitsOpt, defaultVal, acnType, guard) ->
                            match acnType, guard with
                            | Asn1AcnAst.AcnInsertedType.AcnInteger _, Some g ->
                                lm.acn.acn_deferred_det_fallback_mapped_value patchFn (nBitsOpt |> Option.map (fun n -> n.ToString())) detVarName g.tmpType g.mappedValue g.patchValue g.soMin g.soMax g.errCodeName codec
                            | Asn1AcnAst.AcnInsertedType.AcnInteger _, None
                            | Asn1AcnAst.AcnInsertedType.AcnBoolean _, _
                            | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated _, _ ->
                                match nBitsOpt with
                                | None ->
                                    lm.acn.acn_deferred_det_fallback_value patchFn defaultVal detVarName codec
                                | Some nBits ->
                                    lm.acn.acn_deferred_det_fallback_value_with_size patchFn defaultVal nBits detVarName codec
                            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String _, _ ->
                                match AcnExternalField.deferredStringBitsFieldById r lm deps acId, nBitsOpt with
                                // q/issues.md Issue 306 (Q2): the first value of the first consumer
                                | Some field, _ ->
                                    lm.acn.acn_deferred_det_fallback_bits patchFn (System.Numerics.BigInteger field.widthBits) (string field.fallbackTag) field.table detVarName codec
                                | None, Some nBits ->
                                    lm.acn.acn_deferred_det_fallback_value_str patchFn defaultVal nBits detVarName codec
                                | None, None ->
                                    failwithf "BUG: IA5String fallback PatchDet requires nChars (nBits) parameter"
                            | Asn1AcnAst.AcnInsertedType.AcnNullType _, _ ->
                                failwithf "BUG: AcnNullType should not appear as a deferred determinant"
                        ))
                    // Issue 475: a fallback with a mapped default may fail (out of range)
                    let bGuardedFallback = fallbackDets |> List.exists (fun (_, _, _, _, _, _, guard) -> guard.IsSome)
                    Some (fallbackCode, omitted, bGuardedFallback)
            | CommonTypes.Codec.Decode -> None

        // the code joined at the end of the body, and the comments of the omitted fallbacks (after the body)
        let epilogue =
            let codeBlocks = [producerPatchEpilogue |> Option.map snd; localSiblingEpilogue] |> List.choose id
            let fallbackCode, omittedComments, bGuardedFallback =
                match localFallbackEpilogue with
                | Some (code, comments, bGuarded) -> code, comments, bGuarded
                | None -> [], [], false
            // cycle 15t-b2 (Ada): fallback PatchDets alone (`if not R.Is_Set then <PatchDet>(..., R, ..., result)`) cannot
            // fail: the RTL PatchDet states `(if not det.Is_Set'Old then result.Success)` in its Post; they write result
            // on some paths. Any other epilogue (sibling / producer patches, checked): unknown, as before
            // (Fable C3: a producer epilogue that renders nothing is a part that cannot fail; master: unknown)
            let codeBlocksThatWrite =
                [ (match producerPatchEpilogue with Some (false, _) -> Some () | Some (true, _) | None -> None)
                  (localSiblingEpilogue |> Option.map ignore) ] |> List.choose id
            // Issue 475: a fallback of a mapped field may fail (its default mapped outside the encoding): unknown
            let outcome =
                match lm.lg.specialisedEncoderContracts, codeBlocksThatWrite, fallbackCode, bGuardedFallback with
                | true, [], _ :: _, false -> {canFail = false; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
                | true, [], [], _         -> {canFail = false; writes = NoWrite; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
                | _                       -> EncodeOutcome.unknown
            match codeBlocks, fallbackCode, omittedComments with
            | [], [], [] -> None
            | _ ->
                Some ((fun p ->
                    let code = (codeBlocks |> List.map (fun block -> block p)) @ fallbackCode
                    (match code with [] -> None | _ -> Some (String.concat "\n" code)), omittedComments), outcome)

        // The deferred determinants of modifiedChildren carry no update statement (their value
        // is patched by the consumers), so check the automatic test values against the original
        // children: CHOICEs sharing a determinant must select the same alternative.
        let acnFunction, ns = DAstACN.createSequenceFunction_inline r deps lm codec t o typeDefinition isValidFunc modifiedChildren acnPrms epilogue us
        // coverage step 14e (E6-C): the encoder rejects a value whose OPTIONAL producer of a field is absent while a
        // sibling that consumes the field is present (acn_deferred_det_optional_producer_check, epilogue above), so such a
        // value is not ACN-valid (25-ACNV2-BOUNDARIES/021: b1 absent, b2 present)
        let optionalProducerChecks =
            let parentPath = t.id.ToScopeNodeList
            producerLinksOf deps parentPath |> List.choose (fun (boundaryPath, determinant, parameter) ->
                let producer =
                    children |> List.pick (function
                        | DAst.Asn1Child child when child.Type.id.ToScopeNodeList = boundaryPath -> Some child
                        | _ -> None)
                let consumers = producerConsumersOf deps parentPath boundaryPath parameter
                match producer.Optionality, lm.lg.getDeferredDetFunctions determinant.Type, consumers with
                | Some (Optional _), Some _, _ :: _ -> Some (producer, optionalProducerCheckedConsumers children consumers)
                | _ -> None)
        let producersConsistent (atc: AutomaticTestCase) =
            optionalProducerChecks |> List.forall (fun (producer, checkedConsumers) ->
                atc.testCaseTypeIDsMap.ContainsKey producer.Type.id
                || checkedConsumers |> List.forall (function
                    | None   -> false
                    | Some c -> not (atc.testCaseTypeIDsMap.ContainsKey c.Type.id)))
        // q/issues.md Issue 108: a dependent present while a holder of its field is absent (AcnSequence.holderAbsentValid)
        let holdersPresent = AcnSequence.holderAbsentValid r deps lm t.id
        {acnFunction with isTestVaseValid = fun atc -> DAstACN.isTestCaseValidForAcnChildren children atc && nestedDeferredFieldsValid children atc && producersConsistent atc && holdersPresent atc}, ns


// ---------------------------------------------------------------------------
//  Deferred REFERENCE function
// ---------------------------------------------------------------------------

/// Find which acnParameter is the CONTAINING size determinant by checking
/// the dependency list for AcnDepSizeDeterminant_bit_oct_str_contain.
/// Returns the parameter, or None if not found.
let private findContainingSizeParamInfo
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (o: Asn1AcnAst.ReferenceType) : (AcnGenericTypes.AcnParameter * Asn1AcnAst.ReferenceType) option =
    o.resolvedType.acnParameters |> List.tryPick (fun prm ->
        deps.acnDependencies |> List.tryPick (fun d ->
            if d.determinant.id <> prm.id then None
            else
                match d.dependencyKind with
                | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain containing ->
                    Some (prm, containing)
                | _ -> None))

let private findContainingSizeParam deps o =
    findContainingSizeParamInfo deps o |> Option.map fst
            
/// The name of a reference site's specialised functions without their suffix: the generated name of the site's type
/// assignment (not the prefix and its ASN.1 name: another module can define the name, q/issues.md Issue 517) and the path.
let private siteFuncName (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (id: ReferenceToType) : string =
    match id.AcnAbsPath with
    | md :: ts :: path  -> ToC2 (String.concat "_" ((lm.lg.getTypeDefinition r.typeAssignmentsMap.[md, ts].Type.FT_TypeDefinition).typeName :: path))
    | _                 -> raise (BugErrorException (sprintf "siteFuncName: %s" id.AsString))

/// A local AcnInsertedFieldRef for an ACN field that a formal parameter of this
/// function holds would hide the parameter: strip it (the inner callers pass the
/// formal parameter, buildCallerWrapper).
let private stripOwnParamLocals
        (r: Asn1AcnAst.AstRoot)
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (lm: LanguageMacros)
        (acnParameters: AcnGenericTypes.AcnParameter list)
        (locals: LocalVariable list) : LocalVariable list =
    let ownParamNames =
        acnParameters
        |> List.map (fun prm -> deferredDetRefName r lm (AcnExternalField.paramIdentity r deps prm))
        |> Set.ofList
    let detTypeName = lm.acn.acn_deferred_det_type_name()
    locals |> List.filter (fun lv ->
        match lv with
        | GenericLocalVariable gl ->
            not (gl.varType = detTypeName && Set.contains gl.name ownParamNames)
        | _ -> true)


/// Build a placeholder body for the case where the base type's funcBody
/// returns None (no encoding produced).  Acts as a sentinel: empty statement,
/// no errors, marks both pVal and pBitStrm as unreferenced.
let private emptyBody (lm: LanguageMacros) : AcnFuncBodyResult =
    {   AcnFuncBodyResult.funcBody = lm.lg.emptyStatement
        errCodes = []
        localVariables = []
        bValIsUnReferenced = true
        bBsIsUnReferenced = true
        resultExpr = None
        auxiliaries = []
        icdResult = None
        userDefinedFunctions = []; encOutcome = EncodeOutcome.unknown }


// Constants threaded across the 7 createDeferredReferenceFunction helpers.
// Bundled into a record so each helper takes ctx + only its own variable
// inputs, instead of repeating 8 params per helper signature (per refactor
// plan §5).
type private DeferredRefCtx = {
    r:              Asn1AcnAst.AstRoot
    deps:           Asn1AcnAst.AcnInsertedFieldDependencies
    lm:             LanguageMacros
    codec:          CommonTypes.Codec
    t:              Asn1AcnAst.Asn1Type
    o:              Asn1AcnAst.ReferenceType
    typeDefinition: TypeDefinitionOrReference
    isValidFunc:    IsValidFunction option
    // ICD contribution this reference owes to its parent SEQUENCE/CHOICE.
    // Built from baseType.icdTas the same way the legacy inline path does
    // (see AcnReference.buildReferenceIcdArgAux).  Threading it through the
    // deferred path is what keeps the generated _new.html ICD complete in
    // --acn-v2 mode; without it every closure-converted reference (and
    // everything reachable only through one) disappears from the document.
    refIcd:         IcdArgAux option
    // cycle 15a2: State.emittedValidatorOutcomes when the context is built (DAstUtilFunctions.encoderSkipsValidation)
    emittedValidatorOutcomes: Map<string, ValidationOutcome>
    // q/issues.md Issue 475: State.acnMappedFieldEncodeErrCodes when the context is built (mappedPatchGuard)
    mappedFieldErrCodes: Map<ReferenceToType, string>
}

/// Coverage step 14e (E3): the PatchDet of the size field of a CONTAINING region cannot fail when it is the field's only
/// patch (13b, isOnlyPatchOfField) or its first one since the InitDet (14d, isFirstPatchOfField); the wrapper templates
/// then call it without checking (C) / with pragma Assume (Ada), as the other PatchDet sites do.
/// The patch itself (q/issues.md Issue 475, pw6 r2: the form of a guarded patch, whose guard decides).
let private containingSizePatchOnlyCannotFail (ctx: DeferredRefCtx) (sizePrm: AcnGenericTypes.AcnParameter) : bool =
    let fieldId = AcnExternalField.paramIdentity ctx.r ctx.deps sizePrm
    AcnExternalField.isOnlyPatchOfField ctx.r ctx.deps fieldId ||
    AcnExternalField.isFirstPatchOfField ctx.r ctx.deps fieldId ctx.t.id sizePrm.id

/// q/issues.md Issue 475: the region end is checked after a guarded patch of a mapped field (the guard fails when the
/// mapped length does not fit).
let private containingSizePatchCannotFail (ctx: DeferredRefCtx) (sizePrm: AcnGenericTypes.AcnParameter) : bool =
    let guarded =
        match findDetFunctionsForParam ctx.lm ctx.deps sizePrm.id with
        | Some (_, _, _, uperMinOffset) -> mappedPatchGuard ctx.r ctx.lm ctx.mappedFieldErrCodes (findOriginalDeterminantForParam ctx.deps sizePrm.id) uperMinOffset PatchValueOfFieldSign "acn_nCount"
        | None -> None
    match guarded with
    | Some _ -> false
    | None   -> containingSizePatchOnlyCannotFail ctx sizePrm

/// pw6 r2: the guarded patch for the CONTAINING templates. ST writes the lines after the first of an attribute that
/// follows `<\n>` and the line's own indentation inside a conditional without that indentation, so the lines of the
/// guarded block get it here: 4 spaces in the branch after a part that cannot fail (soNoCheckNote), 8 inside `if (ret) {`.
let private containingGuardedPatch (ctx: DeferredRefCtx) (sizePrm: AcnGenericTypes.AcnParameter) (soNoCheckNote: string option)
                                   (guardedPatch: (string -> bool -> string) option) (sRegionErrCode: string) : string option =
    guardedPatch |> Option.map (fun f ->
        let text = f sRegionErrCode (containingSizePatchOnlyCannotFail ctx sizePrm)
        let indent =
            match soNoCheckNote with
            | Some _ -> "    "
            | None   -> "        "
        match text.Split('\n') |> Array.toList with
        | first :: rest -> String.concat "\n" (first :: (rest |> List.map (fun l -> if l.Trim() = "" then l else indent + l)))
        | []            -> text)

/// Coverage step 14e (E3 padding): the number of octets that every ACN encoding of the contents of an OCTET STRING
/// CONTAINING region takes, when it is fixed and whole (min = max bits, a multiple of 8). The encoder then never needs
/// the zero padding of the region to whole octets and the templates omit it (`soFixedOctets`). An `align-to-next`
/// anywhere in the contents counts from their start (Issue 307), but its padding still varies with the value (and, in
/// nested contents, with where they start); AcnEncodingClasses adds the alignment only to the maximum size, so such
/// contents are not fixed, and maxAlignment is checked as well (belt and braces).
let private containingFixedOctets (contents: Asn1AcnAst.Asn1Type) : BigInteger option =
    match contents.maxAlignment, contents.acnMinSizeInBits = contents.acnMaxSizeInBits && contents.acnMaxSizeInBits % 8I = 0I with
    | None, true   -> Some (contents.acnMaxSizeInBits / 8I)
    | None, false
    | Some _, _    -> None

/// E3 padding, the region of a parameterized CHOICE whose alternatives share one size parameter (the CHOICE wrapper in
/// createReferenceFunction_deferred): the region holds the CHOICE body. It is fixed when the CHOICE writes no index of
/// its own (an external determinant or present-when) and has no alignment, and every alternative is a CONTAINING whose
/// contents take the same fixed number of octets (the alternative writes only its contents, the wrapper pads).
let private choiceRegionFixedOctets (choiceType: Asn1AcnAst.Asn1Type) (ch: Asn1AcnAst.Choice) : BigInteger option =
    let writesIndex =
        match ch.acnProperties.enumDeterminant with
        | Some _ -> false
        | None   -> ch.children |> List.forall (fun c -> List.isEmpty c.acnPresentWhenConditions)
    let alternativeOctets =
        ch.children |> List.map (fun c ->
            match c.Type.Kind with
            | Asn1AcnAst.Asn1TypeKind.ReferenceType rf when rf.encodingOptions.IsSome -> containingFixedOctets rf.resolvedType
            | _ -> None)
        |> List.distinct
    match writesIndex, choiceType.maxAlignment, alternativeOctets with
    | false, None, [Some n] -> Some n
    | _                     -> None

/// Coverage step 14e (E5 B): ASN1SCC-COV-010. Contents whose decoding ends with a live 'size deduced' part
/// (isLiveDeduced; by the placement rules R1 / R3 of Docs/deduced-size-spec.md it is on every decoding path) read at most
/// up to the end of their region: the region decoder gives them that end (C count + unusedTailBits, Ada End_Bit_Pos),
/// the deduced decoder fails when what came before it already passed its budget end, reads only up to that end, and only
/// fixed-size components follow it (R2). The check "the contents read past the region" after them cannot fire; it stays
/// in the code, inside an exemption region (C and Ada).
let private cov010Justification =
    "ASN1SCC-COV-010: 'size deduced' contents end at or before the end of their region, see Docs/statement-coverage-exemptions.md"

/// Coverage step 14e (E5 D): ASN1SCC-COV-011 (Ada). An embedded region length is decoded within the SIZE range of the
/// region (UPER_Dec_ConstraintWholeNumberInt fails outside min .. max), and the decoder precondition of the type
/// assignment whose decoding reaches the region gives a stream of at least its maximum size, every part before the
/// region having read at most its own maximum: the region always fits the rest of the stream, the Ada `else`
/// (ERR_INSUFFICIENT_DATA) cannot run. The C decoders work on streams of the encoded length and keep it reachable; the
/// C template does not use the parameter.
let private cov011Justification =
    "ASN1SCC-COV-011: an embedded region length within the SIZE range fits the stream of the decoder precondition, see Docs/statement-coverage-exemptions.md"

/// Issue 132: the largest region of a CONTAINING (octets for OCTET STRING, bits for BIT STRING) = the maximum the
/// enclosing REQUIRED_BITS counts for it; a longer region is rejected by the decoders.
let private containingRegionMax (o: Asn1AcnAst.ReferenceType) : BigInteger =
    match o.encodingOptions with
    | Some eo -> eo.maxSize.acn
    | None    -> failwith "BUG: containingRegionMax of a reference without encoding options"

/// Issue 132: the region around a CHOICE whose alternatives share one size parameter holds the whole CHOICE body (an
/// index of its own, alignment, alternatives that are not CONTAINING), so its largest region is the CHOICE's own maximum,
/// which the enclosing REQUIRED_BITS counts (octets: rounded up, the region is padded to whole octets). The largest
/// CONTAINING alternative would reject valid encodings. A region longer than the selected alternative needs but within
/// this maximum stays accepted (known limit: the bound is not per alternative).
let private choiceRegionMax (choiceType: Asn1AcnAst.Asn1Type) (octOrBitStr: CommonTypes.ContainedInOctOrBitString) : BigInteger =
    match octOrBitStr with
    | CommonTypes.ContainedInOctString -> (choiceType.acnMaxSizeInBits + 7I) / 8I
    | CommonTypes.ContainedInBitString -> choiceType.acnMaxSizeInBits

let private pastRegionExemption (contentsEndWithRegion: bool) : string option =
    match contentsEndWithRegion with
    | true  -> Some cov010Justification
    | false -> None

/// The encode outcome of the end of a CONTAINING region (EncContainingDeferredWrapper): it cannot fail when the PatchDet
/// of the size field is unchecked (step 14e, E1 / E3).
let private containingWrapperOutcome (ctx: DeferredRefCtx) (sizePrm: AcnGenericTypes.AcnParameter) : EncodeOutcome =
    match containingSizePatchCannotFail ctx sizePrm with
    | true  -> ctx.lm.lg.encodeTemplateOutcome (EncContainingDeferredWrapper PatchUnchecked)
    | false -> ctx.lm.lg.encodeTemplateOutcome (EncContainingDeferredWrapper PatchChecked)

/// Coverage step 14q: the end of a CONTAINING region after its contents (soNoCheckNote = encodeNoCheckNote of what the
/// contents do): with the check of their result (None) as before, else without it (EncContainingRegionEnd).
let private containingRegionEndOutcome (ctx: DeferredRefCtx) (sizePrm: AcnGenericTypes.AcnParameter) (soNoCheckNote: string option) : EncodeOutcome =
    match soNoCheckNote, containingSizePatchCannotFail ctx sizePrm with
    | None, _       -> containingWrapperOutcome ctx sizePrm
    | Some _, true  -> ctx.lm.lg.encodeTemplateOutcome (EncContainingRegionEnd PatchUnchecked)
    | Some _, false -> ctx.lm.lg.encodeTemplateOutcome (EncContainingRegionEnd PatchChecked)


/// CONTAINING ExternalField, base type has NO standalone function (parameterized
/// type): use funcBody closure + CONTAINING wrapper.  The CONTAINING size
/// parameter was added by closure conversion and is NOT in o.acnArguments —
/// the arguments correspond to the first N parameters; extra params from
/// closure conversion are at the end.
let private buildContainingClosureBody
        (ctx: DeferredRefCtx)
        (specP: CodegenScope)
        (errCode: ErrorCode)
        (baseAcnFunc: AcnFunction)
        (stripLocals: LocalVariable list -> LocalVariable list)
        (ns1: State) : AcnFuncBodyResult * State =
    let containingSizePrm = findContainingSizeParam ctx.deps ctx.o
    let nArgs = ctx.o.acnArguments.Length
    let paramsArgsPairs = List.zip ctx.o.acnArguments (ctx.o.resolvedType.acnParameters |> List.take nArgs)
    let bodyContent, ns2Body = baseAcnFunc.funcBody ns1 paramsArgsPairs (NestingScope.init ctx.t.acnMaxSizeInBits ctx.t.uperMaxSizeInBits []) specP
    // coverage step 12e: the checked selectors of a function body end with it
    let ns2 = {ns2Body with acnSequenceCheckedSelectors = []}
    match bodyContent with
    | None -> emptyBody ctx.lm, ns2
    | Some br ->
        // coverage step 14q: no check of the body's result when it cannot fail
        let soNoCheckNote = encodeNoCheckNote ctx.lm ctx.codec br.encOutcome
        let wrappedBody =
            match containingSizePrm with
            | Some sizePrm ->
                let detParamName = DAstACN.getAcnDeterminantName sizePrm.id
                let patchFnName, soNBits, sValue, _, guardedPatch =
                    containingSizePatchDet ctx.r ctx.lm ctx.deps ctx.codec ctx.mappedFieldErrCodes sizePrm.id (fun () -> "")
                let soGuardedPatch = containingGuardedPatch ctx sizePrm soNoCheckNote guardedPatch errCode.errCodeName
                match ctx.o.encodingOptions.Value.octOrBitStr with
                | CommonTypes.ContainedInOctString ->
                    // cycle 15e: the padding decided by the residues of the contents (RegionPadding)
                    let padding = RegionPadding.regionPadding ctx.r ctx.o (containingFixedOctets ctx.o.resolvedType)
                    ctx.lm.acn.octet_string_containing_deferred_wrapper br.funcBody detParamName patchFnName sValue soNBits errCode.errCodeName (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType) (containingSizePatchCannotFail ctx sizePrm) (RegionPadding.padFixedOctets padding) (pastRegionExemption (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType)) soNoCheckNote (containingRegionMax ctx.o) (RegionPadding.padResidues padding) soGuardedPatch ctx.codec
                | CommonTypes.ContainedInBitString ->
                    ctx.lm.acn.bit_string_containing_deferred_wrapper br.funcBody detParamName patchFnName sValue soNBits errCode.errCodeName (containingSizePatchCannotFail ctx sizePrm) (pastRegionExemption (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType)) soNoCheckNote (containingRegionMax ctx.o) soGuardedPatch ctx.codec
            | None ->
                br.funcBody  // fallback: no wrapping if size param not found
        let mappingDeclarations =
            containingSizePrm
            |> Option.map (fun prm ->
                let _, _, declarations =
                    getDeferredMappingFunction ctx.r ctx.lm ctx.deps ctx.codec prm.id
                declarations)
            |> Option.defaultValue []
        // the end of the region reads the body's result (q/issues.md Issue 63: a body that cannot fail writes none)
        let encOutcome =
            match containingSizePrm with
            | Some sizePrm -> EncodeOutcome.seq2 br.encOutcome (containingRegionEndOutcome ctx sizePrm soNoCheckNote)
            | None   -> br.encOutcome
        { br with
            funcBody = wrappedBody
            encOutcome = encOutcome
            errCodes = br.errCodes @ [errCode]
            userDefinedFunctions = br.userDefinedFunctions @ mappingDeclarations
            localVariables = stripLocals br.localVariables }, ns2


/// CONTAINING ExternalField, base type has standalone function (e.g. TC01b):
/// use the existing STG template approach.  PatchDet is emitted by the
/// template itself, so step 2b in the caller skips this case.
let private buildContainingStandaloneBody
        (ctx: DeferredRefCtx)
        (specP: CodegenScope)
        (errCode: ErrorCode)
        (baseFncName: string)
        (ns1: State) : AcnFuncBodyResult * State =
    let pp =
        let str = ctx.lm.lg.getParamValue ctx.t specP.accessPath ctx.codec
        match ctx.codec, ctx.lm.lg.decodingKind with
        | Decode, Copy -> ToC str
        | _ -> str
    let sizePrm = ctx.o.resolvedType.acnParameters.Head
    let detParamName = DAstACN.getAcnDeterminantName sizePrm.id
    let patchFnName, soNBits, sValue, mappingDeclarations, guardedPatch =
        containingSizePatchDet ctx.r ctx.lm ctx.deps ctx.codec ctx.mappedFieldErrCodes sizePrm.id (fun () -> "")
    // coverage step 14q: the call of the contents' encoder; when it cannot fail the end of the region does not check it
    let callTarget, callOutcome = encodeCallTarget ctx.lm ctx.t.id.ModName ns1 ctx.codec ctx.t.id baseFncName
    let soNoCheckNote = encodeNoCheckNote ctx.lm ctx.codec callOutcome
    let soGuardedPatch = containingGuardedPatch ctx sizePrm soNoCheckNote guardedPatch errCode.errCodeName
    let fncBody =
        match ctx.o.encodingOptions.Value.octOrBitStr with
        | CommonTypes.ContainedInOctString ->
            // cycle 15e: the padding decided by the residues of the contents (RegionPadding)
            let padding = RegionPadding.regionPadding ctx.r ctx.o (containingFixedOctets ctx.o.resolvedType)
            ctx.lm.acn.octet_string_containing_deferred_func pp callTarget detParamName patchFnName sValue soNBits errCode.errCodeName (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType) (containingSizePatchCannotFail ctx sizePrm) (RegionPadding.padFixedOctets padding) (pastRegionExemption (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType)) soNoCheckNote (containingRegionMax ctx.o) (RegionPadding.padResidues padding) soGuardedPatch ctx.codec
        | CommonTypes.ContainedInBitString ->
            ctx.lm.acn.bit_string_containing_deferred_func pp callTarget detParamName patchFnName sValue soNBits errCode.errCodeName (containingSizePatchCannotFail ctx sizePrm) (pastRegionExemption (Asn1AcnAstUtilFunctions.isLiveDeduced ctx.o.resolvedType)) soNoCheckNote (containingRegionMax ctx.o) soGuardedPatch ctx.codec
    { emptyBody ctx.lm with
        funcBody = fncBody
        encOutcome = encodeOutcomeOf ctx.codec (EncodeOutcome.sequence [callOutcome; containingRegionEndOutcome ctx sizePrm soNoCheckNote])
        errCodes = [errCode]
        userDefinedFunctions = mappingDeclarations
        bValIsUnReferenced = false
        bBsIsUnReferenced = false }, ns1


/// Normal reference (no CONTAINING): call the base type's funcBody closure
/// and apply intermediate-boundary post-processing.
let private buildNormalReferenceBody
        (ctx: DeferredRefCtx)
        (specP: CodegenScope)
        (baseAcnFunc: AcnFunction)
        (stripLocals: LocalVariable list -> LocalVariable list)
        (ns1: State) : AcnFuncBodyResult * State =
    let paramsArgsPairs = List.zip ctx.o.acnArguments ctx.o.resolvedType.acnParameters
    let bodyContent, ns2Body = baseAcnFunc.funcBody ns1 paramsArgsPairs (NestingScope.init ctx.t.acnMaxSizeInBits ctx.t.uperMaxSizeInBits []) specP
    // coverage step 12e: the checked selectors of a function body end with it
    let ns2 = {ns2Body with acnSequenceCheckedSelectors = []}
    match bodyContent with
    | None -> emptyBody ctx.lm, ns2
    | Some br ->
        { br with
            localVariables = stripLocals br.localVariables }, ns2


/// Cycle g101-c: the justification of ASN1SCC-COV-013 (Docs/statement-coverage-exemptions.md).
let cov013Justification = "ASN1SCC-COV-013: the result checked here is the success of a proved call or of a first patch, see Docs/statement-coverage-exemptions.md"

/// Cycle g101-c (ASN1SCC-COV-013): the exemption of the result check after a body, before the PatchDet calls of an --acn-v2
/// specialised encoder (appendPatchDetCalls). Only where the check is there because the body cannot fail only by an
/// assumption (EncodeOutcome.normalise: canFail, assumed) and the body's last write of the result on every path is a
/// proved success (provedEnd): an encoder call whose contract states it, or the first Acn_PatchDet_* of a ref that is a
/// local of this function, no local twice (an aliased pair would make the second patch not a first one). A first patch of
/// a formal of this function is not enough (its caller may have patched the field before).
let private provedEndJoinExemption (lm: LanguageMacros) (bodyOutcome: EncodeOutcome) : string option =
    match lm.lg.exemptsJoinsAfterProvedEnd, bodyOutcome.canFail, bodyOutcome.assumed, bodyOutcome.writes, bodyOutcome.provedEnd with
    | true, true, true, AlwaysWrites, Some refs
            when refs |> List.forall (fun r -> r.isLocal)
                 && (refs |> List.map (fun r -> r.name) |> List.distinct |> List.length) = refs.Length -> Some cov013Justification
    | true, true, true, AlwaysWrites, Some _
    | true, true, true, AlwaysWrites, None
    | true, true, true, (NoWrite | SometimesWrites | ReadsFirst | WritesUnknown), _
    | true, true, false, _, _
    | true, false, _, _, _
    | false, _, _, _, _ -> None

/// Step 2b — append PatchDet calls (encode only) to a body.  For each
/// consumer-side acnParameter (i.e. ones with a non-RefTypeArg dependency
/// pointing at this parameter), emit a PatchDet call computed from the
/// dependency.  The CONTAINING size parameter is excluded (it is handled
/// by the CONTAINING wrapper itself).
///
/// For the CONTAINING ExternalField + standalone base function path,
/// PatchDet is already produced by the STG template; this helper returns
/// the body unchanged.
let private appendPatchDetCalls
        (ctx: DeferredRefCtx)
        (specP: CodegenScope)
        (isContainingExternalField: bool)
        (baseHasStandaloneFunc: bool)
        (bodyOutcome: EncodeOutcome)
        (bProved: bool)
        (body: string) : string * bool * UserDefinedFunction list * DeferredPatchCheck * LocalVariable list * PatchProofInfo =
    let noInfo = { allFirstDirect = false; refs = []; readsStringSize = false; firstPatchRefs = None }
    match isContainingExternalField, not baseHasStandaloneFunc with
    | true, false -> body, false, [], PatchChecked, [], noInfo  // old approach: PatchDet is in STG template
    | _ ->
        match ctx.codec with
        | CommonTypes.Codec.Decode -> body, false, [], PatchChecked, [], noInfo
        | CommonTypes.Codec.Encode ->
            // Identify CONTAINING size param to exclude from step 2b.  Always
            // check (not just when isContainingExternalField) because named
            // CONTAINING aliases have two ref levels — the outer ref has no
            // encodingOptions but still carries the same size parameter.
            let containingSizePrmId =
                findContainingSizeParam ctx.deps ctx.o
                |> Option.map (fun prm -> prm.id)
            let boundaryPath = ctx.o.resolvedType.id.ToScopeNodeList
            let fieldOf (prm: AcnGenericTypes.AcnParameter) = AcnExternalField.paramIdentity ctx.r ctx.deps prm
            let bindingOf (prm: AcnGenericTypes.AcnParameter) =
                match ctx.o.resolvedType.acnParameters |> List.filter (fun p -> fieldOf p = fieldOf prm) with
                | [] | [_]      -> SingleFormal
                | _ :: _ :: _   -> AliasedField
            // The patches of the block, in emission order: (parameter, field binding, consumer dependency, fixed-size
            // guard, PatchDet functions of the parameter)
            let patchedConsumers =
                ctx.o.resolvedType.acnParameters |> List.collect (fun prm ->
                    match containingSizePrmId with
                    | Some csId when csId = prm.id -> []
                    | _ ->
                    // The deps inside this boundary where the determinant
                    // is this parameter (consumer-side dependencies)
                    let allConsumerDeps =
                        ctx.deps.acnDependencies |> List.filter (fun d ->
                            let dependentPath = d.asn1Type.ToScopeNodeList
                            d.determinant.id = prm.id
                            && boundaryPath.Length <= dependentPath.Length
                            && List.take boundaryPath.Length dependentPath = boundaryPath
                            && (match d.determinant with
                                | Asn1AcnAst.AcnParameterDeterminant _ -> true
                                | _ -> false)
                            // Exclude RefTypeArgDep — these are intermediate
                            // chain links (e.g., CHOICE→case boundary), not
                            // actual consumer deps with data fields.
                            && (match d.dependencyKind with
                                | AcnDepRefTypeArgument _ -> false
                                | _ -> true))
                    // q/issues.md Issue 121: every consumer of the parameter gets its patch (one tryFind used to patch
                    // only the first dependency, i.e. the last consumer in the type, and lost the others: a valid
                    // value with that consumer absent and another one present encoded a wrong determinant), like the
                    // SEQUENCE epilogues (localSiblingEpilogue, producerPatchEpilogue). Issue 124: a consumer under a
                    // SEQUENCE OF inside the callee is patched once per element (LoopConsumer), also next to direct
                    // consumers.
                    // An aliased field (Issue 126) keeps the code of before: one patch per parameter
                    let binding = bindingOf prm
                    let consumerDeps =
                        match binding with
                        | AliasedField -> allConsumerDeps |> List.truncate 1
                        | SingleFormal -> allConsumerDeps
                    // Issue 124: a consumer below a SEQUENCE OF of the specialised type is patched from every element,
                    // except a single fixed-size one: its constant needs no element and is patched once, under the
                    // checks above the SEQUENCE OF (Issue 125, FixedSizeAboveSequenceOf)
                    // i108a (Fable F4): only when nothing below the first SEQUENCE OF can make the consumer absent (no
                    // OPTIONAL component, no CHOICE alternative on the way): else per element, so that a list with no
                    // such consumer leaves the fallback
                    let placementOf (dep: Asn1AcnAst.AcnDependency) =
                        let relNodes = dep.asn1Type.ToScopeNodeList |> List.skip boundaryPath.Length
                        let belowSequenceOf = relNodes |> List.exists (function SQF -> true | _ -> false)
                        let checkedBelowSequenceOf =
                            relNodes |> List.skipWhile (function SQF -> false | _ -> true)
                            |> List.exists (function SEQ_CHILD (_, true) | CH_CHILD _ -> true | _ -> false)
                        match belowSequenceOf, dep.dependencyKind, consumerDeps with
                        | false, _, _ -> DirectConsumer
                        | true, Asn1AcnAst.AcnDepSizeDeterminant (minSize, maxSize, _), [_] when minSize.acn = maxSize.acn && not checkedBelowSequenceOf -> DirectConsumer
                        | true, _, _ -> LoopConsumer
                    // Issue 125: every patch runs only when its consumer is encoded, also a fixed-size one (an
                    // unguarded constant collided with another consumer that is present, or replaced the default)
                    let fixedSizeGuard (placement: ConsumerPlacement) =
                        match placement with
                        | DirectConsumer -> FixedSizeAboveSequenceOf
                        | LoopConsumer   -> FixedSizeWholePath
                    match findDetFunctionsForParam ctx.lm ctx.deps prm.id with
                    | None -> []
                    | Some detFns ->
                        consumerDeps |> List.choose (fun dep ->
                            // Skip CONTAINING size deps — handled by CONTAINING wrapper
                            match dep.dependencyKind with
                            | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _ -> None
                            | _ ->
                                let placement = placementOf dep
                                Some (prm, binding, dep, fixedSizeGuard placement, placement, detFns)))
            // coverage step 14d: only the first patch of a field in this block can be its first patch since the
            // InitDet. Counted per field (paramIdentity); an aliased field (two formal parameters standing for it,
            // `pl <n, n>`) keeps the per-parameter rule of before (Issue 126).
            let indexedConsumers, _ =
                patchedConsumers |> List.mapFold (fun (seen: Map<ReferenceToType, int>) (prm, binding, dep, guard, placement, detFns) ->
                    let fieldId = fieldOf prm
                    let k = seen.TryFind fieldId |> Option.defaultValue 0
                    (prm, binding, fieldId, k, dep, guard, placement, detFns), seen.Add (fieldId, k + 1)) Map.empty
            // the fields patched in a loop: every other patch of such a field may find the ref set by an element
            let fieldsWithLoopPatch =
                indexedConsumers |> List.choose (fun (_, _, fieldId, _, _, _, placement, _) ->
                    match placement with
                    | LoopConsumer   -> Some fieldId
                    | DirectConsumer -> None) |> Set.ofList
            let patchCalls =
                indexedConsumers |> List.map (fun (prm, binding, fieldId, k, dep, fixedSizeGuard, placement, (_initFn, patchFn, nBitsOpt, uperMinOffset)) ->
                            let (preBlock, rawValueExpr, checks) =
                                computePatchDetValueExpr ctx.r ctx.lm ctx.deps dep boundaryPath specP bodyOutcome.canFail fixedSizeGuard
                            // For Integer_uPER with min > 0, UPER encodes (value - min)
                            // but ConstSize encodes value directly, so subtract the offset.
                            let field = findOriginalDeterminantForParam ctx.deps prm.id
                            let valueExpr = patchDetWireValue ctx.r ctx.lm field uperMinOffset (patchValueKindOf dep) rawValueExpr
                            // Issue 475: a mapped field checks its value first (the patch is then checked: it may fail)
                            let mappedCheck = mappedPatchGuard ctx.r ctx.lm ctx.mappedFieldErrCodes field uperMinOffset (patchValueKindOf dep) rawValueExpr
                            let valueExpr = match mappedCheck with Some g -> g.patchValue | None -> valueExpr
                            let detParamName = DAstACN.getAcnDeterminantName prm.id
                            let errCodePatch = "ERR_ACN_DET_CONSISTENCY_MISMATCH"
                            // coverage step 13b: the only patch of the field cannot fail; 14d: nor the first one; E6-C: nor
                            // one of a field whose consumers all write the same value. With several consumers here (Issue
                            // 121) only the first patch of the field emitted here (k = 0) can be its first (a later one
                            // runs on a ref the earlier set when both consumers are present: checked, the consistency
                            // check of legacy), and only when no parameter standing for the field is passed on (the
                            // callee it is passed to patches first). isOnlyPatchOfField holds only for consumers in
                            // different CHOICE alternatives, whose patches are all under their path checks
                            // (fixed-size ones too since Issue 125), so at most one runs
                            // Issue 124: a patch in a loop runs once per element and fails when two elements disagree:
                            // never exempt as a first / only patch (isFirstPatchOfField does not see the loop inside the
                            // callee); only consumersWriteOneValue (every patch writes the same constant) exempts it
                            let bFirstPatch =
                                match placement, binding with
                                | LoopConsumer, _ -> false
                                | DirectConsumer, SingleFormal ->
                                    AcnExternalField.isOnlyPatchOfField ctx.r ctx.deps fieldId ||
                                    (k = 0 && AcnExternalField.isFirstPatchOfField ctx.r ctx.deps fieldId ctx.t.id prm.id)
                                // Issue 126: the rule of before, per parameter (its exemptions can leave two patches of
                                // the field unchecked; fixed with one ref per field)
                                // An aliased field with a per-element patch (through another formal) in this function:
                                // every patch of it is checked (the per-parameter exemptions do not see the loop; Codex
                                // i124a F1). A loop patch in a nested callee is not seen here (Issue 126)
                                | DirectConsumer, AliasedField ->
                                    not (fieldsWithLoopPatch.Contains fieldId) &&
                                    (AcnExternalField.isOnlyPatchOfField ctx.r ctx.deps fieldId ||
                                     AcnExternalField.isFirstPatchOfField ctx.r ctx.deps fieldId ctx.t.id prm.id)
                            let bSameValue = not bFirstPatch && AcnExternalField.consumersWriteOneValue ctx.r ctx.deps fieldId
                            // Issue 475 (pw6 r2): the patch itself cannot fail as before (bPatchCannotFail, the template);
                            // a guard before it may, so the block is checked (bCannotFail, PatchChecked)
                            let bPatchCannotFail = bFirstPatch || bSameValue
                            let bCannotFail =
                                match mappedCheck with
                                | Some _ -> false
                                | None   -> bPatchCannotFail
                            // cycle 15t-b2: the wire value every consumer of the field writes, when they all write one
                            // (consumersWriteOneValue): the contract then states `not ref.Is_Set or else ref.Value = c`
                            let sameValueWire =
                                match AcnExternalField.consumersOneValue ctx.r ctx.deps fieldId with
                                | Some c ->
                                    match BigInteger.TryParse (patchDetWireValue ctx.r ctx.lm field uperMinOffset PatchValueOfFieldSign c) with
                                    | true, n  -> Some n
                                    | false, _ -> None
                                | None -> None
                            let bOneValueField = AcnExternalField.consumersWriteOneValue ctx.r ctx.deps fieldId
                            // review F2: the value of a field with a mapping-function is the result of a user function
                            // (its range is no fact): no contract proves the RTL Pre `V <= max`, as b1's mapped producers
                            let bMapped = (field |> Option.bind (fieldMappingFunction ctx.r ctx.lm ctx.codec)).IsSome
                            // a contract can prove the patch: a single formal outside loops, the first patch of its field
                            // (Pre: the ref is not set), or a field whose consumers all write the known value c (Pre: the
                            // ref is not set or holds c)
                            let firstDirect =
                                not bMapped &&
                                (match placement, binding with
                                 | DirectConsumer, SingleFormal -> true
                                 | LoopConsumer, _ | DirectConsumer, AliasedField -> false) &&
                                (match bOneValueField, sameValueWire with
                                 | true, Some _  -> true
                                 | true, None    -> false
                                 | false, _      -> bFirstPatch && not bSameValue)
                            // cycle 15t-b2: such a patch of a contracted specialised encoder is proved by that Pre and the RTL
                            // Post, pragma Assert (Ada)
                            let bPatchProved = bProved && firstDirect
                            let bSameValue = match bPatchProved with true -> sameValueWire.IsSome | false -> bSameValue
                            let isIA5StringDet = patchFn.Contains("IA5String")
                            let bitsField = AcnExternalField.deferredStringBitsFieldById ctx.r ctx.lm ctx.deps fieldId
                            let patchCall =
                                match bitsField with
                                | Some field -> bitsPatchCall ctx.lm true patchFn field valueExpr detParamName errCodePatch bPatchCannotFail bSameValue bPatchProved ctx.codec
                                | None ->
                                if isIA5StringDet then
                                    match nBitsOpt with
                                    | Some nBits ->
                                        ctx.lm.acn.acn_deferred_det_patch_ptr_str patchFn nBits valueExpr detParamName errCodePatch bPatchCannotFail bSameValue bPatchProved ctx.codec
                                    | None ->
                                        failwithf "BUG: IA5String PatchDet requires nChars (nBits) parameter"
                                else
                                    match nBitsOpt with
                                    | Some nBits ->
                                        ctx.lm.acn.acn_deferred_det_patch_ptr_with_size patchFn nBits valueExpr detParamName errCodePatch bPatchCannotFail bSameValue bPatchProved ctx.codec
                                    | None ->
                                        ctx.lm.acn.acn_deferred_det_patch_ptr patchFn valueExpr detParamName errCodePatch bPatchCannotFail bSameValue bPatchProved ctx.codec
                            let patchCall = match mappedCheck with Some g -> guardMappedPatch ctx.lm g (ctx.lm.acn.acn_deferred_det_in_stream_ptr detParamName) patchCall | None -> patchCall
                            // cycle 15t-b2: what a contract of the function needs from this patch: whether it proves it
                            // (firstDirect), the ref, the width of its slot (the RTL Pre) and the value its consumers all
                            // write, whether its value is the size of an IA5String / NumericString of val (bounded only by
                            // the validator's Post)
                            let width = patchSlotWidth patchFn nBitsOpt bitsField
                            let readsStringSize =
                                match dep.dependencyKind with
                                | Asn1AcnAst.AcnDepIA5StringSizeDeterminant _ -> true
                                | _ -> false
                            // cycle g101-c: an unguarded first patch of a single formal outside loops (PatchProofInfo.firstPatchRefs)
                            let firstUnguarded =
                                let bFirstUnguardedPatch =
                                    match mappedCheck with
                                    | Some _ -> false
                                    | None   -> bFirstPatch
                                match placement, binding, bFirstUnguardedPatch, checks with
                                | DirectConsumer, SingleFormal, true, []    -> Some detParamName
                                | DirectConsumer, SingleFormal, true, _ :: _
                                | DirectConsumer, SingleFormal, false, _
                                | DirectConsumer, AliasedField, _, _
                                | LoopConsumer, _, _, _                     -> None
                            let proofInfo = (firstDirect, (detParamName, width, sameValueWire), readsStringSize), firstUnguarded
                            // the block, whether it may not run (a loop entry: zero elements) and the indexes it uses
                            let code, bGuarded, indexes =
                                match placement with
                                | DirectConsumer -> guardPatchBlock ctx.lm checks preBlock patchCall, not checks.IsEmpty, []
                                | LoopConsumer   ->
                                    let code, indexes = patchLoopBlock ctx.r ctx.lm ctx.o.resolvedType dep boundaryPath specP checks preBlock patchCall
                                    code, true, indexes
                            (code, bGuarded, patchDetMappingDeclarations ctx.r ctx.lm field, bCannotFail, binding, indexes), proofInfo)
            let firstUnguarded = patchCalls |> List.map (snd >> snd)
            let proofInfos = patchCalls |> List.map (snd >> fst)
            let patchCalls = patchCalls |> List.map fst
            let info =
                { allFirstDirect = not proofInfos.IsEmpty && proofInfos |> List.forall (fun (ok, _, _) -> ok)
                  refs = proofInfos |> List.map (fun (_, ref, _) -> ref) |> List.distinct
                  readsStringSize = proofInfos |> List.exists (fun (_, _, b) -> b)
                  firstPatchRefs =
                    match firstUnguarded with
                    | [] -> None
                    | xs when xs |> List.forall Option.isSome -> Some (xs |> List.choose id |> List.distinct)
                    | _  -> None }
            match patchCalls with
            | [] -> body, false, [], PatchChecked, [], info
            | calls ->
                let patchCode = calls |> List.map (fun (code, _, _, _, _, _) -> code) |> String.concat "\n"
                // "guarded" = the block may write no result: true only when every patch is under a path check (Issue
                // 121). One unguarded patch runs on every path. Exact for Ada, where every patch (checked or under
                // pragma Assume) writes result: with List.exists a block "unguarded + guarded" kept a
                // result := (Success => true, ...) before it that gnatprove flow reports as an unused assignment. In
                // C an unchecked patch is (void) and writes no ret, so a block "unguarded unchecked + guarded checked"
                // is declared AlwaysWrites while it writes only sometimes: harmless, the checked patch makes the block
                // canFail, the caller keeps its if (ret) and ret is initialised TRUE in every function; no emitted
                // check depends on this flag (q/details-docs/coverage/cycles/i121/review-fable.md Q2).
                // A block with an aliased field keeps the join of before (List.exists; Issue 126).
                let guarded =
                    match calls |> List.exists (fun (_, _, _, _, binding, _) -> match binding with AliasedField -> true | SingleFormal -> false) with
                    | false -> calls |> List.forall (fun (_, guarded, _, _, _, _) -> guarded)
                    | true  -> calls |> List.exists (fun (_, guarded, _, _, _, _) -> guarded)
                let mappingDeclarations = calls |> List.collect (fun (_, _, declarations, _, _, _) -> declarations)
                let indexes = calls |> List.collect (fun (_, _, _, _, _, indexes) -> indexes)
                // step 14e (E1): the patches cannot fail when every one is the only / first patch of its field
                let check =
                    match calls |> List.forall (fun (_, _, _, bCannotFail, _, _) -> bCannotFail), bProved && info.allFirstDirect with
                    | true, true  -> PatchProved
                    | true, false -> PatchUnchecked
                    | false, _    -> PatchChecked
                // The PatchDet calls write the result: after a body that may fail they run only when it succeeded,
                // else a failed body would return success (Issue 48). After a body that cannot fail and writes the
                // result, the join reads it (Ada: pragma Assume, the body is a specialised one, without contract; step
                // 14e E1), else the PatchDet would overwrite a result nobody read (gnatprove flow "set ... but not used").
                // cycle 15t-b2 (Ada): a body that cannot fail without an assumption (only contracted calls and RTL parts) is
                // asserted, as the joins inside it are (master: assumed whatever the body)
                let bJoinAssumed = not ctx.lm.lg.specialisedEncoderContracts || bodyOutcome.assumed
                match bodyOutcome.canFail, bodyOutcome.writes with
                | true, _        ->
                    // cycle g101-c (ASN1SCC-COV-013, Ada): the join that EncodeOutcome.normalise keeps after a body that
                    // cannot fail only by an assumption, where the body's last write of the result is a proved success on
                    // every path (EncodeOutcome.provedEnd) -- an asserted contract call, or the first patch of a ref that
                    // is a local of this function (fresh, `(others => <>)`), each local at most once -- cannot see FALSE.
                    // The check stays (George 05/12: no propagated Assume); only its FALSE outcome is exempted
                    ctx.lm.isvalid.JoinItems2Exempt body patchCode (provedEndJoinExemption ctx.lm bodyOutcome), guarded, mappingDeclarations, check, indexes, info
                | false, NoWrite -> body + "\n" + patchCode, guarded, mappingDeclarations, check, indexes, info
                | false, (AlwaysWrites | SometimesWrites | ReadsFirst | WritesUnknown) ->
                    ctx.lm.isvalid.JoinItemsCannotFail body patchCode None bJoinAssumed, guarded, mappingDeclarations, check, indexes, info


/// Step 3 — build the specialized function's deferred-determinant formal
/// parameters.  Returns (formal-param declarations, formal-param names) in
/// the same order, both derived from o.resolvedType.acnParameters via
/// getAcnDeterminantName.
let private buildSpecializedFormalParams
        (ctx: DeferredRefCtx)
        (acnParameters: AcnGenericTypes.AcnParameter list)
        : string list * string list =
    let names = acnParameters |> List.map (fun prm -> DAstACN.getAcnDeterminantName prm.id)
    let formals = names |> List.map (fun n -> ctx.lm.acn.acn_deferred_det_formal_param n ctx.codec)
    formals, names


/// Cycle 15t-b2 (review F3): the padding and the length of an embedded-length CONTAINING region after its contents (RTL
/// writes). The length write's Pre needs the contents' minimum, which no encoder Post states, so in Ada the part is
/// "assumed" (EncodeOutcome.assumed): a region whose contents newly cannot fail keeps master's outcome
/// (EncodeOutcome.normalise), no new Post => result.Success rests on that unproved Pre. Other languages: as before.
let private embeddedRegionLengthOutcome (lm: LanguageMacros) : EncodeOutcome =
    let o = lm.lg.encodeTemplateOutcome EncRtlWritesOnly
    match lm.lg.specialisedEncoderContracts with
    | true  -> {o with assumed = true}
    | false -> o

/// Cycle 15t-b2: an --acn-v2 reference site encoded by a call of its specialised function (as DecodeOutcome's, 15t-b1).
let private isSpecialisedEncodeSite (r: Asn1AcnAst.AstRoot) (o: Asn1AcnAst.ReferenceType) : bool =
    r.args.acnDeferred && o.encodingOptions.IsNone && o.hasExtraConstrainsOrChildrenOrAcnArgs && not o.acnArguments.IsEmpty

/// Cycle 15t-b2: an encode leaf whose position after it is not bounded by an RTL Post ('size deduced').
let private encodeLeafPositionUnknown (t: Asn1AcnAst.Asn1Type) : bool =
    match t.Kind with
    | Asn1AcnAst.OctetString o ->
        match o.acnEncodingClass with
        | Asn1AcnAst.SZ_EC_Deduced -> true
        | Asn1AcnAst.SZ_EC_FIXED_SIZE | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _ | Asn1AcnAst.SZ_EC_ExternalField _ | Asn1AcnAst.SZ_EC_TerminationPattern _ -> false
    | Asn1AcnAst.BitString o ->
        match o.acnEncodingClass with
        | Asn1AcnAst.SZ_EC_Deduced -> true
        | Asn1AcnAst.SZ_EC_FIXED_SIZE | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _ | Asn1AcnAst.SZ_EC_ExternalField _ | Asn1AcnAst.SZ_EC_TerminationPattern _ -> false
    | Asn1AcnAst.IA5String o | Asn1AcnAst.NumericString o ->
        match o.acnEncodingClass with
        | Asn1AcnAst.Acn_Enc_String_Ascii_Deduced _ -> true
        | Asn1AcnAst.Acn_Enc_String_uPER _ | Asn1AcnAst.Acn_Enc_String_uPER_Ascii _ | Asn1AcnAst.Acn_Enc_String_Ascii_Null_Terminated _
        | Asn1AcnAst.Acn_Enc_String_Ascii_External_Field_Determinant _ | Asn1AcnAst.Acn_Enc_String_CharIndex_External_Field_Determinant _ -> false
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.Enumerated _
    | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.NullType _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.SequenceOf _
    | Asn1AcnAst.Choice _ | Asn1AcnAst.ReferenceType _ -> false

/// Cycle 15t-b2: where a specialised site stands in the encoder of its type assignment (specialisedEncodeSiteContexts).
/// ok: that encoder proves the stream room and the ref facts of the site's contract at the call, provided every
/// specialised site encoded before it in that function (earlier) is contracted too (their Posts bound the position).
type SpecialisedEncodeSiteContext = {
    ok      : bool
    earlier : string list
}

let private specialisedEncodeContextCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot,
        System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AcnInsertedFieldDependencies,
            System.Collections.Generic.Dictionary<string * string, Map<string, SpecialisedEncodeSiteContext>>>>()

/// Cycle 15t-b2: walks the encoder of a type assignment without ACN parameters (its sites are not inside a specialised
/// body) in encode order, over what the function encodes itself (SEQUENCE / CHOICE / SEQUENCE OF / references whose body
/// is inlined), and gives each specialised site its context, keyed by its id (AsString). A site is ok when: the position
/// before it is bounded by Posts (no CONTAINING site, no 'size deduced' part before it in the function), it is not below
/// a SEQUENCE OF of the function (refs reset per element, Issue 107; no room per element), neither it nor its body is
/// aligned (the padding is not in its maximum), its maximum is a literal in 0 .. 2^30 - 1 within the function's, and
/// every argument is an ACN field of a SEQUENCE of this function declared before it (its InitDet ran: the ref is in the
/// stream, unset, its slot within the stream) that no earlier site took (no patch before this one), unless every consumer
/// of the field writes one value (the earlier site's Post: unset or holding it). Conservative: any
/// other argument (a formal, a field exposed by a child) gives no contract.
let specialisedEncodeSiteContexts (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (modName: string) (tasName: string) : Map<string, SpecialisedEncodeSiteContext> =
    let byDeps = specialisedEncodeContextCache.GetValue(r, fun _ -> System.Runtime.CompilerServices.ConditionalWeakTable<_, _>())
    let cache = byDeps.GetValue(deps, fun _ -> System.Collections.Generic.Dictionary<_, _>())
    match cache.TryGetValue ((modName, tasName)) with
    | true, v -> v
    | false, _ ->
        let argFields (siteIds: ReferenceToType list) =
            deps.acnDependencies |> List.filter (fun d ->
                siteIds |> List.contains d.asn1Type && (match d.dependencyKind with Asn1AcnAst.AcnDepRefTypeArgument _ -> true | _ -> false))
            |> List.map (fun d ->
                match d.determinant with
                | Asn1AcnAst.AcnChildDeterminant ac -> Some ac.id
                | Asn1AcnAst.AcnParameterDeterminant _ -> None)
        let result = System.Collections.Generic.Dictionary<string, SpecialisedEncodeSiteContext>()
        // known: the position is bounded; earlier: the sites before; used: the fields they took
        let rec walk (funcMax: BigInteger) (inLoop: bool) (locals: Set<ReferenceToType>) (known: bool, earlier: string list, used: Set<ReferenceToType>) (t: Asn1AcnAst.Asn1Type) =
            match t.Kind with
            | Asn1AcnAst.ReferenceType o when isSpecialisedEncodeSite r o ->
                let rec innermost (t: Asn1AcnAst.Asn1Type) (o: Asn1AcnAst.ReferenceType) =
                    match o.resolvedType.Kind with
                    | Asn1AcnAst.ReferenceType inner when inner.hasExtraConstrainsOrChildrenOrAcnArgs && inner.encodingOptions.IsNone -> innermost o.resolvedType inner
                    | _ -> t, o
                let tIn, oIn = innermost t o
                let fields = argFields [t.id; tIn.id]
                let fieldIds = fields |> List.choose id
                let maxBits = tIn.acnMaxSizeInBits
                let ok =
                    known && not inLoop
                    && t.acnAlignment.IsNone && tIn.acnAlignment.IsNone && oIn.resolvedType.acnAlignment.IsNone
                    && not (isLiveDeduced oIn.resolvedType)
                    && maxBits >= 0I && maxBits < 1073741824I && maxBits <= funcMax
                    && not fields.IsEmpty && fields |> List.forall Option.isSome
                    && fieldIds |> List.forall (fun f -> locals.Contains f && (not (used.Contains f) || AcnExternalField.consumersWriteOneValue r deps f))
                let ctx = { ok = ok; earlier = List.rev earlier }
                result.[t.id.AsString] <- ctx
                result.[tIn.id.AsString] <- ctx
                // (the innermost site builds the function: its id is the one State.specialisedEncodeContracts records)
                known, tIn.id.AsString :: earlier, Set.union used (Set.ofList fieldIds)
            | Asn1AcnAst.ReferenceType o ->
                match o.encodingOptions, o.hasExtraConstrainsOrChildrenOrAcnArgs with
                | Some _, _     -> false, earlier, used       // CONTAINING: not walked, the position after it not bounded
                | None, true    -> walk funcMax inLoop locals (known, earlier, used) o.resolvedType
                | None, false   -> known && not (isLiveDeduced o.resolvedType), earlier, used
            | Asn1AcnAst.Sequence sq ->
                let st, _ =
                    sq.children |> List.fold (fun (st, locals: Set<ReferenceToType>) c ->
                        match c with
                        | Asn1AcnAst.AcnChild a -> st, locals.Add a.id
                        | Asn1AcnAst.Asn1Child c ->
                            match c.Optionality with
                            | Some Asn1AcnAst.AlwaysAbsent -> st, locals
                            | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _) | None -> walk funcMax inLoop locals st c.Type, locals) ((known, earlier, used), locals)
                let k, e, u = st
                k && sq.acnProperties.postEncodingFunction.IsNone, e, u
            | Asn1AcnAst.Choice ch ->
                let arms = ch.children |> List.filter (fun c -> c.Optionality <> Some Asn1AcnAst.ChoiceAlwaysAbsent) |> List.map (fun c -> walk funcMax inLoop locals (known, earlier, used) c.Type)
                let newSites = arms |> List.collect (fun (_, e, _) -> e |> List.filter (fun x -> not (List.contains x earlier)))
                arms |> List.forall (fun (k, _, _) -> k), newSites @ earlier, arms |> List.fold (fun acc (_, _, u) -> Set.union acc u) used
            | Asn1AcnAst.SequenceOf so ->
                let k, e, u = walk funcMax true locals (known, earlier, used) so.child
                let positionKnown = match so.acnEncodingClass with Asn1AcnAst.SZ_EC_Deduced | Asn1AcnAst.SZ_EC_TerminationPattern _ -> false | Asn1AcnAst.SZ_EC_FIXED_SIZE | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _ | Asn1AcnAst.SZ_EC_ExternalField _ -> true
                k && positionKnown, e, u
            | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _ | Asn1AcnAst.OctetString _
            | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _
            | Asn1AcnAst.NullType _ -> known && not (encodeLeafPositionUnknown t), earlier, used
        match r.typeAssignmentsMap.TryFind (modName, tasName) with
        | Some tas when tas.Type.acnParameters.IsEmpty
                        && not (r.tassesWithExportedDeterminants.Contains {TypeAssignmentInfo.modName = modName; tasName = tasName}) ->
            walk tas.Type.acnMaxSizeInBits false Set.empty (true, [], Set.empty) tas.Type |> ignore
        | Some _ | None -> ()
        let v = result |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq
        cache.[(modName, tasName)] <- v
        v

/// Cycle 15t-b2: the contract of an --acn-v2 specialised encoder (Ada): the stream room for the site's maximum, each
/// patched ref's slot within the stream and unset, and the site's validation when a patched value is the size of a
/// string of val (the validator's Post bounds it); success, the position bounds, and the refs' positions unchanged.
type SpecialisedEncodeContract = {
    maxBits   : BigInteger
    refs      : (string * BigInteger * BigInteger option) list
    validator : string option
}

/// Step 4 — emit the specialized function (definition + body) and assemble
/// the auxiliaries list.  The returned list is bodyResult_auxiliaries
/// followed by the function's def + body strings.
/// ownErrCodes: the codes its definition declares besides its body's (the specialised function's own code; none for a
/// CONTAINING site's contents function, Issue 135, whose region reports the site's code, declared by the parent: Ada
/// rejects a second declaration of a constant).
let private emitSpecializedFunctionDecl
        (ctx: DeferredRefCtx)
        (specP: CodegenScope)
        (ownErrCodes: ErrorCode list)
        (bRegionCheck: bool)
        (specFuncName: string)
        (deferredFormalParams: string list)
        (deferredParamNames: string list)
        (soEncContract: SpecialisedEncodeContract option)
        (finalBody: AcnFuncBodyResult)
        : string list =
    let varName = specP.accessPath.rootId
    let sStar = ctx.lm.lg.getStar specP.accessPath
    let typeDefinitionName = ctx.typeDefinition.longTypedefName2 (Some ctx.lm.lg) ctx.lm.lg.hasModules ctx.t.moduleName
    let isValidFuncName = match ctx.isValidFunc with None -> None | Some f -> f.funcName
    let soInitFuncName = ctx.lm.lg.getFuncNameGeneric ctx.typeDefinition (ctx.lm.init.methodNameSuffix())
    // the specialised function's type is usually a reference: its init function is the referenced type's
    let soValInitFuncName =
        match soInitFuncName with
        | Some _ -> soInitFuncName
        | None   -> Some (typeDefinitionName + ctx.lm.init.methodNameSuffix())
    let nMaxBytesInACN = BigInteger (ceil ((double ctx.t.acnMaxSizeInBits)/8.0))
    let lvars = finalBody.localVariables |> List.map(fun (lv:LocalVariable) -> ctx.lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct

    // In deferred mode, pVal may be unreferenced if the resolved type has
    // only ACN-inserted children and no ASN.1 data fields (e.g., Header
    // with only version pattern + buffers-length determinant).
    let hasAsn1Children =
        match ctx.o.resolvedType.Kind with
        | Asn1AcnAst.Asn1TypeKind.Sequence sq ->
            sq.children |> List.exists (fun c -> match c with Asn1AcnAst.Asn1Child _ -> true | _ -> false)
        | _ -> true
    let bVarNameIsUnreferenced = finalBody.bValIsUnReferenced || not hasAsn1Children
    // coverage step 10c: val is `in out` when the decoder may leave it partly written (DecodeOutcome.acnValWrite); cycle
    // 15g-b1 (U4): a body that checks a CONTAINING region first fails without writing val (the caller's component is
    // already initialised, DecodeOutcome.valWrite), whatever its contents write
    let bValInOut =
        let vw =
            match bRegionCheck with
            | true  -> DecodeOutcome.MayLeavePartial
            | false -> DecodeOutcome.acnValWrite ctx.r ctx.deps ctx.lm ctx.o.resolvedType
        match ctx.codec with
        | Decode -> DecodeOutcome.valInOut vw soValInitFuncName && not bVarNameIsUnreferenced
        | Encode -> false

    // coverage step 12a / 12b, cycle 15j: as AcnFunctionWrapper.createAcnFunction
    let bodyOutcome = encodeOutcomeOf ctx.codec finalBody.encOutcome
    let bValidityCannotFail = DAstUtilFunctions.codecSkipsValidation ctx.lm ctx.codec ctx.emittedValidatorOutcomes ctx.isValidFunc ctx.t bodyOutcome
    let bValidityCalled = isValidFuncName.IsSome && not bValidityCannotFail
    // cycle 15j round 3: a specialised decoder that has a validator name (a CONTAINING type assignment's
    // <T>_Containing_ACN_Decode) and omits the call references val only in its body (as createAcnFunction)
    let bVarNameIsUnreferenced =
        match ctx.codec, bValidityCannotFail && isValidFuncName.IsSome with
        | Decode, true  ->
            bVarNameIsUnreferenced ||
                not (DAstUtilFunctions.decoderBodyNamesValue varName (finalBody.funcBody :: (finalBody.localVariables |> List.map ctx.lm.lg.getLocalVariableDeclaration)))
        | Decode, false
        | Encode, _     -> bVarNameIsUnreferenced
    // coverage step 10b: same result initialisation as AcnFunctionWrapper.createAcnFunction (DecodeOutcome.fs)
    let specBodyContent =
        match ctx.codec, ctx.lm.lg.decodeReadFailureModel with
        | Decode, ReadsCannotFail when DecodeOutcome.acnNeedsResultInit ctx.r ctx.deps ctx.lm ctx.o.resolvedType ->
            ctx.lm.uper.decode_result_init () + "\n" + finalBody.funcBody
        | Decode, ReadsCannotFail
        | Decode, ReadsCanFail -> finalBody.funcBody
        | Encode, _ ->
            match bValidityCalled, bodyOutcome.writes, ctx.lm.uper.decode_result_init () with
            | false, (NoWrite | SometimesWrites | ReadsFirst | WritesUnknown), sInit when sInit <> "" -> sInit + "\n" + finalBody.funcBody
            | _ -> finalBody.funcBody
    let specFuncBody =
        ctx.lm.acn.EmitTypeAssignment_primitive
            varName sStar specFuncName isValidFuncName typeDefinitionName
            lvars specBodyContent
            None null  // soSparkAnnotations, no fallback initializer for finalBody
            deferredFormalParams deferredParamNames
            (ctx.t.acnMaxSizeInBits = 0I) finalBody.bBsIsUnReferenced bVarNameIsUnreferenced
            false
            soValInitFuncName [] [] []  // funcDefAnnots, precondAnnots, postcondAnnots
            true  // bDeferredSpecialization: callers use the specialized body directly
            // bAlwaysSucceeds: a type with deferred determinants is MayFail (DecodeOutcome.acn); cycle 15j round 4: a C
            // decoder whose body cannot fail calls its validator directly (as createAcnFunction)
            (match ctx.codec, isValidFuncName.IsSome && not bValidityCannotFail with
             | Decode, true  -> DAstUtilFunctions.decoderBodyCannotFail ctx.lm specBodyContent
             | Decode, false
             | Encode, _     -> false)
            bValInOut
            bValidityCannotFail // coverage step 12a
            ctx.codec
        |> ctx.lm.lg.wrapDeferredSpecBody

    // cycle 15t-b1: a specialised decoder whose body cannot fail under its Pre has a contract (Ada); its callers then
    // assert its result (DecodeOutcome.acn, the same predicate). The facts in the order of the formals.
    let soSpecSparkAnnotations =
        match ctx.codec with
        // cycle 15t-b2: a contracted specialised encoder (createDeferredReferenceFunction)
        | Encode ->
            soEncContract |> Option.map (fun c ->
                // q/issues.md Issue 460: a negative value as the ref's unsigned one
                let literal = ctx.lm.lg.acnDetValueLiteral DetCompared
                let preFacts =
                    (c.refs |> List.map (fun (sRef, nWidth, sameValue) ->
                        match sameValue with
                        | None    -> ctx.lm.acn.specialisedRefSlotUnset sRef nWidth
                        | Some nc -> ctx.lm.acn.specialisedRefSlotSameValue sRef nWidth (literal nc)))
                    @ (c.validator |> Option.map (fun v -> ctx.lm.acn.specialisedValidated v varName) |> Option.toList)
                let postFacts =
                    c.refs |> List.map (fun (sRef, _, sameValue) ->
                        match sameValue with
                        | None    -> ctx.lm.acn.specialisedRefKept sRef
                        | Some nc -> ctx.lm.acn.specialisedRefKeptSameValue sRef (literal nc))
                ctx.lm.acn.sparkAnnotationsSpecialisedEncode varName c.maxBits preFacts postFacts)
        | Decode ->
            DecodeOutcome.specialisedDecodeContract ctx.r ctx.deps ctx.lm ctx.t
            |> Option.map (fun contract ->
                let refName (p: AcnGenericTypes.AcnParameter) = DAstACN.getAcnDeterminantName p.id
                let facts = ctx.o.resolvedType.acnParameters |> List.choose (fun p -> contract.facts |> List.tryFind (fun (q, _) -> q.id = p.id))
                let preFacts =
                    facts |> List.map (fun (p, fact) ->
                        match fact with
                        | DecodeOutcome.RefValueIn values ->
                            // consecutive values as one range
                            let runs =
                                values |> List.sort |> List.fold (fun acc v ->
                                    match acc with
                                    | (lo, hi) :: rest when hi + 1I = v -> (lo, v) :: rest
                                    | _ -> (v, v) :: acc) [] |> List.rev
                            let choices = runs |> List.map (fun (lo, hi) -> if lo = hi then lo.ToString() else ctx.lm.acn.specialisedRefRange lo hi)
                            ctx.lm.acn.specialisedRefValueIn (refName p) choices
                        | DecodeOutcome.RefValueAtMost n -> ctx.lm.acn.specialisedRefValueAtMost (refName p) n)
                // a CHOICE is a variant record: its arms assign val whole, which needs an unconstrained actual
                let bValMutable = match ctx.o.resolvedType.ActualType.Kind with Asn1AcnAst.Asn1TypeKind.Choice _ -> true | _ -> false
                ctx.lm.acn.sparkAnnotationsSpecialisedDecode varName contract.maxBits preFacts (facts |> List.map (fst >> refName)) bValMutable)

    let specErrCodes =
        (ownErrCodes @ finalBody.errCodes)
        |> List.groupBy (fun x -> x.errCodeName)
        |> List.map (fun (k, v) -> {errCodeName = k; errCodeValue = v.Head.errCodeValue; comment = v.Head.comment; fieldPath = v.Head.fieldPath})
    // q/issues.md Issue 475 (pw6 B1): a code this function declares that a function emitted before it (its auxiliaries:
    // the specialised functions of its children) uses, e.g. the code of a mapped field held here that a child patches,
    // is declared before those functions (C: used before its #define; Ada: undefined); declared once, not with the def
    let usedByAuxiliaries (e: ErrorCode) =
        let word = lazy (System.Text.RegularExpressions.Regex ("\\b" + System.Text.RegularExpressions.Regex.Escape e.errCodeName + "\\b"))
        finalBody.auxiliaries |> List.exists (fun aux -> aux.Contains e.errCodeName && word.Force().IsMatch aux)
    let hoistedErrCodes, defErrCodes = specErrCodes |> List.partition usedByAuxiliaries
    let renderErrCodes (codes: ErrorCode list) =
        codes
        |> List.map (fun x -> ctx.lm.acn.EmitTypeAssignment_def_err_code x.errCodeName (BigInteger x.errCodeValue) x.comment x.fieldPath)
        |> List.distinct
    let specErrCodStr = renderErrCodes defErrCodes
    let hoistedDeclarations =
        match hoistedErrCodes with
        | []    -> []
        | _ :: _ -> [renderErrCodes hoistedErrCodes |> String.concat "\n"]

    let specFuncDef =
        ctx.lm.acn.EmitTypeAssignment_primitive_def
            varName sStar specFuncName typeDefinitionName
            specErrCodStr
            (ctx.t.acnMaxSizeInBits = 0I) nMaxBytesInACN ctx.t.acnMaxSizeInBits
            deferredFormalParams
            soSpecSparkAnnotations  // cycle 15t-b1 (decoders only); None before
            bValInOut
            true  // bDeferredSpecialization: no public wrapper (coverage step 13a), callers use the specialized body
            (bValInOut && ctx.codec = Decode && DecodeOutcome.acnValInitUnused ctx.r ctx.deps ctx.lm ctx.o.resolvedType)  // coverage step 14c2a
            ctx.codec
        |> ctx.lm.lg.wrapDeferredSpecBody

    hoistedDeclarations @ finalBody.auxiliaries @ [specFuncDef; specFuncBody]


/// Coverage step 14e (E1): what a call of the specialised function does, for the caller's joins: as for the call of a
/// type assignment's encoder (AcnFunctionWrapper.createAcnFunction), it cannot fail when its body cannot fail and it
/// calls no validity function that may fail (a language whose encoders validate their value, encodeCallValidates).
/// Its basis is the compiler's analysis (EncodeOutcome.specialisedCall): specialised functions have no contract.
/// Cycle 15t-b2 (review F1): whether a call of the specialised function can fail by its own validity call (a site with
/// constraints of its own validates at the entry of the function): one predicate for the call's outcome
/// (specialisedCallOutcome) and for its contract (createDeferredReferenceFunction: no contract then).
let private specialisedValidityCanFail (ctx: DeferredRefCtx) (finalBody: AcnFuncBodyResult) : bool =
    let bodyOutcome = encodeOutcomeOf ctx.codec finalBody.encOutcome
    let bValidityCannotFail = DAstUtilFunctions.encoderSkipsValidation ctx.lm ctx.codec ctx.emittedValidatorOutcomes ctx.isValidFunc ctx.t bodyOutcome
    let isValidFuncName = match ctx.isValidFunc with None -> None | Some f -> f.funcName
    let bValidityCalled = isValidFuncName.IsSome && not bValidityCannotFail
    ctx.lm.lg.encodeCallValidates && bValidityCalled

let private specialisedCallOutcome (ctx: DeferredRefCtx) (specFuncName: string) (finalBody: AcnFuncBodyResult) : EncodeOutcome =
    let bodyOutcome = encodeOutcomeOf ctx.codec finalBody.encOutcome
    let bValidity = specialisedValidityCanFail ctx finalBody
    // cycle g101-c: the body's proved end (refs named by the function's formals; buildCallerWrapper renames them to the
    // actuals), unless the function's own validity call may write the last failure
    // review F4: only a body that ends with its first patches (a non-empty list, buildFinalBody); a body whose last writes
    // are contract calls or nested calls is not followed (no contract of its own states them)
    let provedEnd =
        match bValidity, bodyOutcome.provedEnd with
        | false, Some ((_ :: _) as refs) -> Some refs
        | false, Some []
        | false, None
        | true, _                        -> None
    {EncodeOutcome.specialisedCall specFuncName (bodyOutcome.canFail || bValidity) (bodyOutcome.canFailMaster || bValidity) with provedEnd = provedEnd}

/// Issue 307: whether the call of a specialised function starts the contents of a CONTAINING (its body runs them
/// inline), so that an align-to-next inside them counts from the call position.
type private ContentsOriginAtCall =
    /// the body of the specialised function is the contents of a CONTAINING (buildContainingClosureBody: contents with
    /// ACN parameters inside the external-size wrapper, whose region starts where the function starts, or a CONTAINING
    /// alternative of a CHOICE whose region is the CHOICE's, where the contents start at this call): the caller sets
    /// the stream's alignment origin around the call and restores it after it, so that every exit of the callee (also
    /// an early return of a failed encode) leaves the origin as it was
    | ContentsStartAtCall
    /// no contents start at the call (a normal reference, a region template that sets the origin around its own call
    /// of the contents, a CHOICE region, whose alternatives' contents start inside it)
    | NoContentsStart

/// Step 5 — build the caller's funcBody (a simple call to the specialized
/// function with &det actual parameters), record the cross-TAS function-call
/// dependency, and wrap the result in an AcnFunction via createAcnFunction.
let private buildCallerWrapper
        (ctx: DeferredRefCtx)
        (contentsOrigin: ContentsOriginAtCall)
        (specFuncName: string)
        (allAuxiliaries: string list)
        (udfcs: UserDefinedFunction list)
        (callOutcome: EncodeOutcome)
        (ns: State)
        : AcnFunction option * State =
    let callerFuncBody (callerUs:State) (callerErrCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (_nestingScope: NestingScope) (p:CodegenScope) =
        let pp, resultExpr =
            let str = ctx.lm.lg.getParamValue ctx.t p.accessPath ctx.codec
            match ctx.codec, ctx.lm.lg.decodingKind with
            | Decode, Copy ->
                let toc = ToC str
                toc, Some toc
            | _ -> str, None

        // For each parameter of the specialized function, the ACN field it
        // stands for (AcnExternalField.paramIdentity, q/issues.md Issue 52):
        //   - a formal parameter of the enclosing function holds the field
        //     (pointer pass-through) → pass it.  No local declaration needed.
        //   - otherwise → pass &local, the local AcnInsertedFieldRef named after
        //     the field (deferredDetRefName), declared in the caller's scope:
        //     the producer and every consumer of the field in this function
        //     use the same local, and fields with the same name do not share one.
        let extraActualParams, declLevelLocalNames, actualRefs =
            ctx.o.resolvedType.acnParameters
            |> List.fold (fun (paramsAcc, localsAcc, refsAcc) resolvedParam ->
                let identity = AcnExternalField.paramIdentity ctx.r ctx.deps resolvedParam
                let parentParam =
                    acnArgs |> List.tryFind (fun (_, prm) -> AcnExternalField.paramIdentity ctx.r ctx.deps prm = identity)
                // cycle g101-c: the callee's formal and the ref the caller passes for it (EncodeOutcome.provedEnd)
                let formal = DAstACN.getAcnDeterminantName resolvedParam.id
                match parentParam with
                | Some (_, prm) ->
                    let pStr = DAstACN.getAcnDeterminantName prm.id
                    paramsAcc @ [pStr], localsAcc, refsAcc @ [formal, {name = pStr; isLocal = false}]
                | None ->
                    let cName = deferredDetRefName ctx.r ctx.lm identity
                    let pStr = ctx.lm.acn.acn_deferred_det_actual_param cName ctx.codec
                    paramsAcc @ [pStr], localsAcc @ [cName], refsAcc @ [formal, {name = cName; isLocal = true}]
            ) ([], [], [])
        // cycle g101-c: the callee's proved end in the caller's names; a ref that is not one of the callee's formals (a
        // local of the callee: a nested first patch) is not followed
        let callOutcome =
            let rename (r: EndRef) =
                match r.isLocal, actualRefs |> List.tryFind (fun (formal, _) -> formal = r.name) with
                | false, Some (_, actual)   -> Some actual
                | false, None
                | true, _                   -> None
            let provedEnd =
                callOutcome.provedEnd |> Option.bind (fun refs ->
                    let renamed = refs |> List.map rename
                    match renamed |> List.forall Option.isSome with
                    | true  -> Some (renamed |> List.choose id)
                    | false -> None)
            {callOutcome with provedEnd = provedEnd}

        let baseFuncCall = callBaseTypeFunc ctx.lm pp specFuncName ctx.codec
        let funcBodyContent =
            let call = insertActualParams baseFuncCall extraActualParams
            match contentsOrigin with
            | ContentsStartAtCall -> ctx.lm.acn.containing_contents_origin call ctx.codec
            | NoContentsStart     -> call

        // Declaration-level AcnInsertedFieldRef locals.  Distinct in case two
        // parameters stand for the same field; duplicates would be deduped
        // later anyway, but we save work by deduping here.
        let extraLocals =
            declLevelLocalNames
            |> List.distinct
            |> List.map (fun cName ->
                GenericLocalVariable {
                    name = cName
                    varType = ctx.lm.acn.acn_deferred_det_type_name()
                    arrSize = None
                    isStatic = false
                    initExp = Some (ctx.lm.acn.acn_deferred_det_init_expr())
                })

        Some ({AcnFuncBodyResult.funcBody = funcBodyContent
               errCodes = [callerErrCode]
               localVariables = extraLocals
               userDefinedFunctions = udfcs
               bValIsUnReferenced = false
               bBsIsUnReferenced = false
               resultExpr = resultExpr
               auxiliaries = allAuxiliaries
               // coverage step 14e (E1): the outcome of the specialised function, from its body (specialisedCallOutcome)
               icdResult = ctx.refIcd; encOutcome = encodeOutcomeOf ctx.codec callOutcome}), callerUs

    // Record the function-call dependency (caller → callee)
    let ns3 =
        match ctx.t.id.topLevelTas with
        | None -> ns
        | Some tasInfo ->
            let caller = {Caller.typeId = tasInfo; funcType=AcnEncDecFunctionType}
            let callee = {Callee.typeId = {TypeAssignmentInfo.modName = ctx.o.modName.Value; tasName=ctx.o.tasName.Value} ; funcType=AcnEncDecFunctionType}
            addFunctionCallToState ns caller callee

    let soSparkAnnotations = Some(DAstACN.sparkAnnotations ctx.lm (ctx.typeDefinition.longTypedefName2 (Some ctx.lm.lg) ctx.lm.lg.hasModules ctx.t.moduleName) ctx.codec)
    let a, ns4 = DAstACN.createAcnFunction ctx.r ctx.deps ctx.lm ctx.codec ctx.t ctx.typeDefinition ctx.isValidFunc callerFuncBody (fun _atc -> true) soSparkAnnotations [] ns3
    Some a, ns4


/// The state in which the names of the error codes that this function body declares are taken
let private withDeclaredCodeNames (body: AcnFuncBodyResult) (us: State) =
    {us with curErrCodeNames = body.errCodes |> List.fold (fun names c -> Set.add c.errCodeName names) us.curErrCodeNames}

/// The state in which the names of the contents' own codes are taken: a string and its contents have one path and so one name, and an older state
/// can have come back since the contents were built (Issue 222)
let rec private withCodeNamesOfContents (codec:CommonTypes.Codec) (contents: Asn1Type) (us: State) =
    let us = match contents.getAcnFunction codec with Some f -> {us with curErrCodeNames = us.curErrCodeNames.Add f.errCode.errCodeName} | None -> us
    match contents.Kind with
    | ReferenceType link    -> withCodeNamesOfContents codec link.resolvedType us
    | _                     -> us

/// The name of the function of the contents of a CONTAINING site. Contents that are a CONTAINING type assignment have the same path as their site and
/// can have a function too: one "_Containing" for each string from here on
let private containingFuncName (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) =
    siteFuncName r lm t.id + String.replicate (1 + Asn1AcnAstUtilFunctions.containingsAtSite o.resolvedType) "_Containing" + "_ACN" + (lm.lg.codecSuffix codec)

/// The function of the contents of a CONTAINING site whose ACN specification changes their encoding (Issues 135, 513)
let private containingSiteFunction (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type)
        (o:Asn1AcnAst.ReferenceType) (typeDefinition:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (refIcd: IcdArgAux option) (baseAcnFunc: AcnFunction) (us:State)
        : AcnReference.ContainingSiteFunction * State =
    let specFuncName = containingFuncName r lm codec t o
    let specP : CodegenScope = lm.lg.getParamType t codec
    let ctx : DeferredRefCtx = { r = r; deps = deps; lm = lm; codec = codec; t = t; o = o; typeDefinition = typeDefinition; isValidFunc = isValidFunc; refIcd = refIcd; emittedValidatorOutcomes = us.emittedValidatorOutcomes; mappedFieldErrCodes = us.acnMappedFieldEncodeErrCodes }
    // cycle b4b: the body of a specialised function (no entry validation, no Pre)
    let specBody, us1 = buildNormalReferenceBody ctx specP baseAcnFunc id {us with inSpecialisedBody = true}
    // the region is checked by the caller (the CONTAINING macro around this call): the body is the contents
    let specAux = emitSpecializedFunctionDecl ctx specP [] false specFuncName [] [] None specBody
    {funcName = specFuncName; encOutcome = specialisedCallOutcome ctx specFuncName specBody; auxiliaries = specAux; userDefinedFunctions = specBody.userDefinedFunctions},
    withDeclaredCodeNames specBody {us1 with inSpecialisedBody = us.inSpecialisedBody}

/// The message when the contents of a CONTAINING with an ACN specification of its own cannot have a function of their own
let private containingSpecNeedsArguments (r:Asn1AcnAst.AstRoot) (o:Asn1AcnAst.ReferenceType) =
    let advice =
        match o.encodingOptions |> Option.map (fun eo -> eo.octOrBitStr, eo.acnEncodingClass) with
        | Some (CommonTypes.ContainedInBitString, Asn1AcnAst.SZ_EC_ExternalField _)     -> "with --acn-v2"
        | Some (CommonTypes.ContainedInBitString, _) when not r.args.acnDeferred        -> "when the BIT STRING has a size field (n INTEGER [encoding pos-int, size 8], and 'size n' at the BIT STRING), and with --acn-v2"
        | Some (CommonTypes.ContainedInBitString, _)                                    -> "when the BIT STRING has a size field: n INTEGER [encoding pos-int, size 8], and 'size n' at the BIT STRING"
        | Some (CommonTypes.ContainedInOctString, _) | None                             -> "when the OCTET STRING has a size field: n INTEGER [encoding pos-int, size 8], and 'size n' at the OCTET STRING"
    sprintf "The ACN specification of the contents '%s' of this CONTAINING uses a field outside them (or they take ACN arguments). This is supported only %s" o.tasName.Value advice

/// Deferred version of createReferenceFunction.
/// When the resolved type has acnParameters (from closure conversion),
/// generates a specialized function per reference site with
/// AcnInsertedFieldRef* formal parameters, and returns an AcnFunction
/// whose funcBody is a simple call to the specialized function.
let private createDeferredReferenceFunction
        (r:Asn1AcnAst.AstRoot)
        (deps:Asn1AcnAst.AcnInsertedFieldDependencies)
        (lm:LanguageMacros)
        (codec:CommonTypes.Codec)
        (t:Asn1AcnAst.Asn1Type)
        (o:Asn1AcnAst.ReferenceType)
        (typeDefinition:TypeDefinitionOrReference)
        (isValidFunc: IsValidFunction option)
        (baseType:Asn1Type)
        (us:State) =

    let _baseTypeDefinitionName, baseFncName = getReferenceCallFuncName r lm typeDefinition o t "_ACN" codec

    // ICD this reference contributes to its parent.  Same construction as the
    // legacy inline path; without it the parent SEQUENCE drops the field row
    // for this reference, breaks the TypeHash row chain, and
    // GenerateAcnIcd.getMySelfAndChildren never reaches the resolved type.
    let refIcd = AcnReference.buildReferenceIcdArgAux r t o baseType

    let isContainingExternalField =
        match o.encodingOptions with
        | Some enc -> match enc.acnEncodingClass, enc.octOrBitStr with
                      | Asn1AcnAst.SZ_EC_ExternalField _, CommonTypes.ContainedInOctString -> true
                      | Asn1AcnAst.SZ_EC_ExternalField _, CommonTypes.ContainedInBitString -> true
                      | _ -> false
        | None -> false

    // Helper: create a simple funcBody from an STG template call (for CONTAINING FIXED/EMBEDDED)
    // coverage step 14q: stgCall also takes the outcome of the call of the contents' encoder (looked up in the state the
    // function body is built with)
    let makeContainingFuncBody (stgCall: EncodeOutcome -> string -> string -> ErrorCode -> (AcnFuncBodyResult option) * State) =
        // q/issues.md Issue 135: contents with ACN parameters cannot be specialised here (no closure work for
        // embedded-length / fixed-size regions): an ACN specification that overrides them is rejected, instead of
        // calling the type assignment's function with another encoding than the region's sizes
        // (also when the specification refers to a field outside the contents: closure conversion then gives the contents
        // a parameter; before, both shapes called the type assignment's function and ignored the specification)
        match o.contentsSpecOverride && (not o.acnArguments.IsEmpty || not o.resolvedType.acnParameters.IsEmpty) with
        | true ->
            let errLoc = match t.acnLocation with Some l -> l | None -> o.tasName.Location
            raise (SemanticError (errLoc, containingSpecNeedsArguments r o))
        | false -> ()
        // q/issues.md Issue 135: a site that is not specialised calls the referenced type assignment's function; the
        // region's length range (from the site's merged contents) must hold that function's encoding, as legacy requires
        // (AcnReference.containingCalleeMismatch), else the region writes a length outside its range (C: a read past a
        // mask table of the runtime) or another encoding than its sizes say. A defence against a site the
        // contentsSpecOverride test misses; it fires on no tracked grammar (i135 dry run: corpus, PUS-C, wire tests).
        match containingSiteSpecialised r o, o.encodingOptions with
        | false, Some eo ->
            match AcnReference.containingCalleeMismatch r t o eo (containedCalleeType r o) with
            | Some msg ->
                let errLoc = match t.acnLocation with Some l -> l | None -> o.tasName.Location
                raise (SemanticError (errLoc, msg + "; not supported (use a type assignment for the contents)"))
            | None -> ()
        | true, _ | false, None -> ()
        // coverage step 14q (Q3 b): the body of the contents' encoder when this site's validation is the one it repeats
        let soSparkAnnotations = Some(DAstACN.sparkAnnotations lm (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) codec)
        let funcBody (us:State) (errCode:ErrorCode) (_acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (_nestingScope: NestingScope) (p:CodegenScope) =
            let pp = lm.lg.getParamValue t p.accessPath codec
            // q/issues.md Issue 135: a site whose ACN specification overrides the contents' encoding calls a function of
            // its own with the merged contents (the region's sizes come from them), the external-size class's mechanism
            // (buildContainingClosureBody). No error code of its own (the region keeps the site's code, its body the
            // codes of the merged contents, allocated when they were built): no other code changes. Every other site
            // calls the referenced type assignment's function.
            match containingSiteSpecialised r o, baseType.getAcnFunction codec with
            | true, Some baseAcnFunc ->
                let site, us1 = containingSiteFunction r deps lm codec t o typeDefinition isValidFunc refIcd baseAcnFunc us
                let res, _ = stgCall site.encOutcome pp site.funcName errCode
                (res |> Option.map (fun x -> {x with auxiliaries = x.auxiliaries @ site.auxiliaries; userDefinedFunctions = x.userDefinedFunctions @ site.userDefinedFunctions})), us1
            | true, None ->
                raise (BugErrorException (sprintf "Issue 135: specialised CONTAINING site %s without an ACN function of its contents" t.id.AsString))
            | false, _ ->
                let callTarget, callOutcome = encodeCallTarget lm t.id.ModName us codec t.id baseFncName
                // cycle b4: stgCall returns the state the reference function was created with, before its parents
                // recorded their encoders, so the parents' encoder bodies were lost (their callers kept calling the _aux).
                // Only the maps of encodeCallTarget (Ada only: encodeBodies is empty for the other languages) go on
                // from this body's state; the rest of the stale state is kept as before, because it also rolls back the
                // error code counter, which renumbers error codes when fixed (C / Ada output change, separate issue)
                let res, sCreated = stgCall callOutcome pp callTarget errCode
                // (cycle b4b: and whether a specialised function's body is being built)
                // cycle i379 (Issue 379): the -icdPdus call edges (functionCalls) go on from this body's state too: the
                // stale state dropped the edges its parents and siblings recorded after the site was created
                // (23-CONTAINING/018 -icdPdus MyPDU lost AltCh_Initialize ...); plus the edge of this call. Only
                // functionCalls: the error code counter and every other field still come from sCreated (Issue 222)
                res, addContainedCallEdge r {sCreated with encodeBodies = us.encodeBodies; siteValidatorCalls = us.siteValidatorCalls; validatorSameValueCalls = us.validatorSameValueCalls; inSpecialisedBody = us.inSpecialisedBody; functionCalls = us.functionCalls} t o AcnEncDecFunctionType
        let us = match containingSiteSpecialised r o with true -> withCodeNamesOfContents codec baseType us | false -> us
        DAstACN.createAcnFunction r deps lm codec t typeDefinition isValidFunc
            (fun us e acnArgs nestingScope p -> funcBody us e acnArgs nestingScope p)
            (fun _atc -> true) soSparkAnnotations [] us
        |> fun (a, ns) -> Some a, ns

    // Early return for CONTAINING cases that don't need a specialized function
    let earlyReturn =
        match o.encodingOptions with
        | Some encOptions ->
            match encOptions.acnEncodingClass, encOptions.octOrBitStr with
            | Asn1AcnAst.SZ_EC_FIXED_SIZE, CommonTypes.ContainedInOctString ->
                Some (makeContainingFuncBody (fun callOutcome pp fncName errCode ->
                    // the region is maxSize whole octets (Issue 23): the contained encoding is padded to them
                    // E3 padding: no padding when the contents always fill the maxSize octets
                    // cycle 15e: no padding test when the contents take fewer bits than the region at most (RegionPadding)
                    let padding = RegionPadding.fixedRegionPadding r o encOptions.maxSize.acn (containingFixedOctets o.resolvedType |> Option.filter (fun n -> n = encOptions.maxSize.acn))
                    let soFixedOctets, noContentsMaxBits =
                        match padding with
                        | RegionPadding.FixedFilled n       -> Some (n.ToString()), None
                        | RegionPadding.FixedPadAlways bits -> None, Some bits
                        | RegionPadding.FixedPadChecked     -> None, None
                    // coverage step 14q: the call, then the padding (C: checked unless the call cannot fail; Ada: not checked)
                    let fncBody = lm.acn.octet_string_containing_deferred_fixed_func pp fncName encOptions.maxSize.acn errCode.errCodeName soFixedOctets (encodeNoCheckNote lm codec callOutcome) noContentsMaxBits (encodeCallProvedNote lm codec callOutcome) codec
                    let encOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncRtlWritesOnly])
                    Some ({AcnFuncBodyResult.funcBody = fncBody; errCodes = [errCode]; localVariables = []; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=None; auxiliaries=[]; icdResult = refIcd; encOutcome = encOutcome}), us))
            | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _, CommonTypes.ContainedInOctString ->
                Some (makeContainingFuncBody (fun callOutcome pp fncName errCode ->
                    let nBits = GetNumberOfBitsForNonNegativeInteger (encOptions.maxSize.acn - encOptions.minSize.acn)
                    // coverage step 14q: the call, then the padding and the length (RTL writes), checked unless the call cannot fail
                    // cycle 15e: the padding decided by the residues of the contents (RegionPadding)
                    let padding = RegionPadding.regionPadding r o (containingFixedOctets o.resolvedType)
                    let fncBody = lm.acn.octet_string_containing_deferred_embedded_func pp fncName encOptions.minSize.acn encOptions.maxSize.acn nBits errCode.errCodeName (Asn1AcnAstUtilFunctions.isLiveDeduced o.resolvedType) (RegionPadding.padFixedOctets padding) (pastRegionExemption (Asn1AcnAstUtilFunctions.isLiveDeduced o.resolvedType)) (Some cov011Justification) (encodeNoCheckNote lm codec callOutcome) (RegionPadding.padResidues padding) codec
                    let encOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [callOutcome; embeddedRegionLengthOutcome lm])
                    Some ({AcnFuncBodyResult.funcBody = fncBody; errCodes = [errCode]; localVariables = []; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=None; auxiliaries=[]; icdResult = refIcd; encOutcome = encOutcome}), us))
            | Asn1AcnAst.SZ_EC_FIXED_SIZE, CommonTypes.ContainedInBitString ->
                Some (makeContainingFuncBody (fun callOutcome pp fncName _ ->
                    // coverage step 14q: only the call; cycle b4b: a call proved by the validator contracts states it after the call
                    let fncBody, callOutcome = encodeCallStatement lm codec (lm.acn.bit_string_containing_deferred_fixed_func pp fncName codec) callOutcome
                    Some ({AcnFuncBodyResult.funcBody = fncBody; errCodes = []; localVariables = []; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=None; auxiliaries=[]; icdResult = refIcd; encOutcome = encodeOutcomeOf codec callOutcome}), us))
            | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _, CommonTypes.ContainedInBitString ->
                Some (makeContainingFuncBody (fun callOutcome pp fncName errCode ->
                    let nBits = GetNumberOfBitsForNonNegativeInteger (encOptions.maxSize.acn - encOptions.minSize.acn)
                    // coverage step 14q: the call, then the length (RTL writes), checked unless the call cannot fail
                    let fncBody = lm.acn.bit_string_containing_deferred_embedded_func pp fncName encOptions.minSize.acn encOptions.maxSize.acn nBits errCode.errCodeName (encodeNoCheckNote lm codec callOutcome) codec
                    let encOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [callOutcome; embeddedRegionLengthOutcome lm])
                    Some ({AcnFuncBodyResult.funcBody = fncBody; errCodes = [errCode]; localVariables = []; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=None; auxiliaries=[]; icdResult = refIcd; encOutcome = encOutcome}), us))
            | _ when not isContainingExternalField ->
                Some (DAstACN.createReferenceFunction_inline None r deps lm codec t o typeDefinition isValidFunc baseType us)
            | _ -> None  // ExternalField with params → specialized function below
        | None when o.resolvedType.acnParameters.Length = 0 ->
            Some (DAstACN.createReferenceFunction_inline None r deps lm codec t o typeDefinition isValidFunc baseType us)
        | _ ->
            // Named type alias wrapping another ReferenceType with extra args:
            // the inner ref will generate the specialized function at the same path.
            // Return inner ref's AcnFunction to avoid duplicate function definition.
            match o.resolvedType.Kind with
            | Asn1AcnAst.ReferenceType innerRef when innerRef.hasExtraConstrainsOrChildrenOrAcnArgs ->
                Some (baseType.getAcnFunction codec, us)
            | _ -> None  // has params → specialized function below

    match earlyReturn with
    | Some result -> result
    | None ->

        // --- Generate specialized function per reference site ---
        // ExternalField CONTAINING (with params) OR normal reference (with params)

        let baseTypeAcnFunction = baseType.getAcnFunction codec
        match baseTypeAcnFunction with
        | None -> None, us
        | Some baseAcnFunc ->

            let specFuncName =
                let candidate = siteFuncName r lm t.id + "_ACN" + (lm.lg.codecSuffix codec)
                // Disambiguate: if the base type's standalone function has the
                // same name, insert "_D" to avoid conflicting types in generated C.
                // This happens when a TAS name with dashes (e.g. MyPDU-a → MyPDU_a)
                // collides with a reference site path (e.g. MyPDU.a → MyPDU_a).
                // Note: baseFncName (computed at the top of createDeferredReferenceFunction
                // from getBaseFuncName) gives the TAS's standalone function name.
                // baseAcnFunc.funcName is None when the resolved type has acnParameters
                // (closure conversion), so we use baseFncName instead.
                if isContainingExternalField then
                    containingFuncName r lm codec t o
                elif baseFncName = candidate then
                    candidate.Replace("_ACN" + (lm.lg.codecSuffix codec), "_D_ACN" + (lm.lg.codecSuffix codec))
                else candidate

            let errCodeName = ToC ("ERR_ACN" + ((lm.lg.codecSuffix codec).ToUpper()) + "_" + ((t.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")))
            let errFieldPath = match t.id.AcnAbsPath |> Seq.skip 1 |> Seq.toList with [] -> "" | first :: rest -> (String.concat "." ((r.args.TypePrefix + first) :: rest)).Replace("#","elm")
            let us = match isContainingExternalField && Asn1AcnAstUtilFunctions.containingsAtSite o.resolvedType > 0 with true -> withCodeNamesOfContents codec baseType us | false -> us
            let errCode, ns1 = getNextValidErrorCode us errCodeName None errFieldPath

            let specP : CodegenScope = lm.lg.getParamType t codec
            let stripLocals = stripOwnParamLocals r deps lm o.resolvedType.acnParameters

            let ctx : DeferredRefCtx = {
                r              = r
                deps           = deps
                lm             = lm
                codec          = codec
                t              = t
                o              = o
                typeDefinition = typeDefinition
                isValidFunc    = isValidFunc
                refIcd         = refIcd
                emittedValidatorOutcomes = us.emittedValidatorOutcomes
                mappedFieldErrCodes = us.acnMappedFieldEncodeErrCodes
            }

            // Generate body content — dispatched on the 3-way match.  Each branch
            // returns an AcnFuncBodyResult-shaped record + new State.
            // cycle b4b: the body of a specialised function (no entry validation, no Pre): no call in it is proved by
            // validator contracts (State.inSpecialisedBody, read by encodeCallTarget)
            let bodyResult, ns2 =
                let ns1s = {ns1 with inSpecialisedBody = true}
                let bodyResult, ns2 =
                    match isContainingExternalField, baseAcnFunc.funcName.IsNone with
                    | true, true  -> buildContainingClosureBody    ctx specP errCode baseAcnFunc stripLocals ns1s
                    | true, false -> buildContainingStandaloneBody ctx specP errCode baseFncName ns1s
                    | _           -> buildNormalReferenceBody      ctx specP          baseAcnFunc stripLocals ns1s
                bodyResult, {ns2 with inSpecialisedBody = ns1.inSpecialisedBody}

            // A parameterized CHOICE may use one size parameter for each
            // alternative's CONTAINING region. Exactly one alternative is
            // encoded, so the CHOICE boundary is the containing region and
            // must measure/limit it. The selected child's referenced type has
            // no explicit ACN argument of its own, so it cannot do this work.
            // q/issues.md Issue 141: the region's kind (OCTET / BIT) is the CHOICE's containingRegion (front end,
            // Asn1AcnAstUtilFunctions.choiceContainingRegion), the rule the CHOICE's sizes follow; the size dependency
            // found here must be on the same parameter with the same kind (the last CONTAINING alternative's), else the
            // sizes and the code disagree (a compiler bug, made loud)
            let choiceRegion =
                match isContainingExternalField, ctx.o.resolvedType.Kind, findContainingSizeParamInfo ctx.deps ctx.o with
                | false, Asn1AcnAst.Asn1TypeKind.Choice ch, found ->
                    match found, ch.containingRegion with
                    | Some (sizePrm, containing), Some (regionPrmName, octOrBitStr)
                            when regionPrmName = sizePrm.name && containing.encodingOptions.Value.octOrBitStr = octOrBitStr ->
                        Some (ch, sizePrm, octOrBitStr)
                    | None, None -> None
                    | Some (sizePrm, _), Some _
                    | Some (sizePrm, _), None ->
                        raise (BugErrorException (sprintf "CONTAINING region of the CHOICE %s: the size parameter %s or its region kind is not the CHOICE's region (Choice.containingRegion)" ctx.t.id.AsString sizePrm.id.AsString))
                    | None, Some (regionPrmName, _) ->
                        raise (BugErrorException (sprintf "CONTAINING region of the CHOICE %s: no size dependency for its region parameter %s (Choice.containingRegion)" ctx.t.id.AsString regionPrmName))
                | _ -> None
            let bodyResult =
                match choiceRegion with
                | Some (ch, sizePrm, regionKind) ->
                    // Some alternative's contents use 'size deduced' (Ada decodes
                    // the region from a stream limited to it).
                    let bDeducedContent =
                        ch.children |> List.exists (fun c ->
                            match c.Type.Kind with
                            | Asn1AcnAst.Asn1TypeKind.ReferenceType rf when rf.encodingOptions.IsSome ->
                                Asn1AcnAstUtilFunctions.isLiveDeduced rf.resolvedType
                            | _ -> false)
                    // ASN1SCC-COV-010 only when the contents of every alternative end with the region
                    let bDeducedEveryAlternative =
                        ch.children |> List.forall (fun c ->
                            match c.Type.Kind with
                            | Asn1AcnAst.Asn1TypeKind.ReferenceType rf when rf.encodingOptions.IsSome ->
                                Asn1AcnAstUtilFunctions.isLiveDeduced rf.resolvedType
                            | _ -> false)
                    let detParamName = DAstACN.getAcnDeterminantName sizePrm.id
                    let patchFnName, soNBits, sValue, mappingDeclarations, guardedPatch =
                        containingSizePatchDet ctx.r ctx.lm ctx.deps ctx.codec ctx.mappedFieldErrCodes sizePrm.id (fun () ->
                            failwithf "BUG: missing PatchDet function for CONTAINING CHOICE parameter %s" sizePrm.id.AsString)
                    // coverage step 14q: no check of the body's result when it cannot fail
                    let soNoCheckNote = encodeNoCheckNote ctx.lm ctx.codec bodyResult.encOutcome
                    let soGuardedPatch = containingGuardedPatch ctx sizePrm soNoCheckNote guardedPatch errCode.errCodeName
                    let wrappedBody =
                        match regionKind with
                        | CommonTypes.ContainedInOctString ->
                            // cycle 15e: the padding decided by the residues of the CHOICE body (RegionPadding)
                            let padding = RegionPadding.choiceRegionPadding ctx.r ctx.o.resolvedType ch sizePrm.name (choiceRegionFixedOctets ctx.o.resolvedType ch)
                            ctx.lm.acn.octet_string_containing_deferred_wrapper
                                bodyResult.funcBody detParamName patchFnName sValue soNBits errCode.errCodeName bDeducedContent (containingSizePatchCannotFail ctx sizePrm)
                                (RegionPadding.padFixedOctets padding)
                                (pastRegionExemption bDeducedEveryAlternative) soNoCheckNote (choiceRegionMax ctx.o.resolvedType regionKind) (RegionPadding.padResidues padding) soGuardedPatch ctx.codec
                        | CommonTypes.ContainedInBitString ->
                            ctx.lm.acn.bit_string_containing_deferred_wrapper
                                bodyResult.funcBody detParamName patchFnName sValue soNBits errCode.errCodeName (containingSizePatchCannotFail ctx sizePrm) (pastRegionExemption bDeducedEveryAlternative) soNoCheckNote (choiceRegionMax ctx.o.resolvedType regionKind) soGuardedPatch ctx.codec
                    { bodyResult with
                        funcBody = wrappedBody
                        // the end of the region reads the body's result (q/issues.md Issue 63) unless it cannot fail (14q)
                        encOutcome = EncodeOutcome.seq2 bodyResult.encOutcome (containingRegionEndOutcome ctx sizePrm soNoCheckNote)
                        userDefinedFunctions = bodyResult.userDefinedFunctions @ mappingDeclarations }
                | _ -> bodyResult

            // Step 3: build the specialized function's deferred formal params.
            let deferredFormalParams, deferredParamNames =
                buildSpecializedFormalParams ctx o.resolvedType.acnParameters

            // Step 2b: append PatchDet calls (encode only) onto the body.
            // cycle 15t-b2: bProved = the function gets a contract (its first patches asserted)
            let buildFinalBody (bProved: bool) =
                let body, bPatchGuarded, mappingDeclarations, patchCheck, patchIndexes, proofInfo =
                    appendPatchDetCalls ctx specP
                        isContainingExternalField (not baseAcnFunc.funcName.IsNone) bodyResult.encOutcome bProved bodyResult.funcBody
                // coverage step 12b: the PatchDet calls write the result (they may fail); after a body that may fail
                // they are nested under its check (Issue 48), after one that cannot fail they follow it unchecked, so
                // the body's writes before them are overwritten
                let encOutcome =
                    // a patch under the checks of its consumer's path (q/issues.md Issue 50) may not run
                    // cycle g101-c: an unguarded block of first patches of single formals ends on the first patch of one
                    // of them (PatchProofInfo.firstPatchRefs)
                    let patch =
                        match bPatchGuarded with
                        | false ->
                            {ctx.lm.lg.encodeTemplateOutcome (EncDeferredPatch patchCheck) with
                                provedEnd = proofInfo.firstPatchRefs |> Option.map (List.map (fun n -> {name = n; isLocal = false}))}
                        | true  -> EncodeOutcome.conditional (ctx.lm.lg.encodeTemplateOutcome (EncDeferredPatch patchCheck))
                    let b = bodyResult.encOutcome
                    // cycle g101-c (review F4): the function's proved end (provedEnd) only when its unguarded block of
                    // first patches is its last write on every path (the closed list of ASN1SCC-COV-013): not without
                    // patches, not after a body that may fail (its failure would end the function)
                    match body = bodyResult.funcBody, b.canFail, b.writes, patch.writes with
                    | true, _, _, _                                     -> {b with provedEnd = None}
                    | false, true, _, _                                 -> {EncodeOutcome.seq2 b patch with provedEnd = None}
                    // a body that cannot fail and writes nothing: the patches follow it unchecked (C unchecked patches
                    // write nothing either, step 14e E1)
                    | false, false, NoWrite, NoWrite                    -> EncodeOutcome.normalise {canFail = patch.canFail; writes = NoWrite; callee = None; assumed = patch.assumed || b.assumed; canFailMaster = patch.canFailMaster || b.canFailMaster; provedEnd = None}
                    | false, false, NoWrite, AlwaysWrites               -> EncodeOutcome.normalise {canFail = patch.canFail; writes = AlwaysWrites; callee = None; assumed = patch.assumed || b.assumed; canFailMaster = patch.canFailMaster || b.canFailMaster; provedEnd = patch.provedEnd}
                    | false, false, NoWrite, _                          -> EncodeOutcome.normalise {canFail = patch.canFail; writes = WritesUnknown; callee = None; assumed = patch.assumed || b.assumed; canFailMaster = patch.canFailMaster || b.canFailMaster; provedEnd = None}
                    // a body that cannot fail and writes the result: joined by JoinItemsCannotFail, which reads it
                    | false, false, (AlwaysWrites | SometimesWrites | ReadsFirst | WritesUnknown), AlwaysWrites -> EncodeOutcome.seq2 b patch
                    | false, false, (AlwaysWrites | SometimesWrites | ReadsFirst | WritesUnknown), (NoWrite | SometimesWrites | ReadsFirst | WritesUnknown) ->
                        {EncodeOutcome.seq2 b patch with provedEnd = None}
                { bodyResult with funcBody = body; encOutcome = encOutcome
                                  userDefinedFunctions = bodyResult.userDefinedFunctions @ mappingDeclarations
                                  // the indexes of the patch loops (Issue 124); declared once with the body's own
                                  localVariables = bodyResult.localVariables @ patchIndexes }, proofInfo

            // cycle 15t-b2 (George B, Fable C1): the contract of the specialised encoder (Ada). Callee side: its body
            // cannot fail without an assumption (contracted calls, RTL parts), every formal is patched here by its first
            // patch (no formal passed on, no loop), the value of a string size patch is bounded by the site's validation,
            // and no pragma Assume is left in the body (a 14q3 leaf re-check is not a fact under a Post: Fable C4).
            // Caller side: the encoder of the type assignment holding the site proves the Pre at the call
            // (specialisedEncodeSiteContexts), and every specialised site encoded before it there is contracted.
            let encodeContractContext =
                match codec, lm.lg.specialisedEncoderContracts, us.inSpecialisedBody, isContainingExternalField, choiceRegion, t.id.ToScopeNodeList with
                | Encode, true, false, false, None, (MD modName) :: (TA tasName) :: _
                        when not bodyResult.encOutcome.canFail && not bodyResult.encOutcome.assumed ->
                    match (specialisedEncodeSiteContexts r deps modName tasName).TryFind t.id.AsString with
                    | Some c -> c.ok && c.earlier |> List.forall us.specialisedEncodeContracts.Contains
                    | None   -> false
                | _ -> false
            let finalBody, soEncContract =
                let fb0, info = buildFinalBody false
                // review F1: a function whose own validity call can fail (a site with constraints of its own) states no
                // success; the same predicate gives its call's outcome (specialisedValidityCanFail)
                match encodeContractContext && not (specialisedValidityCanFail ctx fb0) && info.allFirstDirect
                      && Set.ofList (info.refs |> List.map (fun (n, _, _) -> n)) = Set.ofList deferredParamNames with
                | false -> fb0, None
                | true  ->
                    // the validator the site's validation calls (the caller's entry validation checked it, cycle b4b)
                    let validator =
                        us.siteValidatorCalls.TryFind t.id.AsString |> Option.map (fun v ->
                            match v.StartsWith (ToC t.id.ModName + ".") with
                            | true  -> v.Substring ((ToC t.id.ModName).Length + 1)
                            | false -> v)
                    // the body also relies on the site's validation when it calls the body of a type assignment's
                    // encoder (14q4 `_Body_aux`, whose Pre requires its validator; encodeCallTarget chose it because the
                    // validation of this site covers it): the site's validator Post states it (b4a)
                    let callsEncodeBody =
                        us.encodeBodies |> Map.exists (fun _ b -> fb0.funcBody.Contains (b.bodyFuncName + "_aux("))
                    let needsValidation = info.readsStringSize || callsEncodeBody
                    match needsValidation, validator with
                    | true, None -> fb0, None
                    | _ ->
                        let fb1, _ = buildFinalBody true
                        match fb1.funcBody.Contains "pragma Assume" with
                        | true  -> fb0, None
                        | false ->
                            fb1, Some { maxBits = t.acnMaxSizeInBits; refs = info.refs
                                        validator = (match needsValidation with true -> validator | false -> None) }

            // cycle 15g-b1 (U4): the body checks a CONTAINING region before the contents (the external-size wrappers of
            // buildContainingClosureBody when it found the size parameter, buildContainingStandaloneBody, the CHOICE region)
            let bRegionCheck =
                match isContainingExternalField, baseAcnFunc.funcName.IsNone, choiceRegion with
                | true, true, _     -> (findContainingSizeParam ctx.deps ctx.o).IsSome
                | true, false, _    -> true
                | false, _, Some _  -> true
                | false, _, None    -> false

            // Step 4: emit the specialized function (def + body) into auxiliaries.
            let allAuxiliaries =
                emitSpecializedFunctionDecl
                    ctx specP [errCode] bRegionCheck
                    specFuncName deferredFormalParams deferredParamNames soEncContract finalBody

            // Step 5: build the caller's funcBody, record the cross-TAS call,
            // and wrap into an AcnFunction.
            // Issue 307: the contents of a CONTAINING run inline in this specialised function (buildContainingClosureBody)
            // start at its call; a standalone contents function is called by the region template, which sets the origin
            // around that call itself; a CHOICE region's contents start in its alternatives' functions
            let contentsOrigin =
                match isContainingExternalField, baseAcnFunc.funcName.IsNone with
                | true, true   -> ContentsStartAtCall
                | true, false  -> NoContentsStart
                | false, _     -> NoContentsStart
            // cycle 15t-b2: a contracted specialised encoder is called like an encoder whose contract states its success
            // (the caller asserts it); the site is recorded for the later sites of the same function
            let callOutcome, ns2 =
                match soEncContract with
                | Some _ ->
                    let master = specialisedCallOutcome ctx specFuncName finalBody
                    EncodeOutcome.callWithMaster specFuncName false master.canFailMaster,
                    {ns2 with specialisedEncodeContracts = ns2.specialisedEncodeContracts.Add t.id.AsString}
                | None   -> specialisedCallOutcome ctx specFuncName finalBody, ns2
            // the names of the codes that the specialised function declares are taken, also when an embedded-length CONTAINING in its body
            // returned an older state (makeContainingFuncBody, Issue 222): else the reference below declares one of them again (Issues 320, 438)
            let ns2 = withDeclaredCodeNames finalBody ns2
            buildCallerWrapper ctx contentsOrigin specFuncName allAuxiliaries finalBody.userDefinedFunctions callOutcome ns2


// ---------------------------------------------------------------------------
//  Dispatch: createSequenceFunction
// ---------------------------------------------------------------------------

/// Replaces DAstACN.createSequenceFunction at the call site.
/// When acnDeferred is false, delegates to the original inline version.
/// When acnDeferred is true, calls the deferred version.
let createSequenceFunction
        (r:Asn1AcnAst.AstRoot)
        (deps:Asn1AcnAst.AcnInsertedFieldDependencies)
        (lm:LanguageMacros)
        (codec:CommonTypes.Codec)
        (t:Asn1AcnAst.Asn1Type)
        (o:Asn1AcnAst.Sequence)
        (typeDefinition:TypeDefinitionOrReference)
        (isValidFunc: IsValidFunction option)
        (children:SeqChildInfo list)
        (acnPrms:DastAcnParameter list)
        (us:State) =
    match r.args.acnDeferred with
    | true  -> createDeferredSequenceFunction r deps lm codec t o typeDefinition isValidFunc children acnPrms us
    | false -> DAstACN.createSequenceFunction_inline r deps lm codec t o typeDefinition isValidFunc children acnPrms None us


// ---------------------------------------------------------------------------
//  Dispatch: createReferenceFunction
// ---------------------------------------------------------------------------

/// Replaces DAstACN.createReferenceFunction at the call site.
/// When acnDeferred is false, delegates to the original inline version.
/// When acnDeferred is true, calls the deferred version.
let createReferenceFunction
        (r:Asn1AcnAst.AstRoot)
        (deps:Asn1AcnAst.AcnInsertedFieldDependencies)
        (lm:LanguageMacros)
        (codec:CommonTypes.Codec)
        (t:Asn1AcnAst.Asn1Type)
        (o:Asn1AcnAst.ReferenceType)
        (typeDefinition:TypeDefinitionOrReference)
        (isValidFunc: IsValidFunction option)
        (baseType:Asn1Type)
        (us:State) =
    match r.args.acnDeferred with
    | true  -> createDeferredReferenceFunction r deps lm codec t o typeDefinition isValidFunc baseType us
    | false ->
        // Issue 513: the contents of a CONTAINING with an ACN specification of its own. An OCTET STRING with a size field has them in place.
        let hasOwnFunction =
            lm.lg.legacyContainingSiteFunctions && o.contentsSpecOverride &&
                match o.encodingOptions with
                | None      -> false
                | Some eo   ->
                    match eo.acnEncodingClass, eo.octOrBitStr with
                    | Asn1AcnAst.SZ_EC_FIXED_SIZE, _ | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _, _ | Asn1AcnAst.SZ_EC_ExternalField _, CommonTypes.ContainedInBitString -> true
                    | Asn1AcnAst.SZ_EC_ExternalField _, CommonTypes.ContainedInOctString | Asn1AcnAst.SZ_EC_TerminationPattern _, _ | Asn1AcnAst.SZ_EC_Deduced, _ -> false
        let siteFunction =
            match hasOwnFunction, baseType.getAcnFunction codec with
            | true, Some baseAcnFunc ->
                // a consumer inside the contents of a field outside them
                let inside (ReferenceToType path) = let (ReferenceToType site) = t.id in path.Length > site.Length && List.take site.Length path = site
                let needsField = deps.acnDependencies |> List.exists (fun d -> inside d.asn1Type && not (inside d.determinant.id))
                match not o.acnArguments.IsEmpty || not o.resolvedType.acnParameters.IsEmpty || needsField with
                | true  -> raise (SemanticError ((match t.acnLocation with Some l -> l | None -> o.tasName.Location), containingSpecNeedsArguments r o))
                | false -> Some (containingSiteFunction r deps lm codec t o typeDefinition isValidFunc (AcnReference.buildReferenceIcdArgAux r t o baseType) baseAcnFunc)
            | true, None | false, _ -> None
        DAstACN.createReferenceFunction_inline siteFunction r deps lm codec t o typeDefinition isValidFunc baseType us

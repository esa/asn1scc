module AcnSequence

open System.Globalization

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language

open AcnHelpers
open AcnExpression
open AcnExternalField
open AcnPrimitives


/// How the parts of a decoder are joined (coverage step 10b): by their outcome (Ada, DecodeOutcome.fs), or with a
/// success check after every part (the other languages; an Ada SEQUENCE with a pre-decoding function).
type private JoinMode =
    | OutcomeJoins
    | CheckEveryPart

type private SequenceChildStmt = {
    body: string option
    lvs: LocalVariable list
    errCodes: ErrorCode list
    userDefinedFunctions : UserDefinedFunction list
    icdComments : string list
}
type private SequenceChildState = {
    us: State
    childIx: bigint
    uperAccBits: bigint
    acnAccBits: bigint
    // coverage step 12e: NestingScope.checkedSelectors for the next children (those of the parent plus the CHOICE
    // selectors checked by the determinant updates of the previous children)
    checkedSelectors: (string * string) list
}
type private SequenceChildResult = {
    stmts: SequenceChildStmt list
    resultExpr: string option
    existVar: string option
    props: SequenceChildProps
    auxiliaries: string list
    icdResult : ((IcdRow list) * (IcdTypeAss list))
    bsReferenced: bool      // the child's code uses the bitstream (e.g. a call of a NULL type's codec)
    encOutcome: EncodeOutcome   // coverage step 12b: the child's encode part (all its statements)
    valReferenced: bool         // coverage step 14p: the child's code (or its presence handling) may read the value
} with
    member this.joinedBodies (lm:LanguageMacros) (codec:CommonTypes.Codec): string option =
        this.stmts |> List.choose (fun s -> s.body) |> nestChildItems lm codec

// All the state that handleSequenceChild needs but is naturally constant
// across the foldMap over the SEQUENCE children.  Threading these through
// a record (instead of capturing 12+ outer bindings via a nested closure)
// makes the per-child handler readable as a top-level function.
type private SequenceChildCtx = {
    r: Asn1AcnAst.AstRoot
    deps: Asn1AcnAst.AcnInsertedFieldDependencies
    lm: LanguageMacros
    codec: CommonTypes.Codec
    t: Asn1AcnAst.Asn1Type
    o: Asn1AcnAst.Sequence
    p: CodegenScope
    nestingScope: NestingScope
    bitStreamPositionsLocalVar: string
    hasOwnPostEncoding: bool
    // Incoming acnArgs of the enclosing SEQUENCE function — forwarded to
    // children's funcBodyAsSeqComp so an inner ReferenceType caller can
    // resolve its acnArguments against the parent's formal params (matches
    // the behaviour of Choice and SequenceOf).
    acnArgs: (AcnGenericTypes.RelativePath * AcnGenericTypes.AcnParameter) list
    icdAsn1Child: Asn1Child -> string list -> ((IcdRow list) * (IcdTypeAss list))
    icdAcnChild: AcnChild -> string list -> ((IcdRow list) * (IcdTypeAss list))
}

// Build the NestingScope for one child of a SEQUENCE.  Same recipe used
// by both the Asn1Child and the AcnChild branches.
// childName identifies the child within ctx.o.children so that the
// 'size deduced' trailing constant (total ACN bits of all components that
// follow this child, see Docs/deduced-size-spec.md) can be accumulated on
// top of the parent's own trailing constant.
let private mkChildNestingScope (ctx:SequenceChildCtx) (s:SequenceChildState) (childName:string) : NestingScope =
    let trailingAfterChild =
        let rec sumAfter found acc (cs:Asn1AcnAst.SeqChildInfo list) =
            match cs with
            | [] -> acc
            | c::rest ->
                let name, szBits =
                    match c with
                    | Asn1AcnAst.Asn1Child a -> a.Name.Value, a.Type.acnMaxSizeInBits
                    | Asn1AcnAst.AcnChild  a -> a.Name.Value, a.Type.acnMaxSizeInBits
                match found with
                | true  -> sumAfter true (acc + szBits) rest
                | false -> sumAfter (name = childName) acc rest
        sumAfter false 0I ctx.o.children
    {ctx.nestingScope with
        nestingLevel = ctx.nestingScope.nestingLevel + 1I
        nestingIx = ctx.nestingScope.nestingIx + s.childIx
        uperRelativeOffset = s.uperAccBits
        uperOffset = ctx.nestingScope.uperOffset + s.uperAccBits
        acnRelativeOffset = s.acnAccBits
        acnOffset = ctx.nestingScope.acnOffset + s.acnAccBits
        parents = (ctx.p, ctx.t) :: ctx.nestingScope.parents
        deducedTrailingBits = ctx.nestingScope.deducedTrailingBits + trailingAfterChild
        checkedSelectors = s.checkedSelectors
        // coverage cycle 15s: what the earlier siblings prove about the position before this child's own alignment
        acnAlignResidues = RegionPadding.alignResiduesBeforeChild ctx.r ctx.codec ctx.o.children childName
        parentSavePositionVar =
            match ctx.hasOwnPostEncoding with
            | true  -> Some ctx.bitStreamPositionsLocalVar
            | false -> ctx.nestingScope.parentSavePositionVar}

// Per-child handler for a regular ASN.1 SEQUENCE component.
let private handleAsn1Child
    (ctx:SequenceChildCtx)
    (s:SequenceChildState)
    (child:Asn1Child)
    (childInfo:SeqChildInfo)
    : SequenceChildResult * SequenceChildState =
    let lm = ctx.lm
    let codec = ctx.codec
    let p = ctx.p
    let t = ctx.t
    let o = ctx.o
    let r = ctx.r
    let deps = ctx.deps
    let us = s.us
    let soSaveBitStrmPosStatement = None
    let childNestingScope0 = mkChildNestingScope ctx s child.Name.Value

    let childTypeDef = child.Type.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules p.modName
    let childName = lm.lg.getAsn1ChildBackendName child
    let chFunc = child.Type.getAcnFunction codec
    let childSel = lm.lg.getSeqChild p.accessPath childName child.Type.isIA5String child.Optionality.IsSome
    let childP =
        let newArg = if lm.lg.usesWrappedOptional && childSel.isOptional && codec = Encode then childSel.asLast else childSel
        {p with accessPath = newArg}
    // coverage step 12e: an ALWAYS PRESENT child is encoded without the check of its exist flag, which guards the
    // updates that switched on the selectors inside it: they do not prove its switches
    let childNestingScope =
        match child.Optionality with
        | Some AlwaysPresent ->
            let prefix = childP.accessPath.joined lm.lg
            let inside (sel: string) = sel.StartsWith prefix && sel.Length > prefix.Length && not (System.Char.IsLetterOrDigit sel[prefix.Length] || sel[prefix.Length] = '_')
            {childNestingScope0 with checkedSelectors = childNestingScope0.checkedSelectors |> List.filter (fun (sel, _) -> not (inside sel))}
        | Some AlwaysAbsent | Some (Optional _) | None -> childNestingScope0
    let childContentResult, ns1 =
        match chFunc with
        | Some chFunc -> chFunc.funcBodyAsSeqComp {us with acnSequenceCheckedSelectors = []} ctx.acnArgs childNestingScope childP childName ctx.bitStreamPositionsLocalVar
        | None -> None, us
    // q/issues.md Issue 108 (rule R4): a component present when a BOOLEAN field is TRUE whose holder the value leaves
    // absent is not encoded: the field is not written, so the stream would decode the component absent. The guard is
    // emitted here, around the component's encoding, with the component's own error code (AbsentHolder.presenceEncodeGuard)
    // A component without bits (a NULL without pattern, an empty SEQUENCE) gets the guard alone: the stream cannot say
    // it is present either (the decoder reads the field FALSE).
    let childContentResult, presenceGuardErrCodes =
        match codec, lm.lg.encodeFailsWhenHolderAbsent, child.Optionality, chFunc with
        | Encode, true, Some (Optional {acnPresentWhen = Some (PresenceWhenBool _)}), Some chFunc ->
            let isDeferrable (ft: AcnInsertedType) = (lm.lg.getDeferredDetFunctions ft).IsSome
            match AbsentHolder.presenceEncodeGuard r deps isDeferrable child.Type.id, childContentResult with
            | AbsentHolder.NoGuard, _ -> childContentResult, []
            | guard, Some childContent ->
                Some (AcnFunctionWrapper.applyAbsentHolderGuard r deps lm codec child.Type.id guard chFunc.errCode.errCodeName ctx.acnArgs childNestingScope childContent),
                [chFunc.errCode]
            | _, None when childNestingScope.isStandaloneRender -> childContentResult, []
            | guard, None ->
                let noBits = {AcnFuncBodyResult.funcBody = lm.acn.acn_enc_absent_holder_no_bits (); errCodes = []; localVariables = []; userDefinedFunctions = []
                              bValIsUnReferenced = false; bBsIsUnReferenced = true; resultExpr = None; auxiliaries = []
                              icdResult = None; encOutcome = EncodeOutcome.noWrite}
                Some (AcnFunctionWrapper.applyAbsentHolderGuard r deps lm codec child.Type.id guard chFunc.errCode.errCodeName ctx.acnArgs childNestingScope noBits),
                [chFunc.errCode]
        | _ -> childContentResult, []
    // coverage step 12e: a mandatory SEQUENCE child encoded inline in this function ran its determinant updates on every
    // path that reaches the next children (a call of its own encoder leaves the list empty)
    // coverage step 14c3: in decode, the ENUMERATED determinants it decoded (ASN1SCC-COV-008)
    let checkedInChild =
        match codec, child.Optionality, child.Type.ActualType.Kind with
        | (Encode | Decode), None, Sequence _  -> ns1.acnSequenceCheckedSelectors
        | _                                    -> []

    //handle present-when acn property
    let presentWhenStmts, presentWhenLvs, presentWhenErrs, existVar, ns2 =
        match child.Optionality with
        | Some (Optional opt) ->
            match opt.acnPresentWhen with
            | None ->
                match codec with
                | Encode ->
                    // We do not need the `exist` variable for encoding as we use the child `exist` bit
                    None, [], [], None, ns1
                | Decode ->
                    let existVar = ToC (child._c_name + "_exist")
                    let lv = FlagLocalVariable (existVar, None)
                    None, [lv], [], Some existVar, ns1
            | Some (PresenceWhenBool _) ->
                match codec with
                | Encode -> None, [], [], None, ns1
                | Decode ->
                    let getExternalField (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) asn1TypeIdWithDependency =
                        let filterDependency (d:AcnDependency) =
                            match d.dependencyKind with
                            | AcnDepPresenceBool   -> true
                            | _                    -> false
                        getExternalField0 lm r deps asn1TypeIdWithDependency filterDependency false
                    let extField = getExternalField r deps child.Type.id
                    let body (p: CodegenScope) (existVar: string option): string =
                        assert existVar.IsSome
                        lm.acn.sequence_presence_optChild_pres_bool (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) childName existVar.Value codec
                    Some body, [], [], Some extField, ns1
            | Some (PresenceWhenBoolExpression exp)    ->
                let _errCodeName = ToC ("ERR_ACN" + ((lm.lg.codecSuffix codec).ToUpper()) + "_" + ((child.Type.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")) + "_PRESENT_WHEN_EXP_FAILED")
                let errFieldPath = match child.Type.id.AcnAbsPath |> Seq.skip 1 |> Seq.toList with [] -> "" | first :: rest -> (String.concat "." ((r.args.TypePrefix + first) :: rest)).Replace("#","elm")
                let errCode, ns1a = getNextValidErrorCode ns1 _errCodeName None errFieldPath
                let retExp = AcnExpression.acnExpressionToBackendExpression lm r.args o p exp
                let existVar =
                    if codec = Decode then Some (ToC (child._c_name + "_exist"))
                    else None
                let lv = existVar |> Option.toList |> List.map (fun v -> FlagLocalVariable (v, None))
                let body (p: CodegenScope) (existVar: string option): string =
                    lm.acn.sequence_presence_optChild_pres_acn_expression (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) childName retExp existVar errCode.errCodeName codec
                Some body, lv, [errCode], existVar, ns1a
        | _ -> None, [], [], None, ns1

    // Build ACN parameters for child call sites (e.g. nLen=a3).
    // AcnDepRefTypeArgument deps map formal ACN parameters to their call-site values.
    // AcnDepChoiceDeterminant deps (decode only) pass the enum discriminant to CHOICE
    // decode functions so the correct branch can be selected.
    // Deduplicated by param name so TAS formal params are not emitted twice.
    let acnParamsForTemplate =
        deps.acnDependencies
        |> List.filter(fun d ->
            d.asn1Type = child.Type.id &&
            match d.dependencyKind with
            | AcnDepRefTypeArgument _ -> true
            | AcnDepChoiceDeterminant _ -> codec = Decode
            | _ -> false)
        |> List.choose(fun d ->
            let targetParamName =
                match d.dependencyKind with
                | AcnDepRefTypeArgument param -> param.c_name
                | AcnDepChoiceDeterminant _ ->
                    match d.determinant with
                    | AcnChildDeterminant acnCh -> getAcnDeterminantName acnCh.id
                    | AcnParameterDeterminant paramDet -> paramDet.c_name
                | _ ->
                    match d.determinant with
                    | AcnChildDeterminant acnCh -> acnCh.c_name
                    | AcnParameterDeterminant paramDet -> paramDet.c_name
            match d.determinant with
            | AcnChildDeterminant acnCh ->
                let varName = getAcnDeterminantName acnCh.id
                let valueExpr =
                    match codec with
                    | Decode ->
                        match acnCh.Type with
                        | AcnReferenceToIA5String _ ->
                            let parentId = p.accessPath.asIdentifier lm.lg
                            $"{parentId}_{varName}"
                        | _ -> varName
                    | Encode -> varName
                Some $"{targetParamName}={valueExpr}"
            | AcnParameterDeterminant paramDet ->
                let paramInScope = t.acnParameters |> List.exists (fun pp -> pp.c_name = paramDet.c_name)
                match codec, paramInScope with
                | Decode, true -> Some $"{targetParamName}={paramDet.c_name}"
                | _ -> None)
        |> List.distinctBy (fun s -> s.Split('=').[0])

    let bInlineRequired = lm.lg.isAcnInlineRequired t child.Type.id deps

    let childBody, childLvs, childUserDefFuncs, childErrs, childResultExpr, auxiliaries, ns3 =
        match childContentResult with
        | None ->
            // Copy-decoding expects to have a result expression (even if unused), so we pick the initExpression
            let childResultExpr =
                match codec, lm.lg.decodingKind with
                | Decode, Copy -> Some (child.Type.initFunction.initExpressionFnc ())
                | _ -> None
            match child.Optionality with
            | Some AlwaysPresent     ->
                let childBody (p: CodegenScope) (_: string option): string =
                    lm.acn.sequence_always_present_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) childName None childResultExpr childTypeDef soSaveBitStrmPosStatement true acnParamsForTemplate false None bInlineRequired codec
                Some childBody, [], [], [], childResultExpr, [], ns2
            | Some AlwaysAbsent when codec = Decode && lm.lg.decodingKind = InPlace ->
                // A child without ACN content (e.g. NULL) that the constraints make absent:
                // the decoder must still clear its presence flag, else the decoded value keeps
                // whatever the flag held and fails its WITH COMPONENTS check.
                let childBody (p: CodegenScope) (_: string option): string =
                    lm.acn.sequence_always_absent_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) childName "" childTypeDef soSaveBitStrmPosStatement true codec
                Some childBody, [], [], [], childResultExpr, [], ns2
            | _ -> None, [], [], [], childResultExpr, [], ns2
        | Some childContent ->
            let isPrimitiveType =
                match (lm.lg.getTypeDefinition child.Type.FT_TypeDefinition) with
                | FE_PrimitiveTypeDefinition t -> t.kind.IsPrimitiveReference2RTL
                | _ -> false
            let childBody (p: CodegenScope) (existVar: string option): string =
                let pp, _ = joinedOrAsIdentifier lm codec p
                match child.Optionality with
                | None ->
                    lm.acn.sequence_mandatory_child pp (lm.lg.getAccess p.accessPath) childName childContent.funcBody soSaveBitStrmPosStatement childTypeDef isPrimitiveType acnParamsForTemplate false None bInlineRequired codec
                | Some AlwaysAbsent ->
                    lm.acn.sequence_always_absent_child pp (lm.lg.getAccess p.accessPath) childName childContent.funcBody childTypeDef soSaveBitStrmPosStatement isPrimitiveType codec
                | Some AlwaysPresent ->
                    lm.acn.sequence_always_present_child pp (lm.lg.getAccess p.accessPath) childName (Some childContent.funcBody) childContent.resultExpr childTypeDef soSaveBitStrmPosStatement isPrimitiveType acnParamsForTemplate false None bInlineRequired codec
                | Some (Optional opt)   ->
                    assert (codec = Encode || existVar.IsSome)
                    match opt.defaultValue with
                    | None ->
                        lm.acn.sequence_optional_child pp (lm.lg.getAccess p.accessPath) childName childContent.funcBody existVar childContent.resultExpr childTypeDef soSaveBitStrmPosStatement isPrimitiveType acnParamsForTemplate false None bInlineRequired codec
                    | Some v ->
                        let defInit= child.Type.initFunction.initByAsn1Value childP (mapValue v).kind
                        lm.acn.sequence_default_child pp (lm.lg.getAccess p.accessPath) childName childContent.funcBody defInit existVar childContent.resultExpr childTypeDef soSaveBitStrmPosStatement isPrimitiveType false None bInlineRequired codec
            let lvs =
                match child.Optionality with
                | Some AlwaysAbsent -> []
                | _ -> childContent.localVariables
            // For non-primitive children in decode mode for Python, the template generates variables as
            // <parentId>_<childName>, so override resultExpr to match what the template generates.
            let adjustedResultExpr =
                let parentId = p.accessPath.asIdentifier lm.lg
                lm.lg.adjustChildDecodeResultExpr codec isPrimitiveType parentId childName childContent.resultExpr
            Some childBody, lvs, childContent.userDefinedFunctions, presenceGuardErrCodes @ childContent.errCodes, adjustedResultExpr, childContent.auxiliaries, ns2

    let optAux, theCombinedBody =
        if presentWhenStmts.IsNone && childBody.IsNone then [], None
        else
            let combinedBody (p: CodegenScope) (existVar: string option): string =
                ((presentWhenStmts |> Option.toList) @ (childBody |> Option.toList) |> List.map (fun f -> f p existVar)) |> Seq.StrJoin "\n"
            let soc = {SequenceOptionalChild.t = t; sq = o; child = child; existVar = existVar; p = {p with accessPath = childSel}; nestingScope = childNestingScope; childBody = combinedBody}
            let optAux, theCombinedBody = lm.lg.generateOptionalAuxiliaries r ACN soc codec
            optAux, Some theCombinedBody

    let stmts = {body = theCombinedBody; lvs = presentWhenLvs @ childLvs;  userDefinedFunctions=childUserDefFuncs; errCodes = presentWhenErrs @ childErrs; icdComments = []}
    let props = {info=childInfo.toAsn1AcnAst; sel=childSel; uperMaxOffset=s.uperAccBits; acnMaxOffset=s.acnAccBits}
    let icdResult = ctx.icdAsn1Child child stmts.icdComments
    // An ALWAYS ABSENT child only clears its presence flag: its codec is not emitted.
    let bsReferenced =
        match child.Optionality, childContentResult with
        | Some AlwaysAbsent, _              -> false
        | _, Some childContent              -> not childContent.bBsIsUnReferenced
        | _, None                           -> false
    // coverage step 12b: the present-when check (encode), then the child on the paths where it is present
    let encOutcome =
        let presentWhenOutcome =
            match presentWhenStmts, codec with
            | Some _, Encode -> [lm.lg.encodeTemplateOutcome EncPresentWhenCheck]
            | Some _, Decode
            | None, _        -> []
        let childOutcome =
            match child.Optionality, childContentResult with
            | _, None                           -> EncodeOutcome.noWrite
            | Some AlwaysAbsent, Some _         -> EncodeOutcome.noWrite     // only the presence flag
            | None, Some c
            | Some AlwaysPresent, Some c        -> c.encOutcome
            | Some (Optional _), Some c         -> EncodeOutcome.conditional c.encOutcome
        encodeOutcomeOf codec (EncodeOutcome.sequence (presentWhenOutcome @ [childOutcome]))
    let valReferenced =
        presentWhenStmts.IsSome || DAstUtilFunctions.presenceReadsVal child.Optionality ||
            // (14q: an ALWAYS ABSENT child encodes nothing)
            (match child.Optionality, childContentResult with
             | Some AlwaysAbsent, _ when codec = Encode -> false
             | _, Some c                                -> not c.bValIsUnReferenced
             | _, None                                  -> false)
    let res = {stmts=[stmts]; resultExpr=childResultExpr; existVar=existVar; props=props; auxiliaries=auxiliaries @ optAux; icdResult=icdResult; bsReferenced=bsReferenced; encOutcome=encOutcome; valReferenced=valReferenced}
    let newAcc = {us=ns3; childIx=s.childIx + 1I; uperAccBits=s.uperAccBits + child.uperMaxSizeInBits; acnAccBits=s.acnAccBits + child.acnMaxSizeInBits; checkedSelectors=checkedInChild @ s.checkedSelectors}
    res, newAcc

// Per-child handler for an ACN-inserted SEQUENCE component.
let private handleAcnChild
    (ctx:SequenceChildCtx)
    (s:SequenceChildState)
    (acnChild:AcnChild)
    (childInfo:SeqChildInfo)
    : SequenceChildResult * SequenceChildState =
    let lm = ctx.lm
    let codec = ctx.codec
    let p = ctx.p
    let us = s.us
    let soSaveBitStrmPosStatement = None
    let childNestingScope = mkChildNestingScope ctx s acnChild.Name.Value

    //handle updates
    // q/issues.md Issue 306: the local of an IA5String field is a character array (C `char t[N+1]`), as every ASN.1
    // string child is (`getSeqChild` / `getChChild` build them with ArrayElem): its address is its name. With a value
    // path C printed `(&(t))` (`char (*)[N+1]`) for the RTL calls that take the string by pointer (ASCII fixed /
    // internal length / null-terminated): a -Werror build error, legacy and --acn-v2. Ada ignores the selection kind.
    // q/issues.md Issue 352: the local sits at the SEQUENCE OF level of the enclosing SEQUENCE (localAtSameLevel), so
    // the character loop of a uPER-class string takes the next free index; a level-0 path reused the index of the
    // enclosing SEQUENCE OF loop (element code after the field indexed with the string length). The --acn-v2 decode
    // redirects of deferred fields (DAstACNDeferred) derive their scope from this one.
    let childP =
        match acnChild.Type with
        | AcnInsertedType.AcnReferenceToIA5String _ ->
            {CodegenScope.modName = p.modName; accessPath= p.accessPath.localAtSameLevel (getAcnDeterminantName acnChild.id) ArrayElem}
        | AcnInsertedType.AcnInteger _ | AcnInsertedType.AcnNullType _ | AcnInsertedType.AcnBoolean _
        | AcnInsertedType.AcnReferenceToEnumerated _ ->
            {CodegenScope.modName = p.modName; accessPath= p.accessPath.localAtSameLevel (getAcnDeterminantName acnChild.id) ByValue}

    // coverage step 12c: the update reports whether it sets the determinant on every path (then its encoding needs no
    // _is_initialized check) and what it writes
    let update =
        match codec, acnChild.funcUpdateStatement with
        | Encode, Some funcUpdateStatement -> Some (funcUpdateStatement.updateAcnChildFnc acnChild childNestingScope childP p false)
        | Encode, None
        | Decode, _                        -> None
    let bAlwaysInitialized =
        match lm.lg.acnDeterminantFlagModel, update with
        | FlagMaybeUninitialized, Some {init = AlwaysInitialized} -> true
        | FlagMaybeUninitialized, Some {init = MaybeUninitialized}
        | FlagMaybeUninitialized, None
        | FlagEveryDeterminant, _                                 -> false
    let updateStatement, ns1 =
        match codec with
        | Encode ->
            let lvs, errCodes, icdComments =
                match acnChild.funcUpdateStatement with
                | Some funcUpdateStatement -> funcUpdateStatement.localVariables, funcUpdateStatement.errCodes, funcUpdateStatement.icdComments
                | None                     -> [], [], []
            // the flag local: declared here, by the child that needs it (FlagEveryDeterminant: for every ACN child, below)
            let flagLv =
                match lm.lg.acnDeterminantFlagModel, bAlwaysInitialized, acnChild.Type with
                | FlagMaybeUninitialized, false, AcnNullType _  -> []
                | FlagMaybeUninitialized, false, _              ->
                    if lm.lg.usesWrappedOptional then [] else [BooleanLocalVariable(acnChild.c_name+"_is_initialized", Some lm.lg.FalseLiteral)]
                | FlagMaybeUninitialized, true, _
                | FlagEveryDeterminant, _, _                    -> []
            Some {body=update |> Option.map (fun u -> u.updateBody); lvs=lvs@flagLv; errCodes=errCodes; userDefinedFunctions = [];  icdComments=icdComments}, us
        | Decode -> None, us

    //acn child encode/decode
    // coverage step 12e: the encoding reads the determinant only after its update set it (bAlwaysInitialized: on every
    // path that reaches it; else under the _is_initialized flag that the update sets with it)
    let contentNestingScope =
        match update with
        | Some u when u.writesOnlyEnumItems -> {childNestingScope with checkedSelectors = (lm.lg.getValue childP.accessPath, "ASN1SCC-COV-005") :: childNestingScope.checkedSelectors}
        | Some _ | None                     -> childNestingScope
    let childContentResult = (acnChild.funcBody codec) [] contentNestingScope childP ctx.bitStreamPositionsLocalVar
    // the outcome of the determinant's own encoding (coverage step 12c)
    let childContentOutcome = childContentResult |> Option.map (fun c -> encodeOutcomeOf codec c.encOutcome)
    let childEncDecStatement, auxiliaries, ns2 =
        match childContentResult with
        | None              -> None, [], ns1
        | Some childContent ->
            let pp, _ = joinedOrAsIdentifier lm codec p
            let isPrimitiveType =
                match acnChild.Type with
                | AcnInteger _
                | AcnNullType _
                | AcnBoolean _ -> true
                | AcnReferenceToEnumerated _ -> true
                // cycle ch1: the field's own encoding (its constraints and ACN properties), not the one of the codec of its
                // typedef's class (only Python reads this flag)
                | AcnReferenceToIA5String _ -> true
            match codec with
            | Encode   ->
                match acnChild.Type with
                | AcnNullType _   ->
                    let childBody = Some (lm.acn.sequence_mandatory_child pp (lm.lg.getAccess p.accessPath) acnChild.c_name childContent.funcBody soSaveBitStrmPosStatement "" isPrimitiveType [] false None false codec)
                    Some {body=childBody; lvs=childContent.localVariables; userDefinedFunctions=childContent.userDefinedFunctions; errCodes=childContent.errCodes;icdComments=[]}, childContent.auxiliaries, ns1

                | _             ->
                    let _errCodeName         = ToC ("ERR_ACN" + ((lm.lg.codecSuffix codec).ToUpper()) + "_" + ((acnChild.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")) + "_UNINITIALIZED")
                    let errFieldPath = match acnChild.id.AcnAbsPath |> Seq.skip 1 |> Seq.toList with [] -> "" | first :: rest -> (String.concat "." ((ctx.r.args.TypePrefix + first) :: rest)).Replace("#","elm")
                    let errCode, ns1a = getNextValidErrorCode ns1 _errCodeName None errFieldPath
                    let childBody = Some (lm.acn.sequence_acn_child acnChild.c_name childContent.funcBody errCode.errCodeName soSaveBitStrmPosStatement isPrimitiveType bAlwaysInitialized codec)
                    Some {body=childBody; lvs=childContent.localVariables; userDefinedFunctions=childContent.userDefinedFunctions;  errCodes=errCode::childContent.errCodes; icdComments=[]}, childContent.auxiliaries, ns1a
            | Decode    ->
                let sType = acnChild.typeDefinitionBodyWithinSeq
                let decodeBody =
                    match acnChild.Type with
                    | AcnReferenceToIA5String _ -> lm.lg.acnStringFieldDecodeBody (lm.lg.getValue childP.accessPath) (pp + "_" + acnChild.c_name) sType childContent.funcBody
                    | AcnInteger _ | AcnNullType _ | AcnBoolean _ | AcnReferenceToEnumerated _ -> childContent.funcBody
                let childBody = Some (lm.acn.sequence_mandatory_child pp (lm.lg.getAccess p.accessPath) acnChild.c_name decodeBody soSaveBitStrmPosStatement sType isPrimitiveType [] false None false codec)
                Some {body=childBody; lvs=childContent.localVariables; userDefinedFunctions=childContent.userDefinedFunctions; errCodes=childContent.errCodes; icdComments=[]}, childContent.auxiliaries, ns1

    let stmts0 = (updateStatement |> Option.toList)@(childEncDecStatement |> Option.toList)
    // coverage step 12c: the encoding of the determinant follows its update by the update's outcome (no check after an
    // assignment; C: a check after the CHOICE switch, whose default arm sets ret = FALSE); with the flag check the part
    // writes ret / result on both arms
    let childEncOutcome =
        match bAlwaysInitialized, childContentOutcome with
        | true, Some o  -> o
        | true, None    -> EncodeOutcome.noWrite
        | false, _      -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
    let updOutcome = update |> Option.map (fun u -> u.updOutcome) |> Option.defaultValue EncodeOutcome.noWrite
    let stmts, partEncOutcome =
        match codec, lm.lg.acnDeterminantFlagModel, acnChild.Type with
        // coverage step 14b: an ACN NULL field has no update and no flag: the outcome of its encoding (a pattern)
        | Encode, FlagMaybeUninitialized, AcnNullType _     -> stmts0, (childContentOutcome |> Option.defaultValue EncodeOutcome.noWrite)
        | Encode, FlagEveryDeterminant, _
        | Decode, _, _                                      -> stmts0, EncodeOutcome.unknown
        | Encode, FlagMaybeUninitialized, _                 ->
            let parts =
                [(updateStatement |> Option.bind (fun u -> u.body), updOutcome); (childEncDecStatement |> Option.bind (fun c -> c.body), childEncOutcome)] |>
                List.choose (fun (b, o) -> b |> Option.map (fun b -> b, o))
            let joined = {body = nestEncodeParts lm parts; lvs = stmts0 |> List.collect (fun z -> z.lvs); errCodes = stmts0 |> List.collect (fun z -> z.errCodes);
                          userDefinedFunctions = stmts0 |> List.collect (fun z -> z.userDefinedFunctions); icdComments = stmts0 |> List.collect (fun z -> z.icdComments)}
            [joined], EncodeOutcome.sequence (parts |> List.map snd)
    let icdComments = stmts |> List.collect(fun z -> z.icdComments)
    // Note: uperMaxSizeBits and uperAccBits here do not make sense since we are in ACN
    let props = {info=childInfo.toAsn1AcnAst; sel=childP.accessPath; uperMaxOffset=s.uperAccBits; acnMaxOffset=s.acnAccBits}
    let icdResult = ctx.icdAcnChild acnChild icdComments
    let res =  {stmts=stmts; resultExpr=None; existVar=None; props=props; auxiliaries=auxiliaries; icdResult=icdResult; bsReferenced=childEncDecStatement.IsSome; encOutcome=partEncOutcome; valReferenced=true}
    // coverage step 12e: the CHOICE selectors the update rejected unless valid, for the CHOICEs encoded after it
    let checkedByUpdate = update |> Option.map (fun u -> u.checkedSelectors |> List.map (fun sel -> sel, "ASN1SCC-COV-004")) |> Option.defaultValue []
    // coverage step 14c3: the decoder of an ENUMERATED field assigns its local an item on every path that keeps ret TRUE
    // (a switch with an assignment per item and a failing default arm, or the item of a one-item type), for the CHOICE
    // decoded after it that switches on the local (ASN1SCC-COV-008). Not the switch-free encoding (-eee); in --acn-v2 a
    // deferred field has a dummy NULL type here and its CHOICE receives it as a parameter.
    let decodedSelectors =
        match codec, acnChild.Type, childEncDecStatement with
        | Decode, AcnReferenceToEnumerated e, Some _ when not (acnEnumEfficient ctx.r.args e.enumerated) ->
            [lm.lg.getValue childP.accessPath, "ASN1SCC-COV-008"]
        | Decode, (AcnReferenceToEnumerated _ | AcnInteger _ | AcnNullType _ | AcnBoolean _ | AcnReferenceToIA5String _), _
        | Encode, _, _ -> []
    let newAcc = {us=ns2; childIx=s.childIx + 1I; uperAccBits=s.uperAccBits; acnAccBits=s.acnAccBits + acnChild.Type.acnMaxSizeInBits; checkedSelectors=decodedSelectors @ checkedByUpdate @ s.checkedSelectors}
    res, newAcc

// Top-level dispatcher: hand the per-child work to the right helper based
// on whether the SEQUENCE component is an Asn1Child or an AcnChild.
let private handleSequenceChild
    (ctx:SequenceChildCtx)
    (s:SequenceChildState)
    (childInfo:SeqChildInfo)
    : SequenceChildResult * SequenceChildState =
    match childInfo with
    | Asn1Child child  -> handleAsn1Child ctx s child childInfo
    | AcnChild acnChild -> handleAcnChild ctx s acnChild childInfo

// Emit the uPER presence-bit statement for an optional ASN.1 child whose
// presence is *not* governed by an ACN `present-when` clause.  Returns
// `None` if the child has no uPER presence bit (mandatory, AlwaysPresent,
// AlwaysAbsent, or ACN-driven optional).
let private printPresenceBit
    (lm:LanguageMacros)
    (p:CodegenScope)
    (errCode:ErrorCode)
    (codec:CommonTypes.Codec)
    (joinMode:JoinMode)
    (child:Asn1Child)
    (existVar:string option) : string option =
    match child.Optionality with
    | Some (Optional opt) ->
        match opt.acnPresentWhen, joinMode with
        | None, OutcomeJoins ->
            // coverage step 10b: a presence bit cannot fail and leaves the error code alone (DecodeOutcome.fs)
            Some (lm.acn.sequence_presence_optChild_noErrCode
                    (p.accessPath.joined lm.lg)
                    (lm.lg.getAsn1ChildBackendName child)
                    existVar)
        | None, CheckEveryPart ->
            assert (codec = Encode || existVar.IsSome)
            Some (lm.acn.sequence_presence_optChild
                    (p.accessPath.joined lm.lg)
                    (lm.lg.getAccess p.accessPath)
                    (lm.lg.getAsn1ChildBackendName child)
                    existVar
                    errCode.errCodeName
                    codec)
        | Some _, _ -> None
    | _ -> None

// `fallbackEpilogue` (deferred-patching only): an extra block of C/Ada code
// that the deferred dispatcher injects at the end of the encode body to
// patch determinants whose consumer never executed.  Threaded as plain
// text instead of via a synthetic AcnChild — see DAstACNDeferred for
// the rationale.  The second item: comments appended after the whole body
// (coverage step 13c: the fallbacks omitted because a consumer patches the
// field on every path), outside the join chain, so that a comment is never
// the only content of an `if`.
/// An automatic test value is valid for the ACN encoding of a SEQUENCE when every ACN child
/// can be updated from the value during the encoding.
let isTestCaseValidForAcnChildren (children:SeqChildInfo list) (atc:AutomaticTestCase) =
    children |>
    List.choose(fun x -> match x with AcnChild z -> Some z | Asn1Child _ -> None) |>
    List.filter (fun acnChild -> match acnChild.Type with AcnNullType _ -> false | _ -> true) |>
    Seq.forall(fun acnChild ->
        match acnChild.funcUpdateStatement, acnChild.deferredTestCaseFnc with
        | Some funcUpdateStatement, _   -> (funcUpdateStatement.testCaseFnc atc).IsSome
        | None, Some testCaseFnc        -> (testCaseFnc atc).IsSome
        | None, None                    -> false)

/// q/issues.md Issue 108 (rule R4): an automatic test value whose map holds a dependent while a component holding its
/// determinant field is absent is not valid for the ACN encoding of the SEQUENCE seqId (its encoder rejects it, the 14d
/// tests check that), where the map can tell (AbsentHolder.holderAbsentChecks: inline components only).
let holderAbsentValid (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (seqId:ReferenceToType) : AutomaticTestCase -> bool =
    match lm.lg.encodeFailsWhenHolderAbsent with
    | false -> fun _ -> true
    | true  ->
        let isDeferrable (ft: AcnInsertedType) = (lm.lg.getDeferredDetFunctions ft).IsSome
        match AbsentHolder.holderAbsentChecks r deps isDeferrable seqId with
        | []     -> fun _ -> true
        | checks ->
            let present (atc:AutomaticTestCase) (id:ReferenceToType) =
                match atc.testCaseTypeIDsMap.TryFind id with
                | Some TcvComponentAbsent | None -> false
                | Some _                         -> true
            fun atc -> checks |> List.forall (fun (dependent, holders) -> not (present atc dependent) || holders |> List.forall (present atc))

let createSequenceFunction_inline (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Sequence) (typeDefinition:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (children:SeqChildInfo list) (_:DastAcnParameter list) (fallbackEpilogue:((CodegenScope -> string option * string list) * EncodeOutcome) option) (us:State)  =
    (*
        1. all Acn inserted children are declared as local variables in the encoded and decode functions (declaration step)
        2. all Acn inserted children must be initialized appropriately in the encoding phase
    *)
    // stg macros used only by the post-encoding / pre-decoding setup that
    // remains inside funcBody.  Per-child macros (sequence_mandatory_child,
    // sequence_optional_child, etc.) are now invoked via lm.acn.* directly
    // from handleAsn1Child / handleAcnChild.
    let sequence_call_post_encoding_function            = lm.acn.sequence_call_post_encoding_function
    let sequence_call_post_decoding_validator           = lm.acn.sequence_call_post_decoding_validator
    let sequence_save_bitStream_start                   = lm.acn.sequence_save_bitStream_start
    let bitStreamName                                   = lm.lg.bitStreamName
    let sequence_call_post_encoding_function_prototype  = lm.acn.sequence_call_post_encoding_function_prototype
    let sequence_call_post_decoding_validator_prototype = lm.acn.sequence_call_post_decoding_validator_prototype

    let acnChildren = children |>  List.choose(fun x -> match x with AcnChild z -> Some z | Asn1Child _ -> None)
    let asn1Children = children |>  List.choose(fun x -> match x with Asn1Child z -> Some z | AcnChild _ -> None)
    // Children covered by the uPER presence bit mask: only optionals whose
    // presence is NOT governed by an ACN present-when clause (same predicate
    // as nbPresenceBits in funcBody below). Bit numbers are 1-based, in wire order.
    let uperMaskChildren =
        asn1Children |>
        List.filter(fun c ->
            match c.Optionality with
            | Some(Optional opt) ->
                match opt.acnPresentWhen with
                | None   -> true
                | Some _ -> false
            | _ -> false)
    let sPresenceBitIndexMap  =
        uperMaskChildren |>
        List.mapi (fun i c -> (c.Name.Value, i + 1)) |>
        Map.ofList
    let uperPresenceMask =
        match uperMaskChildren with
        | [] -> []
        | _  ->
            let sBitToFieldMap = uperMaskChildren |> List.mapi (fun i c -> $"bit %d{i + 1} -> %s{c.Name.Value}") |> Seq.StrJoin ", "
            [{IcdRow.fieldName = "Presence Mask"; comments = [$"Presence bit mask (a set bit means the corresponding field is present): %s{sBitToFieldMap}"]; sPresent="always";sType=IcdPlainType "bit mask"; sConstraint=None; minLengthInBits = uperMaskChildren.Length.AsBigInt ;maxLengthInBits=uperMaskChildren.Length.AsBigInt;sUnits=None; rowType = IcdRowType.LengthDeterminantRow; idxOffset = None}]

    let icd_asn1_child (c:Asn1Child) (extra_comments:string list) : ((IcdRow list) * (IcdTypeAss list)) =
        let optionality =
            match c.Optionality with
            | None                -> "always"
            | Some(AlwaysAbsent ) -> "never"
            | Some(AlwaysPresent) -> "always"
            | Some(Optional  opt) ->
                match opt.acnPresentWhen with
                | None                                      -> $"when bit %d{sPresenceBitIndexMap[c.Name.Value]} of the Presence Mask is set"
                | Some(PresenceWhenBool relPath)            -> $"when %s{relPath.AsString} is true"
                | Some(PresenceWhenBoolExpression acnExp)   ->
                    // Render the condition in ACN syntax (as the user wrote it),
                    // not in target-language syntax.
                    let _, sAcnExp = AcnGenericCreateFromAntlr.printDebug acnExp
                    $"when %s{sAcnExp}"
        let comments = (c.Comments |> Seq.toList)@extra_comments
        //let isRef = match c.Type.Kind with ReferenceType _ -> true | _ -> false
        match c.Type.icdTas with
        | Some childIcdTas ->
            match childIcdTas.canBeEmbedded   with
            | true  ->
                // A component's own unit is set by its type's rows: a reference
                // (`deltaAngle DeltaAngle --{deg}--`) applies it in AcnReference.
                let chRows, _ = childIcdTas.createRowsFunc c.Name.Value optionality comments
                chRows, []
            | false ->
                let sType = TypeHash childIcdTas.hash
                let sConstraint = constraintsToIcdStr c.Type.ConstraintsAsn1Str
                [{IcdRow.fieldName = c.Name.Value; comments = comments; sPresent=optionality;sType=sType; sConstraint=sConstraint; minLengthInBits = c.Type.acnMinSizeInBits; maxLengthInBits=c.Type.acnMaxSizeInBits;sUnits=c.Type.unitsOfMeasure; rowType = IcdRowType.LengthDeterminantRow; idxOffset = None}], [childIcdTas]
        | None ->
            [], []

    let icd_acn_child (c:AcnChild) (extra_comments:string list) : ((IcdRow list) * (IcdTypeAss list))=
        let icdResult =
            let dummyNestingScope = NestingScope.init 0I 0I []
            let p : CodegenScope = {CodegenScope.modName = ""; accessPath = AccessPath.valueEmptyPath ""}
            let funcResult = c.funcBody Encode [] dummyNestingScope p "Dummy_body_bitstreamPositions"
            match funcResult with
            | None -> None
            | Some bodyResult -> bodyResult.icdResult
        match icdResult with
        | None -> [], []
        | Some icdArgAux ->
            icdArgAux.rowsFunc c.Name.Value "always" extra_comments



    // q/issues.md Issue 106: the decode locals of the fields that a size / CHOICE dependent may read while the component
    // holding them is absent start with their initial value (gnatprove flow sees the local initialised on the path that
    // skipped the holder; the dependent's guard makes the read exact); every other local is declared as before (a
    // BOOLEAN read by a present-when is set at the start of the enclosing SEQUENCE, below)
    let readWhenHolderAbsent =
        match codec, lm.lg.decodeFailsWhenHolderAbsent with
        | Decode, true          -> AbsentHolder.fieldsReadWhenHolderAbsent r deps
        | Decode, false
        | Encode, _             -> Set.empty
    let funcBody (us:State) (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) =
        let acnlocalVariablesCh =
            acnChildren |>
            List.filter(fun x -> match x.Type with AcnNullType _ -> false | _ -> true) |>
            List.collect(fun x ->
                let childLv =
                    match lm.lg.decodingKind, readWhenHolderAbsent.Contains x.id with
                    | InPlace, false -> [AcnInsertedChild(x.c_name, x.typeDefinitionBodyWithinSeq, x.initExpression)]
                    | InPlace, true  ->
                        [GenericLocalVariable {name = x.c_name; varType = x.typeDefinitionBodyWithinSeq; arrSize = None; isStatic = false; initExp = Some (decodeLocalInitExpr lm x)}]
                    | Copy, _        -> []
                match codec with
                | Encode ->
                    // coverage step 12c: with FlagMaybeUninitialized the child that needs the flag declares it (handleAcnChild)
                    let initLv =
                        match lm.lg.usesWrappedOptional, lm.lg.acnDeterminantFlagModel with
                        | true, _                       -> []
                        | false, FlagMaybeUninitialized -> []
                        | false, FlagEveryDeterminant   -> [BooleanLocalVariable(x.c_name+"_is_initialized", Some lm.lg.FalseLiteral)]
                    childLv@initLv
                | Decode -> childLv)

        let acnlocalVariablesPrms =
            match t.id.tasInfo with
            | Some  _ -> [] // if the encoding type is a top level type (i.e. TAS) then the encoding parameters are transformed into function parameters and not local variables.
            | None    -> [] // acnPrms |>  List.map(fun x -> AcnInsertedChild(x.c_name, x.typeDefinitionBodyWithinSeq))
        let acnlocalVariables = acnlocalVariablesCh @ acnlocalVariablesPrms
        //let acnParams =  r.acnParameters |> List.filter(fun  prm -> prm.ModName )

        let localVariables = acnlocalVariables
        let td = lm.lg.getSequenceTypeDefinition o.typeDef

        let hasOwnPostEncoding =
            o.acnProperties.postEncodingFunction.IsSome || o.acnProperties.preDecodingFunction.IsSome
        let bitStreamPositionsLocalVar =
            match hasOwnPostEncoding with
            | true  -> sprintf "bitStreamPositions_%s_%d" p.accessPath.lastIdOrArr (p.accessPath.SequenceOfLevel + 1)
            | false ->
                match nestingScope.parentSavePositionVar with
                | Some parentVar -> parentVar
                | None -> sprintf "bitStreamPositions_%s_%d" p.accessPath.lastIdOrArr (p.accessPath.SequenceOfLevel + 1)

        let localVariables, post_encoding_function, _, soSaveInitialBitStrmStatement =
            let bsPosStart = sprintf "bitStreamPositions_%s_start%d" p.accessPath.lastIdOrArr (p.accessPath.SequenceOfLevel + 1)
            match o.acnProperties.postEncodingFunction with
            | Some (PostEncodingFunction (modFncName, fncName)) when codec = Encode  ->
                let actualFncName =
                    match lm.lg.hasModules with
                    | false ->  ToC fncName.Value
                    | true ->
                        match modFncName with
                        | None -> lm.lg.constructCrossModuleFuncPrefix (ToC (r.args.mappingFunctionsModule.orElse "")) + ToC fncName.Value
                        | Some modFncName -> lm.lg.constructCrossModuleFuncPrefix (ToC modFncName.Value) + ToC fncName.Value

                let fncCall = sequence_call_post_encoding_function (lm.lg.getPointer p.accessPath) actualFncName bsPosStart bitStreamPositionsLocalVar
                let fncCallPrototype = sequence_call_post_encoding_function_prototype td.typeName actualFncName td.extension_function_positions

                let initialBitStrmStatement = sequence_save_bitStream_start bsPosStart codec
                [AcnInsertedChild(bitStreamPositionsLocalVar, td.extension_function_positions, ""); AcnInsertedChild(bsPosStart, bitStreamName, "")]@localVariables, Some (fncCall,fncCallPrototype), Some bitStreamPositionsLocalVar, Some initialBitStrmStatement
            | _ ->
                match o.acnProperties.preDecodingFunction with
                | Some (PreDecodingFunction (modFncName, fncName)) when codec = Decode  ->
                    let actualFncName =
                        match lm.lg.hasModules with
                        | false -> (ToC fncName.Value)
                        | true ->
                            match modFncName with
                            | None -> lm.lg.constructCrossModuleFuncPrefix (ToC (r.args.mappingFunctionsModule.orElse "")) + (ToC fncName.Value)
                            | Some modFncName -> lm.lg.constructCrossModuleFuncPrefix (ToC modFncName.Value) + (ToC fncName.Value)
                    let fncCall = sequence_call_post_decoding_validator (lm.lg.getPointer p.accessPath) actualFncName bsPosStart  bitStreamPositionsLocalVar
                    let fncCallPrototype = sequence_call_post_decoding_validator_prototype td.typeName actualFncName td.extension_function_positions
                    let initialBitStrmStatement = sequence_save_bitStream_start bsPosStart codec
                    [AcnInsertedChild(bitStreamPositionsLocalVar, td.extension_function_positions, ""); AcnInsertedChild(bsPosStart, bitStreamName, "")]@localVariables, Some (fncCall,fncCallPrototype), Some bitStreamPositionsLocalVar, Some initialBitStrmStatement
                | _ ->  localVariables, None, None, None

        // find acn inserted fields, which are not NULL types and which have no dependency.
        // For those fields we should generated no anc encode/decode function
        // Otherwise, the encoding function is wrong since an uninitialized value is encoded.
        let existsAcnChildWithNoUpdates =
            if r.args.acnDeferred then []
            else
                acnChildren |>
                List.filter (fun acnChild -> match acnChild.Type with AcnNullType _ -> false | _ -> acnChild.funcUpdateStatement.IsNone)
        let saveInitialBitStrmStatements = soSaveInitialBitStrmStatement |> Option.toList
        let nbPresenceBits = asn1Children |> List.sumBy (fun c ->
            match c.Optionality with
            | Some (Optional opt) -> if opt.acnPresentWhen.IsNone then 1I else 0I
            | _ -> 0I
        )
        let childCtx : SequenceChildCtx = {
            r = r; deps = deps; lm = lm; codec = codec
            t = t; o = o; p = p; nestingScope = nestingScope
            bitStreamPositionsLocalVar = bitStreamPositionsLocalVar
            hasOwnPostEncoding = hasOwnPostEncoding
            acnArgs = acnArgs
            icdAsn1Child = icd_asn1_child
            icdAcnChild = icd_acn_child
        }
        let (childrenStatements00: SequenceChildResult list), scs = children |> foldMap (handleSequenceChild childCtx) {us=us; childIx=nbPresenceBits; uperAccBits=nbPresenceBits; acnAccBits=nbPresenceBits; checkedSelectors=nestingScope.checkedSelectors}
        let ns = {scs.us with acnSequenceCheckedSelectors = scs.checkedSelectors}
        let childrenStatements0 = childrenStatements00 |> List.collect (fun xs -> xs.stmts)

        let joinMode =
            match codec, lm.lg.decodeReadFailureModel, o.acnProperties.preDecodingFunction with
            | Decode, ReadsCannotFail, None     -> OutcomeJoins
            | Decode, ReadsCannotFail, Some _
            | Decode, ReadsCanFail, _
            | Encode, _, _                      -> CheckEveryPart
        let presenceBits = ((List.zip children childrenStatements00)
            |> List.choose (fun (child, res) ->
                match child with
                | Asn1Child asn1 -> printPresenceBit lm p errCode codec joinMode asn1 res.existVar
                | AcnChild _ -> None))
        let seqProofGen =
            let children = childrenStatements00 |> List.map (fun xs -> xs.props)
            {SequenceProofGen.t = t; sq = o; sel = p.accessPath; acnOuterMaxSize = nestingScope.acnOuterMaxSize; uperOuterMaxSize = nestingScope.uperOuterMaxSize;
            nestingLevel = nestingScope.nestingLevel; nestingIx = nestingScope.nestingIx;
            uperMaxOffset = nestingScope.uperOffset; acnMaxOffset = nestingScope.acnOffset;
            acnSiblingMaxSize = nestingScope.acnSiblingMaxSize; uperSiblingMaxSize = nestingScope.uperSiblingMaxSize;
            children = children}
        let allStmts =
            let presenceBits = presenceBits |> List.map Some
            let children = childrenStatements00 |> List.map (fun s -> s.joinedBodies lm codec)
            presenceBits @ children
        let childrenStatements = lm.lg.generateSequenceChildProof r ACN allStmts seqProofGen codec

        let childrenLocalvars = childrenStatements0 |> List.collect(fun s -> s.lvs)
        let childrenUserDefFuncs = (childrenStatements0 |> List.collect(fun s -> s.userDefinedFunctions))@(post_encoding_function |> Option.map (fun (_,f) -> UserPostEncodingFunction f) |> Option.toList)
        let childrenExistVar = childrenStatements00 |> List.choose(fun res -> res.existVar)
        let childrenResultExpr = childrenStatements00 |> List.choose(fun res -> res.resultExpr)
        let childrenErrCodes = childrenStatements0 |> List.collect(fun s -> s.errCodes)
        let childrenAuxiliaries = childrenStatements00 |> List.collect (fun s -> s.auxiliaries)

        let resultExpr, seqBuild=
            match codec, lm.lg.decodingKind with
            | Decode, Copy ->
                // If we are Decoding with Copy decoding kind, then all children `resultExpr`
                // must be defined as well (i.e. we must have the same number of `resultExpr` as children)
                // assert (childrenResultExpr.Length = asn1Children.Length)
                assert (childrenResultExpr.Length = asn1Children.Length)
                let existSeq =
                    if lm.lg.usesWrappedOptional || childrenExistVar.IsEmpty || not lm.lg.needsExistSequence then []
                    else
                        let existTd = (lm.lg.getSequenceTypeDefinition o.typeDef).exist
                        [lm.init.initSequenceExpr existTd childrenExistVar []]
                let resultExpr = p.accessPath.asIdentifier lm.lg
                Some resultExpr, [lm.uper.sequence_build resultExpr (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules p.modName) p.accessPath.isOptional (existSeq@childrenResultExpr)]
            | _ -> None, []
        let proof = lm.lg.generateSequenceProof r ACN t o nestingScope p.accessPath codec
        let aux = lm.lg.generateSequenceAuxiliaries r ACN t o nestingScope p.accessPath codec
        // cycle 15t-b2: and the outcome of the epilogue's code (DAstACNDeferred: unknown unless it is fallbacks alone, Ada)
        let fallbackStmts, trailingComments, fallbackOutcome =
            match codec, fallbackEpilogue with
            | Encode, Some (makeCode, outcome) ->
                let code, comments = makeCode p
                Option.toList code, comments, outcome
            | _ -> [], [], EncodeOutcome.unknown
        // coverage step 12b: the outcome of each part of allStmts (presence bits, then one part per child)
        let partEncOutcomes =
            (presenceBits |> List.map (fun _ -> lm.lg.encodeTemplateOutcome EncPresenceBits)) @
            (childrenStatements00 |> List.map (fun c -> c.encOutcome))
        let bodyEncOutcome =
            let present = List.zip allStmts partEncOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun _ -> o))
            let before = saveInitialBitStrmStatements |> List.map (fun _ -> lm.lg.encodeTemplateOutcome EncRtlWritesOnly)
            let after = (fallbackStmts |> List.map (fun _ -> fallbackOutcome)) @ (((post_encoding_function |> Option.map fst |> Option.toList)@seqBuild@proof) |> List.map (fun _ -> EncodeOutcome.unknown))
            encodeOutcomeOf codec (EncodeOutcome.sequence (before @ present @ after))
        let seqContent =
            match joinMode with
            | OutcomeJoins ->
                // coverage step 10b: no check after a part that cannot fail (DecodeOutcome.fs); presence bits first,
                // then one part per child (its own statements keep their checks)
                let partOutcomes =
                    (presenceBits |> List.map (fun _ -> AlwaysSucceeds WritesResult)) @
                    (children |> List.map (fun c ->
                        match c with
                        | AcnChild acn   ->
                            // coverage step 14c2b: the outcome of the field's read (DecodeOutcome.acnInsertedFieldPart), from
                            // the Asn1AcnAst field: in --acn-v2 the DAst child of a deferred field carries a dummy NULL type
                            match o.children |> List.tryPick (fun x -> match x with Asn1AcnAst.AcnChild a when a.id = acn.id -> Some a.Type | Asn1AcnAst.AcnChild _ | Asn1AcnAst.Asn1Child _ -> None) with
                            | Some acnType -> fst (DecodeOutcome.acnInsertedFieldPart r lm acnType)
                            | None         -> MayFail
                        | Asn1Child asn1 ->
                            match DecodeOutcome.acnChildPart r deps lm asn1.Optionality asn1.Type.toAsn1AcnAst with
                            | Some (outcome, _) -> outcome
                            | None              -> MayFail))
                let parts = List.zip allStmts partOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, o))
                let before = saveInitialBitStrmStatements |> List.map (fun s -> s, MayFail)
                let after = (fallbackStmts@(post_encoding_function |> Option.map fst |> Option.toList)@seqBuild@proof) |> List.map (fun s -> s, MayFail)
                (before @ parts @ after) |> nestItemsByOutcome lm
            | CheckEveryPart when codec = Encode && lm.lg.encoderValidationModel <> EncodersCallEveryValidation ->
                // coverage step 12b: no check after a part that cannot fail (DAstUtilFunctions.nestEncodeParts)
                let parts = List.zip allStmts partEncOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, o))
                let before = saveInitialBitStrmStatements |> List.map (fun s -> s, lm.lg.encodeTemplateOutcome EncRtlWritesOnly)
                let after = (fallbackStmts |> List.map (fun s -> s, fallbackOutcome)) @ (((post_encoding_function |> Option.map fst |> Option.toList)@seqBuild@proof) |> List.map (fun s -> s, EncodeOutcome.unknown))
                (before @ parts @ after) |> nestEncodeParts lm
            | CheckEveryPart when codec = Decode && lm.lg.decodeJoinsByWrites ->
                // coverage step 14c3: no check after a part that writes no ret (DecodeOutcome.decodeChildPartWrites): an
                // ALWAYS ABSENT child, a one-value type or ACN field decoded in place
                let partOutcomes =
                    (presenceBits |> List.map (fun _ -> EncodeOutcome.unknown)) @
                    (children |> List.map (fun c ->
                        match c with
                        | AcnChild acn   ->
                            // from the Asn1AcnAst field: in --acn-v2 the DAst child of a deferred field carries a dummy NULL type
                            match o.children |> List.tryPick (fun x -> match x with Asn1AcnAst.AcnChild a when a.id = acn.id -> Some a.Type | Asn1AcnAst.AcnChild _ | Asn1AcnAst.Asn1Child _ -> None) with
                            | Some acnType when DecodeOutcome.acnInsertedFieldOneValue r lm acnType -> EncodeOutcome.noWrite
                            | Some _ | None -> EncodeOutcome.unknown
                        | Asn1Child asn1 ->
                            // cycle 15q S4: a mandatory (or ALWAYS PRESENT) reference decoded by a call of a type
                            // assignment's decoder that cannot fail (State.decodeCallCannotFail, recorded by
                            // AcnFunctionWrapper.createAcnFunction; the name the call uses, also for a CONTAINING callee)
                            let cannotFailCall =
                                match asn1.Optionality with
                                | Some (Asn1AcnAst.AlwaysAbsent | Asn1AcnAst.Optional _) -> None
                                | None | Some Asn1AcnAst.AlwaysPresent ->
                                    match asn1.Type.Kind with
                                    | ReferenceType rt ->
                                        match DecodeOutcome.acnReferenceIsCall rt.baseInfo && not (isLiveDeduced rt.baseInfo.resolvedType) with
                                        | true  ->
                                            let _, fn = getReferenceCallFuncName r lm rt.definitionOrRef rt.baseInfo asn1.Type.toAsn1AcnAst "_ACN" Decode
                                            match us.decodeCallCannotFail.TryFind (encodeCallKey lm t.id.ModName fn) with
                                            | Some true          -> Some (EncodeOutcome.call fn false)
                                            | Some false | None  -> None
                                        | false -> None
                                    | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
                                    | Enumerated _ | ObjectIdentifier _ | SequenceOf _ | Sequence _ | Choice _ | TimeType _ -> None
                            match cannotFailCall with
                            | Some callOutcome -> callOutcome
                            | None             -> DecodeOutcome.decodeChildPartWrites (DecodeOutcome.acnOneValue r lm) asn1.Optionality asn1.Type.toAsn1AcnAst))
                // cycle 15q (Issue 301): a claim holds only when the part's text agrees (word / dword alignment, guards)
                let parts = List.zip allStmts partOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, DAstUtilFunctions.decodePartOutcome lm s o))
                let before = saveInitialBitStrmStatements |> List.map (fun s -> s, EncodeOutcome.unknown)
                let after = (fallbackStmts@(post_encoding_function |> Option.map fst |> Option.toList)@seqBuild@proof) |> List.map (fun s -> s, EncodeOutcome.unknown)
                (before @ parts @ after) |> nestEncodeParts lm
            | CheckEveryPart ->
                (saveInitialBitStrmStatements@childrenStatements@fallbackStmts@(post_encoding_function |> Option.map fst |> Option.toList)@seqBuild@proof) |> nestChildItems lm codec
        let seqContent =
            match trailingComments with
            | []       -> seqContent
            | comments -> seqContent |> Option.map (fun content -> content + "\n" + String.concat "\n" comments)
        // q/issues.md Issue 106 (round 2): the decode locals of the BOOLEAN fields that decide a present-when while
        // their holder may be absent are set to FALSE at the start of this SEQUENCE, the deepest common ancestor of
        // holder and dependent (in a SEQUENCE OF element: every element). The assignment cannot fail and writes no
        // result, so it precedes the parts without a join.
        // q/issues.md Issue 107 (--acn-v2, encode and decode): the AcnInsertedFieldRef locals of the fields read outside
        // the component holding them are reset at the start of this SEQUENCE when it runs once per SEQUENCE OF element
        // (AbsentHolder.deferredRefResets): the ref is declared before the loop, and an element whose holder is absent
        // must not see the previous element's field. A reset cannot fail and writes no result (no join).
        let seqContent =
            let pathText (id: ReferenceToType) = (id.AcnAbsPath |> List.skip 2 |> String.concat ".").Replace("#", "elm")
            let resets =
                match codec, lm.lg.decodeFailsWhenHolderAbsent with
                | Decode, true ->
                    AbsentHolder.presenceFlagResets r deps t.id
                    |> List.map (fun (fieldId, holders) ->
                        lm.acn.acn_dec_absent_holder_reset (getAcnDeterminantName fieldId) lm.lg.FalseLiteral (pathText fieldId) (holders |> List.map pathText |> String.concat " / "))
                | Decode, false
                | Encode, _    -> []
            let refResets =
                match r.args.acnDeferred, lm.lg.deferredRefTracksStream with
                | true, true ->
                    AbsentHolder.deferredRefResets r deps t.id
                    // a field held in a local ref of this function (not a formal parameter standing for it)
                    |> List.filter (fun (fieldId, _) ->
                        AcnExternalField.isDeferredField r deps fieldId && (AcnExternalField.fieldParamOfScope r deps fieldId t.id).IsNone)
                    |> List.map (fun (fieldId, holders) ->
                        lm.acn.acn_deferred_det_reset (AcnExternalField.deferredDetRefName r lm fieldId) (pathText fieldId) (holders |> List.map pathText |> String.concat " / "))
                | true, false
                | false, _     -> []
            let resets = resets @ refResets
            match resets, seqContent with
            | [], _              -> seqContent
            | _, Some content    -> Some (String.concat "\n" resets + "\n" + content)
            | _, None            -> Some (String.concat "\n" resets)

        let icdFnc _ _ _  =
            let chRows0, compositeChildren0 = childrenStatements00 |> List.map (fun s -> s.icdResult) |> List.unzip
            let chRows = chRows0 |> List.collect id
            let compositeChildren = compositeChildren0 |> List.collect id
            renumberIcdRows (uperPresenceMask@chRows), compositeChildren
        let icd = {IcdArgAux.canBeEmbedded = false; baseAsn1Kind = (getASN1Name t); rowsFunc = icdFnc; commentsForTas=[]; scope="type"; name= None}

        match existsAcnChildWithNoUpdates with
        | []     ->
            match seqContent with
            | None  ->
                match codec with
                | Encode -> None, ns
                | Decode ->
                    let asn1Children = children |> List.choose (fun c -> match c with Asn1Child x -> Some x | AcnChild _ -> None)
                    match DAstUPer.decodeSequenceWithoutContent lm p asn1Children with
                    | None -> None, ns
                    | Some decodeEmptySeq ->
                        Some ({AcnFuncBodyResult.funcBody = decodeEmptySeq; errCodes = errCode::childrenErrCodes; userDefinedFunctions=childrenUserDefFuncs; localVariables = localVariables@childrenLocalvars; bValIsUnReferenced= false; bBsIsUnReferenced=true; resultExpr=Some decodeEmptySeq; auxiliaries=childrenAuxiliaries @ aux; icdResult = Some icd; encOutcome = EncodeOutcome.unknown}), ns
            | Some ret ->
                // coverage step 14p: as DAstUPer (an encoder without validity call whose children read nothing of val)
                let bValIsUnReferenced =
                    codec = Encode && List.isEmpty presenceBits && List.isEmpty saveInitialBitStrmStatements &&
                        List.isEmpty fallbackStmts && post_encoding_function.IsNone && List.isEmpty seqBuild && List.isEmpty proof &&
                        not (childrenStatements00 |> List.exists (fun c -> c.valReferenced))
                Some ({AcnFuncBodyResult.funcBody = ret; errCodes = errCode::childrenErrCodes; userDefinedFunctions=childrenUserDefFuncs; localVariables = localVariables@childrenLocalvars; bValIsUnReferenced= bValIsUnReferenced; bBsIsUnReferenced=(o.acnMaxSizeInBits = 0I) && not (childrenStatements00 |> List.exists (fun s -> s.bsReferenced)); resultExpr=resultExpr; auxiliaries=childrenAuxiliaries @ aux; icdResult = Some icd; encOutcome = bodyEncOutcome}), ns

        | errChild::_      ->
            raise(SemanticError(errChild.Name.Location, AcnClosureConversion.unusedAcnInsertedFieldMessage errChild.Name.Value errChild.Type))
            //let loc = errChild.Name.Location
            //Console.Out.WriteLine (FrontEntMain.formatSemanticWarning loc errMessage)
            //None, ns

    let holdersPresent = holderAbsentValid r deps lm t.id
    let isTestVaseValid (atc:AutomaticTestCase) = isTestCaseValidForAcnChildren children atc && holdersPresent atc
    let soSparkAnnotations = Some(sparkAnnotations lm (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) codec)

    AcnFunctionWrapper.createAcnFunction r deps lm codec t typeDefinition  isValidFunc  funcBody isTestVaseValid soSparkAnnotations  [] us

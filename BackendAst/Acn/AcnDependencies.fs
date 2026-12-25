module AcnDependencies

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language

open AcnHelpers
open AcnDeterminantDef


let initExpr (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (m:Asn1AcnAst.Asn1Module) (t: Asn1AcnAst.AcnInsertedType): string =
    match t with
    // Issue 123 (Fable C2): a value of the field's range (a uPER-encoded field with min > 0 rejects 0)
    | AcnInteger int -> lm.lg.asn1SccIntValueToString (acnIntegerDefaultValue int) int.isUnsigned
    | AcnNullType _ -> lm.lg.asn1SccIntValueToString 0I true
    | AcnBoolean _ -> lm.lg.FalseLiteral
    | AcnReferenceToIA5String s -> lm.lg.initializeString None (int (acnStringTypedefMaxSize r s))
    | AcnReferenceToEnumerated e ->
        lm.lg.getNamedItemBackendName (Some (refToEnumerated lm (ToC m.Name.Value) e.enumerated)) (e.enumerated.itemsUnitIn (ToC m.Name.Value)) e.enumerated.items.Head

// resolveDepScope / withBackendChildNames live in AcnHelpers since Issue 106 (AcnFunctionWrapper builds the decode
// guards with them)
let resolveDepScope = AcnHelpers.resolveDepScope
let withBackendChildNames = AcnHelpers.withBackendChildNames

/// Find which acnParameter is the CONTAINING size determinant by checking
/// the dependency list for AcnDepSizeDeterminant_bit_oct_str_contain.
/// Returns the parameter, or None if not found.
let findContainingSizeParam
        (deps: Asn1AcnAst.AcnInsertedFieldDependencies)
        (o: Asn1AcnAst.ReferenceType) : AcnGenericTypes.AcnParameter option =
    o.resolvedType.acnParameters |> List.tryFind (fun prm ->
        deps.acnDependencies |> List.exists (fun d ->
            d.determinant.id = prm.id
            && (match d.dependencyKind with
                | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _ -> true
                | _ -> false)))


// Context bundle threaded through every per-case handler in
// handleSingleUpdateDependency.  Five fields — well below the >12 threshold
// at which the split would be the wrong shape (per refactor plan §5).
type private DepContext = {
    r:    Asn1AcnAst.AstRoot
    deps: Asn1AcnAst.AcnInsertedFieldDependencies
    lm:   LanguageMacros
    m:    Asn1AcnAst.Asn1Module
    d:    AcnDependency
}

/// The auto-generated ICD comment(s) for a determinant, derived purely from
/// the dependency (no state / error-code side effects).  Single source of
/// truth shared by the per-case update handlers below AND by the --acn-v2
/// deferred backend (DAstACNDeferred), which computes determinant comments
/// directly from the un-dealiased dependency list because its deferred ACN
/// children carry no funcUpdateStatement to harvest them from (roadmap B8).
/// Name of the type T of an OCTET / BIT STRING (CONTAINING T) as seen from module modName. Its
/// <name>_REQUIRED_BYTES_FOR_ACN_ENCODING sizes the temporary stream (Ada tmpBs) of a legacy CONTAINING encoding,
/// which the size determinant update and the encoding of the field share: both must name the same constant.
let containedTypeName (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (modName: string) (o: Asn1AcnAst.ReferenceType) =
    tasTypeNameFrom lm modName ((r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r)

/// The size of that temporary stream in octets, and the most bits of its contents: the constants of T, or the maximum of the contents at the site as
/// a number when the ACN specification of the site makes them larger than T (Issue 137)
let containedStreamSize (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (modName: string) (o: Asn1AcnAst.ReferenceType) : string * string =
    let contained = (r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r
    let name = tasTypeNameFrom lm modName contained
    let larger units = match units o.resolvedType > units contained.Type with true -> Some ((units o.resolvedType : System.Numerics.BigInteger).ToString()) | false -> None
    larger (fun (t: Asn1AcnAst.Asn1Type) -> (t.acnMaxSizeInBits + 7I) / 8I) |> Option.defaultValue (lm.lg.requiredBytesForAcnEncoding name o.resolvedType.acnMaxSizeInBits),
    larger (fun t -> t.acnMaxSizeInBits) |> Option.defaultValue (sprintf "%s_REQUIRED_BITS_FOR_ACN_ENCODING" name)

let icdCommentsForDependency (d: AcnDependency) : string list =
    match d.dependencyKind with
    | AcnDepRefTypeArgument acnPrm                    -> [sprintf "reference determinant for %s " (acnPrm.id.AsString)]
    | AcnDepSizeDeterminant _                         -> [sprintf "size determinant for %s " (d.asn1Type.AsString)]
    | AcnDepSizeDeterminant_bit_oct_str_contain _     -> [sprintf "size determinant for %s " (d.asn1Type.AsString)]
    | AcnDepIA5StringSizeDeterminant _                -> [sprintf "size determinant for %s " (d.asn1Type.AsString)]
    | AcnDepPresenceBool                              -> [sprintf "Used as a presence determinant for %s " (d.asn1Type.AsString)]
    | AcnDepPresence (_, chc)                         -> [sprintf "Used as a presence determinant for %s " (chc.typeDef[CommonTypes.ProgrammingLanguage.ActiveLanguages.Head].asn1Name)]
    | AcnDepPresenceStr _                             -> []
    | AcnDepChoiceDeterminant (_, chc, _)             -> [sprintf "Used as a presence determinant for %s " (chc.typeDef[CommonTypes.ProgrammingLanguage.ActiveLanguages.Head].asn1Name)]

/// The value of a determinant computed from an automatic test value, per dependency; None when it
/// cannot be computed (the test value is then not valid for ACN). The update handlers below use it,
/// and so does an --acn-v2 deferred determinant, which has no update statement (DAstConstruction);
/// it needs no state and generates no code.
let private dependencyTestCaseFnc (d:AcnDependency) (atc:AutomaticTestCase) : TestCaseValue option =
    let selectedChildren (chc:Asn1AcnAst.Choice) =
        chc.children |> List.filter(fun ch -> atc.testCaseTypeIDsMap.ContainsKey ch.Type.id)
    let presentWhen (relPath:AcnGenericTypes.RelativePath) (ch:Asn1AcnAst.ChChildInfo) =
        ch.acnPresentWhenConditions |> Seq.find(fun x -> x.relativePath = relPath)
    match d.dependencyKind with
    | AcnDepRefTypeArgument _ ->
        raise (BugErrorException "dependencyTestCaseFnc: a reference argument takes the value of the parameter's dependencies")
    | AcnDepSizeDeterminant _
    | AcnDepSizeDeterminant_bit_oct_str_contain _
    | AcnDepIA5StringSizeDeterminant _ ->
        atc.testCaseTypeIDsMap.TryFind d.asn1Type
    | AcnDepPresenceBool ->
        match atc.testCaseTypeIDsMap.TryFind(d.asn1Type) with
        | Some _    -> Some TcvComponentPresent
        // an absent consumer whose parent is absent too counts as "absent" here, although the encoder skips its update:
        // telling the parent's absence from the map needs an oracle (q/issues.md Issue 144; cycle i108a rounds 2-3)
        | None      -> Some TcvComponentAbsent
    | AcnDepPresence (relPath, chc) ->
        let updateValues =
            selectedChildren chc |>
            List.choose(fun ch ->
                match presentWhen relPath ch with
                | PresenceInt   (_, intVal, _) -> Some (TcvChoiceAlternativePresentWhenInt intVal.Value)
                | PresenceStr   (_, strVal) -> None)
        match updateValues with
        | v1::[]    -> Some v1
        | _         -> None
    | AcnDepPresenceStr (relPath, chc, _) ->
        let updateValues =
            selectedChildren chc |>
            List.choose(fun ch ->
                match presentWhen relPath ch with
                | PresenceInt   (_, intVal, _) -> None
                | PresenceStr   (_, strVal) -> Some (TcvChoiceAlternativePresentWhenStr strVal.Value))
        match updateValues with
        | v1::[]    -> Some v1
        | _         -> None
    | AcnDepChoiceDeterminant (enm, chc, _) ->
        // The enum item of the selected alternative. Several CHOICEs can share one determinant
        // (directly or through ACN parameters); MultiAcnUpdate accepts the test value only when
        // they all yield the same value, so the alternative must be part of it (TcvAnyValue made
        // any combination look valid, PUS-C TransitionNotification). When the map does not tell
        // one alternative (type ids merged from two values of the same CHOICE type) keep the old value.
        match selectedChildren chc with
        | [ch]  ->
            match enm.enm.items |> List.tryFind (fun itm -> itm.Name.Value = ch.Name.Value) with
            | Some itm  -> Some (TcvEnumeratedValue itm.Name.Value)
            | None      -> atc.testCaseTypeIDsMap.TryFind d.asn1Type
        | _     -> atc.testCaseTypeIDsMap.TryFind d.asn1Type

/// q/issues.md Issue 123: the value one consumer (dependency) gives its determinant: TcvNoConsumer when the consumer is
/// not in the test value (the determinant then takes its default value, or another consumer's), None when it is in the
/// value but its value cannot be computed (the test value is then not valid for ACN).
let private consumerTestCaseFnc (d:AcnDependency) (atc:AutomaticTestCase) : TestCaseValue option =
    match dependencyTestCaseFnc d atc with
    | Some v                                                            -> Some v
    | None when not (atc.testCaseTypeIDsMap.ContainsKey d.asn1Type)     -> Some TcvNoConsumer
    | None                                                              -> None

/// Several dependencies (sources) of one determinant: the value the determinant gets for an automatic test value, or
/// None when the test value is not valid for ACN (the encoder's MultiAcnUpdate would reject it). What a source yields:
/// - Some TcvNoConsumer: no consumer of this source is in the value (an absent OPTIONAL component, another alternative
///   of a CHOICE that receives the determinant as an ACN argument, Issues 105 / 123), or the source has no update
///   function at all. The encoder skips such a source at run time (<name>_is_initialized).
/// - Some v: the value the source's consumer needs.
/// - None: the source's consumer is in the value but its value cannot be computed (e.g. a present-when CHOICE whose
///   merged type ids select no or several alternatives), or the source is an ACN argument whose own sources disagree
///   one level down (a nested agreedTestCaseValue through handleRefTypeArgument).
/// Any None makes the result None (Issue 403: dropping it let an agreeing sibling source hide a nested conflict, and
/// the legacy -atc kept a value the encoder rejects). Otherwise the values other than TcvNoConsumer must agree; when
/// every source says TcvNoConsumer the determinant takes its default value (or the caller's MultiAcnUpdate ignores it).
let private agreedTestCaseValue (fncs:(AutomaticTestCase -> TestCaseValue option) option list) (atc:AutomaticTestCase) : TestCaseValue option =
    let updateValues = fncs |> List.map(fun z -> match z with None -> Some TcvNoConsumer | Some f -> f atc)
    match updateValues |> List.forall Option.isSome with
    | false -> None
    | true  ->
        match updateValues |> List.choose id |> List.filter (fun v -> v <> TcvNoConsumer) with
        | []        -> Some TcvNoConsumer
        | u1::us    ->
            match us |> Seq.exists(fun z -> z <> u1) with
            | true  -> None
            | false -> Some u1

type private DeferredTestValue =
    | NoConsumerValue                   // no consumer of the determinant is in the value
    | AgreedValue of TestCaseValue
    | Conflict                          // two consumers need different values

/// The value of an --acn-v2 deferred determinant for an automatic test value, computed without
/// generating code (such a determinant has no update statement, DAstConstruction). Unlike the
/// legacy update statement, a value without any consumer is valid: the encoder then patches the
/// fallback value. Only consumers that need different values (CHOICEs sharing the determinant
/// that select different alternatives) make the test value invalid.
let deferredDeterminantTestCaseFnc (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (determinantId:ReferenceToType) (atc:AutomaticTestCase) : TestCaseValue option =
    let rec valueOf (detId:ReferenceToType) =
        let single (d:AcnDependency) =
            match d.dependencyKind with
            | AcnDepRefTypeArgument acnPrm -> valueOf acnPrm.id
            | _ ->
                match dependencyTestCaseFnc d atc with
                | Some v    -> AgreedValue v
                | None      -> NoConsumerValue
        let results = deps.acnDependencies |> List.filter(fun d -> d.determinant.id = detId) |> List.map single
        match results |> List.contains Conflict with
        | true  -> Conflict
        | false ->
            match results |> List.choose (fun r -> match r with AgreedValue v -> Some v | _ -> None) with
            | []        -> NoConsumerValue
            | v1::vs    -> if vs |> List.exists ((<>) v1) then Conflict else AgreedValue v1
    match valueOf determinantId with
    | AgreedValue v     -> Some v
    | NoConsumerValue   -> Some TcvAnyValue
    | Conflict          -> None

/// Coverage step 12c: whether the update sets the _is_initialized flag of the determinant: where it may leave the
/// determinant unset, where the caller reads the flag (bForceInitFlag: the sources of a MultiAcnUpdate), or everywhere
/// for the languages that keep every flag (ILangGeneric.acnDeterminantFlagModel).
let private setsInitFlag (lm:LanguageMacros) (bForceInitFlag:bool) (init:DeterminantInit) : bool =
    match lm.lg.acnDeterminantFlagModel, init with
    | FlagEveryDeterminant, _                         -> true
    | FlagMaybeUninitialized, MaybeUninitialized      -> true
    | FlagMaybeUninitialized, AlwaysInitialized       -> bForceInitFlag

/// Coverage step 12c: an update whose dependency path goes through an OPTIONAL child or a CHOICE alternative
/// (checkPath not empty) runs only when that path exists, so it may leave the determinant unset.
let private initOfCheckPath (checkPath: 'a list) : DeterminantInit =
    match checkPath with
    | []    -> AlwaysInitialized
    | _     -> MaybeUninitialized

/// q/issues.md Issue 123: whether the field takes its default value (initExpr) when no consumer is in the value: C / Ada
/// (ILangGeneric.multiAcnUpdateDefaultWhenNoSource), a field of type INTEGER, BOOLEAN or ENUMERATED (a C char array is
/// not assignable: an IA5String field with no consumer present still fails the encoding).
let private fieldTakesDefault (lm:LanguageMacros) (t: Asn1AcnAst.AcnInsertedType) : bool =
    lm.lg.multiAcnUpdateDefaultWhenNoSource &&
    (match t with
     | Asn1AcnAst.AcnInteger _ | Asn1AcnAst.AcnBoolean _ | Asn1AcnAst.AcnReferenceToEnumerated _ -> true
     | Asn1AcnAst.AcnNullType _ | Asn1AcnAst.AcnReferenceToIA5String _                          -> false)

/// q/issues.md Issue 123: the default of a single update under a check of its path (its consumer may be absent), unless
/// the update is a source of a MultiAcnUpdate (bForceInitFlag), which reads its flag and ignores it when it is unset.
let private defaultWhenAbsent (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (m:Asn1AcnAst.Asn1Module) (bForceInitFlag:bool) (t: Asn1AcnAst.AcnInsertedType) : string option =
    match bForceInitFlag, fieldTakesDefault lm t with
    | false, true               -> Some (initExpr r lm m t)
    | true, _ | false, false    -> None

/// The init of an update: on every path when it has no check of its path or a default for the other arm (Issue 123).
let private initOfUpdate (checkPath: 'a list) (soDefault: string option) : DeterminantInit =
    match soDefault with
    | Some _    -> AlwaysInitialized
    | None      -> initOfCheckPath checkPath

/// Coverage step 12c: the update, wrapped in the check of its dependency path when it has one.
/// Coverage step 12e: checkedSelectors / writesOnlyEnumItems as in AcnChildUpdate (the checks of the dependency path guard
/// the update and the encoding of the CHOICE alike).
/// Coverage step 14q: the update switch of a determinant; an exempted default arm (ASN1SCC-COV-004) returns FALSE itself
let private determinantSwitchOutcome (lm:LanguageMacros) (soCovExempt:string option) : EncodeOutcome =
    match soCovExempt with
    | Some _ -> EncodeOutcome.noWrite
    | None   -> lm.lg.encodeTemplateOutcome EncDeterminantSwitch

/// Issue 123: with a default (soDefault) the field takes it before the check (kept when the update does not run), so it
/// is set on every path (no flag, no failing arm in its encoding). Before the check, not in an else: the automatic test
/// values toggle an OPTIONAL holder and its OPTIONAL consumer together, so an else arm would stay unexecuted.
let private updateResult (lm:LanguageMacros) (checkPath: string list) (v:string) (sInitExpr:string) (soDefault: string option) (updateStatement:string) (o:EncodeOutcome) (checkedSelectors:string list) (writesOnlyEnumItems:bool) : AcnChildUpdate =
    match checkPath with
    | []    -> {updateBody = updateStatement; init = AlwaysInitialized; updOutcome = o; checkedSelectors = checkedSelectors; writesOnlyEnumItems = writesOnlyEnumItems}
    | _     ->
        let sDefault, bDefault = match soDefault with Some e -> e, true | None -> sInitExpr, false
        {updateBody = lm.acn.checkAccessPath checkPath updateStatement v sDefault bDefault; init = initOfUpdate checkPath soDefault; updOutcome = EncodeOutcome.conditional o; checkedSelectors = checkedSelectors; writesOnlyEnumItems = writesOnlyEnumItems}

/// Coverage step 12c: no update text (the dependency's parent is not reachable from this nesting): the determinant
/// stays unset, its encoding fails on the flag (as before).
let private noUpdate : AcnChildUpdate = {updateBody = ""; init = MaybeUninitialized; updOutcome = EncodeOutcome.noWrite; checkedSelectors = []; writesOnlyEnumItems = false}

/// What a MultiAcnUpdate does when none of its sources is set (Issues 105 / 123, getUpdateFunctionUsedInEncoding).
type private NoSourceArm =
    | NoSourceDefault       // the determinant takes its default value
    | NoSourceLeavesUnset   // a source of the caller's MultiAcnUpdate: unset, its flag FALSE
    | NoSourceFails         // ret / result FALSE (an IA5String field; the languages without a default)

let rec handleSingleUpdateDependency (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (m:Asn1AcnAst.Asn1Module) (d:AcnDependency)  (us:State) =
    let ctx = { r=r; deps=deps; lm=lm; m=m; d=d }
    match d.dependencyKind with
    | AcnDepRefTypeArgument acnPrm                              -> handleRefTypeArgument          ctx acnPrm us
    | AcnDepSizeDeterminant (minSize, maxSize, _)               -> handleSizeDeterminant          ctx minSize maxSize us
    | AcnDepSizeDeterminant_bit_oct_str_contain o               -> handleSizeDeterminantContaining ctx o us
    | AcnDepIA5StringSizeDeterminant (minSize, maxSize, _)      -> handleIA5StringSizeDeterminant ctx minSize maxSize us
    | AcnDepPresenceBool                                        -> handlePresenceBool             ctx us
    | AcnDepPresence (relPath, chc)                             -> handlePresenceChoice           ctx relPath chc us
    | AcnDepPresenceStr (relPath, chc, str)                     -> handlePresenceStrChoice        ctx relPath chc str us
    | AcnDepChoiceDeterminant (enm, chc, isOptional)            -> handleChoiceDeterminant        ctx enm chc isOptional us

and private handleRefTypeArgument (ctx: DepContext) (acnPrm: AcnGenericTypes.AcnParameter) (us: State) =
    let prmUpdateStatement, ns1 = getUpdateFunctionUsedInEncoding ctx.r ctx.deps ctx.lm ctx.m acnPrm.id us
    match prmUpdateStatement with
    | None  -> None, ns1
    | Some prmUpdateStatement   ->
        let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
            prmUpdateStatement.updateAcnChildFnc child nestingScope vTarget pSrcRoot bForceInitFlag
        let icdComments = icdCommentsForDependency ctx.d
        // the locals of the parameter's update (the temporary bitstream of a CONTAINING component, q/issues.md Issue 78)
        Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=prmUpdateStatement.errCodes; testCaseFnc = prmUpdateStatement.testCaseFnc; localVariables=prmUpdateStatement.localVariables}), ns1

and private handleSizeDeterminant (ctx: DepContext) (minSize: SIZE) (maxSize: SIZE) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let pSizeable, checkPath = getAccessFromScopeNodeList relPath false lm pBase
        let unsigned =
            match child.Type with
            | AcnInteger int -> int.isUnsigned
            | AcnNullType _ -> true
            | _ -> raise (BugErrorException "???")
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        let updateStatement =
            match minSize.acn = maxSize.acn with
            | true  -> lm.acn.SizeDependencyFixedSize v minSize.acn bSetInitFlag
            | false -> lm.acn.SizeDependency v (lm.acn.getSizeableSize (pSizeable.accessPath.joined lm.lg) (lm.lg.getAccess pSizeable.accessPath) unsigned) minSize.uper maxSize.uper false false child.typeDefinitionBodyWithinSeq bSetInitFlag
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement (lm.lg.encodeTemplateOutcome EncDeterminantAssign) [] false
    let testCaseFnc = consumerTestCaseFnc d
    let icdComments = icdCommentsForDependency ctx.d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[]; testCaseFnc=testCaseFnc; localVariables=[]}), us

and private handleSizeDeterminantContaining (ctx: DepContext) (o: Asn1AcnAst.ReferenceType) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let baseTypeDefinitionName = containedTypeName r lm m.Name.Value o
    let baseFncName = baseTypeDefinitionName + "_ACN" + (lm.lg.codecSuffix Encode)
    let sReqBytesForUperEncoding, _ = containedStreamSize r lm m.Name.Value o
    let asn1TypeD = us.newTypesMap[d.asn1Type] :?> Asn1Type
    // the contents of the OCTET / BIT STRING at the end of the site's links; when they are a CONTAINING type assignment themselves (Box ::=
    // OCTET STRING (CONTAINING T)), its string and length are part of them (Issue 136)
    let rec contentsOf (inside: bool) (t: Asn1Type) =
        match t.Kind with
        | ReferenceType link ->
            match inside, link.baseInfo.encodingOptions with
            | true, Some _          -> t
            | true, None            -> contentsOf true link.resolvedType
            | false, options        -> contentsOf options.IsSome link.resolvedType
        | _ -> t
    let asn1TypeD = contentsOf false asn1TypeD
    let errCodes0, localVariables0, ns =
        match asn1TypeD.acnEncFunction with
        | Some f  ->
            let fncBdRes, ns = f.funcBody us [] (NestingScope.init asn1TypeD.acnMaxSizeInBits asn1TypeD.uperMaxSizeInBits []) {CodegenScope.modName = ""; accessPath = AccessPath.valueEmptyPath "dummy"}
            match fncBdRes with
            | Some x -> x.errCodes, [], ns
            | None   -> [], [], us
        | None    -> [], [], us

    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let (ReferenceToType depNodes) = d.asn1Type
        let depResolvable =
            nestingScope.parents |> List.exists (fun (_, t) ->
                let (ReferenceToType scopeNodes) = t.id
                let n = List.length scopeNodes
                n >= 2 && n <= List.length depNodes && List.take n depNodes = scopeNodes)
        if not depResolvable then
            // Parent scope unreachable from the current nesting. Only Python tolerates this
            // (types generated standalone); the other backends must fail loudly rather than
            // silently drop the determinant update and emit a wrong-but-compiling encoding.
            if lm.lg.allowUnresolvedAcnDependency || nestingScope.isStandaloneRender then noUpdate
            else raise (BugErrorException "ACN determinant parent is unreachable from the current nesting scope; the determinant update cannot be generated for this backend.")
        else
        let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let pSizeable, checkPath = getAccessFromScopeNodeList relPath false lm pBase
        let sInner, innerOutcome =
            match asn1TypeD.acnEncFunction with
            | Some f  ->
                let fncBdRes, _ = f.funcBody us [] nestingScope pSizeable
                match fncBdRes with
                | None -> "", EncodeOutcome.unknown
                | Some a -> a.funcBody, a.encOutcome
            | None -> "", EncodeOutcome.unknown
        // coverage step 14q: the temporary encoding of the contained type; when it cannot fail the determinant is set
        // without checking its result
        let soNoCheckNote = encodeNoCheckNote lm Encode innerOutcome
        let sLocalVarType = child.typeDefinitionBodyWithinSeq
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        // cycle 15e: an OCTET STRING region rounds the temporary encoding up to octets without a test when the residues
        // of the sizes the inline body writes decide it (RegionPadding)
        let padResidues =
            match o.encodingOptions with
            | Some eo ->
                match eo.octOrBitStr with
                | ContainedInOctString -> RegionPadding.padResidues (RegionPadding.legacySizeUpdatePadding r o)
                | ContainedInBitString -> []
            | None -> []
        let updateStatement = lm.acn.SizeDependency_oct_str_containing (lm.lg.getParamValue o.resolvedType pSizeable.accessPath Encode) baseFncName sReqBytesForUperEncoding v (match o.encodingOptions with Some eo -> eo.octOrBitStr = ContainedInOctString | None -> false) sInner sLocalVarType bSetInitFlag soNoCheckNote padResidues
        // sets the determinant only when the temporary encoding succeeded, else the check after the update stops the
        // encoding
        let updOutcome = EncodeOutcome.sequence [innerOutcome; lm.lg.encodeTemplateOutcome EncDeterminantAssign]
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement updOutcome [] false
    let testCaseFnc = consumerTestCaseFnc d
    let localVars = lm.lg.acn.getAcnDepSizeDeterminantLocVars sReqBytesForUperEncoding
    let icdComments = icdCommentsForDependency ctx.d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=errCodes0; testCaseFnc=testCaseFnc; localVariables= localVariables0@localVars}), ns

and private handleIA5StringSizeDeterminant (ctx: DepContext) (minSize: SIZE) (maxSize: SIZE) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let pSizeable, checkPath = getAccessFromScopeNodeList relPath true lm pBase
        // Range check (Ada only): SPARK needs it to prove the precondition of the
        // determinant encoder. A lower bound of 0 is left out: "len >= 0" is always True
        // for an unsigned determinant (GNAT -gnatwc, an error with -gnatwe), and SPARK
        // knows it from getStringSize returning Natural.
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        let updateStatement = lm.acn.SizeDependency v (lm.acn.getStringSize (pSizeable.accessPath.joined lm.lg) maxSize.uper) minSize.uper maxSize.uper true (minSize.uper > 0I) child.typeDefinitionBodyWithinSeq bSetInitFlag
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement (lm.lg.encodeTemplateOutcome EncDeterminantRangeCheck) [] false
    let testCaseFnc = consumerTestCaseFnc d
    let icdComments = icdCommentsForDependency ctx.d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[]; testCaseFnc=testCaseFnc; localVariables=[]}), us

and private handlePresenceBool (ctx: DepContext) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let parDecTypeSeq =
            match d.asn1Type with
            | ReferenceToType (nodes) -> ReferenceToType (nodes |> List.rev |> List.tail |> List.rev)
        let (ReferenceToType parDecNodes) = parDecTypeSeq
        // Only generate the presence update if the parent sequence is reachable from the current nesting scope.
        // When a type is processed standalone (e.g. TM-HEADER without TM-PACKET as parent), the dep scope
        // cannot be resolved and we must skip the update to avoid accessing a non-existent field.
        let depResolvable =
            nestingScope.parents |> List.exists (fun (_, t) ->
                let (ReferenceToType scopeNodes) = t.id
                let n = List.length scopeNodes
                n >= 2 && n <= List.length parDecNodes && List.take n parDecNodes = scopeNodes)
        if not depResolvable then
            // Parent scope unreachable from the current nesting. Only Python tolerates this
            // (types generated standalone); the other backends must fail loudly rather than
            // silently drop the determinant update and emit a wrong-but-compiling encoding.
            if lm.lg.allowUnresolvedAcnDependency || nestingScope.isStandaloneRender then noUpdate
            else raise (BugErrorException "ACN determinant parent is unreachable from the current nesting scope; the determinant update cannot be generated for this backend.")
        else
            let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot parDecTypeSeq
            let pDecParSeq, checkPath = getAccessFromScopeNodeList relPath false lm pBase
            let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
            let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
            let updateStatement = lm.acn.PresenceDependency v (pDecParSeq.accessPath.joined lm.lg) (lm.lg.getAccess pDecParSeq.accessPath) (ToC (withBackendChildNames r lm d.asn1Type).lastItem) bSetInitFlag
            updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement (lm.lg.encodeTemplateOutcome EncDeterminantAssign) [] false
    let testCaseFnc = consumerTestCaseFnc d
    let icdComments = icdCommentsForDependency ctx.d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[]; testCaseFnc=testCaseFnc; localVariables=[]}), us

and private handlePresenceChoice (ctx: DepContext) (relPath: AcnGenericTypes.RelativePath) (chc: Asn1AcnAst.Choice) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let icdComments = icdCommentsForDependency ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let (ReferenceToType depNodes) = d.asn1Type
        // Skip update when the dep target type is not reachable from the current nesting scope
        // (e.g. the parent type containing the choice field is not an ancestor of this type).
        let depResolvable =
            nestingScope.parents |> List.exists (fun (_, t) ->
                let (ReferenceToType scopeNodes) = t.id
                let n = List.length scopeNodes
                n >= 2 && n <= List.length depNodes && List.take n depNodes = scopeNodes)
        if not depResolvable then
            // Parent scope unreachable from the current nesting. Only Python tolerates this
            // (types generated standalone); the other backends must fail loudly rather than
            // silently drop the determinant update and emit a wrong-but-compiling encoding.
            if lm.lg.allowUnresolvedAcnDependency || nestingScope.isStandaloneRender then noUpdate
            else raise (BugErrorException "ACN determinant parent is unreachable from the current nesting scope; the determinant update cannot be generated for this backend.")
        else
        let pBase, relPath1 = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let choicePath, checkPath = getAccessFromScopeNodeList relPath1 false lm pBase
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        let sChoiceTypeName = (lm.lg.getChoiceTypeDefinition chc.typeDef).typeName
        let arrsChildUpdates =
            chc.children |>
            List.map(fun ch ->
                let pres = ch.acnPresentWhenConditions |> Seq.find(fun x -> x.relativePath = relPath)
                let presentWhenName = lm.lg.getChoiceChildPresentWhenName chc ch m.Name.Value
                let unsigned =
                    match child.Type with
                    | AcnInteger int -> int.isUnsigned
                    | AcnNullType _ -> true
                    | _ -> raise (BugErrorException "???")
                match pres with
                | PresenceInt   (_, intVal, _) -> lm.acn.ChoiceDependencyIntPres_child v presentWhenName (lm.lg.asn1SccIntValueToString intVal.Value unsigned) sChoiceTypeName bSetInitFlag
                | PresenceStr   (_, strVal) -> raise(SemanticError(strVal.Location, "Unexpected presence condition. Expected integer, found string")))
        // coverage step 12e: an earlier update of this function already switched on the same selector
        let soCovExempt = nestingScope.selectorExemption (choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)) "ASN1SCC-COV-004" |> Option.map covExemptJustification
        let updateStatement = lm.acn.ChoiceDependencyPres v (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath) arrsChildUpdates sChoiceTypeName soCovExempt
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement (determinantSwitchOutcome lm soCovExempt) [choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)] false
    let testCaseFnc = consumerTestCaseFnc d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[] ; testCaseFnc=testCaseFnc; localVariables=[]}), us

and private handlePresenceStrChoice (ctx: DepContext) (relPath: AcnGenericTypes.RelativePath) (chc: Asn1AcnAst.Choice) (str: Asn1AcnAst.StringType) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let pBase, relPath1 = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let choicePath, checkPath = getAccessFromScopeNodeList relPath1 false lm pBase
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        let sChoiceTypeName = (lm.lg.getChoiceTypeDefinition chc.typeDef).typeName
        let sInsertedFieldTypeName =
            match child.Type with
            | AcnReferenceToIA5String s ->
                let ref : CommonTypes.ReferenceToExistingDefinition = {
                    programUnit = Some (ToC s.modName.Value)
                    typedefName = ToC (r.args.TypePrefix + s.tasName.Value)
                    definedInRtl = false
                }
                lm.lg.longTypedefName2 (ReferenceToExistingDefinition ref) lm.lg.hasModules (ToC m.Name.Value)
            | _ -> sChoiceTypeName
        let arrsChildUpdates =
            chc.children |>
            List.map(fun ch ->
                let pres = ch.acnPresentWhenConditions |> Seq.find(fun x -> x.relativePath = relPath)
                let presentWhenName = lm.lg.getChoiceChildPresentWhenName chc ch m.Name.Value
                match pres with
                | PresenceInt   (_, intVal, _) ->
                    raise(SemanticError(intVal.Location, "Unexpected presence condition. Expected string, found integer"))
                | PresenceStr   (_, strVal) ->
                    // cycle pw4 (Issue 431): the literal is padded to the SIZE of the field it is assigned to (the
                    // argument field, child.Type), not to the parameter's type (str): they differ when a parameter is
                    // wider or narrower than its argument (Ada legacy "wrong length for array"; only Ada prints them)
                    let targetMaxSize =
                        match child.Type with
                        | AcnReferenceToIA5String s -> acnStringTypedefMaxSize r s
                        | AcnInteger _ | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ -> str.maxSize.acn
                    let arrNulls = [0 .. ((int targetMaxSize)- strVal.Value.Length)]|>Seq.map(fun x -> lm.vars.PrintStringValueNull())
                    let bytesStr =
                        let baseBytes = System.Text.Encoding.ASCII.GetBytes strVal.Value
                        match lm.lg.nullTerminatorByte with
                        | Some nullByte -> Array.append baseBytes [| nullByte |]
                        | None -> baseBytes
                    lm.acn.ChoiceDependencyStrPres_child v presentWhenName strVal.Value bytesStr arrNulls sChoiceTypeName sInsertedFieldTypeName bSetInitFlag)
        // coverage step 12e: an earlier update of this function already switched on the same selector
        let soCovExempt = nestingScope.selectorExemption (choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)) "ASN1SCC-COV-004" |> Option.map covExemptJustification
        let updateStatement = lm.acn.ChoiceDependencyPres v (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath) arrsChildUpdates sChoiceTypeName soCovExempt
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement (determinantSwitchOutcome lm soCovExempt) [choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)] false
    let testCaseFnc = consumerTestCaseFnc d
    let icdComments = []
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[]; testCaseFnc = testCaseFnc; localVariables=[]}), us

and private handleChoiceDeterminant (ctx: DepContext) (enm: Asn1AcnAst.ReferenceToEnumerated) (chc: Asn1AcnAst.Choice) (isOptional: bool) (us: State) =
    let r, lm, m, d = ctx.r, ctx.lm, ctx.m, ctx.d
    let updateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
        let v = lm.lg.getValue vTarget.accessPath
        let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
        let choicePath, checkPath = getAccessFromScopeNodeList relPath false lm pBase
        let soDefault = defaultWhenAbsent r lm m bForceInitFlag child.Type
        let bSetInitFlag = setsInitFlag lm bForceInitFlag (initOfUpdate checkPath soDefault)
        let arrsChildUpdates =
            chc.children |>
            List.mapi(fun idx ch ->
                let enmItem = enm.enm.items |> List.find(fun itm -> itm.Name.Value = ch.Name.Value)
                let choiceName = (lm.lg.getChoiceTypeDefinition chc.typeDef).typeName //chc.typeDef[Scala].typeName
                // cycle pw4 (Issue 435): an INTEGER field passed to the ENUMERATED determinant parameter holds the item's
                // number, not the item (Ada / Rust: an enumeration literal is not an integer); the front end accepts the
                // shape only when every item's value and ACN encoding are its position (checkPresenceArguments), so the
                // number is the one --acn-v2 patches (acnEncodeValue) and C legacy wrote (the C enum constant)
                let sItem =
                    match child.Type with
                    | AcnInteger _ -> enmItem.acnEncodeValue.ToString()
                    | AcnReferenceToEnumerated _ | AcnBoolean _ | AcnNullType _ | AcnReferenceToIA5String _ ->
                        lm.lg.getNamedItemBackendName (Some (refToEnumerated lm (ToC m.Name.Value) enm.enm)) (enm.enm.itemsUnitIn (ToC m.Name.Value)) enmItem
                lm.acn.ChoiceDependencyEnum_Item v (lm.lg.presentWhenName0 None ch) choiceName sItem (bigint idx) isOptional bSetInitFlag)
        // coverage step 12e: an earlier update of this function already switched on the same selector
        let soCovExempt = nestingScope.selectorExemption (choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)) "ASN1SCC-COV-004" |> Option.map covExemptJustification
        let updateStatement = lm.acn.ChoiceDependencyEnum v (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath) arrsChildUpdates isOptional (initExpr r lm m child.Type) soCovExempt
        // TODO: To remove this, getAccessFromScopeNodeList should be accounting for languages that rely on pattern matching for
        // accessing enums fields instead of a compiler-unchecked access
        let updateStatement2 = lm.lg.formatAcnDeterminantUpdate (choicePath.accessPath.joined lm.lg) checkPath updateStatement
        updateResult lm checkPath v (initExpr r lm m child.Type) soDefault updateStatement2 (determinantSwitchOutcome lm soCovExempt) [choiceSelectorKey (choicePath.accessPath.joined lm.lg) (lm.lg.getAccess choicePath.accessPath)] true
    let testCaseFnc = consumerTestCaseFnc d
    let icdComments = icdCommentsForDependency ctx.d
    Some ({AcnChildUpdateResult.updateAcnChildFnc = updateFunc; icdComments=icdComments; errCodes=[] ; testCaseFnc=testCaseFnc; localVariables=[]}), us

and getUpdateFunctionUsedInEncoding (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (lm: LanguageMacros) (m: Asn1AcnAst.Asn1Module) (acnChildOrAcnParameterId) (us:State) : (AcnChildUpdateResult option*State)=
    let multiAcnUpdate       = lm.acn.MultiAcnUpdate

    // Issue 123: an ACN field none of whose consumers is in the test value takes its default value when it can
    // (fieldTakesDefault), else the value is not valid for ACN (its encoding fails); an ACN parameter passes "no consumer"
    // on to the field or to the caller's MultiAcnUpdate
    let forField (d1: AcnDependency) (res: AcnChildUpdateResult option) =
        match d1.determinant with
        | AcnParameterDeterminant _ -> res
        | AcnChildDeterminant ch    ->
            res |> Option.map (fun u ->
                let testCaseFnc (atc: AutomaticTestCase) =
                    match u.testCaseFnc atc with
                    | Some TcvNoConsumer when not (fieldTakesDefault lm ch.Type) -> None
                    | v                                                         -> v
                {u with testCaseFnc = testCaseFnc})
    match deps.acnDependencies |> List.filter(fun d -> d.determinant.id = acnChildOrAcnParameterId) with
    | []  ->
        None, us
    | d1::[]    ->
        let ret, ns = handleSingleUpdateDependency r deps lm m d1 us
        forField d1 ret, ns
    | d1::dds         ->
        let _errCodeName = ToC ("ERR_ACN" + ((lm.lg.codecSuffix Encode).ToUpper()) + "_UPDATE_" + ((acnChildOrAcnParameterId.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")))
        let errFieldPath = match acnChildOrAcnParameterId.AcnAbsPath |> Seq.skip 1 |> Seq.toList with [] -> "" | first :: rest -> (String.concat "." ((r.args.TypePrefix + first) :: rest)).Replace("#","elm")
        let errCode, us = getNextValidErrorCode us _errCodeName None errFieldPath

        let ds = d1::dds
        let c_name0 = sprintf "%s%02d" (AcnCreateFromAntlr.getAcnDeterminantPathName acnChildOrAcnParameterId) 0
        // Issue 105 (legacy ACN) / Issue 123: when no source is set, i.e. every consumer of the determinant is absent
        // from the value. The determinant's own update (an ACN field's, or an ACN parameter's that is the field's only
        // update): the field takes its default value (initExpr; no consumer reads it) instead of failing the encoding,
        // except an IA5String field (a C char array is not assignable). A source of the caller's MultiAcnUpdate
        // (bForceInitFlag: an ACN parameter's update next to other consumers of the field) leaves its value unset: its
        // flag stays FALSE, so the caller ignores it (Fable i108 C1: it then may be unset, init MaybeUninitialized).
        let noSourceArm (bForceInitFlag: bool) (child: AcnChild) =
            match lm.lg.multiAcnUpdateDefaultWhenNoSource, bForceInitFlag, fieldTakesDefault lm child.Type with
            | false, _, _           -> NoSourceFails
            | true, true, _         -> NoSourceLeavesUnset
            | true, false, true     -> NoSourceDefault
            | true, false, false    -> NoSourceFails
        // coverage g102-b: a source set on every path (setOnEveryPath, multiUpdateFunc) has no flag
        let localVars (child: AcnChild) (setOnEveryPath: bool list) =
            setOnEveryPath |>
            List.mapi(fun i bSetOnEveryPath ->
                let c_name = sprintf "%s%02d" (AcnCreateFromAntlr.getAcnDeterminantPathName acnChildOrAcnParameterId) i
                // Issue 404 (ILangGeneric.multiAcnUpdateInitSourceLocals, C): a scalar source local is declared with the
                // field's default value. It is a dead store: the local is read only after its update set it (under its
                // _is_initialized flag, or the update runs on every path), but gcc -O1 and up warns -Wmaybe-uninitialized.
                // An IA5String source (a char array, set by strcpy) gets none: gcc does not flag it, and the C printing
                // of AcnInsertedChild (no initialiser) stays as it is for every other ACN field local.
                let initialisedLv () =
                    GenericLocalVariable {GenericLocalVariable.name = c_name; varType = child.typeDefinitionBodyWithinSeq; arrSize = None; isStatic = false; initExp = Some (initExpr r lm m child.Type)}
                let plainLv () = AcnInsertedChild (c_name, child.typeDefinitionBodyWithinSeq, child.initExpression)
                let childLv =
                    match lm.lg.decodingKind, lm.lg.multiAcnUpdateInitSourceLocals, child.Type with
                    | Copy, _, _                                    -> []
                    | InPlace, false, _                             -> [plainLv ()]
                    | InPlace, true, Asn1AcnAst.AcnInteger _
                    | InPlace, true, Asn1AcnAst.AcnBoolean _
                    | InPlace, true, Asn1AcnAst.AcnReferenceToEnumerated _
                    | InPlace, true, Asn1AcnAst.AcnNullType _       -> [initialisedLv ()]
                    | InPlace, true, Asn1AcnAst.AcnReferenceToIA5String _ -> [plainLv ()]
                let initLv =
                    match lm.lg.usesWrappedOptional, bSetOnEveryPath with
                    | true, _ | false, true -> []
                    | false, false          -> [BooleanLocalVariable (c_name+"_is_initialized", Some lm.lg.FalseLiteral)]
                childLv@initLv) |>
            List.collect(fun lvList -> lvList |> List.map (fun lv -> lm.lg.getLocalVariableDeclaration  lv))
        let localUpdateFuns,ns =
            ds |>
            List.fold(fun (updates, ns) d1 ->
                let f1, nns = handleSingleUpdateDependency r deps lm m d1 ns
                updates@[f1], nns) ([],us)
        let restErrCodes = localUpdateFuns |> List.choose id |> List.collect(fun z -> z.errCodes)
        let restLocalVariables = localUpdateFuns |> List.choose id |> List.collect(fun z -> z.localVariables)
        let icdComments = localUpdateFuns |> List.choose id |> List.collect(fun z -> z.icdComments)
        // coverage g102-a: the enum items the update of a dependency can write into the determinant, keyed on what the
        // switch writes (enum type and item, the lookup of handleChoiceDeterminant), not on the CHOICE alternative names:
        // a field of enum E1 passed to a parameter of enum E2 (CheckLongReferences.checkArgument does not check the type)
        // writes E2's item, so it must not agree with E1's item of the same name. An ACN argument (AcnDepRefTypeArgument)
        // contributes what the parameter's own dependencies write, the lookup of handleRefTypeArgument. Any other kind
        // (size, presence, string): unknown (None), so the check stays.
        let rec itemsWritten (d: AcnDependency) : Set<string * string * string> option =
            match d.dependencyKind with
            | AcnDepChoiceDeterminant (enm, chc, _) ->
                let items = chc.children |> List.map (fun ch -> enm.enm.items |> List.tryFind (fun itm -> itm.Name.Value = ch.Name.Value))
                match items |> List.forall Option.isSome with
                | true  -> Some (items |> List.choose id |> List.map (fun itm -> (enm.modName, enm.tasName, itm.Name.Value)) |> Set.ofList)
                | false -> None
            | AcnDepRefTypeArgument prm ->
                match deps.acnDependencies |> List.filter (fun d2 -> d2.determinant.id = prm.id) with
                | []    -> None
                | prmDs -> itemsWrittenByAll prmDs
            | AcnDepIA5StringSizeDeterminant _ | AcnDepSizeDeterminant _ | AcnDepSizeDeterminant_bit_oct_str_contain _
            | AcnDepPresenceBool | AcnDepPresence _ | AcnDepPresenceStr _ -> None
        and itemsWrittenByAll (ds: AcnDependency list) : Set<string * string * string> option =
            let sets = ds |> List.map itemsWritten
            match sets |> List.forall Option.isSome with
            | true  -> Some (sets |> List.choose id |> Set.unionMany)
            | false -> None
        // every source writes one and the same enum item (PUS-C: a one-item ENUMERATED selecting a one-alternative CHOICE)
        let sourcesWriteOneItem =
            match itemsWrittenByAll ds with
            | Some items    -> items.Count = 1
            | None          -> false
        let multiUpdateFunc (child: AcnChild) (nestingScope: NestingScope) (vTarget : CodegenScope) (pSrcRoot : CodegenScope) (bForceInitFlag:bool) =
            let v = lm.lg.getValue vTarget.accessPath
            let sourceUpdate (i: int) (bForceSourceFlag: bool) =
                let c_name = sprintf "%s%02d" (AcnCreateFromAntlr.getAcnDeterminantPathName acnChildOrAcnParameterId) i
                let lv = {CodegenScope.modName = vTarget.modName; accessPath = AccessPath.valueEmptyPath c_name}
                List.item i localUpdateFuns |> Option.map (fun fn -> fn.updateAcnChildFnc child nestingScope lv pSrcRoot bForceSourceFlag)
            // the sources with their flags (arrsGetFirstIntValue / arrsLocalCheckEquality read them); also what tells
            // which source is set on every path (setOnEveryPath)
            let flaggedUpdates = localUpdateFuns |> List.mapi (fun i _ -> sourceUpdate i true)

            let isAlwaysInit (d: AcnDependency): bool =
                match d.dependencyKind with
                | AcnDepRefTypeArgument p ->
                    // Last item is the determinant, and the second-to-last is the field referencing the determinant
                    not p.id.dropLast.lastItemIsOptional
                | AcnDepChoiceDeterminant (_, c, isOpt) -> not isOpt
                | _ -> true

            let firstAlwaysInit = ds |> List.tryFind isAlwaysInit
            // coverage step 14q (Q6 b) / g102-b, C / Ada: a source whose update sets it on every path that reaches the
            // determinant's update (its own update is not under a check of the path: AlwaysInitialized). The one
            // definition used for the value taken (alwaysSetSource), the flag declarations (localVars), the flag writes
            // (localUpdates) and the equality terms (arrsLocalCheckEquality).
            let setOnEveryPath =
                List.zip ds flaggedUpdates |>
                List.map (fun (d, u) ->
                    match lm.lg.multiAcnUpdateFromAlwaysSetSource, isAlwaysInit d, u with
                    | true, true, Some {init = AlwaysInitialized}   -> true
                    | true, true, Some {init = MaybeUninitialized}
                    | true, true, None | true, false, _ | false, _, _ -> false)
            // the determinant takes the value of the first such source (no "no source set" arm, else ret = FALSE, is
            // left); the source keeps its own index (vNN)
            let alwaysSetSource =
                List.zip ds setOnEveryPath |> List.indexed |>
                List.tryPick (fun (i, (d, bSetOnEveryPath)) ->
                    match bSetOnEveryPath with
                    | true  -> Some (i, d)
                    | false -> None)
            match sourcesWriteOneItem, alwaysSetSource with
            | true, Some (i, _) ->
                // coverage g102-a: every source writes the same item and source i is set on every path, so the equality
                // check of the sources cannot fail: source i's own update writes the determinant, the other sources are
                // not evaluated (the encoding of their CHOICE checks their selector again and rejects an invalid one
                // with the same error code). Its result (init, outcome, checked selectors) is the determinant's.
                // ERR_ACN_ENCODE_UPDATE_<X> stays allocated (no renumbering of the later codes).
                match List.item i localUpdateFuns with
                | Some fn   -> fn.updateAcnChildFnc child nestingScope vTarget pSrcRoot bForceInitFlag
                | None      -> raise (BugErrorException "g102-a: an always-set source has no update")
            | true, None | false, _ ->
            // coverage g102-b: a source set on every path writes no flag (nothing reads it). Built again with
            // bForceInitFlag = false, its update stays AlwaysInitialized: with true it is so only when it has no check of
            // its path (defaultWhenAbsent gives no default under the flag), and updateResult ignores the default of an
            // update without a check of its path; or when it is a MultiAcnUpdate with an always-set source, whose choice
            // does not depend on bForceInitFlag (its sources are classified with their flags)
            let localUpdates =
                List.zip flaggedUpdates setOnEveryPath |>
                List.mapi (fun i (flagged, bSetOnEveryPath) ->
                    match bSetOnEveryPath with
                    | true  -> sourceUpdate i false
                    | false -> flagged)
            let arrsLocalUpdateStatements = localUpdates |> List.choose id
            let arrsGetFirstIntValue =
                let ds2 =
                    match alwaysSetSource, firstAlwaysInit with
                    | Some (i, d), _                                -> [(i, d)]
                    | None, Some fst when lm.lg.usesWrappedOptional -> [(0, fst)]
                    | None, _                                       -> List.indexed ds
                ds2 |>
                List.mapi (fun k (i, d) ->
                    let cmp = getDeterminantTypeUpdateMacro lm d.determinant
                    let vi = sprintf "%s%02d" (AcnCreateFromAntlr.getAcnDeterminantPathName acnChildOrAcnParameterId) i
                    let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
                    let choicePath, _ = getAccessFromScopeNodeList relPath d.dependencyKind.isString lm pBase
                    cmp v vi (choicePath.accessPath.joined lm.lg) (k=0) (ds2.Length = 1))
            let bIsFirstIntValueSingle =
                match lm.lg.multiAcnUpdateFromAlwaysSetSource with
                | true  -> alwaysSetSource.IsSome
                | false -> firstAlwaysInit.IsSome
            // coverage g102-b: a source set on every path is compared without its flag, and the source the value was
            // copied from (alwaysSetSource) not at all
            let arrsLocalCheckEquality =
                List.zip ds setOnEveryPath |> List.indexed |>
                List.choose (fun (i, (d, bSetOnEveryPath)) ->
                    let vi = sprintf "%s%02d" (AcnCreateFromAntlr.getAcnDeterminantPathName acnChildOrAcnParameterId) i
                    let bCopiedFrom = (alwaysSetSource |> Option.map fst) = Some i
                    match bCopiedFrom, bSetOnEveryPath with
                    | true, _       -> None
                    | false, true   -> Some (getDeterminantTypeCheckEqualAlwaysSet lm d.determinant v vi)
                    | false, false  ->
                        let cmp = getDeterminantTypeCheckEqual lm d.determinant
                        let pBase, relPath = resolveDepScope r lm nestingScope pSrcRoot d.asn1Type
                        let choicePath, _ = getAccessFromScopeNodeList relPath d.dependencyKind.isString lm pBase
                        Some (cmp v vi (choicePath.accessPath.joined lm.lg) (isAlwaysInit d)))
            // the determinant is set whenever the update succeeds (else ret / result is FALSE and the check after it stops
            // the encoding), except by a no-source arm that leaves it unset (Issue 123)
            let noSource = noSourceArm bForceInitFlag child
            let init =
                match bIsFirstIntValueSingle, noSource with
                | false, NoSourceLeavesUnset                        -> MaybeUninitialized
                | true, _ | false, (NoSourceDefault | NoSourceFails) -> AlwaysInitialized
            let bSetInitFlag = setsInitFlag lm bForceInitFlag init
            let bNoSourceDefault, bNoSourceLeavesUnset =
                match noSource with
                | NoSourceDefault       -> true, false
                | NoSourceLeavesUnset   -> false, true
                | NoSourceFails         -> false, false
            let updateStatement = multiAcnUpdate (vTarget.accessPath.joined lm.lg) c_name0 (errCode.errCodeName) (localVars child setOnEveryPath) (arrsLocalUpdateStatements |> List.map (fun u -> u.updateBody)) arrsGetFirstIntValue bIsFirstIntValueSingle arrsLocalCheckEquality (initExpr r lm m child.Type) bSetInitFlag bNoSourceDefault bNoSourceLeavesUnset
            // coverage step 12e: the determinant takes the value of one of the sources, after all their switches ran
            {updateBody = updateStatement; init = init; updOutcome = lm.lg.encodeTemplateOutcome EncDeterminantMulti
             checkedSelectors = arrsLocalUpdateStatements |> List.collect (fun u -> u.checkedSelectors)
             writesOnlyEnumItems = arrsLocalUpdateStatements |> List.forall (fun u -> u.writesOnlyEnumItems)}
        let testCaseFnc = agreedTestCaseValue (localUpdateFuns |> List.map (Option.map (fun res -> res.testCaseFnc)))

        let ret = Some(({AcnChildUpdateResult.updateAcnChildFnc = multiUpdateFunc; icdComments=icdComments; errCodes=errCode::restErrCodes ; testCaseFnc = testCaseFnc; localVariables = restLocalVariables}))
        forField d1 ret, ns

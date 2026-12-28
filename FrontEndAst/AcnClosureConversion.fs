/// Closure conversion for ACN cross-scope references.
/// Transforms implicit cross-scope ACN determinant references into explicit
/// acnParameters / acnArguments on ReferenceType boundaries.
/// Also rewrites AcnInsertedFieldDependencies so that resolveParam stops
/// at the new parameter level instead of following the chain to the original
/// ACN child.
/// After this transformation, the backend sees a single case:
/// acnParameters.Length > 0 → generate specialized function.
module AcnClosureConversion

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst


/// Check if 'prefix' is a prefix of 'full' (ScopeNode list comparison)
let private isPathPrefix (prefix: ScopeNode list) (full: ScopeNode list) : bool =
    let prefixLen = List.length prefix
    if prefixLen > List.length full then false
    else (List.take prefixLen full) = prefix


/// For a ReferenceType boundary at 'boundaryPath', find all AcnChild determinants
/// that are referenced by dependencies INSIDE the boundary but live OUTSIDE it.
/// These are the "consumer" cross-scope references: the type inside needs the
/// determinant value (e.g., for size, presence).  In the deferred model the
/// specialized function will call PatchDet on the received AcnInsertedFieldRef*.
///
/// An ACN parameter of the enclosing type is such a determinant only for the size of a CONTAINING SEQUENCE component
/// (q/issues.md Issue 78: `Inner <INTEGER:len> [] { p [size len] }`): the component is encoded by a specialised
/// function of its own (its region), which must receive the parameter to patch it. Any other use of a parameter by
/// the boundary itself is encoded inline by the enclosing function, which already holds the parameter; a CONTAINING
/// alternative of a parameterized CHOICE is the region of the whole CHOICE (createDeferredReferenceFunction).
let private findConsumerDeterminants (boundaryPath: ScopeNode list) (deps: AcnInsertedFieldDependencies) : Determinant list =
    deps.acnDependencies
    |> List.choose (fun dep ->
        let depTypePath = dep.asn1Type.ToScopeNodeList
        let detPath = dep.determinant.id.ToScopeNodeList
        // The dependent type must be inside the boundary
        // AND the determinant must be outside the boundary
        // AND the determinant must be an ACN inserted child (not already a parameter)
        if isPathPrefix boundaryPath depTypePath
           && not (isPathPrefix boundaryPath detPath) then
            // Skip boundary-level PresenceBool: when the OPTIONAL field IS the
            // boundary type itself, the presence check belongs to the parent
            // function (parent.exist.childName), not the child.
            let isBoundaryLevelPresence =
                (match dep.dependencyKind with AcnDepPresenceBool -> true | _ -> false)
                && depTypePath.Length <= boundaryPath.Length
            if isBoundaryLevelPresence then None
            else
                match dep.determinant, dep.dependencyKind, List.tryLast boundaryPath with
                | AcnChildDeterminant _, _, _ -> Some dep.determinant
                | AcnParameterDeterminant _, AcnDepSizeDeterminant_bit_oct_str_contain _, Some (SEQ_CHILD _)
                    when depTypePath = boundaryPath -> Some dep.determinant
                | AcnParameterDeterminant _, _, _ -> None
        else
            None)
    |> List.distinctBy (fun d -> d.id)


/// For a ReferenceType boundary at 'boundaryPath', find all AcnChild determinants
/// that are DEFINED inside the boundary but USED by types OUTSIDE it.
/// These are the "producer" cross-scope references: the type inside contains
/// the determinant (e.g., a length field in a header) and needs to receive an
/// AcnInsertedFieldRef* so it can call InitDet instead of normal encoding.
let private findProducerDeterminants (boundaryPath: ScopeNode list) (deps: AcnInsertedFieldDependencies) : AcnChild list =
    deps.acnDependencies
    |> List.choose (fun dep ->
        let depTypePath = dep.asn1Type.ToScopeNodeList
        let detPath = dep.determinant.id.ToScopeNodeList
        // The determinant must be inside the boundary
        // AND the dependent type must be outside the boundary
        if isPathPrefix boundaryPath detPath
           && not (isPathPrefix boundaryPath depTypePath) then
            // Skip sibling PresenceBool: when the dependent type is a sibling
            // of the boundary (same parent SEQUENCE), the presence check is a
            // same-level operation handled by the parent — no deferral needed.
            let isSiblingPresence =
                (match dep.dependencyKind with AcnDepPresenceBool -> true | _ -> false)
                && depTypePath.Length = boundaryPath.Length
                && detPath.Length = boundaryPath.Length
                && boundaryPath.Length >= 1
                && (List.take (boundaryPath.Length - 1) depTypePath) = (List.take (boundaryPath.Length - 1) boundaryPath)
            if isSiblingPresence then None
            else
                match dep.determinant with
                | AcnChildDeterminant acnChild -> Some acnChild
                | AcnParameterDeterminant _ -> None
        else
            None)
    |> List.distinctBy (fun ac -> ac.id)


/// Map AcnInsertedType to AcnParamType for parameter creation
let private mapInsertedTypeToParamType (insType: AcnInsertedType) (loc: SrcLoc) : AcnParamType =
    match insType with
    | AcnInsertedType.AcnInteger _ -> AcnPrmInteger loc
    | AcnInsertedType.AcnBoolean _ -> AcnPrmBoolean loc
    | AcnInsertedType.AcnNullType _ -> AcnPrmNullType loc
    | AcnInsertedType.AcnReferenceToEnumerated r ->
        AcnPrmRefType (r.modName, r.tasName)
    | AcnInsertedType.AcnReferenceToIA5String r ->
        AcnPrmRefType (r.modName, r.tasName)


/// The name of a cross-scope determinant (also the ACN argument that passes it)
let private determinantName (det: Determinant) : StringLoc =
    match det with
    | AcnChildDeterminant ac      -> ac.Name
    | AcnParameterDeterminant prm -> {StringLoc.Value = prm.name; Location = prm.loc}

/// Create an AcnParameter named prmName for a cross-scope determinant
let private createParam (resolvedType: Asn1Type) (det: Determinant) (prmName: string) : AcnParameter =
    let (ReferenceToType rPath) = resolvedType.id
    let name = determinantName det
    {
        AcnParameter.name = prmName
        asn1Type =
            match det with
            | AcnChildDeterminant ac      -> mapInsertedTypeToParamType ac.Type ac.Name.Location
            | AcnParameterDeterminant prm -> prm.asn1Type
        loc = name.Location
        id = ReferenceToType (rPath @ [PRM prmName])
    }

/// The names of the parameters a boundary adds for the determinants dets: the field's name, or, when another
/// parameter of the boundary has the same name, the field's path from its type assignment (q/issues.md Issue 52:
/// `c1 <header.sub.detail>` and `c2 <header.detail>` gave two parameters `detail` at the boundary `header`).
let private newParamNames (existingParams: AcnParameter list) (dets: Determinant list) : string list =
    let names = (existingParams |> List.map (fun p -> p.name)) @ (dets |> List.map (fun d -> (determinantName d).Value))
    dets |> List.map (fun d ->
        match names |> List.filter ((=) (determinantName d).Value) |> List.length with
        | 1 -> (determinantName d).Value
        | _ -> (d.id.AcnAbsPath |> List.skip 2 |> String.concat "-").Replace("#", "elm"))


/// The path of an ACN field / parameter from its type assignment, for error messages (`Top.a.b-h.n`).
let acnPathText (id: ReferenceToType) : string =
    id.AcnAbsPath |> List.skip 1 |> String.concat "."

/// An ACN field or parameter, for error messages.
let describeDeterminant (det: Determinant) : string =
    match det with
    | AcnChildDeterminant ac      -> sprintf "ACN field '%s'" (acnPathText ac.id)
    | AcnParameterDeterminant prm ->
        match prm.id.ToScopeNodeList |> List.rev with
        | _ :: rest -> sprintf "ACN parameter '%s' of '%s'" prm.name (acnPathText (ReferenceToType (List.rev rest)))
        | []        -> sprintf "ACN parameter '%s'" prm.name

/// Names of the generated code are compared as Ada compares identifiers: without regard to case.
let generatedNameKey (name: string) : string = (ToC name).ToUpperInvariant()

/// The parameters of a boundary (its own ones and the ones closure conversion adds) are named `<boundary path>_<name>`
/// in the generated code: two of them with the same name would be one parameter. A located error, raised before the
/// parameters are given identities (AstRoot.closureParamDeterminants is keyed by the parameter id).
let private checkBoundaryParamNames (boundaryPath: ScopeNode list) (existingParams: AcnParameter list) (added: (Determinant * AcnParameter) list) =
    let all =
        (existingParams |> List.map (fun p -> AcnParameterDeterminant p, p))
        @ added
    all
    |> List.groupBy (fun (_, p) -> generatedNameKey p.name)
    |> List.tryFind (fun (_, xs) -> xs.Length > 1)
    |> Option.iter (fun (_, xs) ->
        let sorted = xs |> List.sortBy (fun (_, p) -> p.loc.srcFilename, p.loc.srcLine, p.loc.charPos)
        let (d1, p1), (d2, p2) = sorted.Head, List.last sorted
        // the parameter's name in the generated code (AcnCreateFromAntlr.getAcnDeterminantLongName, compiled later)
        let generatedName (p: AcnParameter) = ToC ((p.id.AcnAbsPath.Tail |> String.concat "_").Replace("#", "elm"))
        let names =
            match generatedName p1 = generatedName p2 with
            | true  -> sprintf "the same name '%s'" (generatedName p1)
            | false -> sprintf "the names '%s' and '%s', which differ only in case (Ada does not distinguish them)," (generatedName p1) (generatedName p2)
        let msg =
            sprintf "Name collision of ACN fields: %s and %s are passed to '%s' as parameters with %s in the generated code. Rename one of them."
                (describeDeterminant d1) (describeDeterminant d2) (acnPathText (ReferenceToType boundaryPath)) names
        raise (SemanticError (p2.loc, msg)))


/// A dep rewrite instruction collected during the recursive AST walk.
/// Each entry describes one consumer determinant at one boundary.
type private DepRewrite = {
    /// The ReferenceType boundary (e.g., MyModule.PDU.payload)
    boundaryTypeId : ReferenceToType
    /// The original determinant outside the boundary: an ACN child, or (consumer only, Issue 78) an ACN parameter of
    /// the enclosing type
    originalDet    : Determinant
    /// The new AcnParameter created at this boundary
    newParam       : AcnParameter
    /// The boundary path (ScopeNode list) — deps whose asn1Type is inside
    /// this path and whose determinant matches originalDet will be rewritten.
    boundaryPath   : ScopeNode list
    /// Consumer parameters replace dependencies inside the referenced type.
    /// Producer parameters expose an inner determinant to the caller; they also replace the dependencies of
    /// consumers of that determinant inside the boundary that no consumer parameter or explicit argument claims
    /// (innermost producer boundary wins, Issues 398 / 335 / 325).
    rewriteInternal : bool
}


/// Recursively transform an Asn1Type tree, adding acnParameters and acnArguments
/// at each ReferenceType boundary that has cross-scope dependencies.
/// Processing is bottom-up: inner boundaries are transformed first, then outer ones.
/// Returns the transformed type and a list of dep rewrites to apply later.
let rec private transformType (deps: AcnInsertedFieldDependencies) (t: Asn1Type) : Asn1Type * DepRewrite list =
    // Step 1: Recurse into children (bottom-up)
    let t', childRewrites =
        match t.Kind with
        | Asn1TypeKind.Sequence sq ->
            let children', rewrites =
                sq.children |> List.map (fun c ->
                    match c with
                    | SeqChildInfo.Asn1Child ac ->
                        let t2, rw = transformType deps ac.Type
                        SeqChildInfo.Asn1Child { ac with Type = t2 }, rw
                    | SeqChildInfo.AcnChild _ -> c, [])
                |> List.unzip
            { t with Kind = Asn1TypeKind.Sequence { sq with children = children' } },
            rewrites |> List.concat

        | Asn1TypeKind.Choice ch ->
            let children', rewrites =
                ch.children |> List.map (fun c ->
                    let t2, rw = transformType deps c.Type
                    { c with Type = t2 }, rw)
                |> List.unzip
            { t with Kind = Asn1TypeKind.Choice { ch with children = children' } },
            rewrites |> List.concat

        | Asn1TypeKind.SequenceOf sqf ->
            let child', rw = transformType deps sqf.child
            { t with Kind = Asn1TypeKind.SequenceOf { sqf with child = child' } }, rw

        | Asn1TypeKind.ReferenceType rt ->
            // Recurse into the resolvedType. The size field of a CONTAINING is not one of a CONTAINING type assignment in it (another OCTET / BIT
            // STRING with the same path)
            let isOwnSize (d: AcnDependency) =
                match d.dependencyKind with
                | AcnDepSizeDeterminant_bit_oct_str_contain _   -> rt.encodingOptions.IsSome && d.asn1Type = t.id && Asn1AcnAstUtilFunctions.containingsAtSite rt.resolvedType > 0
                | _                                             -> false
            let resolvedType', rw = transformType {acnDependencies = deps.acnDependencies |> List.filter (isOwnSize >> not)} rt.resolvedType
            { t with Kind = Asn1TypeKind.ReferenceType { rt with resolvedType = resolvedType' } }, rw

        | _ -> t, []

    // Step 2: If this is a ReferenceType, apply boundary logic
    match t'.Kind with
    | Asn1TypeKind.ReferenceType rt ->
        let boundaryPath = t'.id.ToScopeNodeList
        // Consumer: determinant OUTSIDE, dependent type INSIDE (e.g., payload uses hdr.buffers-length)
        let consumerDets = findConsumerDeterminants boundaryPath deps
        // Producer: determinant INSIDE, dependent type OUTSIDE (e.g., hdr contains buffers-length)
        let producerDets = findProducerDeterminants boundaryPath deps |> List.map AcnChildDeterminant
        let allCrossDets = (consumerDets @ producerDets) |> List.distinctBy (fun d -> d.id)

        // Filter out determinants that are already covered: a
        // RefTypeArgumentDependency already connects this determinant to an
        // existing parameter at this boundary (whatever the parameter's name,
        // e.g. explicit "buffer-len" for determinant "buffers-length").  A
        // parameter that only has the determinant's name stands for another
        // field (q/issues.md Issue 52).
        let deterministsCoveredByRefTypeArg =
            deps.acnDependencies
            |> List.choose (fun dep ->
                match dep.dependencyKind with
                | AcnDepRefTypeArgument _prm
                    when dep.asn1Type = t'.id ->
                    // This dep says: the boundary type (t'.id) receives
                    // determinant dep.determinant via a RefTypeArgument.
                    Some dep.determinant.id
                | _ -> None)
            |> Set.ofList
        let newDets =
            allCrossDets
            |> List.filter (fun d -> not (Set.contains d.id deterministsCoveredByRefTypeArg))

        if newDets.IsEmpty then
            t', childRewrites
        else
            let newParams =
                List.zip newDets (newParamNames rt.resolvedType.acnParameters newDets)
                |> List.map (fun (d, prmName) -> createParam rt.resolvedType d prmName)
            checkBoundaryParamNames boundaryPath rt.resolvedType.acnParameters (List.zip newDets newParams)
            let newArgs = newDets |> List.map (fun d -> RelativePath [determinantName d])
            let resolvedType' =
                { rt.resolvedType with
                    acnParameters = rt.resolvedType.acnParameters @ newParams }
            let rt' =
                { rt with
                    resolvedType = resolvedType'
                    acnArguments = rt.acnArguments @ newArgs
                    hasExtraConstrainsOrChildrenOrAcnArgs = true }
            let t'' = { t' with Kind = Asn1TypeKind.ReferenceType rt' }

            // Record every new argument. Consumer determinants also rewrite
            // dependencies inside the referenced type. Producer determinants
            // keep their inner dependency but need the RefTypeArgument link so
            // the caller can address and patch the exposed determinant.
            let consumerDetIds = consumerDets |> List.map (fun d -> d.id) |> Set.ofList
            let newRewrites =
                List.zip newDets newParams
                |> List.map
                    (fun ((det: Determinant), (prm: AcnParameter)) ->
                        { DepRewrite.boundaryTypeId = t'.id
                          originalDet = det
                          newParam = prm
                          boundaryPath = boundaryPath
                          rewriteInternal = Set.contains det.id consumerDetIds })

            t'', childRewrites @ newRewrites

    | _ -> t', childRewrites


/// Apply collected dep rewrites to the dependency list.
/// For each consumer rewrite at a boundary:
///   1. REPLACE internal deps: deps where asn1Type is inside the boundary
///      and determinant is the original ACN child get their determinant
///      replaced with AcnParameterDeterminant(newParam).
///   2. ADD a RefTypeArgumentDependency: records that the boundary type
///      receives the original ACN child value via the new parameter.
///      This preserves the chain for the parent level and keeps the ACN
///      child "used" (avoiding validation errors).
///
/// In the backend, resolveParam stops at PRM nodes in deferred mode,
/// so the RefTypeArgumentDependency is NOT followed inside specialized
/// function bodies — it is only used at the parent level.
let private applyDepRewrites (deps: AcnInsertedFieldDependencies) (rewrites: DepRewrite list) : AcnInsertedFieldDependencies =
    if rewrites.IsEmpty then deps
    else
        // Step 1: replace internal deps
        // A consumer dependency takes the innermost boundary's parameter (the
        // rewrites of one type are listed inner first).  Otherwise a
        // dependency on a determinant exposed through several nested producer
        // boundaries takes the outermost one: that boundary is the child of
        // the dependent's scope.  Explicit ACN arguments (RefTypeArgument)
        // are never rewritten to a producer parameter: the caller passes the
        // determinant it declares for the referenced child.  A dependency
        // inside a producer boundary of its determinant (consumer inside the
        // producer) takes the innermost such boundary's parameter.
        let rewriteOf (dep: AcnDependency) =
            let matches =
                rewrites |> List.filter (fun rw ->
                    let dependentIsInside =
                        isPathPrefix rw.boundaryPath (dep.asn1Type.ToScopeNodeList)
                    dep.determinant.id = rw.originalDet.id
                    && dependentIsInside = rw.rewriteInternal)
            // Issues 398 / 335 / 325: a consumer inside a producer boundary of its own field (the field is a formal
            // of the function that encodes the consumer, e.g. `Hdr [] { kind, buf [size kind] }` with `data
            // <hdr.kind>` outside) reads the innermost such boundary's parameter, like a callee consumer: the decoder
            // reads `ref->value`, the producer's encoder patches it after its body (appendPatchDetCalls).  Without this
            // the dependency kept the ACN child, whose name in that function is the formal's (a pointer / record).
            // Explicit RefTypeArgument links inside the producer stay as they are (the caller passes its field).
            let producerAround =
                rewrites
                |> List.filter (fun rw ->
                    not rw.rewriteInternal && dep.determinant.id = rw.originalDet.id
                    && isPathPrefix rw.boundaryPath (dep.asn1Type.ToScopeNodeList))
                |> List.sortByDescending (fun rw -> rw.boundaryPath.Length)
                |> List.tryHead
            match matches |> List.tryFind (fun rw -> rw.rewriteInternal), dep.dependencyKind, producerAround with
            | Some rw, _, _                      -> Some rw
            | None, AcnDepRefTypeArgument _, _   -> None
            | None, _, Some rw                   -> Some rw
            | None, _, None                      -> matches |> List.sortBy (fun rw -> rw.boundaryPath.Length) |> List.tryHead
        let depsWithRewrite = deps.acnDependencies |> List.map (fun dep -> dep, rewriteOf dep)
        let rewrittenDeps =
            depsWithRewrite |> List.map (fun (dep, matchingRewrite) ->
                match matchingRewrite with
                | Some rw ->
                    { dep with determinant = AcnParameterDeterminant rw.newParam }
                | None -> dep)

        // A producer parameter is linked to its determinant only when some
        // dependency uses it, directly or through an enclosing producer
        // boundary of the same determinant.  The other producer parameters
        // keep the plain caller-local handling.
        let usedProducers =
            depsWithRewrite |> List.choose (fun (_, rw) ->
                match rw with
                | Some rw when not rw.rewriteInternal -> Some rw
                | _ -> None)
        let rewrites =
            rewrites |> List.filter (fun rw ->
                rw.rewriteInternal
                || usedProducers |> List.exists (fun used ->
                    used.originalDet.id = rw.originalDet.id && isPathPrefix used.boundaryPath rw.boundaryPath))

        // Step 2: add RefTypeArgumentDependency for each rewrite
        let newRefTypeArgDeps =
            rewrites |> List.map (fun rw ->
                { AcnDependency.asn1Type = rw.boundaryTypeId
                  determinant = rw.originalDet
                  dependencyKind = AcnDepRefTypeArgument rw.newParam })

        // Step 3: rewrite the newly added RefTypeArgDeps by outer boundary
        // rewrites.  Inner boundary deps (e.g., case1 → hdr.buffers-length)
        // must be rewritten to point to the outer boundary's parameter
        // (e.g., case1 → payload.PRM.buffers-length).
        // Self-rewrites are excluded: a dep created at boundary X is not
        // rewritten by X's own rewrite (asn1Type = boundaryPath → skip).
        let rewrittenNewDeps =
            newRefTypeArgDeps |> List.map (fun dep ->
                let matchingRewrite =
                    rewrites |> List.tryFind (fun rw ->
                        dep.determinant.id = rw.originalDet.id
                        && isPathPrefix rw.boundaryPath (dep.asn1Type.ToScopeNodeList)
                        && rw.boundaryPath <> (dep.asn1Type.ToScopeNodeList))
                match matchingRewrite with
                | Some rw ->
                    { dep with determinant = AcnParameterDeterminant rw.newParam }
                | None -> dep)

        { acnDependencies = rewrittenDeps @ rewrittenNewDeps }


/// Transform a module's type assignments
let private transformModule (deps: AcnInsertedFieldDependencies) (m: Asn1Module) : Asn1Module * DepRewrite list =
    let tas', rewrites =
        m.TypeAssignments
        |> List.map (fun ta ->
            let t', rw = transformType deps ta.Type
            { ta with Type = t' }, rw)
        |> List.unzip
    { m with
        TypeAssignments = tas'
        typeAssignmentsMap = tas' |> List.map (fun ta -> ta.Name.Value, ta) |> Map.ofList },
    rewrites |> List.concat


/// Error message for an ACN inserted field that determines nothing (shared with
/// the legacy check in BackendAst/Acn/AcnSequence.fs).
let unusedAcnInsertedFieldMessage (fieldName: string) (fieldType: AcnInsertedType) =
    let determinantUsage =
        match fieldType with
        | AcnInteger               _ -> "length"
        | AcnNullType              _ -> raise(BugErrorException "unusedAcnInsertedFieldMessage")
        | AcnBoolean               _ -> "presence"
        | AcnReferenceToEnumerated _ -> "presence"
        | AcnReferenceToIA5String  _ -> "presence"
    sprintf "Unused ACN inserted field.
                All fields inserted at ACN level (except NULL fields) must act as decoding determinants of other types.
                The field '%s' must either be removed or used as %s determinant of another ASN.1 type." fieldName determinantUsage


/// An ACN inserted field (not NULL) found while walking a type assignment,
/// with the referenced types enclosing it (innermost first).
type private AcnChildOccurrence = {
    acnChild   : AcnChild
    /// (boundary path, referenced type assignment) of every enclosing ReferenceType
    boundaries : (ScopeNode list * TypeAssignmentInfo) list
}

let rec private collectAcnChildren (boundaries: (ScopeNode list * TypeAssignmentInfo) list) (t: Asn1Type) : AcnChildOccurrence list =
    match t.Kind with
    | Asn1TypeKind.Sequence sq ->
        sq.children |> List.collect (fun c ->
            match c with
            | SeqChildInfo.Asn1Child ac -> collectAcnChildren boundaries ac.Type
            | SeqChildInfo.AcnChild ac ->
                match ac.Type with
                | AcnNullType _ -> []
                | AcnInteger _
                | AcnBoolean _
                | AcnReferenceToEnumerated _
                | AcnReferenceToIA5String _ -> [{ acnChild = ac; boundaries = boundaries }])
    | Asn1TypeKind.Choice ch ->
        ch.children |> List.collect (fun c -> collectAcnChildren boundaries c.Type)
    | Asn1TypeKind.SequenceOf sqf ->
        collectAcnChildren boundaries sqf.child
    | Asn1TypeKind.ReferenceType rt ->
        let boundary = t.id.ToScopeNodeList, { TypeAssignmentInfo.modName = rt.modName.Value; tasName = rt.tasName.Value }
        collectAcnChildren (boundary :: boundaries) rt.resolvedType
    | Asn1TypeKind.Integer _
    | Asn1TypeKind.Real _
    | Asn1TypeKind.IA5String _
    | Asn1TypeKind.NumericString _
    | Asn1TypeKind.OctetString _
    | Asn1TypeKind.NullType _
    | Asn1TypeKind.TimeType _
    | Asn1TypeKind.BitString _
    | Asn1TypeKind.Boolean _
    | Asn1TypeKind.Enumerated _
    | Asn1TypeKind.ObjectIdentifier _ -> []


/// ACN fields whose determined type lies outside the type assignment that
/// declares them (acn-v2 only).
///
/// Example: `Chain ::= SEQUENCE { first Byte, second Last OPTIONAL }` with
/// `Byte [] { more BOOLEAN [], ... }` and `second [present-when first.more]`.
/// Inside Chain, closure conversion passes `more` to the specialized encoder of
/// `first`, and Chain patches it once `second` is known.  The standalone
/// Byte encoder has nobody to take the value from, so no standalone ACN
/// encoder/decoder (and no automatic test case) is generated for Byte; a
/// warning is emitted instead.  This is the same treatment as for types with
/// ACN parameters.  The legacy backend rejects such grammars with
/// "Unused ACN inserted field" (checked per type in AcnSequence.fs).
///
/// An ACN field that determines nothing is rejected with the legacy error:
/// at the type assignment's own instance unless some usage exports it, and at a
/// usage of a type assignment that has no standalone function.
///
/// Returns the type assignments that get no standalone ACN functions.
let findTassesWithExportedDeterminants (r: AstRoot) (deps: AcnInsertedFieldDependencies) : Set<TypeAssignmentInfo> =
    let occurrences =
        r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments)
        |> List.collect (fun ta -> collectAcnChildren [] ta.Type)
    let consumersOf =
        deps.acnDependencies
        |> List.choose (fun d ->
            match d.determinant with
            | AcnChildDeterminant ac -> Some (ac.id, d.asn1Type.ToScopeNodeList)
            | AcnParameterDeterminant _ -> None)
        |> List.groupBy fst
        |> List.map (fun (id, xs) -> id, xs |> List.map snd)
        |> Map.ofList
    // (referenced type assignment, path of the field relative to it) for every
    // field consumed outside a ReferenceType boundary.
    let exported =
        occurrences |> List.collect (fun occ ->
            let fieldPath = occ.acnChild.id.ToScopeNodeList
            let consumers = consumersOf.TryFind occ.acnChild.id |> Option.defaultValue []
            occ.boundaries |> List.choose (fun (boundaryPath, tas) ->
                match consumers |> List.exists (fun c -> not (isPathPrefix boundaryPath c)) with
                | true  -> Some (tas, List.skip boundaryPath.Length fieldPath)
                | false -> None))
        |> Set.ofList
    let rootKey (occ: AcnChildOccurrence) =
        match occ.acnChild.id.ToScopeNodeList with
        | (MD modName)::(TA tasName)::relPath -> { TypeAssignmentInfo.modName = modName; tasName = tasName }, relPath
        | _ -> raise(BugErrorException (sprintf "unexpected ACN field path %s" occ.acnChild.id.AsString))
    let unconsumed =
        occurrences |> List.filter (fun occ -> not (consumersOf.ContainsKey occ.acnChild.id))
    // Type assignments whose own instance has a field consumed only by an
    // enclosing type (at some usage of the type assignment).
    let exporting =
        unconsumed |> List.choose (fun occ ->
            let key = rootKey occ
            match exported.Contains key with
            | true  -> Some (fst key, (snd key, occ.acnChild))
            | false -> None)
        |> List.distinctBy fst
    let exportingSet = exporting |> List.map fst |> Set.ofList
    // A field nobody consumes is an error when a function is generated from
    // this instance: the type assignment's own instance, or a usage of a type
    // assignment that has no standalone function.  Under a usage of any other
    // type assignment the generated code calls that type's own function,
    // which is checked at its own instance.
    unconsumed |> List.iter (fun occ ->
        let isChecked =
            match exported.Contains (rootKey occ), occ.boundaries with
            | true,  _                  -> false
            | false, []                 -> true
            | false, (_, innerTas) :: _ -> exportingSet.Contains innerTas
        match isChecked with
        | true  -> raise(SemanticError(occ.acnChild.Name.Location, unusedAcnInsertedFieldMessage occ.acnChild.Name.Value occ.acnChild.Type))
        | false -> ())
    exporting |> List.iter (fun (tas, (relPath, acnChild)) ->
        let fieldName = relPath |> List.map (fun n -> n.StrValue) |> String.concat "."
        let msg =
            sprintf "ACN field '%s' determines a field outside type '%s'; with --acn-v2 its value is determined by the enclosing type, so no standalone ACN encoder/decoder is generated for '%s'."
                fieldName tas.tasName tas.tasName
        System.Console.Error.WriteLine(AntlrParse.formatSemanticWarning acnChild.Name.Location msg))
    exportingSet


/// Main entry point: transform the entire AST and rewrite deps.
/// Cross-scope ACN references become explicit acnParameters/acnArguments.
/// Dependencies are rewritten so that resolveParam stops at the new parameter
/// level instead of following the chain to the original ACN child.
/// Called only when args.acnDeferred = true, after CheckLongReferences.
let closureConvertAcnReferences (r: AstRoot) (deps: AcnInsertedFieldDependencies) : AstRoot * AcnInsertedFieldDependencies =
    let tassesWithExportedDeterminants = findTassesWithExportedDeterminants r deps
    let files', allRewrites =
        r.Files
        |> List.map (fun f ->
            let modules', rewrites =
                f.Modules |> List.map (transformModule deps) |> List.unzip
            { f with Modules = modules' }, rewrites |> List.concat)
        |> List.unzip

    let allRewrites = allRewrites |> List.concat

    // Rebuild the lookup maps to be consistent with the transformed type assignments
    let modulesMap' =
        files'
        |> List.collect (fun f -> f.Modules)
        |> List.map (fun m -> m.Name.Value, m)
        |> Map.ofList

    let typeAssignmentsMap' =
        files'
        |> List.collect (fun f ->
            f.Modules |> List.collect (fun m ->
                m.TypeAssignments |> List.map (fun ta ->
                    (m.Name.Value, ta.Name.Value), ta)))
        |> Map.ofList

    let newAst =
        { r with
            Files = files'
            modulesMap = modulesMap'
            typeAssignmentsMap = typeAssignmentsMap'
            tassesWithExportedDeterminants = tassesWithExportedDeterminants }

    let newDeps = applyDepRewrites deps allRewrites

    let closureParamDeterminants =
        // a parameter passed on (Issue 78) stands for what the enclosing parameter stands for: its RefTypeArgument link
        allRewrites |> List.choose (fun rw ->
            match rw.originalDet with
            | AcnChildDeterminant ac    -> Some (rw.newParam.id, ac.id)
            | AcnParameterDeterminant _ -> None)
        |> Map.ofList

    { newAst with closureParamDeterminants = closureParamDeterminants }, newDeps

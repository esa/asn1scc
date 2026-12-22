module LangGeneric_python

open System.Linq
open AbstractMacros
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open CommonTypes
open System.Numerics
open DAst
open DAstUtilFunctions
open FsUtils
open Language
open System.IO
open System
// open ProofGen // TODO
// open ProofAst // TODO

let rec resolveReferenceType(t: Asn1TypeKind): Asn1TypeKind =
    match t with
    | ReferenceType rt -> resolveReferenceType rt.resolvedType.Kind
    | _ -> t

let isPythonPrimitive (t: Asn1TypeKind) =
    match resolveReferenceType t with
    | Integer _ | Real _ | NullType _ | Boolean _ -> true
    | _ -> false

let initMethSuffix k =
    match isPythonPrimitive k with
    | false ->
    match k with
        | BitString bitString -> ""
        | _ -> "()"
    | true -> ""

let isEnumForPythonelseFalse (k: Asn1TypeKind): bool =
    match ST.lang with
    | Python ->
        match resolveReferenceType k with
        | Enumerated e -> true
        | _ -> false
    | _ -> false

let isSequenceForPythonelseFalse (k: Asn1TypeKind): bool =
    match ST.lang with
    | Python ->
        match k with
        | Sequence s -> true
        | _ -> false
    | _ -> false

let isOctetStringForPythonelseFalse (k: Asn1TypeKind): bool =
    match ST.lang with
    | Python ->
        match k with
        | OctetString s -> true
        | _ -> false
    | _ -> false

let uperExprMethodCall (k: Asn1TypeKind) (sChildInitExpr: string) =
    let isSequence = isSequenceForPythonelseFalse k
    let isEnum = isEnumForPythonelseFalse k
    let isOctetString = isOctetStringForPythonelseFalse k

    match isSequence || sChildInitExpr.Equals("None") || isEnum || isOctetString with
    | true -> ""
    | false -> initMethSuffix k

type LangBasic_python() =
    inherit ILangBasic()
    
    override this.cmp (s1:string) (s2:string) = s1 = s2
    override this.isCaseSensitive = true
    override this.keywords = python_keywords
    override this.isKeyword (token) = python_keywords.Contains token
    override this.OnTypeNameConflictTryAppendModName = false
    override this.declare_IntegerNoRTL = "", "int", "INTEGER"
    override this.declare_PosIntegerNoRTL = "", "int", "INTEGER"
    override this.getRealRtlTypeName = "", "float", "REAL"
    override this.getObjectIdentifierRtlTypeName relativeId =
        let asn1Name = if relativeId then "RELATIVE-OID" else "OBJECT IDENTIFIER"
        "", "Asn1ObjectIdentifier", asn1Name
    override this.getTimeRtlTypeName timeClass =
        let asn1Name = "TIME"
        match timeClass with
        | Asn1LocalTime                    _ -> "", "Asn1LocalTime", asn1Name
        | Asn1UtcTime                      _ -> "", "Asn1UtcTime", asn1Name
        | Asn1LocalTimeWithTimeZone        _ -> "", "Asn1TimeWithTimeZone", asn1Name
        | Asn1Date                           -> "", "Asn1Date", asn1Name
        | Asn1Date_LocalTime               _ -> "", "Asn1DateLocalTime", asn1Name
        | Asn1Date_UtcTime                 _ -> "", "Asn1DateUtcTime", asn1Name
        | Asn1Date_LocalTimeWithTimeZone   _ -> "", "Asn1DateTimeWithTimeZone", asn1Name
    override this.getNullRtlTypeName = "", "NullType", "NullType"
    override this.getBoolRtlTypeName = "", "bool", "bool"

let isClassVariable (receiverId: string) : bool =
        // True when the receiverId is an instance attribute that needs "self." prefix.
        // "self" itself is the receiver parameter — no prefix needed (would produce "self.self.field").
        receiverId <> "self" && receiverId.StartsWith("self")

// Helper type to store cross-sequence ACN dependency information
type CrossSequenceAcnDep = {
    acnChildId: ReferenceToType
    acnChildCName: string
    dependency: AcnDependency
}

// Helper function to find ACN children in a child sequence that have dependencies on fields in the parent sequence
// Takes the child sequence's ACN children and checks which ones depend on fields outside the child sequence
// Returns information about the ACN child ID and its dependency
let findCrossSequenceAcnDeps (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (parentSeqType:Asn1AcnAst.Asn1Type) (childSeqType:Asn1AcnAst.Asn1Type) (childSeqAcnChildren: Asn1AcnAst.AcnChild list) : CrossSequenceAcnDep list =
    // printfn "[DEBUG] findCrossSequenceAcnDeps: Checking child sequence %s (parent: %s) ACN children for cross-sequence dependencies" (childSeqType.id.AsString) (parentSeqType.id.AsString)
    // printfn "[DEBUG] findCrossSequenceAcnDeps: Child sequence has %d ACN children" childSeqAcnChildren.Length

    // For each ACN child in the child sequence, check if it has dependencies on fields in the parent sequence (outside the child sequence)
    let result =
        childSeqAcnChildren
        |> List.choose (fun acnChild ->
            // printfn "[DEBUG] findCrossSequenceAcnDeps: Checking ACN child %s (id: %s) for cross-sequence dependencies" acnChild.Name.Value (acnChild.id.AsString)

            // Find dependencies where this ACN child is the determinant
            let relevantDeps =
                deps.acnDependencies
                |> List.filter (fun d -> d.determinant.id = acnChild.id)

            // printfn "[DEBUG] findCrossSequenceAcnDeps: Found %d dependencies for ACN child %s" relevantDeps.Length acnChild.Name.Value

            // Check if any dependency references a field in the parent sequence (outside the child sequence)
            relevantDeps
            |> List.tryFind (fun dep ->
                // Check if the dependency's asn1Type (the field that determines the ACN child's value) is outside the child sequence
                let depFieldPath = dep.asn1Type.AsString
                let parentPath = parentSeqType.id.AsString
                let childPath = childSeqType.id.AsString

                // printfn "[DEBUG] findCrossSequenceAcnDeps: Checking dependency - ACN child uses field: %s" depFieldPath

                // The field is in the parent (outside child) if:
                // 1. It starts with the parent path
                // 2. It doesn't start with the child path (or is not nested inside child path)
                let isOutsideChild = depFieldPath.StartsWith(parentPath) && not (depFieldPath.StartsWith(childPath + "#") || depFieldPath.StartsWith(childPath + ".") || depFieldPath = childPath)

                // if isOutsideChild then
                    // printfn "[DEBUG] findCrossSequenceAcnDeps: >>> CROSS-SEQUENCE DEPENDENCY FOUND! ACN child %s (in %s) needs to access field %s (outside child sequence)" acnChild.Name.Value childPath depFieldPath

                isOutsideChild
            )
            |> Option.map (fun dep ->
                {
                    acnChildId = acnChild.id
                    acnChildCName = AcnCreateFromAntlr.getAcnDeterminantName acnChild.id
                    dependency = dep
                }
            )
        )

    // printfn "[DEBUG] findCrossSequenceAcnDeps: Returning %d cross-sequence ACN dependencies" result.Length
    result
    
type LangGeneric_python() =
    inherit ILangGeneric()

    // Children that isAcnInlineRequired inlined for a CHOICE selected at the site by a determinant outside the child
    // (i400): filled while the backend AST is built, read when the program units are rendered.
    let siteSelectedChoiceInlinedIds = System.Collections.Generic.HashSet<ReferenceToType>()
    // CHOICEs selected at the site by a field of an enclosing type that are not inlined (fail-closed shapes): the class
    // method of such an inline CHOICE raises (i400 round 5)
    let unsupportedInlineChoiceIds = System.Collections.Generic.HashSet<ReferenceToType>()
    // (parent id, child backend name, child ASN.1 name, determinant names) of the children whose CHOICE is selected by a determinant
    // whose Python local name is not unique: the parent's method raises at that child (i400 review r4 #3)
    let ambiguousDeterminantChildren = System.Collections.Generic.HashSet<ReferenceToType * string * string * string>()

    override _.amberDecodePrefix = ""

    override _.programUnitImportStatement (puName: string) : string option =
        Some $"import asn1pylib.asn1src.{puName}\n"

    // Python needs deep-field-access resolution and deduplication to decide which types a
    // program unit renders and with which ACN context, because inline ACN encoding produces a
    // richer (parent-context) variant of a type than its standalone definition. Returns the
    // ordered (tasForFlags, fullType, encDecType) triples for the generic driver to render.
    override _.selectProgramUnitRenderTypes (pu: DAst.ProgramUnit) (tases: DAst.TypeAssignment list) (getResolvedTypeAndChildren: DAst.Asn1Type -> DAst.Asn1Type list) : (DAst.TypeAssignment * DAst.Asn1Type * DAst.Asn1Type) list =
        // Helper function to detect if a type uses deep field access (inline ACN encoding)
        let typeHasDeepFieldAccess (t: DAst.Asn1Type) : bool =
            getResolvedTypeAndChildren t
            |> List.exists (fun typ ->
                match typ.Kind with
                | Sequence seq ->
                    // Check if this sequence has ACN children with presence dependencies
                    seq.children |> List.exists (function
                        | AcnChild cld -> cld.deps.acnDependencies
                                          |> List.filter(function dep -> dep.dependencyKind.IsAcnDepPresence)
                                          |> List.isEmpty
                                          |> not
                        | _ -> false
                    )
                | _ -> false
            )

        // Replaces the body of the type's ACN encode / decode methods by a raise. Used for an inline type that its
        // parent always encodes / decodes inline because a present-when below it reads a determinant of the parent
        // (isAcnInlineRequired, siteSelectedChoiceInlined): no generated code calls these methods, and their body
        // would read the parent's local determinant (NameError, i400 design review).
        let markAcnMethodsUnusable (reason: string) (t: DAst.Asn1Type) : DAst.Asn1Type =
            let raiseLine = sprintf "    raise Asn1Exception(\"%s\")" reason
            let addComment (body: string) =
                let lines = body.Split('\n') |> Array.toList
                match lines |> List.tryFindIndex (fun l -> l.StartsWith "def ") with
                | Some i ->
                    // the body: the lines after the def that are blank or indented; what follows (another def or
                    // decorator) is kept
                    let rest = lines.[i + 1 ..]
                    let after = rest |> List.skipWhile (fun l -> l.Trim() = "" || l.StartsWith " " || l.StartsWith "\t")
                    (lines.[.. i] @ [raiseLine; ""] @ after) |> String.concat "\n"
                | None -> body
            let mark (f: AcnFunction) = { f with func = f.func |> Option.map addComment }
            match t.Kind with
            | Sequence s -> { t with Kind = Sequence { s with acnEncFunction = mark s.acnEncFunction; acnDecFunction = mark s.acnDecFunction } }
            | Choice c -> { t with Kind = Choice { c with acnEncFunction = mark c.acnEncFunction; acnDecFunction = mark c.acnDecFunction } }
            | SequenceOf s -> { t with Kind = SequenceOf { s with acnEncFunction = mark s.acnEncFunction; acnDecFunction = mark s.acnDecFunction } }
            | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
            | ReferenceType _ | ObjectIdentifier _ | TimeType _ -> t

        // The ACN methods of an inline type that cannot work on their own: its parent encodes / decodes it inline (they
        // are never called), or it is a CHOICE selected by a field of an enclosing type that the Python backend does
        // not inline in this shape (they would read that field's local, unbound)
        let markUnusableInlineMethods (t: DAst.Asn1Type) : DAst.Asn1Type option =
            match siteSelectedChoiceInlinedIds.Contains t.id, unsupportedInlineChoiceIds.Contains t.id with
            | true, _ ->
                Some (markAcnMethodsUnusable "not usable on its own: a present-when in this type reads a field of the enclosing type, which encodes / decodes this value inline" t)
            | false, true ->
                Some (markAcnMethodsUnusable "not supported by the Python backend: a present-when in this CHOICE reads a field of an enclosing type, which cannot encode / decode it inline here" t)
            | false, false -> None

        // The parent's call of a child whose CHOICE is selected by a determinant with an ambiguous Python local name
        // (recorded by isAcnInlineRequired) becomes a raise, encode and decode: the class method would write the
        // CHOICE index (wrong bytes) or read the wrong local. Only the call line is replaced, so an absent OPTIONAL
        // child still encodes / decodes (i400 review r4 #3, q/issues.md Issue 429).
        let raiseAtAmbiguousChildren (t: DAst.Asn1Type) : DAst.Asn1Type =
            let calls = ambiguousDeterminantChildren |> Seq.filter (fun (pid, _, _, _) -> pid = t.id) |> Seq.toList
            match calls with
            | [] -> t
            | _ ->
                let rewrite (body: string) =
                    calls |> List.fold (fun (b: string) (_, chName, asn1Name, detNames) ->
                        let msg =
                            sprintf "raise Asn1Exception(\"%s is selected by present-when on a field whose generated local name (%s) is not unique in this type: not supported by the Python backend\")" asn1Name detNames
                        let enc = System.Text.RegularExpressions.Regex(@"(?m)^([ \t]*)self\." + System.Text.RegularExpressions.Regex.Escape chName + @"\.encode_acn\(.*$")
                        let dec = System.Text.RegularExpressions.Regex(@"(?m)^([ \t]*)(\w+_" + System.Text.RegularExpressions.Regex.Escape chName + @")\s*=\s*[\w\.]+\.decode_acn\(.*$")
                        let b = enc.Replace(b, "$1" + msg)
                        // the local keeps an assignment (None) before the raise, so the rest of the method still binds it
                        dec.Replace(b, "$1$2 = None\n$1" + msg)) body
                let fix (f: AcnFunction) = { f with func = f.func |> Option.map rewrite }
                match t.Kind with
                | Sequence sq -> { t with Kind = Sequence { sq with acnEncFunction = fix sq.acnEncFunction; acnDecFunction = fix sq.acnDecFunction } }
                | Choice _ | SequenceOf _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _
                | Boolean _ | Enumerated _ | ReferenceType _ | ObjectIdentifier _ | TimeType _ -> t

        // STEP 1: Pre-process types with deep field access.
        // Build a map: typeId -> (render triple, canonical key)
        let deepFieldAccessMap =
            let tasesNeedingDeepFieldAccess =
                tases |> List.filter (fun tas -> typeHasDeepFieldAccess tas.Type)

            if tasesNeedingDeepFieldAccess.IsEmpty then
                Map.empty
            else
                // Flatten and deduplicate types with deep field access
                let allTypesFromAllTases =
                    tasesNeedingDeepFieldAccess |>
                    List.collect(fun tas ->
                        let allChildrenRaw = getResolvedTypeAndChildren tas.Type

                        // Keep types that should generate code:
                        // 1. Types with TypeDefinition (top-level TAS types)
                        // 2. Resolved Sequences/Choices (even if they don't have TypeDefinition)
                        let allChildren =
                            allChildrenRaw
                            // Remove children not defined in the current PU -> No deep field access over module boundaries (ACN User Manual 4.2)
                            |> List.filter (fun t -> ToC t.moduleName = ToC pu.name)
                            |> List.filter (fun t ->
                                match t.typeDefinitionOrReference.IsTypeDefinition, t.Kind with
                                | true, _ -> true
                                | false, Sequence _ -> true
                                | false, SequenceOf _ -> true
                                | false, Choice _ -> true
                                | false, _ -> false
                            )

                        allChildren |> List.map (fun t -> (tas, t))
                    )

                // Deduplicate by type name, keeping the version with more children
                let deduplicatedTypes =
                    allTypesFromAllTases
                    |> List.groupBy (fun (tas, t) ->
                        match t.tasInfo with
                        | Some ti -> $"{ti.modName}.{ti.tasName}"
                        | None -> t.id.AsString
                    )
                    |> List.filter (fun (typeKey, _) ->
                        // A type that has its own top-level TAS must generate its own class body
                        // via the normal path, not reuse a richer inline ACN variant cached here.
                        not (tases |> List.exists (fun tas ->
                            match tas.Type.id.tasInfo with
                            | Some ti -> $"{ti.modName}.{ti.tasName}" = typeKey
                            | None -> false))
                    )
                    |> List.map (fun (typeKey, tasTypePairs) ->
                        // Pick the "richest" version - the one with more children in its Sequence
                        let chosen = tasTypePairs |> List.maxBy (fun (tas, t) ->
                            match t.Kind with
                            | Sequence seq -> seq.children.Length
                            | _ -> 0
                        )
                        (typeKey, chosen)
                    )

                // For each unique type, compute its render triple (with correct ACN context)
                let mapEntries =
                    deduplicatedTypes |> List.collect(fun (canonicalKey, (parentTas, encDecCls)) ->
                        // The type's own type assignment, if it has one in this unit (the origin of the group
                        // key: tasInfo Some = "ModuleName.TypeName"). An inline SEQUENCE / CHOICE has none
                        // (tasInfo None, key = its path): its class body is the type itself, and the call flags
                        // come from the parent TAS. (Issue 400: the TAS used to be looked up by the last component
                        // of the path, so an inline type got the parent's class body: a second class of the
                        // parent and no class of its own.)
                        // Own = the type assignment's type is this very type (same id), not a type it inherits
                        // its tasInfo from.
                        let ownTas =
                            match encDecCls.tasInfo with
                            | Some ti ->
                                tases |> List.tryFind (fun tas ->
                                    match tas.Type.id.tasInfo with
                                    | Some tasTi ->
                                        tasTi.modName = ti.modName && tasTi.tasName = ti.tasName && tas.Type.id = encDecCls.id
                                    | None -> false)
                            | None -> None
                        let correctTas =
                            match ownTas with
                            | Some tas -> tas
                            | None -> parentTas

                        // The class body to print, or None when this entry must print no class.
                        let fullCls  =
                            match encDecCls.typeDefinitionOrReference with
                            | TypeDefinition td ->
                                match ownTas with
                                | Some tas -> Some tas.Type
                                | None -> Some encDecCls
                            | ReferenceToExistingDefinition ref ->
                                match tasesNeedingDeepFieldAccess |> List.tryFind (fun tas -> ToC tas.python_name = ToC ref.typedefName) with
                                | Some myTas -> Some myTas.Type
                                // A reference to a class that is not a type assignment of its own (e.g. the inline
                                // CHOICE of a referenced SEQUENCE, Outer.body.item -> ASN1SCC_Body_item): the type
                                // assignment that defines it prints that class. This entry used to print the
                                // parent's class body (fullCls = parent TAS): a second class ASN1SCC_Outer carrying the
                                // CHOICE's methods (i400 review finding 8).
                                | None -> None

                        // An inline type that its parent encodes / decodes inline because a present-when below it
                        // reads a determinant of the parent (recorded by isAcnInlineRequired during the backend
                        // construction, which runs before this rendering): its own methods are never called and would
                        // read the parent's local determinant; they raise instead.
                        let encDecCls =
                            match ownTas with
                            | Some _ -> raiseAtAmbiguousChildren encDecCls
                            | None ->
                                match markUnusableInlineMethods encDecCls with
                                | Some marked -> marked
                                | None -> raiseAtAmbiguousChildren encDecCls

                        match fullCls with
                        | None -> []
                        | Some fullCls ->
                            let renderTriple = (correctTas, fullCls, encDecCls)

                            // Store with multiple keys so it can be looked up flexibly:
                            // full scope path and canonical name.
                            let keys =
                                [
                                    encDecCls.id.AsString  // Full path
                                    canonicalKey           // Canonical name
                                ] |> List.distinct

                            keys |> List.map (fun key -> (key, (renderTriple, canonicalKey)))
                    )

                mapEntries |> Map.ofList

        // STEP 2: Build a flattened, deduplicated list of all types to generate.
        // First, collect ALL types from ALL tases
        let allTypesFromAllTases =
            tases |> List.collect (fun tas ->
                let allChildrenRaw = getResolvedTypeAndChildren tas.Type

                // Apply same filtering as STEP 1
                let allChildren =
                    allChildrenRaw
                    |> List.filter (fun t -> ToC t.moduleName = ToC pu.name)
                    |> List.filter (fun t ->
                        match t.typeDefinitionOrReference.IsTypeDefinition, t.Kind with
                        | true, _ -> true
                        | false, Sequence _ -> true
                        | false, SequenceOf _ -> true
                        | false, Choice _ -> true
                        | false, _ -> false
                    )

                allChildren |> List.map (fun t -> (tas, t))
            )

        // Deduplicate by canonical key, keeping the richest version.
        // TypeDefinition versions always win over ReferenceToExistingDefinition.
        let deduplicatedTypeMap =
            allTypesFromAllTases
            |> List.groupBy (fun (tas, t) ->
                match t.tasInfo with
                | Some ti -> $"{ti.modName}.{ti.tasName}"
                | None -> t.id.AsString
            )
            |> List.map (fun (canonicalKey, tasTypePairs) ->
                let chosen = tasTypePairs |> List.maxBy (fun (tas, t) ->
                    let isTypeDef = if t.typeDefinitionOrReference.IsTypeDefinition then 10000 else 0
                    let childCount = match t.Kind with | Sequence seq -> seq.children.Length | _ -> 0
                    isTypeDef + childCount
                )
                (canonicalKey, chosen)
            )
            |> Map.ofList

        // Helper function to determine which TAS owns a type
        let getOwningTasKey (canonicalKey: string) (parentTas: DAst.TypeAssignment) =
            let parts = canonicalKey.Split('.')
            if parts.Length >= 2 then
                let modName = parts.[0]
                let tasName = parts.[parts.Length - 1]

                let owningTas = tases |> List.tryFind (fun tas ->
                    match tas.Type.id.tasInfo with
                    | Some ti -> ti.modName = modName && ti.tasName = tasName
                    | None -> false
                )

                match owningTas with
                | Some tas ->
                    match tas.Type.id.tasInfo with
                    | Some ti -> $"{ti.modName}.{ti.tasName}"
                    | None -> canonicalKey
                | None ->
                    match parentTas.Type.id.tasInfo with
                    | Some ti -> $"{ti.modName}.{ti.tasName}"
                    | None -> canonicalKey
            else
                match parentTas.Type.id.tasInfo with
                | Some ti -> $"{ti.modName}.{ti.tasName}"
                | None -> canonicalKey

        // Group types by which TAS they belong to, PRESERVING ORIGINAL ORDER
        // (critical for Python where classes must be defined before use).
        let typesByOwningTas =
            allTypesFromAllTases
            |> List.choose (fun (tas, typ) ->
                let canonicalKey =
                    match typ.tasInfo with
                    | Some ti -> $"{ti.modName}.{ti.tasName}"
                    | None -> typ.id.AsString

                match deduplicatedTypeMap.TryFind(canonicalKey) with
                | Some (chosenTas, chosenTyp) when chosenTyp.id.AsString = typ.id.AsString ->
                    let owningTasKey = getOwningTasKey canonicalKey tas
                    Some (owningTasKey, typ)
                | _ -> None
            )
            // Full type definitions are always last, so group by key and take the last element
            |> List.groupBy (fun (tasKey, typ) -> (tasKey, typ.id.AsString))
            |> List.map (fun (tasKey, items) -> items |> List.last)
            // Deduplicate: for each type ID, keep only the first TAS that owns it
            |> List.groupBy (fun (tasKey, typ) -> typ.id.AsString)
            |> List.collect (fun (typeId, items) -> items |> List.take 1)
            |> List.groupBy fst
            |> List.map (fun (tasKey, items) -> (tasKey, items |> List.map snd))
            |> Map.ofList

        // Helper function to look up types in the deepFieldAccessMap
        let tryFindInMap (t: DAst.Asn1Type) =
            let canonicalKey =
                match t.tasInfo with
                | Some ti -> Some $"{ti.modName}.{ti.tasName}"
                | None -> None

            let possibleKeys = [Some t.id.AsString; canonicalKey] |> List.choose id

            possibleKeys
            |> List.tryPick (fun key ->
                if deepFieldAccessMap.ContainsKey(key) then
                    Some (deepFieldAccessMap.[key])
                else
                    None
            )

        // Now process each TAS and yield the render triples for the types that belong to it
        tases |> List.collect(fun tas ->
            let tasCanonicalKey =
                match tas.Type.id.tasInfo with
                | Some ti -> $"{ti.modName}.{ti.tasName}"
                | None -> tas.Type.id.AsString

            // Get the types that belong to this TAS (already in correct order)
            let typesToGenerate =
                match typesByOwningTas.TryFind(tasCanonicalKey) with
                | Some typeList -> typeList
                | None -> []

            // Separate into types with deep field access (in map) and those without
            let typesInMap, typesNotInMap =
                typesToGenerate |> List.partition (fun t -> tryFindInMap t |> Option.isSome)

            // For types in the map, use the pre-computed render triple
            let triplesFromMap =
                typesInMap |> List.choose (fun typ ->
                    tryFindInMap typ |> Option.map fst
                )

            // For types not in the map, render them standalone (fullType = encDecType = cls)
            let triplesGenerated =
                typesNotInMap
                |> List.filter (fun cls -> cls.typeDefinitionOrReference.IsTypeDefinition)
                |> List.map(fun cls ->
                    // an inline type its parent encodes / decodes inline (as in STEP 1): its methods raise
                    match markUnusableInlineMethods cls with
                    | Some marked -> (tas, cls, marked)
                    | None -> (tas, cls, raiseAtAmbiguousChildren cls))

            triplesFromMap @ triplesGenerated
        )

    override _.ArrayStartIndex = 0
    
    override _.intValueToString (i:BigInteger) (intClass:Asn1AcnAst.IntegerClass) =
        match intClass with
        | Asn1AcnAst.ASN1SCC_Int8     _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_Int16    _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_Int32    _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_Int64    _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_Int _ when
            i >= BigInteger System.Int32.MinValue &&
            i <= BigInteger System.Int32.MaxValue ->
                sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_Int      _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_UInt8    _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_UInt16   _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_UInt32   _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_UInt64   _ ->  sprintf "%s" (i.ToString())
        | Asn1AcnAst.ASN1SCC_UInt     _ ->  sprintf "%s" (i.ToString())

    override _.asn1SccIntValueToString (i: BigInteger) (unsigned: bool) =
        let iStr = i.ToString()
        if unsigned then iStr else iStr

    override _.doubleValueToString (v:double) =
        v.ToString(FsUtils.doubleParseString, System.Globalization.NumberFormatInfo.InvariantInfo)

    override this.initializeString (asciiCode:BigInteger option) (stringSize: int) =
        match asciiCode with
        | Some ac -> $"\"{this.escapeStringLiteral (string (char ac))}\" * %d{stringSize} + \"\\x00\""
        | None -> $"\"\\x00\" * %d{stringSize}"
    override _.escapeStringLiteral (s:string) =
        s |> Seq.map(fun c ->
            match c with
            | '\\' -> "\\\\"
            | '"'  -> "\\\""
            | c when Char.IsControl c -> sprintf "\\x%02X" (int c)
            | c    -> string c) |> String.concat ""
    override _.charLiteral (c:char) =
        match c with
        | '\\' -> "'\\\\'"
        | '\'' -> "'\\''"
        | c when Char.IsControl c -> sprintf "'\\x%02X'" (int c)
        | c    -> sprintf "'%c'" c

    override _.quoteStringLiteral (s:string) = s.IDQ

    override _.supportsInitExpressions = true

    override this.getPointer (sel: AccessPath) = sel.joined this

    override this.getValue (sel: AccessPath) = sel.joined this        
    override this.getValueUnchecked (sel: AccessPath) (kind: UncheckedAccessKind) = this.joinSelectionUnchecked sel kind
    override this.getPointerUnchecked (sel: AccessPath) (kind: UncheckedAccessKind) = this.joinSelectionUnchecked sel kind
    override _.joinSelectionUnchecked (sel: AccessPath) (kind: UncheckedAccessKind) =
        let len = sel.steps.Length
        let receiverPrefix = if isClassVariable sel.rootId then "self." else ""
        
        let fold =
            List.fold (fun str (ix, accessor) ->
                    let accStr =
                        match accessor with
                        | ValueAccess (id, _, isOpt) ->
                            if isOpt && (kind = FullAccess || ix < len - 1) then $".{id}" else $".{id}"
                        | PointerAccess (id, _, isOpt) ->
                            if isOpt && (kind = FullAccess || ix < len - 1) then $".{id}" else $".{id}"
                        | _ -> ""

                    $"{str}{accStr}"
                ) (receiverPrefix + sel.rootId) (List.indexed sel.steps)
        
        List.fold (fun str (ix, accessor) ->                       
                    let arrIndex =
                        match accessor with
                        | ArrayAccess (ix, _) -> $"[{ix}]"
                        | _ -> ""
                    $"{str}{arrIndex}"
                ) fold (List.indexed sel.steps)
    
    override _.asSelectionIdentifier (sel: AccessPath) =
        let fold =
            List.fold (fun str (ix, accessor) ->
                    let accStr =
                        match accessor with
                        | ValueAccess (id, _, isOpt) -> $"_{id}"
                        | PointerAccess (id, _, isOpt) -> $"_{id}"
                        | _ -> ""
                       
                    $"{str}{accStr}"
                ) sel.rootId (List.indexed sel.steps)
        
        if sel.steps.IsEmpty then
            fold
        else
            let last = (sel.steps.Reverse ()).First()
            let accStr =
                match last with
                | ArrayAccess (ix, _) -> $"[{ix}]"
                | _ -> ""
            $"{fold}{accStr}"

  
    
    override this.getAccess (sel: AccessPath) = "."

    override this.getAccess2 (acc: AccessStep) =
        match acc with
            | ValueAccess (sel, _, _) -> $".{sel}"
            | PointerAccess (sel, _, _) -> $".{sel}"
            | ArrayAccess (ix, _) -> $"[{ix}]"
            
    override this.getAccess3 (acc: AccessStep) =
        match acc with
            | ValueAccess (sel, _, _) -> $"_{sel}"
            | PointerAccess (sel, _, _) -> $"_{sel}"
            | ArrayAccess (ix, _) -> $"[{ix}]"

    override this.getPtrPrefix _ = ""

    override this.getPtrSuffix _ = ""

    override this.getStar _ = ""

    override _.real_annotations = []

    override this.getArrayItem (sel: AccessPath) (idx:string) (childTypeIsString: bool) = 
        (sel.appendSelection "arr" ArrayElem false).append (ArrayAccess (idx, if childTypeIsString then ArrayElem else ByValue))

    override this.getNamedItemBackendName (defOrRef: TypeDefinitionOrReference option) (nm: Asn1AcnAst.NamedItem) =
        // For Python, use the original name without the type prefix
        let itemName = ToC nm.Name.Value

        let itemname =
            match defOrRef with
            | Some (TypeDefinition td) ->
                // Subtypes (My2ndEnum ::= BaseEnum) have baseType pointing to the actual enum class.
                // Always use the base type's name for _Enum since only BaseEnum defines _Enum.
                match td.baseType with
                | Some bt ->
                    let prefix = match bt.programUnit with Some pu when pu <> "" -> pu + "." | _ -> ""
                    prefix + bt.typedefName + "_Enum." + itemName
                | None ->
                    td.typedefName + "_Enum." + itemName
            | Some (ReferenceToExistingDefinition rted) ->
                // For ReferenceToExistingDefinition, check if it has programUnit
                match rted.programUnit with
                | Some pu when pu <> "" ->
                    // Add module prefix: Module.TypeName_Enum.item
                    pu + "." + rted.typedefName + "_Enum." + itemName
                | _ ->
                    // No module prefix needed
                    rted.typedefName + "_Enum." + itemName
            | _ -> itemName
        itemname

    override this.getNamedItemBackendName0 (nm:Asn1Ast.NamedItem) =
        // For Python, use the original name without the type prefix
        ToC nm.Name.Value
    override this.setNamedItemBackendName0 (nm:Asn1Ast.NamedItem) (newValue:string) : Asn1Ast.NamedItem =
        {nm with python_name = newValue}

    override this.getNamedItemBackendName2 (_:string) (_:string) (nm:Asn1AcnAst.NamedItem) =
        ToC nm.python_name

    override this.decodeEmptySeq _ = None
    override this.decode_nullType _ = None

    override this.codecSuffix (codec: CommonTypes.Codec): string =
        match codec with
        | CommonTypes.Encode -> "encode"
        | CommonTypes.Decode -> "decode"

    // Python processes types standalone (no declaration-before-use), so an ACN dependency's
    // parent scope may legitimately be unreachable from the current nesting; skip the update
    // instead of emitting an access against the wrong scope. See handle* in AcnDependencies.
    override this.allowUnresolvedAcnDependency = true

    override this.Length exp sAcc =
        isvalid_python.ArrayLen exp sAcc
    override this.FixedSizeSizableHasCount = true

    override this.typeDef (ptd:Map<ProgrammingLanguage, FE_PrimitiveTypeDefinition>) = ptd.[Python]
    override this.definitionOrRef (d:Map<ProgrammingLanguage, TypeDefinitionOrReference>) = d.[Python]
    override this.getTypeDefinition (td:Map<ProgrammingLanguage, FE_TypeDefinition>) = td.[Python]
    override this.getEnumTypeDefinition (td:Map<ProgrammingLanguage, FE_EnumeratedTypeDefinition>) = td.[Python]
    override this.getStrTypeDefinition (td:Map<ProgrammingLanguage, FE_StringTypeDefinition>) = td.[Python]
    override this.getChoiceTypeDefinition (td:Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>) = td.[Python]
    override this.getSequenceTypeDefinition (td:Map<ProgrammingLanguage, FE_SequenceTypeDefinition>) = td.[Python]
    override this.getSizeableTypeDefinition (td:Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) = td.[Python]
    override this.getAsn1ChildBackendName (ch:Asn1Child) = ch._python_name
    override this.getAsn1ChChildBackendName (ch:ChChildInfo) = ch._python_name
    override _.getChildInfoName (ch:Asn1Ast.ChildInfo) = ch.python_name
    override _.setChildInfoName (ch:Asn1Ast.ChildInfo) (newValue:string) = {ch with python_name = newValue}
    override this.getAsn1ChildBackendName0 (ch:Asn1AcnAst.Asn1Child) = ch._python_name
    override this.getAsn1ChChildBackendName0 (ch:Asn1AcnAst.ChChildInfo) = ch._python_name
    override _.getChoiceChildPresentWhenName (ch:Asn1AcnAst.Choice) (c:Asn1AcnAst.ChChildInfo) (currentModule:string) : string =
        let typeDef = ch.typeDef[Python]
        // Normalize module name (ASN.1 uses hyphens, Python uses underscores)
        let normalizedCurrentModule = ToC currentModule
        let baseTypeName =
            match typeDef.programUnit with
            | "" -> typeDef.typeName
            | pu when pu = normalizedCurrentModule -> typeDef.typeName  // Same module - no prefix
            | pu -> pu + "." + typeDef.typeName                        // Different module - add prefix
        baseTypeName + "InUse." + (ToC c.present_when_name)

    override this.constructReferenceFuncName (baseTypeDefinitionName: string) (codecName: string) (methodSuffix: string): string =
        methodSuffix

    override this.constructFuncName (baseTypeDefinitionName: string) (codecName: string) (methodSuffix: string): string =
        // codecName is "" for UPER, "_ACN" for ACN; methodSuffix is "encode" or "decode" for Python
        let encodingSuffix = if codecName = "_ACN" then "_acn" else "_uper"
        let fullMethodName = methodSuffix + encodingSuffix
        if methodSuffix = "encode" then
            // encode is an instance method: return just method name, caller does p.methodName()
            fullMethodName
        else
            // decode is a classmethod: return Class.methodName, called directly
            baseTypeDefinitionName + "." + fullMethodName

    override this.getFuncNameGeneric (typeDefinition:TypeDefinitionOrReference) (nameSuffix: string): string option  =
        match typeDefinition with
        | ReferenceToExistingDefinition  refEx  -> None
        | TypeDefinition   td                   -> Some nameSuffix

    override this.getUPerFuncName (r:Asn1AcnAst.AstRoot) (codec:CommonTypes.Codec) (t: Asn1AcnAst.Asn1Type) (td:FE_TypeDefinition): option<string> =
        match codec with
        | CommonTypes.Encode -> Some "encode_uper"
        | CommonTypes.Decode -> Some "decode_uper"

    override this.getXerFuncName (codec:CommonTypes.Codec) (typeDefinition:TypeDefinitionOrReference): option<string> =
        this.getFuncNameGeneric typeDefinition (this.codecSuffix codec + "_xer")

    override this.getACNFuncName (r:Asn1AcnAst.AstRoot) (codec:CommonTypes.Codec) (t: Asn1AcnAst.Asn1Type) (td:FE_TypeDefinition): string option =
        match codec with
        | CommonTypes.Encode -> Some "encode_acn"
        | CommonTypes.Decode -> Some "decode_acn"
        // match t.acnParameters with
        // | []    ->
        //     match t.id.tasInfo with
        //     | None -> None
        //     | Some _ -> Some codec.suffix
        // | _     -> None
   
    // Analyze which ACN children from each Asn1 child SEQUENCE need to be returned
    // so that sibling children can reference them (deep field access pattern)
    override this.getAcnChildrenForDeepFieldAccess (asn1Children: Asn1Child list) (acnChildren: AcnChild list) (deps: AcnInsertedFieldDependencies) =
        let result = System.Collections.Generic.Dictionary<string, ResizeArray<string * AcnChild>>()

        // For each ASN.1 child in this sequence
        for i in 0 .. asn1Children.Length - 1 do
            let child = asn1Children.[i]
            let childName = this.getAsn1ChildBackendName child

            // ONLY process if child is a SEQUENCE type
            // Don't process other types like Enums, Integers, etc.
            let childActualType =
                match child.Type.Kind with
                | ReferenceType refType -> refType.resolvedType
                | _ -> child.Type

            match childActualType.Kind with
            | Sequence childSeq ->
                // Get ACN children from the child sequence
                let childSeqAcnChildren =
                    childSeq.children
                    |> List.choose (fun c ->
                        match c with
                        | AcnChild acnCh -> Some acnCh
                        | _ -> None)

                // For each ACN child inside this child sequence
                for nestedAcnChild in childSeqAcnChildren do
                    // Check if any later sibling depends on this nested ACN child
                    for j in (i+1) .. asn1Children.Length - 1 do
                        let siblingChild = asn1Children.[j]

                        // Find dependencies where the sibling depends on this nested ACN child
                        let hasDependency =
                            deps.acnDependencies
                            |> List.exists (fun d ->
                                d.asn1Type = siblingChild.Type.id &&
                                match d.determinant with
                                | AcnChildDeterminant acnCh when acnCh.id = nestedAcnChild.id -> true
                                | _ -> false
                            )

                        if hasDependency then
                            // This ASN.1 child sequence needs to return this nested ACN child
                            if not (result.ContainsKey(childName)) then
                                result.[childName] <- ResizeArray()
                            if not (result.[childName] |> Seq.exists (fun (_, ac) -> ac.id = nestedAcnChild.id)) then
                                result.[childName].Add((nestedAcnChild.c_name, nestedAcnChild))
            | _ -> ()

        result
        |> Seq.map (fun kvp -> (kvp.Key, kvp.Value |> Seq.toList))
        |> Map.ofSeq

    override this.isAcnInlineRequired (parentTypeId: Asn1AcnAst.Asn1Type) (childId: ReferenceToType) (deps: AcnInsertedFieldDependencies) =
        // Every test below works on type ids (ASN.1 paths), never on backend names: with -fp (e.g. -fp fld_) the
        // backend name of the child is not its ASN.1 name, and the old path strings built from it never matched
        // (i400 round 3: the Issue 400 inlining was switched off under -fp fld_).
        let (ReferenceToType childNodes) = childId
        let isAtOrBelowChild (id: ReferenceToType) =
            let (ReferenceToType nodes) = id
            nodes.Length >= childNodes.Length && List.take childNodes.Length nodes = childNodes
        // The parent's ASN.1 child whose type is this child.
        let isThisChild (ac: Asn1AcnAst.Asn1Child) = ac.Type.id = childId
        // Check if any dependency has a determinant (ACN child) inside the child field
        // AND the dependency's asn1Type (field that depends on the determinant) is OUTSIDE the child field
        let shouldInlineAny =
            deps.acnDependencies
            |> List.exists (fun d ->
                // Does the determinant belong to the child field?
                let determinantBelongsToChild = isAtOrBelowChild d.determinant.id
                // Does the dependent field belong OUTSIDE the child field?
                let dependentIsOutsideChild = not (isAtOrBelowChild d.asn1Type)

                // Inline is required if: determinant is inside child, but dependent field is outside child
                let shouldInline = determinantBelongsToChild && dependentIsOutsideChild
                shouldInline
            )
        // Also require inlining when a sibling ACN field provides this child's size (AcnDepSizeDeterminant).
        // Only applies to OCTET STRING / BIT STRING — their standalone encode_acn writes a length prefix,
        // causing double-writing when the parent also writes the ACN size field.
        // SEQUENCE-OF encode_acn uses self.nCount and writes NO length prefix, so no double-counting;
        // forcing it inline would break the nLen parameter passing in decode.
        let hasExternalSizeDet =
            let hasSizeDep =
                deps.acnDependencies
                |> List.exists (fun d ->
                    let dependentIsThisChild = isAtOrBelowChild d.asn1Type
                    let isSizeDep =
                        match d.dependencyKind with
                        | AcnDepSizeDeterminant _ -> true
                        | AcnDepSizeDeterminant_bit_oct_str_contain _ -> true
                        | AcnDepIA5StringSizeDeterminant _ -> true
                        | _ -> false
                    dependentIsThisChild && isSizeDep
                )
            if not hasSizeDep then false
            else
                match parentTypeId.Kind with
                | Asn1AcnAst.Sequence sq ->
                    sq.children
                    |> List.exists (fun c ->
                        match c with
                        | Asn1AcnAst.Asn1Child ac when isThisChild ac ->
                            match ac.Type.Kind with
                            | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.SequenceOf _
                            | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _ -> true
                            | Asn1AcnAst.ReferenceType ref when ref.encodingOptions.IsSome -> true
                            | _ ->
                                match ac.Type.ActualType.Kind with
                                | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.SequenceOf _
                                | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _ -> true
                                | _ -> false
                        | _ -> false
                    )
                | _ -> false
        // Also require inlining when a sizable child has a fixed-size ACN encoding class.
        // WITH COMPONENTS narrowing (e.g. buf (SIZE(10))) gives SZ_EC_LENGTH_EMBEDDED 0I, which
        // means 0 bits for the length prefix (min==max). The named class method would call the
        // base type's encode_acn (e.g. Non_Generic_buf with SIZE(0..200)) which writes a non-zero
        // length prefix. Inlining the anonymous type's function avoids that mismatch.
        let isFixedSizeSizable =
            match parentTypeId.Kind with
            | Asn1AcnAst.Sequence sq ->
                sq.children
                |> List.exists (fun c ->
                    match c with
                    | Asn1AcnAst.Asn1Child ac when isThisChild ac ->
                        let isEffectivelyFixed (kind: Asn1AcnAst.Asn1TypeKind) =
                            match kind with
                            | Asn1AcnAst.OctetString os ->
                                os.acnEncodingClass = SZ_EC_FIXED_SIZE || os.acnEncodingClass = SZ_EC_LENGTH_EMBEDDED 0I
                            | Asn1AcnAst.BitString bs ->
                                bs.acnEncodingClass = SZ_EC_FIXED_SIZE || bs.acnEncodingClass = SZ_EC_LENGTH_EMBEDDED 0I
                            | Asn1AcnAst.SequenceOf sof ->
                                sof.acnEncodingClass = SZ_EC_FIXED_SIZE || sof.acnEncodingClass = SZ_EC_LENGTH_EMBEDDED 0I
                            | _ -> false
                        isEffectivelyFixed ac.Type.Kind ||
                        (match ac.Type.Kind with
                         | Asn1AcnAst.ReferenceType rt -> isEffectivelyFixed rt.resolvedType.Kind
                         | _ -> false)
                    | _ -> false
                )
            | _ -> false
        // Also require inlining for 'size deduced' sizable children. A deduced field derives
        // its element count from the bits remaining in the enclosing region minus the trailing
        // constant (deducedTrailingBits). That trailing count is context-dependent (it depends
        // on what follows the field in THIS parent), so it must be materialized at the parent's
        // call site — a shared standalone decode function would bake in the wrong (usually 0)
        // trailing count. Inlining emits the deduced code in the parent's nesting scope.
        let isDeducedSizable =
            match parentTypeId.Kind with
            | Asn1AcnAst.Sequence sq ->
                sq.children
                |> List.exists (fun c ->
                    match c with
                    | Asn1AcnAst.Asn1Child ac when isThisChild ac ->
                        let isDeduced (kind: Asn1AcnAst.Asn1TypeKind) =
                            match kind with
                            | Asn1AcnAst.OctetString os -> os.acnEncodingClass = SZ_EC_Deduced
                            | Asn1AcnAst.SequenceOf sof -> sof.acnEncodingClass = SZ_EC_Deduced
                            | Asn1AcnAst.IA5String s | Asn1AcnAst.NumericString s ->
                                match s.acnEncodingClass with
                                | Acn_Enc_String_Ascii_Deduced _ -> true
                                | _ -> false
                            | _ -> false
                        isDeduced ac.Type.Kind ||
                        (match ac.Type.Kind with
                         | Asn1AcnAst.ReferenceType rt -> isDeduced rt.resolvedType.Kind
                         | _ -> false)
                    | _ -> false
                )
            | _ -> false
        // Also require inlining when the child (or a CHOICE below it) selects its alternative by present-when on a
        // determinant OUTSIDE the child (Issue 400). The child's class method cannot see that determinant (a local of
        // this parent method), and for a referenced CHOICE the class is the standalone type's, whose encode_acn writes
        // the uPER-style index that the site does not have. Inlined, the parent emits the site's CHOICE body.
        // Fail-closed (i400 design review, option C): the inlined body is rendered for the class method it replaces
        // (short determinant names, formals of the CHOICE, unqualified class names, the decode local of a string
        // field), so inline only the shapes where those names are bound in the parent; any other shape keeps the call
        // of the class method, as before cycle i400 (q/issues.md Issue 429: site-specialised codecs).
        let (ReferenceToType parentNodes) = parentTypeId.id
        let isPrefixOf (ReferenceToType a) (ReferenceToType b) = a.Length <= b.Length && List.take a.Length b = a
        // the module of the type assignment whose method the inlined body lands in (the site id's MD node)
        let codeModule = parentTypeId.id.ModName
        // the types from t down to the type with id target (inclusive, through references), or None
        let rec pathTo (t: Asn1AcnAst.Asn1Type) (target: ReferenceToType) : Asn1AcnAst.Asn1Type list option =
            let below =
                match t.Kind with
                | Asn1AcnAst.Sequence sq -> sq.children |> List.choose (fun c -> match c with Asn1AcnAst.Asn1Child ac -> Some ac.Type | Asn1AcnAst.AcnChild _ -> None)
                | Asn1AcnAst.Choice ch -> ch.children |> List.map (fun c -> c.Type)
                | Asn1AcnAst.SequenceOf so -> [so.child]
                | Asn1AcnAst.ReferenceType r -> [r.resolvedType]
                | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
                | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
                | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> []
            match t.id = target, isPrefixOf t.id target with
            | true, _ ->
                match t.Kind with
                | Asn1AcnAst.ReferenceType r -> Some (t :: (pathTo r.resolvedType r.resolvedType.id |> Option.defaultValue [r.resolvedType]))
                | _ -> Some [t]
            | false, true -> below |> List.tryPick (fun b -> pathTo b target) |> Option.map (fun p -> t :: p)
            | false, false -> None
        let childOf (seqType: Asn1AcnAst.Asn1Type) (id: ReferenceToType) =
            match seqType.Kind with
            | Asn1AcnAst.Sequence sq -> sq.children |> List.tryPick (fun c -> match c with Asn1AcnAst.Asn1Child ac when ac.Type.id = id -> Some ac | _ -> None)
            | _ -> None
        let childType = childOf parentTypeId childId |> Option.map (fun ac -> ac.Type)
        // (4, 5) a type the inlined body names, unqualified, must be of the code's module, also at the end of an alias
        //     chain (Mine ::= SmallI, SmallI imported: the decoder builds ASN1SCC_SmallI; i400 review r4 #2): the type,
        //     the type assignment it inherits from, and every reference on the chain with the type it resolves to
        let rec typeInCodeModule (t: Asn1AcnAst.Asn1Type) =
            t.moduleName = codeModule &&
            (match t.inheritInfo with
             | Some ii -> ii.modName = codeModule
             | None -> true) &&
            (match t.typeAssignmentInfo with
             | Some (TypeAssignmentInfo ti) -> ti.modName = codeModule
             | Some (ValueAssignmentInfo _)
             | None -> true) &&
            (match t.Kind with
             | Asn1AcnAst.ReferenceType r -> r.modName.Value = codeModule && typeInCodeModule r.resolvedType
             | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
             | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
             | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _
             | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.Choice _ -> true)
        // (1) no formal on the way: a CHOICE (or a SEQUENCE around it) with ACN parameters reads its formals, which
        //     are method arguments, not locals of the parent (Codex r2 #1)
        // (4) every type on the way is of the code's module: the inlined body names classes unqualified (#4)
        let pathIsSafe (path: Asn1AcnAst.Asn1Type list) =
            path |> List.forall (fun t ->
                t.acnParameters.IsEmpty && typeInCodeModule t &&
                (match t.Kind with
                 | Asn1AcnAst.ReferenceType r -> r.acnArguments.IsEmpty
                 | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
                 | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
                 | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _
                 | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.Choice _ -> true))
        // (5) the inlined CHOICE body builds its alternatives with their class names, unqualified: every alternative,
        //     and every inline type below it (decoded inline too), must be of the code's module; a reference of the
        //     code's module (whole alias chain) is called through its own class (i400 fuzz, imported Small)
        let rec inlinedBodyInModule (t: Asn1AcnAst.Asn1Type) =
            typeInCodeModule t &&
            (match t.Kind with
             | Asn1AcnAst.ReferenceType _ -> true
             | Asn1AcnAst.Sequence sq -> sq.children |> List.forall (fun c -> match c with Asn1AcnAst.Asn1Child ac -> inlinedBodyInModule ac.Type | Asn1AcnAst.AcnChild _ -> true)
             | Asn1AcnAst.Choice ch -> ch.children |> List.forall (fun c -> inlinedBodyInModule c.Type)
             | Asn1AcnAst.SequenceOf so -> inlinedBodyInModule so.child
             | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
             | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
             | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> true)
        let choiceAlternativesInModule (path: Asn1AcnAst.Asn1Type list) =
            path |> List.forall (fun t ->
                match t.Kind with
                | Asn1AcnAst.Choice ch -> ch.children |> List.forall (fun c -> inlinedBodyInModule c.Type)
                | Asn1AcnAst.ReferenceType _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.SequenceOf _
                | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
                | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
                | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> true)
        // (2) the determinant's Python local is unique among the determinants of the type assignment (the function
        //     the inlined body lands in): getAcnDeterminantName gives h1.k and h2.k the same name k (#2)
        let tasPrefix = ReferenceToType (List.truncate 2 parentNodes)
        let determinantNameIsUnique (detId: ReferenceToType) =
            let name = AcnCreateFromAntlr.getAcnDeterminantName detId
            deps.acnDependencies
            |> List.map (fun d -> d.determinant.id)
            |> List.distinct
            |> List.filter (fun id -> isPrefixOf tasPrefix id && AcnCreateFromAntlr.getAcnDeterminantName id = name)
            |> List.length = 1
        // the present-when dependencies of a type at / below `subId` on a determinant outside it
        let externalPresenceDepsOf (subId: ReferenceToType) =
            deps.acnDependencies
            |> List.filter (fun d ->
                let dependentIsBelow = isPrefixOf subId d.asn1Type
                let determinantIsOutside = not (isPrefixOf subId d.determinant.id)
                match d.dependencyKind with
                | AcnDepPresence _
                | AcnDepPresenceStr _ -> dependentIsBelow && determinantIsOutside
                | AcnDepIA5StringSizeDeterminant _
                | AcnDepSizeDeterminant _
                | AcnDepSizeDeterminant_bit_oct_str_contain _
                | AcnDepRefTypeArgument _
                | AcnDepPresenceBool
                | AcnDepChoiceDeterminant _ -> false)
        // condition 2 fails: the determinant's local name is shared by another determinant (or it is a parameter)
        let determinantAmbiguous (d: AcnDependency) =
            match d.determinant with
            | AcnChildDeterminant _ -> not (determinantNameIsUnique d.determinant.id)
            | AcnParameterDeterminant _ -> false
        // conditions 1 to 5 for one dependency, the inlined body starting at `fromType` (the child inlined)
        let depSafe (fromType: Asn1AcnAst.Asn1Type) (d: AcnDependency) =
            let pathOk =
                match pathTo fromType d.asn1Type with
                | Some path -> pathIsSafe path && choiceAlternativesInModule path
                | None -> false
            let determinantOk =
                match d.determinant with
                | AcnChildDeterminant _ -> determinantNameIsUnique d.determinant.id
                | AcnParameterDeterminant _ -> false
            // (3) a string field is decoded into <SEQUENCE identifier>_<name>, found for a SEQUENCE that encloses
            //     the CHOICE (AcnChoice.fs, acnStringDeterminantDecodedLocal), not for a sibling (#3)
            let kindOk =
                match d.dependencyKind with
                | AcnDepPresenceStr _ ->
                    match d.determinant.id.parentTypeId with
                    | Some detParent -> isPrefixOf detParent d.asn1Type
                    | None -> false
                | AcnDepPresence _
                | AcnDepIA5StringSizeDeterminant _
                | AcnDepSizeDeterminant _
                | AcnDepSizeDeterminant_bit_oct_str_contain _
                | AcnDepRefTypeArgument _
                | AcnDepPresenceBool
                | AcnDepChoiceDeterminant _ -> true
            pathOk && determinantOk && kindOk
        // the SEQUENCE whose method holds the determinant's local: the common ancestor of the determinant's SEQUENCE
        // and the CHOICE (a sibling SEQUENCE's ACN fields are locals of their common parent)
        let holderOf (d: AcnDependency) =
            match d.determinant.id.parentTypeId with
            | Some (ReferenceToType a) ->
                let (ReferenceToType b) = d.asn1Type
                Some (ReferenceToType (List.zip (List.truncate (min a.Length b.Length) a) (List.truncate (min a.Length b.Length) b)
                                       |> List.takeWhile (fun (x, y) -> x = y) |> List.map fst))
            | None -> None
        // (6) closed along the chain (i400 review r4 #1): the body is inlined into this parent's method, so the
        //     determinant must be a local of it: the parent holds it, or the parent is itself inlined into the holder,
        //     its own parent (the decision the holder will take for this parent, with the same conditions; a longer
        //     chain is not inlined). Else a sibling CHOICE that falls back keeps this parent a class method without
        //     the local (NameError).
        let chainOk (d: AcnDependency) =
            match holderOf d with
            | Some holder when holder = parentTypeId.id -> true
            | Some holder when parentTypeId.id.parentTypeId = Some holder ->
                let depsOfParent = externalPresenceDepsOf parentTypeId.id
                not depsOfParent.IsEmpty &&
                depsOfParent |> List.forall (fun d2 -> depSafe parentTypeId d2 && holderOf d2 = Some holder)
            | Some _
            | None -> false
        let externalPresenceDeps = externalPresenceDepsOf childId
        let hasExternalChoicePresenceDet =
            match childType with
            | Some ct ->
                not externalPresenceDeps.IsEmpty &&
                externalPresenceDeps |> List.forall (fun d -> depSafe ct d && chainOk d)
            | None -> false
        // condition 2 fails for a dependency held by this parent: the child's class method would encode with the
        // CHOICE index (wrong bytes, silently); the parent raises at this child instead (i400 review r4 #3; render
        // time, raiseAtAmbiguousChildren)
        match hasExternalChoicePresenceDet, childOf parentTypeId childId with
        | false, Some ac when externalPresenceDeps |> List.exists (fun d -> determinantAmbiguous d && holderOf d = Some parentTypeId.id) ->
            let names =
                externalPresenceDeps |> List.filter determinantAmbiguous
                |> List.map (fun d -> AcnCreateFromAntlr.getAcnDeterminantName d.determinant.id) |> List.distinct
            ambiguousDeterminantChildren.Add ((parentTypeId.id, this.getAsn1ChildBackendName0 ac, ac.Name.Value, String.concat ", " names)) |> ignore
        | _ -> ()
        match hasExternalChoicePresenceDet with
        | true -> siteSelectedChoiceInlinedIds.Add childId |> ignore
        | false ->
            // the child is a CHOICE whose own present-when reads a field of an enclosing type and it is not inlined:
            // its class method would read that field's local, unbound there (NameError, or a class of another module
            // named unqualified); for an inline CHOICE (no type assignment of its own) the method raises instead
            // (render time; i400 round 5, fuzz closure check)
            let readsParentLocal =
                externalPresenceDeps |> List.exists (fun d ->
                    d.asn1Type = childId &&
                    (match d.determinant with
                     | AcnChildDeterminant _ -> true
                     | AcnParameterDeterminant _ -> false))
            match readsParentLocal with
            | true -> unsupportedInlineChoiceIds.Add childId |> ignore
            | false -> ()
        shouldInlineAny || hasExternalSizeDet || isFixedSizeSizable || isDeducedSizable || hasExternalChoicePresenceDet

    override this.getExternalField (getExternalField0: ((AcnDependency -> bool) -> string)) (relPath: RelativePath) (o: Asn1AcnAst.Sequence) (p: CodegenScope)=
        match relPath with
        | RelativePath  [] ->
            let filterDependency (d:AcnDependency) =
                match d.dependencyKind with
                | AcnDepPresenceBool   -> true
                | _                    -> false
            getExternalField0 filterDependency
        | RelativePath (_ ::_) ->
            // Build language-specific access path for deep field reference
            // This handles paths like "primaryHeader.secHeaderFlag" correctly for each language
            let rec getChildResult (seq:Asn1AcnAst.Sequence) (pSeq:CodegenScope) (RelativePath lp) : Choice<CodegenScope, string> option =
                match lp with
                | []    -> Some (Choice1Of2 pSeq)
                | x1::xs ->
                    match seq.children |> Seq.tryFind(fun (c: Asn1AcnAst.SeqChildInfo) -> c.Name = x1) with
                    | None -> None  // Not found in children - signal to caller to use dependency lookup
                    | Some ch ->
                        match ch with
                        | Asn1AcnAst.Asn1Child ch  ->
                            let newPath = this.getSeqChild pSeq.accessPath (this.getAsn1ChildBackendName0 ch) false ch.Optionality.IsSome
                            match ch.Type.ActualType.Kind, xs with
                            | Asn1AcnAst.Sequence s, _::_ ->
                                // Continue navigating for nested sequences
                                getChildResult s {pSeq with accessPath = newPath} (AcnGenericTypes.RelativePath xs)
                            | _, _ ->
                                // Reached the target field
                                Some (Choice1Of2 {pSeq with accessPath = newPath})
                        | Asn1AcnAst.AcnChild acnCh  -> Some (Choice2Of2 acnCh.c_name)

            match getChildResult o p relPath with
            | Some (Choice1Of2 resolvedPath) -> resolvedPath.accessPath.joined this
            | Some (Choice2Of2 varName) -> varName
            | None ->
                // Path not found in sequence children (e.g. ACN parameter) - use dependency lookup
                let filterDependency (d:AcnDependency) =
                    match d.dependencyKind with
                    | AcnDepPresenceBool -> true
                    | _ -> false
                getExternalField0 filterDependency
    
    override this.updateStateForCrossSequenceAcnParams (r: Asn1AcnAst.AstRoot) (state: State) (p: CodegenScope) (oChildren: Asn1AcnAst.SeqChildInfo list) (child: Asn1Child) (childNestingScope: NestingScope) (deps: AcnInsertedFieldDependencies) (t: Asn1AcnAst.Asn1Type) (codec: Codec) updateFncInEncoding getDeterminantTypeFunc initExpr =
        let childName = this.getAsn1ChildBackendName child
        
        // Check for cross-sequence ACN dependencies
        // Find the child's AST type from the parent sequence's children
        let childAstType =
            oChildren
            |> List.tryPick (fun c ->
                match c with
                | Asn1AcnAst.Asn1Child astChild when astChild.Name = child.Name -> Some astChild.Type
                | _ -> None)
            |> Option.defaultWith (fun () -> failwith (sprintf "Could not find AST child %s in parent sequence" child.Name.Value))
        
        // Extract ACN children from the child sequence type (SubPacket)
        // These ACN children are defined in the child's encoding, not the parent's
        // printfn "[DEBUG] handleChild: Parent sequence %s has %d children total" (t.id.AsString) oChildren.Length
        // printfn "[DEBUG] handleChild: Child sequence %s type" (childAstType.id.AsString)
        
        // Resolve reference types to get actual sequence
        let actualChildSeqType =
            match childAstType.Kind with
            | Asn1AcnAst.ReferenceType refType ->
                // printfn "[DEBUG] handleChild: Child is a ReferenceType, resolving to %s" (refType.resolvedType.id.AsString)
                refType.resolvedType
            | _ -> childAstType
        
        // Get ACN children from the child sequence
        let childSeqAcnChildren =
            match actualChildSeqType.Kind with
            | Asn1AcnAst.Sequence childSeq ->
                // printfn "[DEBUG] handleChild: Child sequence has %d children" childSeq.children.Length
                // childSeq.children |> List.iteri (fun i c ->
                //     match c with
                //     | Asn1AcnAst.Asn1Child a -> printfn "[DEBUG] handleChild:   Child %d: Asn1Child %s" i a.Name.Value
                //     | Asn1AcnAst.AcnChild a -> printfn "[DEBUG] handleChild:   Child %d: AcnChild %s (id: %s)" i a.Name.Value (a.id.AsString))
                childSeq.children
                |> List.choose (fun c ->
                    match c with
                    | Asn1AcnAst.AcnChild acnCh -> Some acnCh
                    | _ -> None)
            | _ ->
                // printfn "[DEBUG] handleChild: Child is not a sequence"
                []
        
        // printfn "[DEBUG] handleChild: Child sequence has %d ACN children" childSeqAcnChildren.Length
        
        let crossSeqAcnDeps = findCrossSequenceAcnDeps r deps t childAstType childSeqAcnChildren
        // printfn "[DEBUG] handleChild: Found %d cross-sequence ACN deps for child %s" crossSeqAcnDeps.Length childName
        
        // Get the module for this type
        let currentModule = r.Modules |> Seq.find(fun m -> m.Name.Value = t.moduleName)
        
        // Generate update code for cross-sequence ACN children in the parent context (current sequence)
        let crossSeqAcnUpdateStmts, crossSeqAcnParamsList, ns0 =
            match codec with
            | Encode when not crossSeqAcnDeps.IsEmpty ->
                // printfn "[DEBUG] handleChild: Generating update code for cross-sequence ACN children in parent context"
        
                crossSeqAcnDeps
                |> List.fold (fun (stmts, paramsList, state) crossDep ->
                    // printfn "[DEBUG] handleChild: Processing cross-sequence ACN child %s (id: %s)" crossDep.acnChildCName (crossDep.acnChildId.AsString)
        
                    // Get the update function for this ACN child
                    let funcUpdateStatement, newState = updateFncInEncoding currentModule crossDep.acnChildId state
        
                    match funcUpdateStatement with
                    | Some updateFunc ->
                        // printfn "[DEBUG] handleChild: Found update function, generating update code"
        
                        // Create a temporary AcnChild record to pass to the update function
                        // We need to construct this from the dependency information
                        let tempAcnChild = {
                            AcnChild.Name = StringLoc.ByValue crossDep.acnChildCName
                            id = crossDep.acnChildId
                            c_name = crossDep.acnChildCName
                            rust_name = crossDep.acnChildCName
                            Type = match crossDep.dependency.determinant with
                                   | AcnChildDeterminant ch -> ch.Type
                                   | _ -> failwith "Expected AcnChildDeterminant"
                            typeDefinitionBodyWithinSeq = getDeterminantTypeFunc crossDep.dependency.determinant
                            funcBody = (fun _ _ _ _ _ -> None) // Dummy function body - not used for update (5 parameters)
                            funcUpdateStatement = Some updateFunc
                            deferredTestCaseFnc = None
                            Comments = [||] // Empty array
                            deps = { Asn1AcnAst.AcnInsertedFieldDependencies.acnDependencies = [crossDep.dependency] }
                            initExpression = initExpr currentModule (match crossDep.dependency.determinant with AcnChildDeterminant ch -> ch.Type | _ -> failwith "Expected AcnChildDeterminant")
                        }
        
                        // Generate the update code using the parent scope (current sequence)
                        let childP = {CodegenScope.modName = p.modName; accessPath= AccessPath.valueEmptyPath crossDep.acnChildCName}
                        let pRoot = this.getParamType t codec  // Use parent sequence type
                        let updateStatement = (updateFunc.updateAcnChildFnc tempAcnChild childNestingScope childP pRoot false).updateBody
        
                        // printfn "[DEBUG] handleChild: Generated update statement for %s" crossDep.acnChildCName

                        // Create statement for this update
                        let stmt = {
                            SequenceChildStmt.body = Some updateStatement
                            lvs = updateFunc.localVariables
                            errCodes = updateFunc.errCodes
                            userDefinedFunctions = []
                            icdComments = updateFunc.icdComments
                        }

                        // Add parameter to pass to child sequence
                        let param = sprintf "%s=%s" crossDep.acnChildCName crossDep.acnChildCName

                        (stmt :: stmts, param :: paramsList, newState)
                    | None ->
                        // printfn "[DEBUG] handleChild: No update function found for ACN child %s" crossDep.acnChildCName
                        (stmts, paramsList, newState)
                ) ([], [], state)
                |> fun (stmts, paramsList, state) -> (List.rev stmts, List.rev paramsList, state)
            | _ -> ([], [], state)
        
        // printfn "[DEBUG] handleChild: Generated %d update statements and %d parameters for cross-sequence ACN children" crossSeqAcnUpdateStmts.Length crossSeqAcnParamsList.Length
        
        // // Merge cross-sequence ACN parameters with existing ACN parameters
        // let acnParamsForTemplate = acnParamsForTemplate @ crossSeqAcnParamsList
        // printfn "[DEBUG] handleChild: Total ACN parameters for template: %d" acnParamsForTemplate.Length
        crossSeqAcnUpdateStmts, crossSeqAcnParamsList, ns0
        
        
    override this.adjustTypedefWithFullPath (typeName: string) (moduleName: string) =
        if typeName = moduleName then moduleName + "." + typeName else typeName

    override this.getRtlFiles (encodings:Asn1Encoding list) (_ :string list) =
        let encRtl = match encodings |> Seq.exists(fun e -> e = UPER || e = ACN ) with true -> ["asn1crt_encoding"] | false -> []
        let uperRtl = match encodings |> Seq.exists(fun e -> e = UPER || e = ACN) with true -> ["asn1crt_encoding_uper"] | false -> []
        let acnRtl = match encodings |> Seq.exists(fun e -> e = ACN) with true -> ["asn1crt_encoding_acn"] | false -> []
        let xerRtl = match encodings |> Seq.exists(fun e -> e = XER) with true -> ["asn1crt_encoding_xer"] | false -> []
        encRtl@uperRtl@acnRtl@xerRtl

    override this.getEmptySequenceInitExpression sTypeDefName = $"{sTypeDefName}()"
    override this.callFuncWithNoArgs () = "()"
    override this.rtlModuleName = ""
    override this.AssignOperator = "="
    override this.TrueLiteral = "True"
    override this.FalseLiteral = "False"
    override this.emptyStatement = "pass"
    override this.bitStreamName = "BitStream"
    override this.unaryNotOperator = "not"
    override this.modOp = "%"
    override this.eqOp = "=="
    override this.neqOp = "!="
    override this.andOp = "and"
    override this.orOp = "or"
    override this.initMethod = InitMethod.Procedure
    override _.decodingKind = Copy
    override _.subtypeDecodeWrap pp currentTypeName isPrimitive =
        if isPrimitive then Some $"{pp} = {currentTypeName}({pp})"
        else Some $"{pp} = {currentTypeName}(**vars({pp}))"
    override _.ArrayInitByAppend = true
    override this.TempArrayItemSuffix = "_arr_elem"
    override _.usesWrappedOptional = false
    override _.needsExistSequence = false
    override _.integerIsAlwaysSigned = true
    override _.stopAtPrmForChoicePresentWhen = true
    // an ACN string field is decoded by its SEQUENCE's decode_acn into <parent identifier>_<name> (sequence_mandatory_child_decode)
    override _.acnStringDeterminantDecodedLocal parentId name = parentId + "_" + name
    override _.acnStringFieldDecodeBody local target typedefClass body =
        let assignment = System.Text.RegularExpressions.Regex(@"(?m)^([ \t]*)" + System.Text.RegularExpressions.Regex.Escape local + @" = [\w\.]+\(")
        assignment.Replace(body, fun (m:System.Text.RegularExpressions.Match) -> sprintf "%s%s = %s(" m.Groups.[1].Value target typedefClass)
    override _.usesBooleanPresenceBits = true
    override _.usesChoiceTempVarPath = true
    override _.needsAcnChoiceDeterminantParam = true
    override _.resolveAcnPrmRefTypeEmission _prmTypeName resolvedKind intZero =
        match resolvedKind with
        | Some (Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _) -> "str", "\"\""
        | _ -> "int", intZero
    override _.nullValueForAbsentOptional = Some "None"
    override _.getEnumIntLocalVarName baseName = $"{baseName}_int"

    override this.adjustChildDecodeResultExpr codec isPrimitive parentId childName defaultResult =
        match codec, this.decodingKind, isPrimitive with
        | Decode, Copy, false -> Some $"{parentId}_{childName}"
        | _ -> defaultResult

    override this.getInitAssignmentLhs p = p.accessPath.asIdentifier this

    override _.adjustEnumAccessForValidation path =
        path.appendSelection "val" ByValue false

    override this.maybeWrapValueInConstructor typeRef typeKind modName value =
        let pyBuiltins = set ["int"; "float"; "bool"]
        let typedefName =
            match typeRef with
            | TypeDefinition td -> td.typedefName
            | ReferenceToExistingDefinition ref -> ref.typedefName
        match typeKind with
        | Integer _ | Boolean _ | Real _ | NullType _ when not (pyBuiltins.Contains typedefName) ->
            this.getQualifiedTypeName typeRef modName + "(" + value + ")"
        | _ -> value

    override _.prefixWithModule modName name = modName + "." + name

    override this.getObjectIdentifierAccessPair p = (p.accessPath.asIdentifier this, "")

    override _.qualifyNameWithModule targetMod curMod name =
        if targetMod <> curMod && targetMod <> "" && not (name.StartsWith(targetMod + ".")) then
            targetMod + "." + name
        else name

    override this.wrapIA5StringValue typeRef modName literal =
        this.getQualifiedTypeName typeRef modName + "(arr=[ord(c) for c in " + literal + "])"

    override _.formatEnumValueInit (enumTd: FE_EnumeratedTypeDefinition) itemCName _defaultValue =
        let qualTypeName = if enumTd.programUnit = "" then enumTd.typeName else enumTd.programUnit + "." + enumTd.typeName
        qualTypeName + "(" + qualTypeName + "_Enum." + itemCName + ")"

    override _.formatValueAssignmentTestCase typeKind valueType initStmt =
        let parenArgs () =
            let idx = initStmt.IndexOf('(')
            if idx >= 0 then initStmt.[idx..] else "()"
        match typeKind with
        | Integer _    -> "tc_data = " + valueType + "(" + initStmt + ")"
        | Real _       -> "tc_data: " + valueType + " = " + valueType + "(" + initStmt + ")"
        | Boolean _    -> "tc_data: " + valueType + " = " + valueType + "(" + initStmt + ")"
        | NullType _   -> "tc_data: " + valueType + " = " + valueType + "()"
        | Choice _     -> "tc_data: " + valueType + " = " + initStmt
        | IA5String _ | Sequence _ | SequenceOf _ | OctetString _ | BitString _ | ObjectIdentifier _ | Enumerated _ ->
            "tc_data: " + valueType + " = " + valueType + (parenArgs ())
        | ReferenceType _ -> raise (BugErrorException "Impossible, since we have resolvedReferenceType")
        | _ -> initStmt

    override _.adjustTestCaseObjectIdentifierInit modName tasName initStmt =
        let parenIdx = initStmt.IndexOf('(')
        if parenIdx >= 0 then
            let qualType = modName + "." + tasName
            "tc_data: " + qualType + " = " + qualType + initStmt.[parenIdx..]
        else initStmt

    override this.castExpression (sExp:string) (sCastType:string) = sprintf "%s(%s)" sCastType sExp
    override this.createSingleLineComment (sText:string) = sprintf "#%s" sText

    // In case of Python, there is no Spec and Body file distinction. We use no Suffix and use Append in GenerateFiles.fs to merge the spec & body into the same file.
    override _.SpecNameSuffix = ""
    override _.SpecExtension = "py"
    override _.BodyExtension = "py"
    override _.isFilenameCaseSensitive = true
    
    override _.Keywords = CommonTypes.python_keywords

    override _.getValueAssignmentName (vas: ValueAssignment) = vas.python_name

    override this.hasModules = true
    override this.allowsSrcFilesWithNoFunctions = true
    override this.requiresValueAssignmentsInSrcFile = false
    override this.supportsStaticVerification = false
    override this.isObjectOriented = true
    override this.nullTerminatorByte = None
    override this.charToNumericValueExpression charValue = sprintf "ord(%s)" charValue
    override this.validationStringPrefix = "self.arr"
    override this.shouldRemoveModulePrefixFromTypedef = true
    override this.scopeErrorCodeNamesPerTypeAssignment = true
    override this.getEnumSelectionJoin path =
        // For standalone enum encode, getParamType sets rootId = "self.val", so getValue already gives "self.val".
        // For a SEQUENCE child enum encode, rootId = "self", steps has the child name → getValue gives "self.childName".
        // We need "self.childName.val" for child case to unwrap the Python enum wrapper.
        match path.steps.IsEmpty with
        | true  -> this.getValue path          // standalone: rootId already is "self.val"
        | false -> this.getValue path + ".val" // child: append .val to unwrap the enum wrapper
    override this.getAlignmentByteTypeName = "byte"
    override this.getAlignmentWordTypeName = "word"
    override this.getAlignmentDWordTypeName = "dword"
    override this.shouldAppendToBodyFile = true
    override this.shouldGenerateInitFiles = true
    override this.shouldAppendTestCaseFile = true
    override this.shouldWriteThenAppendTestSuite = true

    override this.getSeqChildIsPresent (sel: AccessPath) (childName: string) =
        sprintf "%s%s%s is not None" (sel.joined this) (this.getAccess sel) childName

    override this.getSeqChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) (childIsOptional: bool) =
        sel.appendSelection childName (if childTypeIsString then ArrayElem else ByValue) childIsOptional
    
    override this.getSeqChildDependingOnChoiceParent (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list) (p: AccessPath) (childName: string) (childTypeIsString: bool) (childIsOptional: bool) =
        // When a sequence is inlined as a choice child, p.accessPath is already self.data (the choice's data field).
        // We must still append the field name to get self.data.fieldName.
        this.getSeqChild p childName childTypeIsString childIsOptional
            
    override this.getChChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) : AccessPath =
        sel.appendSelection "data" ByValue false

    override this.getChChildForKind (accessPath: AccessPath) (childName: string) (isString: bool) (kind: Asn1TypeKind) (codec: Codec) =
        let childPath = this.getChChild accessPath childName isString
        // Python enum wrappers store their value in a .val field; for encode we need self.data.val, not self.data
        match kind, codec with
        | Enumerated _, Encode -> childPath.appendSelection "val" ByValue false
        | _ -> childPath

    override this.choiceIDForNone (typeIdsSet:Map<string,int>) (id:ReferenceToType) = ""

    override this.presentWhenName (defOrRef:TypeDefinitionOrReference option) (ch:ChChildInfo) : string =
        let parentName =
            match defOrRef with
            | Some a -> match a with
                        | ReferenceToExistingDefinition b -> b.typedefName + "InUse."
                        | TypeDefinition c -> c.typedefName + "InUse."
            | None -> ""
        parentName + (ToC ch._present_when_name_private)

    override this.presentWhenName0 (defOrRef:TypeDefinitionOrReference option) (ch:Asn1AcnAst.ChChildInfo) : string =
        let parentName =
            match defOrRef with
            | Some a -> match a with
                        | ReferenceToExistingDefinition b -> b.typedefName + "."
                        | TypeDefinition c -> c.typedefName + "."
            | None -> ""
        parentName + (ToC ch.present_when_name)

    override this.getParamTypeSuffix (t:Asn1AcnAst.Asn1Type) (suf:string) (c:Codec) : CodegenScope =
        let p = this.getParamType t c
        {p with accessPath.rootId = p.accessPath.rootId + suf}
    
    override this.getParamTypeSuffixForEquals (t:Asn1AcnAst.Asn1Type) (s: string) (c:Codec) =
        let rec getRecvType (kind: Asn1AcnAst.Asn1TypeKind) =
            match kind with
            | Asn1AcnAst.NumericString _ | Asn1AcnAst.IA5String _ -> ArrayElem
            | Asn1AcnAst.ReferenceType r -> getRecvType r.resolvedType.Kind
            | _ -> ByPointer
        let recvId = 
            match s with
            | "1" -> "self"
            | "2" -> "other"
            | _ -> "param" + s
        {CodegenScope.modName = ToC t.id.ModName; accessPath = AccessPath.emptyPath recvId (getRecvType t.Kind) }
        // {p with accessPath.rootId = p.accessPath.rootId + s}
    
    override this.getParamType (t:Asn1AcnAst.Asn1Type) (c:Codec) : CodegenScope =
        let rec getRecvType (kind: Asn1AcnAst.Asn1TypeKind) =
            match kind with
            | Asn1AcnAst.NumericString _ | Asn1AcnAst.IA5String _ -> ArrayElem
            | Asn1AcnAst.ReferenceType r -> getRecvType r.resolvedType.Kind
            | _ -> ByPointer
        let recvId = match t.Kind, c with
                        | _, Decode -> "instance_" + t.FT_TypeDefinition[Python].asn1Name
                        | Asn1AcnAst.Enumerated _, Encode -> "self.val" // For enums, we encapsulate the inner value into a "val" object
                        | _, Encode -> "self"                           // For class methods, the receiver is always "self"

        {CodegenScope.modName = ToC t.id.ModName; accessPath = AccessPath.emptyPath recvId (getRecvType t.Kind) }
    
    override this.getParamTypeAtc (t:Asn1AcnAst.Asn1Type) (c:Codec) : CodegenScope =
        let res = this.getParamType t c
        {res with accessPath.rootId = "inputVal"}
            
    override this.getParamValue (t:Asn1AcnAst.Asn1Type) (p:AccessPath) (c:Codec) =
        p.joined this

    override this.getLocalVariableDeclaration (lv:LocalVariable) : string =
        match lv with
        | SequenceOfIndex (i,None)                  -> sprintf "i%d = 0" i
        | SequenceOfIndex (i,Some iv)               -> sprintf "i%d = %s" i iv
        | IntegerLocalVariable (name,None)          -> sprintf "%s = 0" name
        | IntegerLocalVariable (name,Some iv)       -> sprintf "%s = %s" name iv
        | Asn1SIntLocalVariable (name,None)         -> sprintf "%s = 0" name
        | Asn1SIntLocalVariable (name,Some iv)      -> sprintf "%s = %s" name iv
        | Asn1UIntLocalVariable (name,None)         -> sprintf "%s = 0" name
        | Asn1UIntLocalVariable (name,Some iv)      -> sprintf "%s = %s" name iv
        | FlagLocalVariable (name,None)             -> sprintf "%s = False" name
        | FlagLocalVariable (name,Some iv)          -> sprintf "%s = %s" name iv
        | BooleanLocalVariable (name,None)          -> sprintf "%s = False" name
        | BooleanLocalVariable (name,Some iv)       -> sprintf "%s = %s" name iv
        | AcnInsertedChild(name, vartype, initVal)  ->
            sprintf "%s = %s" name initVal
        | GenericLocalVariable lv                   ->
            sprintf "%s = %s" lv.name (if lv.initExp.IsNone then "NullType" else lv.initExp.Value)

    override this.getLongTypedefName (tdr:TypeDefinitionOrReference) : string =
        match tdr with
        | TypeDefinition  td -> td.typedefName
        | ReferenceToExistingDefinition ref ->
            match ref.programUnit with
            | Some pu ->
                match pu with
                | "" -> ref.typedefName
                | _ -> pu + "." + ref.typedefName
            | None    -> ref.typedefName

    override this.getObjectIdentifierIsValidExpr (p: CodegenScope) (isRelative: bool) : string =
        let ptr = this.getPointer p.accessPath
        if isRelative then ptr + ".is_roid_structurally_valid()"
        else ptr + ".is_structurally_valid()"

    override this.getQualifiedTypeName (tdr: TypeDefinitionOrReference) (modName: string) : string =
        match tdr with
        | TypeDefinition td -> modName + "." + td.typedefName
        | ReferenceToExistingDefinition ref ->
            match ref.programUnit with
            | Some pu when pu <> "" -> pu + "." + ref.typedefName
            | _ -> modName + "." + ref.typedefName

    override this.getLongTypedefNameBasedOnModule (tdr:FE_TypeDefinition) (currentModule: string) : string =
        if tdr.programUnit = ToC currentModule
        then
            tdr.typeName
        else
            (if tdr.programUnit.Length > 0 then tdr.programUnit + "." else "") + tdr.typeName
    
    override this.getLongTypedefNameFromReferenceToTypeAndCodegenScope (rf: ReferenceToType) (typeDefinition: TypeDefinitionOrReference) (p: CodegenScope) : string option =
        match typeDefinition with
        | TypeDefinition td ->
            // A new type definition exists - use its name (wrapper class exists)
            let typeName = td.typedefName
            // Check if we need module prefix
            match rf.topLevelTas with
            | Some k when p.modName <> (ToC k.modName) ->
                Some ((ToC k.modName) + "." + typeName)
            | _ ->
                Some typeName
        | ReferenceToExistingDefinition ref ->
            // No new type definition - check if we're referencing a top-level type
            match rf.tasInfo with
            | Some k ->
                // Direct reference to a top-level type assignment
                let tasName = ToC k.tasName
                let modName = ToC k.modName
                Some (if p.modName <> modName then modName + "." + tasName else tasName)
            | None ->
                // For named types referenced from a subtype (e.g., a choice child type
                // like ASN1SCC_Choice_Generic_b referenced from Sub-Choice), the
                // typedefName holds the existing class name — use it to produce the
                // correct wrapping call.  An empty name means a truly anonymous
                // primitive; in that case, return None so the raw value is used.
                match ref.typedefName with
                | "" -> None
                | name ->
                    // Apply module prefix if the type lives in another module.
                    match rf.topLevelTas with
                    | Some k when p.modName <> (ToC k.modName) ->
                        Some ((ToC k.modName) + "." + name)
                    | _ ->
                        Some name
        
    override this.longTypedefName2 (td: TypeDefinitionOrReference) (hasModules: bool) (moduleName: string) : string =
        let k =
            match td with
            | TypeDefinition  td ->
                // When defining a type within its own module, don't use module prefix
                td.typedefName// + "MINUSONETH"
            | ReferenceToExistingDefinition ref ->
                match ref.programUnit with
                | Some pu ->
                    match hasModules with
                    | true   ->
                        match pu with
                        | "" -> ref.typedefName// + "ZEROTH"
                        | k when k = moduleName -> ref.typedefName// + "FIRST"
                        | _ -> pu + "." + ref.typedefName// + "DEFAULT"
                    | false     -> ref.typedefName// + "THIRD"
                | None    -> ref.typedefName// + "FOURTH"
        k
    

    override this.toHex n = sprintf "0x%x" n

    override this.bitStringValueToByteArray (v : BitStringValue) = 
        FsUtils.bitStringValueToByteArray (StringLoc.ByValue v)

    override this.getTopLevelDirs (target:Targets option) = []

    override this.getDirInfo (target:Targets option) rootDir =
         let rootDir = Path.Combine(rootDir, "asn1pylib")
         let di = {
          rootDir = rootDir
          srcDir = Path.Combine(rootDir, "asn1src")
          asn1rtlDir = Path.Combine(rootDir, "asn1python")
          boardsDir = rootDir
         }
         Directory.CreateDirectory di.rootDir |> ignore         
         Directory.CreateDirectory di.srcDir |> ignore         
         Directory.CreateDirectory di.asn1rtlDir |> ignore         
         di

    override this.getChChildIsPresent (arg:AccessPath) (chParent:string) (pre_name:string) =
        sprintf "True"

    override this.CreateMakeFile (r:AstRoot) (di:DirInfo) =
        let printPyproject = aux_python.PrintMakeFile
        let content = printPyproject [""] false false false
        File.WriteAllText(Path.Combine(di.rootDir, "pyproject.toml"), content)

    override this.CreateAuxFiles (r:AstRoot) (di:DirInfo) (arrsSrcTstFiles : string list, arrsHdrTstFiles:string list) (_generatedContent:string) =
        let CreatePythonMainFile (r:AstRoot) outDir  =
            // Main file for test case
            let printMain = test_cases_python.PrintMain
            let content = printMain "testsuite" (r.programUnits |> List.map (fun pu -> pu.name))
            let outFileName = Path.Combine(outDir, "mainprogram.py")
            File.WriteAllText(outFileName, content.Replace("\r",""))

        CreatePythonMainFile r di.srcDir

    override this.uper =
        {
            Uper_parts.createLv = (fun name -> Asn1SIntLocalVariable(name,None))
            requires_sBlockIndex  = true
            requires_sBLJ = false
            requires_charIndex = false
            requires_IA5String_i = true
            count_var            = Asn1SIntLocalVariable ("nCount", None)
            requires_presenceBit = false
            catd                 = false
            seqof_lv              =
              (fun id minSize maxSize -> [SequenceOfIndex (id.SequenceOfLevel + 1, None)])
            exprMethodCall = uperExprMethodCall
        }

    override this.acn =
        {
            Acn_parts.null_valIsUnReferenced = true
            checkBitPatternPresentResult = true
            getAcnContainingByLocVars = fun _ -> []
            getAcnDepSizeDeterminantLocVars =
                fun  sReqBytesForUperEncoding ->
                    [
                        GenericLocalVariable {GenericLocalVariable.name = "arr"; varType = "bytearray"; arrSize = Some sReqBytesForUperEncoding; isStatic = false; initExp = None}
                        GenericLocalVariable {GenericLocalVariable.name = "bitStrm"; varType = "BitStream"; arrSize = None; isStatic = false; initExp = None}
                    ]
            createLocalVariableEnum =
                (fun rtlIntType -> GenericLocalVariable {GenericLocalVariable.name = "intVal"; varType= rtlIntType; arrSize= None; isStatic = false; initExp= (Some("0")) })
            choice_handle_always_absent_child = false
            choice_requires_tmp_decoding = false
        }

    override this.init =
        {
            Initialize_parts.zeroIA5String_localVars    = fun _ -> []
            zeroOctetString_localVars                   = fun _ -> []
            zeroBitString_localVars                     = fun _ -> []
            choiceComponentTempInit                     = false
            initMethSuffix                              = initMethSuffix
        }

    override this.atc =
        {
            Atc_parts.uperPrefix = ""
            acnPrefix            = "ACN_"
            xerPrefix            = "XER_"
            berPrefix            = "BER_"
        }

    /// Define_subType_bit_string gives a fixed-size BIT STRING subtype the constructor
    /// __init__(self, arr) (header_python.stg); OCTET STRING / SEQUENCE OF subtypes keep (n_count, arr).
    override _.bitStringSubtypeHasOwnConstructor = true

    override this.extractEnumClassName (prefix: String)(varName: String)(internalName: String): String =
        prefix + varName.Substring(0, max 0 (varName.Length - (internalName.Length + 1)))
        
    override _.getTypeBasedSuffix (fType: FunctionType) (kind: Asn1AcnAst.Asn1TypeKind) =
        match (kind, fType) with
        | Asn1AcnAst.Asn1TypeKind.Choice _, IsValidFunctionType -> ""
        | _ -> ""

    override _.getRealEncodingSuffix (fpWordSize: System.Numerics.BigInteger) (cls: Asn1AcnAst.RealClass) =
        match cls with
        | ASN1SCC_FP32 -> "_fp32"
        | ASN1SCC_FP64 -> ""
        | ASN1SCC_REAL -> if fpWordSize = 4I then "_fp32" else ""

    override this.castRealForEquality fpWordSize realClass pp realTypeName real32TypeName =
        match realClass with
        | ASN1SCC_REAL when fpWordSize = 4I -> this.castExpression pp real32TypeName
        | ASN1SCC_FP32                      -> this.castExpression pp realTypeName
        | _                                 -> pp

    // Python: re-type a structured alias TAS's test value to the alias class so the
    // generic XER encoder dispatches to the alias's encoder and uses the alias element
    // tag. uPER/ACN have no element tags, so this is a no-op there. Only structured
    // kinds are handled: scalar/enum/null alias values are already alias-typed and
    // re-wrapping would corrupt them (and NULL objects reject __class__).
    override _.formatInitStatementForTestCase (typeKind: Asn1AcnAst.Asn1TypeKind) (modName: string) (tasName: string) (initStatement: string) : string =
        let rec resolveKind (k: Asn1AcnAst.Asn1TypeKind) : Asn1AcnAst.Asn1TypeKind =
            match k with
            | Asn1AcnAst.ReferenceType rt -> resolveKind rt.resolvedType.Kind
            | _ -> k
        match typeKind with
        | Asn1AcnAst.ReferenceType _ ->
            match resolveKind typeKind with
            | Asn1AcnAst.Sequence _ | Asn1AcnAst.Choice _ | Asn1AcnAst.SequenceOf _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.IA5String _ ->
                let qualifiedAlias = if modName = "" then tasName else modName + "." + tasName
                initStatement + "\n" + sprintf "tc_data.__class__ = %s" qualifiedAlias
            | _ -> initStatement
        | _ -> initStatement

    // Placeholder methods for features not yet implemented in Python
    // override this.generateSequenceAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (sq: Asn1AcnAst.Sequence) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateIntegerAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (int: Asn1AcnAst.Integer) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateBooleanAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (boolean: Asn1AcnAst.Boolean) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateSequenceOfLikeAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (o: SequenceOfLike) (pg: SequenceOfLikeProofGen) (codec: Codec): string list * string option =
    //     [], None

    // override this.generateOptionalAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (soc: SequenceOptionalChild) (codec: Codec): string list * string =
    //     [], ""

    // override this.generateChoiceAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (ch: Asn1AcnAst.Choice) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateNullTypeAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (nt: Asn1AcnAst.NullType) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateEnumAuxiliaries (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (enm: Asn1AcnAst.Enumerated) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    override this.adaptFuncBodyChoice (childType: Asn1TypeKind) (codec: Codec) (u: IUper) (enc: Asn1Encoding) (childContent_funcBody: string) (childTypeDef: string) (sChildName: string) =
        match childType with
        | Sequence _ | Enumerated _| IA5String _ ->
            let encodeFuncName = match enc with | ACN -> "encode_acn" | _ -> "encode_uper"
            let decodeFuncName = match enc with | ACN -> "decode_acn" | _ -> "decode_uper"
            match codec with
            | Encode -> u.call_base_type_func "self.data" encodeFuncName codec
            | Decode -> u.call_base_type_func ("instance_" + sChildName) (childTypeDef + "." + decodeFuncName) codec
        | _ ->
            let body = "# " + childType.GetType().ToString() + "unchanged funcBody \n" + childContent_funcBody
            match codec, childType with
            | Decode, NullType _ -> body  // NullType takes no constructor arguments
            | Decode, _ ->
                // Only wrap if the template didn't already wrap.
                // Two cases that already produce a typed instance:
                //   1. sType was set → template wraps: instance_X = TypeName(decoded_value)
                //   2. ReferenceType → call_superclass_func_decode: instance_X_decode = TypeName.decode_uper(...)
                let alreadyWrapped =
                    body.Contains(sprintf "instance_%s = %s(" sChildName childTypeDef) ||
                    body.Contains(sprintf "instance_%s_decode = " sChildName) ||
                    body.Contains(sprintf "instance_%s = %s.decode_" sChildName childTypeDef)
                if alreadyWrapped then body
                else body + "\ninstance_" + sChildName + " = " + childTypeDef + "(instance_" + sChildName + ")"
            | Encode, _ -> body

    override this.choiceChildDecodePath (sChildTypeDef: string) (sChildName: string) =
        Some (AccessPath.valueEmptyPath ("instance_" + sChildName))

    override this.assembleAllProcs (arrsEncConstBodies: string list) (arrsDecConstBodies: string list) (arrsFuncsAndOtherProcs: string list) (_: string list) =
        let makeConstantsClass (className: string) (bodies: string list) =
            let filtered = bodies |> List.filter (fun s -> not (System.String.IsNullOrWhiteSpace s))
            if filtered.IsEmpty then None
            else
                let lines =
                    filtered
                    |> List.collect (fun body -> body.Split('\n') |> Array.toList)
                    |> List.filter (fun l -> not (System.String.IsNullOrWhiteSpace l))
                    |> List.map (fun l -> "    " + l.Trim())
                Some (sprintf "class %s:\n%s" className (String.concat "\n" lines))
        [ makeConstantsClass "EncodeConstants" arrsEncConstBodies
          makeConstantsClass "DecodeConstants" arrsDecConstBodies ]
        |> List.choose id
        |> (@) (arrsFuncsAndOtherProcs |> List.filter (fun s -> not (System.String.IsNullOrWhiteSpace s)))

    // override this.adaptAcnFuncBody (r: Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (funcBody: AcnFuncBody) (isValidFuncName: string option) (t: Asn1AcnAst.Asn1Type) (codec: Codec): AcnFuncBody =
    //     funcBody

    // override this.generatePrecond (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (codec: Codec): string list =
    //     []

    // override this.generatePostcond (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (p: CallerScope) (t: Asn1AcnAst.Asn1Type) (codec: Codec) =
    //     None

    // override this.generateSequenceChildProof (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (stmts: string option list) (pg: SequenceProofGen) (codec: Codec): string list =
    //     []

    // override this.generateSequenceProof (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (t: Asn1AcnAst.Asn1Type) (sq: Asn1AcnAst.Sequence) (nestingScope: NestingScope) (sel: Selection) (codec: Codec): string list =
    //     []

    // override this.generateSequenceOfLikeProof (r: Asn1AcnAst.AstRoot) (enc: Asn1Encoding) (o: SequenceOfLike) (pg: SequenceOfLikeProofGen) (codec: Codec): SequenceOfLikeProofGenResult option =
    //     None

    // override this.generateIntFullyConstraintRangeAssert (topLevelTd: string) (p: CallerScope) (codec: Codec): string option =
    //     None

    // override this.generateOctetStringInvariants (minSize : SIZE) (maxSize : SIZE): string list =
    //     []

    // override this.generateBitStringInvariants (minSize : SIZE) (maxSize : SIZE): string list =
    //     []

    // override this.generateSequenceInvariants (children: Asn1AcnAst.Asn1Child list): string list =
    //     []

    // override this.generateSequenceOfInvariants (minSize : SIZE) (maxSize : SIZE) : string list =
    //     []

    // override this.generateSequenceSizeDefinitions (acnAlignment : AcnGenericTypes.AcnAlignment option) (maxAlignment: AcnGenericTypes.AcnAlignment option) (acnMinSizeInBits : BigInteger) (acnMaxSizeInBits : BigInteger) (children : Asn1AcnAst.SeqChildInfo list): string list =
    //     []

    // override this.generateChoiceSizeDefinitions (acnAlignment : AcnGenericTypes.AcnAlignment option) (maxAlignment: AcnGenericTypes.AcnAlignment option)
    //               (acnMinSizeInBits    : BigInteger)
    //               (acnMaxSizeInBits    : BigInteger)
    //               (typeDef : Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>) 
    //               (children            : Asn1AcnAst.ChChildInfo list): string list =
    //     []

    // override this.generateSequenceOfSizeDefinitions (typeDef : Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) (acnMinSizeInBits : BigInteger) (acnMaxSizeInBits : BigInteger) (maxSize : SIZE) (acnEncodingClass : Asn1AcnAst.SizeableAcnEncodingClass) (acnAlignment : AcnGenericTypes.AcnAlignment option) (maxAlignment: AcnGenericTypes.AcnAlignment option) (child : Asn1AcnAst.Asn1Type): string list * string list =
    //     [], []

    // override this.generateSequenceSubtypeDefinitions (dealiased: string) (typeDef:Map<ProgrammingLanguage, FE_SequenceTypeDefinition>) (children: Asn1AcnAst.Asn1Child list): string list =
    //     []
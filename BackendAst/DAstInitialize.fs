module DAstInitialize
open System
open System.Numerics
open System.Globalization
open System.IO

open FsUtils
open CommonTypes
open RangeSets
open ValueSets
open SizeableSet
open Asn1AcnAstUtilFunctions
open Asn1Fold
open DAst
open DAstUtilFunctions
open Language



(*
create procedures that initialize an ASN.1 type.

*)





let rangeConstraint2RangeSet (r:Asn1AcnAst.AstRoot)  (c:Asn1AcnAst.RangeTypeConstraint<'v,'v>) st =
    foldRangeTypeConstraint
        (fun _ (e1:RangeSet<'v>) e2 b s -> e1.union e2, s)
        (fun _ e1 e2 s -> e1.intersect e2, s)
        (fun _ e s -> e.complement, s)
        (fun _ e1 e2 s -> e1.difference e2, s)
        (fun _ e s -> e,s)
        (fun _ e1 e2 s -> e1.union e2, s)
        (fun _ v  s         -> RangeSet<'v>.createFromSingleValue v ,s)
        (fun _ v1 v2  minIsIn maxIsIn s   -> RangeSet<'v>.createFromValuePair v1 v2  minIsIn maxIsIn, s)
        (fun _ v1 minIsIn s   -> RangeSet<'v>.createPosInfinite v1 minIsIn, s)
        (fun _ v2 maxIsIn s   -> RangeSet<'v>.createNegInfinite v2 maxIsIn, s)
        c
        st




let genericConstraint2ValueSet  (r:Asn1AcnAst.AstRoot) (c:Asn1AcnAst.GenericConstraint<'v>)  st =
    foldGenericConstraint
        (fun _ (e1:ValueSet<'v>) e2 b s -> e1.union e2, s)
        (fun _ e1 e2 s -> e1.intersect e2, s)
        (fun _ e s -> e.complement, s)
        (fun _ e1 e2 s -> e1.difference e2, s)
        (fun _ e s -> e,s)
        (fun _ e1 e2 s -> e1.union e2, s)
        (fun _ v  s         -> ValueSet<'v>.createFromSingleValue v ,s)
        c
        st

//range types
let integerConstraint2BigIntSet r (c:Asn1AcnAst.IntegerTypeConstraint) = rangeConstraint2RangeSet r c
let realConstraint2DoubleSet r (c:Asn1AcnAst.RealTypeConstraint) = rangeConstraint2RangeSet r c

//single value types
let boolConstraint2BoolSet r (c:Asn1AcnAst.BoolConstraint) = genericConstraint2ValueSet r c
let enumConstraint2StringSet r (c:Asn1AcnAst.EnumConstraint) = genericConstraint2ValueSet r c
let objectIdConstraint2StringSet r (c:Asn1AcnAst.ObjectIdConstraint) = genericConstraint2ValueSet r c



let foldSizeRangeTypeConstraint (r:Asn1AcnAst.AstRoot)  (c:Asn1AcnAst.PosIntTypeConstraint) st =
    rangeConstraint2RangeSet r c st

//SizeableSet
let foldSizableConstraint (r:Asn1AcnAst.AstRoot)  (c:Asn1AcnAst.SizableTypeConstraint<'v>) st =
    foldSizableTypeConstraint2
        (fun _ (e1:SizeableSet<'v>) e2 b s -> e1.union e2, s)
        (fun _ e1 e2 s -> e1.intersect e2, s)
        (fun _ e s -> e.complement, s)
        (fun _ e1 e2 s -> e1.difference e2, s)
        (fun _ e s -> e,s)
        (fun _ e1 e2 s -> e1.union e2, s)
        (fun _ v  s         -> SizeableSet<'v>.createFromSingleValue v ,s)
        (fun _ intCon s       ->
            let sizeRange, ns = foldSizeRangeTypeConstraint r intCon s
            SizeableSet<'v>.createFromSizeRange sizeRange, ns)
        c
        st



let octetConstraint2Set r (c:Asn1AcnAst.OctetStringConstraint) = foldSizableConstraint r c
let bitConstraint2Set r (c:Asn1AcnAst.BitStringConstraint) = foldSizableConstraint r c




let ia5StringConstraint2Set  (r:Asn1AcnAst.AstRoot)    (c:Asn1AcnAst.IA5StringConstraint) (us0:State) =
    foldStringTypeConstraint2
        (fun _ (e1:SizeableSet<string>) e2 b s -> e1.union e2, s)
        (fun _ e1 e2 s -> e1.intersect e2, s)
        (fun _ e s -> e.complement, s)
        (fun _ e1 e2 s -> e1.difference e2, s)
        (fun _ e s -> e,s)
        (fun _ e1 e2 s -> e1.union e2, s)
        (fun _ v  s         -> SizeableSet<string>.createFromSingleValue v ,s)
        (fun _ intCon s       ->
            let sizeRange, ns = foldSizeRangeTypeConstraint r intCon s
            SizeableSet<string>.createFromSizeRange sizeRange, ns)
        (fun _ alphcon s      ->
            //currently the alphabet constraints are ignored ...
            Range2D ({sizeSet  = Range_Universe;  valueSet = SsUniverse}) , s)
        c
        us0


type AnySet =
    | IntSet of RangeSet<BigInteger>
    | RealSet of RangeSet<double>
    | StrSet of SizeableSet<string>
    | OctSet of SizeableSet<Asn1AcnAst.OctetStringValue * (ReferenceToValue * SrcLoc)>
    | BitSet of SizeableSet<Asn1AcnAst.BitStringValue * (ReferenceToValue * SrcLoc)>
    | NulSet
    | BoolSet of ValueSet<bool>
    | EnumSet of ValueSet<string>
    | ObjIdSet of ValueSet<Asn1AcnAst.ObjectIdentifierValue>
    | SeqOfSet  of SizeableSet<Asn1AcnAst.SeqOfValue>

and SequenceOfSet = {
    sizeableSet : SizeableSet<Asn1AcnAst.SeqOfValue>
    childSet    : AnySet option
}

type SequenceOfSet with
    member this.intersect (other:SequenceOfSet) =
        {this with sizeableSet = this.sizeableSet.intersect other.sizeableSet}


let rec anyConstraint2GenericSet (r:Asn1AcnAst.AstRoot)  (erLoc:SrcLoc) (t:Asn1Type) (ac:Asn1AcnAst.AnyConstraint) st =
    match t.ActualType.Kind, ac with
    | Integer o, Asn1AcnAst.IntegerTypeConstraint c        ->
        let set, ns = integerConstraint2BigIntSet r c st
        IntSet set, ns
    | Real o, Asn1AcnAst.RealTypeConstraint   c            ->
        let set, ns = realConstraint2DoubleSet r c st
        RealSet set, ns
    | IA5String  o, Asn1AcnAst.IA5StringConstraint c       ->
        let set, ns = ia5StringConstraint2Set r c st
        StrSet set, ns
    | OctetString o, Asn1AcnAst.OctetStringConstraint c    ->
        let set, ns = octetConstraint2Set r c st
        OctSet set, ns
    | BitString o, Asn1AcnAst.BitStringConstraint c        ->
        let set, ns = bitConstraint2Set r c st
        BitSet set, ns
    | NullType o, Asn1AcnAst.NullConstraint                -> NulSet, st
    | Boolean o, Asn1AcnAst.BoolConstraint c               ->
        let set, ns = boolConstraint2BoolSet r c st
        BoolSet set, ns
    | Enumerated o, Asn1AcnAst.EnumConstraint c            ->
        let set, ns = enumConstraint2StringSet r c st
        EnumSet set, ns
    | ObjectIdentifier o, Asn1AcnAst.ObjectIdConstraint c  ->
        let set, ns = objectIdConstraint2StringSet r c st
        ObjIdSet set, ns
    | _                                         -> raise(SemanticError(erLoc, "Invalid combination of type/constraint type"))


let getFuncName2 (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros)  (typeDefinition:TypeDefinitionOrReference) =
    lm.lg.getFuncNameGeneric typeDefinition (lm.init.methodNameSuffix())


let createInitFunctionCommon (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (o: Asn1AcnAst.Asn1Type)
    (typeDefinition:TypeDefinitionOrReference) initByAsn1Value (initTasFunction: CodegenScope -> InitFunctionResult)
        automaticTestCases (initExpressionFnc: unit -> string) (initExpressionGlobalFnc: unit -> string) (nonEmbeddedChildrenFuncs: InitFunction list) (user_aux_functions: (string*string) list) (funcDefAnnots: string list) =

    let funcName            = getFuncName2 r lm typeDefinition
    let globalName = lm.lg.getFuncNameGeneric typeDefinition "_constant"
    let sf = lm.lg.getTypeBasedSuffix FunctionType.InitFunctionType o.Kind
    let p = lm.lg.getParamTypeSuffix o sf CommonTypes.Codec.Decode
    let initTypeAssignment      = lm.init.initTypeAssignment
    let initTypeAssignment_def  = lm.init.initTypeAssignment_def
    let varName = p.accessPath.rootId
    let sPtrPrefix = lm.lg.getPtrPrefix p.accessPath
    let sPtrSuffix = lm.lg.getPtrSuffix p.accessPath
    let sStar = lm.lg.getStar p.accessPath
    let initDef = lm.init.initTypeConstant_def
    let initBody = lm.init.initTypeConstant_body
    let tdName = lm.lg.getLongTypedefName typeDefinition
    let initProcedure, initFunction, initGlobal  =
            match funcName  with
            | None              -> None, None, None
            | Some funcName     ->
                let initExpression = initExpressionFnc ()
                let initExpressionGlobal = initExpressionGlobalFnc ()
                let initProc = 
                    match r.args.generateConstInitGlobals && globalName.IsSome with
                    | true ->
                        let funcBody = lm.init.assignAny (lm.lg.getValue p.accessPath) (lm.lg.getPointer p.accessPath) globalName.Value tdName
                        let func = initTypeAssignment varName sPtrPrefix sPtrSuffix funcName  tdName funcBody [] initExpression funcDefAnnots
                        let funcDef = initTypeAssignment_def varName sStar funcName  (lm.lg.getLongTypedefName typeDefinition)
                        Some {InitProcedure0.funcName = funcName; def = funcDef; body=func}
                    | false ->
                        let res = initTasFunction p
                        let lvars = res.localVariables |> List.map(fun (lv:LocalVariable) -> lm.lg.getLocalVariableDeclaration lv) |> List.distinct
                        let func = initTypeAssignment varName sPtrPrefix sPtrSuffix funcName tdName res.funcBody lvars initExpression funcDefAnnots
                        let funcDef = initTypeAssignment_def varName sStar funcName (lm.lg.getLongTypedefName typeDefinition)
                        Some {InitProcedure0.funcName = funcName; def = funcDef; body=func}
                let initFunction = {InitProcedure0.funcName = funcName; def = initDef tdName funcName initExpression; body=initBody tdName funcName initExpression}
                let initGlobal =
                        globalName |> Option.map(fun n -> {InitGlobal.globalName = n; def = initDef tdName n initExpressionGlobal; body=initBody tdName n initExpressionGlobal})
                initProc, Some initFunction, initGlobal

    {
        initExpressionFnc           = initExpressionFnc
        initExpressionGlobalFnc     = initExpressionGlobalFnc
        initProcedure               = initProcedure
        initFunction                = initFunction
        initGlobal                  = initGlobal
        initTas                 = initTasFunction
        initByAsn1Value         = initByAsn1Value
        automaticTestCases      = automaticTestCases
        user_aux_functions      = user_aux_functions
        nonEmbeddedChildrenFuncs = nonEmbeddedChildrenFuncs
    }

/// The automatic test values of a child type that a parent combines into its own ones. With ACN,
/// only the values the child's own ACN encoder accepts (isTestVaseValid: all its ACN-inserted
/// fields can be computed from the value, e.g. CHOICEs that share a determinant select the same
/// alternative). The top-level filter (DastTestCaseCreation) sees only the ACN fields of the type
/// under test, so an invalid value of a nested SEQUENCE (SEQUENCE OF element, child) reached the
/// test and failed in encoding (PUS-C S12 TransitionNotification). When no value is valid, all
/// are kept, as before.
/// (cycle i365: also called with the DAst root's flag, for the element values of a grown SEQUENCE OF in the
/// constraint-violation tests, the ones the SEQUENCE OF's own automatic values put at index 0)
let acnValidChildTestCasesOf (hasAcn:bool) (child:Asn1Type) : AutomaticTestCase list =
    let atcs = child.initFunction.automaticTestCases
    match hasAcn, child.ActualType.acnEncFunction with
    | false, _              -> atcs
    | true, None            -> atcs
    | true, Some acnEnc     ->
        match atcs |> List.filter acnEnc.isTestVaseValid with
        | []    -> atcs
        | valid -> valid

let acnValidChildTestCases (r:Asn1AcnAst.AstRoot) (child:Asn1Type) : AutomaticTestCase list =
    acnValidChildTestCasesOf r.args.hasAcn child

/// Coverage cycle 15o: the ACN emptied value (AutomaticTestCase.emptiedAcn) of a child's test value that a parent
/// combines into its own ACN emptied value, when the child's own ACN encoder accepts it (isTestVaseValid, as for the values in
/// acnValidChildTestCases: the top-level filter sees only the ACN fields of the type under test); else the parent
/// keeps the child's value as it is.
let acnValidChildEmptied (r:Asn1AcnAst.AstRoot) (child:Asn1Type) (atc:AutomaticTestCase) : AutomaticTestCase option =
    match atc.emptiedAcn, r.args.hasAcn, child.ActualType.acnEncFunction with
    | None, _, _                -> None
    | Some e, false, _
    | Some e, true, None        -> Some e
    | Some e, true, Some acnEnc ->
        match acnEnc.isTestVaseValid e with
        | true  -> Some e
        | false -> None

/// Coverage step 14a: the toggles of a primitive test value, where the language can hold the changed value
/// (ILangGeneric.atcEqualityToggle: C).
let private toggleVariants (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (toggles:EqualityToggle list) : AtcVariant list =
    toggles |>
    List.choose (fun toggle ->
        // the language decides by the kind of toggle, not by the path
        lm.lg.atcEqualityToggle toggle (AccessPath.valueEmptyPath "x") |>
        Option.map (fun _ ->
            let what =
                match toggle with
                | ToggleInteger | ToggleReal | ToggleEnumerated -> ": another value"
                | ToggleFirstChar                               -> ": character 0 changed"
                | ToggleByte i                                  -> sprintf ": byte %A changed" i
                | ToggleBit k                                   -> sprintf ": bit %A changed" k
            {AtcVariant.nodeId = t.id; what = what; replaces = None; usedBy = EqualityAndInconsistency; change = ValueChange; nodeScope = id
             applyFnc = fun p ->
                let sToggle = lm.lg.atcEqualityToggle toggle p.accessPath |> Option.defaultValue ""
                {InitFunctionResult.funcBody = sToggle; resultVar = p.accessPath.asIdentifier lm.lg; localVariables = []}}))

/// Coverage step 14a: the variants of a component's test value seen from its parent: the component's scope is
/// computed from the parent's, the description gets the component's name.
let private liftVariants (sName:string) (childScope:CodegenScope -> CodegenScope) (variants:AtcVariant list) : AtcVariant list =
    variants |>
    List.map (fun v ->
        let what = if v.what.StartsWith ":" || v.what.StartsWith "[" then sName + v.what else sName + "." + v.what
        {v with what = what; applyFnc = (fun p -> v.applyFnc (childScope p)); nodeScope = fun p -> v.nodeScope (childScope p)})

/// Coverage cycle 15c: a variant for the Equal tests only (AtcVariantUse.EqualityOnly). Without `replaces` the step-14d
/// tests never take it; the one place that marks a variant EqualityOnly (EqualityOnlyAndReflexive: only the ALWAYS
/// PRESENT child made absent, built without `replaces`).
let private equalityOnly (v:AtcVariant) = {v with usedBy = EqualityOnly; replaces = None}

/// A component's own variants are lifted to its parent. Of a reference, the variants that change its value at the
/// root (another alternative, another size, a toggle: the description starts with ':') keep their use: they are the
/// reference as a whole, and a root change of a reference that consumes an ACN field gives the values of the step-14d
/// tests. Coverage cycle 15c: the variants of its inner nodes are lifted too, for the Equal tests only (EqualityOnly):
/// a referenced value with one automatic test value (a fixed-size SEQUENCE OF of BOOLEAN, a SEQUENCE whose children
/// have one value each) left the parent's `if (ret)` after `ret = Child_Equal(...)` never FALSE. Each lifted variant
/// is built with the value, so it changes exactly that value (no lookup by node id); the step-14d tests must not take
/// them (legacy validity check with mixed ids, 15-PUS-ParameterPassing/004).
/// Coverage step 14e (E6-C): a reference site with node ids of its own (ACN fields or constraints at the site: merged
/// type, 12d) keeps the variants of its inner nodes (their nodeId is below the site) for the step-14d tests too, with
/// --acn-v2 only: its test values are keyed by the site's ids, so the 11c pitfall (ids shared by every site) does not
/// apply, and two consumers of one ACN field inside it can get different values (CFDP: source / destination entity id
/// lengths). Before 15c these were for the step-14d tests only.
let private ownTreeVariants (r:Asn1AcnAst.AstRoot) (child:Asn1Type) (atc:AutomaticTestCase) =
    let belowSite (id:ReferenceToType) =
        let site, node = child.id.ToScopeNodeList, id.ToScopeNodeList
        site.Length < node.Length && List.take site.Length node = site
    // --acn-v2 only: the legacy validity check reads the dependencies of a parameterized reference inside the site with
    // the referenced type's ids, while the start value's map also holds the site's, so it saw two selections after the
    // change and called valid values invalid (15-PUS-ParameterPassing/004 legacy: "manage-memory: another alternative").
    // The written value's map must be keyed by the site too: a nested reference inside the site may still hold the
    // ids of its referenced type (15-PUS-ParameterPassing/004: `manage-memory <pus-subtype>`), where the validity check
    // cannot see the change
    let siteKeyed (v:AtcVariant) =
        match v.replaces with
        | Some (node, written) -> belowSite node && written |> Map.forall (fun k _ -> belowSite k)
        | None                 -> false
    match child.Kind with
    | ReferenceType _ ->
        atc.variants |>
        List.map (fun v ->
            match v.usedBy with
            // monotone: never promoted at an upper site, whatever ids that site has
            | EqualityOnly             -> v
            // the reflexive check stays with the referenced type's own test
            | EqualityOnlyAndReflexive -> equalityOnly v
            | EqualityAndInconsistency
            | InconsistencyAndEquality ->
                match v.what.StartsWith ":", r.args.acnDeferred && belowSite v.nodeId && siteKeyed v with
                | true, _      -> v
                | false, true  -> {v with usedBy = InconsistencyAndEquality}
                | false, false -> equalityOnly v)
    | _               -> atc.variants

/// Coverage cycle 15c: every automatic test value of the type sets every component it holds, by the rules of the
/// initialisers (SEQUENCE generateCases below): a SEQUENCE sets only the children with automatic values (a mandatory
/// child without values stays unset, an OPTIONAL one without values gets no presence flag); a backend that decodes in
/// place (C, Ada) leaves an OPTIONAL NULL child out, presence flag included; ALWAYS ABSENT children get their flag; a
/// SEQUENCE OF of an element without values gets no length; a CHOICE selects only alternatives with values.
/// Conservative: the whole type, every value. Coverage cycle 15v: also the rule for an ALWAYS ABSENT child made present
/// with its first automatic value (MarkViolation MadePresent): built only when the child's type is complete, since
/// `Some AlwaysAbsent -> true` below holds only while the child is never written.
let rec completeTestValues (lm:LanguageMacros) (t:Asn1Type) : bool =
    let hasValues (c:Asn1Type) = not c.initFunction.automaticTestCases.IsEmpty
    match t.Kind with
    | Sequence sq ->
        sq.children |>
        List.forall (fun c ->
            match c with
            | AcnChild _   -> true
            | Asn1Child ch ->
                match ch.Type.Kind, ch.Optionality, lm.lg.decodingKind with
                | _, Some Asn1AcnAst.AlwaysAbsent, _                              -> true
                | NullType _, (None | Some Asn1AcnAst.AlwaysPresent), _           -> true
                | NullType _, Some (Asn1AcnAst.Optional _), InPlace               -> false
                | NullType _, Some (Asn1AcnAst.Optional _), Copy                  -> hasValues ch.Type
                | _, (None | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _)), _ ->
                    hasValues ch.Type && completeTestValues lm ch.Type)
    | Choice ch        -> ch.children |> List.forall (fun c -> not (hasValues c.chType) || completeTestValues lm c.chType)
    | SequenceOf o     -> hasValues o.childType && completeTestValues lm o.childType
    | ReferenceType rf -> completeTestValues lm rf.resolvedType
    | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
    | ObjectIdentifier _ | TimeType _ -> true

/// Cycle i256 (q/issues.md Issue 256): the values a ranged constraint names (single values and range bounds)
let rangeConEndpoints (c:Asn1AcnAst.RangeTypeConstraint<'v,'v>) : 'v list = Asn1Fold.rangeConEndpoints c

/// Cycle i256: the interior candidates of an INTEGER / REAL init value are tried in their preferred order up to this
/// many (each costs one evaluation of the constraints), then the certain ones (below the smallest value the
/// constraints name, above the largest, the class limits), which decide every constraint that excludes a finite set;
/// with at most interiorCandidatesMax / 3 named values the search is complete
let interiorCandidatesMax = 4096

/// Cycle i256 (Fable review F9): the interior search runs once per AstRoot, language-independent key and constraints
/// (the i231b / i246b acceptance checks recompute a component's init value for every branch and site)
let private integerInteriorCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, System.Collections.Concurrent.ConcurrentDictionary<bool * Asn1AcnAst.IntegerTypeConstraint list, BigInteger option>>()
let private realInteriorCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, System.Collections.Concurrent.ConcurrentDictionary<InitRealCheck list * Asn1AcnAst.RealTypeConstraint list, double option>>()

/// Cycle i256: the first INTEGER interior candidate the constraints accept. The values a combination of ranges, single
/// values, union / intersection / EXCEPT / ALL EXCEPT accepts are a union of intervals whose bounds are values e the
/// constraints name or e +/- 1 (or the type's limits), so these candidates find a valid value whenever one exists;
/// smallest magnitude first (positive before negative)
let integerInteriorValue (r:Asn1AcnAst.AstRoot) (o:Asn1AcnAst.Integer) (cons:Asn1AcnAst.IntegerTypeConstraint list) : BigInteger option =
    let cache = integerInteriorCache.GetValue(r, fun _ -> System.Collections.Concurrent.ConcurrentDictionary<_, _>(HashIdentity.Structural))
    cache.GetOrAdd((o.isUnsigned, cons), fun _ ->
        let lo, hi = r.args.IntMin o.isUnsigned, r.args.IntMax o.isUnsigned
        let inRange v = v >= lo && v <= hi
        let es = cons |> List.collect rangeConEndpoints |> List.distinct
        let near =
            es |> List.collect (fun v -> [v - 1I; v; v + 1I]) |> List.filter inRange |> List.distinct
            |> List.sortBy (fun v -> BigInteger.Abs v, -v)
        let certain =
            (match es with
             | []   -> []
             | _    -> [List.min es - 1I; List.max es + 1I]) @ [lo; hi] |> List.filter inRange
        Seq.append (Seq.truncate interiorCandidatesMax near) certain |> Seq.tryFind (isValidValueRanged cons))

/// Cycle i231b (round 2): the value of an INTEGER's init functions (C initTas and the constant expression): 0 when the
/// validator accepts it (its simplified constraints), else the first automatic test value, else 0. Shared with the
/// check whether a reference can keep the root typedef's init (initValueAcceptedBy). autoValues: the automatic test
/// values, computed only when 0 is rejected (the init function passes the ones it already has, round 3).
/// Cycle i256: with InitValuesTheValidatorAccepts, when no automatic test value is accepted either, the first accepted
/// interior candidate (integerInteriorValue; the automatic test values are already the accepted ones, so a valid
/// master value never changes); none: a value of the typedef's range
/// Scope cut (after round 3, Codex r3 #2; Fable cut review F1): an unsigned typedef (uPER range >= 0) whose constraints
/// name a negative value is validated with unsigned comparisons against that literal (q/issues.md Issue 263), which the
/// evaluator does not model. Such a type keeps master's init value, and an acceptance check with such a destination
/// judges the value master prints for the source (4.9.181.0's answer)
let integerUnsignedWithNegativeLiteral (o:Asn1AcnAst.Integer) : bool =
    Asn1Fold.unsignedWithNegativeLiteral o.isUnsigned o.AllCons

/// The value 4.9.181.0 gives an INTEGER's init functions: 0 when its constraints accept it, else the first automatic
/// test value, else 0
let integerMasterInitValue (r:Asn1AcnAst.AstRoot) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) : BigInteger =
    match isValidValueRanged (DastValidate2.getIntSimplifiedConstraints r o.isUnsigned o.AllCons) 0I with
    | true  -> 0I
    | false ->
        match EncodeDecodeTestCase.IntegerAutomaticTestCaseValues r t o with
        | x :: _ -> x
        | []     -> 0I

let integerInitValueOf (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Integer) (autoValues:unit -> BigInteger list) : BigInteger =
    let cons = DastValidate2.getIntSimplifiedConstraints r o.isUnsigned o.AllCons
    match isValidValueRanged cons 0I with
    | true  -> 0I
    | false ->
        match autoValues () with
        | x :: _ -> x
        | []     ->
            // scope cut (integerUnsignedWithNegativeLiteral): master's value (0), no new candidate
            match lm.lg.initValueModel, integerUnsignedWithNegativeLiteral o with
            | InitValuesAsMaster, _                 -> 0I
            | InitValuesTheValidatorAccepts, true   -> 0I
            | InitValuesTheValidatorAccepts, false  ->
                match integerInteriorValue r o cons with
                | Some v -> v
                | None   ->
                    // no valid value: still one of the typedef's range (Ada declares the uPER range: 0 outside it
                    // does not compile, INTEGER (4) (ALL EXCEPT 4)); an empty range (INTEGER (-1<..-1), q/issues.md
                    // Issue 262) keeps 0, which a validator with a negative literal on an unsigned type may accept
                    // (Issue 263: `v <= -1UL`)
                    match o.uperRange with
                    | Concrete (a, b) when a > b -> 0I
                    | Concrete (a, b)   -> (if 0I < a then a elif 0I > b then b else 0I)
                    | NegInf b          -> min 0I b
                    | PosInf a          -> max 0I a
                    | Full              -> 0I

let integerInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) : BigInteger =
    integerInitValueOf r lm o (fun () -> EncodeDecodeTestCase.IntegerAutomaticTestCaseValues r t o)

/// Cycle i256 (round 2, review F1): the Float value GNAT 13 gives a static real literal (an Ada stm32 / msp430 board:
/// Asn1Real is Float, an init value and a constraint bound are literals): the exact decimal of the text rounded to 24
/// significant bits (to nearest, ties to even, exponent unbounded), then, below the smallest normal Float (2^-126),
/// truncated toward zero to a multiple of 2^-149. Not the IEEE rounding of the double: a printed tie such as
/// 1.0000000596046447754E+000 lies above the tie, and the subnormal range is truncated (2.66E-45 -> 2^-149).
/// Checked against GNAT 13.3 on 1929 literals (cycle i256 round 2: random subnormal / near-2^-126 / normal values with
/// 4, 8, 20 digits, exact ties). Overflow gives infinity (GNAT rejects such a literal at compile time).
let gnatStaticFloat (text:string) : double =
    let t = text.Trim()
    let neg = t.StartsWith "-"
    let t = t.TrimStart('-', '+')
    let mant, exp10 =
        match t.IndexOfAny [|'E'; 'e'|] with
        | -1 -> t, 0
        | i  -> t.Substring (0, i), int (t.Substring (i + 1))
    let digits, fracLen =
        match mant.IndexOf '.' with
        | -1 -> mant, 0
        | i  -> mant.Remove (i, 1), mant.Length - i - 1
    let m = BigInteger.Parse digits
    match m.IsZero with
    | true  -> 0.0
    | false ->
        let e10 = exp10 - fracLen
        let num, den =
            match e10 >= 0 with
            | true  -> m * BigInteger.Pow (10I, e10), 1I
            | false -> m, BigInteger.Pow (10I, -e10)
        // compare num / den with 2^e
        let cmpPow2 (e:int) = if e >= 0 then compare num (den <<< e) else compare (num <<< -e) den
        let mutable e = int (num.GetBitLength ()) - int (den.GetBitLength ())
        while cmpPow2 e < 0 do e <- e - 1
        while cmpPow2 (e + 1) >= 0 do e <- e + 1
        // 2^e <= num / den < 2^(e+1): n = num / den * 2^(23 - e), rounded to nearest even
        let qn, qd = if 23 - e >= 0 then num <<< (23 - e), den else num, den <<< (e - 23)
        let mutable r = 0I
        let q = BigInteger.DivRem (qn, qd, &r)
        let n = if 2I * r > qd || (2I * r = qd && not q.IsEven) then q + 1I else q
        // value = n * 2^(e - 23); below 2^-126: truncated to a multiple of 2^-149 (floor (n * 2^(e + 126)))
        let k = -103 - e
        let subnormal = k > 0 && (k > 25 || n < (1I <<< k))
        let a =
            match subnormal with
            | true  ->
                let steps = if e + 126 >= 0 then n <<< (e + 126) else n >>> -(e + 126)
                Math.ScaleB (double steps, -149)
            | false -> Math.ScaleB (double n, e - 23)
        if neg then -a else a

/// Cycle i256: whether the validator accepts a REAL value under every comparison the target makes
/// (ILangGeneric.initRealChecks: C -fpWordSize 4 stores a float and compares it with the double literals, Issue 244;
/// an Ada Float board rounds the value and the literals); the stored value must be finite
let realValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Real) (cons:Asn1AcnAst.RealTypeConstraint list) : double -> bool =
  match r.args.slim with
  | true  ->
    // scope cut (after round 3): with -slim, master's evaluation (double) as in 4.9.181.0
    isValidValueRanged cons
  | false ->
    let toFloat (v:double) = double (float32 v)
    // an Ada Float board converts the printed literal (value and bounds print alike, "E19") statically
    let toAdaFloat (v:double) =
        // (round 3) a non-finite value (PLUS-INFINITY in a constraint) is not converted (no literal text to parse)
        match Double.IsNaN v || Double.IsInfinity v with
        | true  -> v
        | false -> gnatStaticFloat (lm.lg.doubleValueToString v)
    let finite (v:double) = not (Double.IsNaN v || Double.IsInfinity v)
    let checks =
        lm.lg.initRealChecks r.args (o.getClass r.args) |> List.map (fun ck ->
            match ck with
            | RealCheckDouble               -> id, cons
            | RealCheckFloatValue           -> toFloat, cons
            | RealCheckFloatValueAndBounds  -> toAdaFloat, cons |> List.map (Asn1Fold.mapRangeConValues toAdaFloat))
    fun v -> checks |> List.forall (fun (stored, cs) -> let sv = stored v in finite sv && isValidValueRanged cs sv)

/// Cycle i268b (review b3 M1): whether every target stores a REAL value as a finite number (C -fpWordSize 4: 1.0E300 is
/// a float +inf). realValueAccepted rejects a non-finite stored value (right for a candidate the init chooses); a
/// DEFAULT stored as an infinity keeps master's verdict (defaultValueAccepted)
let realStoredIsFinite (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Real) (v:double) : bool =
    let finite (x:double) = not (Double.IsNaN x || Double.IsInfinity x)
    finite v &&
    lm.lg.initRealChecks r.args (o.getClass r.args) |> List.forall (fun ck ->
        match ck with
        | RealCheckDouble               -> true
        | RealCheckFloatValue           -> finite (double (float32 v))
        | RealCheckFloatValueAndBounds  -> finite (gnatStaticFloat (lm.lg.doubleValueToString v)))

/// Cycle i256: the first REAL interior candidate the target's validator accepts (realValueAccepted): the values the
/// constraints name (a single value under EXCEPT / ALL EXCEPT has no automatic test value), midpoints between
/// consecutive ones, value +/- 1, the next doubles and floats around each (an open bound), the limits of the stored
/// type; then the certain ones (above the largest value, below the smallest, the limits). The candidate's own text is
/// printed: the target rounds it as the evaluation did, so a value judged on its float is that float
let realInteriorValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Real) : double option =
    let checks = lm.lg.initRealChecks r.args (o.getClass r.args)
    let cache = realInteriorCache.GetValue(r, fun _ -> System.Collections.Concurrent.ConcurrentDictionary<_, _>(HashIdentity.Structural))
    cache.GetOrAdd((checks, o.AllCons), fun _ ->
        let storedAsFloat = checks |> List.exists (fun ck -> match ck with RealCheckDouble -> false | RealCheckFloatValue | RealCheckFloatValueAndBounds -> true)
        let lo, hi =
            match storedAsFloat with
            | true  -> double Single.MinValue, double Single.MaxValue
            | false -> Double.MinValue, Double.MaxValue
        let usable (v:double) = not (Double.IsNaN v || Double.IsInfinity v) && v >= lo && v <= hi
        let es = o.AllCons |> List.collect rangeConEndpoints |> List.filter usable |> List.distinct |> List.sort
        let mids = es |> List.pairwise |> List.map (fun (a, b) -> a / 2.0 + b / 2.0)
        let near = es |> List.collect (fun e -> [e + 1.0; e - 1.0])
        let next = es |> List.collect (fun e -> [Math.BitIncrement e; Math.BitDecrement e])
        let nextF = es |> List.collect (fun e -> [double (MathF.BitIncrement (float32 e)); double (MathF.BitDecrement (float32 e))])
        let certain =
            (match es with
             | []   -> []
             | _    -> [List.last es + 1.0; List.head es - 1.0]) @ [hi; lo]
        let accepted = realValueAccepted r lm o o.AllCons
        Seq.append (es @ mids @ near @ next @ nextF @ [lo; hi] |> List.filter usable |> List.distinct |> Seq.truncate interiorCandidatesMax)
                   (certain |> List.filter usable)
        |> Seq.tryFind accepted)

/// Cycle i231b (round 2): the value of a REAL's init functions: 0.0 when the constraints accept it, else the first
/// automatic test value, else 0.0.
/// Cycle i256: with InitValuesTheValidatorAccepts the first of master's value, 0.0 and the automatic test values that
/// the target's validator accepts (realValueAccepted), else the first accepted interior candidate (realInteriorValue);
/// none: master's value
let realInitValueOf (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Real) (autoValues:unit -> double list) : double =
    let master () =
        match isValidValueRanged o.AllCons 0.0 with
        | true  -> 0.0
        | false ->
            match autoValues () with
            | x :: _ -> x
            | []     -> 0.0
    // scope cut (after round 3, Codex r3 #1): with -slim the storage of an inline REAL field is not reliably the class
    // the model sees (an IEEE754-64 field on a Float board): master's candidates only
    match lm.lg.initValueModel, r.args.slim with
    | InitValuesAsMaster, _             -> master ()
    | InitValuesTheValidatorAccepts, true -> master ()
    | InitValuesTheValidatorAccepts, false ->
        let accepted = realValueAccepted r lm o o.AllCons
        // master's value first (chosen by the double evaluation): a value the target accepts keeps its text even when
        // the target also accepts 0.0 (an msp430 Float bound 1.0E-45 is 0.0)
        let m = master ()
        match seq { yield m; yield 0.0; yield! autoValues () } |> Seq.tryFind accepted with
        | Some v -> v
        | None   ->
            match realInteriorValue r lm o with
            | Some v -> v
            | None   -> master ()

let realInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real) : double =
    realInitValueOf r lm o (fun () -> EncodeDecodeTestCase.RealAutomaticTestCaseValues r t o)

let createIntegerInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) (typeDefinition:TypeDefinitionOrReference)  =
    let initInteger = lm.init.initInteger
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    // Use getLongTypedefNameBasedOnModule for proper module-aware naming
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let vl =
            match v.ActualValue with
            | IntegerValue iv   -> iv
            | _                 -> raise(BugErrorException "UnexpectedValue")
        // Compute sType based on the actual code generation module context
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        initInteger (lm.lg.getValue p.accessPath) (lm.lg.intValueToString vl o.intClass) p.accessPath.isOptional resVar sType

    let integerVals = EncodeDecodeTestCase.IntegerAutomaticTestCaseValues r t o

    let initValue = integerInitValueOf r lm o (fun () -> integerVals)
    let tasInitFunc (p:CodegenScope) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        // Compute sType based on the actual code generation module context
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        {InitFunctionResult.funcBody = initInteger (lm.lg.getValue p.accessPath) (lm.lg.intValueToString initValue o.intClass) p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables=[]}
    let constantInitExpression () = lm.lg.intValueToString initValue o.intClass


    let testCaseFuncs =
        integerVals |>
        List.map (fun vl ->
            let initTestCaseFunc (p:CodegenScope) =
                let resVar = (p.accessPath.asIdentifier lm.lg)
                // Compute sType based on the test code generation module context
                let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                {InitFunctionResult.funcBody = initInteger (lm.lg.getValueUnchecked p.accessPath PartialAccess) (lm.lg.intValueToString vl o.intClass) p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables=[]}
            // one value: the other values of the Equal tests (coverage step 14a) come from a toggle
            let variants = toggleVariants lm t (if integerVals.Length = 1 then [ToggleInteger] else [])
            {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = variants; emptied = None; emptiedAcn = None}        )

    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let createRealInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.Real) (typeDefinition:TypeDefinitionOrReference)  =
    let initReal sVal (v:double) = lm.init.initReal sVal (lm.lg.doubleValueToString v)
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let vl =
            match v.ActualValue with
            | RealValue iv   -> iv
            | _                 -> raise(BugErrorException "UnexpectedValue")
        initReal (lm.lg.getValue p.accessPath) vl p.accessPath.isOptional resVar sType

    let realVals = EncodeDecodeTestCase.RealAutomaticTestCaseValues r t o
    let testCaseFuncs =
        realVals |>
        List.map (fun vl ->
            let initTestCaseFunc (p:CodegenScope) =
                let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                let resVar = (p.accessPath.asIdentifier lm.lg)
                {InitFunctionResult.funcBody = initReal (lm.lg.getValue p.accessPath) vl p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables=[]}
            let variants = toggleVariants lm t (if realVals.Length = 1 then [ToggleReal] else [])
            {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = variants; emptied = None; emptiedAcn = None} )
    let initValue = realInitValueOf r lm o (fun () -> realVals)
    let tasInitFunc (p:CodegenScope)  =
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        let resVar = (p.accessPath.asIdentifier lm.lg)
        {InitFunctionResult.funcBody = initReal (lm.lg.getValue p.accessPath) initValue p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables=[]}

    let constantInitExpression () = lm.lg.doubleValueToString initValue
    let annots = lm.lg.funcDefAnnotations InitFunctionType
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] annots

let fragmentationCases seqOfCase maxSize =
    [
        seqOfCase (65535I + 1I)
        seqOfCase (min (65535I + 150I) maxSize)
        seqOfCase (49152I + 1I)
        seqOfCase (49152I + 150I)
        seqOfCase (32768I + 1I)
        seqOfCase (32768I + 150I)
        seqOfCase (16384I + 1I)
        seqOfCase (16384I + 150I)
    ]
/// Cycle i231a (q/issues.md Issues 231, 233, 234): the value of a primitive type's init functions. C initTas (without
/// -ig) and the constant expression (C -ig `<T>_constant`, Ada `<T>_Init`) print one value: the first candidate the
/// type's validator accepts, decided by Asn1Fold.evalSizableCon / evalStringCon / isValidValueGeneric, which follow the
/// validator's semantics constraint by constraint. They evaluate cons @ withcons: the type's own validator checks cons,
/// the WITH COMPONENT(S) check of a parent the withcons. The candidates start with today's value (initTas's), so a
/// valid value keeps its text. None: the language keeps master's values (ILangGeneric.initValueModel), or no candidate
/// is accepted (today's value is printed: an ALL EXCEPT or a union the candidates do not reach).
/// Cycle i268b: true while an init *decision* is evaluated (refInitChoice, the C child-call choice of
/// createSequenceInitFunc, seqInitPlan of the i246b unions): the i268b rules (seqOfInitCount, the CHOICE alternative and
/// OPTIONAL-component emptiness, the string class candidates) then answer as master did, so a decision that compared
/// master's values compares the same values and a master-valid printed value never moves (randomised oracle
/// fuzz268b: a reference whose root value the rules fixed switched from its own init to the root's). The printers run
/// without it: only the parts master printed invalid change.
let private i268bDecision = new System.Threading.ThreadLocal<bool>(fun () -> false)
let i268bAsMaster () = i268bDecision.Value
let asMasterDecision (f:unit -> 'a) : 'a =
    let saved = i268bDecision.Value
    i268bDecision.Value <- true
    try f ()
    finally i268bDecision.Value <- saved

let chooseInitValue (lm:LanguageMacros) (accepts:'a -> bool) (candidates:seq<'a>) : 'a option =
    match lm.lg.initValueModel with
    | InitValuesAsMaster            -> None
    | InitValuesTheValidatorAccepts -> candidates |> Seq.tryFind accepts

/// Cycle i231a: an init value candidate of an IA5String / NumericString
type StringInitValue =
    | StringInitMember of string                    // a value of a single-value constraint
    | StringInitFill of BigInteger * BigInteger     // character code, number of characters

/// Cycle i231a: an init value candidate of an OCTET STRING / BIT STRING
type SizeableInitValue<'v> =
    | SizeableInitMember of 'v                      // a value of a single-value constraint (bytes / bits)
    | SizeableInitZeros of BigInteger               // zero bytes / bits of this size

/// Cycle i231a: whether the validator of an IA5String / NumericString accepts an init value candidate (also the
/// component DEFAULT check of cycle i231b, defaultValueAccepted). A fill is evaluated without building it (a SIZE may
/// be large); a value with a NUL is never accepted (C reads the string up to the first NUL, Ada's getStringSize too:
/// the validators would see a shorter value).
let stringInitValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) : StringInitValue -> bool =
    let nTypedefMax = typedefMaxSize r t
    // a constraint's literal as the validator reads it (DAst.StringLiteralNul): None = equal to no value
    let validatorLiteral (lit:string) =
        match lm.lg.validatorStringLiteralNul, lit.IndexOf '\000' with
        | _, -1             -> Some lit
        | UpToFirstNul, i   -> Some (lit.Substring (0, i))
        | WholeLiteral, _   -> None
    let charsOf (lit:string) =
        match lm.lg.validatorStringLiteralNul, lit.IndexOf '\000' with
        | UpToFirstNul, i when i >= 0   -> lit.Substring (0, i)
        | _                             -> lit
    let accepts (v:StringInitValue) =
        match v with
        | StringInitMember sv ->
            BigInteger sv.Length <= nTypedefMax && not (sv.Contains '\000') &&
            o.AllCons |> List.forall (fun c ->
                Asn1Fold.evalStringConOf charsOf o.maxSize.uper (BigInteger sv.Length) (fun pred -> Seq.forall pred sv)
                    (fun lit -> validatorLiteral lit = Some sv) c)
        | StringInitFill (code, n) ->
            let ch = char (int code)
            n <= nTypedefMax && ch <> '\000' &&
            o.AllCons |> List.forall (fun c ->
                Asn1Fold.evalStringConOf charsOf o.maxSize.uper n (fun pred -> n = 0I || pred ch)
                    (fun lit ->
                        match validatorLiteral lit with
                        | Some l    -> BigInteger l.Length = n && l |> Seq.forall (fun x -> x = ch)
                        | None      -> false) c)
    accepts

/// Cycle i231a: whether the validator of an OCTET STRING accepts an init value candidate (also the component DEFAULT
/// check of cycle i231b). As the validator (DastValidate2.octetStringConstraint2ValidationCodeBlock): no SIZE check on
/// a fixed-size typedef without a length; size and equality without building the zero bytes (a fixed size may be
/// large).
let octetStringInitValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) : SizeableInitValue<byte list> -> bool =
    let bTypedefFixed = typedefIsFixedSize r t
    let nTypedefMax = typedefSizeableMaxSize r t
    let hasCount = (not bTypedefFixed) || lm.lg.FixedSizeSizableHasCount
    let sizeOf (v:SizeableInitValue<byte list>) =
        match v with
        | SizeableInitMember bytes  -> BigInteger bytes.Length
        | SizeableInitZeros n       -> n
    let equals (cv:Asn1AcnAst.OctetStringValue*_) (v:SizeableInitValue<byte list>) =
        let cBytes = fst cv |> List.map (fun (bl:ByteLoc) -> bl.Value)
        match v with
        | SizeableInitMember bytes  -> cBytes = bytes
        | SizeableInitZeros n       -> BigInteger cBytes.Length = n && cBytes |> List.forall (fun b -> b = 0uy)
    let accepts (v:SizeableInitValue<byte list>) =
        let n = sizeOf v
        n <= nTypedefMax && (not bTypedefFixed || n = nTypedefMax) &&
        o.AllCons |> List.forall (fun c -> Asn1Fold.evalSizableCon hasCount sizeOf equals c v)
    accepts

/// The size layout of BIT STRING values: the typedef shared with the base type, or the subtype's own when it has a
/// constructor without the length (ILangGeneric.bitStringSubtypeHasOwnConstructor, Python)
let bitStringInitLayout (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) =
    match lm.lg.bitStringSubtypeHasOwnConstructor with
    | true  -> o.isFixedSize, o.maxSize.uper
    | false -> typedefIsFixedSize r t, typedefSizeableMaxSize r t

/// Cycle i231a: whether the validator of a BIT STRING accepts an init value candidate (also the component DEFAULT check
/// of cycle i231b). As the validator (DastValidate2.bitStringConstraint2ValidationCodeBlock): no SIZE check on a
/// fixed-size typedef; size and equality without building the zero bits.
let bitStringInitValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) : SizeableInitValue<string> -> bool =
    let isFixedLayout, layoutMaxSize = bitStringInitLayout r lm t o
    let hasCount = not (typedefIsFixedSize r t)
    let sizeOf (v:SizeableInitValue<string>) =
        match v with
        | SizeableInitMember bits   -> BigInteger bits.Length
        | SizeableInitZeros n       -> n
    let equals (cv:Asn1AcnAst.BitStringValue*_) (v:SizeableInitValue<string>) =
        let cBits = (fst cv).Value
        match v with
        | SizeableInitMember bits   -> cBits = bits
        | SizeableInitZeros n       -> BigInteger cBits.Length = n && cBits |> Seq.forall (fun b -> b = '0')
    let accepts (v:SizeableInitValue<string>) =
        let n = sizeOf v
        n <= layoutMaxSize && (not isFixedLayout || n = layoutMaxSize) &&
        o.AllCons |> List.forall (fun c -> Asn1Fold.evalSizableCon hasCount sizeOf equals c v)
    accepts

/// Cycle i231a: whether the validator of an OBJECT IDENTIFIER / RELATIVE-OID accepts an init value candidate (also the
/// component DEFAULT check of cycle i231b). It checks the RTL rule (ObjectIdentifier_isValid / RelativeOID_isValid of
/// asn1crt.c and adaasn1rtl.adb; the stricter Ada bound on the second arc under arc 2) and the constraints: the largest
/// arc the target holds, and the largest second arc under arc 2 its validator accepts (C: the word size's
/// asn1SccUint; Ada: the board's Asn1UInt, Asn1UInt'Last - 80 for that second arc, as its encoder adds 80)
let objectIdInitValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.ObjectIdentifier) : BigInteger list -> bool =
    let nMaxArcs = r.args.objectIdentifierMaxLength
    let nMaxArc, nMaxSecondArcUnder2 = lm.lg.validatorOidArcLimits r.args
    let eqArcs (cv:Asn1AcnAst.ObjectIdentifierValue) (arcs:BigInteger list) =
        ((Asn1DefinedObjectIdentifierValue (fst cv, snd cv)).Values |> List.map fst) = arcs
    let accepts (arcs:BigInteger list) =
        let rtlValid =
            let n = BigInteger arcs.Length
            let fits = arcs |> List.forall (fun a -> a >= 0I && a <= nMaxArc)
            match o.relativeObjectId, arcs with
            | true, _                       -> fits && n > 0I && n <= nMaxArcs
            | false, a0 :: a1 :: _          ->
                fits && n <= nMaxArcs && a0 <= 2I &&
                (match a0 = 2I with
                 | true  -> a1 <= nMaxSecondArcUnder2
                 | false -> a1 <= 39I)
            | false, _                      -> false
        rtlValid && o.AllCons |> List.forall (fun c -> Asn1Fold.evalGenericCon c eqArcs arcs)
    accepts

/// The values of the single-value constraints of an IA5String / NumericString
let rec stringSingleValues (c:Asn1AcnAst.IA5StringConstraint) : string list =
    match c with
    | Asn1AcnAst.StrUnionConstraint (_, c1, c2, _)      -> stringSingleValues c1 @ stringSingleValues c2
    | Asn1AcnAst.StrIntersectionConstraint (_, c1, c2)  -> stringSingleValues c1 @ stringSingleValues c2
    | Asn1AcnAst.StrRootConstraint2 (_, c1, c2)         -> stringSingleValues c1 @ stringSingleValues c2
    | Asn1AcnAst.StrRootConstraint (_, c1)              -> stringSingleValues c1
    | Asn1AcnAst.StrExceptConstraint (_, c1, _)         -> stringSingleValues c1
    | Asn1AcnAst.StrAllExceptConstraint _               -> []
    | Asn1AcnAst.StrSingleValueConstraint (_, v)        -> [v]
    | Asn1AcnAst.StrSizeConstraint _                    -> []
    | Asn1AcnAst.AlphabetConstraint _                   -> []

/// Cycle i256: every string literal a constraint compares with (also under EXCEPT / ALL EXCEPT)
let rec stringConLiterals (c:Asn1AcnAst.IA5StringConstraint) : string list =
    match c with
    | Asn1AcnAst.StrUnionConstraint (_, c1, c2, _)      -> stringConLiterals c1 @ stringConLiterals c2
    | Asn1AcnAst.StrIntersectionConstraint (_, c1, c2)  -> stringConLiterals c1 @ stringConLiterals c2
    | Asn1AcnAst.StrRootConstraint2 (_, c1, c2)         -> stringConLiterals c1 @ stringConLiterals c2
    | Asn1AcnAst.StrRootConstraint (_, c1)              -> stringConLiterals c1
    | Asn1AcnAst.StrExceptConstraint (_, c1, c2)        -> stringConLiterals c1 @ stringConLiterals c2
    | Asn1AcnAst.StrAllExceptConstraint (_, c1)         -> stringConLiterals c1
    | Asn1AcnAst.StrSingleValueConstraint (_, v)        -> [v]
    | Asn1AcnAst.StrSizeConstraint _                    -> []
    | Asn1AcnAst.AlphabetConstraint _                   -> []

/// Cycle i256: the characters the FROM constraints of a string constraint name (also under EXCEPT / ALL EXCEPT)
let rec stringConAlphabetChars (c:Asn1AcnAst.IA5StringConstraint) : char list =
    let alphaChars (ac:Asn1AcnAst.CharTypeConstraint) =
        Asn1Fold.foldRangeTypeConstraint
            (fun _ e1 e2 _ s -> e1 @ e2, s) (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s)
            (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 @ e2, s)
            (fun _ (v:string) s -> Seq.toList v, s)
            (fun _ (a:char) (b:char) _ _ s -> [a; b], s)
            (fun _ (a:char) _ s -> [a], s)
            (fun _ (b:char) _ s -> [b], s)
            ac 0 |> fst
    match c with
    | Asn1AcnAst.StrUnionConstraint (_, c1, c2, _)      -> stringConAlphabetChars c1 @ stringConAlphabetChars c2
    | Asn1AcnAst.StrIntersectionConstraint (_, c1, c2)  -> stringConAlphabetChars c1 @ stringConAlphabetChars c2
    | Asn1AcnAst.StrRootConstraint2 (_, c1, c2)         -> stringConAlphabetChars c1 @ stringConAlphabetChars c2
    | Asn1AcnAst.StrRootConstraint (_, c1)              -> stringConAlphabetChars c1
    | Asn1AcnAst.StrExceptConstraint (_, c1, c2)        -> stringConAlphabetChars c1 @ stringConAlphabetChars c2
    | Asn1AcnAst.StrAllExceptConstraint (_, c1)         -> stringConAlphabetChars c1
    | Asn1AcnAst.StrSingleValueConstraint _             -> []
    | Asn1AcnAst.StrSizeConstraint _                    -> []
    | Asn1AcnAst.AlphabetConstraint (_, ac)             -> alphaChars ac

/// Cycle i256: the largest size of a two-character string init candidate (printed as a literal)
let deviationSizeMax = 1024I

// Cycle i231a: the init value of each primitive kind (chooseInitValue; None: the language keeps master's values, or no
// candidate is accepted). Cycle i231b (round 2): top-level, so that initValueAcceptedBy computes the same value as the
// init functions print.

/// IA5String / NumericString: today's (o.maxSize.uper characters, the first printable one) first, then the values of
/// single-value constraints, then the other sizes and printable characters
let stringInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) : StringInitValue option =
    let nTypedefMax = typedefMaxSize r t
    let arrAsciiCodes = o.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
    let printableCodes = arrAsciiCodes |> Array.filter (fun x -> x >= 32I && x <= 126I) |> Array.toList
    // today's sizes first, then the sizes the SIZE constraints name and their neighbours (interior sizes)
    let sizes =
        [o.maxSize.uper; o.maxSize.acn; o.minSize.uper; o.minSize.acn] @
            ((o.cons @ o.withcons) |> List.collect Asn1Fold.stringConSizes |> List.sort)
        |> List.distinct |> List.filter (fun n -> n >= 0I && n <= nTypedefMax)
    let accepts = stringInitValueAccepted r lm t o
    let candidates =
        seq {
            match printableCodes with
            | code :: _ -> yield StringInitFill (code, o.maxSize.uper)
            | []        -> ()
            yield! (o.cons @ o.withcons) |> List.collect stringSingleValues |> List.distinct |> List.map StringInitMember
            // a fill costs one evaluation per constraint whatever its size (no string is built)
            for code in printableCodes do
                for n in sizes do
                    yield StringInitFill (code, n)
            // cycle i256: a size whose every fill is excluded (FROM("AB") ^ ALL EXCEPT ("AA" | "BB"), ALL EXCEPT
            // (FROM("A") | FROM("B"))): values of two characters, one of them at one position (a^i b a^(n-1-i), the
            // last position first). The characters: those of the literals and FROM sets, then the first permitted
            // printable ones; the sizes: the fills' and the literals' (at most deviationSizeMax characters: the value
            // is printed as a literal); at most 256 values. (round 3) No new candidate holds "??": a C string literal
            // with a trigraph ("??/" = backslash) does not mean what it shows (master's own candidates are unchanged)
            let members = (o.cons @ o.withcons) |> List.collect stringConLiterals |> List.distinct
            let chars =
                (members |> List.collect Seq.toList) @ ((o.cons @ o.withcons) |> List.collect stringConAlphabetChars) @
                    (printableCodes |> List.truncate 4 |> List.map (fun c -> char (int c)))
                |> List.distinct |> List.filter (fun ch -> ch >= ' ' && ch <= '~' && Array.contains ch o.uperCharSet)
            yield!
                (sizes @ (members |> List.map (fun m -> BigInteger m.Length))) |> List.distinct
                |> List.filter (fun n -> n >= 2I && n <= nTypedefMax && n <= deviationSizeMax) |> List.map int
                |> Seq.collect (fun n ->
                    seq { for a in chars do
                            for b in chars do
                                if a <> b then
                                    for i in n - 1 .. -1 .. 0 ->
                                        System.String (a, i) + string b + System.String (a, n - 1 - i) })
                |> Seq.filter (fun v -> not (List.contains v members) && not (v.Contains "??"))
                |> Seq.truncate 256 |> Seq.map StringInitMember
            // cycle i256: the literals the automatic test values skip (under EXCEPT / ALL EXCEPT: ALL EXCEPT (ALL EXCEPT "ab"))
            let plain = (o.cons @ o.withcons) |> List.collect stringSingleValues
            yield! members |> List.filter (fun m -> not (List.contains m plain) && not (m.Contains "??")) |> List.map StringInitMember
            // cycle i268b (q/issues.md Issue 270): one value per (size, set S of character classes): the characters
            // grouped by their membership in every FROM atom (EmptyTypes.stringCharClasses, the classes of the i268a
            // emptiness predicate), one printable permitted character of each class of S, then the rest of the size
            // filled with one of them (each in turn, so that a value equal to an excluded literal has neighbours); the
            // class sets in the predicate's order (EmptyTypes.stringClassSubsets). The two-character mixes above are cut
            // at 256 values, which one character pair fills at a size > 256, and never hold three classes. Sizes: the
            // fills' and the literals' lengths and their neighbours, at most deviationSizeMax (printed as a literal); at
            // most 1024 values, none with "??" (trigraph)
            let printable (ch:char) = ch >= ' ' && ch <= '~' && Array.contains ch o.uperCharSet
            match i268bAsMaster () with
            | true  -> ()
            | false ->
            let classReps =
                EmptyTypes.stringCharClasses (o.cons @ o.withcons) |> List.map (fun cl ->
                    let pc = cl |> List.filter printable
                    match pc |> List.filter (fun ch -> ch <> '?') with
                    | ch :: _   -> Some ch
                    | []        -> List.tryHead pc)
            match classReps.Length <= 10 with
            | false -> ()
            | true  ->
                let classSizes =
                    (sizes @ (members |> List.collect (fun m -> let l = BigInteger m.Length in [l - 1I; l; l + 1I]))) |> List.distinct
                    |> List.filter (fun n -> n >= 1I && n <= nTypedefMax && n <= deviationSizeMax) |> List.map int
                yield!
                    classSizes |> Seq.collect (fun n ->
                        EmptyTypes.stringClassSubsets classReps.Length |> Seq.collect (fun s ->
                            let reps = s |> Set.toList |> List.map (fun i -> classReps.[i])
                            match s.Count <= n && reps |> List.forall Option.isSome with
                            | false -> Seq.empty
                            | true  ->
                                let reps = reps |> List.choose id
                                let head = System.String (List.toArray reps)
                                reps |> Seq.map (fun f -> head + System.String (f, n - reps.Length))))
                    |> Seq.filter (fun v -> not (v.Contains "??"))
                    |> Seq.distinct |> Seq.truncate 1024 |> Seq.map StringInitMember
        }
    chooseInitValue lm accepts candidates

/// OCTET STRING: today's (initTas: the first value of a value set, else zero bytes of the minimum size) first, then the
/// other values of the value sets, then zero bytes of the other sizes
let octetStringInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) : SizeableInitValue<byte list> option =
    let bTypedefFixed = typedefIsFixedSize r t
    let nTypedefMax = typedefSizeableMaxSize r t
    let members =
        o.AllCons |> List.map DastFold.getValueFromSizeableConstraint |> List.collect id
        |> List.map (fun (v,_) -> v |> List.map (fun (bl:ByteLoc) -> bl.Value)) |> List.distinct
    let sizes =
        match bTypedefFixed with
        | true  -> [nTypedefMax]
        | false ->
            // today's sizes first, then the sizes the SIZE constraints name and their neighbours (interior sizes)
            [o.minSize.uper; o.minSize.acn; o.maxSize.uper; o.maxSize.acn] @
                ((o.cons @ o.withcons) |> List.collect Asn1Fold.sizableConSizes |> List.sort)
            |> List.distinct
    let accepts = octetStringInitValueAccepted r lm t o
    // cycle i256: a value of a member's size that equals no member: one nonzero byte b = 1 .. 255 at position 0, then
    // at position 1, ... (k + 1 such values for the k members of the size, so one is no member). The zero bytes of
    // a size differ from such a value only where a member of that size is compared (ALL EXCEPT '00'H), so these
    // sizes suffice; printed only when chosen (a literal's length)
    let fresh =
        members |> List.map List.length |> List.distinct
        |> List.filter (fun n -> n >= 1 && BigInteger n <= nTypedefMax && (not bTypedefFixed || BigInteger n = nTypedefMax))
        |> Seq.collect (fun n ->
            let k = members |> List.filter (fun m -> m.Length = n) |> List.length
            seq { for p in 0 .. n - 1 do
                    for b in 1 .. 255 ->
                        SizeableInitMember (List.replicate p 0uy @ [byte b] @ List.replicate (n - 1 - p) 0uy) }
            |> Seq.truncate (k + 1))
    chooseInitValue lm accepts (Seq.concat [members |> List.map SizeableInitMember |> List.toSeq; sizes |> Seq.filter (fun n -> n >= 0I && n <= nTypedefMax) |> Seq.map SizeableInitZeros; fresh])

/// BIT STRING: as OCTET STRING (bits of the layout of the typedef)
let bitStringInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) : SizeableInitValue<string> option =
    let isFixedLayout, layoutMaxSize = bitStringInitLayout r lm t o
    let members =
        o.AllCons |> List.map DastFold.getValueFromSizeableConstraint |> List.collect id
        |> List.map (fun (v,_) -> v.Value) |> List.distinct
    let sizes =
        match isFixedLayout with
        | true  -> [layoutMaxSize]
        | false ->
            // today's sizes first, then the sizes the SIZE constraints name and their neighbours (interior sizes)
            [o.minSize.uper; o.minSize.acn; o.maxSize.uper; o.maxSize.acn] @
                ((o.cons @ o.withcons) |> List.collect Asn1Fold.sizableConSizes |> List.sort)
            |> List.distinct
    let accepts = bitStringInitValueAccepted r lm t o
    // cycle i256: as OCTET STRING, values of a member's size that equal no member: the binary numbers 1, 2, ... in the
    // first bits, then zeros
    let fresh =
        members |> List.map String.length |> List.distinct
        |> List.filter (fun n -> n >= 1 && BigInteger n <= layoutMaxSize && (not isFixedLayout || BigInteger n = layoutMaxSize))
        |> Seq.collect (fun n ->
            let k = members |> List.filter (fun m -> m.Length = n) |> List.length
            let w = min n (int (System.Math.Ceiling (System.Math.Log2 (double (k + 2)))))
            seq { for j in 1 .. min (k + 1) ((1 <<< w) - 1) ->
                    SizeableInitMember ((System.Convert.ToString (j, 2)).PadLeft (w, '0') + System.String ('0', n - w)) })
    chooseInitValue lm accepts (Seq.concat [members |> List.map SizeableInitMember |> List.toSeq; sizes |> Seq.filter (fun n -> n >= 0I && n <= layoutMaxSize) |> Seq.map SizeableInitZeros; fresh])

/// BOOLEAN: FALSE, else TRUE (initTas of master)
let booleanInitValue (lm:LanguageMacros) (o:Asn1AcnAst.Boolean) : bool option =
    chooseInitValue lm (isValidValueGeneric o.AllCons (=)) [false; true]

/// ENUMERATED: the first item the validator accepts (= the first automatic test value, which initTas of master took)
let enumeratedInitValue (lm:LanguageMacros) (o:Asn1AcnAst.Enumerated) : Asn1AcnAst.NamedItem option =
    chooseInitValue lm (fun (vl:Asn1AcnAst.NamedItem) -> isValidValueGeneric o.AllCons (fun a (b:Asn1AcnAst.NamedItem) -> a = b.Name.Value) vl) o.items

/// OBJECT IDENTIFIER / RELATIVE-OID: the first automatic test value ({0 1} without constraints) that the validator
/// accepts (objectIdInitValueAccepted)
let objectIdInitValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) : BigInteger list option =
    let autos = (EncodeDecodeTestCase.ObjectIdentifierAutomaticTestCaseValues r t o) @ [[0I; 1I]]
    // cycle i256: every value a constraint compares with (also under EXCEPT / ALL EXCEPT, which the automatic test
    // values skip)
    let literals =
        o.AllCons |> List.collect (fun c ->
            Asn1Fold.foldGenericConstraint
                (fun _ e1 e2 _ s -> e1 @ e2, s) (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s)
                (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 @ e2, s)
                (fun _ (v:Asn1AcnAst.ObjectIdentifierValue) s -> [(Asn1DefinedObjectIdentifierValue (fst v, snd v)).Values |> List.map fst], s)
                c 0 |> fst)
        |> List.filter (fun l -> not (List.contains l autos))
    let autos = autos @ literals
    // cycle i256: values that equal no member (ALL EXCEPT, EXCEPT of every automatic test value): each member with its
    // last arc + 1 and with one more arc, then a few short values
    let fresh =
        (autos |> List.collect (fun arcs ->
            match List.rev arcs with
            | last :: rest -> [List.rev ((last + 1I) :: rest); arcs @ [1I]]
            | []           -> []))
        @ [[0I; 2I]; [1I; 0I]; [1I; 1I]; [2I; 0I]; [2I; 1I]; [0I; 1I; 1I]]
    chooseInitValue lm (objectIdInitValueAccepted r lm o) (Seq.append autos fresh)

let createIA5StringInitFunc (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.StringType   ) (typeDefinition:TypeDefinitionOrReference)  =
    let initIA5String           = lm.init.initIA5String
    let initTestCaseIA5String   = lm.init.initTestCaseIA5String
    let strTypeDef = lm.lg.getStrTypeDefinition o.typeDef


    let initWithValue (p:CodegenScope) vl =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let tlLit = DAstVariables.convertStringValue2TargetLangStringLiteral lm (int (typedefMaxSize r t)) vl
        let tlLit = lm.lg.wrapIA5StringValue (lm.lg.definitionOrRef t.typeDefinitionOrReference) (ToC t.id.ModName) tlLit
        initIA5String (lm.lg.getValue p.accessPath) tlLit p.accessPath.isOptional resVar

    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        match v.ActualValue with
        | StringValue iv   -> initWithValue p iv
        | _                 -> raise(BugErrorException "UnexpectedValue")

    // The values of single-value constraints (Word ::= IA5String ("it""s" | "a\b")): the generated test values
    // ("ABC...") would violate them, so the automatic tests take these values (those within the size and alphabet).
    let singleValues = stringSingleValues
    let constraintValues =
        (o.cons @ o.withcons)
        |> List.collect singleValues
        |> List.distinct
        |> List.filter (fun v ->
            BigInteger v.Length >= o.minSize.uper && BigInteger v.Length <= o.maxSize.uper &&
            v |> Seq.forall (fun ch -> Array.contains ch o.uperCharSet))
    // The other test values (initTestCaseIA5String) run through the characters of the encoding, or 'A' .. 'Z' when it has all; a FROM
    // that does not show in the encoding (in WITH COMPONENT(S), a union, with extension additions) can exclude some of them: then the
    // test values are strings of one allowed character.
    let constraintValues =
        let accepted (n:BigInteger) (chars:char array) =
            o.AllCons |> List.forall (Asn1Fold.evalStringConOf id o.maxSize.uper n (fun pred -> Array.forall pred chars) (fun _ -> false))
        let used = (match o.uperCharSet.Length < 128 with true -> o.uperCharSet | false -> [|'A' .. 'Z'|]) |> Array.truncate (int (min o.maxSize.uper 128I))
        let ofOneChar (n:BigInteger) =
            Array.append used o.uperCharSet |> Array.tryFind (fun ch -> ch >= ' ' && ch <= '~' && accepted n [|ch|]) |> Option.map (fun ch -> String (ch, int n))
        let sizes = [o.minSize.uper; min o.maxSize.uper (o.minSize.uper + 100I)] |> List.distinct
        match constraintValues with
        | [] when not (accepted o.maxSize.uper used) && sizes |> List.forall (fun n -> (ofOneChar n).IsSome) -> sizes |> List.choose ofOneChar
        | _     -> constraintValues

    //let ii = t.id.SequenceOfLevel + 1
    //let i = sprintf "i%d" ii
    let bAlpha = o.uperCharSet.Length < 128
    let arrAsciiCodes = o.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
    let firstPrintableAsciiCode =
        arrAsciiCodes
        |> Array.tryFind(fun x -> x >= 32I && x <= 126I)
    let sFirstNonNullChar =
        match firstPrintableAsciiCode with
        | Some c  -> lm.lg.charLiteral (char (int c))
        | None    -> lm.lg.charLiteral '\000'
    let valueCase (v:string) =
        let initTestCaseFunc (p:CodegenScope) =
            let resVar = (p.accessPath.asIdentifier lm.lg)
            {InitFunctionResult.funcBody = initWithValue p ([CStringValue v], emptyLocation); resultVar = resVar; localVariables = []}
        {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue (BigInteger v.Length))]; variants = []; emptied = None; emptiedAcn = None}
    let testCaseFuncs =
      match constraintValues with
      | _ :: _ -> constraintValues |> List.map valueCase
      | []     ->
        let seqOfCase (nSize:BigInteger)  =
            let initTestCaseFunc (p:CodegenScope) =
                let ii = p.accessPath.SequenceOfLevel + 1
                let i = sprintf "i%d" ii
                let resVar = (p.accessPath.asIdentifier lm.lg)
                let td = strTypeDef.longTypedefName2 (lm.lg.hasModules) (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
                let funcBody = initTestCaseIA5String (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) (nSize) ((typedefMaxSize r t)+1I) i td bAlpha arrAsciiCodes (BigInteger arrAsciiCodes.Length) false resVar sFirstNonNullChar
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=[SequenceOfIndex (ii, None)]}
            // a fixed size gives one value: the Equal tests (coverage step 14a) change its first character
            let variants = toggleVariants lm t (if o.minSize.uper = o.maxSize.uper && nSize >= 1I then [ToggleFirstChar] else [])
            // coverage cycle 15v (W): a witness of this string node in the value (no change), lifted like every
            // variant, so a test can write the node's own constraint violation at a path the value holds (through
            // CHOICE alternatives, OPTIONAL children, SEQUENCE OF element 0 and references with several sites)
            let witness = {AtcVariant.nodeId = t.id; what = ":"; replaces = None; usedBy = EqualityOnly; change = Witness; nodeScope = id
                           applyFnc = fun p -> {InitFunctionResult.funcBody = ""; resultVar = p.accessPath.asIdentifier lm.lg; localVariables = []}}
            {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue nSize)]; variants = variants @ [witness]; emptied = None; emptiedAcn = None}
        seq {
            match o.minSize.uper = o.maxSize.uper with
            | true  -> yield seqOfCase o.minSize.uper
            | false ->
                yield seqOfCase o.minSize.uper
                yield seqOfCase o.maxSize.uper
                match o.maxSize.uper > 65536I with  //fragmentation cases
                | true ->
                      yield! fragmentationCases seqOfCase o.maxSize.uper
                | false -> ()
        } |> Seq.toList
    // nSize characters sInitChar (the initTas of master: o.maxSize.uper characters, the first printable one)
    let fill (nSize:BigInteger) (sInitChar:string) (p:CodegenScope) =
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let td = strTypeDef.longTypedefName2 (lm.lg.hasModules) (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let funcBody = initTestCaseIA5String (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) nSize ((typedefMaxSize r t)+1I) i td bAlpha arrAsciiCodes (BigInteger arrAsciiCodes.Length) true resVar sInitChar
        let lvars = lm.lg.init.zeroIA5String_localVars ii
        let resVar = (p.accessPath.asIdentifier lm.lg)
        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=lvars}
    let tdName = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
    // cycle i231a: one init value (stringInitValue)
    let nTypedefMax = typedefMaxSize r t
    let initValue = stringInitValue r lm t o
    // a value: the literal and one NUL, then the rest of the array (C: the literal; Ada: one aggregate, not one NUL
    // per character, which cost time and memory in proportion to the typedef's size)
    let memberLiteral (sv:string) =
        let tlLit = DAstVariables.convertStringValue2TargetLangStringLiteral lm sv.Length ([CStringValue sv], emptyLocation)
        let tlLit = lm.lg.padStringConstant tlLit sv.Length (int nTypedefMax)
        lm.lg.wrapIA5StringValue (lm.lg.definitionOrRef t.typeDefinitionOrReference) (ToC t.id.ModName) tlLit
    let tasInitFunc (p:CodegenScope) =
        match initValue with
        | None                              -> fill o.maxSize.uper sFirstNonNullChar p
        | Some (StringInitFill (code, n))   -> fill n (lm.lg.charLiteral (char (int code))) p
        | Some (StringInitMember sv)        ->
            let resVar = p.accessPath.asIdentifier lm.lg
            {InitFunctionResult.funcBody = initIA5String (lm.lg.getValue p.accessPath) (memberLiteral sv) p.accessPath.isOptional resVar; resultVar = resVar; localVariables = []}
    let constantInitExpression () =
        match initValue with
        | _ when not (lm.lg.printsInitConstants r.args) -> ""
        | None                              ->
            let initStr = lm.lg.initializeString firstPrintableAsciiCode (int nTypedefMax)
            lm.lg.wrapIA5StringConstantInit tdName initStr
        | Some (StringInitFill (code, n))   ->
            lm.lg.wrapIA5StringConstantInit tdName (lm.lg.initializeStringOfLength code (int n) (int nTypedefMax))
        | Some (StringInitMember sv)        -> memberLiteral sv
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let createOctetStringInitFunc (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.OctetString ) (typeDefinition:TypeDefinitionOrReference) (isValidFunction:IsValidFunction option) =
    let initFixSizeBitOrOctString_bytei = lm.init.initFixSizeBitOrOctString_bytei
    let initFixSizeBitOrOctString       = lm.init.initFixSizeBitOrOctString
    let initFixVarSizeBitOrOctString    = lm.init.initFixVarSizeBitOrOctString
    let initTestCaseOctetString         = lm.init.initTestCaseOctetString

    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let bytes =
            match v.ActualValue with
            | OctetStringValue iv -> iv
            | BitStringValue iv   -> bitStringValueToByteArray (StringLoc.ByValue iv) |> Seq.toList
            | _                 -> raise(BugErrorException "UnexpectedValue")
        let arrsBytes = bytes |> List.mapi(fun i b -> initFixSizeBitOrOctString_bytei (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) ((i + lm.lg.ArrayStartIndex).ToString()) (sprintf "%x" b))
        match typedefIsFixedSize r t with
        | true  -> initFixSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) arrsBytes
        | false -> initFixVarSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger arrsBytes.Length) arrsBytes
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let tdName = lm.lg.getLongTypedefName typeDefinition
    // cycle i231a: one init value (octetStringInitValue)
    let bTypedefFixed = typedefIsFixedSize r t
    let nTypedefMax = typedefSizeableMaxSize r t
    let initValue = octetStringInitValue r lm t o
    let constantInitExpression () =
        match initValue, bTypedefFixed with
        | Some (SizeableInitMember bytes), _    -> lm.init.initOctetStringValueExpr tdName bTypedefFixed bytes (BigInteger bytes.Length) (BigInteger bytes.Length = nTypedefMax)
        | Some (SizeableInitZeros n), false     -> lm.init.initVarSizeOctetString tdName n nTypedefMax
        | Some (SizeableInitZeros _), true
        | None, true                            -> lm.init.initFixSizeOctetString tdName o.maxSize.uper (o.maxSize.uper = 0I)
        | None, false                           -> lm.init.initVarSizeOctetString tdName o.minSize.uper (typedefSizeableMaxSize r t)

    // zero bytes, the length (when the typedef has one) nMin (master's initTas: o.minSize.uper)
    let octetZeros (nMin:BigInteger) (p:CodegenScope) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let isFixedSize = typedefIsFixedSize r t
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let tdNameForTestCase = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        let funcBody = initTestCaseOctetString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) tdNameForTestCase o.maxSize.uper i (isFixedSize) true nMin (o.maxSize.uper = 0I) resVar
        let lvars = lm.lg.init.zeroOctetString_localVars ii
        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=lvars}

    let anonyms =
        o.AllCons |>
        List.map DastFold.getValueFromSizeableConstraint |>
        List.collect id |>
        List.map(fun (v,_) -> DAstVariables.printOctetStringValueAsCompoundLiteral lm "" o (v|>List.map(fun bl -> bl.Value)))

    let testCaseFuncs, tasInitFunc =
        match anonyms with
        | []  ->
            //let ii = t.id.SequenceOfLevel + 1
            //let i = sprintf "i%d" ii
            let seqOfCase (nSize:BigInteger) =
                let initTestCaseFunc (p:CodegenScope) =
                    let ii = p.accessPath.SequenceOfLevel + 1
                    let i = sprintf "i%d" ii
                    let resVar = (p.accessPath.asIdentifier lm.lg)
                    let tdNameForTestCase = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                    let funcBody = initTestCaseOctetString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) tdNameForTestCase nSize i (typedefIsFixedSize r t) false o.minSize.uper (nSize = 0I) resVar
                    {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=[SequenceOfIndex (ii, None)]}
                // the same length with other content: the content compare of Equal (coverage step 14a)
                let variants = toggleVariants lm t (if nSize >= 1I then [ToggleByte 0I] else [])
                {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue nSize)]; variants = variants; emptied = None; emptiedAcn = None}
            let testCaseFuncs =
                seq {
                    match o.minSize.acn = o.maxSize.acn with
                    | true  -> yield seqOfCase o.minSize.acn
                    | false ->
                        yield seqOfCase o.minSize.acn
                        yield seqOfCase o.maxSize.acn
                        match o.maxSize.acn > 65536I with  //fragmentation cases
                        | true ->
                              yield! fragmentationCases seqOfCase o.maxSize.acn
                        | false -> ()
                } |> Seq.toList
            testCaseFuncs, octetZeros o.minSize.uper
        | _ ->
            let ret =
                anonyms |>
                List.map(fun (compLit) ->
                    let initTestCaseFunc (p:CodegenScope) =
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let lhs = lm.lg.getInitAssignmentLhs p
                        let ret = sprintf "%s%s%s;" lhs lm.lg.AssignOperator compLit
                        {InitFunctionResult.funcBody = ret; resultVar = resVar; localVariables=[]}
                    {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None})
            ret, ret.Head.initTestCaseFunc

    // cycle i231a: the chosen init value; a value is printed with the typedef's layout (a fixed-size subtype of a
    // variable-size type keeps nCount / Length)
    let tasInitFunc =
        match initValue with
        | None                              -> tasInitFunc
        | Some (SizeableInitZeros n)        -> octetZeros n
        | Some (SizeableInitMember bytes)   ->
            fun (p:CodegenScope) ->
                let compLit = DAstVariables.printOctetStringValueAsCompoundLiteralWithLayout lm "" o bTypedefFixed bytes
                {InitFunctionResult.funcBody = sprintf "%s%s%s;" (lm.lg.getInitAssignmentLhs p) lm.lg.AssignOperator compLit; resultVar = p.accessPath.asIdentifier lm.lg; localVariables=[]}

    let maxArrLength =
        match t.Kind with
        | Asn1AcnAst.OctetString oS -> oS.maxSize.ToString()
        | _ -> "0"

    createInitFunctionCommon r lm t typeDefinition  funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let createNullTypeInitFunc (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.NullType) (typeDefinition:TypeDefinitionOrReference)  =
    let initNull = lm.init.initNull
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcBody (p:CodegenScope) v =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        initNull (lm.lg.getValue p.accessPath) p.accessPath.isOptional resVar sType
    let constantInitExpression () = 
        lm.lg.nullTypeInitExpression
    let testCaseFuncs: AutomaticTestCase list =
        [{AutomaticTestCase.initTestCaseFunc =
            (fun p ->
                let resVar = (p.accessPath.asIdentifier lm.lg)
                let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                {InitFunctionResult.funcBody = initNull (lm.lg.getValueUnchecked p.accessPath PartialAccess) p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables=[]});
          testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None}]
    createInitFunctionCommon r lm t typeDefinition funcBody testCaseFuncs.Head.initTestCaseFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let createBitStringInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.BitString   ) (typeDefinition:TypeDefinitionOrReference) (isValidFunction:IsValidFunction option)=
    let initFixSizeBitOrOctString_bytei = lm.init.initFixSizeBitOrOctString_bytei
    let initFixSizeBitOrOctString       = lm.init.initFixSizeBitOrOctString
    let initFixVarSizeBitOrOctString    = lm.init.initFixVarSizeBitOrOctString
    let initTestCaseBitString           = lm.init.initTestCaseBitString
    //size layout of the values: the typedef shared with the base type, or the subtype's own when it
    //has a constructor without the length (ILangGeneric.bitStringSubtypeHasOwnConstructor, Python)
    let isFixedLayout, layoutMaxSize = bitStringInitLayout r lm t o
    // the statements that set a value (initByAsn1Value: a component's DEFAULT in C initTas and in the uPER / ACN / XER
    // decoders of an absent component, a SEQUENCE / CHOICE / SEQUENCE OF value)
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        match lm.lg.initValueModel with
        | InitValuesAsMaster ->
            let bytes =
                match v.ActualValue with
                | BitStringValue iv     -> bitStringValueToByteArray (StringLoc.ByValue iv) |> Seq.toList
                | OctetStringValue iv   -> iv
                | IntegerValue _ | RealValue _ | StringValue _ | TimeValue _ | BooleanValue _ | EnumValue _ | SeqOfValue _ | SeqValue _ | ChValue _ | NullValue _ | RefValue _ | ObjOrRelObjIdValue _ -> raise(BugErrorException "UnexpectedValue")
            let arrsBytes = bytes |> List.mapi(fun i b -> initFixSizeBitOrOctString_bytei (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) ((i + lm.lg.ArrayStartIndex).ToString()) (sprintf "%x" b))
            match o.minSize.uper = o.maxSize.uper with
            | true  -> initFixSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) arrsBytes
            | false -> initFixVarSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger arrsBytes.Length) arrsBytes
        | InitValuesTheValidatorAccepts ->
            // cycle i268b (q/issues.md Issue 249): the count in bits (master printed the number of bytes), the elements
            // of the typedef (lm.lg.bitStringValueToByteArray: C bytes, Ada one element per bit) and the length only
            // when the typedef has one (bitStringInitLayout, as the constant and initTas); a value given in hex has 8
            // bits per byte
            let bits =
                match v.ActualValue with
                | BitStringValue iv     -> iv
                | OctetStringValue iv   -> iv |> List.map (fun (b:byte) -> System.Convert.ToString(b, 2).PadLeft(8, '0')) |> String.concat ""
                | IntegerValue _ | RealValue _ | StringValue _ | TimeValue _ | BooleanValue _ | EnumValue _ | SeqOfValue _ | SeqValue _ | ChValue _ | NullValue _ | RefValue _ | ObjOrRelObjIdValue _ -> raise(BugErrorException "UnexpectedValue")
            let arrsElems =
                lm.lg.bitStringValueToByteArray bits |> Seq.toList |>
                List.mapi(fun i b -> initFixSizeBitOrOctString_bytei (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) ((i + lm.lg.ArrayStartIndex).ToString()) (sprintf "%x" b))
            match isFixedLayout with
            | true  -> initFixSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) arrsElems
            | false -> initFixVarSizeBitOrOctString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger bits.Length) arrsElems

    let anonyms =
        o.AllCons |>
        List.map DastFold.getValueFromSizeableConstraint |>
        List.collect id |>
        List.map(fun (v,_) -> DAstVariables.printBitStringValueAsCompoundLiteral lm "" o v.Value)

    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let tdName = lm.lg.getLongTypedefName typeDefinition

    // zero bits, the length (when the layout has one) nMin (master's initTas: o.minSize.uper)
    let bitZeros (nMin:BigInteger) (p:CodegenScope) =
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let nSize = o.maxSize.uper
        let nSizeCeiled =  if nSize % 8I = 0I then nSize else (nSize + (8I - nSize % 8I))
        let isFixedSize = isFixedLayout

        let tdNameForTestCase = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        let funcBody = initTestCaseBitString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) tdNameForTestCase nSize (nSizeCeiled) i (isFixedSize) true nMin (nSize = 0I) p.accessPath.isOptional resVar
        let lvars = lm.lg.init.zeroBitString_localVars ii
        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=lvars}

    // cycle i231a: one init value (bitStringInitValue), as for OCTET STRING (bits of the layout of the typedef)
    let initValue = bitStringInitValue r lm t o

    let testCaseFuncs, tasInitFunc =
        match anonyms with
        | []  ->
            //let ii = t.id.SequenceOfLevel + 1
            //let i = sprintf "i%d" ii
            let seqOfCase (nSize:BigInteger) =
                let initTestCaseFunc (p:CodegenScope) =
                    let ii = p.accessPath.SequenceOfLevel + 1
                    let i = sprintf "i%d" ii
                    let resVar = (p.accessPath.asIdentifier lm.lg)
                    let nSizeCeiled =  if nSize % 8I = 0I then nSize else (nSize + (8I - nSize % 8I))
                    let tdNameForTestCase = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                    let funcBody = initTestCaseBitString (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) tdNameForTestCase nSize (nSizeCeiled) i (isFixedLayout) false o.minSize.uper (nSize = 0I) p.accessPath.isOptional resVar
                    {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables=[SequenceOfIndex (ii, None)]}
                // the same length with other content (coverage step 14a): a bit of the whole bytes and the last bit
                // (the trailing bits are compared apart)
                let toggles = (if nSize >= 8I then [ToggleByte 0I] else []) @ (if nSize % 8I > 0I then [ToggleBit (nSize - 1I)] else [])
                {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue nSize)]; variants = toggleVariants lm t toggles; emptied = None; emptiedAcn = None}

            let testCaseFuncs =
                seq {
                    match o.minSize.acn = o.maxSize.acn with
                    | true  -> yield seqOfCase o.minSize.acn
                    | false ->
                        yield seqOfCase o.minSize.acn
                        yield seqOfCase o.maxSize.acn
                        match o.maxSize.acn > 65536I with  //fragmentation cases
                        | true ->
                              yield! fragmentationCases seqOfCase o.maxSize.acn
                        | false -> ()
                } |> Seq.toList
            testCaseFuncs, bitZeros o.minSize.uper
        | _ ->
            let ret =
                anonyms |>
                List.map(fun compLit ->
                    let retFunc (p:CodegenScope) =
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let lhs = lm.lg.getInitAssignmentLhs p
                        let ret = sprintf "%s%s%s;" lhs lm.lg.AssignOperator compLit
                        {InitFunctionResult.funcBody = ret; resultVar = resVar; localVariables=[]}
                    {AutomaticTestCase.initTestCaseFunc = retFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None})
            ret, ret.Head.initTestCaseFunc

    let user_aux_functions =
        let funcName            = lm.lg.getFuncNameGeneric2 typeDefinition
        let p = lm.lg.getParamType t CommonTypes.Codec.Decode
        let varName = p.accessPath.rootId
        let sStar = lm.lg.getStar p.accessPath
        let typeDefName = (lm.lg.getLongTypedefName typeDefinition)
        o.namedBitList |>
        List.choose(fun z ->
            match funcName with
            | Some _ when z.resolvedValue >= o.maxSize.uper ->
                // the position is not in the array of the type (Issue 586)
                let sComment = lm.lg.createSingleLineComment (sprintf " named bit %s (%A) is outside the SIZE of the type: no value has it, so it has no functions " z.Name.Value z.resolvedValue)
                Some (sComment, sComment)
            | Some funcName ->
                let nZeroBasedByteIndex = z.resolvedValue / 8I;
                let bitMask = 1 <<< (7 - ((int z.resolvedValue) % 8))
                let sf_body = lm.init.initBitStringAtPos varName sStar funcName typeDefName (ToC z.Name.Value) nZeroBasedByteIndex (bitMask.ToString("X")) z.resolvedValue
                let sf_if = lm.init.initBitStringAtPos_def varName sStar funcName typeDefName (ToC z.Name.Value)
                Some (sf_if, sf_body)
            | None -> None
        )

    let tasInitFunc =
        match initValue with
        | None                              -> tasInitFunc
        | Some (SizeableInitZeros n)        -> bitZeros n
        | Some (SizeableInitMember bits)    ->
            fun (p:CodegenScope) ->
                let compLit = DAstVariables.printBitStringValueAsCompoundLiteralWithLayout lm "" o isFixedLayout bits
                {InitFunctionResult.funcBody = sprintf "%s%s%s;" (lm.lg.getInitAssignmentLhs p) lm.lg.AssignOperator compLit; resultVar = p.accessPath.asIdentifier lm.lg; localVariables=[]}
    let constantInitExpression () =
        let nMaxOctets = (layoutMaxSize + 7I) / 8I
        match initValue, isFixedLayout with
        | Some (SizeableInitMember bits), _     ->
            let bytes = lm.lg.bitStringValueToByteArray bits |> Seq.toList
            let arrsBits = bits.ToCharArray() |> Seq.map string |> Seq.toList
            let bFills =
                match CommonTypes.bitStringAlignment with
                | true  -> BigInteger bytes.Length = nMaxOctets
                | false -> BigInteger bits.Length = layoutMaxSize
            lm.init.initBitStringValueExpr tdName isFixedLayout arrsBits (BigInteger bits.Length) bytes bFills
        | Some (SizeableInitZeros n), false     -> lm.init.initVarSizeBitString tdName n layoutMaxSize nMaxOctets
        | Some (SizeableInitZeros _), true
        | None, true                            -> lm.init.initFixSizeBitString tdName o.maxSize.uper (BigInteger o.MaxOctets)
        | None, false                           -> lm.init.initVarSizeBitString tdName o.minSize.uper layoutMaxSize ((layoutMaxSize + 7I) / 8I)
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] user_aux_functions []

let createBooleanInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.Boolean) (typeDefinition:TypeDefinitionOrReference)  =
    let initBoolean = lm.init.initBoolean
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let vl =
            match v.ActualValue with
            | BooleanValue iv   -> iv
            | _                 -> raise(BugErrorException "UnexpectedValue")
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        initBoolean (lm.lg.getValue p.accessPath) vl p.accessPath.isOptional resVar sType

    let initTestCaseFunc (vl: bool) (p: CodegenScope) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        {InitFunctionResult.funcBody = initBoolean (lm.lg.getValueUnchecked p.accessPath PartialAccess) vl p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables = []}

    let testCaseFuncs =
        EncodeDecodeTestCase.BooleanAutomaticTestCaseValues r t o |>
        List.map (fun vl -> {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc vl; testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None})

    // cycle i231a: one init value (booleanInitValue): FALSE, else TRUE (initTas of master)
    let initValue = booleanInitValue lm o
    let tasInitFunc (p:CodegenScope)  =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        match initValue with
        | Some vl -> {InitFunctionResult.funcBody = initBoolean (lm.lg.getValue p.accessPath) vl p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables = []}
        | None    ->
        match isValidValueGeneric o.AllCons (=) false  with
        | true    -> {InitFunctionResult.funcBody = initBoolean (lm.lg.getValue p.accessPath) false p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables = []}
        | false     -> {InitFunctionResult.funcBody = initBoolean (lm.lg.getValue p.accessPath) true p.accessPath.isOptional resVar sType; resultVar = resVar; localVariables = []}

    let constantInitExpression () =
        match initValue with
        | Some true         -> lm.lg.TrueLiteral
        | Some false | None -> lm.lg.FalseLiteral
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []


let createObjectIdentifierInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.ObjectIdentifier     ) (typeDefinition:TypeDefinitionOrReference) iv =
    let initObjectIdentifier_valid   = lm.init.initObjectIdentifier_valid
    let initObjectIdentifier        = lm.init.initObjectIdentifier
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let bytes =
            match v.ActualValue with
            | ObjOrRelObjIdValue iv   -> iv.Values |> List.map fst
            | _                 -> raise(BugErrorException "UnexpectedValue")
        let arrsBytes = bytes |> List.mapi(fun i b -> initObjectIdentifier_valid (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) ((i+lm.lg.ArrayStartIndex).ToString()) b)
        initObjectIdentifier (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger arrsBytes.Length) arrsBytes
    let testCaseFuncs =
        EncodeDecodeTestCase.ObjectIdentifierAutomaticTestCaseValues r t o |>
        List.map (fun vl ->
            {AutomaticTestCase.initTestCaseFunc = (fun (p:CodegenScope) ->
                let resVar = (p.accessPath.asIdentifier lm.lg)
                let (pStr, sAccStr) = lm.lg.getObjectIdentifierAccessPair p
                let arrsBytes = vl |> List.mapi(fun i b -> initObjectIdentifier_valid pStr sAccStr ((i+lm.lg.ArrayStartIndex).ToString()) b)
                {InitFunctionResult.funcBody = initObjectIdentifier pStr sAccStr (BigInteger vl.Length) arrsBytes; resultVar = resVar; localVariables = []}); testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None})

    // cycle i231a: one init value (chooseInitValue): the first automatic test value ({0 1} without constraints) that the
    // validator accepts (objectIdInitValueAccepted)
    let initValue = objectIdInitValue r lm t o
    let tasInitFunc (p:CodegenScope) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        match initValue with
        | None      -> {InitFunctionResult.funcBody = initObjectIdentifier (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) 0I []; resultVar = resVar; localVariables = []}
        | Some arcs ->
            let arrsArcs = arcs |> List.mapi(fun i b -> initObjectIdentifier_valid (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) ((i+lm.lg.ArrayStartIndex).ToString()) b)
            {InitFunctionResult.funcBody = initObjectIdentifier (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger arcs.Length) arrsArcs; resultVar = resVar; localVariables = []}

    let nMaxArcs = r.args.objectIdentifierMaxLength
    let constantInitExpression () =
        match initValue with
        | None      -> lm.init.initObjectIdentifierAsExpr ()
        | Some arcs -> lm.init.initObjectIdentifierValueExpr arcs (BigInteger arcs.Length) (BigInteger arcs.Length = nMaxArcs)
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let createTimeTypeInitFunc (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.TimeType     ) (typeDefinition:TypeDefinitionOrReference) iv =
    let init_Asn1LocalTime                  = lm.init.init_Asn1LocalTime
    let init_Asn1UtcTime                    = lm.init.init_Asn1UtcTime
    let init_Asn1LocalTimeWithTimeZone      = lm.init.init_Asn1LocalTimeWithTimeZone
    let init_Asn1Date                       = lm.init.init_Asn1Date
    let init_Asn1Date_LocalTime             = lm.init.init_Asn1Date_LocalTime
    let init_Asn1Date_UtcTime               = lm.init.init_Asn1Date_UtcTime
    let init_Asn1Date_LocalTimeWithTimeZone = lm.init.init_Asn1Date_LocalTimeWithTimeZone

    let initByValue (p:CodegenScope) (iv:Asn1DateTimeValue) =
        match iv with
        |Asn1LocalTimeValue                  tv        -> init_Asn1LocalTime (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) tv
        |Asn1UtcTimeValue                    tv        -> init_Asn1UtcTime (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) tv
        |Asn1LocalTimeWithTimeZoneValue      (tv,tz)   -> init_Asn1LocalTimeWithTimeZone (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) tv tz
        |Asn1DateValue                       dt        -> init_Asn1Date (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) dt
        |Asn1Date_LocalTimeValue             (dt,tv)   -> init_Asn1Date_LocalTime (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) dt tv
        |Asn1Date_UtcTimeValue               (dt,tv)   -> init_Asn1Date_UtcTime  (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) dt tv
        |Asn1Date_LocalTimeWithTimeZoneValue (dt,tv,tz)-> init_Asn1Date_LocalTimeWithTimeZone (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) dt tv tz

    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        match v.ActualValue with
        | TimeValue iv   -> initByValue p iv
        | _              -> raise(BugErrorException "UnexpectedValue")

    let atvs = EncodeDecodeTestCase.TimeTypeAutomaticTestCaseValues r t o
    let testCaseFuncs =
        atvs |>
        List.map (fun vl ->
            {AutomaticTestCase.initTestCaseFunc = (fun (p:CodegenScope) ->
                let resVar = (p.accessPath.asIdentifier lm.lg)
                {InitFunctionResult.funcBody = initByValue p vl; resultVar = resVar; localVariables = []}); testCaseTypeIDsMap = Map.ofList [(t.id, TcvAnyValue)]; variants = []; emptied = None; emptiedAcn = None})

    let tasInitFunc (p:CodegenScope) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        {InitFunctionResult.funcBody = initByValue p atvs.Head; resultVar = resVar; localVariables = []}
    let constantInitExpression () =
        match o.timeClass with
        |Asn1LocalTime                  _-> lm.init.init_Asn1LocalTimeExpr ()
        |Asn1UtcTime                    _-> lm.init.init_Asn1UtcTimeExpr ()
        |Asn1LocalTimeWithTimeZone      _-> lm.init.init_Asn1LocalTimeWithTimeZoneExpr ()
        |Asn1Date                        -> lm.init.init_Asn1DateExpr ()
        |Asn1Date_LocalTime             _-> lm.init.init_Asn1Date_LocalTimeExpr ()
        |Asn1Date_UtcTime               _-> lm.init.init_Asn1Date_UtcTimeExpr ()
        |Asn1Date_LocalTimeWithTimeZone _-> lm.init.init_Asn1Date_LocalTimeWithTimeZoneExpr ()

    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let mergeMaps (m1:Map<'key,'value>) (m2:Map<'key,'value>) =
    Map.fold (fun (nm:Map<'key,'value>) key value -> match nm.ContainsKey key with false -> nm.Add(key,value) | true -> nm) m1 m2


let createEnumeratedInitFunc (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (t: Asn1AcnAst.Asn1Type) (o: Asn1AcnAst.Enumerated)  (typeDefinition: TypeDefinitionOrReference) iv =
    let initEnumerated = lm.init.initEnumerated
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let resVar = (p.accessPath.asIdentifier lm.lg)
        let vl =
            match v.ActualValue with
            | EnumValue iv      -> o.items |> Seq.find(fun x -> x.Name.Value = iv)
            | _                 -> raise(BugErrorException "UnexpectedValue")
        let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        // Get enum value name and qualify with module if needed
        let enumValueBase = lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) vl
        let enumValue = lm.lg.qualifyNameWithModule tk.programUnit p.modName enumValueBase
        initEnumerated (lm.lg.getValue p.accessPath) enumValue tdName p.accessPath.isOptional resVar

    let testCaseFuncs =
        let enumVals = EncodeDecodeTestCase.EnumeratedAutomaticTestCaseValues2 r t o
        let variants = toggleVariants lm t (if enumVals.Length = 1 then [ToggleEnumerated] else [])
        enumVals |>
        List.map (fun vl ->
            {
                AutomaticTestCase.initTestCaseFunc =
                    (fun (p:CodegenScope) ->
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                        // Get enum value name and qualify with module if needed
                        let enumValueBase = lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) vl
                        let enumValue = lm.lg.qualifyNameWithModule tk.programUnit p.modName enumValueBase
                        {InitFunctionResult.funcBody = initEnumerated (lm.lg.getValue p.accessPath) enumValue tdName p.accessPath.isOptional resVar; resultVar = resVar; localVariables=[]});
                testCaseTypeIDsMap = Map.ofList [(t.id, (TcvEnumeratedValue vl.Name.Value))]
                variants = variants
                emptied = None
                emptiedAcn = None
            })
    // cycle i231a: one init value (chooseInitValue): the first item the validator accepts (= the first automatic test
    // value, which initTas of master took)
    let initValue = enumeratedInitValue lm o
    // cycle i268b (q/issues.md Issue 275): no item accepted and no automatic test value (a WITH COMPONENTS push excludes
    // every item of an OPTIONAL component / an alternative, which the init then leaves absent / unselected): the first
    // item, as the constant expression (master crashed on the empty list)
    let initValue =
        match initValue, testCaseFuncs with
        | Some _, ([] | _ :: _) | None, _ :: _  -> initValue
        | None, []                  -> List.tryHead o.items
    let tasInitFunc (p:CodegenScope) =
        match initValue with
        | None      -> testCaseFuncs.Head.initTestCaseFunc p
        | Some vl   ->
            let resVar = (p.accessPath.asIdentifier lm.lg)
            let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
            let enumValueBase = lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) vl
            let enumValue = lm.lg.qualifyNameWithModule tk.programUnit p.modName enumValueBase
            {InitFunctionResult.funcBody = initEnumerated (lm.lg.getValue p.accessPath) enumValue tdName p.accessPath.isOptional resVar; resultVar = resVar; localVariables=[]}
    let constantInitExpression () =
        match initValue with
        | None      -> lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) o.items.Head
        | Some vl   -> lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) vl
    createInitFunctionCommon r lm t typeDefinition funcBody tasInitFunc testCaseFuncs constantInitExpression constantInitExpression [] [] []

let getChildExpression (lm:LanguageMacros) (childType:Asn1Type) =
    match childType.initFunction.initFunction with
    | Some cn when childType.isComplexType -> 
        if lm.lg.useInlineInitExpression then
            childType.initFunction.initExpressionFnc()
        else
            cn.funcName + (lm.lg.init.initMethSuffix childType.Kind)
    | _ -> childType.initFunction.initExpressionFnc()

let getChildExpressionGlobal (lm:LanguageMacros) (childType:Asn1Type) =
    match childType.initFunction.initGlobal with
    | Some cn when childType.isComplexType -> 
        cn.globalName
    | _ -> childType.initFunction.initExpressionGlobalFnc ()

// Cycle i231b (q/issues.md Issue 232, IC2): aliases and reference sites with WITH COMPONENT(S) constraints initialise
// to a value their own validator accepts. A reference calls the init function of a type with the same init inputs by
// name (the root typedef's, else the referenced type assignment's own), else it takes the merged type's own init.

/// The init value of a type depends on its kind, its constraints (cons @ withcons), the optionality of its SEQUENCE
/// components (presence, DEFAULT) and CHOICE alternatives, recursively. Two types with equal init inputs get the same
/// init value, so a call of one's init function initialises the other to a value its validator accepts.
let private seqOptInitEq (a:Asn1AcnAst.Asn1Optionality option) (b:Asn1AcnAst.Asn1Optionality option) =
    match a, b with
    | None, None -> true
    | Some (Asn1AcnAst.Optional x), Some (Asn1AcnAst.Optional y) -> x.defaultValue = y.defaultValue
    | Some Asn1AcnAst.AlwaysAbsent, Some Asn1AcnAst.AlwaysAbsent -> true
    | Some Asn1AcnAst.AlwaysPresent, Some Asn1AcnAst.AlwaysPresent -> true
    | None, _ | Some (Asn1AcnAst.Optional _), _ | Some Asn1AcnAst.AlwaysAbsent, _ | Some Asn1AcnAst.AlwaysPresent, _ -> false

/// Whether two types have equal init inputs (references are followed through their resolvedType)
let rec initEquivalence (a:Asn1AcnAst.Asn1Type) (b:Asn1AcnAst.Asn1Type) : bool =
    match a.Kind, b.Kind with
    | Asn1AcnAst.ReferenceType r1, _ -> initEquivalence r1.resolvedType b
    | _, Asn1AcnAst.ReferenceType r2 -> initEquivalence a r2.resolvedType
    | Asn1AcnAst.Integer x, _ -> (match b.Kind with Asn1AcnAst.Integer y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.Real x, _ -> (match b.Kind with Asn1AcnAst.Real y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.IA5String x, _ -> (match b.Kind with Asn1AcnAst.IA5String y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.NumericString x, _ -> (match b.Kind with Asn1AcnAst.NumericString y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.OctetString x, _ -> (match b.Kind with Asn1AcnAst.OctetString y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.BitString x, _ -> (match b.Kind with Asn1AcnAst.BitString y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.Boolean x, _ -> (match b.Kind with Asn1AcnAst.Boolean y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.Enumerated x, _ -> (match b.Kind with Asn1AcnAst.Enumerated y -> x.items = y.items && x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.ObjectIdentifier x, _ -> (match b.Kind with Asn1AcnAst.ObjectIdentifier y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.NullType _, _ -> (match b.Kind with Asn1AcnAst.NullType _ -> true | _ -> false)
    | Asn1AcnAst.TimeType x, _ -> (match b.Kind with Asn1AcnAst.TimeType y -> x.cons = y.cons && x.withcons = y.withcons | _ -> false)
    | Asn1AcnAst.SequenceOf x, _ ->
        (match b.Kind with Asn1AcnAst.SequenceOf y -> x.cons = y.cons && x.withcons = y.withcons && initEquivalence x.child y.child | _ -> false)
    | Asn1AcnAst.Sequence x, _ ->
        match b.Kind with
        | Asn1AcnAst.Sequence y ->
            let asn1 (s:Asn1AcnAst.Sequence) = s.children |> List.choose (fun c -> match c with Asn1AcnAst.Asn1Child a -> Some a | Asn1AcnAst.AcnChild _ -> None)
            let c1, c2 = asn1 x, asn1 y
            x.cons = y.cons && x.withcons = y.withcons && c1.Length = c2.Length &&
            List.forall2 (fun (p:Asn1AcnAst.Asn1Child) (q:Asn1AcnAst.Asn1Child) -> p.Name.Value = q.Name.Value && seqOptInitEq p.Optionality q.Optionality && initEquivalence p.Type q.Type) c1 c2
        | _ -> false
    | Asn1AcnAst.Choice x, _ ->
        match b.Kind with
        | Asn1AcnAst.Choice y ->
            x.cons = y.cons && x.withcons = y.withcons && x.children.Length = y.children.Length &&
            List.forall2 (fun (p:Asn1AcnAst.ChChildInfo) (q:Asn1AcnAst.ChChildInfo) -> p.Name.Value = q.Name.Value && p.Optionality = q.Optionality && initEquivalence p.Type q.Type) x.children y.children
        | _ -> false

/// The typedefs of one language: the nodes that define each typedef name (TypeDefinition), and the names a type
/// assignment tree defines, i.e. the ones the backend declares. Asn1AcnAst keeps no link from a
/// ReferenceToExistingDefinition to the node that defines its typedef, so it is found by name.
type TypedefIndex = {
    /// typedef name -> the defining nodes (at most one per module): the type assignment trees first, then the merged
    /// trees of constrained references (a merged node can define a typedef of its own, Issue 127)
    owners      : System.Collections.Generic.Dictionary<string, Asn1AcnAst.Asn1Type list>
    /// the typedef names a type assignment tree defines (not entering references), keyed by typedefKey (with the
    /// module when the language has modules: an Ada typedef `TAlias_n` of module Other does not declare M's)
    declared    : System.Collections.Generic.HashSet<string>
}

/// The key of a typedef name in TypedefIndex.declared: the module (ToC, lower case) and the name when the language has
/// modules (Ada packages: the same name can be declared in another package, cycle i246b round 2), else the name
let typedefKey (lm:LanguageMacros) (modName:string) (typedefName:string) =
    match lm.lg.hasModules with
    | true  -> (ToC modName).ToLower() + "|" + typedefName
    | false -> typedefName

/// One TypedefIndex per AstRoot and language (keys held weakly: an LSP process keeps many ASTs)
let private typedefIndexCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, System.Runtime.CompilerServices.ConditionalWeakTable<ILangGeneric, TypedefIndex>>()

let typedefIndex (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) : TypedefIndex =
    let perLanguage = typedefIndexCache.GetValue(r, fun _ -> System.Runtime.CompilerServices.ConditionalWeakTable<ILangGeneric, TypedefIndex>())
    perLanguage.GetValue(lm.lg, fun _ ->
        let owners = System.Collections.Generic.Dictionary<string, Asn1AcnAst.Asn1Type list>()
        let rec walk (intoRefs:bool) (t:Asn1AcnAst.Asn1Type) =
            match lm.lg.definitionOrRef t.typeDefinitionOrReference with
            | TypeDefinition td ->
                match owners.TryGetValue td.typedefName with
                | true, l when l |> List.exists (fun (x:Asn1AcnAst.Asn1Type) -> x.id.ModName = t.id.ModName) -> ()
                | true, l -> owners.[td.typedefName] <- l @ [t]
                | false, _ -> owners.[td.typedefName] <- [t]
            | ReferenceToExistingDefinition _ -> ()
            match t.Kind with
            | Asn1AcnAst.Sequence s -> s.children |> List.iter (fun c -> match c with Asn1AcnAst.Asn1Child c -> walk intoRefs c.Type | Asn1AcnAst.AcnChild _ -> ())
            | Asn1AcnAst.Choice c -> c.children |> List.iter (fun ch -> walk intoRefs ch.Type)
            | Asn1AcnAst.SequenceOf so -> walk intoRefs so.child
            | Asn1AcnAst.ReferenceType rt when intoRefs && rt.hasExtraConstrainsOrChildrenOrAcnArgs -> walk intoRefs rt.resolvedType
            | Asn1AcnAst.ReferenceType _
            | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
            | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ -> ()
        let tases = r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments)
        tases |> List.iter (fun ts -> walk false ts.Type)
        let declared =
            System.Collections.Generic.HashSet<string>(
                owners |> Seq.collect (fun kv -> kv.Value |> List.map (fun (t:Asn1AcnAst.Asn1Type) -> typedefKey lm t.id.ModName kv.Key)))
        tases |> List.iter (fun ts -> walk true ts.Type)
        {TypedefIndex.owners = owners; declared = declared})

/// Whether every typedef a merged type (the resolvedType of a constrained reference) defines in its own tree is one the
/// backend declares. 20-WithComponents/006 `Titi ::= Toto (WITH COMPONENTS {...} | WITH COMPONENTS {...})` gives
/// `Titi.a` the typedef `ASN1SCC_Titi_a`, which is never printed, so Titi's own init would name an undeclared type.
let rec mergedTypedefsDeclared (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : bool =
    let ownDeclared =
        match lm.lg.definitionOrRef t.typeDefinitionOrReference with
        | TypeDefinition td -> (typedefIndex r lm).declared.Contains (typedefKey lm t.id.ModName td.typedefName)
        | ReferenceToExistingDefinition _ -> true
    ownDeclared &&
    match t.Kind with
    | Asn1AcnAst.Sequence s -> s.children |> List.forall (fun c -> match c with Asn1AcnAst.Asn1Child c -> mergedTypedefsDeclared r lm c.Type | Asn1AcnAst.AcnChild _ -> true)
    | Asn1AcnAst.Choice c -> c.children |> List.forall (fun ch -> mergedTypedefsDeclared r lm ch.Type)
    | Asn1AcnAst.SequenceOf so -> mergedTypedefsDeclared r lm so.child
    // a reference inside decides its own init (refInitChoice of that site)
    | Asn1AcnAst.ReferenceType _
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
    | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ -> true

/// The node that defines the typedef rf names (None: not found, or one per module and none in rf's module)
let typedefOwner (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (callerModule:string) (rf:ReferenceToExistingDefinition) : Asn1AcnAst.Asn1Type option =
    match (typedefIndex r lm).owners.TryGetValue rf.typedefName with
    | true, [t] -> Some t
    | true, l ->
        let md = rf.programUnit |> Option.defaultValue (ToC callerModule)
        match l |> List.filter (fun (t:Asn1AcnAst.Asn1Type) -> (ToC t.id.ModName).ToLower() = md.ToLower()) with
        | [t] -> Some t
        | _ -> None
    | false, _ -> None

/// Cycle i246b: whether the backend declares the typedef a node names (a TypeDefinition of a type assignment tree, a
/// reference to one or to the RTL). The merged tree of a union alias / site names typedefs nobody declares (`TTiti_a`,
/// also through a ReferenceToExistingDefinition: `Sub ::= Outer (WITH COMPONENTS {t (...)})` with `t Titi`)
/// modName: the module of the node (a reference names its typedef's module in programUnit, else its own)
let typedefDeclared (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (modName:string) (td:TypeDefinitionOrReference) : bool =
    match td with
    | TypeDefinition d                  -> (typedefIndex r lm).declared.Contains (typedefKey lm modName d.typedefName)
    | ReferenceToExistingDefinition rf  ->
        let md =
            match rf.programUnit with
            | Some pu when pu <> "" -> pu
            | Some _ | None         -> modName
        rf.definedInRtl || (typedefIndex r lm).declared.Contains (typedefKey lm md rf.typedefName)

/// Cycle i246b: whether the own init of a merged tree can be printed although it names typedefs nobody declares: the
/// SEQUENCE nodes give such a component its own init (createSequenceInitFunc), which a primitive has without a type name
/// unless it is an OCTET / BIT STRING value (C compound literal); a CHOICE / SEQUENCE OF node calls its alternatives' /
/// element's init by typedef name, so it must be declared (references decide their own init)
let rec mergedTreePrintable (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : bool =
    let declared () = typedefDeclared r lm t.id.ModName (lm.lg.definitionOrRef t.typeDefinitionOrReference)
    let noValueSet (cons:Asn1AcnAst.SizableTypeConstraint<'v> list) = cons |> List.collect DastFold.getValueFromSizeableConstraint |> List.isEmpty
    match t.Kind with
    | Asn1AcnAst.Sequence s     -> s.children |> List.forall (fun c -> match c with Asn1AcnAst.Asn1Child c -> mergedTreePrintable r lm c.Type | Asn1AcnAst.AcnChild _ -> true)
    | Asn1AcnAst.Choice c       -> declared () && c.children |> List.forall (fun ch -> mergedTreePrintable r lm ch.Type)
    | Asn1AcnAst.SequenceOf so  -> declared () && mergedTreePrintable r lm so.child
    | Asn1AcnAst.OctetString o  -> declared () || noValueSet o.AllCons
    | Asn1AcnAst.BitString o    -> declared () || noValueSet o.AllCons
    | Asn1AcnAst.ReferenceType _
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.NullType _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _
    | Asn1AcnAst.TimeType _     -> true

/// Cycle i246b round 2 (Codex #4): an OCTET / BIT STRING component with a value set whose typedef nobody declares (its
/// value is a C compound literal of that typedef): the chosen branch writes it byte by byte (BranchChildValue)
let undeclaredValueSet (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : bool =
    let valueSet (cons:Asn1AcnAst.SizableTypeConstraint<'v> list) = cons |> List.collect DastFold.getValueFromSizeableConstraint |> List.isEmpty |> not
    match t.Kind with
    | Asn1AcnAst.OctetString o -> valueSet o.AllCons && not (typedefDeclared r lm t.id.ModName (lm.lg.definitionOrRef t.typeDefinitionOrReference))
    | Asn1AcnAst.BitString o   -> valueSet o.AllCons && not (typedefDeclared r lm t.id.ModName (lm.lg.definitionOrRef t.typeDefinitionOrReference))
    | _ -> false

/// mergedTreePrintable of a merged SEQUENCE whose components in `skip` the chosen branch sets itself
let mergedTreePrintableExcept (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (skip:Set<string>) : bool =
    match t.Kind with
    | Asn1AcnAst.Sequence s -> s.children |> List.forall (fun c -> match c with Asn1AcnAst.Asn1Child c -> skip.Contains c.Name.Value || mergedTreePrintable r lm c.Type | Asn1AcnAst.AcnChild _ -> true)
    | _ -> mergedTreePrintable r lm t

/// How a reference (a type assignment B ::= A (...) or a component / alternative / element `x A (...)`) is initialised
type RefInitChoice =
    | RefInitRoot                   // the init of the typedef the reference names, the root of the alias chain (master)
    | RefInitTas of string * string // the referenced type assignment's own init function / constant by its own name
    | RefInitOwn                    // the merged type's own init (C statements, C -ig / Ada the inline expression)

/// Master's choice for a reference: the root typedef's init when the root and the merged type have the same uPER
/// encoding, else the merged type's own init
let private refInitChoiceAsMaster (r:Asn1AcnAst.AstRoot) (o:Asn1AcnAst.ReferenceType) =
    match TypesEquivalence.uperEquivalence (Asn1AcnAstUtilFunctions.GetActualTypeByName r o.modName o.tasName) o.resolvedType with
    | true  -> RefInitRoot
    | false -> RefInitOwn

/// Cycle i231b (round 3): whether a SEQUENCE OF constraint accepts n elements, as the validator
/// (sequenceOfConstraint2ValidationCodeBlock: no SIZE check on a fixed-size typedef). A top-level WITH COMPONENT is
/// pushed into the element's constraints by the front end (AcnCreateFromAntlr, childWithCons), so the element check
/// decides it. None: not decided here (a single value, a WITH COMPONENT below a set operation)
let private seqOfCountAccepted (typedefFixed:bool) (n:BigInteger) (c:Asn1AcnAst.SequenceOfConstraint) : bool option =
    let sizeIn (intCon:Asn1AcnAst.PosIntTypeConstraint) =
        typedefFixed || (n >= 0I && n <= BigInteger System.UInt32.MaxValue && Asn1Fold.evalRangeCon intCon (uint32 n))
    match c with
    | Asn1AcnAst.SeqOfSeqWithComponentConstraint _ -> Some true
    | Asn1AcnAst.SeqOfSizeUnionConstraint _ | Asn1AcnAst.SeqOfSizeIntersectionConstraint _
    | Asn1AcnAst.SeqOfSizeAllExceptConstraint _ | Asn1AcnAst.SeqOfSizeExceptConstraint _
    | Asn1AcnAst.SeqOfSizeRootConstraint _ | Asn1AcnAst.SeqOfSizeRootConstraint2 _
    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _ | Asn1AcnAst.SeqOfSizeConstraint _ ->
        Asn1Fold.foldSequenceOfTypeConstraint2
            (fun _ e1 e2 _ s    -> Option.map2 (||) e1 e2, s)       //union
            (fun _ e1 e2 s      -> Option.map2 (&&) e1 e2, s)       //intersection
            (fun _ e s          -> Option.map not e, s)             //ALL EXCEPT
            (fun _ e1 e2 s      -> Option.map2 (fun a b -> a && not b) e1 e2, s)  //EXCEPT
            (fun _ e s          -> e, s)                            //root
            (fun _ e1 e2 s      -> Option.map2 (||) e1 e2, s)       //root, extension additions (the validator's OR)
            (fun _ _ s          -> None, s)                         //single value
            (fun _ intCon s     -> Some (sizeIn intCon), s)
            (fun _ _ _ s        -> None, s)                         //WITH COMPONENT below a set operation
            c
            0 |> fst

/// Whether the front end pushes a SEQUENCE / CHOICE constraint into the components (a top-level WITH COMPONENTS)
let private seqConPushedDown (c:Asn1AcnAst.SeqOrChoiceConstraint<'v>) =
    match c with
    | Asn1AcnAst.SeqOrChWithComponentsConstraint _      -> true
    | Asn1AcnAst.SeqOrChUnionConstraint _ | Asn1AcnAst.SeqOrChIntersectionConstraint _ | Asn1AcnAst.SeqOrChAllExceptConstraint _
    | Asn1AcnAst.SeqOrChExceptConstraint _ | Asn1AcnAst.SeqOrChRootConstraint _ | Asn1AcnAst.SeqOrChRootConstraint2 _
    | Asn1AcnAst.SeqOrChSingleValueConstraint _         -> false

/// Whether a component's DEFAULT value satisfies the component's constraints (cons @ withcons: a WITH COMPONENTS of a
/// site / alias can exclude it), by the evaluators of the init values (validator semantics). None: not decided here
/// (complex and time values, a string with a NUL): master's behaviour, the DEFAULT value is used (Issue 240).
let rec defaultValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (a:Asn1AcnAst.Asn1Type) (v:Asn1AcnAst.Asn1Value) : bool option =
    match a.Kind, v.kind with
    | Asn1AcnAst.ReferenceType rt, _ -> defaultValueAccepted r lm rt.resolvedType v
    | _, Asn1AcnAst.RefValue (_, inner) -> defaultValueAccepted r lm a inner
    | Asn1AcnAst.Integer o, Asn1AcnAst.IntegerValue i ->
        Some (isValidValueRanged (DastValidate2.getIntSimplifiedConstraints r o.isUnsigned o.AllCons) i.Value)
    // cycle i268b round 3 (Codex r2 P1): judged by the comparisons the target makes (realValueAccepted, the i256 rule:
    // C -fpWordSize 4 stores the DEFAULT as a float), the one REAL judgement of init values; master judged the double
    // (review b3 M1) a value no target stores as a finite number keeps master's (double) verdict
    | Asn1AcnAst.Real o, Asn1AcnAst.RealValue d ->
        match realStoredIsFinite r lm o d.Value with
        | true  -> Some (realValueAccepted r lm o o.AllCons d.Value)
        | false -> Some (isValidValueRanged o.AllCons d.Value)
    | Asn1AcnAst.Boolean o, Asn1AcnAst.BooleanValue bv -> Some (isValidValueGeneric o.AllCons (=) bv.Value)
    | Asn1AcnAst.Enumerated o, Asn1AcnAst.EnumValue e -> Some (isValidValueGeneric o.AllCons (=) e.Value)
    | (Asn1AcnAst.IA5String o | Asn1AcnAst.NumericString o), Asn1AcnAst.StringValue (parts, _) ->
        let sv = StringValue2String parts
        match sv.Contains '\000' with
        | true  -> None
        | false -> Some (stringInitValueAccepted r lm a o (StringInitMember sv))
    | Asn1AcnAst.OctetString o, Asn1AcnAst.OctetStringValue bytes ->
        Some (octetStringInitValueAccepted r lm a o (SizeableInitMember (bytes |> List.map (fun (b:ByteLoc) -> b.Value))))
    | Asn1AcnAst.BitString o, Asn1AcnAst.BitStringValue bits -> Some (bitStringInitValueAccepted r lm a o (SizeableInitMember bits.Value))
    | Asn1AcnAst.ObjectIdentifier o, Asn1AcnAst.ObjOrRelObjIdValue ov ->
        Some (objectIdInitValueAccepted r lm o ((Asn1DefinedObjectIdentifierValue (fst ov, snd ov)).Values |> List.map fst))
    | Asn1AcnAst.Integer _, _ | Asn1AcnAst.Real _, _ | Asn1AcnAst.Boolean _, _ | Asn1AcnAst.Enumerated _, _
    | Asn1AcnAst.IA5String _, _ | Asn1AcnAst.NumericString _, _ | Asn1AcnAst.OctetString _, _ | Asn1AcnAst.BitString _, _
    | Asn1AcnAst.ObjectIdentifier _, _ | Asn1AcnAst.NullType _, _ | Asn1AcnAst.TimeType _, _
    | Asn1AcnAst.Sequence _, _ | Asn1AcnAst.SequenceOf _, _ | Asn1AcnAst.Choice _, _ -> None

/// The conjunction of three-valued verdicts: false when one is false (sound whatever the others), true when all are
let private conj3 (vs:bool option list) : bool option =
    match vs |> List.contains (Some false), vs |> List.forall ((=) (Some true)) with
    | true, (true | false)  -> Some false
    | false, true           -> Some true
    | false, false          -> None

/// Cycle i268b (q/issues.md Issue 240 note): defaultValueAccepted that also judges SEQUENCE, CHOICE and SEQUENCE OF
/// values, used only by the D6 rule of C initTas (createSequenceInitFunc: a DEFAULT the component's constraints exclude
/// gives way to the component's own init value), so that a complex DEFAULT excluded by a nested WITH COMPONENTS is no
/// longer written. The acceptance checks of references and unions (componentValueAccepted, defaultUndecided) keep
/// defaultValueAccepted: their answers, and so every master-valid init text, do not move. Judged as the validator does:
/// - SEQUENCE: its own constraints only WITH COMPONENTS (pushed into the components: presence marks, withcons; set
///   operations: None); a component in the value must not be ALWAYS ABSENT and its value is judged; a component the
///   value omits is absent (initByAsn1Value writes no presence), rejected when the component is mandatory / PRESENT;
/// - CHOICE: its own constraints only WITH COMPONENTS (cons and, since i246a, withcons are pushed into the
///   alternatives); the value's alternative not ABSENT, no other alternative PRESENT, its value judged;
/// - SEQUENCE OF: the number of elements by every constraint (seqOfCountAccepted, the validator's SIZE semantics), every
///   element judged;
/// - NULL: accepted. A false part decides (false), otherwise any undecided part leaves it undecided (None).
let rec defaultValueAcceptedDeep (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (a:Asn1AcnAst.Asn1Type) (v:Asn1AcnAst.Asn1Value) : bool option =
    match v.kind with
    | Asn1AcnAst.RefValue (_, inner) -> defaultValueAcceptedDeep r lm a inner
    | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
    | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.OctetStringValue _ | Asn1AcnAst.EnumValue _
    | Asn1AcnAst.SeqOfValue _ | Asn1AcnAst.SeqValue _ | Asn1AcnAst.ChValue _ | Asn1AcnAst.NullValue _
    | Asn1AcnAst.ObjOrRelObjIdValue _ ->
    match a.Kind with
    | Asn1AcnAst.ReferenceType rt -> defaultValueAcceptedDeep r lm rt.resolvedType v
    | Asn1AcnAst.Sequence o ->
        match v.kind with
        | Asn1AcnAst.SeqValue nvs ->
            match (o.cons @ o.withcons) |> List.forall seqConPushedDown with
            | false -> None
            | true  ->
                o.children |> List.choose (fun c ->
                    match c with
                    | Asn1AcnAst.AcnChild _     -> None
                    | Asn1AcnAst.Asn1Child ch   ->
                        match nvs |> List.tryFind (fun nv -> nv.name.Value = ch.Name.Value), ch.Optionality with
                        | Some _, Some Asn1AcnAst.AlwaysAbsent                                      -> Some (Some false)
                        | Some nv, (None | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _)) -> Some (defaultValueAcceptedDeep r lm ch.Type nv.Value)
                        | None, (None | Some Asn1AcnAst.AlwaysPresent)                              -> Some (Some false)
                        | None, (Some Asn1AcnAst.AlwaysAbsent | Some (Asn1AcnAst.Optional _))       -> Some (Some true))
                |> conj3
        | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
        | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.OctetStringValue _ | Asn1AcnAst.EnumValue _
        | Asn1AcnAst.SeqOfValue _ | Asn1AcnAst.ChValue _ | Asn1AcnAst.NullValue _ | Asn1AcnAst.ObjOrRelObjIdValue _
        | Asn1AcnAst.RefValue _ -> None
    | Asn1AcnAst.Choice o ->
        match v.kind with
        | Asn1AcnAst.ChValue nv ->
            match (o.cons @ o.withcons) |> List.forall seqConPushedDown, o.children |> List.tryFind (fun c -> c.Name.Value = nv.name.Value) with
            | false, (None | Some _) | true, None -> None
            | true, Some alt ->
                let otherPresent = o.children |> List.exists (fun c -> c.Name.Value <> alt.Name.Value && c.Optionality = Some Asn1AcnAst.ChoiceAlwaysPresent)
                match alt.Optionality, otherPresent with
                | Some Asn1AcnAst.ChoiceAlwaysAbsent, (true | false)                        -> Some false
                | (None | Some Asn1AcnAst.ChoiceAlwaysPresent), true                        -> Some false
                | (None | Some Asn1AcnAst.ChoiceAlwaysPresent), false                       -> defaultValueAcceptedDeep r lm alt.Type nv.Value
        | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
        | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.OctetStringValue _ | Asn1AcnAst.EnumValue _
        | Asn1AcnAst.SeqOfValue _ | Asn1AcnAst.SeqValue _ | Asn1AcnAst.NullValue _ | Asn1AcnAst.ObjOrRelObjIdValue _
        | Asn1AcnAst.RefValue _ -> None
    | Asn1AcnAst.SequenceOf o ->
        match v.kind with
        | Asn1AcnAst.SeqOfValue vs ->
            let n = BigInteger vs.Length
            let fixedTypedef = typedefIsFixedSize r a
            conj3 (((o.cons @ o.withcons) |> List.map (seqOfCountAccepted fixedTypedef n)) @ (vs |> List.map (defaultValueAcceptedDeep r lm o.child)))
        | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
        | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.OctetStringValue _ | Asn1AcnAst.EnumValue _
        | Asn1AcnAst.SeqValue _ | Asn1AcnAst.ChValue _ | Asn1AcnAst.NullValue _ | Asn1AcnAst.ObjOrRelObjIdValue _
        | Asn1AcnAst.RefValue _ -> None
    | Asn1AcnAst.NullType _ ->
        match v.kind with
        | Asn1AcnAst.NullValue _ -> Some true
        | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
        | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.OctetStringValue _ | Asn1AcnAst.EnumValue _
        | Asn1AcnAst.SeqOfValue _ | Asn1AcnAst.SeqValue _ | Asn1AcnAst.ChValue _ | Asn1AcnAst.ObjOrRelObjIdValue _
        | Asn1AcnAst.RefValue _ -> None
    | Asn1AcnAst.BitString o ->
        match v.kind with
        // a BIT STRING DEFAULT written in hex: 8 bits per byte (the value printer of cycle i268b prints these bits)
        | Asn1AcnAst.OctetStringValue bytes ->
            let bits = bytes |> List.map (fun (b:ByteLoc) -> System.Convert.ToString(b.Value, 2).PadLeft(8, '0')) |> String.concat ""
            Some (bitStringInitValueAccepted r lm a o (SizeableInitMember bits))
        | Asn1AcnAst.IntegerValue _ | Asn1AcnAst.RealValue _ | Asn1AcnAst.StringValue _ | Asn1AcnAst.BooleanValue _
        | Asn1AcnAst.BitStringValue _ | Asn1AcnAst.TimeValue _ | Asn1AcnAst.EnumValue _ | Asn1AcnAst.SeqOfValue _
        | Asn1AcnAst.SeqValue _ | Asn1AcnAst.ChValue _ | Asn1AcnAst.NullValue _ | Asn1AcnAst.ObjOrRelObjIdValue _
        | Asn1AcnAst.RefValue _ -> defaultValueAccepted r lm a v
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.IA5String _
    | Asn1AcnAst.NumericString _ | Asn1AcnAst.OctetString _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ ->
        defaultValueAccepted r lm a v

/// Cycle i231b (round 3): the init text a run prints, i.e. whose value a reference's init must keep valid. C without
/// -ig prints the initTas statements, which write a component's DEFAULT (unless the component's constraints exclude it,
/// D6); C -ig prints the constants and Ada the init expressions, which ignore DEFAULT (Issue 240)
type InitValueOutput =
    | InitStatementsWithDefaults
    | InitExpressionsWithoutDefaults

let initValueOutput (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) : InitValueOutput =
    match lm.lg.initMethod, r.args.generateConstInitGlobals with
    | Procedure, false -> InitStatementsWithDefaults
    | Procedure, true
    | Function, _      -> InitExpressionsWithoutDefaults

/// Cycle i268b: whether the constraints of t, with the ones pushed into it, admit no value (EmptyTypes.valueSet, cycle
/// i268a: Empty only where the generated validators of every target reject every value, so a part of an init value
/// whose type is Empty makes the value invalid whatever master printed: moving away from it never changes a valid
/// value). The predicate of the init decisions of Issues 268 (SEQUENCE OF element), 269 (CHOICE alternative), 271
/// (OPTIONAL component). Memoised per type object (the walk visits a composite's subtree).
let private noValueCache = System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.Asn1Type, obj>()
let typeHasNoValue (r:Asn1AcnAst.AstRoot) (t:Asn1AcnAst.Asn1Type) : bool =
    match noValueCache.TryGetValue t with
    | true, v  -> unbox<bool> v
    | false, _ ->
        let v =
            match EmptyTypes.valueSet r true t with
            | EmptyTypes.Empty                          -> true
            | EmptyTypes.NonEmpty | EmptyTypes.Undecided -> false
        noValueCache.AddOrUpdate (t, box v)
        v

/// Cycle i268b (q/issues.md Issue 271): an OPTIONAL component whose type with its pushed constraints has no value
/// (typeHasNoValue) is initialised absent by every init output (C initTas, C -ig constant, Ada _Init) and modelled so by
/// initValueAcceptedBy: every value of the type has it absent
let optionalComponentHasNoValue (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (a:Asn1AcnAst.Asn1Child) : bool =
    match lm.lg.initValueModel, a.Optionality with
    | InitValuesTheValidatorAccepts, Some (Asn1AcnAst.Optional _)                                       -> not (i268bAsMaster ()) && typeHasNoValue r a.Type
    | InitValuesAsMaster, (None | Some Asn1AcnAst.AlwaysAbsent | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _))
    | InitValuesTheValidatorAccepts, (None | Some Asn1AcnAst.AlwaysAbsent | Some Asn1AcnAst.AlwaysPresent) -> false

/// Cycle i268b (q/issues.md Issue 268): the element count of the init value of a SEQUENCE OF t (kind o) on a
/// variable-size typedef, one function for the init outputs (C initTas, C -ig constant, Ada _Init) and
/// initValueAcceptedBy. Master's count (InitValuesAsMaster: o.minSize.uper; else the minimum of cons @ withcons,
/// o.minSize.acn: the PER hull, blind to EXCEPT and unions) is kept unless a constraint the count evaluator decides
/// rejects it (seqOfCountAccepted = Some false: the validator's SIZE semantics) or it is > 0 while the element has no
/// value (typeHasNoValue); then the first count, ascending, among the SIZE endpoints +/- 1 (EmptyTypes.seqOfSizes) and
/// the PER bounds that the typedef holds, every constraint accepts (Some true) and, when > 0, the element has a value;
/// none: master's count.
let seqOfInitCount (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf) : BigInteger =
    match lm.lg.initValueModel with
    | InitValuesAsMaster -> o.minSize.uper
    | InitValuesTheValidatorAccepts ->
        let master = o.minSize.acn
        let cons = o.cons @ o.withcons
        let verdicts (n:BigInteger) = cons |> List.map (seqOfCountAccepted false n)
        let elementEmpty = lazy (typeHasNoValue r o.child)
        let elementOk (n:BigInteger) = n = 0I || not elementEmpty.Value
        match i268bAsMaster () || not (verdicts master |> List.contains (Some false) || not (elementOk master)) with
        | true  -> master
        | false ->
            let nMax = typedefSizeableMaxSize r t
            let candidates =
                (cons |> List.collect EmptyTypes.seqOfSizes) @ [0I; o.minSize.uper; o.maxSize.uper; o.minSize.acn; o.maxSize.acn]
                |> List.filter (fun n -> n >= 0I && n <= nMax) |> List.distinct |> List.sort
            match candidates |> List.tryFind (fun n -> verdicts n |> List.forall ((=) (Some true)) && elementOk n) with
            | Some n -> n
            | None   -> master

/// Cycle i231b: the order in which a CHOICE's init tries its alternatives (it selects the first): one marked PRESENT,
/// else the first one not marked ABSENT (WITH COMPONENTS), else (every alternative ABSENT: Issue 241) the first one, as
/// master. A constraint that reaches the CHOICE through an outer WITH COMPONENT(S) marks no alternative (Issue 246).
/// Shared by createChoiceInitFunc and initValueAcceptedBy (round 3). Cycle i268b (q/issues.md Issue 269): the first of
/// these not-ABSENT alternatives whose value set is not empty (noValue: typeHasNoValue) comes first; when every one is
/// empty, master's order (the CHOICE has no value there: an OPTIONAL position, which the init leaves absent)
let initAlternativeOrder (lm:LanguageMacros) (optionality:'c -> Asn1AcnAst.Asn1ChoiceOptionality option) (noValue:'c -> bool) (chs:'c list) : 'c list =
    match lm.lg.initValueModel with
    | InitValuesAsMaster -> chs
    | InitValuesTheValidatorAccepts ->
        let marked (m:Asn1AcnAst.Asn1ChoiceOptionality option) = chs |> List.filter (fun c -> optionality c = m)
        let notAbsent = marked (Some Asn1AcnAst.ChoiceAlwaysPresent) @ marked None
        match notAbsent with
        | []        -> chs
        | first :: _ ->
            match not (i268bAsMaster ()) && noValue first with
            | false -> notAbsent @ chs
            | true  ->
                match notAbsent |> List.tryFind (noValue >> not) with
                | Some c -> c :: (notAbsent @ chs)
                | None   -> notAbsent @ chs

/// The type of the type assignment a reference names (an alias carries its own constraints there)
let private referencedTasType (r:Asn1AcnAst.AstRoot) (o:Asn1AcnAst.ReferenceType) : Asn1AcnAst.Asn1Type =
    ((r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r).Type

// Cycle i246b (q/issues.md Issue 247): a SEQUENCE whose constraints combine WITH COMPONENTS by set operations (union,
// intersection) keeps them in its own constraints (AcnCreateFromAntlr pushes only a top-level WITH COMPONENTS into the
// components), and its validator checks them (sequenceConstraint2ValidationCodeBlock: union = or, intersection = and,
// a named constraint checks its mark and, under the presence flag of an OPTIONAL component, its inner constraint; an
// unlisted component is not checked; a single value is TRUE). The init then takes a value that satisfies one branch of
// their disjunctive normal form.

/// One term of the disjunctive normal form of a SEQUENCE's set operations: the presence marks and the extra constraints
/// per component of the WITH COMPONENTS it combines (by component name)
type SeqInitBranch = { presence : Map<string, bool>; extra : Map<string, Asn1AcnAst.AnyConstraint list> }

/// Three-valued acceptance of an init value by a validator (Undecided: a part the evaluators do not model)
type InitAcceptance =
    | InitAccepted
    | InitRejected
    | InitUndecided

let private emptySeqInitBranch = {SeqInitBranch.presence = Map.empty; extra = Map.empty}

/// The extra constraints of a component without repetitions, by structural equality of the resolved constraints (round
/// 3, Codex r2 #2: the text `x (k)` of a parameterised type is the same for two instantiations; the locations in a
/// constraint compare by value only, so textual copies of a union are equal)
let private distinctConstraints (l:Asn1AcnAst.AnyConstraint list) = l |> List.distinct

/// The conjunction of two branches (None: contradicting marks, no value satisfies both)
let private mergeSeqInitBranches (a:SeqInitBranch) (b:SeqInitBranch) : SeqInitBranch option =
    let conflict = b.presence |> Map.exists (fun k v -> match a.presence.TryFind k with Some v2 -> v2 <> v | None -> false)
    match conflict with
    | true  -> None
    | false ->
        Some { presence = Map.fold (fun m k v -> Map.add k v m) a.presence b.presence
               extra = Map.fold (fun m k v -> Map.add k (distinctConstraints ((match Map.tryFind k m with Some l -> l | None -> []) @ v)) m) a.extra b.extra }

/// More branches than this: not decided (master's init); checked after every union / intersection step, on the branches
/// without repetitions (round 2, Codex #6a: 7 copies of `(A | B)` intersected are 3 branches, {A}, {B}, {A, B}), so the
/// work of one step is at most cap x cap merges
let private seqInitBranchCap = 64

let private distinctBranches (bs:SeqInitBranch list) : SeqInitBranch list option =
    let d = bs |> List.distinctBy (fun b -> b.presence, b.extra |> Map.map (fun _ l -> l |> List.sortBy (fun c -> c.ASN1)))
    match d.Length > seqInitBranchCap with
    | true  -> None
    | false -> Some d

let private intersectBranches (b1:SeqInitBranch list) (b2:SeqInitBranch list) : SeqInitBranch list option =
    distinctBranches [for x in b1 do for y in b2 do match mergeSeqInitBranches x y with Some z -> yield z | None -> ()]

/// The branches of c: union and the root with its extension additions (the validator's OR) concatenate, an intersection
/// merges pairwise (contradicting marks drop the pair), a root constraint is its operand, a single value is TRUE (the
/// validator ignores it: DastValidate2 valToStrFunc). None: EXCEPT / ALL EXCEPT (no normal form), or over the cap
let rec private seqConDnf (c:Asn1AcnAst.SeqConstraint) : SeqInitBranch list option =
    match c with
    | Asn1AcnAst.SeqOrChWithComponentsConstraint (_, ncs) ->
        let presence =
            ncs |> List.choose (fun nc ->
                match nc.Mark with
                | Asn1Ast.MarkPresent                       -> Some (nc.Name.Value, true)
                | Asn1Ast.MarkAbsent                        -> Some (nc.Name.Value, false)
                | Asn1Ast.NoMark | Asn1Ast.MarkOptional     -> None) |> Map.ofList
        let extra = ncs |> List.choose (fun nc -> nc.Constraint |> Option.map (fun ac -> nc.Name.Value, [ac])) |> Map.ofList
        Some [{presence = presence; extra = extra}]
    | Asn1AcnAst.SeqOrChSingleValueConstraint _             -> Some [emptySeqInitBranch]
    | Asn1AcnAst.SeqOrChUnionConstraint (_, c1, c2, _)
    | Asn1AcnAst.SeqOrChRootConstraint2 (_, c1, c2)         ->
        match seqConDnf c1, seqConDnf c2 with
        | Some b1, Some b2 -> distinctBranches (b1 @ b2)
        | _                -> None
    | Asn1AcnAst.SeqOrChIntersectionConstraint (_, c1, c2)  ->
        match seqConDnf c1, seqConDnf c2 with
        | Some b1, Some b2 -> intersectBranches b1 b2
        | _                -> None
    | Asn1AcnAst.SeqOrChRootConstraint (_, c1)              -> seqConDnf c1
    | Asn1AcnAst.SeqOrChAllExceptConstraint _
    | Asn1AcnAst.SeqOrChExceptConstraint _                  -> None

/// The disjunctive normal form of the constraints of a SEQUENCE that the front end does not push into the components
/// (the top-level WITH COMPONENTS already are: optionality, withcons). None: there is no such constraint, or one the
/// normal form does not express, or more than seqInitBranchCap branches (master's init). Some []: no value satisfies them.
let seqInitBranches (o:Asn1AcnAst.Sequence) : SeqInitBranch list option =
    let unpushed = (o.cons @ o.withcons) |> List.filter (fun c -> not (seqConPushedDown c))
    match unpushed with
    | [] -> None
    | _  ->
        unpushed |> List.fold (fun acc c ->
            match acc, seqConDnf c with
            | Some bs, Some cs -> intersectBranches bs cs
            | _                -> None) (Some [emptySeqInitBranch])

let rec private resolveInitType (t:Asn1AcnAst.Asn1Type) : Asn1AcnAst.Asn1Type =
    match t.Kind with
    | Asn1AcnAst.ReferenceType rt -> resolveInitType rt.resolvedType
    | _ -> t

let rec private seqOfConHasWithComponent (c:Asn1AcnAst.SequenceOfConstraint) : bool =
    match c with
    | Asn1AcnAst.SeqOfSeqWithComponentConstraint _          -> true
    | Asn1AcnAst.SeqOfSizeUnionConstraint (_, c1, c2, _) | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, c1, c2)
    | Asn1AcnAst.SeqOfSizeExceptConstraint (_, c1, c2) | Asn1AcnAst.SeqOfSizeRootConstraint2 (_, c1, c2) ->
        seqOfConHasWithComponent c1 || seqOfConHasWithComponent c2
    | Asn1AcnAst.SeqOfSizeAllExceptConstraint (_, c1) | Asn1AcnAst.SeqOfSizeRootConstraint (_, c1) -> seqOfConHasWithComponent c1
    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _ | Asn1AcnAst.SeqOfSizeConstraint _ -> false

/// The type t under one more constraint (a branch's constraint of a component), for the evaluators: a primitive gets it
/// in its withcons (also what its init functions are built from), a reference its resolved type (a component typed
/// by a type assignment, `a MyInt`); evaluation only: a SEQUENCE gets it as a constraint the front end did not push (its
/// normal form then decides), a CHOICE a top-level WITH COMPONENTS as alternative optionality and alternative
/// constraints (what the CHOICE arm of initValueAcceptedBy reads), a SEQUENCE OF a SIZE in its withcons and a WITH
/// COMPONENT in its element. None: not modelled (the branch is undecided for that component)
let rec addInitConstraint (t:Asn1AcnAst.Asn1Type) (ac:Asn1AcnAst.AnyConstraint) : Asn1AcnAst.Asn1Type option =
    let k (kind:Asn1AcnAst.Asn1TypeKind) = Some {t with Kind = kind}
    match t.Kind, ac with
    | Asn1AcnAst.ReferenceType rt, _ ->
        addInitConstraint rt.resolvedType ac |> Option.map (fun rs -> {t with Kind = Asn1AcnAst.ReferenceType {rt with resolvedType = rs}})
    | Asn1AcnAst.Integer o, Asn1AcnAst.IntegerTypeConstraint c          -> k (Asn1AcnAst.Integer {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.Real o, Asn1AcnAst.RealTypeConstraint c                -> k (Asn1AcnAst.Real {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.Boolean o, Asn1AcnAst.BoolConstraint c                 -> k (Asn1AcnAst.Boolean {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.Enumerated o, Asn1AcnAst.EnumConstraint c              -> k (Asn1AcnAst.Enumerated {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.IA5String o, Asn1AcnAst.IA5StringConstraint c          -> k (Asn1AcnAst.IA5String {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.NumericString o, Asn1AcnAst.IA5StringConstraint c      -> k (Asn1AcnAst.NumericString {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.OctetString o, Asn1AcnAst.OctetStringConstraint c      -> k (Asn1AcnAst.OctetString {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.BitString o, Asn1AcnAst.BitStringConstraint c          -> k (Asn1AcnAst.BitString {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.ObjectIdentifier o, Asn1AcnAst.ObjectIdConstraint c    -> k (Asn1AcnAst.ObjectIdentifier {o with withcons = o.withcons @ [c]})
    | Asn1AcnAst.NullType _, Asn1AcnAst.NullConstraint                  -> Some t
    | Asn1AcnAst.Sequence o, Asn1AcnAst.SeqConstraint c ->
        // wrapped in a root constraint (the validator's identity): a top-level WITH COMPONENTS here is not in the
        // components (seqConPushedDown), so seqInitBranches of the component decides it
        k (Asn1AcnAst.Sequence {o with cons = o.cons @ [Asn1AcnAst.SeqOrChRootConstraint (c.ASN1, c)]})
    | Asn1AcnAst.Choice o, Asn1AcnAst.ChoiceConstraint (Asn1AcnAst.SeqOrChWithComponentsConstraint (_, ncs)) ->
        let alt (ch:Asn1AcnAst.ChChildInfo) : Asn1AcnAst.ChChildInfo option =
            match ncs |> List.tryFind (fun nc -> nc.Name.Value = ch.Name.Value) with
            | None    -> Some ch
            | Some nc ->
                let opt =
                    match nc.Mark, ch.Optionality with
                    | (Asn1Ast.NoMark | Asn1Ast.MarkOptional), x                                -> Some x
                    | Asn1Ast.MarkPresent, (None | Some Asn1AcnAst.ChoiceAlwaysPresent)         -> Some (Some Asn1AcnAst.ChoiceAlwaysPresent)
                    | Asn1Ast.MarkAbsent, (None | Some Asn1AcnAst.ChoiceAlwaysAbsent)           -> Some (Some Asn1AcnAst.ChoiceAlwaysAbsent)
                    | Asn1Ast.MarkPresent, Some Asn1AcnAst.ChoiceAlwaysAbsent
                    | Asn1Ast.MarkAbsent, Some Asn1AcnAst.ChoiceAlwaysPresent                   -> None
                let ty =
                    match nc.Constraint with
                    | None    -> Some ch.Type
                    | Some ic -> addInitConstraint ch.Type ic
                Option.map2 (fun op ty -> {ch with Optionality = op; Type = ty}) opt ty
        let alts = o.children |> List.map alt
        match alts |> List.forall Option.isSome with
        | true  -> k (Asn1AcnAst.Choice {o with children = alts |> List.choose id})
        | false -> None
    | Asn1AcnAst.SequenceOf o, Asn1AcnAst.SequenceOfConstraint (Asn1AcnAst.SeqOfSeqWithComponentConstraint (_, ic, _)) ->
        addInitConstraint o.child ic |> Option.bind (fun ch -> k (Asn1AcnAst.SequenceOf {o with child = ch}))
    // round 3 (Codex r2 #3): only a constraint the count evaluator decides (not a single value): else not modelled
    | Asn1AcnAst.SequenceOf o, Asn1AcnAst.SequenceOfConstraint c when not (seqOfConHasWithComponent c) && (seqOfCountAccepted false 0I c).IsSome ->
        k (Asn1AcnAst.SequenceOf {o with withcons = o.withcons @ [c]})
    | _ -> None

/// A primitive component under a branch's constraints, when its init value (the *InitValue functions the init functions
/// print) is accepted by them (the component resolved through references: the type its init functions are built from)
let branchPrimitive (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (extra:Asn1AcnAst.AnyConstraint list) : Asn1AcnAst.Asn1Type option =
    let rt = resolveInitType t
    match rt.Kind with
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.IA5String _
    | Asn1AcnAst.NumericString _ | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.ObjectIdentifier _ ->
        let t' = extra |> List.fold (fun acc ac -> acc |> Option.bind (fun x -> addInitConstraint x ac)) (Some rt)
        t' |> Option.filter (fun t' ->
            match t'.Kind with
            | Asn1AcnAst.Integer io         -> isValidValueRanged (DastValidate2.getIntSimplifiedConstraints r io.isUnsigned io.AllCons) (integerInitValue r lm t' io)
            | Asn1AcnAst.Real ro            -> realValueAccepted r lm ro ro.AllCons (realInitValue r lm t' ro)
            | Asn1AcnAst.Boolean bo         -> (booleanInitValue lm bo).IsSome
            | Asn1AcnAst.Enumerated eo      -> (enumeratedInitValue lm eo).IsSome
            | Asn1AcnAst.IA5String so
            | Asn1AcnAst.NumericString so   -> (stringInitValue r lm t' so).IsSome
            | Asn1AcnAst.OctetString oo     -> (octetStringInitValue r lm t' oo).IsSome
            | Asn1AcnAst.BitString bo       -> (bitStringInitValue r lm t' bo).IsSome
            | Asn1AcnAst.ObjectIdentifier oo -> (objectIdInitValue r lm t' oo).IsSome
            | _                             -> false)
    | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Choice _
    | Asn1AcnAst.ReferenceType _ -> None

/// How the init of a SEQUENCE with set operations sets one component in the chosen branch
type BranchChildInit =
    | BranchChildAbsent                             // absent (a mark ABSENT, or an OPTIONAL component the branch
                                                    // constrains to no value it can build: absence satisfies it)
    | BranchChildValue of Asn1AcnAst.Asn1Type       // present, initialised as this primitive (branchPrimitive)

/// The init of a SEQUENCE with set operations (Issue 247)
type SeqInitPlan =
    | SeqInitMaster of InitAcceptance option        // master's init; None: no set operation decided here, Some: whether
                                                    // a branch accepts master's value (InitRejected: no branch built)
    | SeqInitBranch of SeqInitBranch * Map<string, BranchChildInit>   // the components the branch sets (others: master's)

/// Cycle i246b round 2: whether the value C without -ig writes for a SEQUENCE component is a DEFAULT the evaluators do
/// not decide (defaultValueAccepted None: a complex, TIME or NUL-string DEFAULT); the expressions ignore DEFAULT
let defaultUndecided (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (p:Asn1AcnAst.Asn1Child) : bool =
    match p.Optionality, initValueOutput r lm with
    | Some (Asn1AcnAst.Optional {defaultValue = Some dv}), InitStatementsWithDefaults -> (defaultValueAccepted r lm p.Type dv).IsNone
    | Some (Asn1AcnAst.Optional _), _
    | (None | Some Asn1AcnAst.AlwaysAbsent | Some Asn1AcnAst.AlwaysPresent), _ -> false

/// Cycle i246b round 3 (randomised oracle): whether the evaluators decide every constraint of t (initValueAcceptedBy
/// answers false also where it cannot decide: a SEQUENCE OF single value or WITH COMPONENT below a set operation, a
/// CHOICE constraint reaching it through an outer WITH COMPONENT(S), EXCEPT on a SEQUENCE, TIME); a component a branch
/// constrains whose type is not decided makes the branch undecided instead of rejecting
let rec initDecidable (t:Asn1AcnAst.Asn1Type) : bool =
    match t.Kind with
    | Asn1AcnAst.ReferenceType rt -> initDecidable rt.resolvedType
    | Asn1AcnAst.SequenceOf so ->
        (so.cons @ so.withcons) |> List.forall (fun c -> (seqOfCountAccepted false 0I c).IsSome) && initDecidable so.child
    | Asn1AcnAst.Choice ch ->
        ch.withcons.IsEmpty && ch.cons |> List.forall seqConPushedDown && ch.children |> List.forall (fun c -> initDecidable c.Type)
    | Asn1AcnAst.Sequence sq ->
        (seqInitBranches sq).IsSome || ((sq.cons @ sq.withcons) |> List.forall seqConPushedDown)
        && sq.children |> List.forall (fun c -> match c with Asn1AcnAst.Asn1Child a -> initDecidable a.Type | Asn1AcnAst.AcnChild _ -> true)
    | Asn1AcnAst.TimeType _ -> false
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
    | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> true

/// Cycle i246b round 2: seqAcceptance answers per language, dst and src object (keys held weakly), and the depth of
/// nested set operations it is evaluating (deeper than the budget: undecided)
let private seqAcceptanceCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<ILangGeneric, System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.Asn1Type, System.Collections.Generic.Dictionary<Asn1AcnAst.Asn1Type, InitAcceptance option>>>()
let private seqAcceptanceDepth = new System.Threading.ThreadLocal<int>(fun () -> 0)
let private seqAcceptanceDepthBudget = 32
/// round 3: true while seqAcceptance evaluates a branch (initValueAcceptedBy then accepts a nested SEQUENCE by its
/// normal form); false in refInitChoice and every other caller (4.9.180.0's answer: false for set operations)
let private seqDnfInEvaluation = new System.Threading.ThreadLocal<bool>(fun () -> false)
/// round 3 (Codex r2 #5): uncached evaluations per top-level question (reset at depth 0); over the budget: undecided
let private seqAcceptanceWork = new System.Threading.ThreadLocal<int>(fun () -> 0)
let private seqAcceptanceWorkBudget = 500

/// The init of a reference t (kind o): the root typedef's init when the root has the uPER encoding of the merged type
/// and the merged type's validator accepts the root's init value (initValueAcceptedBy: equal init inputs, or the value
/// checked; master's choice whenever master's value is valid, round 2 of cycle i231b); else the referenced type
/// assignment's own init by its own name (`TSub_Initialize`, `TSub_constant`, `TSub_Init`: `typedef TBase TSub`, Ada
/// `subtype TSub is TBase`) when that type assignment's type, which carries the alias's constraints, has the merged
/// type's init inputs; else the merged type's own init. A complex merged type whose tree defines a typedef the backend
/// does not declare keeps master's choice (the union of WITH COMPONENTS of 20-WithComponents/006: Issue 247).
let rec refInitChoice (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) : RefInitChoice =
    // round 3: the same answer inside and outside a set-operation evaluation (its initValueAcceptedBy calls do not
    // accept by a normal form, as in 4.9.180.0, seqDnfInEvaluation)
    let saved = seqDnfInEvaluation.Value
    seqDnfInEvaluation.Value <- false
    try asMasterDecision (fun () -> refInitChoiceBody r lm t o)
    finally seqDnfInEvaluation.Value <- saved

and private refInitChoiceBody (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) : RefInitChoice =
    match lm.lg.initValueModel with
    | InitValuesAsMaster -> refInitChoiceAsMaster r o
    | InitValuesTheValidatorAccepts ->
        let rootT = Asn1AcnAstUtilFunctions.GetActualTypeByName r o.modName o.tasName
        // cycle i246b: a merged SEQUENCE with set operations of WITH COMPONENTS (Issue 247) first takes the choice of
        // 4.9.180.0 (which did not evaluate them: equal init inputs only), whose value is then checked
        // (resolved: the merged type of an alias of an alias can itself be a reference, round 3)
        let mergedSetOps =
            match (resolveInitType o.resolvedType).Kind with
            | Asn1AcnAst.Sequence b -> (seqInitBranches b).IsSome
            | _                     -> false
        let rootAccepted =
            match mergedSetOps with
            | false -> initValueAcceptedBy r lm rootT o.resolvedType
            | true  -> initEquivalence rootT o.resolvedType
        match TypesEquivalence.uperEquivalence rootT o.resolvedType && rootAccepted with
        | true  -> RefInitRoot
        | false ->
            let tasType = referencedTasType r o
            let tasCall =
                match initEquivalence tasType o.resolvedType, lm.lg.definitionOrRef tasType.typeDefinitionOrReference with
                | true, TypeDefinition td ->
                    let funcName = td.typedefName + (lm.init.methodNameSuffix())
                    let globalName = td.typedefName + "_constant"
                    match lm.lg.hasModules && t.id.ModName <> o.modName.Value with
                    | false -> Some (RefInitTas (funcName, globalName))
                    | true  -> Some (RefInitTas (lm.lg.constructCrossModuleFuncPrefix (ToC o.modName.Value) + funcName, lm.lg.constructCrossModuleTypeDefPrefix (ToC o.modName.Value) + globalName))
                | true, ReferenceToExistingDefinition _
                | false, _ -> None
            let choice180 =
                match tasCall with
                | Some c -> c
                | None ->
                    match t.isComplexType, mergedTypedefsDeclared r lm o.resolvedType with
                    | false, _ | true, true -> RefInitOwn
                    | true, false -> refInitChoiceAsMaster r o
            // cycle i246b: the merged type's own init (RefInitOwn) and a type assignment with its init inputs
            // (RefInitTas) print the value seqInitPlan chooses; the root's init is kept unless a branch rejects its value
            // and the merged type's own init prints a valid one (master's value accepted, or a branch built): its tree
            // is printable then (createSequenceInitFunc: a component whose typedef is not declared takes its own init)
            match mergedSetOps, choice180 with
            | false, _
            | true, (RefInitOwn | RefInitTas _) -> choice180
            | true, RefInitRoot ->
                match seqAcceptance r lm rootT o.resolvedType with
                | None | Some InitAccepted | Some InitUndecided -> RefInitRoot
                | Some InitRejected ->
                    let plan = seqInitPlan r lm o.resolvedType
                    // round 3 (Codex r2 #1): C -ig / Ada print an absent component's payload too (by its typedef's
                    // constant / init function), so it must be printable itself; C statements skip it
                    let setByBranch =
                        match plan with
                        | SeqInitBranch (_, m) ->
                            m |> Map.toList |> List.filter (fun (_, ci) ->
                                match ci, initValueOutput r lm with
                                | BranchChildAbsent, InitExpressionsWithoutDefaults -> false
                                | BranchChildAbsent, InitStatementsWithDefaults
                                | BranchChildValue _, _                             -> true) |> List.map fst |> Set.ofList
                        | SeqInitMaster _      -> Set.empty
                    match mergedTreePrintableExcept r lm o.resolvedType setByBranch, plan with
                    | true, (SeqInitMaster (Some InitAccepted) | SeqInitBranch _) -> RefInitOwn
                    | true, SeqInitMaster (None | Some InitRejected | Some InitUndecided)
                    | false, _ -> RefInitRoot

/// Cycle i231b (round 2): whether the validator of dst accepts the init value of src, i.e. the value src's own init
/// functions give (src: the root of an alias chain, or the node that defines a typedef; dst: a merged type). Sound,
/// not complete: false where it cannot decide, and the caller then takes the merged type's own init.
/// - equal init inputs (initEquivalence): the same value, valid exactly when dst's own init value is;
/// - a reference src: the value its init gives (refInitChoice: the root's, the type assignment's or its own; a primitive
///   reference prints its own value in the constants and Ada, the root's in a C SEQUENCE child call: both checked);
/// - primitives: src's value (the *InitValue functions the init functions print) against dst's constraints (the
///   *InitValueAccepted evaluators of cycle i231a, validator semantics); no value chosen: false;
/// - SEQUENCE: dst's own constraints are only WITH COMPONENTS, which the front end pushes into the components
///   (AcnCreateFromAntlr: withcons, optionality), so the components decide: presence, and the value the run prints
///   (round 3, initValueOutput: C without -ig writes a DEFAULT, D6; C -ig and Ada ignore it);
/// - CHOICE (round 3): the alternative src's init selects, not ABSENT in dst, its value accepted; dst's constraints are
///   only WITH COMPONENTS of its own (a constraint that reaches it through an outer WITH COMPONENT(S) is not pushed into
///   the alternatives, Issue 246);
/// - SEQUENCE OF (round 3): src's element count accepted by dst's SIZE, and the element value;
/// - TIME with other init inputs: false.
/// Cycle i268b (review b1 L3): a *decision*. Every caller evaluates it under asMasterDecision, where the i268b rules
/// answer as master: refInitChoice (wraps its body), the C child-call choice of createSequenceInitFunc
/// (namedTypedefValueAccepted), seqInitPlan (wraps its body); seqAcceptance / componentValueAccepted are reached only
/// from these. A new caller outside them evaluates with the rules on and must be wrapped too.
and initValueAcceptedBy (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (src:Asn1AcnAst.Asn1Type) (dst:Asn1AcnAst.Asn1Type) : bool =
    initEquivalence src dst ||
    match src.Kind, dst.Kind with
    | Asn1AcnAst.ReferenceType rs, _ ->
        let rootValue () = initValueAcceptedBy r lm (Asn1AcnAstUtilFunctions.GetActualTypeByName r rs.modName rs.tasName) dst
        let ownValue () = initValueAcceptedBy r lm rs.resolvedType dst
        match refInitChoice r lm src rs, src.isComplexType with
        | RefInitRoot, true     -> rootValue ()
        | RefInitRoot, false    -> rootValue () && ownValue ()
        | RefInitTas _, true    -> initValueAcceptedBy r lm (referencedTasType r rs) dst
        | RefInitTas _, false
        | RefInitOwn, true
        | RefInitOwn, false     -> ownValue ()
    | _, Asn1AcnAst.ReferenceType rd -> initValueAcceptedBy r lm src rd.resolvedType
    | Asn1AcnAst.Integer a, Asn1AcnAst.Integer b ->
        // scope cut (integerUnsignedWithNegativeLiteral): such a destination judges master's value of the source
        let v =
            match integerUnsignedWithNegativeLiteral b with
            | true  -> integerMasterInitValue r src a
            | false -> integerInitValue r lm src a
        isValidValueRanged (DastValidate2.getIntSimplifiedConstraints r b.isUnsigned b.AllCons) v
    | Asn1AcnAst.Real a, Asn1AcnAst.Real b -> realValueAccepted r lm b b.AllCons (realInitValue r lm src a)
    | Asn1AcnAst.Boolean a, Asn1AcnAst.Boolean b ->
        (match booleanInitValue lm a with
         | Some v -> isValidValueGeneric b.AllCons (=) v
         | None   -> false)
    | Asn1AcnAst.Enumerated a, Asn1AcnAst.Enumerated b ->
        (match a.items = b.items, enumeratedInitValue lm a with
         | true, Some v -> isValidValueGeneric b.AllCons (fun x (y:Asn1AcnAst.NamedItem) -> x = y.Name.Value) v
         | true, None | false, _ -> false)
    | Asn1AcnAst.IA5String a, Asn1AcnAst.IA5String b
    | Asn1AcnAst.NumericString a, Asn1AcnAst.NumericString b ->
        (match stringInitValue r lm src a with
         | Some v -> stringInitValueAccepted r lm dst b v
         | None   -> false)
    | Asn1AcnAst.OctetString a, Asn1AcnAst.OctetString b ->
        (match octetStringInitValue r lm src a with
         | Some v -> octetStringInitValueAccepted r lm dst b v
         | None   -> false)
    | Asn1AcnAst.BitString a, Asn1AcnAst.BitString b ->
        (match bitStringInitValue r lm src a with
         | Some v -> bitStringInitValueAccepted r lm dst b v
         | None   -> false)
    | Asn1AcnAst.ObjectIdentifier a, Asn1AcnAst.ObjectIdentifier b ->
        (match a.relativeObjectId = b.relativeObjectId, objectIdInitValue r lm src a with
         | true, Some v -> objectIdInitValueAccepted r lm b v
         | true, None | false, _ -> false)
    | Asn1AcnAst.NullType _, Asn1AcnAst.NullType _ -> true
    | Asn1AcnAst.Sequence a, Asn1AcnAst.Sequence b ->
        let asn1 (s:Asn1AcnAst.Sequence) = s.children |> List.choose (fun c -> match c with Asn1AcnAst.Asn1Child a -> Some a | Asn1AcnAst.AcnChild _ -> None)
        let c1, c2 = asn1 a, asn1 b
        let pushedDown (c:Asn1AcnAst.SeqConstraint) =
            match c with
            | Asn1AcnAst.SeqOrChWithComponentsConstraint _      -> true
            | Asn1AcnAst.SeqOrChUnionConstraint _
            | Asn1AcnAst.SeqOrChIntersectionConstraint _
            | Asn1AcnAst.SeqOrChAllExceptConstraint _
            | Asn1AcnAst.SeqOrChExceptConstraint _
            | Asn1AcnAst.SeqOrChRootConstraint _
            | Asn1AcnAst.SeqOrChRootConstraint2 _
            | Asn1AcnAst.SeqOrChSingleValueConstraint _         -> false
        // round 3: presence as the validator sees it (src's init sets every component present that is not ALWAYS
        // ABSENT, an OPTIONAL one too: dst's PRESENT accepts it), and the value of the run's output (initValueOutput):
        // C without -ig writes a DEFAULT unless src's own constraints exclude it (D6), the expressions ignore DEFAULT
        let componentAccepted (p:Asn1AcnAst.Asn1Child) (q:Asn1AcnAst.Asn1Child) =
            // cycle i268b: an OPTIONAL component with no value is initialised absent (optionalComponentHasNoValue)
            let srcPresent =
                match p.Optionality with
                | Some Asn1AcnAst.AlwaysAbsent                                              -> false
                | Some (Asn1AcnAst.Optional _)                                              -> not (optionalComponentHasNoValue r lm p)
                | None | Some Asn1AcnAst.AlwaysPresent                                      -> true
            let valueAccepted () = componentValueAccepted r lm p q.Type
            p.Name.Value = q.Name.Value &&
            (match srcPresent, q.Optionality with
             | false, (Some Asn1AcnAst.AlwaysAbsent | Some (Asn1AcnAst.Optional _))        -> true
             | false, (None | Some Asn1AcnAst.AlwaysPresent)                               -> false
             | true, Some Asn1AcnAst.AlwaysAbsent                                          -> false
             | true, (None | Some Asn1AcnAst.AlwaysPresent | Some (Asn1AcnAst.Optional _)) -> valueAccepted ())
        match (b.cons @ b.withcons) |> List.forall pushedDown with
        | true  -> c1.Length = c2.Length && List.forall2 componentAccepted c1 c2
        // cycle i246b: set operations of WITH COMPONENTS (Issue 247): accepted when a branch of their normal form accepts
        // src's value (seqAcceptance). Invariant (monotonicity, Fable review F6): src is modelled by its components'
        // own values, also when src's own init overrides them (seqInitPlan); a dst that has src's constraints and more
        // accepts the modelled value only if a branch of src's own constraints accepts it, and then src keeps master's
        // value, so the modelled value is the printed one (an undecided src keeps master's value too)
        // round 3 (randomised oracle): only inside a set-operation evaluation (seqAcceptance); the i231b callers
        // (refInitChoice, the C child call) answer false as 4.9.180.0 did, so their text does not move
        | false -> seqDnfInEvaluation.Value && seqAcceptance r lm src dst = Some InitAccepted
    // round 3: the alternative src's init selects, accepted by dst. A WITH COMPONENTS in a CHOICE's own constraints
    // (cons) is pushed into the alternatives (AcnCreateFromAntlr: optionality, withcons); one that reaches the CHOICE
    // through an outer WITH COMPONENT(S) (withcons) is not (Issue 246), nor are set operations: not decided
    | Asn1AcnAst.Choice a, Asn1AcnAst.Choice b ->
        let pushedDown (c:Asn1AcnAst.ChoiceConstraint) =
            match c with
            | Asn1AcnAst.SeqOrChWithComponentsConstraint _      -> true
            | Asn1AcnAst.SeqOrChUnionConstraint _
            | Asn1AcnAst.SeqOrChIntersectionConstraint _
            | Asn1AcnAst.SeqOrChAllExceptConstraint _
            | Asn1AcnAst.SeqOrChExceptConstraint _
            | Asn1AcnAst.SeqOrChRootConstraint _
            | Asn1AcnAst.SeqOrChRootConstraint2 _
            | Asn1AcnAst.SeqOrChSingleValueConstraint _         -> false
        let selected = initAlternativeOrder lm (fun (c:Asn1AcnAst.ChChildInfo) -> c.Optionality) (fun (c:Asn1AcnAst.ChChildInfo) -> typeHasNoValue r c.Type) a.children |> List.tryHead
        b.withcons.IsEmpty && b.cons |> List.forall pushedDown &&
        a.children.Length = b.children.Length &&
        List.forall2 (fun (p:Asn1AcnAst.ChChildInfo) (q:Asn1AcnAst.ChChildInfo) -> p.Name.Value = q.Name.Value) a.children b.children &&
        (match selected with
         | None   -> false
         | Some p ->
            b.children |> List.forall (fun (q:Asn1AcnAst.ChChildInfo) ->
                match q.Name.Value = p.Name.Value, q.Optionality with
                | true, Some Asn1AcnAst.ChoiceAlwaysAbsent                  -> false
                | true, (None | Some Asn1AcnAst.ChoiceAlwaysPresent)        -> initValueAcceptedBy r lm p.Type q.Type
                | false, Some Asn1AcnAst.ChoiceAlwaysPresent                -> false
                | false, (None | Some Asn1AcnAst.ChoiceAlwaysAbsent)        -> true))
    // round 3: src's element count (as createSequenceOfInitFunc: the typedef's size when fixed, else seqOfInitCount,
    // cycle i268b) accepted by dst's constraints, and, when there are elements, the element value
    | Asn1AcnAst.SequenceOf a, Asn1AcnAst.SequenceOf b ->
        let n =
            match typedefIsFixedSize r src with
            | true  -> a.maxSize.uper
            | false -> seqOfInitCount r lm src a
        let dstFixed = typedefIsFixedSize r dst
        (b.cons @ b.withcons) |> List.forall (fun c -> seqOfCountAccepted dstFixed n c = Some true) &&
        (n = 0I || initValueAcceptedBy r lm a.child b.child)
    | Asn1AcnAst.Integer _, _ | Asn1AcnAst.Real _, _ | Asn1AcnAst.Boolean _, _ | Asn1AcnAst.Enumerated _, _
    | Asn1AcnAst.IA5String _, _ | Asn1AcnAst.NumericString _, _ | Asn1AcnAst.OctetString _, _ | Asn1AcnAst.BitString _, _
    | Asn1AcnAst.ObjectIdentifier _, _ | Asn1AcnAst.NullType _, _ | Asn1AcnAst.TimeType _, _
    | Asn1AcnAst.Sequence _, _ | Asn1AcnAst.SequenceOf _, _ | Asn1AcnAst.Choice _, _ -> false

/// Whether the value a SEQUENCE component p's init gives (round 3, initValueOutput: C without -ig writes a DEFAULT
/// unless p's own constraints exclude it, D6; the expressions ignore DEFAULT) is accepted by the type qType
and componentValueAccepted (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (p:Asn1AcnAst.Asn1Child) (qType:Asn1AcnAst.Asn1Type) : bool =
    let writtenDefault =
        match p.Optionality, initValueOutput r lm with
        | Some (Asn1AcnAst.Optional opt), InitStatementsWithDefaults                -> opt.defaultValue
        | Some (Asn1AcnAst.Optional _), InitExpressionsWithoutDefaults
        | (None | Some Asn1AcnAst.AlwaysAbsent | Some Asn1AcnAst.AlwaysPresent), _  -> None
    match writtenDefault with
    | None    -> initValueAcceptedBy r lm p.Type qType
    | Some dv ->
        match defaultValueAccepted r lm p.Type dv with
        | Some false -> initValueAcceptedBy r lm p.Type qType
        | Some true  -> defaultValueAccepted r lm qType dv = Some true
        // a DEFAULT the evaluators do not decide (complex, TIME, a string with a NUL)
        | None       -> false

/// Cycle i246b: the three-valued acceptance of src's init value by dst, a SEQUENCE with set operations of WITH
/// COMPONENTS (None: dst has none, seqInitBranches). A branch is pushed into dst's components (marks -> optionality,
/// extra constraints -> addInitConstraint) and checked by initValueAcceptedBy; a component whose constraint is not
/// modelled (addInitConstraint None, or nested set operations that are undecided) keeps its type: the branch rejects when
/// the rest rejects, else it is undecided. Accepted when a branch accepts, else undecided when one is, else rejected.
and seqAcceptance (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (src:Asn1AcnAst.Asn1Type) (dst:Asn1AcnAst.Asn1Type) : InitAcceptance option =
    // round 2 (Codex #6b): one answer per (language, dst, src) object pair: a nested component's acceptance is asked
    // by the branch push (pushChild) and again by initValueAcceptedBy on the pushed type (the same objects), which
    // doubled the work at every nesting level (2^depth). Nested set operations deeper than seqAcceptanceDepthBudget:
    // undecided (master's init)
    let perDst = seqAcceptanceCache.GetValue(lm.lg, fun _ -> System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.Asn1Type, System.Collections.Generic.Dictionary<Asn1AcnAst.Asn1Type, InitAcceptance option>>())
    let perSrc = perDst.GetValue(dst, fun _ -> System.Collections.Generic.Dictionary<Asn1AcnAst.Asn1Type, InitAcceptance option>(HashIdentity.Reference))
    match perSrc.TryGetValue src with
    | true, a  -> a
    | false, _ ->
        if seqAcceptanceDepth.Value = 0 then seqAcceptanceWork.Value <- 0
        seqAcceptanceWork.Value <- seqAcceptanceWork.Value + 1
        let a =
            match seqAcceptanceDepth.Value >= seqAcceptanceDepthBudget || seqAcceptanceWork.Value > seqAcceptanceWorkBudget with
            | true  ->
                match resolveInitType dst with
                | {Kind = Asn1AcnAst.Sequence b} when (seqInitBranches b).IsSome -> Some InitUndecided
                | _ -> None
            | false ->
                seqAcceptanceDepth.Value <- seqAcceptanceDepth.Value + 1
                let savedFlag = seqDnfInEvaluation.Value
                seqDnfInEvaluation.Value <- true
                try seqAcceptanceUncached r lm src dst
                finally
                    seqAcceptanceDepth.Value <- seqAcceptanceDepth.Value - 1
                    seqDnfInEvaluation.Value <- savedFlag
        perSrc.[src] <- a
        a

and private seqAcceptanceUncached (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (src:Asn1AcnAst.Asn1Type) (dst:Asn1AcnAst.Asn1Type) : InitAcceptance option =
    let dstR = resolveInitType dst
    match dstR.Kind with
    | Asn1AcnAst.Sequence b ->
        match seqInitBranches b with
        | None    -> None
        | Some bs ->
            let srcChild (nm:string) =
                match (resolveInitType src).Kind with
                | Asn1AcnAst.Sequence a -> a.children |> List.tryPick (fun c -> match c with Asn1AcnAst.Asn1Child x when x.Name.Value = nm -> Some x | Asn1AcnAst.Asn1Child _ | Asn1AcnAst.AcnChild _ -> None)
                | _ -> None
            let branch (br:SeqInitBranch) : InitAcceptance =
                // Some false: a mark no value satisfies (ABSENT on a component that is always present, PRESENT on
                // one always absent: an outer WITH COMPONENT(S) pushed the other mark, `Sub ::= Outer (WITH COMPONENTS
                // {t (WITH COMPONENTS {..., b PRESENT})})` with t Titi); a mark on a mandatory component at the same
                // level is a front-end error ("Component a is not optional")
                let marksSatisfiable =
                    b.children |> List.forall (fun c ->
                        match c with
                        | Asn1AcnAst.AcnChild _ -> true
                        | Asn1AcnAst.Asn1Child a ->
                            match br.presence.TryFind a.Name.Value, a.Optionality with
                            | None, _
                            | Some true, (None | Some (Asn1AcnAst.Optional _) | Some Asn1AcnAst.AlwaysPresent)
                            | Some false, (Some (Asn1AcnAst.Optional _) | Some Asn1AcnAst.AlwaysAbsent)  -> true
                            | Some true, Some Asn1AcnAst.AlwaysAbsent
                            | Some false, (None | Some Asn1AcnAst.AlwaysPresent)                        -> false)
                // round 2 (Codex #6b): a nested complex component's branch constraint is decided once, here; the pushed
                // type then carries the component's own type (accepted) or the branch is rejected, so the evaluation of
                // the pushed type does not evaluate the nested set operations a second time (2^depth before)
                let nestedRejected = ref false
                let pushChild (c:Asn1AcnAst.SeqChildInfo) : Asn1AcnAst.SeqChildInfo * bool =
                    match c with
                    | Asn1AcnAst.AcnChild _ -> c, false
                    | Asn1AcnAst.Asn1Child a ->
                        let opt =
                            match br.presence.TryFind a.Name.Value, a.Optionality with
                            | Some true, (Some (Asn1AcnAst.Optional _) | Some Asn1AcnAst.AlwaysPresent)     -> Some (Some Asn1AcnAst.AlwaysPresent)
                            | Some false, (Some (Asn1AcnAst.Optional _) | Some Asn1AcnAst.AlwaysAbsent)     -> Some (Some Asn1AcnAst.AlwaysAbsent)
                            | None, x
                            | Some true, (None as x)                                                        -> Some x
                            | Some true, Some Asn1AcnAst.AlwaysAbsent
                            | Some false, (None | Some Asn1AcnAst.AlwaysPresent)                            -> None
                        let ty =
                            match br.extra.TryFind a.Name.Value with
                            | None | Some [] -> Some a.Type
                            | Some ex ->
                                let ty' = ex |> List.fold (fun acc ac -> acc |> Option.bind (fun x -> addInitConstraint x ac)) (Some a.Type)
                                // round 3: a type the evaluators do not decide: not modelled (undecided)
                                let ty' = ty' |> Option.filter initDecidable
                                // nested set operations of a complex component: their own three-valued answer
                                match ty', srcChild a.Name.Value with
                                // (a src component whose printed value is an undecided DEFAULT is left out below)
                                | Some t2, Some sc when (resolveInitType t2).isComplexType && sc.Optionality <> Some Asn1AcnAst.AlwaysAbsent && not (defaultUndecided r lm sc) ->
                                    match seqAcceptance r lm sc.Type t2 with
                                    | Some InitUndecided    -> None
                                    | Some InitAccepted     -> Some a.Type
                                    | Some InitRejected     -> nestedRejected.Value <- true; ty'
                                    | None                  -> ty'
                                | Some _, _ | None, _ -> ty'
                        match opt, ty with
                        | Some op, Some ty  -> Asn1AcnAst.Asn1Child {a with Optionality = op; Type = ty}, false
                        | Some op, None     -> Asn1AcnAst.Asn1Child {a with Optionality = op}, true
                        | None, Some ty     -> Asn1AcnAst.Asn1Child {a with Type = ty}, true
                        | None, None        -> c, true
                let pushed = b.children |> List.map pushChild
                let marksSatisfiable = marksSatisfiable && not nestedRejected.Value
                // round 2 (Codex #2): a component of src whose written DEFAULT the evaluators do not decide (C without
                // -ig, a complex DEFAULT) is undecided, not rejected: the component is left out of the evaluation
                // (src printed present: an ABSENT mark rejects) and the branch is at best undecided; src not a
                // SEQUENCE itself (a reference: its printed value is the root's): undecided unless the marks reject
                let undecidedDefaults =
                    match (resolveInitType src).Kind with
                    | Asn1AcnAst.Sequence a ->
                        a.children |> List.choose (fun c ->
                            match c with
                            | Asn1AcnAst.Asn1Child p when defaultUndecided r lm p -> Some p.Name.Value
                            | Asn1AcnAst.Asn1Child _ | Asn1AcnAst.AcnChild _ -> None)
                    | _ -> []
                let withoutUndecided (children:Asn1AcnAst.SeqChildInfo list) =
                    children |> List.filter (fun c ->
                        match c with
                        | Asn1AcnAst.Asn1Child p -> not (List.contains p.Name.Value undecidedDefaults)
                        | Asn1AcnAst.AcnChild _ -> true)
                let pushedChildren = pushed |> List.map fst
                let pushedT (children:Asn1AcnAst.SeqChildInfo list) =
                    {dstR with Kind = Asn1AcnAst.Sequence {b with children = children
                                                                  cons = b.cons |> List.filter seqConPushedDown
                                                                  withcons = b.withcons |> List.filter seqConPushedDown}}
                let anyUndecided = pushed |> List.exists snd
                match undecidedDefaults, src.Kind with
                | [], _ ->
                    match marksSatisfiable && initValueAcceptedBy r lm src (pushedT pushedChildren), anyUndecided with
                    | false, _      -> InitRejected
                    | true, true    -> InitUndecided
                    | true, false   -> InitAccepted
                | _ :: _, Asn1AcnAst.Sequence a ->
                    let absentMark = undecidedDefaults |> List.exists (fun nm -> br.presence.TryFind nm = Some false)
                    let src' = {src with Kind = Asn1AcnAst.Sequence {a with children = withoutUndecided a.children}}
                    match marksSatisfiable && not absentMark && initValueAcceptedBy r lm src' (pushedT (withoutUndecided pushedChildren)) with
                    | false -> InitRejected
                    | true  -> InitUndecided
                | _ :: _, _ ->
                    match marksSatisfiable with
                    | false -> InitRejected
                    | true  -> InitUndecided
            let results = bs |> Seq.map branch |> Seq.cache
            // round 3 (randomised oracle): initValueAcceptedBy answers false also where it cannot decide (a SEQUENCE OF
            // single value pushed by an outer WITH COMPONENTS, ...). A rejection counts only when src's value passes the
            // constraints without the set operations (the empty branch: dst's pushed constraints); else undecided
            match results |> Seq.exists (fun x -> x = InitAccepted), results |> Seq.exists (fun x -> x = InitUndecided) with
            | true, _       -> Some InitAccepted
            | false, true   -> Some InitUndecided
            | false, false  ->
                match branch emptySeqInitBranch with
                | InitRejected                  -> Some InitUndecided
                | InitAccepted | InitUndecided  -> Some InitRejected
    | _ -> None

/// Cycle i246b: the init of a SEQUENCE t whose constraints hold set operations of WITH COMPONENTS (Issue 247), from
/// Asn1AcnAst only, so that the init of a reference to t (refInitChoice) and t's own init (createSequenceInitFunc) take
/// one decision: master's value when a branch accepts it or the evaluators cannot decide (seqAcceptance); else the first
/// branch it can build: presence by the branch's marks, each component the branch constrains initialised under the
/// branch's constraints (branchPrimitive), or absent when it is OPTIONAL, unmarked and no such value is built (the
/// validator checks its inner constraint only when it is present). No branch built: master's value (never worse).
/// Cycle i268b (review b1 L3): a decision, evaluated under asMasterDecision here (the i268b rules answer as master
/// inside; see initValueAcceptedBy for the other wrapped entry points)
and seqInitPlan (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : SeqInitPlan =
    asMasterDecision (fun () -> seqInitPlanBody r lm t)

and private seqInitPlanBody (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : SeqInitPlan =
    match lm.lg.initValueModel, t.Kind with
    | InitValuesAsMaster, _ -> SeqInitMaster None
    | InitValuesTheValidatorAccepts, Asn1AcnAst.Sequence o ->
        match seqInitBranches o with
        | None    -> SeqInitMaster None
        | Some bs ->
            match seqAcceptance r lm t t with
            | None                  -> SeqInitMaster None
            | Some InitAccepted     -> SeqInitMaster (Some InitAccepted)
            | Some InitUndecided    -> SeqInitMaster (Some InitUndecided)
            | Some InitRejected     ->
                let asn1Children = o.children |> List.choose (fun c -> match c with Asn1AcnAst.Asn1Child a -> Some a | Asn1AcnAst.AcnChild _ -> None)
                // None: the branch cannot be built; Some None: the component as master's init sets it
                let childPlan (br:SeqInitBranch) (a:Asn1AcnAst.Asn1Child) : BranchChildInit option option =
                    match a.Optionality, br.presence.TryFind a.Name.Value, br.extra.TryFind a.Name.Value with
                    | Some Asn1AcnAst.AlwaysAbsent, Some true, _                        -> None
                    | Some Asn1AcnAst.AlwaysAbsent, _, _                                -> Some None
                    | (None | Some Asn1AcnAst.AlwaysPresent), Some false, _             -> None
                    | Some (Asn1AcnAst.Optional _), Some false, _                       -> Some (Some BranchChildAbsent)
                    | _, _, (None | Some []) when undeclaredValueSet r lm a.Type ->
                        match branchPrimitive r lm a.Type [] with
                        | Some t'   -> Some (Some (BranchChildValue t'))
                        | None      -> Some None
                    | _, _, (None | Some [])                -> Some None
                    // round 2 (Codex #2): a written DEFAULT the evaluators do not decide, constrained by the branch: not built
                    | _, _, Some _ when defaultUndecided r lm a -> None
                    | _, mark, Some ex ->
                        // master's value of the component, when the branch's constraints accept it, keeps its text
                        let masterValueKept () =
                            match ex |> List.fold (fun acc ac -> acc |> Option.bind (fun x -> addInitConstraint x ac)) (Some a.Type) with
                            | Some t2   -> componentValueAccepted r lm a t2
                            | None      -> false
                        match masterValueKept () with
                        | true  -> Some None
                        | false ->
                        match branchPrimitive r lm a.Type ex, a.Optionality, mark with
                        | Some t', _, _                                     -> Some (Some (BranchChildValue t'))
                        | None, Some (Asn1AcnAst.Optional _), None          -> Some (Some BranchChildAbsent)
                        | None, Some (Asn1AcnAst.Optional _), Some true
                        | None, (None | Some Asn1AcnAst.AlwaysPresent), _   -> None
                let plan (br:SeqInitBranch) =
                    let cps = asn1Children |> List.map (fun a -> a.Name.Value, childPlan br a)
                    match cps |> List.forall (fun (_, cp) -> cp.IsSome) with
                    | true  -> Some (SeqInitBranch (br, cps |> List.choose (fun (nm, cp) -> cp.Value |> Option.map (fun x -> nm, x)) |> Map.ofList))
                    | false -> None
                match bs |> List.tryPick plan with
                | Some p -> p
                | None   -> SeqInitMaster (Some InitRejected)
    | InitValuesTheValidatorAccepts, _ -> SeqInitMaster None

/// How C initTas (without -ig) initialises a SEQUENCE child whose typedef is a ReferenceToExistingDefinition
type private ChildInitCall =
    | CallNamedTypedefInit          // the init function of the typedef the child names (master)
    | CallTasInit of string         // the referenced type assignment's own init function (RefInitTas)
    | ChildOwnStatements            // no call: the child's own init statements

let createSequenceOfInitFunc (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.SequenceOf  ) (typeDefinition:TypeDefinitionOrReference) (childType:Asn1Type)  =
    let initFixedSequenceOf                     = lm.init.initFixedSequenceOf
    let initVarSizeSequenceOf                   = lm.init.initVarSizeSequenceOf
    let initTestCaseSizeSequenceOf_innerItem    = lm.init.initTestCaseSizeSequenceOf_innerItem
    let initTestCaseSizeSequenceOf              = lm.init.initTestCaseSizeSequenceOf
    let initChildWithInitFunc                   = lm.init.initChildWithInitFunc
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let vl =
            match v.ActualValue with
            | SeqOfValue childVals ->
                childVals |>
                List.mapi(fun i chv ->
                    let new_arg = lm.lg.getArrayItem p.accessPath ((i+lm.lg.ArrayStartIndex).ToString()) childType.isIA5String
                    let ret = childType.initFunction.initByAsn1Value ({p with accessPath = new_arg}) chv.kind
                    match lm.lg.supportsStaticVerification with
                    | false     -> ret
                    | true   when i>0 -> ret
                    | true   ->
                        // in the first array we have to emit a pragma Annotate false_positive, otherwise gnatprove emit an error
                        let pragma = lm.init.initSequence_pragma (p.accessPath.joined lm.lg)
                        ret + pragma
                    )
            | _               -> raise(BugErrorException "UnexpectedValue")
        match typedefIsFixedSize r t with
        | true  -> initFixedSequenceOf vl
        | false -> initVarSizeSequenceOf (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (BigInteger vl.Length) vl
    //let ii = t.id.SequenceOfLevel + 1
    //let i = sprintf "i%d" (t.id.SequenceOfLevel + 1)
    let testCaseFuncs =
        // Coverage step 14a: element 0 (childAll.[bundleStart]) changed: another value of the element type, then the
        // element's own variants
        let elementVariants (childAll:AutomaticTestCase list) (bundleStart:int) : AtcVariant list =
            match lm.lg.ArrayInitByAppend, childAll with
            | true, _
            | false, [] -> []
            | false, _  ->
                let elemScope (p:CodegenScope) = {p with accessPath = lm.lg.getArrayItem p.accessPath (string lm.lg.ArrayStartIndex) childType.isIA5String}
                let swap =
                    match childAll.Length >= 2 with
                    | true  ->
                        let other = childAll.[(bundleStart + 1) % childAll.Length]
                        [{AtcVariant.nodeId = childType.id; what = "[0]: another value"; applyFnc = (fun p -> other.initTestCaseFunc (elemScope p)); replaces = None; usedBy = EqualityAndInconsistency; change = ValueChange; nodeScope = elemScope}]
                    | false -> []
                swap @ liftVariants "[0]" elemScope (ownTreeVariants r childType childAll.[bundleStart])
        let seqOfCaseValue (childAll : AutomaticTestCase list) (bundleStart:int) (childTestCases : AutomaticTestCase list) (nSize:BigInteger)  =
                match childTestCases with
                | []    ->
                    let initTestCaseFunc (p:CodegenScope) =
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        {InitFunctionResult.funcBody = ""; resultVar = resVar; localVariables = []}
                    {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue nSize)]; variants = []; emptied = None; emptiedAcn = None}
                | [ atc ] ->
                    let initTestCaseFunc (p:CodegenScope) =
                        let ii = p.accessPath.SequenceOfLevel + 1
                        let i = sprintf "i%d" ii
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                        let chp =
                            if lm.lg.ArrayInitByAppend then
                                let tempPath = AccessPath.emptyPath (resVar + "_arr_elem") ByValue
                                {p with accessPath = { tempPath with phantomArrayDepth = p.accessPath.SequenceOfLevel + 1 }}
                            else
                                {p with accessPath = lm.lg.getArrayItem p.accessPath i childType.isIA5String}
                        let childCase = atc.initTestCaseFunc chp
                        let childBody = lm.atc.decodingCaseKind childCase.funcBody (chp.accessPath.asIdentifier lm.lg)
                        let funcBody = initTestCaseSizeSequenceOf (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) tdName None nSize (typedefIsFixedSize r t) (nSize = 0I) [childBody] false i resVar
                        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables= (SequenceOfIndex (ii, None))::childCase.localVariables }
                    let combinedTestCase = atc.testCaseTypeIDsMap.Add(t.id, TcvSizeableTypeValue nSize)
                    {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = combinedTestCase; variants = elementVariants childAll bundleStart; emptied = None; emptiedAcn = None}
                | _             ->
                    let initTestCaseFunc (p:CodegenScope) =
                        let ii = p.accessPath.SequenceOfLevel + 1
                        let i = sprintf "i%d" ii
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                        let arrsInnerItems, childLocalVars =
                            childTestCases |>
                            List.mapi(fun idx atc ->
                                let chp =
                                    if lm.lg.ArrayInitByAppend then
                                        let tempPath = AccessPath.emptyPath (resVar + "_arr_elem") ByValue
                                        {p with accessPath = { tempPath with phantomArrayDepth = p.accessPath.SequenceOfLevel + 1 }}
                                    else
                                        {p with accessPath = lm.lg.getArrayItem p.accessPath i childType.isIA5String}
                                let sChildItem = atc.initTestCaseFunc chp
                                let funcBody = initTestCaseSizeSequenceOf_innerItem (idx=0) (idx = childTestCases.Length-1) idx.AsBigInt sChildItem.funcBody i (BigInteger childTestCases.Length) (chp.accessPath.asIdentifier lm.lg)
                                (funcBody, (SequenceOfIndex (ii, None))::sChildItem.localVariables)) |>
                            List.unzip
                        let funcBody = initTestCaseSizeSequenceOf (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath) tdName None nSize (typedefIsFixedSize r t) (nSize = 0I) arrsInnerItems true i resVar
                        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables= (SequenceOfIndex (ii, None))::(childLocalVars |> List.collect id)}
                    let combinedTestCase =
                        let thisCase = Map.ofList [(t.id, TcvSizeableTypeValue nSize)]
                        childTestCases |> List.fold(fun (newMap:Map<ReferenceToType, TestCaseValue>) atc -> mergeMaps newMap atc.testCaseTypeIDsMap) thisCase
                    {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = combinedTestCase; variants = elementVariants childAll bundleStart; emptied = None; emptiedAcn = None}
        // Coverage cycle 15o: a value of a list whose effective minimum size (.acn: WITH COMPONENT(S) SIZE included) is
        // 0 is emptied (no element is written: C nCount = 0, Ada Length := 0); a list that cannot be empty keeps its
        // size and its elements are emptied where they hold such a list. Every value here has at least one element, so
        // an emptied value differs from its value.
        let emptyListValue =
            let initTestCaseFunc (p:CodegenScope) =
                let resVar = (p.accessPath.asIdentifier lm.lg)
                {InitFunctionResult.funcBody = lm.init.initTestCaseEmptySequenceOf (p.accessPath.joinedUnchecked lm.lg FullAccess) (lm.lg.getAccess p.accessPath); resultVar = resVar; localVariables = []}
            {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = Map.ofList [(t.id, TcvSizeableTypeValue 0I)]; variants = []; emptied = None; emptiedAcn = None}
        let emptiable = o.minSize.acn = 0I && not (typedefIsFixedSize r t)
        // uPER (AutomaticTestCase.emptied): every such list
        let emptiedList =
            match emptiable with
            | true  -> Some emptyListValue
            | false -> None
        // Coverage cycle 15o round 2, rule R-ACN (AutomaticTestCase.emptiedAcn): the ACN emptied value is consistent by
        // construction. A list is emptied only when its length is embedded (no size dependency), or when its size
        // determinant is an ACN field with exactly one dependency (this list's: no other size / presence / CHOICE
        // consumer, no argument passing it on) whose type admits 0; a parameter determinant is never emptied. A
        // filter (isTestVaseValid) cannot see every disagreement: aliases (AcnReference's wrapper accepts every value),
        // determinants inside OPTIONAL holders (Issue 215), a determinant type excluding 0 (the Ada decoder rejects)
        // Coverage cycle 15o round 3, rule R3 (spec §10): the ACN emptied value is built only where every ACN quantity
        // the emptying can change is accounted for, closed by default (exhaustive matches: a new ACN class vetoes).
        // At the list: L1 its own length (match on the ACN size class), L2 the determinants outside the list consumed
        // only inside its elements (they take their "no consumer" default). On the way up the ancestors pass or veto
        // (A1 SEQUENCE child / CHOICE alternative with present-when, A2 a terminated or deduced outer list, A3 a
        // CONTAINING site whose region is measured): see createSequenceInitFunc, createChoiceInitFunc,
        // createReferenceType and acnEmptiedThroughOuterList.
        let emptiedListAcn =
            let sizeDeps =
                deps.acnDependencies |>
                List.filter (fun d ->
                    d.asn1Type = t.id &&
                    match d.dependencyKind with
                    | Asn1AcnAst.AcnDepSizeDeterminant _ -> true
                    | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _
                    | Asn1AcnAst.AcnDepIA5StringSizeDeterminant _
                    | Asn1AcnAst.AcnDepPresenceBool
                    | Asn1AcnAst.AcnDepPresence _
                    | Asn1AcnAst.AcnDepPresenceStr _
                    | Asn1AcnAst.AcnDepChoiceDeterminant _
                    | Asn1AcnAst.AcnDepRefTypeArgument _ -> false)
            // the determinant's ASN.1 type and ACN representation hold 0 (no mapping function: not proven)
            let admitsZero (det:Asn1AcnAst.AcnChild) =
                match det.Type with
                | Asn1AcnAst.AcnInteger i ->
                    let inRange =
                        match i.uperRange with
                        | Concrete (a, b)   -> a <= 0I && 0I <= b
                        | NegInf b          -> 0I <= b
                        | PosInf a          -> a <= 0I
                        | Full              -> true
                    let representable =
                        match i.acnProperties.mappingFunction with
                        | None      -> true
                        | Some _    -> false
                    inRange && representable && Asn1Fold.isValidValueRanged (i.cons @ i.withcons) 0I
                | Asn1AcnAst.AcnNullType _
                | Asn1AcnAst.AcnBoolean _
                | Asn1AcnAst.AcnReferenceToEnumerated _
                | Asn1AcnAst.AcnReferenceToIA5String _ -> false
            // L1: the list's own length, by its ACN size class (the class and the dependency list must agree)
            let ownLength =
                match o.acnEncodingClass, sizeDeps with
                | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _, []    -> true
                | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _, _     -> false
                | Asn1AcnAst.SZ_EC_ExternalField _, [d]     ->
                    match d.determinant with
                    | Asn1AcnAst.AcnChildDeterminant det ->
                        (deps.acnDependencies |> List.filter (fun x -> x.determinant.id = det.id) |> List.length) = 1 && admitsZero det
                    | Asn1AcnAst.AcnParameterDeterminant _ -> false
                | Asn1AcnAst.SZ_EC_ExternalField _, _       -> false
                | Asn1AcnAst.SZ_EC_FIXED_SIZE, _
                | Asn1AcnAst.SZ_EC_TerminationPattern _, _
                | Asn1AcnAst.SZ_EC_Deduced, _               -> false
            // L2: a determinant outside the list consumed inside its elements loses those consumers; it takes its
            // default ("no consumer", rule R2), which only INTEGER / BOOLEAN / ENUMERATED fields and parameters have
            let orphansHaveDefaults =
                let elemPath = t.id.ToScopeNodeList @ [SQF]
                let below (ReferenceToType path) = path.Length >= elemPath.Length && List.take elemPath.Length path = elemPath
                deps.acnDependencies |>
                List.filter (fun d -> below d.asn1Type && not (below d.determinant.id)) |>
                List.forall (fun d ->
                    match d.determinant with
                    | Asn1AcnAst.AcnChildDeterminant c ->
                        match c.Type with
                        | Asn1AcnAst.AcnInteger _
                        | Asn1AcnAst.AcnBoolean _
                        | Asn1AcnAst.AcnReferenceToEnumerated _ -> true
                        | Asn1AcnAst.AcnNullType _
                        | Asn1AcnAst.AcnReferenceToIA5String _  -> false
                    | Asn1AcnAst.AcnParameterDeterminant p ->
                        match p.asn1Type with
                        | AcnGenericTypes.AcnPrmInteger _
                        | AcnGenericTypes.AcnPrmBoolean _       -> true
                        | AcnGenericTypes.AcnPrmNullType _
                        | AcnGenericTypes.AcnPrmRefType _       -> false)
            match emptiable && ownLength && orphansHaveDefaults with
            | true  -> Some emptyListValue
            | false -> None
        // A2: elements' ACN emptied values reach the list's value only when the list's own framing does not depend on
        // the bytes of its elements (a termination pattern can appear in them, a deduced length is the region's)
        let throughThisList =
            match o.acnEncodingClass with
            | Asn1AcnAst.SZ_EC_FIXED_SIZE
            | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _
            | Asn1AcnAst.SZ_EC_ExternalField _      -> true
            | Asn1AcnAst.SZ_EC_TerminationPattern _
            | Asn1AcnAst.SZ_EC_Deduced              -> false
        let seqOfCase (childAll : AutomaticTestCase list) (bundleStart:int) (childTestCases : AutomaticTestCase list) (nSize:BigInteger)  =
            let atc = seqOfCaseValue childAll bundleStart childTestCases nSize
            // the list emptied, else the value with its elements' derived values
            let derived (listValue:AutomaticTestCase option) (childDerived:AutomaticTestCase -> AutomaticTestCase option) =
                match listValue with
                | Some _    -> listValue
                | None      ->
                    let derivedChildren = childTestCases |> List.map childDerived
                    match derivedChildren |> List.exists Option.isSome with
                    | false -> None
                    | true  ->
                        let children = List.map2 (fun (e:AutomaticTestCase option) c -> e |> Option.defaultValue c) derivedChildren childTestCases
                        Some {seqOfCaseValue childAll bundleStart children nSize with variants = []}
            let childAcn (c:AutomaticTestCase) =
                match throughThisList with
                | true  -> acnValidChildEmptied r childType c
                | false -> None
            {atc with emptied = derived emptiedList (fun c -> c.emptied); emptiedAcn = derived emptiedListAcn childAcn}
        // q/issues.md Issue 124: a determinant outside the SEQUENCE OF consumed inside its elements (size, presence,
        // CHOICE determinant, argument passed to the elements) holds one value for every element, so a value whose
        // elements are built from different child test cases is ACN-inconsistent, and the elements' maps are merged
        // (isTestVaseValid cannot see it): every value takes all its elements from one child test case. Constant
        // consumers (SIZE min = max) write the same value from every element: their values stay as they are.
        let elementsShareDeterminant =
            let elemPath = t.id.ToScopeNodeList @ [SQF]
            let below (ReferenceToType path) = path.Length >= elemPath.Length && List.take elemPath.Length path = elemPath
            deps.acnDependencies |> List.exists (fun d ->
                below d.asn1Type && not (below d.determinant.id) &&
                match d.dependencyKind with
                | Asn1AcnAst.AcnDepSizeDeterminant (minSize, maxSize, _) -> minSize.acn <> maxSize.acn
                | Asn1AcnAst.AcnDepSizeDeterminant_bit_oct_str_contain _
                | Asn1AcnAst.AcnDepIA5StringSizeDeterminant _
                | Asn1AcnAst.AcnDepPresenceBool
                | Asn1AcnAst.AcnDepPresence _
                | Asn1AcnAst.AcnDepPresenceStr _
                | Asn1AcnAst.AcnDepChoiceDeterminant _
                | Asn1AcnAst.AcnDepRefTypeArgument _ -> true)
        match r.args.generateAutomaticTestCases with
        | true  ->
            let seqOfCase_aux (nSize:BigInteger) =
                match nSize > 0I, elementsShareDeterminant with
                | true, true ->
                    let childTestCases = acnValidChildTestCases r childType
                    childTestCases |> List.mapi (fun i atc -> nSize, seqOfCase childTestCases i [atc] nSize)
                | true, false ->
                    let childTestCases = acnValidChildTestCases r childType
                    let totalChildAtcs = childTestCases.Length
                    let test_case_bundles = int (totalChildAtcs.AsBigInt / nSize)
                    let last_test_case_bundle_size = int (totalChildAtcs.AsBigInt % nSize)
                    seq {
                        for i in [1..test_case_bundles] do
                            let bund_cases = childTestCases |> Seq.skip ((i-1) * (int nSize)) |> Seq.take (int nSize) |> Seq.toList
                            yield nSize, seqOfCase childTestCases ((i-1) * (int nSize)) bund_cases nSize

                        if (last_test_case_bundle_size > 0) then
                            let last_bund_cases = childTestCases |> Seq.skip (test_case_bundles * (int nSize)) |> Seq.take (last_test_case_bundle_size) |> Seq.toList
                            yield nSize, seqOfCase childTestCases (test_case_bundles * (int nSize)) last_bund_cases nSize

                    } |> Seq.toList
                | false, _ -> []

            // Coverage step 14a: each value gets a variant with another size (the first value of another size)
            let withSizeVariants (sized:(BigInteger * AutomaticTestCase) list) =
                sized |>
                List.map (fun (nSize, atc) ->
                    match sized |> List.tryFind (fun (n, _) -> n <> nSize) with
                    | Some (n, other) -> {atc with variants = {AtcVariant.nodeId = t.id; what = sprintf ": %A elements instead of %A" n nSize; applyFnc = other.initTestCaseFunc; replaces = Some (t.id, other.testCaseTypeIDsMap); usedBy = EqualityAndInconsistency; change = ValueChange; nodeScope = id} :: atc.variants}
                    | None            ->
                        // coverage cycle 15o: a list of minimum size 0 has values of one size N > 0 only (no size-0
                        // value, seqOfCase_aux): its variant with another size is the empty list (the value's emptied
                        // list, not a test value of the type), for the Equal tests only (no `replaces`: no step-14d
                        // test), after the value's other variants
                        match emptiedList with
                        | Some e    -> {atc with variants = atc.variants @ [{AtcVariant.nodeId = t.id; what = sprintf ": 0 elements instead of %A" nSize; applyFnc = e.initTestCaseFunc; replaces = None; usedBy = EqualityAndInconsistency; change = CountChange; nodeScope = id}]}
                        | None      -> atc)
            seq {
                match o.minSize.acn = o.maxSize.acn with
                | true  -> yield! seqOfCase_aux o.minSize.acn
                | false ->
                    yield! seqOfCase_aux o.maxSize.acn
                    yield! seqOfCase_aux o.minSize.acn
                    match o.maxSize.acn > 65536I with  //fragmentation cases
                    | true ->
                            yield! (fragmentationCases seqOfCase_aux o.maxSize.acn |> List.collect id)
                    | false -> ()
            } |> Seq.toList |> withSizeVariants
        | false  -> []

    // cycle i231b: the element count of the init value honours a WITH COMPONENT(S) SIZE (.acn = cons @ withcons; a valid
    // master count is unchanged: .acn min > .uper min only when .uper min violates the WITH COMPONENT(S) SIZE); cycle
    // i268b: seqOfInitCount on a variable-size typedef (the fixed-size layout prints the typedef's size: the count passed
    // to initTas stays master's)
    let initSeqOfCount () =
        match typedefIsFixedSize r t, lm.lg.initValueModel with
        | true, InitValuesAsMaster              -> o.minSize.uper
        | true, InitValuesTheValidatorAccepts   -> o.minSize.acn
        | false, (InitValuesAsMaster | InitValuesTheValidatorAccepts) -> seqOfInitCount r lm t o
    let initTasFunction, nonEmbeddedChildrenFuncs =
        let initTasFunction (p:CodegenScope) =
            let ii = p.accessPath.SequenceOfLevel + 1
            let i = sprintf "i%d" ii
            let resVar = (p.accessPath.asIdentifier lm.lg)
            let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
            let initCountValue = Some (initSeqOfCount ())
            let chp = {p with accessPath = lm.lg.getArrayItem p.accessPath i childType.isIA5String}
            let childInitRes_funcBody, childInitRes_localVariables =
                match childType.initFunction.initProcedure with
                | None  ->
                    let childInitRes = childType.initFunction.initTas chp
                    childInitRes.funcBody, childInitRes.localVariables
                | Some initProc  ->
                    initChildWithInitFunc (lm.lg.getPointer chp.accessPath) initProc.funcName, []
            let isFixedSize = typedefIsFixedSize r t

            let funcBody = initTestCaseSizeSequenceOf (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) tdName initCountValue o.maxSize.uper (isFixedSize) (o.maxSize.uper = 0I) [childInitRes_funcBody] false i resVar
            {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables= (SequenceOfIndex (ii, None))::childInitRes_localVariables }
        let nonEmbeddedChildrenFuncs =
            match lm.lg.initMethod with
            | Procedure when r.args.generateConstInitGlobals -> []
            | Procedure ->
                match childType.initFunction.initProcedure with
                | None  -> []
                | Some _ -> [childType.initFunction]
            | Function ->
                match childType.initFunction.initFunction with
                | None -> []
                | Some _ -> [childType.initFunction]

        initTasFunction, nonEmbeddedChildrenFuncs

    let childInitExpr = getChildExpression lm childType
    let childInitGlobal = getChildExpressionGlobal lm childType
    let constantInitExpression childExpr =
        let sTypeDef = lm.lg.getLongTypedefName typeDefinition
        match typedefIsFixedSize r t with
        | true  -> lm.init.initFixSizeSequenceOfExpr sTypeDef o.maxSize.uper childExpr
        | false -> lm.init.initVarSizeSequenceOfExpr sTypeDef (initSeqOfCount ()) (typedefSizeableMaxSize r t) childExpr
    let initExpr () = constantInitExpression childInitExpr
    let initExprGlob () =
        match lm.lg.printsInitConstants r.args with
        | true  -> constantInitExpression (lm.lg.arrayInitElements childInitGlobal (typedefSizeableMaxSize r t))
        | false -> ""
    createInitFunctionCommon r lm t typeDefinition funcBody initTasFunction testCaseFuncs initExpr initExprGlob nonEmbeddedChildrenFuncs [] []

let createSequenceInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.Sequence) (typeDefinition:TypeDefinitionOrReference) (children:SeqChildInfo list) =
    let initSequence                        = lm.init.initSequence
    let initSequence_optionalChild          = lm.init.initSequence_optionalChild
    let initTestCase_sequence_child         = lm.init.initTestCase_sequence_child
    let initTestCase_sequence_child_opt     = lm.init.initTestCase_sequence_child_opt
    let initChildWithInitFunc               = lm.init.initChildWithInitFunc
    let initSequence_emptySeq               = lm.init.initSequence_emptySeq
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
    // cycle i246b: set operations of WITH COMPONENTS (Issue 247): the components the chosen branch sets (seqInitPlan;
    // none when master's value is kept)
    let seqPlan = seqInitPlan r lm t
    let branchChild (c:Asn1Child) : BranchChildInit option =
        match seqPlan with
        | SeqInitBranch (_, m)  -> m.TryFind c.Name.Value
        | SeqInitMaster _       -> None
    // cycle i268b (q/issues.md Issue 271): an OPTIONAL component whose type has no value with its pushed constraints
    // (optionalComponentHasNoValue) is initialised absent where the branch plan leaves master's choice
    let emptyOptional (c:Asn1Child) : bool =
        let markedPresent =
            match seqPlan with
            | SeqInitBranch (br, _) -> br.presence.TryFind c.Name.Value = Some true
            | SeqInitMaster _       -> false
        match branchChild c, markedPresent with
        | Some (BranchChildAbsent | BranchChildValue _), (true | false) | None, true -> false
        | None, false   ->
            o.children |> List.exists (fun sc ->
                match sc with
                | Asn1AcnAst.Asn1Child a    -> a.Name.Value = c.Name.Value && optionalComponentHasNoValue r lm a
                | Asn1AcnAst.AcnChild _     -> false)
    // presence as the init sets it: absent by the branch, present by its PRESENT mark, else master's (cycle i268b:
    // absent when the component has no value, emptyOptional)
    let branchOptionality (c:Asn1Child) : Asn1AcnAst.Asn1Optionality option =
        let opt =
            match seqPlan, branchChild c, c.Optionality with
            | SeqInitMaster _, _, opt                                   -> opt
            | SeqInitBranch _, Some BranchChildAbsent, Some _           -> Some Asn1AcnAst.AlwaysAbsent
            | SeqInitBranch (br, _), (None | Some (BranchChildValue _)), Some _ when br.presence.TryFind c.Name.Value = Some true -> Some Asn1AcnAst.AlwaysPresent
            | SeqInitBranch _, _, opt                                   -> opt
        match opt with
        | Some (Asn1AcnAst.Optional _) when emptyOptional c         -> Some Asn1AcnAst.AlwaysAbsent
        | None | Some (Asn1AcnAst.Optional _) | Some Asn1AcnAst.AlwaysAbsent | Some Asn1AcnAst.AlwaysPresent -> opt
    // the init functions of a component the branch sets to a value, built with the component's typedef
    let branchInitFunction =
        let cache = System.Collections.Generic.Dictionary<string, InitFunction>()
        fun (c:Asn1Child) (t':Asn1AcnAst.Asn1Type) ->
            match cache.TryGetValue c.Name.Value with
            | true, f  -> f
            | false, _ ->
                let td = c.Type.typeDefinitionOrReference
                let f =
                    match t'.Kind with
                    | Asn1AcnAst.Integer io         -> createIntegerInitFunc r lm t' io td
                    | Asn1AcnAst.Real ro            -> createRealInitFunc r lm t' ro td
                    | Asn1AcnAst.Boolean bo         -> createBooleanInitFunc r lm t' bo td
                    | Asn1AcnAst.Enumerated eo      -> createEnumeratedInitFunc r lm t' eo td ()
                    | Asn1AcnAst.IA5String so
                    | Asn1AcnAst.NumericString so   -> createIA5StringInitFunc r lm t' so td
                    | Asn1AcnAst.OctetString oo     -> createOctetStringInitFunc r lm t' oo td c.Type.isValidFunction
                    | Asn1AcnAst.BitString bo       -> createBitStringInitFunc r lm t' bo td c.Type.isValidFunction
                    | Asn1AcnAst.ObjectIdentifier oo -> createObjectIdentifierInitFunc r lm t' oo td ()
                    | _ -> raise (BugErrorException (sprintf "createSequenceInitFunc: component %s is not a primitive" c.Name.Value))
                cache.[c.Name.Value] <- f
                f
    // a component whose typedef the backend does not declare (the merged tree of a union alias / site, also through a
    // reference: Sub ::= Outer (WITH COMPONENTS {t (...)}) with t Titi) has no init function or constant of its own:
    // it takes its own init (statements, inline expression). 4.9.180.0 named them (C / Ada did not compile)
    let childUndeclared (c:Asn1Child) =
        match lm.lg.initValueModel with
        | InitValuesAsMaster            -> false
        | InitValuesTheValidatorAccepts -> not (typedefDeclared r lm c.Type.id.ModName c.Type.typeDefinitionOrReference)
    let initByAsn1ValueFnc (p:CodegenScope) (v:Asn1ValueKind) =
        let childrenRet =
            match v.ActualValue with
            | SeqValue iv     ->
                children |>
                List.choose(fun seqChild ->
                    match seqChild with
                    | Asn1Child seqChild   ->
                        match iv |> Seq.tryFind(fun chv -> chv.name = seqChild.Name.Value) with
                        | None  ->
                            match seqChild.Optionality with
                            | None      -> None
                            | Some _    -> Some (initSequence_optionalChild (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName seqChild) (if lm.lg.usesBooleanPresenceBits then lm.lg.FalseLiteral else "0") "")
                        | Some chv  ->
                            let chContent = seqChild.Type.initFunction.initByAsn1Value ({p with accessPath = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName seqChild) seqChild.Type.isIA5String seqChild.Optionality.IsSome}) chv.Value.kind
                            match seqChild.Optionality with
                            | None      -> Some chContent
                            | Some _    -> Some (initSequence_optionalChild (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName seqChild) (if lm.lg.usesBooleanPresenceBits then lm.lg.TrueLiteral else "1") chContent)
                    | AcnChild _     -> None)

            | _               -> raise(BugErrorException "UnexpectedValue")
        initSequence childrenRet

    let testCaseFuncs =
        TL "SQ_IN_01" (fun () ->
        let allAsn1Children = children |> List.choose(fun c -> match c with Asn1Child x -> Some x | AcnChild _ -> None)
        let asn1Children () =
            children |>
            List.choose(fun c -> match c with Asn1Child x -> Some x | _ -> None) |>
            List.filter(fun z ->
                match z.Type.Kind with
                | NullType _ -> match z.Optionality with Some Asn1AcnAst.AlwaysPresent -> true | _ -> lm.lg.decodingKind = Copy // These backends expect the nulltype to be declared in any case
                | _ -> true) |>
            List.filter(fun z -> match z.Optionality with Some Asn1AcnAst.AlwaysAbsent -> lm.lg.decodingKind = Copy | _ -> true)

        // the child marked absent: an OPTIONAL child's absent test value, and (coverage cycle 15c) the variant that makes
        // coverage cycle 15h: the scope of a child from the SEQUENCE's scope (AtcVariant.nodeScope)
        let seqChildScope (ch:Asn1Child) (p:CodegenScope) =
            {p with accessPath = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome}
        // an ALWAYS PRESENT child absent
        let absentChildFunc (ch:Asn1Child) (p:CodegenScope) =
            let childTypeDef = ch.Type.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
            let newArg = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
            let resVar = newArg.asIdentifier lm.lg
            let funcBody = initTestCase_sequence_child_opt (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) childTypeDef resVar
            {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = [] }

        let handleChild (ch:Asn1Child) =
            acnValidChildTestCases r ch.Type |>
            List.collect(fun atc0 ->
                let presentCase (atc:AutomaticTestCase) =
                    let initTestCaseFunc (p:CodegenScope) =
                        let newArg = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
                        let chP = {p with accessPath = newArg}
                        let resVar = (chP.accessPath.asIdentifier lm.lg)
                        let chContent =  atc.initTestCaseFunc chP
                        let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent.funcBody ch.Optionality.IsSome (ch.Type.initFunction.initExpressionFnc ())
                        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = chContent.localVariables }
                    let combinedTestCase: Map<ReferenceToType,TestCaseValue> =
                        match atc.testCaseTypeIDsMap.ContainsKey ch.Type.id with
                        | true      -> atc.testCaseTypeIDsMap
                        | false     -> atc.testCaseTypeIDsMap.Add(ch.Type.id, TcvAnyValue)
                    let childScope (p:CodegenScope) = {p with accessPath = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome}
                    let variants = liftVariants ch.Name.Value childScope (ownTreeVariants r ch.Type atc)
                    {AutomaticTestCase.initTestCaseFunc = initTestCaseFunc; testCaseTypeIDsMap = combinedTestCase; variants = variants; emptied = None; emptiedAcn = None}
                // coverage cycle 15o: the child present with its emptied value (AutomaticTestCase.emptied)
                let presentFunc =
                    {presentCase atc0 with
                        emptied = atc0.emptied |> Option.map (fun e -> {presentCase e with variants = []})
                        emptiedAcn =
                            // coverage cycle 15o round 3, R3 A1: a child whose presence an ACN present-when decides
                            // vetoes (the master filter does not evaluate present-when expressions: an inconsistent
                            // source would stay inconsistent)
                            let presenceByAcn =
                                match ch.Optionality with
                                | Some (Asn1AcnAst.Optional opt) ->
                                    match opt.acnPresentWhen with
                                    | Some (AcnGenericTypes.PresenceWhenBool _)
                                    | Some (AcnGenericTypes.PresenceWhenBoolExpression _) -> true
                                    | None                                                -> false
                                | Some Asn1AcnAst.AlwaysAbsent
                                | Some Asn1AcnAst.AlwaysPresent
                                | None                                                    -> false
                            match presenceByAcn with
                            | true  -> None
                            | false -> acnValidChildEmptied r ch.Type atc0 |> Option.map (fun e -> {presentCase e with variants = []})}
                let nonPresenceFunc =
                    {AutomaticTestCase.initTestCaseFunc = absentChildFunc ch; testCaseTypeIDsMap = Map.empty; variants = []; emptied = None; emptiedAcn = None}
                match ch.Optionality with
                | None                              -> [presentFunc]
                | Some (Asn1AcnAst.Optional opt)    -> [presentFunc; nonPresenceFunc]
                | Some (Asn1AcnAst.AlwaysAbsent)    -> [nonPresenceFunc]
                | Some (Asn1AcnAst.AlwaysPresent)   -> [presentFunc] )

        let generateCases (children : Asn1Child list): AutomaticTestCase list=
            let childrenATCs =
                children |>
                List.map(fun c ->
                    let childAtcs = handleChild c |> Seq.toArray
                    (c, childAtcs, childAtcs.Length)) |>
                List.filter(fun (_,_,ln) -> ln > 0)
            // When no child yields a test value (all children AlwaysAbsent, or children
            // without test values), the SEQUENCE still gets one test: the value with no
            // child set. Otherwise such a type has no automatic test at all.
            let mxAtcs =
                match childrenATCs with
                | []    -> 1
                | _     -> childrenATCs |> List.map (fun (_,_,len) -> len) |> List.max
            let testCases =
                [0 .. mxAtcs - 1] |>
                List.map(fun seqTestCaseIndex ->
                    let children_ith_testCase =
                        childrenATCs |>
                        List.map(fun (c,childCases,ln) -> childCases.[seqTestCaseIndex % ln])

                    // coverage cycle 15o: also built with the children's emptied values (emptied below)
                    let testCaseFuncOf (children_ith_testCase : AutomaticTestCase list) (p: CodegenScope): InitFunctionResult =
                        let resVar = (p.accessPath.asIdentifier lm.lg)
                        let atcedChildren = children_ith_testCase |> List.map (fun atc -> atc.initTestCaseFunc p)
                        // Mark the children that the constraints make absent explicitly (they are
                        // not in 'children' for in-place decoding backends): otherwise their presence
                        // flag keeps whatever the test variable held (Ada: uninitialised, the value
                        // then fails its WITH COMPONENTS check). Without child test values this also
                        // gives Ada an assignment to the test variable.
                        let absentChildBodies =
                            allAsn1Children |>
                            List.filter (fun ch -> match ch.Optionality with Some Asn1AcnAst.AlwaysAbsent -> true | _ -> false) |>
                            List.filter (fun ch -> not (children |> List.exists (fun c -> c.Name.Value = ch.Name.Value))) |>
                            List.map (fun ch ->
                                let childTypeDef = ch.Type.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
                                let newArg = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
                                initTestCase_sequence_child_opt (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) childTypeDef (newArg.asIdentifier lm.lg))
                        // A SEQUENCE whose mandatory children are all NULL (left out of 'children' for
                        // in-place decoding backends) would get no assignment at all: Ada rejects the
                        // test ("tc_data is read but never assigned", -gnatwe). Set these children then.
                        let nullChildBodies =
                            match childrenATCs, absentChildBodies, lm.lg.decodingKind with
                            | [], [], InPlace ->
                                allAsn1Children |>
                                List.filter (fun ch -> ch.Optionality.IsNone && (match ch.Type.Kind with NullType _ -> true | _ -> false)) |>
                                List.choose (fun ch ->
                                    ch.Type.initFunction.automaticTestCases |> List.tryHead |> Option.map (fun atc ->
                                        let chP = {p with accessPath = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String false}
                                        let chContent = atc.initTestCaseFunc chP
                                        initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent.funcBody false (ch.Type.initFunction.initExpressionFnc ())))
                            | _ -> []
                        let joinedBodies = (atcedChildren |> List.map (fun c -> c.funcBody)) @ absentChildBodies @ nullChildBodies |> Seq.StrJoin "\n"
                        let bodyRes =
                            if lm.lg.decodingKind = Copy then
                                let tdName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                                // Build resultVar list for ALL children, not just those with ATCs.
                                // Children excluded from ATCs (e.g. empty sequences) use initExpressionFnc directly.
                                let atcedResultVarMap =
                                    List.zip
                                        (childrenATCs |> List.map (fun (c,_,_) -> lm.lg.getAsn1ChildBackendName c))
                                        (atcedChildren |> List.map (fun ch -> ch.resultVar))
                                    |> Map.ofList
                                let allChildResultVars =
                                    children |>
                                    List.map(fun c ->
                                        let childName = lm.lg.getAsn1ChildBackendName c
                                        match atcedResultVarMap.TryFind childName with
                                        | Some rv -> rv
                                        | None ->
                                            // Use module-qualified type name for proper import resolution in test context
                                            let childTk = lm.lg.getTypeDefinition c.Type.FT_TypeDefinition
                                            let childTypeName = lm.lg.getLongTypedefNameBasedOnModule childTk p.modName
                                            lm.lg.getEmptySequenceInitExpression childTypeName)
                                let seqBuild = lm.uper.sequence_build resVar tdName p.accessPath.isOptional allChildResultVars
                                joinedBodies + "\n" + seqBuild
                            else joinedBodies
                        {funcBody = bodyRes; resultVar = resVar; localVariables = atcedChildren |> List.collect (fun c -> c.localVariables)}
                    let testCaseFunc = testCaseFuncOf children_ith_testCase

                    let combinedTestCases = children_ith_testCase |> List.fold (fun map atc -> mergeMaps map atc.testCaseTypeIDsMap) Map.empty
                    // coverage cycle 15o: the value with the children's emptied values (AutomaticTestCase.emptied /
                    // emptiedAcn), when a child has one; the other children keep their value
                    let derived (childDerived:AutomaticTestCase -> AutomaticTestCase option) =
                        match children_ith_testCase |> List.exists (fun atc -> (childDerived atc).IsSome) with
                        | false -> None
                        | true  ->
                            let derivedChildren = children_ith_testCase |> List.map (fun atc -> childDerived atc |> Option.defaultValue atc)
                            Some {AutomaticTestCase.initTestCaseFunc = testCaseFuncOf derivedChildren; testCaseTypeIDsMap = derivedChildren |> List.fold (fun map atc -> mergeMaps map atc.testCaseTypeIDsMap) Map.empty; variants = []; emptied = None; emptiedAcn = None}
                    // Coverage step 14a: each child with another value (the next of its values: an OPTIONAL child's
                    // values alternate present / absent), then the variants of the children's values
                    let swaps =
                        childrenATCs |>
                        List.choose (fun (c, childCases, ln) ->
                            match ln >= 2 with
                            | true  ->
                                // an OPTIONAL child's test values alternate present / absent (handleChild), so its next
                                // value flips the presence flag
                                let change =
                                    match c.Optionality with
                                    | Some (Asn1AcnAst.Optional _) -> PresenceFlip
                                    | Some Asn1AcnAst.AlwaysPresent
                                    | Some Asn1AcnAst.AlwaysAbsent
                                    | None                         -> ValueChange
                                Some {AtcVariant.nodeId = c.Type.id; what = c.Name.Value + ": another value"; applyFnc = childCases.[(seqTestCaseIndex + 1) % ln].initTestCaseFunc; replaces = Some (c.Type.id, childCases.[(seqTestCaseIndex + 1) % ln].testCaseTypeIDsMap); usedBy = EqualityAndInconsistency; change = change; nodeScope = seqChildScope c}
                            | false -> None)
                    // Coverage cycle 15c: an ALWAYS PRESENT child (WITH COMPONENTS PRESENT) made absent, for the Equal
                    // tests only: no other variant makes it absent, so T_Equal's presence check of it was never FALSE.
                    // The value is ASN.1-invalid: EqualityOnly keeps it from the step-14d tests (and the 11c tests and
                    // encoders never take variants)
                    let absents =
                        childrenATCs |>
                        List.choose (fun (c, _, _) ->
                            match c.Optionality with
                            | Some Asn1AcnAst.AlwaysPresent ->
                                Some {AtcVariant.nodeId = c.Type.id; what = c.Name.Value + ": absent (WITH COMPONENTS requires it)"; applyFnc = absentChildFunc c; replaces = None; usedBy = EqualityOnlyAndReflexive; change = MarkViolation MadeAbsent; nodeScope = seqChildScope c}
                            | Some (Asn1AcnAst.Optional _)
                            | Some Asn1AcnAst.AlwaysAbsent
                            | None -> None)
                    // Coverage cycle 15v: the mirror, an ALWAYS ABSENT child (WITH COMPONENTS ABSENT) made present with
                    // its first automatic value (flag and value written), for the appended Equal and violation tests
                    // (DastTestCaseCreation markViolationTestCases): nothing else ever sets its flag. Only when the
                    // child's type gives complete values (completeTestValues), so the changed value sets every
                    // component it holds; none without an automatic value
                    let presents =
                        allAsn1Children |>
                        List.choose (fun ch ->
                            match ch.Optionality, ch.Type.initFunction.automaticTestCases with
                            | Some Asn1AcnAst.AlwaysAbsent, chAtc :: _ when completeTestValues lm ch.Type ->
                                let applyFnc (p:CodegenScope) =
                                    let chP = seqChildScope ch p
                                    let chContent = chAtc.initTestCaseFunc chP
                                    let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent.funcBody true (ch.Type.initFunction.initExpressionFnc ())
                                    {InitFunctionResult.funcBody = funcBody; resultVar = chP.accessPath.asIdentifier lm.lg; localVariables = chContent.localVariables}
                                Some {AtcVariant.nodeId = ch.Type.id; what = ch.Name.Value + ": present (WITH COMPONENTS excludes it)"; applyFnc = applyFnc; replaces = None; usedBy = EqualityOnlyAndReflexive; change = MarkViolation MadePresent; nodeScope = seqChildScope ch}
                            | Some Asn1AcnAst.AlwaysAbsent, _
                            | Some Asn1AcnAst.AlwaysPresent, _
                            | Some (Asn1AcnAst.Optional _), _
                            | None, _ -> None)
                    let variants = swaps @ absents @ presents @ (children_ith_testCase |> List.collect (fun atc -> atc.variants))
                    {AutomaticTestCase.initTestCaseFunc = testCaseFunc; testCaseTypeIDsMap = combinedTestCases; variants = variants; emptied = derived (fun c -> c.emptied); emptiedAcn = derived (fun c -> c.emptiedAcn)})

            testCases

        match r.args.generateAutomaticTestCases with
        | true -> generateCases (asn1Children ())
        | false -> [])

    let initTasFunction, nonEmbeddedChildrenFuncs =
        TL "SQ_IN_02" (fun () ->
        let handleChild (p:CodegenScope) (ch:Asn1Child): (InitFunctionResult) =
            let childTypeDef = ch.Type.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
            let chP = {p with accessPath = lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome}
            let resVar = (chP.accessPath.asIdentifier lm.lg)
            // cycle i231b: the Asn1AcnAst component of ch (its merged type)
            let asn1Child () =
                match o.children |> List.tryPick (fun c -> match c with Asn1AcnAst.Asn1Child a when a.Name.Value = ch.Name.Value -> Some a | Asn1AcnAst.Asn1Child _ | Asn1AcnAst.AcnChild _ -> None) with
                | Some a -> a
                | None   -> raise (BugErrorException (sprintf "createSequenceInitFunc: component %s not found" ch.Name.Value))
            let ownStatements () =
                let fnc = ch.Type.initFunction.initTas
                let chContent =  fnc chP
                let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent.funcBody ch.Optionality.IsSome (ch.Type.initFunction.initExpressionFnc ())
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = chContent.localVariables }
            let rec presentFunc (defaultValue  : Asn1AcnAst.Asn1Value option) =
                match defaultValue with
                | None  ->
                    match ch.Type.initFunction.initProcedure with
                    | Some _ when childUndeclared ch -> ownStatements ()
                    | None  ->
                        // cycle i231b: master calls the init function of the typedef the child names, which can belong
                        // to a type with other init inputs: a reference site names the root of its alias chain (`s Sub`
                        // -> TBase_Initialize), an inline child of a merged type the base's child (TBase_c). A reference
                        // child follows refInitChoice; any other child calls the typedef's init only when the child's
                        // validator accepts the value of the node that defines the typedef (initValueAcceptedBy: equal
                        // init inputs, or the value checked), else it takes its own statements
                        let childInitCall (rf:ReferenceToExistingDefinition) : ChildInitCall =
                            match lm.lg.initValueModel with
                            | InitValuesAsMaster -> CallNamedTypedefInit
                            | InitValuesTheValidatorAccepts ->
                                let a = asn1Child ()
                                // the value of master's call (the init of the typedef the child names), checked by
                                // the child's validator (initValueAcceptedBy)
                                let namedTypedefValueAccepted () =
                                    match typedefOwner r lm t.moduleName rf with
                                    | Some ow -> asMasterDecision (fun () -> initValueAcceptedBy r lm ow a.Type)
                                    | None    -> false
                                match a.Type.Kind with
                                | Asn1AcnAst.ReferenceType rt ->
                                    // round 3: master calls the named typedef's init whatever the uPER encoding (a site
                                    // marked PRESENT: `z Base (WITH COMPONENTS {..., x (...) PRESENT})` keeps Base's
                                    // valid DEFAULT); that call is kept whenever its value is valid
                                    match refInitChoice r lm a.Type rt with
                                    | RefInitRoot       -> CallNamedTypedefInit
                                    | RefInitTas _
                                    | RefInitOwn when namedTypedefValueAccepted () -> CallNamedTypedefInit
                                    | RefInitTas (f, _) -> CallTasInit f
                                    | RefInitOwn        -> ChildOwnStatements
                                | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
                                | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
                                | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _
                                | Asn1AcnAst.Sequence _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Choice _ ->
                                    // the typedef's owner not known (namedTypedefValueAccepted false): the child's
                                    // own statements (its own value)
                                    match namedTypedefValueAccepted () with
                                    | true  -> CallNamedTypedefInit
                                    | false -> ChildOwnStatements
                        let callInit (fncName:string) =
                            let chContent =  initChildWithInitFunc (lm.lg.getPointer chP.accessPath) (fncName)
                            let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent ch.Optionality.IsSome (ch.Type.initFunction.initExpressionFnc ())
                            {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = [] }
                        match ch.Type.typeDefinitionOrReference with
                        | ReferenceToExistingDefinition    rf   when (not rf.definedInRtl) && childUndeclared ch -> ownStatements ()
                        | ReferenceToExistingDefinition    rf   when (not rf.definedInRtl) ->
                            match childInitCall rf with
                            | CallNamedTypedefInit ->
                                // The name of an init function: functions live in the body module,
                                // so a cross-module call takes the function prefix (lm.lg hook),
                                // while the type name itself must stay unqualified.
                                let bareName = (ch.Type.typeDefinitionOrReference.longTypedefName2 None false t.moduleName)
                                let fncName = match rf.programUnit with
                                              | Some pu when pu <> "" && lm.lg.hasModules && (lm.lg.sanitizeModuleName pu) <> (lm.lg.sanitizeModuleName t.moduleName) ->
                                                  lm.lg.constructCrossModuleFuncPrefix pu + bareName + (lm.init.methodNameSuffix())
                                              | _ -> bareName + (lm.init.methodNameSuffix())
                                callInit fncName
                            | CallTasInit fncName -> callInit fncName
                            | ChildOwnStatements  -> ownStatements ()
                        | ReferenceToExistingDefinition _
                        | TypeDefinition _ -> ownStatements ()

                    | Some initProc  ->
                        let chContent =  initChildWithInitFunc (lm.lg.getPointer chP.accessPath) (initProc.funcName)
                        let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent ch.Optionality.IsSome (ch.Type.initFunction.initExpressionFnc())
                        {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = [] }
                // cycle i231b: a DEFAULT value the component's constraints exclude (a WITH COMPONENTS of an alias or a
                // site: the front end checks a DEFAULT against the component's own constraints only) gives way to the
                // component's own init value (C without -ig: the -ig constants and Ada _Init ignore DEFAULT, Issue 240);
                // cycle i268b: also a SEQUENCE / CHOICE / SEQUENCE OF DEFAULT (defaultValueAcceptedDeep)
                | Some dv when
                        (match lm.lg.initValueModel with
                         | InitValuesAsMaster -> false
                         | InitValuesTheValidatorAccepts ->
                            // (review b3 H1) with -slim the REAL storage is not the class the model sees (i256 Cut
                            // A): master's rule (a complex DEFAULT is undecided and kept)
                            let accepted =
                                match r.args.slim with
                                | true  -> defaultValueAccepted
                                | false -> defaultValueAcceptedDeep
                            accepted r lm (asn1Child ()).Type dv = Some false) ->
                    presentFunc None
                | Some dv    ->
                    let fnc = ch.Type.initFunction.initByAsn1Value
                    let chContent =  fnc chP (mapValue dv).kind
                    let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent ch.Optionality.IsSome (ch.Type.initFunction.initExpressionFnc ())
                    {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = [] }

            let nonPresenceFunc () =
                let funcBody = initTestCase_sequence_child_opt (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) childTypeDef resVar
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = [] }
            // cycle i246b: a component the branch sets to a value (also replacing a DEFAULT): its own statements. An OCTET /
            // BIT STRING value is a C compound literal of the typedef's name: a typedef nobody declares (`TA12o_os`) gets
            // zero bytes and then the value's bytes instead
            let branchValueFunc (t':Asn1AcnAst.Asn1Type) =
                let ni = branchInitFunction ch t'
                let ii = chP.accessPath.SequenceOfLevel + 1
                let bytesOf (bytes:byte list) =
                    bytes |> List.mapi (fun i b -> lm.init.initFixSizeBitOrOctString_bytei (chP.accessPath.joined lm.lg) (lm.lg.getAccess chP.accessPath) ((i + lm.lg.ArrayStartIndex).ToString()) (sprintf "%x" b))
                let chContent =
                    match childUndeclared ch, t'.Kind with
                    | true, Asn1AcnAst.OctetString oo ->
                        match octetStringInitValue r lm t' oo with
                        | Some (SizeableInitMember bytes) ->
                            let zeros = lm.init.initTestCaseOctetString (chP.accessPath.joined lm.lg) (lm.lg.getAccess chP.accessPath) childTypeDef oo.maxSize.uper (sprintf "i%d" ii) (typedefIsFixedSize r t') true (BigInteger bytes.Length) (oo.maxSize.uper = 0I) (chP.accessPath.asIdentifier lm.lg)
                            {InitFunctionResult.funcBody = (zeros :: bytesOf bytes) |> Seq.StrJoin "\n"; resultVar = chP.accessPath.asIdentifier lm.lg; localVariables = lm.lg.init.zeroOctetString_localVars ii}
                        | Some (SizeableInitZeros _) | None -> ni.initTas chP
                    | true, Asn1AcnAst.BitString bo ->
                        match bitStringInitValue r lm t' bo with
                        | Some (SizeableInitMember bits) ->
                            let isFixedLayout, _ = bitStringInitLayout r lm t' bo
                            let nSize = bo.maxSize.uper
                            let nSizeCeiled = if nSize % 8I = 0I then nSize else (nSize + (8I - nSize % 8I))
                            let zeros = lm.init.initTestCaseBitString (chP.accessPath.joined lm.lg) (lm.lg.getAccess chP.accessPath) childTypeDef nSize nSizeCeiled (sprintf "i%d" ii) isFixedLayout true (BigInteger bits.Length) (nSize = 0I) chP.accessPath.isOptional (chP.accessPath.asIdentifier lm.lg)
                            {InitFunctionResult.funcBody = (zeros :: bytesOf (lm.lg.bitStringValueToByteArray bits |> Seq.toList)) |> Seq.StrJoin "\n"; resultVar = chP.accessPath.asIdentifier lm.lg; localVariables = lm.lg.init.zeroBitString_localVars ii}
                        | Some (SizeableInitZeros _) | None -> ni.initTas chP
                    | _ -> ni.initTas chP
                let funcBody = initTestCase_sequence_child (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.getAsn1ChildBackendName ch) chContent.funcBody ch.Optionality.IsSome (ni.initExpressionFnc ())
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = chContent.localVariables }
            match branchChild ch, ch.Optionality with
            | Some BranchChildAbsent, _                 -> nonPresenceFunc ()
            | Some (BranchChildValue t'), _             -> branchValueFunc t'
            | None, None                                -> presentFunc None
            | None, Some (Asn1AcnAst.Optional _) when emptyOptional ch -> nonPresenceFunc ()
            | None, Some (Asn1AcnAst.Optional opt)      -> presentFunc opt.defaultValue
            | None, Some (Asn1AcnAst.AlwaysAbsent)      -> nonPresenceFunc ()
            | None, Some (Asn1AcnAst.AlwaysPresent)     -> presentFunc None

        let handleChild2 (ch:Asn1Child): (InitFunction option) =
            // cycle i246b: a component whose typedef nobody declares has no init function (its parent's init inlines it)
            let nonEmbeddedChildrenFunc =
                match lm.lg.initMethod with
                | _ when childUndeclared ch -> None
                | Procedure when r.args.generateConstInitGlobals -> None
                | Procedure 
                | Function -> Some ch.Type.initFunction
            let presentFunc (defaultValue  : Asn1AcnAst.Asn1Value option) =
                match defaultValue with
                | None  ->
                    match ch.Type.initFunction.initProcedure with
                    | None  ->
                        match lm.lg.initMethod with
                        | Function ->
                            match ch.Type.initFunction.initFunction with
                            | None -> None
                            | Some _ -> nonEmbeddedChildrenFunc
                        | Procedure ->
                            match ch.Type.typeDefinitionOrReference with
                            | ReferenceToExistingDefinition    rf   when (not rf.definedInRtl) -> nonEmbeddedChildrenFunc
                            | _       ->    None
                    | Some initProc  -> nonEmbeddedChildrenFunc
                | Some _    ->nonEmbeddedChildrenFunc

            match ch.Optionality with
            | None                              -> presentFunc None
            | Some (Asn1AcnAst.Optional opt)    -> presentFunc opt.defaultValue
            | Some (Asn1AcnAst.AlwaysAbsent)    ->
                match lm.lg.initMethod with
                | Function when ch.Type.isComplexType   -> presentFunc None     // <T>_Init calls it for the absent component too (getChildExpression; Issue 128)
                | Function | Procedure                  -> None
            | Some (Asn1AcnAst.AlwaysPresent)   -> presentFunc None



        let asn1Children = children |> List.choose(fun c -> match c with Asn1Child x -> Some x | _ -> None)
        let initTasFunction (p:CodegenScope) =
            let resVar = (p.accessPath.asIdentifier lm.lg)
            match asn1Children with
            | []    ->
                let initEmptySeq = initSequence_emptySeq (p.accessPath.joined lm.lg)
                {InitFunctionResult.funcBody = initEmptySeq; resultVar = resVar; localVariables = []}
            | _     ->
                let st_list, lv =
                    asn1Children |>
                    List.fold(fun (st,lv) ch ->
                            let chResult = handleChild p ch
                            (st@[chResult.funcBody], lv@chResult.localVariables)
                        ) ([],[]) //{InitFunctionResult.funcBody = ""; resultVar = resVar; localVariables = []}
                let funcBody = st_list |> Seq.StrJoin "\n"
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = lv}
        let nonEmbeddedChildrenFuncs = asn1Children |> List.choose(fun ch -> handleChild2 ch)
        initTasFunction, nonEmbeddedChildrenFuncs)

    // cycle i246b: inlineExpr = the inline expression of an init function (a component the branch sets, or one whose
    // typedef nobody declares, which has no constant / function of its own)
    let constantInitExpression getChildExpr (inlineExpr:InitFunction -> string) =
        let nonEmptyChildren =
            children |>
            List.choose(fun c -> match c with Asn1Child x -> Some x | _ -> None) |>
            List.map (fun c ->
                let childName = lm.lg.getAsn1ChildBackendName c
                let childExp =
                    match branchChild c with
                    | Some (BranchChildValue t')            -> inlineExpr (branchInitFunction c t')
                    | Some BranchChildAbsent | None when childUndeclared c -> inlineExpr c.Type.initFunction
                    | Some BranchChildAbsent | None         -> getChildExpr lm c.Type
                lm.init.initSequenceChildExpr childName childExp c.Optionality.IsSome (branchOptionality c |> Option.exists (fun opt -> opt = Asn1AcnAst.Asn1Optionality.AlwaysAbsent)))

        let arrsOptionalChildren =
            children |>
            List.choose(fun c -> match c with Asn1Child x -> Some x | _ -> None) |>
            List.choose (fun c ->
                match branchOptionality c with
                | None -> None
                | Some (Asn1AcnAst.Optional opt)    -> Some (lm.init.initSequenceOptionalChildExpr (lm.lg.getAsn1ChildBackendName c) 1I)
                | Some (Asn1AcnAst.AlwaysAbsent)    -> Some (lm.init.initSequenceOptionalChildExpr (lm.lg.getAsn1ChildBackendName c) 0I)
                | Some (Asn1AcnAst.AlwaysPresent)   -> Some (lm.init.initSequenceOptionalChildExpr (lm.lg.getAsn1ChildBackendName c) 1I)                )
        let tdName = (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName)
        match nonEmptyChildren with
        | [] -> lm.lg.getEmptySequenceInitExpression tdName
        | _  -> lm.init.initSequenceExpr tdName nonEmptyChildren arrsOptionalChildren

    let init  ()     = TL "SQ_IN_03" (fun () -> constantInitExpression getChildExpression (fun f -> f.initExpressionFnc ()))
    let initGlob ()  = TL "SQ_IN_04" (fun () -> constantInitExpression getChildExpressionGlobal (fun f -> f.initExpressionGlobalFnc ()))
    TL "SQ_IN_05" (fun () ->
    createInitFunctionCommon r lm t typeDefinition initByAsn1ValueFnc
        initTasFunction testCaseFuncs
        init initGlob  nonEmbeddedChildrenFuncs [] [])

let createChoiceInitFunc (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.Choice) (typeDefinition:TypeDefinitionOrReference) (children:ChChildInfo list)  =
    let initTestCase_choice_child   = lm.init.initTestCase_choice_child
    let initChildWithInitFunc       = lm.init.initChildWithInitFunc
    let initChoice                  = lm.init.initChoice
    let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition

    let typeDefinitionName = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
    // cycle i231b: the alternative an init selects (initAlternativeOrder)
    let initAlternatives (chs:ChChildInfo list) =
        let noValue (c:ChChildInfo) =
            match o.children |> List.tryFind (fun (a:Asn1AcnAst.ChChildInfo) -> a.Name.Value = c.Name.Value) with
            | Some a -> typeHasNoValue r a.Type
            | None   -> false
        initAlternativeOrder lm (fun (c:ChChildInfo) -> c.Optionality) noValue chs
    // let typeDefinitionName = lm.lg.adjustTypedefWithFullPath typeDefinitionName (ToC t.moduleName)
    let funcBody (p:CodegenScope) (v:Asn1ValueKind) =
        let childrenOut =
            match v.ActualValue with
            | ChValue iv     ->
                children |>
                List.choose(fun chChild ->
                    match chChild.Name.Value = iv.name with
                    | false -> None
                    | true  ->
                        let sChildTypeName = chChild.chType.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
                        let sChoiceTypeName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                        let sChildName = (lm.lg.getAsn1ChChildBackendName chChild)
                        let sChildTempVarName = (ToC chChild.chType.id.AsString) + "_tmp"

                        let chContent =
                            match lm.lg.init.choiceComponentTempInit with
                            | false ->
                                chChild.chType.initFunction.initByAsn1Value ({p with accessPath = lm.lg.getChChild p.accessPath (lm.lg.getAsn1ChChildBackendName chChild) chChild.chType.isIA5String}) iv.Value.kind
                            | true ->
                                chChild.chType.initFunction.initByAsn1Value ({CodegenScope.modName = t.id.ModName; accessPath = AccessPath.valueEmptyPath sChildTempVarName}) iv.Value.kind
                        Some (initChoice (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) chContent (lm.lg.presentWhenName (Some typeDefinition) chChild) sChildName sChildTypeName sChoiceTypeName sChildTempVarName (extractDefaultInitValue lm chChild.chType.Kind) lm.lg.init.choiceComponentTempInit)
                        )

            | _               -> raise(BugErrorException "UnexpectedValue")
        childrenOut |> Seq.head


    let testCaseFuncs =
        // Coverage step 14a: each value of an alternative gets a variant with another alternative (the first value of
        // the next alternative that has values)
        let withAlternativeVariants (perAlternative:AutomaticTestCase list list) =
            let nAlts = perAlternative.Length
            let all = perAlternative |> List.mapi (fun ai atcs -> atcs |> List.map (fun atc -> (ai, atc))) |> List.concat
            all |>
            List.map (fun (ai, atc) ->
                let other = [1 .. nAlts - 1] |> List.tryPick (fun d -> all |> List.tryFind (fun (aj, _) -> aj = (ai + d) % nAlts))
                match other with
                | Some (_, o) -> {atc with variants = {AtcVariant.nodeId = t.id; what = ": another alternative"; applyFnc = o.initTestCaseFunc; replaces = Some (t.id, o.testCaseTypeIDsMap); usedBy = EqualityAndInconsistency; change = ValueChange; nodeScope = id} :: atc.variants}
                | None        -> atc)
        let handleChild  (ch:ChChildInfo)  =
            let len = ch.chType.initFunction.automaticTestCases.Length
            let sChildName = (lm.lg.getAsn1ChChildBackendName ch)
            let sChildTempVarName = (ToC ch.chType.id.AsString) + "_tmp"
            // Get the child type's type definition for module-aware naming
            let childTk = lm.lg.getTypeDefinition ch.chType.FT_TypeDefinition
            // coverage cycle 15o: also built with the alternative's emptied value (AutomaticTestCase.emptied)
            let presentCase (atc:AutomaticTestCase) =
                let fnc = atc.initTestCaseFunc
                let presentFunc (p:CodegenScope) =
                    let resVar = (p.accessPath.asIdentifier lm.lg)
                    // Compute type names based on actual code generation module context
                    let typeDefName = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
                    let sChildTypeDef = lm.lg.getLongTypedefNameBasedOnModule childTk p.modName
                    let sChildID =
                        let sChildIDBase = lm.lg.presentWhenName (Some typeDefinition) ch
                        lm.lg.qualifyNameWithModule (ToC ch.chType.moduleName) p.modName sChildIDBase
                    let childContent_funcBody, childContent_localVariables =
                        let childContent =
                            let childPathName = if lm.lg.usesChoiceTempVarPath then sChildTempVarName else sChildName
                            match lm.lg.init.choiceComponentTempInit with
                            | false -> fnc {p with accessPath = lm.lg.getChChild p.accessPath childPathName ch.chType.isIA5String}
                            | true  -> fnc {p with accessPath = AccessPath.valueEmptyPath (sChildName + "_tmp")}
                        childContent.funcBody, childContent.localVariables

                    let sChildTempDefaultInit =
                        let formatted = lm.lg.formatChoiceTestCaseInit sChildTypeDef
                        if formatted <> "" then formatted else (extractDefaultInitValue lm ch.chType.Kind)
                    let funcBody = initTestCase_choice_child (p.accessPath.joinedUnchecked lm.lg PartialAccess) (lm.lg.getAccess p.accessPath) childContent_funcBody sChildID sChildName  sChildTypeDef typeDefName sChildTempVarName sChildTempDefaultInit p.accessPath.isOptional resVar
                    {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = childContent_localVariables}
                let combinedTestCase =
                    match atc.testCaseTypeIDsMap.ContainsKey ch.chType.id with
                    | true      -> atc.testCaseTypeIDsMap
                    | false     -> atc.testCaseTypeIDsMap.Add(ch.chType.id, TcvAnyValue)
                // coverage step 14a: the alternative's variants, where it is written in place
                let variants =
                    match lm.lg.init.choiceComponentTempInit || lm.lg.usesChoiceTempVarPath with
                    | true  -> []
                    | false ->
                        let altScope (p:CodegenScope) = {p with accessPath = lm.lg.getChChild p.accessPath sChildName ch.chType.isIA5String}
                        liftVariants ch.Name.Value altScope (ownTreeVariants r ch.chType atc)
                {AutomaticTestCase.initTestCaseFunc = presentFunc; testCaseTypeIDsMap = combinedTestCase; variants = variants; emptied = None; emptiedAcn = None}
            acnValidChildTestCases r ch.chType |>
            List.map(fun atc ->
                {presentCase atc with
                    emptied = atc.emptied |> Option.map (fun e -> {presentCase e with variants = []})
                    // coverage cycle 15o round 3, R3 A1: an alternative selected by ACN present-when conditions vetoes
                    emptiedAcn =
                        match ch.acnPresentWhenConditions with
                        | []    -> acnValidChildEmptied r ch.chType atc |> Option.map (fun e -> {presentCase e with variants = []})
                        | _ :: _ -> None})

        match r.args.generateAutomaticTestCases with
        | true  ->
            children |>
            //if some alternatives have restricted to always ABSENT (via WITH COMPONENTS constraint) then do not produce a test case for them.
            // except for backend with COPY semantics since they expect the result to be declared
            List.filter (fun c -> c.Optionality.IsNone || c.Optionality = (Some Asn1AcnAst.Asn1ChoiceOptionality.ChoiceAlwaysPresent) || (lm.lg.decodingKind = Copy && c.Optionality <> Some Asn1AcnAst.Asn1ChoiceOptionality.ChoiceAlwaysAbsent)) |>
            List.map handleChild |>
            withAlternativeVariants
        | false -> []


    let initTasFunction (p:CodegenScope) =
        let handleChild  (ch:ChChildInfo)  =
            let sChildName = (lm.lg.getAsn1ChChildBackendName ch)
            let sChildTypeDef = ch.chType.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
            let sChildTempVarName = (ToC ch.chType.id.AsString) + "_tmp"
            let chp = {p with accessPath = lm.lg.getChChild p.accessPath (if lm.lg.usesChoiceTempVarPath then sChildTempVarName else sChildName) ch.chType.isIA5String}
            let resVar = (p.accessPath.asIdentifier lm.lg) // TODO: resVar ok?
            let sChildID = (lm.lg.presentWhenName (Some typeDefinition) ch)
            let childContent_funcBody, childContent_localVariables =
                match ch.chType.initFunction.initProcedure with
                | None  ->
                    let fnc = ch.chType.initFunction.initTas
                    let childContent =
                        match lm.lg.init.choiceComponentTempInit with
                        | false ->  fnc chp
                        | true   -> fnc {p with accessPath = AccessPath.valueEmptyPath (sChildName + "_tmp")}
                    childContent.funcBody, childContent.localVariables
                | Some initProc  ->
                    match lm.lg.init.choiceComponentTempInit with
                    | false  ->
                        if lm.lg.usesChoiceTempVarPath then
                            initChildWithInitFunc sChildTempVarName initProc.funcName, []
                        else
                            initChildWithInitFunc (lm.lg.getPointer chp.accessPath) initProc.funcName, []
                    | true   -> initChildWithInitFunc (sChildName + "_tmp") initProc.funcName, []
            let funcBody = initChoice (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) childContent_funcBody sChildID sChildName sChildTypeDef typeDefinitionName sChildTempVarName (extractDefaultInitValue lm ch.chType.Kind) lm.lg.init.choiceComponentTempInit

            {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = childContent_localVariables}
        match initAlternatives children with
        | x::_  -> handleChild x
        | _     -> {InitFunctionResult.funcBody = ""; resultVar = (p.accessPath.asIdentifier lm.lg); localVariables = []}

    // As for SEQUENCE / SEQUENCE OF: with -ig only the procedure-based languages (C) drop the
    // children's init functions; Ada's init expression of the CHOICE calls them (<T>_<alt>_Init).
    let nonEmbeddedChildrenFuncs =
        children |> List.choose(fun ch ->
            match lm.lg.initMethod with
            | Procedure when r.args.generateConstInitGlobals -> None
            | Procedure ->
                match ch.chType.initFunction.initProcedure with
                | None -> None
                | Some _ -> Some ch.chType.initFunction
            | Function ->
                match ch.chType.initFunction.initFunction with
                | None -> None
                | Some _ -> Some ch.chType.initFunction)

    let constantInitExpression getChildExp () =
        initAlternatives children |> List.truncate 1 |>
        List.map (fun c ->
            let childName = lm.lg.getAsn1ChChildBackendName c
            let presentWhenName = lm.lg.presentWhenName (Some typeDefinition) c

            let childExp = getChildExp lm c.chType
            lm.init.initChoiceExpr childName presentWhenName childExp (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName)) |>
        List.head
    createInitFunctionCommon r lm t typeDefinition funcBody initTasFunction testCaseFuncs (constantInitExpression getChildExpression) (constantInitExpression getChildExpressionGlobal) nonEmbeddedChildrenFuncs [] []

let createReferenceType (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o :Asn1AcnAst.ReferenceType) (typeDefinition:TypeDefinitionOrReference) (baseType:Asn1Type) (us:State) =
    let initChildWithInitFunc = lm.init.initChildWithInitFunc
    let nonEmbeddedChildrenFuncs = []
    // coverage cycle 15o round 3, R3 A3: the referenced type's ACN emptied values pass a reference site unless the
    // site is a CONTAINING whose region is measured (external / fixed size, termination pattern, deduced): emptying a
    // list inside changes the region's size, which the region's length field, its range or a pattern must agree with.
    // An embedded length is computed by the encoder. The test values themselves are the referenced type's (unchanged)
    let siteVetoes =
        match o.encodingOptions with
        | None      -> false
        | Some eo   ->
            match eo.acnEncodingClass with
            | Asn1AcnAst.SZ_EC_LENGTH_EMBEDDED _    -> false
            | Asn1AcnAst.SZ_EC_ExternalField _
            | Asn1AcnAst.SZ_EC_FIXED_SIZE
            | Asn1AcnAst.SZ_EC_TerminationPattern _
            | Asn1AcnAst.SZ_EC_Deduced              -> true

    let moduleName, typeDefinitionName =
        match typeDefinition with
        | ReferenceToExistingDefinition refToExist   ->
            match refToExist.programUnit with
            | Some md -> md, refToExist.typedefName
            | None    -> ToC t.id.ModName, refToExist.typedefName
        | TypeDefinition                tdDef        ->
            match tdDef.baseType with
            | None -> ToC t.id.ModName, tdDef.typedefName
            | Some refToExist ->
                match refToExist.programUnit with
                | Some md -> md, refToExist.typedefName
                | None    -> ToC t.id.ModName, refToExist.typedefName



    let t1              = Asn1AcnAstUtilFunctions.GetActualTypeByName r o.modName o.tasName
    let t1WithExtensions = o.resolvedType;

    let bs = baseType.initFunction
    let bs =
        match siteVetoes with
        | false -> bs
        | true  -> {bs with automaticTestCases = bs.automaticTestCases |> List.map (fun atc -> {atc with emptiedAcn = None})}
    // The referenced type's init function is called whether or not the
    // type is complex: a SEQUENCE child of a non-RTL typedef (e.g. an
    // OCTET STRING type assignment) is initialized with it
    // (handleChild, ReferenceToExistingDefinition). Record the call in
    // both cases, or -icdPdus drops the function. Cycle i231b (round 2): also
    // for the merged type's own init (RefInitOwn), whose C statements call the
    // init functions of the referenced type assignment's components (TBase_y_Initialize)
    // and whose Ada decoders start from the referenced type's init (master too:
    // `Base (WITH COMPONENTS {..., x ABSENT})` with -icdPdus did not link)
    // cycle i231b: RefInitOwn = master's branch for a merged type with another uPER encoding; RefInitRoot = master's call
    // of the named (root) typedef's init; RefInitTas = the referenced type assignment's own init by its own name
    let choice = refInitChoice r lm t o
    // round 3: master records the edge for RefInitRoot only; the outputs of the init value model (C, Ada) record it for
    // every choice, the others (Rust, Scala, Python: InitValuesAsMaster) keep master's -icdPdus output
    let ns =
        match t.id.topLevelTas, choice, lm.lg.initValueModel with
        | None, _, _ ->
            //printfn "No type assignment info for %A" t.id
            us
        | Some _, RefInitOwn, InitValuesAsMaster -> us
        | Some tasInfo, (RefInitRoot | RefInitTas _), _
        | Some tasInfo, RefInitOwn, InitValuesTheValidatorAccepts ->
            let caller = {Caller.typeId = tasInfo; funcType=InitFunctionType}
            let callee = {Callee.typeId = {TypeAssignmentInfo.modName = o.modName.Value; tasName=o.tasName.Value} ; funcType=InitFunctionType}
            addFunctionCallToState us caller callee
    match choice with
    | RefInitOwn ->
        createInitFunctionCommon r lm t typeDefinition bs.initByAsn1Value bs.initTas bs.automaticTestCases bs.initExpressionFnc bs.initExpressionGlobalFnc  bs.nonEmbeddedChildrenFuncs [] [], ns
    | RefInitRoot | RefInitTas _ ->
        // cycle i231b: a site that master initialised with its merged init (another uPER encoding) and that now calls
        // the type assignment's init keeps master's children list (the dummy init calls of the automatic tests); the
        // uPER comparison is made only for that choice (round 2)
        let nonEmbeddedChildrenFuncs =
            match choice with
            | RefInitTas _ ->
                match TypesEquivalence.uperEquivalence t1 t1WithExtensions with
                | false -> bs.nonEmbeddedChildrenFuncs
                | true  -> nonEmbeddedChildrenFuncs
            | RefInitRoot | RefInitOwn -> nonEmbeddedChildrenFuncs
        match t.isComplexType with
        | true ->
            let baseFncName, baseGlobalName =
              match choice with
              | RefInitTas (f, g) -> f, g
              | RefInitRoot | RefInitOwn ->
                let funcName = typeDefinitionName + (lm.init.methodNameSuffix())
                let globalName = typeDefinitionName + "_constant"
                match lm.lg.hasModules with
                | false     -> funcName, globalName
                | true   ->
                    match t.id.ModName = o.modName.Value with
                    | true  -> funcName, globalName
                    | false -> lm.lg.constructCrossModuleFuncPrefix moduleName + funcName, lm.lg.constructCrossModuleTypeDefPrefix moduleName + globalName
            let constantInitExpression () = 
                if lm.lg.useInlineInitExpression then
                    bs.initExpressionFnc ()
                else
                    baseFncName + lm.lg.init.initMethSuffix baseType.Kind
            let constantInitExpressionGlobal () = baseGlobalName
            let initTasFunction (p:CodegenScope) =
                let resVar = (p.accessPath.asIdentifier lm.lg)
                let funcBody = initChildWithInitFunc (lm.lg.getPointer p.accessPath) baseFncName
                {InitFunctionResult.funcBody = funcBody; resultVar = resVar; localVariables = []}
            createInitFunctionCommon r lm t typeDefinition bs.initByAsn1Value initTasFunction bs.automaticTestCases constantInitExpression constantInitExpressionGlobal nonEmbeddedChildrenFuncs [] [], ns
        | false ->
            createInitFunctionCommon r lm t typeDefinition bs.initByAsn1Value bs.initTas bs.automaticTestCases bs.initExpressionFnc bs.initExpressionGlobalFnc bs.nonEmbeddedChildrenFuncs [] [], ns


module DastTestCaseCreation
open System
open System.Numerics
open System.IO

open FsUtils
open CommonTypes
open AbstractMacros
open DAst
open DAstUtilFunctions
open Language


let GetEncodingString (lm:LanguageMacros) = function
    | UPER  -> lm.lg.atc.uperPrefix
    | ACN   -> lm.lg.atc.acnPrefix
    | BER   -> lm.lg.atc.berPrefix
    | XER   -> lm.lg.atc.xerPrefix

let includedPackages r (lm:LanguageMacros) =
    match lm.lg.hasModules with
    | false     -> r.programUnits |> Seq.map(fun x -> lm.lg.sanitizeModuleName (System.IO.Path.GetFileNameWithoutExtension(x.testcase_specFileName)))
    | true      -> r.programUnits |> Seq.collect(fun x -> [lm.lg.sanitizeModuleName x.name; lm.lg.sanitizeModuleName x.testcase_name])


let rec gAmber (lm:LanguageMacros) (t:Asn1Type) =
    match t.Kind with
    | Integer      _ -> "&"  , "&"
    | Real         _ -> "&"  , "&"
    | IA5String    _ -> lm.lg.getAmberForType t.Kind.baseKind
    | OctetString  _ -> "&" , "&"
    | NullType     _ -> "&"  , "&"
    | BitString    _ -> "&" , "&"
    | Boolean      _ -> "&"  , "&"
    | Enumerated   _ -> "&" , "&"
    | SequenceOf   _ -> "&" , "&"
    | Sequence     _ -> "&" , "&"
    | Choice       _ -> "&" , "&"
    | ObjectIdentifier _ -> "&" , "&"
    | TimeType      _   -> "&"  , "&"
    | ReferenceType r -> gAmber lm r.resolvedType

let emitTestCaseAsFunc                      (lm:LanguageMacros) = lm.atc.emitTestCaseAsFunc
let emitTestCaseAsFunc_h                    (lm:LanguageMacros) = lm.atc.emitTestCaseAsFunc_h
let invokeTestCaseAsFunc                    (lm:LanguageMacros) = lm.atc.invokeTestCaseAsFunc

/// Coverage cycle 15h: an automatic test, and whether it has guarded checks (a check whose precondition is checked at
/// run time and that is skipped, printed and counted, when it does not hold: macro atcSkipped). A guarded test takes
/// the runner's skip counter (emitGuardedTestCaseAsFunc_h / invokeGuardedTestCaseAsFunc); the runner declares it and
/// prints the count as its last line only when the suite holds a guarded test, so every other output is unchanged.
type AtcTestFunctor = {
    functor : int -> string * string * string
    guarded : bool
}

/// The automatic tests are written 100 per file (test_case_001, ...): the file (and Ada package) of the test with
/// index idx (1-based). Coverage cycle 15h: the Ada state of a guarded test is reached through its file's package.
let atcTestsPerFile = 100
let testCaseFileName (fileIndex:int) = sprintf "test_case_%03d" fileIndex
/// Cycle 15p round 3 (P5): the tests appended by cycle 15p start a file of their own, so every file of the other tests
/// keeps its bytes (an Ada file ends its last procedure differently); cycle 15v: so do the tests it appends after them.
/// One (index of the group's first test, number of files before it) per non-empty appended group, in test order, set
/// by printAllTestCasesAndTestCaseRunner before the test functions are printed.
let mutable private appendedTestGroups : (int * int) list = []
let private fileIndexOf (idx:int) =
    match appendedTestGroups |> List.filter (fun (first, _) -> idx >= first) |> List.tryLast with
    | Some (first, filesBefore) -> filesBefore + (idx - first) / atcTestsPerFile + 1
    | None                      -> (idx - 1) / atcTestsPerFile + 1
let testCaseFileOfIndex (idx:int) = testCaseFileName (fileIndexOf idx)

let private plainTests (fs:(int -> string * string * string) list) = fs |> List.map (fun f -> {AtcTestFunctor.functor = f; guarded = false})

/// The header declaration, body and invocation of a test function (guarded: with the skip counter).
let private testFunctionParts (lm:LanguageMacros) (guarded:bool) (sFuncName:string) (func_body:string) =
    match guarded with
    | true  -> (lm.atc.emitGuardedTestCaseAsFunc_h sFuncName, func_body, lm.atc.invokeGuardedTestCaseAsFunc sFuncName)
    | false -> (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)
let emitTestCaseAsFunc_dummy_init           (lm:LanguageMacros) = lm.atc.emitTestCaseAsFunc_dummy_init
let emitTestCaseAsFunc_dummy_init_function  (lm:LanguageMacros) = lm.atc.emitTestCaseAsFunc_dummy_init_function


/// Type assignments whose name (with the type prefix, case insensitive) is defined in more than one
/// module. Ada automatic-test files USE every package, so the functions of these types (init,
/// enc_dec) have the same name in several packages and are called qualified
/// (ILangGeneric.atcQualifiedFuncName). Only these: qualifying every call made GNAT 2021 (Docker
/// image) hang on 10-SEQEUENCE/empty_seq.
let atcAmbiguousTypeNames (r:DAst.AstRoot) : string list =
    r.Files |> List.collect (fun f -> f.Modules) |>
    List.collect (fun m -> m.TypeAssignments |> List.map (fun tas -> (ToC2 (r.args.TypePrefix + tas.Name.Value)).ToLower(), m.Name.Value)) |>
    List.distinct |> List.countBy fst |> List.filter (fun (_, n) -> n > 1) |> List.map fst

/// The function belongs to one of these types: <T>_Init, <T>_<child>_Init, <T>_<ENC>_enc_dec ...
let private isAmbiguousTypeFunc (ambiguous:string list) (funcName:string) =
    let f = funcName.ToLower()
    ambiguous |> List.exists (fun t -> f.StartsWith (t + "_"))

let GetDatFile (r:DAst.AstRoot) lm (v:ValueAssignment) modName sTasName encAmper (enc:Asn1Encoding) =
    let generate_dat_file  = lm.atc.PrintSuite_call_codec_generate_dat_file
    let bGenerateDatFile = (r.args.CheckWithOss && v.Name.Value = "testPDU")
    match bGenerateDatFile, enc with
    | false,_     -> ""
    | true, ACN   -> ""
    | true, XER   -> generate_dat_file modName sTasName encAmper (GetEncodingString lm enc) "Byte"
    | true, BER   -> generate_dat_file modName sTasName encAmper (GetEncodingString lm enc) "Byte"
    | true, UPER  -> generate_dat_file modName sTasName encAmper (GetEncodingString lm enc) "Bit"

let PrintValueAssignmentAsTestCase (r:DAst.AstRoot) lm (e:Asn1Encoding) (v:ValueAssignment) (m:Asn1Module) (typeModName:string) (sTasName : string)  (idx :int) dummyInitStatementsNeededForStatementCoverage  =
    let modName = typeModName//ToC m.Name.Value
    let sFuncName = sprintf "test_case_%A_%06d" e idx
    let encAmper, initAmper = gAmber lm v.Type
    let curProgramUnitName = ""  //Main program has no module (test cases import qualified names; language hooks render the prefix)
    let valueType = match v.Type.typeDefinitionOrReference with
                    | TypeDefinition  td -> lm.lg.constructCrossModuleTypeDefPrefix modName + td.typedefName
                    | ReferenceToExistingDefinition ref -> lm.lg.constructCrossModuleTypeDefPrefix modName + ref.typedefName
    
    let initStatement = DAstVariables.printValue r lm curProgramUnitName v.Type None v.Value.kind
    let initStatement = lm.lg.formatValueAssignmentTestCase (resolveReferenceType v.Type.Kind) valueType initStatement
    // Scala prepends "val tc_data = " for Integer; Python re-types structured aliases.
    let initStatement = lm.lg.formatInitStatementForTestCase v.Type.Kind.baseKind modName sTasName initStatement
    let sTestCaseIndex = idx.ToString()
    let bStatic = match v.Type.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
    let GetDatFile = GetDatFile r lm v modName sTasName encAmper
    let func_def = emitTestCaseAsFunc_h lm sFuncName
    let soEncDecPrefix = if isAmbiguousTypeFunc (atcAmbiguousTypeNames r) (sTasName + "_enc_dec") then Some (lm.lg.atcQualifiedFuncName (modName + "_auto_tcs") "") else None
    let func_body = emitTestCaseAsFunc lm sFuncName [] modName sTasName encAmper (GetEncodingString lm e) true initStatement bStatic "" dummyInitStatementsNeededForStatementCoverage initAmper soEncDecPrefix
    let func_invocation = invokeTestCaseAsFunc lm sFuncName
    (func_def, func_body, func_invocation)

let PrintAutomaticTestCase (r:DAst.AstRoot) (lm:LanguageMacros) (e:Asn1Encoding) (initStatement:String) (localVars : LocalVariable list) (m:Asn1Module) (t:Asn1Type) (modName : string) (sTasName : string)  (idx :int) initFuncName  =
    let sFuncName = sprintf "test_case_%A_%06d" e idx
    //let modName = ToC m.Name.Value
    let arrsVars = localVars |> List.map(fun lv -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct |> Seq.toList

    let encAmper, initAmper = gAmber lm t
    let initStatement =
        match t.ActualType.Kind with
        | ObjectIdentifier _ -> lm.lg.adjustTestCaseObjectIdentifierInit modName sTasName initStatement
        | _ -> initStatement
    // Python: a structured alias TAS's automatic test value is built with the resolved (base)
    // type's constructor, but this test exercises the alias TAS (its enc_dec functions). For XER
    // the XML element tag is the value's runtime type name, so a base-typed value encodes
    // <BaseType> while the alias decode expects <AliasType>. Re-type the value to the alias so
    // the generic .encode(Encoding) dispatches to the alias's encoder and uses the alias tag
    // (idempotent when the value is already alias-typed). uPER/ACN have no element tags, so this
    // is a no-op there. Only structured kinds are handled: scalar/enum/null alias values are
    // already alias-typed (re-wrapping would corrupt them) and NULL objects reject __class__.
    let initStatement = lm.lg.formatInitStatementForTestCase t.Kind.baseKind modName sTasName initStatement
    let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
    let GetDatFile = ""
    let sTestCaseIndex = idx.ToString()
    let func_def = emitTestCaseAsFunc_h lm sFuncName
    let soEncDecPrefix = if isAmbiguousTypeFunc (atcAmbiguousTypeNames r) (sTasName + "_enc_dec") then Some (lm.lg.atcQualifiedFuncName (modName + "_auto_tcs") "") else None
    let func_body = emitTestCaseAsFunc lm sFuncName arrsVars modName sTasName encAmper (GetEncodingString lm e) false initStatement bStatic "" initFuncName initAmper soEncDecPrefix
    let func_invocation = invokeTestCaseAsFunc lm sFuncName
    (func_def, func_body, func_invocation)

/// The generated name of a type assignment (another one than the prefix and the ASN.1 name when two modules define the name)
let private tasTypeName (r:DAst.AstRoot) (lm:LanguageMacros) (modName:string) (tasName:string) =
    let m = r.Files |> List.collect (fun f -> f.Modules) |> List.find (fun m -> m.Name.Value = modName)
    let tas = m.TypeAssignments |> List.find (fun tas -> tas.Name.Value = tasName)
    (lm.lg.getTypeDefinition tas.Type.FT_TypeDefinition).typeName

let getTypeDecl (r:DAst.AstRoot) (vasPU_name:string) (lm:LanguageMacros) (vas:ValueAssignment) =
    let t = vas.Type
    match t.Kind with
    | Integer _
    | Real _
    | Boolean _     -> lm.lg.getLongTypedefName t.typeDefinitionOrReference
    | ReferenceType ref ->
        let tasName = tasTypeName r lm ref.baseInfo.modName.Value ref.baseInfo.tasName.Value
        match lm.lg.hasModules with
        | false     -> tasName
        | true ->
            match ToC vasPU_name = ToC ref.baseInfo.modName.Value with
            | true  -> tasName
            |false  -> lm.lg.constructCrossModuleTypeDefPrefix (ToC ref.baseInfo.modName.Value) + tasName


    | _             ->
        match t.tasInfo with
        | Some tasInfo    -> tasTypeName r lm tasInfo.modName tasInfo.tasName
        | None            -> lm.lg.getLongTypedefName t.typeDefinitionOrReference



let TestSuiteFileName = "testsuite"

/// An init function that the dummy statements of the automatic tests call (the type's own and its children's).
type DummyInitCall = {
    sTypeName     : string      // the type of the dummy variable (with modules: qualified by its package)
    sProgramUnit  : string      // the package of the type's definition
    sFuncName     : string      // the init function's own name
    sCallName     : string      // the name the call uses (qualified when the type name is ambiguous)
    sDummyVarName : string
}

let dummyInitCalls (ambiguous:string list) (lm:Language.LanguageMacros) (t:Asn1Type) : DummyInitCall list =
    let pdummy = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tmp0" }
    let rec getInitializationFunctions (n:InitFunction) =
        seq {
            for c in n.nonEmbeddedChildrenFuncs do
                yield! getInitializationFunctions c
            yield n
        } |> Seq.toList
    let actualInitFuncNames =
        getInitializationFunctions t.initFunction |>
        List.choose (fun i ->
            match i.initProcedure with
            | None  -> None
            | Some initProc ->  Some initProc.funcName) |>
        Set.ofList

    GetMySelfAndChildren2 lm t pdummy |>
    List.choose(fun (t,p) ->
        // Skip children whose access path is not rooted at the dummy variable.
        // This happens for CHOICE children in languages where getChChild creates
        // a standalone path (e.g. Rust enum variants) — the init call would
        // reference a variable that doesn't exist in scope.
        if p.accessPath.rootId <> pdummy.accessPath.rootId then None else
        let initProc = t.initFunction.initProcedure
        let dummyVarName =
            match t.isIA5String with
            | true  ->  lm.lg.getValue p.accessPath
            | false ->  lm.lg.getPointer p.accessPath
        let sTypeName = lm.lg.getLongTypedefName t.typeDefinitionOrReference
        let sProgramUnit = (lm.lg.getTypeDefinition t.FT_TypeDefinition).programUnit
        let sTypeName =
            match lm.lg.hasModules with
            | false -> sTypeName
            | true ->
                match sTypeName.Contains "." with
                | true  -> sTypeName
                | false -> sProgramUnit + "." + sTypeName
        match initProc with
        | None  -> None
        | Some initProc when actualInitFuncNames.Contains initProc.funcName ->
            let sInitFuncName =
                match isAmbiguousTypeFunc ambiguous initProc.funcName with
                | true  -> lm.lg.atcQualifiedFuncName sProgramUnit initProc.funcName
                | false -> initProc.funcName
            Some {DummyInitCall.sTypeName = sTypeName; sProgramUnit = sProgramUnit; sFuncName = initProc.funcName; sCallName = sInitFuncName; sDummyVarName = dummyVarName}
        | Some _ -> None)

let emitDummyInitStatementsNeededForStatementCoverage (ambiguous:string list) (lm:Language.LanguageMacros) (t:Asn1Type) =
    dummyInitCalls ambiguous lm t |>
    List.map (fun c ->
        match lm.lg.initMethod with
        | InitMethod.Procedure ->
            emitTestCaseAsFunc_dummy_init lm c.sTypeName c.sCallName c.sDummyVarName
        | InitMethod.Function ->
            emitTestCaseAsFunc_dummy_init_function lm c.sTypeName c.sCallName c.sDummyVarName)

/// The kinds of automatic tests with an invalid value (C).
type InvalidValueKind =
    | InvalidChoiceSelector   // CHOICE selector set to <X>_NONE
    | InvalidEnumValue        // ENUMERATED field set to a value that is not an item
    | ExcludedEnumItem        // ENUMERATED field set to a declared item that its constraints exclude

/// Nodes of a type's own tree that can hold an invalid in-memory value, as
/// (node type id, statement that sets the invalid value, kind):
/// a CHOICE selector is set to <X>_NONE (always the first enumerator, i.e. 0),
/// an ENUMERATED field to the smallest non-negative integer that is not an item
/// value. Referenced types are covered by their own type assignment's tests;
/// SEQUENCE OF elements are skipped because an automatic test value does not
/// tell which element holds a nested node.
let rec invalidValueNodes (lm:LanguageMacros) (path:AccessPath) (t:Asn1Type) : (ReferenceToType * string * InvalidValueKind) list =
    match t.Kind with
    | Choice ch ->
        let setNone = sprintf "%s%skind = 0; /* <X>_NONE */" (path.joined lm.lg) (lm.lg.getAccess path)
        let children =
            ch.children |>
            List.collect (fun c ->
                match c.Optionality with
                | Some Asn1AcnAst.ChoiceAlwaysAbsent -> []
                | Some Asn1AcnAst.ChoiceAlwaysPresent
                | None -> invalidValueNodes lm (lm.lg.getChChild path (lm.lg.getAsn1ChChildBackendName c) c.chType.isIA5String) c.chType)
        (t.id, setNone, InvalidChoiceSelector) :: children
    | Enumerated en ->
        let values = en.baseInfo.items |> List.map (fun it -> it.definitionValue) |> Set.ofList
        let invalid = Seq.initInfinite BigInteger |> Seq.find (fun v -> not (values.Contains v))
        [(t.id, sprintf "%s = %s; /* not an item value */" (path.joined lm.lg) (invalid.ToString()), InvalidEnumValue)]
    | Sequence sq ->
        sq.children |>
        List.collect (fun c ->
            match c with
            | AcnChild _ -> []
            | Asn1Child ch ->
                match ch.Optionality with
                | Some Asn1AcnAst.AlwaysAbsent -> []
                | Some Asn1AcnAst.AlwaysPresent
                | Some (Asn1AcnAst.Optional _)
                | None ->
                    let chPath = lm.lg.getSeqChild path (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
                    invalidValueNodes lm chPath ch.Type)
    | SequenceOf _ | ReferenceType _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _
    | BitString _ | Boolean _ | ObjectIdentifier _ | TimeType _ -> []

/// ENUMERATED nodes whose constraints permit only some of the declared items, e.g. a PUS
/// header field fixed by WITH COMPONENTS. The encoders and decoders keep an arm for every
/// declared item, which valid values never reach. Unlike invalidValueNodes this follows
/// references: such constraints are usually applied at the reference site, and the
/// constrained reference is encoded inline in the parent.
let rec excludedValueNodes (lm:LanguageMacros) (path:AccessPath) (t:Asn1Type) : (ReferenceToType * string * InvalidValueKind) list =
    match t.Kind with
    | Enumerated en ->
        // validItems applies only the type's own constraints; WITH COMPONENTS of an
        // enclosing type arrive as withcons.
        let permitted = en.baseInfo.items |> List.filter (Asn1Fold.isValidValueGeneric (en.baseInfo.cons @ en.baseInfo.withcons) (fun a b -> a = b.Name.Value))
        let valid = permitted |> List.map (fun it -> it.Name.Value) |> Set.ofList
        // one test per excluded item: each item has its own encoder and decoder arm
        en.baseInfo.items |>
        List.filter (fun it -> not (valid.Contains it.Name.Value)) |>
        List.map (fun it -> (t.id, sprintf "%s = %s; /* %s: excluded by a constraint */" (path.joined lm.lg) (it.definitionValue.ToString()) it.Name.Value, ExcludedEnumItem))
    | ReferenceType rf -> excludedValueNodes lm path rf.resolvedType
    | Choice ch ->
        ch.children |>
        List.collect (fun c ->
            match c.Optionality with
            | Some Asn1AcnAst.ChoiceAlwaysAbsent -> []
            | Some Asn1AcnAst.ChoiceAlwaysPresent
            | None -> excludedValueNodes lm (lm.lg.getChChild path (lm.lg.getAsn1ChChildBackendName c) c.chType.isIA5String) c.chType)
    | Sequence sq ->
        sq.children |>
        List.collect (fun c ->
            match c with
            | AcnChild _ -> []
            | Asn1Child ch ->
                match ch.Optionality with
                | Some Asn1AcnAst.AlwaysAbsent -> []
                | Some Asn1AcnAst.AlwaysPresent
                | Some (Asn1AcnAst.Optional _)
                | None ->
                    let chPath = lm.lg.getSeqChild path (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
                    excludedValueNodes lm chPath ch.Type)
    | SequenceOf _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _
    | BitString _ | Boolean _ | ObjectIdentifier _ | TimeType _ -> []

/// One automatic test per invalid-value node of a type assignment, for the
/// UPER and ACN encodings of languages that can represent such values. Each
/// starts from the first used automatic test value that contains the node.
let invalidValueTestCases (lm:LanguageMacros) (e:Asn1Encoding) (t:Asn1Type) (atcs:AutomaticTestCase list) =
    let encFuncName =
        match e with
        | Asn1Encoding.UPER -> t.uperEncFunction.funcName
        | Asn1Encoding.ACN  -> t.acnEncFunction |> Option.bind (fun f -> f.funcName)
        | Asn1Encoding.XER
        | Asn1Encoding.BER  -> None
    let decFuncName =
        match e with
        | Asn1Encoding.UPER -> t.uperDecFunction.funcName
        | Asn1Encoding.ACN  -> t.acnDecFunction |> Option.bind (fun f -> f.funcName)
        | Asn1Encoding.XER
        | Asn1Encoding.BER  -> None
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsInvalidValueTests, encFuncName, decFuncName, isValidFuncName with
    | true, Some sEncFunc, Some sDecFunc, Some sIsValidFunc ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        (invalidValueNodes lm p.accessPath t) @ (excludedValueNodes lm p.accessPath t) |>
        List.choose (fun (nodeId, sSetInvalid, kind) ->
            atcs |>
            List.tryFind (fun atc -> nodeId = t.id || atc.testCaseTypeIDsMap.ContainsKey nodeId) |>
            Option.map (fun atc ->
                fun idx ->
                    let sFuncName =
                        match kind with
                        | InvalidChoiceSelector
                        | InvalidEnumValue -> sprintf "test_case_invalid_%A_%06d" e idx
                        | ExcludedEnumItem -> sprintf "test_case_excluded_%A_%06d" e idx
                    let initStatement = atc.initTestCaseFunc p
                    let arrsVars = initStatement.localVariables |> List.map(fun lv -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct |> Seq.toList
                    let encAmper, _ = gAmber lm t
                    let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                    let sTasName = (lm.lg.getTypeDefinition t.FT_TypeDefinition).typeName
                    let sEnc = GetEncodingString lm e
                    let func_body =
                        match kind with
                        | InvalidChoiceSelector -> lm.atc.emitInvalidValueTestCase sFuncName arrsVars sTasName encAmper sEnc initStatement.funcBody bStatic sSetInvalid sIsValidFunc sEncFunc t.equalFunction.isEqualFuncName
                        | InvalidEnumValue      -> lm.atc.emitInvalidValueTestCase sFuncName arrsVars sTasName encAmper sEnc initStatement.funcBody bStatic sSetInvalid sIsValidFunc sEncFunc None
                        | ExcludedEnumItem      -> lm.atc.emitExcludedValueTestCase sFuncName arrsVars sTasName encAmper sEnc initStatement.funcBody bStatic sSetInvalid sIsValidFunc sEncFunc sDecFunc
                    (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)))
    | _ -> []

/// Where an invalid discriminant (coverage step 12d) sits: in the type's own tree, where step 02's
/// test_case_invalid_* encode it unchecked already, or behind a reference / in a SEQUENCE OF element, where the
/// parent often encodes it inline with its own default arm.
type DiscriminantPlace =
    | OwnTree
    | Nested

/// How a constraint-violation test calls the encoders.
type ViolationEncoding =
    | CheckedOnly                           // a value outside a constraint: an unchecked encoder may write garbage or out of bounds
    | InvalidEnumItem of DiscriminantPlace  // an ENUMERATED value that is no item
    | InvalidSelector of DiscriminantPlace  // a CHOICE selector set to <X>_NONE

/// Where a constraint-violation test goes (coverage cycle 15n). A new kind of violation must not take the place of an
/// existing test (a reference site takes the referenced type's first violation) nor renumber the tests after it.
type ViolationPlacement =
    | InOrder           // master's 11c tests (test_case_constraint_*, in the order of the type assignments)
    | AfterAllTests     // after all other tests (the C unterminated strings)
    | AfterEverything   // cycle 15p: appended after every other test (violations of a reference site's own constraints,
                        // and master's violations that only a start value holding an alias root can take); never lifted
    | AfterCycle15y     // cycle g100-3a: in the g100 group after the 15y tests (the highest character outside an
                        // alphabet); never lifted to a reference site, never taken by the 15p appended tests

/// Cycle 15p round 3: the referenced type assignment's validator, called on the node a change wrote.
type WrittenValueCheck = {
    sModName        : string
    sIsValidFunc    : string
    path            : AccessPath
}

/// Cycle i365: whether a violation is a grown size of a SIZE site (see ConstraintViolation.siteGrowth).
type SiteGrowth =
    | NoSiteGrowth
    | GrowsAtSizeSite

/// Coverage step 11c (T2): a value just outside one constraint, set on one node of a type assignment's value.
/// IsConstraintValid must return FALSE with errCode, every checked encoder too; for a nested invalid discriminant
/// (step 12d) every unchecked encoder must fail as well.
type ConstraintViolation = {
    nodeId          : ReferenceToType           // the start test value must contain this node
    contextNodes    : ReferenceToType list      // ... and these (the reference sites on the way to it)
    presentChildren : ReferenceToType list      // ... and have these OPTIONAL children present
    nonEmptySeqOfs  : ReferenceToType list      // ... and at least one element in these SEQUENCE OFs (element 0 is changed)
    // coverage cycle 15x: the change is set in every element of a SEQUENCE OF that selects the node (step 14f, a loop
    // over the elements), not in element 0
    everyElement    : bool
    inAlternative   : bool                      // ... and select the CHOICE alternatives on the way (via nodeId)
    setInvalid      : string                    // the statement that sets the invalid value
    errCode         : ErrorCode                 // the code IsConstraintValid must return
    errCodeModule   : string                    // the program unit that defines it
    what            : string                    // what is changed, for the test's comment
    encoding        : ViolationEncoding         // whether the unchecked encoders are called too
    localVariables  : LocalVariable list        // the statement's own locals (the element index of a loop, step 14f)
    // coverage cycle 15h: the change sets a size above the constraint's maximum, so it makes elements / octets live that
    // the (valid) start value never wrote; the guarded violation tests do not take such a change (Codex, Q2/A2 review)
    grows           : bool
    placement       : ViolationPlacement
    // cycle 15p: context nodes that are the root of a referenced type assignment (an alias: Alias ::= Inner), i.e. the
    // value of the site listed just before them in contextNodes; no test value has a key for them
    siteRoots       : ReferenceToType list
    // cycle 15p round 3 (L0): the change writes an automatic value of the referenced type assignment at this path, so the
    // test checks at run time that the referenced validator accepts it (else the check is skipped, counted, printed)
    writtenValueCheck : WrittenValueCheck option
    // cycle i365: the change sets a size above the maximum of a SIZE at a reference site / on a WITH COMPONENTS child
    // (siteSizeViolations, the 14p3 child SIZE arm) and writes or leaves the new positions (GrownContent)
    siteGrowth      : SiteGrowth
}

/// A violation of a referenced type or of a SEQUENCE OF element, seen from the enclosing type.
let private nested (v:ConstraintViolation) =
    match v.encoding with
    | CheckedOnly       -> v
    | InvalidEnumItem _ -> {v with encoding = InvalidEnumItem Nested}
    | InvalidSelector _ -> {v with encoding = InvalidSelector Nested}

/// A reference site with constraints of its own (h Inner (WITH COMPONENTS {...})) gets a merged type whose nodes, and
/// the automatic test values of the site, are keyed by the site's ids (Outer.h.k), not by the referenced type's
/// (Inner.k): the ids under the referenced type are moved under the merged type.
let private rebaseIds (fromId:ReferenceToType) (toId:ReferenceToType) (v:ConstraintViolation) =
    let prefix = fromId.ToScopeNodeList
    let rebase (id:ReferenceToType) =
        let nodes = id.ToScopeNodeList
        match nodes.Length >= prefix.Length && List.take prefix.Length nodes = prefix with
        | true  -> ReferenceToType (toId.ToScopeNodeList @ List.skip prefix.Length nodes)
        | false -> id
    {v with nodeId = rebase v.nodeId; contextNodes = List.map rebase v.contextNodes
            presentChildren = List.map rebase v.presentChildren; nonEmptySeqOfs = List.map rebase v.nonEmptySeqOfs
            siteRoots = List.map rebase v.siteRoots}

/// The node with this id in a type's tree, through references (only the subtrees whose ids lead to it).
let rec private tryFindNode (id:ReferenceToType) (t:Asn1Type) : Asn1Type option =
    let leadsTo (x:ReferenceToType) =
        let p, l = x.ToScopeNodeList, id.ToScopeNodeList
        p.Length <= l.Length && List.take p.Length l = p
    match t.id = id, leadsTo t.id with
    | true, _      -> Some t
    | false, false -> None
    | false, true  ->
        match t.Kind with
        | Sequence sq   -> sq.children |> List.tryPick (fun c -> match c with Asn1Child ch -> tryFindNode id ch.Type | AcnChild _ -> None)
        | Choice ch     -> ch.children |> List.tryPick (fun c -> tryFindNode id c.chType)
        | SequenceOf o  -> tryFindNode id o.childType
        | ReferenceType rf -> tryFindNode id rf.resolvedType
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
        | Enumerated _ | ObjectIdentifier _ | TimeType _ -> None

let rec private rangeEndpoints (c:Asn1AcnAst.RangeTypeConstraint<'v,'v>) : 'v list =
    match c with
    | Asn1AcnAst.RangeUnionConstraint (_, c1, c2, _)
    | Asn1AcnAst.RangeIntersectionConstraint (_, c1, c2)
    | Asn1AcnAst.RangeExceptConstraint (_, c1, c2)
    | Asn1AcnAst.RangeRootConstraint2 (_, c1, c2)        -> rangeEndpoints c1 @ rangeEndpoints c2
    | Asn1AcnAst.RangeAllExceptConstraint (_, c1)
    | Asn1AcnAst.RangeRootConstraint (_, c1)             -> rangeEndpoints c1
    | Asn1AcnAst.RangeSingleValueConstraint (_, v)       -> [v]
    | Asn1AcnAst.RangeConstraint (_, a, b, _, _)         -> [a; b]
    | Asn1AcnAst.RangeConstraint_val_MAX (_, a, _)       -> [a]
    | Asn1AcnAst.RangeConstraint_MIN_val (_, b, _)       -> [b]

/// The INTEGER values that the language typedef of the node can hold: with base-type typedefs (C) the whole
/// word, with ranged typedefs (Ada) only the uPER range, i.e. the gaps of a value set.
let private representableInt (r:DAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Integer) (v:BigInteger) =
    match lm.lg.typedefConstraintModel with
    | TypedefsAreBaseTypes  ->
        match r.args.slim, o.intClass with
        | true, (Asn1AcnAst.ASN1SCC_Int8 (a, b) | Asn1AcnAst.ASN1SCC_Int16 (a, b) | Asn1AcnAst.ASN1SCC_Int32 (a, b) | Asn1AcnAst.ASN1SCC_Int64 (a, b)
                | Asn1AcnAst.ASN1SCC_Int (a, b) | Asn1AcnAst.ASN1SCC_UInt8 (a, b) | Asn1AcnAst.ASN1SCC_UInt16 (a, b)
                | Asn1AcnAst.ASN1SCC_UInt32 (a, b) | Asn1AcnAst.ASN1SCC_UInt64 (a, b) | Asn1AcnAst.ASN1SCC_UInt (a, b)) ->
            // -slim: the typedef is the smallest C type of the class
            a <= v && v <= b
        | false, _ ->
            let bits = int r.args.integerSizeInBytes * 8
            match o.isUnsigned with
            | true  -> v >= 0I && v < BigInteger.Pow (2I, bits)
            | false -> v >= -(BigInteger.Pow (2I, bits - 1)) && v < BigInteger.Pow (2I, bits - 1)
    | TypedefsEnforceRanges ->
        match o.uperRange with
        | Concrete (a, b) -> a <= v && v <= b
        | NegInf b        -> v <= b
        | PosInf a        -> a <= v
        | Full            -> true

/// Values next to the constraint's endpoints that violate it (both ends of a range: one test per condition of
/// the range check, for MC/DC). baseCons: the values must satisfy them (a reference-site constraint narrows them).
let private intViolatingValues (r:DAst.AstRoot) (lm:LanguageMacros) (o:Asn1AcnAst.Integer) (baseCons:Asn1AcnAst.IntegerTypeConstraint list) (cons:Asn1AcnAst.IntegerTypeConstraint list) =
    cons |> List.collect rangeEndpoints |> List.collect (fun v -> [v - 1I; v + 1I]) |> List.distinct |> List.sort |>
    List.filter (fun v ->
        representableInt r lm o v && Asn1Fold.isValidValueRanged baseCons v && not (Asn1Fold.isValidValueRanged cons v))

/// Values next to the constraint's endpoints that violate it: the endpoint - 1 / + 1, or, where that rounds back to the
/// endpoint (|v| >= 2^53, e.g. -1.0E300..1.0E300), the next double below / above it (coverage step 14q): beyond the
/// largest double that is -/+ infinity, which only C writes (constraintViolationRealInfinity; the Ada REAL types are
/// floating-point types without infinities). Not with a 32-bit asn1Real (-fpWordSize 4): such a neighbour does not
/// survive the conversion to float.
let private realViolatingValues (r:DAst.AstRoot) (lm:LanguageMacros) (cons:Asn1AcnAst.RealTypeConstraint list) =
    let nextDoubles = r.args.floatingPointSizeInBytes = 8I
    let below (v:double) = match v - 1.0 with w when w < v || not nextDoubles -> w | _ -> Math.BitDecrement v
    let above (v:double) = match v + 1.0 with w when w > v || not nextDoubles -> w | _ -> Math.BitIncrement v
    let writable (v:double) =
        match Double.IsInfinity v, lm.lg.typedefConstraintModel with
        | false, _                     -> true
        | true, TypedefsAreBaseTypes   -> true
        | true, TypedefsEnforceRanges  -> false
    cons |> List.collect rangeEndpoints |> List.collect (fun v -> [below v; above v]) |> List.distinct |> List.sort |>
    List.filter (fun v -> writable v && not (Asn1Fold.isValidValueRanged cons v))

/// A SIZE whose value set is one interval and nothing else (no value constraints): the sizes min - 1 and max + 1.
let rec private pureSize (c:Asn1AcnAst.SizableTypeConstraint<'v>) =
    match c with
    | Asn1AcnAst.SizeConstraint _                    -> true
    | Asn1AcnAst.SizeIntersectionConstraint (_, a, b) -> pureSize a && pureSize b
    | Asn1AcnAst.SizeUnionConstraint _ | Asn1AcnAst.SizeAllExceptConstraint _ | Asn1AcnAst.SizeExceptConstraint _
    | Asn1AcnAst.SizeRootConstraint _ | Asn1AcnAst.SizeRootConstraint2 _ | Asn1AcnAst.SizeSingleValueConstraint _ -> false

/// String constraints made only of SIZE and FROM (no value sets, unions, exceptions), and whether one is a FROM.
let rec private sizeOrAlphabet (c:Asn1AcnAst.IA5StringConstraint) =
    match c with
    | Asn1AcnAst.StrSizeConstraint _
    | Asn1AcnAst.AlphabetConstraint _                   -> true
    | Asn1AcnAst.StrIntersectionConstraint (_, a, b)     -> sizeOrAlphabet a && sizeOrAlphabet b
    | Asn1AcnAst.StrUnionConstraint _ | Asn1AcnAst.StrAllExceptConstraint _ | Asn1AcnAst.StrExceptConstraint _
    | Asn1AcnAst.StrRootConstraint _ | Asn1AcnAst.StrRootConstraint2 _ | Asn1AcnAst.StrSingleValueConstraint _ -> false

let rec private hasAlphabet (c:Asn1AcnAst.IA5StringConstraint) =
    match c with
    | Asn1AcnAst.AlphabetConstraint _                   -> true
    | Asn1AcnAst.StrIntersectionConstraint (_, a, b)     -> hasAlphabet a || hasAlphabet b
    | Asn1AcnAst.StrSizeConstraint _ | Asn1AcnAst.StrUnionConstraint _ | Asn1AcnAst.StrAllExceptConstraint _ | Asn1AcnAst.StrExceptConstraint _
    | Asn1AcnAst.StrRootConstraint _ | Asn1AcnAst.StrRootConstraint2 _ | Asn1AcnAst.StrSingleValueConstraint _ -> false

/// Coverage step 14q: whether every OCTET / BIT STRING of size n violates the constraint, whatever its content: Some
/// false = surely invalid, Some true = valid, None = depends on the content (a single value of that size).
let rec private sizeVerdict (n:BigInteger) (valueSize:'v -> BigInteger) (c:Asn1AcnAst.SizableTypeConstraint<'v>) : bool option =
    let or3 a b = match a, b with | Some true, _ | _, Some true -> Some true | Some false, Some false -> Some false | _ -> None
    let and3 a b = match a, b with | Some false, _ | _, Some false -> Some false | Some true, Some true -> Some true | _ -> None
    match c with
    | Asn1AcnAst.SizeUnionConstraint (_, a, b, _)    -> or3 (sizeVerdict n valueSize a) (sizeVerdict n valueSize b)
    // extensible constraints: not decided here (as before 14q)
    | Asn1AcnAst.SizeRootConstraint _ | Asn1AcnAst.SizeRootConstraint2 _ -> None
    | Asn1AcnAst.SizeIntersectionConstraint (_, a, b) -> and3 (sizeVerdict n valueSize a) (sizeVerdict n valueSize b)
    | Asn1AcnAst.SizeAllExceptConstraint (_, a)     -> sizeVerdict n valueSize a |> Option.map not
    | Asn1AcnAst.SizeExceptConstraint (_, a, b)     -> and3 (sizeVerdict n valueSize a) (sizeVerdict n valueSize b |> Option.map not)
    | Asn1AcnAst.SizeSingleValueConstraint (_, v)   -> (match valueSize v = n with | true -> None | false -> Some false)
    | Asn1AcnAst.SizeConstraint (_, pc)             -> Some (n >= 0I && n <= BigInteger UInt32.MaxValue && Asn1Fold.isValidValueRanged [pc] (uint32 n))

/// Coverage step 14q: the values of a constraint made only of single values (a value set, unions of them); None for
/// any other constraint.
let rec private pureValueSet (c:Asn1AcnAst.SizableTypeConstraint<'v>) : 'v list option =
    match c with
    | Asn1AcnAst.SizeSingleValueConstraint (_, v)                                    -> Some [v]
    | Asn1AcnAst.SizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SizeRootConstraint2 (_, a, b) -> Option.map2 (@) (pureValueSet a) (pureValueSet b)
    | Asn1AcnAst.SizeRootConstraint (_, a)                                           -> pureValueSet a
    | Asn1AcnAst.SizeIntersectionConstraint _ | Asn1AcnAst.SizeAllExceptConstraint _ | Asn1AcnAst.SizeExceptConstraint _
    | Asn1AcnAst.SizeConstraint _                                                    -> None

/// Coverage step 14q: an OCTET / BIT STRING whose constraints are value sets and SIZEs: every valid value is in every
/// value set (members). The test changes the start value (a member) with the Equal toggle of 14a / 14i (first bit /
/// first byte; C and Ada change different bits, flips lists both results), which keeps its size; when no flip of a
/// member is a member, the changed value is outside a value set.
let private valueSetChanged (cons:Asn1AcnAst.SizableTypeConstraint<'v> list) (key:'v -> string) (flips:string -> string list) : bool =
    let sets = cons |> List.map (fun c -> c, pureValueSet c)
    match sets |> List.forall (fun (c, vs) -> vs.IsSome || pureSize c), sets |> List.choose snd with
    | false, _ | true, []   -> false
    | true, first :: rest   ->
        let toSet (vs:'v list) = vs |> List.map key |> Set.ofList
        let members = rest |> List.fold (fun acc vs -> Set.intersect acc (toSet vs)) (toSet first)
        not members.IsEmpty &&
        members |> Set.forall (fun m -> m <> "" && flips m |> List.forall (fun f -> not (members.Contains f)))

let rec private pureSeqOfSize (c:Asn1AcnAst.SequenceOfConstraint) =
    match c with
    | Asn1AcnAst.SeqOfSizeConstraint _                    -> true
    | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, a, b) -> pureSeqOfSize a && pureSeqOfSize b
    | Asn1AcnAst.SeqOfSizeUnionConstraint _ | Asn1AcnAst.SeqOfSizeAllExceptConstraint _ | Asn1AcnAst.SeqOfSizeExceptConstraint _
    | Asn1AcnAst.SeqOfSizeRootConstraint _ | Asn1AcnAst.SeqOfSizeRootConstraint2 _ | Asn1AcnAst.SeqOfSizeSingleValueConstraint _
    | Asn1AcnAst.SeqOfSeqWithComponentConstraint _      -> false

/// The named constraints of a WITH COMPONENTS constraint (top level and intersections only).
let rec private withComponents (c:Asn1AcnAst.SeqConstraint) : Asn1AcnAst.NamedConstraint list =
    match c with
    | Asn1AcnAst.SeqOrChWithComponentsConstraint (_, ncs) -> ncs
    | Asn1AcnAst.SeqOrChIntersectionConstraint (_, a, b) -> withComponents a @ withComponents b
    | Asn1AcnAst.SeqOrChUnionConstraint _ | Asn1AcnAst.SeqOrChAllExceptConstraint _ | Asn1AcnAst.SeqOrChExceptConstraint _
    | Asn1AcnAst.SeqOrChRootConstraint _ | Asn1AcnAst.SeqOrChRootConstraint2 _ | Asn1AcnAst.SeqOrChSingleValueConstraint _ -> []

let private ownErrCode (t:Asn1Type) =
    match t.isValidFunction with
    | Some f ->
        match f.outcome, f.errCodes with
        | MayBeInvalid, e::_  -> Some e
        | MayBeInvalid, []
        | AlwaysValid, _      -> None
    | None   -> None

let private tryFindTypeAssignment (r:DAst.AstRoot) (modName:string) (tasName:string) =
    r.Files |> List.collect (fun f -> f.Modules) |> List.tryFind (fun m -> m.Name.Value = modName) |>
    Option.bind (fun m -> m.TypeAssignments |> List.tryFind (fun ts -> ts.Name.Value = tasName))

/// The maximum size of the in-memory array of a string type, at the end of its chain of base types (as
/// Asn1AcnAstUtilFunctions.typedefMaxSize); None when a type assignment on the way is not found.
let rec private typedefStringMaxSize (r:DAst.AstRoot) (t:Asn1Type) : BigInteger option =
    match t.inheritInfo with
    | Some inf ->
        tryFindTypeAssignment r inf.modName inf.tasName |> Option.bind (fun ts -> typedefStringMaxSize r ts.Type)
    | None ->
        match t.ActualType.Kind with
        | IA5String o -> Some o.baseInfo.maxSize.uper
        | _           -> None

/// The SIZE range of a referenced sizeable type assignment and whether its typedef is the fixed-size one (no length
/// field): the typedef is the one at the end of the chain of referenced type assignments (as typedefIsFixedSize).
let rec private referencedSizeRange (r:DAst.AstRoot) (modName:string) (tasName:string) : (BigInteger * BigInteger * bool) option =
    match tryFindTypeAssignment r modName tasName with
    | None    -> None
    | Some ts ->
        let typedefFixed (isFixed:bool) =
            match ts.Type.Kind with
            | ReferenceType ref -> referencedSizeRange r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value |> Option.map (fun (_, _, f) -> f)
            | _                 -> Some isFixed
        let range (minSize:BigInteger) (maxSize:BigInteger) =
            typedefFixed (minSize = maxSize) |> Option.map (fun f -> (minSize, maxSize, f))
        match ts.Type.ActualType.Kind with
        | OctetString o -> range o.baseInfo.minSize.uper o.baseInfo.maxSize.uper
        | BitString o   -> range o.baseInfo.minSize.uper o.baseInfo.maxSize.uper
        | SequenceOf o  -> range o.baseInfo.minSize.uper o.baseInfo.maxSize.uper
        | _             -> None

/// Cycle i365: a constraint of an OCTET / BIT STRING whose check reads the content (a value set), not only the size.
let rec private sizeConReadsContent (c:Asn1AcnAst.SizableTypeConstraint<'v>) =
    match c with
    | Asn1AcnAst.SizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SizeIntersectionConstraint (_, a, b)
    | Asn1AcnAst.SizeExceptConstraint (_, a, b) | Asn1AcnAst.SizeRootConstraint2 (_, a, b) -> sizeConReadsContent a || sizeConReadsContent b
    | Asn1AcnAst.SizeAllExceptConstraint (_, a) | Asn1AcnAst.SizeRootConstraint (_, a)   -> sizeConReadsContent a
    | Asn1AcnAst.SizeSingleValueConstraint _                                            -> true
    | Asn1AcnAst.SizeConstraint _                                                       -> false

/// Cycle i365: a constraint of a SEQUENCE OF whose check reads the elements (WITH COMPONENT, a value set), not only the size.
let rec private seqOfConReadsContent (c:Asn1AcnAst.SequenceOfConstraint) =
    match c with
    | Asn1AcnAst.SeqOfSizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, a, b)
    | Asn1AcnAst.SeqOfSizeExceptConstraint (_, a, b) | Asn1AcnAst.SeqOfSizeRootConstraint2 (_, a, b) -> seqOfConReadsContent a || seqOfConReadsContent b
    | Asn1AcnAst.SeqOfSizeAllExceptConstraint (_, a) | Asn1AcnAst.SeqOfSizeRootConstraint (_, a)   -> seqOfConReadsContent a
    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _ | Asn1AcnAst.SeqOfSeqWithComponentConstraint _   -> true
    | Asn1AcnAst.SeqOfSizeConstraint _                                                            -> false

/// Cycle i365 r2 (Codex P2-2): whether the SIZE constraints of an OCTET / BIT STRING / SEQUENCE OF accept size n, as
/// the generated validator decides (extension additions accepted: a root with additions is an OR, as the 15p verdict);
/// None = decided by the content (a value set, WITH COMPONENT). The candidates of a SIZE site are the sizes next to the
/// site's range inside the referenced type's [min, max], which a SIZE union with a gap (SIZE(0..1 | 3..4)) can reject.
let private or3s (a:bool option) (b:bool option) =
    match a, b with
    | Some true, _ | _, Some true   -> Some true
    | Some false, Some false        -> Some false
    | Some false, None | None, Some false | None, None -> None
let private and3s (a:bool option) (b:bool option) =
    match a, b with
    | Some false, _ | _, Some false -> Some false
    | Some true, Some true          -> Some true
    | Some true, None | None, Some true | None, None -> None
let private sizeInRange (n:BigInteger) (pc:Asn1AcnAst.PosIntTypeConstraint) =
    Some (n >= 0I && n <= BigInteger UInt32.MaxValue && Asn1Fold.isValidValueRanged [pc] (uint32 n))
let rec private stringSizeOnlyVerdict (n:BigInteger) (c:Asn1AcnAst.SizableTypeConstraint<'v>) : bool option =
    match c with
    | Asn1AcnAst.SizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SizeRootConstraint2 (_, a, b) -> or3s (stringSizeOnlyVerdict n a) (stringSizeOnlyVerdict n b)
    | Asn1AcnAst.SizeIntersectionConstraint (_, a, b)   -> and3s (stringSizeOnlyVerdict n a) (stringSizeOnlyVerdict n b)
    | Asn1AcnAst.SizeAllExceptConstraint (_, a)         -> stringSizeOnlyVerdict n a |> Option.map not
    | Asn1AcnAst.SizeExceptConstraint (_, a, b)         -> and3s (stringSizeOnlyVerdict n a) (stringSizeOnlyVerdict n b |> Option.map not)
    | Asn1AcnAst.SizeRootConstraint (_, a)              -> stringSizeOnlyVerdict n a
    | Asn1AcnAst.SizeSingleValueConstraint _            -> None
    | Asn1AcnAst.SizeConstraint (_, pc)                 -> sizeInRange n pc
let rec private seqOfSizeOnlyVerdict (n:BigInteger) (c:Asn1AcnAst.SequenceOfConstraint) : bool option =
    match c with
    | Asn1AcnAst.SeqOfSizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SeqOfSizeRootConstraint2 (_, a, b) -> or3s (seqOfSizeOnlyVerdict n a) (seqOfSizeOnlyVerdict n b)
    | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, a, b)  -> and3s (seqOfSizeOnlyVerdict n a) (seqOfSizeOnlyVerdict n b)
    | Asn1AcnAst.SeqOfSizeAllExceptConstraint (_, a)        -> seqOfSizeOnlyVerdict n a |> Option.map not
    | Asn1AcnAst.SeqOfSizeExceptConstraint (_, a, b)        -> and3s (seqOfSizeOnlyVerdict n a) (seqOfSizeOnlyVerdict n b |> Option.map not)
    | Asn1AcnAst.SeqOfSizeRootConstraint (_, a)             -> seqOfSizeOnlyVerdict n a
    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _ | Asn1AcnAst.SeqOfSeqWithComponentConstraint _ -> None
    | Asn1AcnAst.SeqOfSizeConstraint (_, pc)                -> sizeInRange n pc

/// Cycle i365 r2: the SIZE constraints of the validator of t (its ActualType: the constraints of the whole chain) do not
/// surely reject size n. A content-dependent verdict (None) keeps the candidate as on master: a grown size is then dropped
/// anyway (grownContent: CannotWrite), a smaller one keeps master's test (its octets / elements were written).
let private sizeNotSurelyRejected (t:Asn1Type) (n:BigInteger) : bool =
    let all (verdicts:bool option list) = verdicts |> List.forall (fun x -> x <> Some false)
    match t.ActualType.Kind with
    | OctetString o -> all (o.baseInfo.cons |> List.map (stringSizeOnlyVerdict n))
    | BitString o   -> all (o.baseInfo.cons |> List.map (stringSizeOnlyVerdict n))
    | SequenceOf o  -> all (o.baseInfo.cons |> List.map (seqOfSizeOnlyVerdict n))
    | Integer _ | Real _ | IA5String _ | NullType _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | Choice _
    | TimeType _ | ReferenceType _ -> false

/// Cycle i365 (q/issues.md Issues 365 / 295): what a constraint-violation test that sets a size above the maximum of a
/// variable-size SEQUENCE OF / OCTET / BIT STRING (ConstraintViolation.grows: a reference site's SIZE, a WITH COMPONENTS
/// child's SIZE) writes besides the new length. The validator of the referenced / child type runs before the check the
/// test targets (a reference site calls the referenced validator first; a SEQUENCE checks its children before its WITH
/// COMPONENTS), and it reads the positions the start value never wrote when it checks the elements / octets.
type private GrownContent =
    | NothingReadsElements                              // nothing before the targeted check reads the new positions:
                                                        // only the length changes
    | ElementsWritten of string * LocalVariable list    // elements 0 .. n-1 set to the element type's first automatic
                                                        // value (statements after the length, their locals)
    | CannotWrite                                       // no value of that size is known to pass the earlier checks: no test

/// The SEQUENCE OF type assignment (or inline type) whose validator loops over the elements of a value of t: the end of
/// a chain of references (Sub ::= LRec (SIZE(1..2)) calls LRec's validator).
let rec private seqOfChainEnd (r:DAst.AstRoot) (t:Asn1Type) : Asn1Type option =
    match t.Kind with
    | ReferenceType ref -> tryFindTypeAssignment r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value |> Option.bind (fun ts -> seqOfChainEnd r ts.Type)
    | SequenceOf _      -> Some t
    | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _
    | Sequence _ | Choice _ | TimeType _ -> None

/// validated: the type whose validator checks the value at path before the targeted check (the reference site, or the
/// WITH COMPONENTS child; its ActualType holds the constraints of the whole chain); n: the new size, above the maximum.
let private grownContent (r:DAst.AstRoot) (lm:LanguageMacros) (path:AccessPath) (validated:Asn1Type) (n:BigInteger) : GrownContent =
    // OCTET / BIT STRING: a SIZE check reads no octet / bit; a value set reads them, and the new ones (0) can make the
    // value a non-member, so the value set's code comes first (i365 Fable review C1, WB / WC / WD). Not fixed here: the
    // automatic values of value-set strings at SIZE sites are themselves wrong (q/issues.md Issue 370)
    let octets (readsContent:bool) =
        match readsContent with
        | false -> NothingReadsElements
        | true  -> CannotWrite
    match validated.ActualType.Kind with
    | OctetString o -> octets (o.baseInfo.cons |> List.exists sizeConReadsContent)
    | BitString o   -> octets (o.baseInfo.cons |> List.exists sizeConReadsContent)
    | SequenceOf o  ->
        match o.baseInfo.cons |> List.exists seqOfConReadsContent, seqOfChainEnd r validated |> Option.map (fun x -> x.Kind) with
        // a WITH COMPONENT / value set on the list itself reads every element, also of an AlwaysValid element type
        // (DastValidate2 with_component_check), and an element's automatic value can violate it
        | true, _                       -> CannotWrite
        | false, Some (SequenceOf e)    ->
            // the referenced validator's element loop (DastValidate2.isValidSequenceOfFunction: no loop when the element
            // has no check or an AlwaysValid one)
            match e.childType.isValidFunction with
            | None
            | Some {IsValidFunction.outcome = AlwaysValid}  -> NothingReadsElements
            | Some {IsValidFunction.outcome = MayBeInvalid} ->
                // the value the SEQUENCE OF's own automatic values put at index 0 (as valid as master's start values)
                match DAstInitialize.acnValidChildTestCasesOf r.args.hasAcn e.childType with
                | []        -> CannotWrite
                | atc :: _  ->
                    let sIdx = sprintf "i%d" (path.SequenceOfLevel + 1)
                    let elemPath = lm.lg.getArrayItem path sIdx e.childType.isIA5String
                    let elemInit = atc.initTestCaseFunc {CodegenScope.modName = ToC "MainProgram"; accessPath = elemPath}
                    ElementsWritten (lm.atc.constraintViolationEveryElement sIdx (n.ToString()) [] elemInit.funcBody,
                                     SequenceOfIndex (path.SequenceOfLevel + 1, None) :: elemInit.localVariables)
        | false, Some (Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | Choice _ | TimeType _ | ReferenceType _)
        | false, None                   -> CannotWrite
    | Integer _ | Real _ | IA5String _ | NullType _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | Choice _
    | TimeType _ | ReferenceType _ -> CannotWrite

/// A violation that sets a new length (initVarSizeSequenceOf): with ConstraintViolation.grows, the content above
/// (grownContent); else unchanged (a smaller size keeps elements the start value wrote).
let private withGrownContent (r:DAst.AstRoot) (lm:LanguageMacros) (path:AccessPath) (validated:Asn1Type) (n:BigInteger) (v:ConstraintViolation) : ConstraintViolation option =
    match v.grows with
    | false -> Some v
    | true  ->
        match grownContent r lm path validated n with
        | NothingReadsElements          -> Some {v with siteGrowth = GrowsAtSizeSite}
        | ElementsWritten (sSet, lvs)   -> Some {v with setInvalid = v.setInvalid + "\n" + sSet; localVariables = lvs @ v.localVariables; siteGrowth = GrowsAtSizeSite}
        | CannotWrite                   -> None

/// The constraint violations of a type's own tree (coverage step 11c). A reference contributes only the first
/// violation of the referenced type assignment (its own tests cover the rest), so that the parent's check of the
/// call is covered, every invalid discriminant of it (step 12d), plus the violations of the constraints added at
/// the reference site.
/// Coverage step 12f: the type assignments that have exactly one reference site in the value of a type, counted through
/// nested references (Inner once in Mid, Mid twice in Outer: two Inner sites). A site inside a SEQUENCE OF element is one
/// per element: the automatic test values give the elements different values.
let private uniqueReferenceSites (r:DAst.AstRoot) (root:Asn1Type) : Set<string * string> =
    let rec sites (many:bool) (t:Asn1Type) : ((string * string) * int) list =
        match t.Kind with
        | Sequence sq       -> sq.children |> List.collect (fun c -> match c with Asn1Child ch -> sites many ch.Type | AcnChild _ -> [])
        | Choice ch         -> ch.children |> List.collect (fun c -> sites many c.chType)
        | SequenceOf o      -> sites true o.childType
        | ReferenceType rf  ->
            let key = rf.baseInfo.modName.Value, rf.baseInfo.tasName.Value
            let inside =
                match tryFindTypeAssignment r (fst key) (snd key) with
                | Some ts -> sites many ts.Type
                | None    -> []
            (key, (if many then 2 else 1)) :: inside
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
        | Enumerated _ | ObjectIdentifier _ | TimeType _ -> []
    sites false root |> List.groupBy fst |> List.filter (fun (_, xs) -> (xs |> List.sumBy snd) = 1) |> List.map fst |> Set.ofList

/// Coverage step 14f: the conditions under which the node at the scope nodes `rest` below `t` (at `path`) exists in a
/// value: the selected CHOICE alternatives and present OPTIONAL children on the way, down to the first reference or
/// SEQUENCE OF (an inner SEQUENCE OF loops over its elements with guards of its own).
let rec private selectionGuards (lm:LanguageMacros) (path:AccessPath) (t:Asn1Type) (rest:ScopeNode list) : string list =
    match t.Kind, rest with
    | Sequence sq, SEQ_CHILD (name, _) :: tl ->
        match sq.children |> List.tryPick (fun c -> match c with Asn1Child ch when ch.Name.Value = name -> Some ch | _ -> None) with
        | None    -> []
        | Some ch ->
            let chName = lm.lg.getAsn1ChildBackendName ch
            let present =
                match ch.Optionality with
                | Some (Asn1AcnAst.Optional _) -> [lm.lg.getSeqChildIsPresent path chName]
                | Some Asn1AcnAst.AlwaysPresent | Some Asn1AcnAst.AlwaysAbsent | None -> []
            present @ selectionGuards lm (lm.lg.getSeqChild path chName ch.Type.isIA5String ch.Optionality.IsSome) ch.Type tl
    | Choice chc, CH_CHILD (name, _, _) :: tl ->
        match chc.children |> List.tryFind (fun c -> c.Name.Value = name) with
        | None   -> []
        | Some c ->
            let selected = sprintf "%s%skind %s %s" (path.joined lm.lg) (lm.lg.getAccess path) lm.lg.eqOp (lm.lg.presentWhenName (Some t.typeDefinitionOrReference) c)
            selected :: selectionGuards lm (lm.lg.getChChild path (lm.lg.getAsn1ChChildBackendName c) c.chType.isIA5String) c.chType tl
    | _ -> []

/// Cycle 15p: the storage of a reference site is the referenced type assignment's: the site declares no type of its own
/// (ReferenceToExistingDefinition) or one that is another name of an existing definition (C `typedef Str Short;`, Ada
/// `subtype Short is Str;`: TypeDefinition with that baseType), and that definition is the referenced type assignment's
/// typedef or one it is itself another name of (Al ::= Str gives `typedef Str Al;`, and Short ::= Al (SIZE(..)) gives
/// `typedef Str Short;`). Then a value of the referenced type assignment (one of its automatic test values, a string of
/// its capacity) fits the site's storage; else (a type of the site's own, a definition from the runtime) the site gets
/// no such test.
let private typedefShared (r:DAst.AstRoot) (lm:LanguageMacros) (site:Asn1Type) (referenced:Asn1Type) =
    let unitOf (t:Asn1Type) = (lm.lg.getTypeDefinition t.FT_TypeDefinition).programUnit
    let storageOf (t:Asn1Type) =
        match t.typeDefinitionOrReference with
        | ReferenceToExistingDefinition rd when not rd.definedInRtl -> Some (Option.defaultValue (unitOf t) rd.programUnit, rd.typedefName)
        | ReferenceToExistingDefinition _                           -> None
        | TypeDefinition td ->
            match td.baseType with
            | Some b when not b.definedInRtl    -> Some (Option.defaultValue (unitOf t) b.programUnit, b.typedefName)
            | Some _ | None                     -> None
    let ownTypedef (t:Asn1Type) =
        match t.typeDefinitionOrReference with
        | TypeDefinition td                     -> Some (unitOf t, td.typedefName)
        | ReferenceToExistingDefinition _       -> None
    let typeAssignments = r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments)
    // the referenced type assignment's typedef and the definitions it is another name of (bounded: a chain of type
    // assignments, each step to another one)
    let rec chain (depth:int) (t:Asn1Type) : (string * string) list =
        match ownTypedef t, depth with
        | None, _       -> []
        | Some k, 0     -> [k]
        | Some k, _     ->
            let next =
                storageOf t |>
                Option.bind (fun b -> typeAssignments |> List.tryFind (fun ts -> ownTypedef ts.Type = Some b)) |>
                Option.map (fun ts -> chain (depth - 1) ts.Type)
            k :: Option.defaultValue [] next
    match storageOf site with
    | Some s    -> chain 16 referenced |> List.contains s
    | None      -> false

/// Cycle 15p round 3: the merged ASN.1 / ACN kind of a DAst type (for DastValidate2.siteCheckList).
let private acnKindOf (t:Asn1Type) : Asn1AcnAst.Asn1TypeKind option =
    match t.Kind with
    | Integer o         -> Some (Asn1AcnAst.Integer o.baseInfo)
    | Real o            -> Some (Asn1AcnAst.Real o.baseInfo)
    | IA5String o       -> Some (match o.baseInfo.isNumeric with | true -> Asn1AcnAst.NumericString o.baseInfo | false -> Asn1AcnAst.IA5String o.baseInfo)
    | OctetString o     -> Some (Asn1AcnAst.OctetString o.baseInfo)
    | BitString o       -> Some (Asn1AcnAst.BitString o.baseInfo)
    | SequenceOf o      -> Some (Asn1AcnAst.SequenceOf o.baseInfo)
    | NullType o        -> Some (Asn1AcnAst.NullType o.baseInfo)
    | Boolean o         -> Some (Asn1AcnAst.Boolean o.baseInfo)
    | Enumerated o      -> Some (Asn1AcnAst.Enumerated o.baseInfo)
    | Sequence o        -> Some (Asn1AcnAst.Sequence o.baseInfo)
    | Choice o          -> Some (Asn1AcnAst.Choice o.baseInfo)
    | ObjectIdentifier o -> Some (Asn1AcnAst.ObjectIdentifier o.baseInfo)
    | TimeType o        -> Some (Asn1AcnAst.TimeType o.baseInfo)
    | ReferenceType o   -> Some (Asn1AcnAst.ReferenceType o.baseInfo)

/// Cycle 15p stop-rule cut (final review R3-1): the site's validator builds its check list from the type assignment at
/// the end of the reference chain by name (DastValidate2.createReferenceTypeFunction: GetActualTypeByName), the tests
/// from the merged type of the referenced type assignment; they differ for a site over a site with extension additions
/// (B ::= INTEGER (0..8, ..., 9..30), S3 ::= B (0..5, ..., 6..7), S5 ::= S3 (1..6): the validator checks 0..8, the
/// merged type says 0..5). No site test unless both lists are equal (master's behaviour there: no test).
let private siteCheckListsAgree (r:DAst.AstRoot) (ts:TypeAssignment) (ref:ReferenceType) =
    let rec definingByName (depth:int) (t:Asn1Type) : Asn1Type option =
        match t.Kind with
        | ReferenceType o ->
            match depth > 0 with
            | true  -> tryFindTypeAssignment r o.baseInfo.modName.Value o.baseInfo.tasName.Value |> Option.bind (fun x -> definingByName (depth - 1) x.Type)
            | false -> None
        | Integer _ | Real _ | IA5String _ | OctetString _ | BitString _ | SequenceOf _ | NullType _ | Boolean _
        | Enumerated _ | Sequence _ | Choice _ | ObjectIdentifier _ | TimeType _ -> Some t
    // the validator's second argument (the site's t.ActualType.Kind)
    let rec actualKind (k:Asn1AcnAst.Asn1TypeKind) =
        match k with
        | Asn1AcnAst.ReferenceType o -> actualKind o.resolvedType.Kind
        | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
        | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _
        | Asn1AcnAst.Enumerated _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _ | Asn1AcnAst.Choice _
        | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ -> k
    let siteActual = actualKind ref.baseInfo.resolvedType.Kind
    let validatorChecks = definingByName 64 ts.Type |> Option.bind acnKindOf |> Option.map (fun k -> DastValidate2.siteCheckList k siteActual ref.baseInfo.refCons)
    let modelChecks = acnKindOf ts.Type.ActualType |> Option.map (fun k -> DastValidate2.siteCheckList k siteActual ref.baseInfo.refCons)
    match validatorChecks, modelChecks with
    | Some a, Some b            -> a = b
    | Some _, None | None, Some _ | None, None -> false

/// Cycle 15p round 3: the description of an appended test is built from numbers and ASN.1 names only and passes this
/// whitelist (letters, digits and " .,()|-_:=+"; anything else, e.g. a quote, a control character, a trigraph's "?" or a
/// non-ASCII character, becomes "_"): it goes into a C / Ada comment and string literal.
let private atcSafeText (s:string) =
    String (s |> Seq.map (fun c -> match Char.IsAsciiLetterOrDigit c || " .,()|-_:=+".Contains c with | true -> c | false -> '_') |> Seq.toArray)

let rec private marksOnly (c:Asn1AcnAst.ChoiceConstraint) =
    match c with
    | Asn1AcnAst.SeqOrChWithComponentsConstraint (_, ncs)                                   -> ncs |> List.forall (fun nc -> nc.Constraint.IsNone)
    | Asn1AcnAst.SeqOrChUnionConstraint (_, a, b, _) | Asn1AcnAst.SeqOrChIntersectionConstraint (_, a, b)
    | Asn1AcnAst.SeqOrChRootConstraint2 (_, a, b)                                           -> marksOnly a && marksOnly b
    | Asn1AcnAst.SeqOrChRootConstraint (_, a)                                               -> marksOnly a
    | Asn1AcnAst.SeqOrChAllExceptConstraint _ | Asn1AcnAst.SeqOrChExceptConstraint _
    | Asn1AcnAst.SeqOrChSingleValueConstraint _                                             -> false

/// Cycle 15p round 3 (L1, closed by default): an appended test changes one node; every type on the way from the tested
/// type assignment's root to it (the strict ancestors of the node and of the reference sites on the way, each in its own
/// type assignment) must let the node's own check be the first to see the change. The order of a type's own checks and
/// its components' comes from DastValidate2.ownChecksOrder (the order the validators are built in): own checks after the
/// components pass; own checks before them pass only when they cannot read the node (a CHOICE without constraints or
/// with marks only, a SEQUENCE OF with pure SIZE constraints, a SEQUENCE without constraints); a reference site calls the
/// referenced validator first, then its own checks: passes. Anything not found or not listed vetoes.
let private appendedPathPasses (r:DAst.AstRoot) (v:ConstraintViolation) : bool =
    let strictAncestors (id:ReferenceToType) =
        let nodes = id.ToScopeNodeList
        [2 .. nodes.Length - 1] |> List.map (fun n -> ReferenceToType (List.take n nodes))
    let passes (order:DastValidate2.OwnChecksOrder) (ownCannotRead:bool) =
        match order with
        | DastValidate2.OwnChecksAfterComponents    -> true
        | DastValidate2.OwnChecksBeforeComponents   -> ownCannotRead
    v.contextNodes @ [v.nodeId] |> List.collect strictAncestors |> List.distinct |>
    List.forall (fun a ->
        match a.ToScopeNodeList with
        | MD md :: TA ta :: _ ->
            match tryFindTypeAssignment r md ta |> Option.bind (fun ts -> tryFindNode a ts.Type) with
            | None   -> false
            | Some n ->
                match n.Kind with
                | Sequence sq       -> passes (DastValidate2.ownChecksOrder DastValidate2.SequenceChecks) sq.baseInfo.cons.IsEmpty
                | Choice ch         -> passes (DastValidate2.ownChecksOrder DastValidate2.ChoiceChecks) (ch.baseInfo.cons |> List.forall marksOnly)
                | SequenceOf o      -> passes (DastValidate2.ownChecksOrder DastValidate2.SequenceOfChecks) (o.baseInfo.cons |> List.forall pureSeqOfSize)
                | ReferenceType _   -> true
                | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
                | Enumerated _ | ObjectIdentifier _ | TimeType _ -> false
        | (MD _ | TA _ | VA _ | SEQ_CHILD _ | CH_CHILD _ | PRM _ | SQF) :: _ | [] -> false)

/// Cycle 15p: a reference site's own constraints by kind (INTEGER, string, SEQUENCE OF, CHOICE; the others are not
/// read by the site arms)
type private SiteConstraints = {
    ints    : Asn1AcnAst.IntegerTypeConstraint list
    strs    : Asn1AcnAst.IA5StringConstraint list
    seqOfs  : Asn1AcnAst.SequenceOfConstraint list
    choices : Asn1AcnAst.ChoiceConstraint list
}

let private siteConstraintsOf (cons:Asn1AcnAst.AnyConstraint list) : SiteConstraints =
    let empty = {ints = []; strs = []; seqOfs = []; choices = []}
    List.foldBack (fun (c:Asn1AcnAst.AnyConstraint) (acc:SiteConstraints) ->
        match c with
        | Asn1AcnAst.IntegerTypeConstraint z    -> {acc with ints = z :: acc.ints}
        | Asn1AcnAst.IA5StringConstraint z      -> {acc with strs = z :: acc.strs}
        | Asn1AcnAst.SequenceOfConstraint z     -> {acc with seqOfs = z :: acc.seqOfs}
        | Asn1AcnAst.ChoiceConstraint z         -> {acc with choices = z :: acc.choices}
        | Asn1AcnAst.RealTypeConstraint _ | Asn1AcnAst.OctetStringConstraint _ | Asn1AcnAst.BitStringConstraint _
        | Asn1AcnAst.BoolConstraint _ | Asn1AcnAst.EnumConstraint _ | Asn1AcnAst.ObjectIdConstraint _
        | Asn1AcnAst.SeqConstraint _ | Asn1AcnAst.NullConstraint | Asn1AcnAst.TimeConstraint _ -> acc) cons empty

/// unique: the type assignments with one reference site in the tested value (uniqueReferenceSites).
/// relax (coverage cycle 15h, A2): the 15c P3 relaxation, for the guarded violation tests only: an ALWAYS PRESENT child
/// needs no selection (it is present in every valid value), so its "absent" violation reaches reference sites with
/// several uses and SEQUENCE OF elements. Master's tests are computed without it.
let rec constraintViolations (r:DAst.AstRoot) (lm:LanguageMacros) (relax:bool) (unique:Set<string * string>) (path:AccessPath) (t:Asn1Type) : ConstraintViolation list =
    let mk nodeId sSet errCode what = {nodeId = nodeId; contextNodes = []; presentChildren = []; nonEmptySeqOfs = []; everyElement = false; inAlternative = false; setInvalid = sSet; errCode = errCode; errCodeModule = ToC t.id.ModName; what = what; encoding = CheckedOnly; localVariables = []; grows = false; placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth}
    /// surelyInvalid n: every value of size n violates the constraints (coverage step 14q: also SIZE with value sets)
    let sizeViolations (minSize:BigInteger) (maxSize:BigInteger) (surelyInvalid:BigInteger -> bool) =
        match lm.lg.typedefConstraintModel, ownErrCode t, minSize <> maxSize with
        | TypedefsAreBaseTypes, Some e, true ->
            [minSize - 1I; maxSize + 1I] |> List.filter (fun n -> n >= 0I && surelyInvalid n) |>
            List.map (fun n -> {mk t.id (lm.init.initVarSizeSequenceOf (path.joined lm.lg) (lm.lg.getAccess path) n []) e (sprintf "size %A, outside %A..%A" n minSize maxSize) with grows = n > maxSize})
        | TypedefsAreBaseTypes, _, _
        | TypedefsEnforceRanges, _, _ -> []     // the Ada Length subtype holds the SIZE range
    // coverage step 14q: the start value (a member of the value sets) with its first bit / byte changed
    let valueSetViolation (bChanged:bool) (toggle:EqualityToggle) =
        match bChanged, ownErrCode t with
        | true, Some e ->
            match lm.lg.atcEqualityToggle toggle path with
            | Some sSet -> [mk t.id sSet e "the start value with its first bit / byte changed, outside the value set"]
            | None      -> []
        | true, None
        | false, _ -> []
    match t.Kind with
    | Integer o ->
        match ownErrCode t with
        | None   -> []
        | Some e ->
            intViolatingValues r lm o.baseInfo [] o.baseInfo.cons |>
            List.map (fun v ->
                let sv = lm.lg.intValueToString v o.baseInfo.intClass
                mk t.id (lm.init.initInteger (lm.lg.getValue path) sv false "" "") e (sprintf "%s, outside %s" sv (o.baseInfo.cons |> List.map (fun c -> c.ASN1) |> Seq.StrJoin "")))
    | Real o ->
        match ownErrCode t with
        | None   -> []
        | Some e ->
            realViolatingValues r lm o.baseInfo.cons |>
            List.map (fun v ->
                let sSet =
                    match Double.IsInfinity v with
                    | true  -> lm.atc.constraintViolationRealInfinity (lm.lg.getValue path) (v < 0.0)
                    | false -> lm.init.initReal (lm.lg.getValue path) v false "" ""
                mk t.id sSet e (sprintf "%A, outside %s" v (o.baseInfo.cons |> List.map (fun c -> c.ASN1) |> Seq.StrJoin "")))
    | OctetString o ->
        // coverage step 14q: the first byte changed (C: its first bit, Ada: all its bits)
        let octets (v:Asn1AcnAst.OctetStringValue * _) = fst v |> List.map (fun b -> sprintf "%02X" b.Value) |> String.concat ""
        let flips (m:string) =
            let b0 = Convert.ToInt32 (m.Substring (0, 2), 16)
            [b0 ^^^ 0x80; b0 ^^^ 0xFF] |> List.map (fun b -> sprintf "%02X%s" b (m.Substring 2))
        let octetCount (v:Asn1AcnAst.OctetStringValue * _) = BigInteger (List.length (fst v))
        sizeViolations o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (fun n -> o.baseInfo.cons |> List.exists (fun c -> sizeVerdict n octetCount c = Some false)) @
        valueSetViolation (valueSetChanged o.baseInfo.cons octets flips) (ToggleByte 0I)
    | BitString o   ->
        // coverage step 14q: the first bit changed (C, Ada); Ada with -adaBitStringAlignment: the first 8 bits
        let bits (v:Asn1AcnAst.BitStringValue * _) = (fst v).Value
        let flips (m:string) =
            let flip (n:int) = String (m |> Seq.mapi (fun i c -> match i < n, c with | true, '0' -> '1' | true, '1' -> '0' | _ -> c) |> Seq.toArray)
            [flip 1; flip 8]
        let bitCount (v:Asn1AcnAst.BitStringValue * _) = BigInteger (fst v).Value.Length
        sizeViolations o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (fun n -> o.baseInfo.cons |> List.exists (fun c -> sizeVerdict n bitCount c = Some false)) @
        valueSetViolation (valueSetChanged o.baseInfo.cons bits flips) (ToggleBit 0I)
    | SequenceOf o  ->
        let own = sizeViolations o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (fun _ -> o.baseInfo.cons |> List.forall pureSeqOfSize)
        let needsSelection (v:ConstraintViolation) = v.inAlternative || not v.presentChildren.IsEmpty
        let elemPath = lm.lg.getArrayItem path (string lm.lg.ArrayStartIndex) o.childType.isIA5String
        let elems = constraintViolations r lm relax unique elemPath o.childType |>
                    // the elements get different test values, but the test value says only that one of them selects the
                    // alternative or has the OPTIONAL child present (element 0 is changed): no selection inside an element
                    List.filter (needsSelection >> not) |>
                    List.map (fun v -> nested {v with nonEmptySeqOfs = t.id::v.nonEmptySeqOfs})
        // Coverage step 14f (q/issues.md Issue 51): a violation that needs a selection is set in every element that makes
        // it (a loop over the elements, guarded by the CHOICE alternatives / OPTIONAL children on the way to the node);
        // the test value guarantees that one element does (the SEQUENCE OF merges the maps of its elements)
        let everyElement =
            let sIdx = sprintf "i%d" (path.SequenceOfLevel + 1)
            let elemPathI = lm.lg.getArrayItem path sIdx o.childType.isIA5String
            let sCount =
                // the type's own typedef (a reference with a SIZE of its own shares the referenced one: ReferenceType branch)
                match o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper with
                | true  -> string o.baseInfo.maxSize.uper
                | false -> lm.lg.Length (path.joined lm.lg) (lm.lg.getAccess path)
            let elemPrefix = t.id.ToScopeNodeList @ [SQF]
            let underElement (id:ReferenceToType) =
                let nodes = id.ToScopeNodeList
                nodes.Length > elemPrefix.Length && List.take elemPrefix.Length nodes = elemPrefix
            constraintViolations r lm relax unique elemPathI o.childType |>
            // cycle 15p stop-rule cut (final review R3-3): no test whose written value is checked at run time (a CHOICE
            // site's alternative value, G2) "in every element": the check would be printed after the element loop
            List.filter (fun v -> needsSelection v && v.writtenValueCheck.IsNone) |>
            List.map (fun v ->
                // the deepest node of the element's own tree on the way to the changed one (a reference site, or the
                // node itself); a reference under a SEQUENCE OF never takes a selection (uniqueReferenceSites)
                let target = v.nodeId :: v.contextNodes |> List.filter underElement |> List.sortByDescending (fun id -> id.ToScopeNodeList.Length) |> List.tryHead
                let guards =
                    match target with
                    | Some id -> selectionGuards lm elemPathI o.childType (id.ToScopeNodeList |> List.skip elemPrefix.Length)
                    | None    -> []
                let sSet = lm.atc.constraintViolationEveryElement sIdx sCount guards v.setInvalid
                nested {v with setInvalid = sSet; nonEmptySeqOfs = t.id::v.nonEmptySeqOfs; everyElement = true
                               what = (match v.what.EndsWith ", in every element that selects it" with
                                       | true  -> v.what
                                       | false -> v.what + ", in every element that selects it")
                               localVariables = SequenceOfIndex (path.SequenceOfLevel + 1, None) :: v.localVariables})
        own @ elems @ everyElement
    | Sequence sq ->
        let asn1Children = sq.children |> List.choose (fun c -> match c with Asn1Child c -> Some c | AcnChild _ -> None)
        let childPath (ch:Asn1Child) = lm.lg.getSeqChild path (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
        let children =
            asn1Children |>
            List.collect (fun ch ->
                match ch.Optionality with
                | Some Asn1AcnAst.AlwaysAbsent -> []
                | Some Asn1AcnAst.AlwaysPresent
                | Some (Asn1AcnAst.Optional _) ->
                    // a violation inside an OPTIONAL child needs a start value where the child is present
                    constraintViolations r lm relax unique (childPath ch) ch.Type |> List.map (fun v -> {v with presentChildren = ch.Type.id :: v.presentChildren})
                | None -> constraintViolations r lm relax unique (childPath ch) ch.Type)
        let presence = withComponentsViolations r lm relax path t asn1Children (sq.baseInfo.cons |> List.collect withComponents)
        children @ presence
    | Choice ch ->
        // the selector set to <X>_NONE: only where the language can represent it (as step 02's invalidValueNodes)
        let selector =
            match lm.lg.atcEmitsInvalidValueTests, ownErrCode t with
            | true, Some e ->
                let sSet = sprintf "%s%skind = 0; /* <X>_NONE */" (path.joined lm.lg) (lm.lg.getAccess path)
                [{mk t.id sSet e "selector <X>_NONE" with encoding = InvalidSelector OwnTree}]
            | true, None
            | false, _ -> []
        let alternatives =
            ch.children |>
            List.collect (fun c ->
                match c.Optionality with
                | Some Asn1AcnAst.ChoiceAlwaysAbsent -> []
                | Some Asn1AcnAst.ChoiceAlwaysPresent
                | None ->
                    constraintViolations r lm relax unique (lm.lg.getChChild path (lm.lg.getAsn1ChChildBackendName c) c.chType.isIA5String) c.chType |>
                    List.map (fun v -> {v with inAlternative = true}))
        selector @ alternatives
    | ReferenceType ref ->
        let referenced =
            match tryFindTypeAssignment r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value with
            | None    -> []
            | Some ts ->
                // inside a reference the test values are keyed by the referenced type's node ids, which two
                // reference sites of the same type share: a violation that needs a selection (CHOICE alternative,
                // OPTIONAL child, SEQUENCE OF element) is sure to hold at this site only when it is the type's one
                // site in the tested value (coverage step 12f)
                let needsSelection (v:ConstraintViolation) = v.inAlternative || not v.presentChildren.IsEmpty || not v.nonEmptySeqOfs.IsEmpty
                // Issue 184: a value of the referenced INTEGER outside its constraints must also be a value of the
                // site's typedef, which can be narrower (Ada: B ::= INTEGER (0..10, ...), the typedef of B (MIN..5) is
                // range 0 .. 5 and -1 is a compile error, "Constraint_Error will be raised at run time")
                let siteHolds (v:ConstraintViolation) =
                    // the referenced type may be an alias (AL ::= B10E): its INTEGER is at the end of the chain
                    match ts.Type.ActualType.Kind, ref.resolvedType.ActualType.Kind with
                    | Integer bo, Integer so when v.nodeId = ts.Type.id ->
                        intViolatingValues r lm bo.baseInfo [] bo.baseInfo.cons |>
                        List.filter (representableInt r lm so.baseInfo) |>
                        List.exists (fun x -> lm.init.initInteger (lm.lg.getValue path) (lm.lg.intValueToString x bo.baseInfo.intClass) false "" "" = v.setInvalid)
                    | _ -> true
                let candidates =
                    constraintViolations r lm relax unique path ts.Type |>
                    List.filter (fun v -> unique.Contains (ref.baseInfo.modName.Value, ref.baseInfo.tasName.Value) || not (needsSelection v)) |>
                    List.filter siteHolds |>
                    List.indexed
                // the first one covers the parent's check of the call (one that needs no selection if there is one, as
                // before 12f); every invalid discriminant too (step 12d): the parent often encodes the referenced type
                // inline, with a default arm of its own
                let callCheck (v:ConstraintViolation) =
                    match v.encoding with
                    | CheckedOnly | InvalidEnumItem _ -> true
                    | InvalidSelector _               -> false
                let firstOf (placement:ViolationPlacement) =
                    let placed = candidates |> List.filter (fun (_, v) -> v.placement = placement)
                    placed |> List.tryFind (fun (_, v) -> callCheck v && not (needsSelection v)) |>
                    Option.orElse (placed |> List.tryFind (fun (_, v) -> callCheck v))
                // coverage cycle 15n: master's choice among master's violations; a violation placed after all other
                // tests is chosen on its own, in addition (it never replaces the site's existing test)
                let first = firstOf InOrder
                let firstAfterAll = firstOf AfterAllTests
                let discriminants =
                    candidates |>
                    List.filter (fun (i, v) ->
                        match v.encoding, first with
                        | CheckedOnly, _                                       -> false
                        | (InvalidEnumItem _ | InvalidSelector _), Some (j, _) -> i <> j
                        | (InvalidEnumItem _ | InvalidSelector _), None        -> true)
                // the site's constraints may reach into references of the referenced type (WITH COMPONENTS of a
                // component): those reference sites are merged types with ids of their own as well
                let rec rebaseNestedSites i (v:ConstraintViolation) =
                    match List.tryItem i v.contextNodes with
                    | None     -> v
                    | Some ctx ->
                        let v =
                            match tryFindNode ctx ref.resolvedType |> Option.map (fun n -> n.Kind) with
                            | Some (ReferenceType rf) ->
                                match tryFindTypeAssignment r rf.baseInfo.modName.Value rf.baseInfo.tasName.Value with
                                | Some ts2 -> rebaseIds ts2.Type.id rf.resolvedType.id v
                                | None     -> v
                            | Some _ | None -> v
                        rebaseNestedSites (i + 1) v
                (Option.toList first) @ discriminants @ (Option.toList firstAfterAll) |>
                List.map (snd >> nested >> rebaseIds ts.Type.id ref.resolvedType.id >> rebaseNestedSites 0) |>
                List.map (fun v ->
                    // cycle 15p: a context node that is, after the rebase, the referenced type assignment's root stands
                    // for this site's value (an alias type assignment, Alias ::= Inner, prepended its own root as "the
                    // site"): no test value has a key for it. Such nodes can only lead the context nodes (an alias of
                    // an alias prepends one per level, all rebased onto this site), which this site now precedes. Not
                    // when the site has node ids of its own (12d, a constrained alias below it): the root is then
                    // rebased onto the site node itself, which must be a key as in master (a SEQUENCE OF element's is
                    // not: its violation stays a 15h guarded test).
                    let roots =
                        match ref.resolvedType.id = t.id with
                        | true  -> []
                        | false -> v.contextNodes |> List.filter (fun c -> c = ref.resolvedType.id)
                    match List.truncate roots.Length v.contextNodes = roots with
                    | true  -> ()
                    | false -> raise (BugErrorException (sprintf "constraintViolations: site root %s does not lead the context nodes of '%s'" ref.resolvedType.id.AsString v.what))
                    // cycle 15p stop-rule cut (final review R3-2): a site with ids of its own is never a site root
                    let v = {v with siteRoots = (roots @ v.siteRoots) |> List.filter (fun x -> x <> t.id)}
                    // the referenced type's own value is the reference site's value (the test values key a
                    // primitive reference by the site only)
                    match v.nodeId = ref.resolvedType.id with
                    | true  -> {v with nodeId = t.id}
                    | false -> {v with contextNodes = t.id :: v.contextNodes})
        // A SIZE at the site (ByteFlags ::= BitFlags (SIZE(8))) keeps the typedef of the referenced type, so when
        // that typedef has a length field the site's check is a real one (q/issues.md Issue 46): the sizes next to
        // the site's range that the referenced type still accepts (else its own check fails first).
        let siteSizeViolations (e:ErrorCode) (minSize:BigInteger) (maxSize:BigInteger) (isPure:bool) =
            match isPure, referencedSizeRange r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value, tryFindTypeAssignment r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value with
            | true, Some (refMin, refMax, false), Some ts ->
                // cycle i365 r2: no size the referenced validator (called first) surely rejects (a SIZE union can have a
                // gap inside [refMin, refMax])
                [minSize - 1I; maxSize + 1I] |> List.filter (fun n -> refMin <= n && n <= refMax && sizeNotSurelyRejected ts.Type n) |>
                // cycle i365: the grown size with its content (the referenced validator runs first and may read it)
                List.choose (fun n -> {mk t.id (lm.init.initVarSizeSequenceOf (path.joined lm.lg) (lm.lg.getAccess path) n []) e (sprintf "size %A, outside %A..%A" n minSize maxSize) with grows = n > maxSize} |> withGrownContent r lm path t n)
            | true, Some (_, _, true), _
            | true, None, _
            | true, Some (_, _, false), None
            | false, _, _ -> []
        let siteCons =
            match ownErrCode t, ref.resolvedType.Kind with
            | Some e, Integer o ->
                let siteIntCons = ref.baseInfo.refCons |> List.choose (fun c -> match c with Asn1AcnAst.IntegerTypeConstraint z -> Some z | _ -> None)
                intViolatingValues r lm o.baseInfo o.baseInfo.cons siteIntCons |>
                List.map (fun v ->
                    let sv = lm.lg.intValueToString v o.baseInfo.intClass
                    mk t.id (lm.init.initInteger (lm.lg.getValue path) sv false "" "") e (sprintf "%s, outside %s" sv (siteIntCons |> List.map (fun c -> c.ASN1) |> Seq.StrJoin "")))
            | Some e, Sequence sq ->
                let asn1Children = sq.children |> List.choose (fun c -> match c with Asn1Child c -> Some c | AcnChild _ -> None)
                let ncs = ref.baseInfo.refCons |> List.choose (fun c -> match c with Asn1AcnAst.SeqConstraint z -> Some z | _ -> None) |> List.collect withComponents
                withComponentsViolations r lm relax path t asn1Children ncs
            | Some e, OctetString o ->
                siteSizeViolations e o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (ref.baseInfo.refCons |> List.forall (fun c -> match c with Asn1AcnAst.OctetStringConstraint z -> pureSize z | _ -> false))
            | Some e, BitString o ->
                siteSizeViolations e o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (ref.baseInfo.refCons |> List.forall (fun c -> match c with Asn1AcnAst.BitStringConstraint z -> pureSize z | _ -> false))
            | Some e, SequenceOf o ->
                siteSizeViolations e o.baseInfo.minSize.uper o.baseInfo.maxSize.uper (ref.baseInfo.refCons |> List.forall (fun c -> match c with Asn1AcnAst.SequenceOfConstraint z -> pureSeqOfSize z | _ -> false))
            | _ -> []
        referenced @ siteCons @ siteConstraintViolations r lm path t ref
    | IA5String o ->
        // only SIZE and FROM constraints (a NumericString without FROM is not checked for its digits)
        let sStr = lm.lg.getValue path
        let minSize, maxSize = o.baseInfo.minSize.uper, o.baseInfo.maxSize.uper
        // coverage step 14q: a string one character longer than its maximum size, whatever the constraints are: the
        // characters 1 .. max + 1 set to a permitted one. Only where the typedef holds it with a size the validator can
        // read (Ada: getStringSize stops at the end of the String; a C char array without its NUL has no length)
        let tooLong =
            match ownErrCode t, lm.lg.typedefConstraintModel with
            | Some e, TypedefsEnforceRanges ->
                let permitted = o.baseInfo.uperCharSet |> Set.ofArray
                match [32 .. 126] @ [1 .. 31] @ [127] |> List.tryFind (fun c -> permitted.Contains (char c)) with
                | Some c -> [mk t.id (lm.atc.constraintViolationStringFill sStr (maxSize + 1I) (BigInteger c)) e (sprintf "size %A, outside %A..%A" (maxSize + 1I) minSize maxSize)]
                | None   -> []
            | Some _, TypedefsAreBaseTypes
            | None, _ -> []
        // coverage cycle 15n: all characters of the C char[max + 1] array set, no NUL: a value without a length, which the
        // validator and the checked encoders must reject without reading past the array (after all other tests)
        let unterminated =
            match ownErrCode t, lm.lg.atcEmitsUnterminatedStringTests with
            | Some e, true ->
                // the fill writes max + 1 characters: never more than the typedef's array holds
                let typedefMax = typedefStringMaxSize r t
                if typedefMax |> Option.exists (fun m -> maxSize > m) then
                    raise (BugErrorException (sprintf "constraintViolations: string size %A above its typedef's %A" maxSize typedefMax))
                let permitted = o.baseInfo.uperCharSet |> Set.ofArray
                match [32 .. 126] @ [1 .. 31] @ [127] |> List.tryFind (fun c -> permitted.Contains (char c)) with
                | Some c ->
                    [{mk t.id (lm.atc.constraintViolationStringFill sStr (maxSize + 1I) (BigInteger c)) e (sprintf "all %A characters set, no NUL (size %A, outside %A..%A)" (maxSize + 1I) (maxSize + 1I) minSize maxSize)
                        with grows = true; placement = AfterAllTests}]
                | None   -> []
            | Some _, false
            | None, _ -> []
        match ownErrCode t, o.baseInfo.cons |> List.forall sizeOrAlphabet with
        | None, _ -> []
        | Some _, false -> tooLong @ unterminated
        | Some e, true ->
            // the string ends one character before its minimum size (the characters before it stay valid)
            let tooShort =
                match minSize >= 1I with
                | true  -> [mk t.id (lm.atc.constraintViolationStringChar sStr (minSize - 1I) 0I) e (sprintf "size %A, outside %A..%A" (minSize - 1I) minSize maxSize)]
                | false -> []
            // the first character is outside the permitted alphabet (an empty start value gets one character)
            let badChar =
                let permitted = o.baseInfo.uperCharSet |> Set.ofArray
                [32 .. 126] @ [1 .. 31] @ [127] |> List.tryFind (fun c -> not (permitted.Contains (char c)))
            let outsideAlphabet =
                match (if o.baseInfo.cons |> List.exists hasAlphabet then badChar else None), maxSize >= 1I with
                | Some c, true -> [mk t.id (lm.atc.constraintViolationStringChar sStr 0I (BigInteger c)) e (sprintf "character code %d, outside the alphabet" c)]
                | Some _, false
                | None, _      -> []
            // coverage cycle g100-3a (F): the same change with the highest printable character outside the alphabet.
            // The lowest one (badChar) fails only the lower bounds of the alphabet's ranges, the highest one their upper
            // bounds (C `str[i] <= 'z'`). Printable characters only; none when it is badChar (one printable character
            // outside the alphabet) or when every printable character is permitted (badChar is then 1..31 / 127).
            // Appended last, in a group of its own (AfterCycle15y): master's violations keep their order.
            let outsideAlphabetTop =
                let permitted = o.baseInfo.uperCharSet |> Set.ofArray
                let topBadChar = [126 .. -1 .. 32] |> List.tryFind (fun c -> not (permitted.Contains (char c)))
                match lm.lg.atcEmitsTopCharAlphabetTests, (if o.baseInfo.cons |> List.exists hasAlphabet then topBadChar else None), maxSize >= 1I with
                | true, Some c, true when Some c <> badChar ->
                    [{mk t.id (lm.atc.constraintViolationStringChar sStr 0I (BigInteger c)) e (sprintf "character code %d, the highest printable one outside the alphabet" c)
                        with placement = AfterCycle15y}]
                | true, Some _, true
                | true, Some _, false
                | true, None, _
                | false, _, _ -> []
            tooShort @ outsideAlphabet @ tooLong @ unterminated @ outsideAlphabetTop
    | Enumerated o ->
        match ownErrCode t with
        | None   -> []
        | Some e ->
            let values = o.baseInfo.items |> List.map (fun it -> it.definitionValue) |> Set.ofList
            let valid = o.baseInfo.validItems |> List.map (fun it -> it.Name.Value) |> Set.ofList
            let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
            let itemName (it:Asn1AcnAst.NamedItem) =
                lm.lg.qualifyNameWithModule tk.programUnit (ToC "MainProgram") (lm.lg.getNamedItemBackendName (Some o.definitionOrRef) it)
            let excluded = o.baseInfo.items |> List.filter (fun it -> not (valid.Contains it.Name.Value)) |> List.map (fun it -> itemName it, sprintf "%s, excluded by a constraint" it.Name.Value)
            // a value that is no item: only where the typedef can hold it (C: an int)
            let nonItem =
                match lm.lg.typedefConstraintModel with
                | TypedefsAreBaseTypes  ->
                    let v = Seq.initInfinite BigInteger |> Seq.find (fun v -> not (values.Contains v))
                    [v.ToString(), sprintf "%A: not an item value" v]
                | TypedefsEnforceRanges -> []
            let set (sValue, what) = mk t.id (lm.init.initEnumerated (lm.lg.getValue path) sValue "" false "") e what
            (nonItem |> List.map (fun x -> {set x with encoding = InvalidEnumItem OwnTree})) @ (excluded |> List.map set)
    // coverage step 14p: an OBJECT IDENTIFIER of one arc (a RELATIVE-OID of none) fails the basic validity check
    | ObjectIdentifier o ->
        match ownErrCode t with
        | None   -> []
        | Some e ->
            let n, what = if o.baseInfo.relativeObjectId then 0I, "no arc, a RELATIVE-OID needs one" else 1I, "one arc, an OBJECT IDENTIFIER needs two"
            [mk t.id (lm.init.initVarSizeSequenceOf (path.joined lm.lg) (lm.lg.getAccess path) n []) e what]
    | NullType _ | Boolean _ | TimeType _ -> []

/// Cycle 15p (15m T2): violations of a reference site's own constraints (Small ::= Positive (0..1000), Short ::= Str
/// (SIZE(1..16)), Arr ::= NumArr (SIZE(1..10)) (WITH COMPONENT ..), NV ::= DataValue (WITH COMPONENTS ..)) by a value that
/// the referenced type assignment accepts: the merged validator calls the referenced one first (12d), which accepts it,
/// then the site's own check fails with the site's error code. Every arm emits only on a verdict decided at generation
/// time by the constraint evaluators that follow the generated validators (Asn1Fold; three-valued for SEQUENCE OF /
/// CHOICE: undecided -> no test), and the compound / string arms only where the site shares the referenced storage
/// (typedefShared). Placed after every other test (AfterEverything) and never lifted to an enclosing reference site.
and private siteConstraintViolations (r:DAst.AstRoot) (lm:LanguageMacros) (path:AccessPath) (t:Asn1Type) (ref:ReferenceType) : ConstraintViolation list =
    match ownErrCode t, tryFindTypeAssignment r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value with
    | None, _
    | Some _, None -> []
    | Some _, Some ts when not (siteCheckListsAgree r ts ref) -> []
    | Some e, Some ts ->
        // cycle 15p round 3 (L2): the checks the site's validator makes after the referenced validator, in its order
        // (DastValidate2.siteCheckList: the discarded root of the referenced type's extension additions, then the site's
        // constraints, one error code). A value is a test of check k only when the referenced constraints accept it,
        // check k is the only check to reject it (so it is the first, and the only one: the targeted one).
        let checks =
            match acnKindOf ts.Type.ActualType, acnKindOf ref.resolvedType.ActualType with
            | Some refActual, Some mergedActual -> DastValidate2.siteCheckList refActual mergedActual ref.baseInfo.refCons
            | Some _, None | None, Some _ | None, None -> []
        let nChecks = checks.Length
        let siteChecks = siteConstraintsOf checks
        let mk sSet (what:string) =
            {nodeId = t.id; contextNodes = []; presentChildren = []; nonEmptySeqOfs = []; everyElement = false; inAlternative = false; setInvalid = sSet; errCode = e
             errCodeModule = ToC t.id.ModName; what = what; encoding = CheckedOnly; localVariables = []; grows = false
             placement = AfterEverything; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth}
        let checkText (k:int) = sprintf "rejected by check %d of %d of the site constraints" k nChecks
        let or3 (a:bool option) (b:bool option) =
            match a, b with
            | Some true, (Some _ | None) | (Some false | None), Some true   -> Some true
            | Some false, Some false                                        -> Some false
            | Some false, None | None, Some false | None, None              -> None
        let and3 (a:bool option) (b:bool option) =
            match a, b with
            | Some false, (Some _ | None) | (Some true | None), Some false  -> Some false
            | Some true, Some true                                          -> Some true
            | Some true, None | None, Some true | None, None                -> None
        let not3 (a:bool option) = Option.map not a
        /// the check (1-based) that rejects when it is the only one to reject and every other check accepts (decided
        /// verdicts only): then it is the first to reject, and forcing it to accept makes the value valid (the
        /// per-test proof of the cycle's oracle)
        let firstRejecting (verdicts:bool option list) : int option =
            match verdicts |> List.forall Option.isSome, verdicts |> List.indexed |> List.filter (fun (_, v) -> v = Some false) with
            | true, [ (i, _) ]          -> Some (i + 1)
            | true, ([] | _ :: _ :: _)  -> None
            | false, _                  -> None
        let shared = lazy (typedefShared r lm t ts.Type)
        match ref.resolvedType.ActualType.Kind, ts.Type.ActualType.Kind with
        | Integer o, Integer bo ->
            // the values next to every check's endpoints that the referenced type assignment's constraints accept and
            // whose first rejecting check is the one they were made from (master's arm compares with the merged
            // constraints, which hold the site's: its values are left out)
            let siteIntCons = (siteConstraintsOf ref.baseInfo.refCons).ints
            let master = intViolatingValues r lm o.baseInfo o.baseInfo.cons siteIntCons |> Set.ofList
            match Asn1Fold.unsignedWithNegativeLiteral o.baseInfo.isUnsigned (bo.baseInfo.cons @ siteChecks.ints) with
            | true  -> []      // Issue 263: the validator and the evaluator disagree
            | false ->
                siteChecks.ints |>
                List.mapi (fun i c -> i + 1, c) |>
                List.collect (fun (k, c) ->
                    rangeEndpoints c |> List.collect (fun v -> [v - 1I; v + 1I]) |> List.distinct |> List.sort |>
                    List.filter (fun v ->
                        representableInt r lm o.baseInfo v && Asn1Fold.isValidValueRanged bo.baseInfo.cons v && not (master.Contains v) &&
                        firstRejecting (siteChecks.ints |> List.map (fun x -> Some (Asn1Fold.isValidValueRanged [x] v))) = Some k) |>
                    List.map (fun v -> k, v)) |>
                List.distinctBy snd |>
                List.map (fun (k, v) ->
                    let sv = lm.lg.intValueToString v o.baseInfo.intClass
                    mk (lm.init.initInteger (lm.lg.getValue path) sv false "" "") (sprintf "value %s, %s" (v.ToString()) (checkText k)))
        | IA5String o, IA5String bo when shared.Value ->
            // n characters equal to one the site permits, n a size next to a check's SIZE endpoints that the referenced
            // constraints accept and that check is the only one to reject, n within the referenced type assignment's
            // capacity (the site shares its array; a narrowed alias gives a smaller capacity than the array's)
            let capacity = typedefStringMaxSize r ts.Type |> Option.defaultValue bo.baseInfo.maxSize.uper
            let charsOf (lit:string) =
                match lm.lg.validatorStringLiteralNul, lit.IndexOf '\000' with
                | UpToFirstNul, i when i >= 0       -> lit.Substring (0, i)
                | UpToFirstNul, _ | WholeLiteral, _ -> lit
            let holds (maxChars:BigInteger) (n:BigInteger) (ch:char) (c:Asn1AcnAst.IA5StringConstraint) =
                Asn1Fold.evalStringConOf charsOf maxChars n (fun pred -> n = 0I || pred ch)
                    (fun lit -> let l = charsOf lit in BigInteger l.Length = n && l |> Seq.forall (fun x -> x = ch)) c
            let permitted = o.baseInfo.uperCharSet |> Set.ofArray
            match [32 .. 126] |> List.tryFind (fun c -> permitted.Contains (char c)) with
            | None   -> []
            | Some c ->
                let sStr = lm.lg.getValue path
                siteChecks.strs |>
                List.mapi (fun i x -> i + 1, x) |>
                List.collect (fun (k, x) ->
                    Asn1Fold.stringConSizes x |> List.distinct |> List.sort |>
                    List.filter (fun n ->
                        n >= 0I && n <= capacity &&
                        bo.baseInfo.cons |> List.forall (holds bo.baseInfo.maxSize.uper n (char c)) &&
                        firstRejecting (siteChecks.strs |> List.map (fun y -> Some (holds o.baseInfo.maxSize.uper n (char c) y))) = Some k) |>
                    List.map (fun n -> k, n)) |>
                List.distinctBy snd |>
                List.map (fun (k, n) ->
                    // no fill for size 0 (C: memset of 0 bytes is a -Werror build failure); the NUL after the n
                    // characters (n <= capacity: inside the array, C char[capacity + 1], Ada String (1 .. capacity + 1))
                    let fill = match n > 0I with | true -> lm.atc.constraintViolationStringFill sStr n (BigInteger c) + "\n" | false -> ""
                    {mk (fill + lm.atc.constraintViolationStringChar sStr n 0I) (sprintf "size %s, %s" (n.ToString()) (checkText k)) with
                        grows = n > o.baseInfo.maxSize.uper})
        | SequenceOf _, SequenceOf bso when shared.Value ->
            // a fully written value of n elements, all 0 (Codex r2: an automatic value of the referenced type can violate
            // the site's WITH COMPONENT too, or the referenced constraints themselves): only where the referenced type
            // assignment is itself the SEQUENCE OF, of an INTEGER whose constraints accept 0, n a size next to a check's
            // SIZE endpoints that the referenced constraints accept and that check is the only one to reject, for every
            // other content-dependent check decided on the zeros
            match ts.Type.Kind, bso.childType.ActualType.Kind with
            | SequenceOf _, Integer ei when Asn1Fold.isValidValueRanged ei.baseInfo.cons 0I && representableInt r lm ei.baseInfo 0I ->
                let rec verdict (n:BigInteger) (c:Asn1AcnAst.SequenceOfConstraint) : bool option =
                    match c with
                    | Asn1AcnAst.SeqOfSizeUnionConstraint (_, a, b, _)
                    | Asn1AcnAst.SeqOfSizeRootConstraint2 (_, a, b)         -> or3 (verdict n a) (verdict n b)
                    | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, a, b)  -> and3 (verdict n a) (verdict n b)
                    | Asn1AcnAst.SeqOfSizeAllExceptConstraint (_, a)        -> not3 (verdict n a)
                    | Asn1AcnAst.SeqOfSizeExceptConstraint (_, a, b)        -> and3 (verdict n a) (not3 (verdict n b))
                    | Asn1AcnAst.SeqOfSizeRootConstraint (_, a)             -> verdict n a
                    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _           -> None
                    | Asn1AcnAst.SeqOfSeqWithComponentConstraint (_, inner, _) ->
                        // every element is 0
                        match n = 0I, inner with
                        | true, _                                           -> Some true
                        | false, Asn1AcnAst.IntegerTypeConstraint ic        -> Some (Asn1Fold.isValidValueRanged [ic] 0I)
                        | false, (Asn1AcnAst.IA5StringConstraint _ | Asn1AcnAst.RealTypeConstraint _ | Asn1AcnAst.OctetStringConstraint _ | Asn1AcnAst.BitStringConstraint _ | Asn1AcnAst.BoolConstraint _ | Asn1AcnAst.EnumConstraint _ | Asn1AcnAst.ObjectIdConstraint _ | Asn1AcnAst.SequenceOfConstraint _ | Asn1AcnAst.SeqConstraint _ | Asn1AcnAst.ChoiceConstraint _ | Asn1AcnAst.NullConstraint | Asn1AcnAst.TimeConstraint _) -> None
                    | Asn1AcnAst.SeqOfSizeConstraint (_, pc)                -> Some (n >= 0I && n <= BigInteger UInt32.MaxValue && Asn1Fold.isValidValueRanged [pc] (uint32 n))
                let rec sizeEndpoints (c:Asn1AcnAst.SequenceOfConstraint) : BigInteger list =
                    match c with
                    | Asn1AcnAst.SeqOfSizeUnionConstraint (_, a, b, _) | Asn1AcnAst.SeqOfSizeRootConstraint2 (_, a, b)
                    | Asn1AcnAst.SeqOfSizeIntersectionConstraint (_, a, b) | Asn1AcnAst.SeqOfSizeExceptConstraint (_, a, b) -> sizeEndpoints a @ sizeEndpoints b
                    | Asn1AcnAst.SeqOfSizeAllExceptConstraint (_, a) | Asn1AcnAst.SeqOfSizeRootConstraint (_, a) -> sizeEndpoints a
                    | Asn1AcnAst.SeqOfSizeSingleValueConstraint _ | Asn1AcnAst.SeqOfSeqWithComponentConstraint _ -> []
                    | Asn1AcnAst.SeqOfSizeConstraint (_, pc) -> rangeEndpoints pc |> List.map (fun (x:uint32) -> BigInteger x)
                let sIdx = sprintf "i%d" (path.SequenceOfLevel + 1)
                let elemPath = lm.lg.getArrayItem path sIdx bso.childType.isIA5String
                siteChecks.seqOfs |>
                List.mapi (fun i x -> i + 1, x) |>
                List.collect (fun (k, x) ->
                    sizeEndpoints x |> List.collect (fun v -> [v - 1I; v + 1I]) |> List.distinct |> List.sort |>
                    List.filter (fun n ->
                        n >= 0I && n <= bso.baseInfo.maxSize.uper && bso.baseInfo.minSize.uper <> bso.baseInfo.maxSize.uper &&
                        bso.baseInfo.cons |> List.forall (fun y -> verdict n y = Some true) &&
                        firstRejecting (siteChecks.seqOfs |> List.map (verdict n)) = Some k) |>
                    List.map (fun n -> k, n)) |>
                List.distinctBy snd |>
                List.map (fun (k, n) ->
                    let zero = lm.init.initInteger (lm.lg.getValue elemPath) (lm.lg.intValueToString 0I ei.baseInfo.intClass) false "" ""
                    let sSet =
                        lm.init.initVarSizeSequenceOf (path.joined lm.lg) (lm.lg.getAccess path) n [] + "\n" +
                        lm.atc.constraintViolationEveryElement sIdx (n.ToString()) [] zero
                    {mk sSet (sprintf "%s elements, all 0, %s" (n.ToString()) (checkText k)) with
                        localVariables = [SequenceOfIndex (path.SequenceOfLevel + 1, None)]})
            | (SequenceOf _ | ReferenceType _ | Sequence _ | Choice _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _), (SequenceOf _ | ReferenceType _ | Sequence _ | Choice _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _) -> []
        | Choice _, Choice _ when shared.Value ->
            // an automatic test value of the referenced type assignment that selects an alternative whose first rejecting
            // check of the site is decided whatever its content (DastValidate2.choiceConstraint2ValidationCodeBlock:
            // x ABSENT = kind <> x, x PRESENT = kind = x, an inner constraint only on the selected alternative = undecided,
            // unlisted alternatives unchecked, union = or, intersection = and, EXCEPT = and not, a single value =
            // undecided). The written value is an automatic value: the test checks at run time that the referenced
            // validator accepts it (else skipped)
            match ts.Type.Kind with
            | Choice bch ->
                let rec verdict (a:string) (c:Asn1AcnAst.ChoiceConstraint) : bool option =
                    match c with
                    | Asn1AcnAst.SeqOrChUnionConstraint (_, x, y, _)
                    | Asn1AcnAst.SeqOrChRootConstraint2 (_, x, y)           -> or3 (verdict a x) (verdict a y)
                    | Asn1AcnAst.SeqOrChIntersectionConstraint (_, x, y)    -> and3 (verdict a x) (verdict a y)
                    | Asn1AcnAst.SeqOrChAllExceptConstraint (_, x)          -> not3 (verdict a x)
                    | Asn1AcnAst.SeqOrChExceptConstraint (_, x, y)          -> and3 (verdict a x) (not3 (verdict a y))
                    | Asn1AcnAst.SeqOrChRootConstraint (_, x)               -> verdict a x
                    | Asn1AcnAst.SeqOrChSingleValueConstraint _             -> None
                    | Asn1AcnAst.SeqOrChWithComponentsConstraint (_, ncs)   ->
                        ncs |> List.fold (fun acc nc ->
                            let mark =
                                match nc.Mark with
                                | Asn1Ast.MarkAbsent                        -> Some (nc.Name.Value <> a)
                                | Asn1Ast.MarkPresent                       -> Some (nc.Name.Value = a)
                                | Asn1Ast.NoMark | Asn1Ast.MarkOptional     -> Some true
                            let inner =
                                match nc.Constraint, nc.Name.Value = a with
                                | Some _, true                              -> None
                                | Some _, false | None, _                   -> Some true
                            and3 acc (and3 mark inner)) (Some true)
                let refValidator = ts.Type.isValidFunction |> Option.bind (fun f -> f.funcName)
                let refUnit = (lm.lg.getTypeDefinition ts.Type.FT_TypeDefinition).programUnit
                bch.children |>
                List.choose (fun c ->
                    match firstRejecting (siteChecks.choices |> List.map (verdict c.Name.Value)), refValidator with
                    | Some k, Some sRefValidator ->
                        ts.Type.initFunction.automaticTestCases |> List.tryFind (fun atc -> atc.testCaseTypeIDsMap.ContainsKey c.chType.id) |>
                        Option.map (fun atc ->
                            let iv = atc.initTestCaseFunc {CodegenScope.modName = ToC "MainProgram"; accessPath = path}
                            {mk iv.funcBody (sprintf "a value of %s with %s selected, %s" ts.Name.Value c.Name.Value (checkText k)) with
                                localVariables = iv.localVariables
                                writtenValueCheck = Some {WrittenValueCheck.sModName = refUnit; sIsValidFunc = sRefValidator; path = path}})
                    | Some _, None | None, (Some _ | None) -> None)
            | ReferenceType _ | Sequence _ | SequenceOf _ | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
            | Enumerated _ | ObjectIdentifier _ | TimeType _ -> []
        // REAL, OCTET / BIT STRING, ENUMERATED, OBJECT IDENTIFIER, SEQUENCE sites: master's arms only (siteCons); a string /
        // SEQUENCE OF / CHOICE site whose storage is not shared or whose referenced kind differs: none
        | (IA5String _ | SequenceOf _ | Choice _ | Integer _ | Real _ | OctetString _ | BitString _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | NullType _ | Boolean _ | TimeType _ | ReferenceType _), (IA5String _ | SequenceOf _ | Choice _ | Integer _ | Real _ | OctetString _ | BitString _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | NullType _ | Boolean _ | TimeType _ | ReferenceType _) -> []

/// WITH COMPONENTS of a SEQUENCE (they fail the SEQUENCE's own check): a child marked PRESENT is made absent; an
/// INTEGER child gets the values next to the named constraint's endpoints that its own type accepts.
and private withComponentsViolations (r:DAst.AstRoot) (lm:LanguageMacros) (relax:bool) (path:AccessPath) (t:Asn1Type) (asn1Children:Asn1Child list) (ncs:Asn1AcnAst.NamedConstraint list) =
    match ownErrCode t with
    | None   -> []
    | Some e ->
        let absentFlag = if lm.lg.usesBooleanPresenceBits then lm.lg.FalseLiteral else "0"
        ncs |>
        List.collect (fun nc ->
            match asn1Children |> List.tryFind (fun ch -> ch.Name.Value = nc.Name.Value) with
            | None    -> []
            | Some ch ->
                let chName = lm.lg.getAsn1ChildBackendName ch
                let presentChildren =
                    match ch.Optionality, relax with
                    | Some Asn1AcnAst.AlwaysPresent, true                                   -> []
                    | Some (Asn1AcnAst.AlwaysPresent | Asn1AcnAst.AlwaysAbsent | Asn1AcnAst.Optional _), _ -> [ch.Type.id]
                    | None, _                                                               -> []
                let absent =
                    match nc.Mark, ch.Optionality with
                    | Asn1Ast.MarkPresent, Some _ ->
                        [{ nodeId = t.id; contextNodes = []; presentChildren = presentChildren; nonEmptySeqOfs = []; everyElement = false; inAlternative = false
                           setInvalid = lm.init.initSequence_optionalChild (path.joined lm.lg) (lm.lg.getAccess path) chName absentFlag ""
                           errCode = e; errCodeModule = ToC t.id.ModName; what = sprintf "%s absent, WITH COMPONENTS requires it" ch.Name.Value; encoding = CheckedOnly; localVariables = []; grows = false; placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth }]
                    // coverage step 14p: a child marked ABSENT is made present with the first automatic test value of
                    // its type (valid, so the child's own checks pass and only the WITH COMPONENTS check fails)
                    | Asn1Ast.MarkAbsent, Some _ ->
                        match ch.Type.initFunction.automaticTestCases with
                        | []      -> []
                        | atc::_  ->
                            let presentFlag = if lm.lg.usesBooleanPresenceBits then lm.lg.TrueLiteral else "1"
                            let chPath = lm.lg.getSeqChild path chName ch.Type.isIA5String ch.Optionality.IsSome
                            let childValue = atc.initTestCaseFunc {CodegenScope.modName = ToC "MainProgram"; accessPath = chPath}
                            [{ nodeId = t.id; contextNodes = []; presentChildren = []; nonEmptySeqOfs = []; everyElement = false; inAlternative = false
                               setInvalid = lm.init.initSequence_optionalChild (path.joined lm.lg) (lm.lg.getAccess path) chName presentFlag childValue.funcBody
                               errCode = e; errCodeModule = ToC t.id.ModName; what = sprintf "%s present, WITH COMPONENTS requires it absent" ch.Name.Value; encoding = CheckedOnly; localVariables = childValue.localVariables; grows = false; placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth }]
                    | (Asn1Ast.MarkPresent | Asn1Ast.NoMark | Asn1Ast.MarkOptional | Asn1Ast.MarkAbsent), _ -> []
                let values =
                    match nc.Constraint, ch.Type.ActualType.Kind with
                    | Some (Asn1AcnAst.IntegerTypeConstraint ic), Integer o ->
                        let chPath = lm.lg.getSeqChild path chName ch.Type.isIA5String ch.Optionality.IsSome
                        intViolatingValues r lm o.baseInfo o.baseInfo.cons [ic] |>
                        List.map (fun v ->
                            let sv = lm.lg.intValueToString v o.baseInfo.intClass
                            { nodeId = t.id; contextNodes = []; presentChildren = presentChildren; nonEmptySeqOfs = []; everyElement = false; inAlternative = false
                              setInvalid = lm.init.initInteger (lm.lg.getValue chPath) sv false "" ""
                              errCode = e; errCodeModule = ToC t.id.ModName; what = sprintf "%s = %s, outside %s (WITH COMPONENTS)" ch.Name.Value sv ic.ASN1; encoding = CheckedOnly; localVariables = []; grows = false; placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth })
                    | Some (Asn1AcnAst.OctetStringConstraint (Asn1AcnAst.SizeConstraint (_, rc))), _
                    | Some (Asn1AcnAst.BitStringConstraint (Asn1AcnAst.SizeConstraint (_, rc))), _
                    | Some (Asn1AcnAst.SequenceOfConstraint (Asn1AcnAst.SeqOfSizeConstraint (_, rc))), _ ->
                        // coverage step 14p: a SIZE on a child, the sizes next to its endpoints that the child's typedef can
                        // hold (its own type assignment's range, a variable-size typedef)
                        let childSizeRange =
                            match ch.Type.Kind with
                            | ReferenceType ref -> referencedSizeRange r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value
                            | OctetString o     -> Some (o.baseInfo.minSize.uper, o.baseInfo.maxSize.uper, o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper)
                            | BitString o       -> Some (o.baseInfo.minSize.uper, o.baseInfo.maxSize.uper, o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper)
                            | SequenceOf o      -> Some (o.baseInfo.minSize.uper, o.baseInfo.maxSize.uper, o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper)
                            | _                 -> None
                        match childSizeRange with
                        | Some (tMin, tMax, false) ->
                            let chPath = lm.lg.getSeqChild path chName ch.Type.isIA5String ch.Optionality.IsSome
                            rangeEndpoints rc |> List.collect (fun v -> [BigInteger (v:uint32) - 1I; BigInteger v + 1I]) |> List.distinct |> List.sort |>
                            // cycle i365 r2: no size the child's own validator (checked before the WITH COMPONENTS)
                            // surely rejects
                            List.filter (fun n -> tMin <= n && n <= tMax && not (Asn1Fold.isValidValueRanged [rc] (uint32 n)) && sizeNotSurelyRejected ch.Type n) |>
                            // cycle i365: the grown size with its content (the SEQUENCE checks the child before its WITH
                            // COMPONENTS, and the child's validator may read it)
                            List.choose (fun n ->
                                { nodeId = t.id; contextNodes = []; presentChildren = presentChildren; nonEmptySeqOfs = []; everyElement = false; inAlternative = false
                                  setInvalid = lm.init.initVarSizeSequenceOf (chPath.joined lm.lg) (lm.lg.getAccess chPath) n []
                                  errCode = e; errCodeModule = ToC t.id.ModName; what = sprintf "%s size %A, outside %s (WITH COMPONENTS)" ch.Name.Value n (rc.ASN1); encoding = CheckedOnly; localVariables = []
                                  grows = rangeEndpoints rc |> List.forall (fun v -> n > BigInteger (v:uint32)); placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth } |>
                                withGrownContent r lm chPath ch.Type n)
                        | Some (_, _, true)
                        | None -> []
                    | _ -> []
                absent @ values)

/// SiteRootsHeld (cycle 15p, the appended tests only): a context node that stands for a site's value (siteRoots) counts
/// as held; master's tests and the guarded ones use MapKeysOnly.
type SiteRootFit =
    | MapKeysOnly
    | SiteRootsHeld

/// Whether an automatic test value of type t holds the nodes a violation needs (in its test map). relax (coverage cycle
/// 15h, A2, the 15c P3 relaxation; guarded violation tests only): the element node of a SEQUENCE OF that the value
/// makes non-empty counts as held (the elements' maps are merged under the referenced type's ids, the element site's
/// id is never in the map; element 0 is the one changed).
let private violationFitsBy (roots:SiteRootFit) (relax:bool) (t:Asn1Type) (v:ConstraintViolation) (atc:AutomaticTestCase) =
    let m = atc.testCaseTypeIDsMap
    let elementOfNonEmpty (id:ReferenceToType) =
        relax && v.nonEmptySeqOfs |> List.exists (fun so -> id.ToScopeNodeList = so.ToScopeNodeList @ [SQF])
    let siteRoot (id:ReferenceToType) =
        match roots with
        | MapKeysOnly   -> false
        // cycle 15p stop-rule cut (final review R3-2): never a node of the tested type's own tree (a site of the
        // tested type must be a key, as in master)
        | SiteRootsHeld ->
            let own = t.id.ToScopeNodeList
            let nodes = id.ToScopeNodeList
            List.contains id v.siteRoots && not (nodes.Length >= own.Length && List.take own.Length nodes = own)
    (v.nodeId::v.contextNodes |> List.forall (fun id -> id = t.id || m.ContainsKey id || elementOfNonEmpty id || siteRoot id)) &&
    (v.presentChildren |> List.forall (fun chId ->
        // a present child is in the map with its own value (or TcvComponentPresent)
        match m.TryFind chId with
        | Some TcvComponentAbsent -> false
        | Some _                  -> true
        | None                    -> false)) &&
    (v.nonEmptySeqOfs |> List.forall (fun id ->
        match m.TryFind id with
        | Some (TcvSizeableTypeValue n) -> n >= 1I
        | Some _ | None                 -> false))

let private violationFits (relax:bool) (t:Asn1Type) (v:ConstraintViolation) (atc:AutomaticTestCase) = violationFitsBy MapKeysOnly relax t v atc

/// Whether the type's own CHOICE selector set to <X>_NONE is a test here (cycle 15f: a type assignment
/// without a tested encoding has no step-02 test_case_invalid_* that would cover it).
type OwnSelectorTest =
    | OwnSelectorInInvalidValueTests        // step 02's test_case_invalid_* (a type with a tested codec)
    | OwnSelectorInViolationTests           // here: the validator's error code + Equal against the start value

/// One automatic test per constraint violation of a type assignment (coverage step 11c), independent of the
/// encoding: it calls IsConstraintValid and every checked encoder of the type; for a nested invalid discriminant
/// (step 12d) every unchecked encoder too. soEqualFunc: the type's Equal function when it is emitted; a nested CHOICE
/// selector set to <X>_NONE must make it return FALSE against the start value, both ways (cycle 15f: the validator's
/// own error code proves that the changed selector is reached, so Equal reaches it too and compares the kinds; the C
/// kind compare of a one-alternative CHOICE was never FALSE). ownSelector: see OwnSelectorTest.
let constraintViolationTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(string*string) list) (soEqualFunc:string option) (ownSelector:OwnSelectorTest) (placement:ViolationPlacement) =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName with
    | true, Some sIsValidFunc ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let atcs = t.initFunction.automaticTestCases
        let fits = violationFits false t
        // the unchecked encoders reach the arm of an invalid discriminant only from a value they can encode
        let acnValid (atc:AutomaticTestCase) = t.acnEncFunction |> Option.forall (fun f -> f.isTestVaseValid atc)
        let start (v:ConstraintViolation) =
            let fitting = atcs |> List.filter (fits v)
            match v.encoding with
            | InvalidEnumItem Nested
            | InvalidSelector Nested -> fitting |> List.tryFind acnValid |> Option.orElse (List.tryHead fitting)
            | CheckedOnly
            | InvalidEnumItem OwnTree
            | InvalidSelector OwnTree -> List.tryHead fitting
        constraintViolations r lm false (uniqueReferenceSites r t) p.accessPath t |>
        List.filter (fun v -> v.placement = placement) |>
        // cycle i365 r2 (Codex P2-1): a grown size of a SIZE site writes or leaves elements its referenced / child type
        // accepts, but an enclosing type that checks its own constraints before its components (a CHOICE, a SEQUENCE OF
        // with constraints that can read the node: 15p rule L1, appendedPathPasses) can reject them first with its own
        // code, e.g. a WITH COMPONENT pushed onto the site's elements by the CHOICE's WITH COMPONENTS
        List.filter (fun v ->
            match v.siteGrowth with
            | NoSiteGrowth      -> true
            | GrowsAtSizeSite   -> appendedPathPasses r v) |>
        // the type's own CHOICE selectors: step 02's test_case_invalid_* cover them, checked and unchecked, when the type
        // has a tested codec
        List.filter (fun v ->
            match v.encoding, ownSelector with
            | InvalidSelector OwnTree, OwnSelectorInInvalidValueTests   -> false
            | InvalidSelector OwnTree, OwnSelectorInViolationTests      -> true
            | (CheckedOnly | InvalidEnumItem _ | InvalidSelector Nested), _ -> true) |>
        List.choose (fun v ->
            start v |>
            Option.map (fun atc ->
                fun idx ->
                    let sFuncName =
                        match placement with
                        | InOrder | AfterAllTests | AfterEverything -> sprintf "test_case_constraint_%06d" idx
                        // cycle g100-3a: a name no ASN.1 name can give (C `tc__`, Issue 200)
                        | AfterCycle15y                             -> lm.lg.atcOwnTestName (sprintf "constraint_char_%06d" idx)
                    let initStatement = atc.initTestCaseFunc p
                    let arrsVars = initStatement.localVariables @ v.localVariables |> List.map(fun lv -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct |> Seq.toList
                    let encAmper, _ = gAmber lm t
                    let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                    let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
                    let sTasName = td.typeName
                    let checkedEncodes = encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.constraintViolationEncodeCheck sEncFunc td.programUnit sTasName sEnc encAmper v.errCodeModule v.errCode.errCodeName)
                    let uncheckedEncodes, what =
                        match v.encoding with
                        | InvalidEnumItem Nested
                        | InvalidSelector Nested ->
                            encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.constraintViolationUncheckedEncodeCheck sEncFunc td.programUnit sTasName sEnc encAmper),
                            v.what + ", unchecked encoding too"
                        | CheckedOnly
                        | InvalidEnumItem OwnTree
                        | InvalidSelector OwnTree -> [], v.what
                    let encodeChecks = checkedEncodes @ uncheckedEncodes
                    // the text goes into a comment and a string literal
                    let sWhat = what.Replace("\"", "'").Replace("\\", "/").Replace("*/", "* /")
                    let soSelectorEqualFunc =
                        match v.encoding with
                        | InvalidSelector Nested
                        | InvalidSelector OwnTree   -> soEqualFunc
                        | CheckedOnly
                        | InvalidEnumItem _         -> None
                    let func_body = lm.atc.emitConstraintViolationTestCase sFuncName arrsVars td.programUnit sTasName encAmper initStatement.funcBody bStatic v.setInvalid sWhat sIsValidFunc v.errCodeModule v.errCode.errCodeName encodeChecks soSelectorEqualFunc
                    (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)))
    | true, None
    | false, _ -> []

/// Cycle 15p (rounds 1-3): the 11c tests appended after every other test, in the order of the type assignments: the
/// violations of reference sites' own constraints (placement AfterEverything) and master's violations that no start value
/// takes and one holding an alias root does (they are not tests on master). Every one passes the path rule (L1,
/// appendedPathPasses), carries a fixed ASCII description (atcSafeText), and is a guarded test (L0, macro
/// emitSiteViolationTestCase): the start value must be valid and a written automatic value of a referenced type must
/// pass that type's validator, else the check is skipped (printed, counted in the ATC_SKIPS total); then the validator
/// and every checked encoder must reject the changed value with exactly the expected error code.
let appendedViolationTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(string*string) list) (soEqualFunc:string option) (ownSelector:OwnSelectorTest) : AtcTestFunctor list =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName with
    | true, Some sIsValidFunc ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let atcs = t.initFunction.automaticTestCases
        let fits = violationFits false t
        let fitsWithRoots = violationFitsBy SiteRootsHeld false t
        // the unchecked encoders reach the arm of an invalid discriminant only from a value they can encode
        let acnValid (atc:AutomaticTestCase) = t.acnEncFunction |> Option.forall (fun f -> f.isTestVaseValid atc)
        let start (v:ConstraintViolation) =
            let fitting = atcs |> List.filter (fitsWithRoots v)
            match v.encoding with
            | InvalidEnumItem Nested
            | InvalidSelector Nested -> fitting |> List.tryFind acnValid |> Option.orElse (List.tryHead fitting)
            | CheckedOnly
            | InvalidEnumItem OwnTree
            | InvalidSelector OwnTree -> List.tryHead fitting
        constraintViolations r lm false (uniqueReferenceSites r t) p.accessPath t |>
        List.filter (fun v ->
            match v.placement with
            | AfterEverything               -> true
            // cycle g100-3a: a test of its own group (constraintViolationTestCases ... AfterCycle15y)
            | AfterCycle15y                 -> false
            // master's violations that no start value takes (they are not tests on master) and one holding the alias
            // roots does: appended, so master's tests and their numbers stay
            | InOrder | AfterAllTests       -> not (atcs |> List.exists (fits v)) && atcs |> List.exists (fitsWithRoots v)) |>
        // the type's own CHOICE selectors: step 02's test_case_invalid_* cover them, checked and unchecked, when the type
        // has a tested codec
        List.filter (fun v ->
            match v.encoding, ownSelector with
            | InvalidSelector OwnTree, OwnSelectorInInvalidValueTests   -> false
            | InvalidSelector OwnTree, OwnSelectorInViolationTests      -> true
            | (CheckedOnly | InvalidEnumItem _ | InvalidSelector Nested), _ -> true) |>
        List.filter (appendedPathPasses r) |>
        List.choose (fun v ->
            start v |>
            Option.map (fun atc ->
                {AtcTestFunctor.guarded = true
                 functor = fun idx ->
                    let sFuncName = lm.lg.atcOwnTestName (sprintf "constraint_site_%06d" idx)
                    let initStatement = atc.initTestCaseFunc p
                    let arrsVars = initStatement.localVariables @ v.localVariables |> List.map(fun lv -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct |> Seq.toList
                    let encAmper, _ = gAmber lm t
                    let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                    let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
                    let sTasName = td.typeName
                    let checkedEncodes = encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.constraintViolationEncodeCheck sEncFunc td.programUnit sTasName sEnc encAmper v.errCodeModule v.errCode.errCodeName)
                    let kind =
                        match v.encoding with
                        | CheckedOnly       -> "a value outside a constraint"
                        | InvalidEnumItem _ -> "an ENUMERATED value that is not a permitted item"
                        | InvalidSelector _ -> "a CHOICE selector set to NONE"
                    let uncheckedEncodes, what =
                        let described =
                            match v.placement with
                            | AfterEverything           -> v.what
                            | AfterCycle15y             -> raise (BugErrorException "appendedViolationTestCases: an AfterCycle15y violation")
                            | InOrder | AfterAllTests   -> sprintf "%s of %s, behind an alias type assignment" kind v.nodeId.AsString
                        match v.encoding with
                        | InvalidEnumItem Nested
                        | InvalidSelector Nested ->
                            encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.constraintViolationUncheckedEncodeCheck sEncFunc td.programUnit sTasName sEnc encAmper),
                            described + ", unchecked encoding too"
                        | CheckedOnly
                        | InvalidEnumItem OwnTree
                        | InvalidSelector OwnTree -> [], described
                    let encodeChecks = checkedEncodes @ uncheckedEncodes
                    let sWhat = atcSafeText (sprintf "%s, expected %s" what v.errCode.errCodeName)
                    let soSelectorEqualFunc =
                        match v.encoding with
                        | InvalidSelector Nested
                        | InvalidSelector OwnTree   -> soEqualFunc
                        | CheckedOnly
                        | InvalidEnumItem _         -> None
                    let soWrittenValueCheck =
                        v.writtenValueCheck |>
                        Option.map (fun w -> lm.atc.siteWrittenValueCheck w.sModName w.sIsValidFunc (lm.lg.getPointer w.path) (lm.lg.getValue w.path))
                    let func_body = lm.atc.emitSiteViolationTestCase sFuncName arrsVars td.programUnit sTasName encAmper initStatement.funcBody bStatic v.setInvalid sWhat sIsValidFunc v.errCodeModule v.errCode.errCodeName encodeChecks soSelectorEqualFunc soWrittenValueCheck (testCaseFileOfIndex idx)
                    testFunctionParts lm true sFuncName func_body}))
    | true, None
    | false, _ -> []

/// Coverage step 14a: T_Equal with two different values. The automatic test values carry their variants (one node of
/// the type's own tree changed, AutomaticTestCase.variants); one test per type assignment that sets, one after the
/// other, the start values whose variants an earlier one does not cover, so every variant is checked once. The first variant of a value replaces it with another test value of
/// the type (a primitive type assignment's own compare).
/// The variants of a type assignment's i-th automatic test value: the whole value replaced by the next test value,
/// then the value's own variants (AutomaticTestCase.variants).
let private startVariants (t:Asn1Type) (atcs:AutomaticTestCase array) (i:int) (atc:AutomaticTestCase) =
    let whole =
        match atcs.Length >= 2 with
        | true  ->
            let other = atcs.[(i + 1) % atcs.Length]
            [{AtcVariant.nodeId = t.id; what = ": another test value"; applyFnc = other.initTestCaseFunc; replaces = Some (t.id, other.testCaseTypeIDsMap); usedBy = EqualityAndInconsistency; change = ValueChange; nodeScope = id}]
        | false -> []
    whole @ atc.variants

/// The description of a variant with the type assignment's name.
let private variantText (t:Asn1Type) (sTypeName:string) (v:AtcVariant) =
    let what = if v.what.StartsWith ":" then sTypeName + v.what else sTypeName + "." + v.what
    // the text goes into a comment and a string literal
    what.Replace("\"", "'").Replace("\\", "/").Replace("*/", "* /")

/// Coverage cycle 15c: every automatic test value of the type sets every component it holds (moved to DAstInitialize
/// in cycle 15v: the MadePresent variants are built only for complete child types).
let private completeTestValues (lm:LanguageMacros) (t:Asn1Type) : bool = DAstInitialize.completeTestValues lm t

/// Coverage cycle 15h (VR): what an exact comparison of a node's active contents takes.
type private NodeDiff =
    | DiffUnsupported           // a REAL (Equal has a tolerance), an OBJECT IDENTIFIER, a TIME: no comparison
    | DiffNoContent             // nothing to compare (NULL, an empty SEQUENCE)
    | DiffStatements of string  // statements that set tc_differs when the two values differ there

/// Coverage cycle 15i: the size of an OCTET / BIT STRING or SEQUENCE OF node as the comparison sees it.
type private NodeSize =
    | FixedEmpty        // SIZE (0): no element
    | FixedNonEmpty
    | Variable

let private fixedSizeOf (minSize:BigInteger) (maxSize:BigInteger) : NodeSize =
    match minSize = maxSize, maxSize = 0I with
    | true, true   -> FixedEmpty
    | true, false  -> FixedNonEmpty
    | false, _     -> Variable

/// Coverage cycle 15i: (package, type name) of every CHOICE that a generated spec declares as a new type, i.e. with its
/// selector literals: the CHOICE definitions of kind NonPrimitiveNewTypeDefinition in the type definitions of the type
/// assignments and of their inline components (not through references, whose definitions are copies).
let declaredChoiceTypes (r:DAst.AstRoot) (lm:LanguageMacros) : Set<string*string> =
    let rec declared (t:Asn1Type) : (string*string) list =
        match t.Kind with
        | Choice ch ->
            let td = lm.lg.getChoiceTypeDefinition ch.baseInfo.typeDef
            let own =
                match td.kind with
                | NonPrimitiveNewTypeDefinition -> [(td.programUnit, td.typeName)]
                | NonPrimitiveNewSubTypeDefinition _ | NonPrimitiveReference2OtherType -> []
            own @ (ch.children |> List.collect (fun c -> declared c.chType))
        | Sequence sq -> sq.children |> List.collect (fun c -> match c with Asn1Child ch -> declared ch.Type | AcnChild _ -> [])
        | SequenceOf o -> declared o.childType
        | ReferenceType _
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
        | ObjectIdentifier _ | TimeType _ -> []
    r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments) |>
    List.collect (fun ta -> declared ta.Type) |> Set.ofList

/// Coverage cycle 15h (VR, George: Q4 = A): statements that set tc_differs when the active contents of a node differ
/// between the value (p1) and its changed copy (p2): every compared part only where the value holds it (an OPTIONAL
/// child when present, the selected alternative, the first nCount / Length elements, octets, bits and characters), and
/// exactly (no tolerance). Written with macros of their own (atcDiff*), not with the Equal functions under test; the
/// layout choices (fixed or variable size) are the Equal functions'. A REAL, OBJECT IDENTIFIER or TIME anywhere in the
/// node: no comparison (the variant is not taken).
let rec private activeDiff (lm:LanguageMacros) (declared:Set<string*string>) (level:int) (t:Asn1Type) (p1:AccessPath) (p2:AccessPath) : NodeDiff =
    let joined (p:AccessPath) = p.joined lm.lg
    let withAcc (p:AccessPath) = (p.joined lm.lg) + (lm.lg.getAccess p)
    let scalar () = DiffStatements (lm.atc.atcDiffScalar (lm.lg.getValue p1) (lm.lg.getValue p2))
    match t.Kind with
    | Integer _ | Boolean _ | Enumerated _ -> scalar ()
    | NullType _                           -> DiffNoContent
    | Real _ | ObjectIdentifier _ | TimeType _ -> DiffUnsupported
    | IA5String _                          -> DiffStatements (lm.atc.atcDiffString (joined p1) (joined p2))
    // coverage cycle 15i (Codex r1 P2): a fixed size of 0 holds nothing to compare. Ada writes the comparison as an
    // expression ("True": a quantifier or slice over 1 .. 0 is a GNAT "null range" warning, an error under -gnatwe);
    // C keeps the general form (a loop / memcmp over 0 elements). Only the empty comparison changes: the selector
    // comparisons around it stay.
    | OctetString o ->
        match fixedSizeOf o.baseInfo.minSize.uper o.baseInfo.maxSize.uper, lm.lg.atcEmptyComparison with
        | FixedEmpty, EmptyComparisonExpression sTrue -> DiffStatements sTrue
        | FixedEmpty, EmptyComparisonAsWritten
        | (FixedNonEmpty | Variable), (EmptyComparisonAsWritten | EmptyComparisonExpression _) ->
            DiffStatements (lm.atc.atcDiffOctets (withAcc p1) (withAcc p2) (o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper) o.baseInfo.maxSize.uper)
    | BitString o ->
        // the empty case first: it compares no bit, whatever the layout of the bits (-adaBitStringAlignment)
        match fixedSizeOf o.baseInfo.minSize.uper o.baseInfo.maxSize.uper, lm.lg.atcEmptyComparison, lm.lg.atcBitStringDiffSupported with
        | FixedEmpty, EmptyComparisonExpression sTrue, _ -> DiffStatements sTrue
        | FixedEmpty, EmptyComparisonAsWritten, false
        | (FixedNonEmpty | Variable), (EmptyComparisonAsWritten | EmptyComparisonExpression _), false -> DiffUnsupported
        | FixedEmpty, EmptyComparisonAsWritten, true
        | (FixedNonEmpty | Variable), (EmptyComparisonAsWritten | EmptyComparisonExpression _), true ->
            DiffStatements (lm.atc.atcDiffBits (withAcc p1) (withAcc p2) (o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper) o.baseInfo.maxSize.uper (lm.atc.atcDiffIndexName "b" (BigInteger level)))
    | ReferenceType rf -> activeDiff lm declared level rf.resolvedType p1 p2
    | SequenceOf o ->
        let sIdx = lm.atc.atcDiffIndexName "i" (BigInteger level)
        let bFixed = o.baseInfo.minSize.uper = o.baseInfo.maxSize.uper
        let elem (p:AccessPath) = lm.lg.getArrayItem p sIdx o.childType.isIA5String
        let seqOf soInner = DiffStatements (lm.atc.atcDiffSeqOf (joined p1) (joined p2) (lm.lg.getAccess p1) bFixed o.baseInfo.maxSize.uper sIdx soInner)
        match activeDiff lm declared (level + 1) o.childType (elem p1) (elem p2), bFixed, fixedSizeOf o.baseInfo.minSize.uper o.baseInfo.maxSize.uper, lm.lg.atcEmptyComparison with
        | DiffUnsupported, _, _, _                                        -> DiffUnsupported
        | DiffNoContent, true, _, _                                       -> DiffNoContent
        | DiffNoContent, false, _, _                                      -> seqOf None
        | DiffStatements _, _, FixedEmpty, EmptyComparisonExpression sTrue -> DiffStatements sTrue
        | DiffStatements s, _, FixedEmpty, EmptyComparisonAsWritten
        | DiffStatements s, _, (FixedNonEmpty | Variable), (EmptyComparisonAsWritten | EmptyComparisonExpression _) -> seqOf (Some s)
    | Sequence sq ->
        let parts =
            sq.children |>
            List.choose (fun c ->
                match c with
                | AcnChild _   -> None
                | Asn1Child ch ->
                    let sName = lm.lg.getAsn1ChildBackendName ch
                    let chp (p:AccessPath) = lm.lg.getSeqChild p sName ch.Type.isIA5String ch.Optionality.IsSome
                    let inner = activeDiff lm declared level ch.Type (chp p1) (chp p2)
                    match ch.Optionality, inner with
                    | _, DiffUnsupported                    -> Some DiffUnsupported
                    | None, DiffNoContent                   -> None
                    | None, DiffStatements s                -> Some (DiffStatements s)
                    | Some _, DiffNoContent                 -> Some (DiffStatements (lm.atc.atcDiffOptional (joined p1) (joined p2) (lm.lg.getAccess p1) sName None))
                    | Some _, DiffStatements s              -> Some (DiffStatements (lm.atc.atcDiffOptional (joined p1) (joined p2) (lm.lg.getAccess p1) sName (Some s))))
        match parts |> List.exists (fun d -> d = DiffUnsupported), parts |> List.choose (fun d -> match d with DiffStatements s -> Some s | DiffUnsupported | DiffNoContent -> None) with
        | true, _  -> DiffUnsupported
        | false, [] -> DiffNoContent
        | false, ss -> DiffStatements (lm.atc.atcDiffJoin ss)
    | Choice ch ->
        // the selector literals with the package that declares them (Ada writes Standard.<package>.<literal>: no name of
        // the test, e.g. a quantified index, can hide the package; C: the literal alone, no package). Only the base
        // `type ... is (...)` of the CHOICE declares the literals, an Ada subtype declares none, and the CHOICE node
        // reached through an OCTET / BIT STRING (CONTAINING Pick) type assignment of another module carries that
        // assignment's `subtype Local is Picks.Pick;` (coverage cycle 15i: the node's own typedef package gave
        // `Standard.R.opt_PRESENT`, a build error). So the package is the one of the definition the subtype chain ends
        // in (dealiased), taken only when a spec declares a new CHOICE type of that package and name (declaredChoiceTypes:
        // a reference's definition is a copy of the referenced one, made before an alias was known as a subtype, and
        // a subtype's base is a snapshot, FE_TypeDefinition). Otherwise the node is not compared (no VR check there, as
        // for a REAL): nothing proves which package declares the literals.
        let presentPkg =
            let dd = (lm.lg.getChoiceTypeDefinition ch.baseInfo.typeDef).dealiased
            match lm.lg.hasModules, dd.kind with
            | true, (NonPrimitiveNewTypeDefinition | NonPrimitiveReference2OtherType) ->
                match declared.Contains (dd.programUnit, dd.typeName) with
                | true  -> Some dd.programUnit
                | false -> None
            // dealiased follows every subtype to its end
            | true, NonPrimitiveNewSubTypeDefinition _ -> None
            // no packages: the macro names none
            | false, (NonPrimitiveNewTypeDefinition | NonPrimitiveNewSubTypeDefinition _ | NonPrimitiveReference2OtherType) -> Some dd.programUnit
        match presentPkg with
        | None -> DiffUnsupported
        | Some sPresentPkg ->
            // the alternatives the automatic test values can select (DAstInitialize, CHOICE test cases)
            let alternatives =
                ch.children |>
                List.filter (fun c -> c.Optionality.IsNone || c.Optionality = (Some Asn1AcnAst.Asn1ChoiceOptionality.ChoiceAlwaysPresent) || (lm.lg.decodingKind = Copy && c.Optionality <> Some Asn1AcnAst.Asn1ChoiceOptionality.ChoiceAlwaysAbsent))
            let arms =
                alternatives |>
                List.map (fun c ->
                    let sName = lm.lg.getAsn1ChChildBackendName c
                    let alt (p:AccessPath) = lm.lg.getChChild p sName c.chType.isIA5String
                    let sPresent = lm.lg.presentWhenName None c
                    match activeDiff lm declared level c.chType (alt p1) (alt p2) with
                    | DiffUnsupported   -> Some DiffUnsupported
                    | DiffNoContent     -> None
                    | DiffStatements s  -> Some (DiffStatements (lm.atc.atcDiffChoiceAlternative (joined p1) (lm.lg.getAccess p1) sPresentPkg sPresent s)))
                |> List.choose id
            match arms |> List.exists (fun d -> d = DiffUnsupported) with
            | true  -> DiffUnsupported
            | false ->
                let sArms = arms |> List.choose (fun d -> match d with DiffStatements s -> Some s | DiffUnsupported | DiffNoContent -> None)
                DiffStatements (lm.atc.atcDiffChoice (joined p1) (joined p2) (lm.lg.getAccess p1) sArms)

/// Coverage cycle 15h: the node with this id anywhere in the type's tree, through references (a lifted variant's node
/// id is the referenced type's).
let rec private findAnyNode (id:ReferenceToType) (t:Asn1Type) : Asn1Type option =
    match t.id = id with
    | true  -> Some t
    | false ->
        match t.Kind with
        | Sequence sq -> sq.children |> List.tryPick (fun c -> match c with Asn1Child ch -> findAnyNode id ch.Type | AcnChild _ -> None)
        | Choice ch -> ch.children |> List.tryPick (fun c -> findAnyNode id c.chType)
        | SequenceOf o -> findAnyNode id o.childType
        | ReferenceType rf -> findAnyNode id rf.resolvedType
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
        | ObjectIdentifier _ | TimeType _ -> None

/// Coverage cycle 15h (A2, the 15c P3 violations): the violations that the relaxation (constraintViolations relax,
/// violationFits relax) adds to master's set, CheckedOnly ones only, as guarded tests after all other tests
/// (test_case_constraint_guarded_*: master's 11c tests, their selection and ranking are unchanged). The run-time
/// oracle replaces 15c's exclusion lists: the start value must be valid (else the check is skipped), the changed value
/// must be rejected with a nonzero code (an enclosing or a child check may fail first, so not necessarily the
/// constraint's) and every checked encoder must fail with the validator's code; when the validator accepts the changed
/// value, Equal with a copy of the start value must hold both ways (the change wrote no live node: skipped; Fable R1),
/// else the test fails. Static rules: complete start values (completeTestValues), no change that makes storage live
/// that the start value never wrote (ConstraintViolation.grows), an emitted Equal function.
let guardedConstraintViolationTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(string*string) list) (soEqualFunc:string option) (ownSelector:OwnSelectorTest) : AtcTestFunctor list =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName, soEqualFunc with
    | true, Some sIsValidFunc, Some sEqualFunc when completeTestValues lm t ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let atcs = t.initFunction.automaticTestCases
        let unique = uniqueReferenceSites r t
        let ownFilter (v:ConstraintViolation) =
            match v.encoding, ownSelector with
            | InvalidSelector OwnTree, OwnSelectorInInvalidValueTests   -> false
            | InvalidSelector OwnTree, OwnSelectorInViolationTests      -> true
            | (CheckedOnly | InvalidEnumItem _ | InvalidSelector Nested), _ -> true
        let starts relax (v:ConstraintViolation) = atcs |> List.tryFind (violationFits relax t v)
        // master's tests (constraintViolationTestCases: the first fitting start value of each CheckedOnly violation)
        let masters =
            constraintViolations r lm false unique p.accessPath t |>
            List.filter (fun v -> v.placement = InOrder) |>
            List.filter ownFilter |> List.filter (fun v -> (starts false v).IsSome) |>
            List.map (fun v -> v.what, v.setInvalid) |> Set.ofList
        constraintViolations r lm true unique p.accessPath t |>
        List.filter (fun v -> v.placement = InOrder) |>
        List.filter ownFilter |>
        List.filter (fun v -> not (masters.Contains (v.what, v.setInvalid))) |>
        List.filter (fun v ->
            match v.encoding with
            | CheckedOnly                           -> not v.grows
            // coverage cycle 15x: an invalid discriminant (step 12d) in element 0 of a SEQUENCE OF that needs no
            // selection inside the element; master's 11c path never takes it there (the element site's id is no key
            // of the test map), so the validator's element loop never met an invalid element. Not one set in every
            // element (14f), not one of the type's own tree (master's / step 02 tests)
            | InvalidEnumItem Nested | InvalidSelector Nested ->
                not v.grows && not v.nonEmptySeqOfs.IsEmpty && not v.everyElement
            | InvalidEnumItem OwnTree | InvalidSelector OwnTree -> false) |>
        List.distinctBy (fun v -> v.what, v.setInvalid) |>
        List.choose (fun v ->
            starts true v |>
            Option.map (fun atc ->
                {AtcTestFunctor.guarded = true
                 functor = fun idx ->
                    let sFuncName = sprintf "test_case_constraint_guarded_%06d" idx
                    let initStatement = atc.initTestCaseFunc p
                    let arrsVars = initStatement.localVariables @ v.localVariables |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
                    let encAmper, _ = gAmber lm t
                    let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                    let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
                    let checkedEncodes = encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.guardedViolationEncodeCheck sEncFunc td.programUnit td.typeName sEnc encAmper (testCaseFileOfIndex idx))
                    // the text goes into a comment and a string literal
                    let sWhat = v.what.Replace("\"", "'").Replace("\\", "/").Replace("*/", "* /")
                    let func_body = lm.atc.emitGuardedConstraintViolationTestCase sFuncName arrsVars td.programUnit td.typeName encAmper initStatement.funcBody bStatic v.setInvalid sWhat sIsValidFunc checkedEncodes sEqualFunc (testCaseFileOfIndex idx)
                    testFunctionParts lm true sFuncName func_body}))
    | true, Some _, Some _
    | true, Some _, None
    | true, None, _
    | false, _, _ -> []

/// Coverage cycle 15o round 2 / 15v: which variants an Equal test of a type assignment takes. MasterEqualSet gives
/// master's test_case_unequal_* (the CountChange and MadePresent variants left out, so the start values, checks and
/// names are master's); CountEqualSet a new test with only the CountChange variants (a SEQUENCE OF of minimum size 0
/// emptied), MarkEqualSet (cycle 15v) one with only the MadePresent variants (an ALWAYS ABSENT child made present: the
/// mirror of the 15c MadeAbsent variant, which stays in master's set), both appended after all other tests.
type EqualTestSet =
    | MasterEqualSet
    | CountEqualSet
    | MarkEqualSet

let equalityVariantTestCases (lm:LanguageMacros) (declared:Set<string*string>) (testSet:EqualTestSet) (t:Asn1Type) : AtcTestFunctor list =
    match lm.lg.atcEmitsEqualityVariantTests, t.equalFunction.isEqualFuncName with
    | true, Some sEqualFunc ->
        let atcs = t.initFunction.automaticTestCases |> List.toArray
        // coverage cycle 15c: the variants that are new in the Equal tests only when they flip a presence flag (T_Equal
        // compares it exactly; another value may compare equal, AtcVariantChange) and only on a start value that sets
        // every component (T_Equal reads every flag)
        let complete = lazy (completeTestValues lm t)
        let p  = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let p2 = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data2"}
        // coverage cycle 15h (VR, George: Q4 = A): a lifted "another value" (the variants new in the Equal tests that
        // change a value, not a presence flag) is taken on a complete start value, as a guarded check: the test compares
        // the node's active contents in the value and in the changed copy (activeDiff), asserts T_Equal FALSE both ways
        // when they differ, and skips the check (printed, counted) when the change wrote the same value (two notations
        // of one value). No comparison (REAL, OBJECT IDENTIFIER, TIME in the node): not taken, as before
        let guardedDiff (v:AtcVariant) : string option =
            match v.usedBy, v.change with
            | (InconsistencyAndEquality | EqualityOnly | EqualityOnlyAndReflexive), ValueChange when lm.lg.atcEmitsGuardedValueReplacements && complete.Force () ->
                findAnyNode v.nodeId t |>
                Option.bind (fun node ->
                    match activeDiff lm declared 1 node (v.nodeScope p).accessPath (v.nodeScope p2).accessPath with
                    | DiffStatements s -> Some s
                    // a node without contents: an empty comparison (C, as before: the check always skips; Ada: "True")
                    | DiffNoContent    ->
                        match lm.lg.atcEmptyComparison with
                        | EmptyComparisonAsWritten          -> Some ""
                        | EmptyComparisonExpression sTrue   -> Some sTrue
                    | DiffUnsupported  -> None)
            | (InconsistencyAndEquality | EqualityOnly | EqualityOnlyAndReflexive), ValueChange
            | _, (PresenceFlip | CountChange | MarkViolation _ | Witness)
            | EqualityAndInconsistency, ValueChange -> None
        // cycle 15v: a MadeAbsent variant (before 15v a PresenceFlip) stays in master's set, taken exactly as before
        let ofThisTest (v:AtcVariant) =
            match v.change, testSet with
            | (PresenceFlip | ValueChange | MarkViolation MadeAbsent), MasterEqualSet -> true
            | CountChange, CountEqualSet                                              -> true
            | MarkViolation MadePresent, MarkEqualSet                                 -> true
            | (PresenceFlip | ValueChange | MarkViolation MadeAbsent), (CountEqualSet | MarkEqualSet)
            | CountChange, (MasterEqualSet | MarkEqualSet)
            | MarkViolation MadePresent, (MasterEqualSet | CountEqualSet)
            | Witness, _                                                              -> false
        let variantsOf i atc =
            startVariants t atcs i atc |>
            List.filter ofThisTest |>
            List.filter (fun v ->
                match v.usedBy, v.change with
                | _, Witness                                                                                              -> false
                | EqualityAndInconsistency, (PresenceFlip | ValueChange | CountChange | MarkViolation _)                   -> true
                | (InconsistencyAndEquality | EqualityOnly | EqualityOnlyAndReflexive), (PresenceFlip | CountChange | MarkViolation _) -> complete.Force ()
                | (InconsistencyAndEquality | EqualityOnly | EqualityOnlyAndReflexive), ValueChange  -> (guardedDiff v).IsSome)
        let _, starts =
            atcs |> Array.toList |> List.indexed |>
            List.fold (fun (seen:Set<string>, acc) (i, atc) ->
                let fresh = variantsOf i atc |> List.distinctBy (fun v -> v.what) |> List.filter (fun v -> not (seen.Contains v.what))
                match fresh with
                | [] -> (seen, acc)
                | _  -> (fresh |> List.fold (fun (s:Set<string>) v -> s.Add v.what) seen, acc @ [(atc, fresh)])) (Set.empty, [])
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let encAmper, _ = gAmber lm t
        let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        let bGuarded = starts |> List.exists (fun (_, variants) -> variants |> List.exists (fun v -> (guardedDiff v).IsSome))
        // one test per type assignment: the start values one after the other in the same tc_data / tc_data2 (a test
        // per start value gave PUS-C S12 > 2 GB of static test data in C)
        match starts with
        | [] -> []
        | _  ->
            [{AtcTestFunctor.guarded = bGuarded
              functor = fun idx ->
                let sFuncName =
                    match testSet with
                    | MasterEqualSet -> sprintf "test_case_unequal_%06d" idx
                    | CountEqualSet  -> lm.lg.atcOwnTestName (sprintf "unequal_count_%06d" idx)
                    | MarkEqualSet   -> lm.lg.atcOwnTestName (sprintf "unequal_marks_%06d" idx)
                let parts =
                    starts |>
                    List.map (fun (atc, variants) ->
                        let initStatement = atc.initTestCaseFunc p
                        let applied = variants |> List.map (fun v -> v, v.applyFnc p2)
                        let checks =
                            applied |>
                            List.collect (fun (v, a) ->
                                let sWhat = variantText t sTypeName v
                                let check =
                                    match guardedDiff v with
                                    | Some sDiff -> lm.atc.equalityVariantCheckGuarded sFuncName td.programUnit encAmper a.funcBody sWhat sEqualFunc sDiff (testCaseFileOfIndex idx)
                                    | None       -> lm.atc.equalityVariantCheck td.programUnit encAmper a.funcBody sWhat sEqualFunc
                                // coverage cycle 15c (P4): T_Equal(v2, v2) with the changed value, right after its check
                                match v.usedBy with
                                | EqualityOnlyAndReflexive -> [check; lm.atc.equalityReflexiveCheck td.programUnit encAmper sWhat sEqualFunc]
                                | EqualityAndInconsistency
                                | InconsistencyAndEquality
                                | EqualityOnly             -> [check])
                        initStatement.localVariables @ (applied |> List.collect (fun (_, a) -> a.localVariables)), initStatement.funcBody :: checks)
                let arrsVars = parts |> List.collect fst |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
                let blocks = parts |> List.collect snd
                // coverage cycle 15c (P4): the failure summary names the reflexive checks when the test has any
                let bReflexiveChecks =
                    starts |>
                    List.exists (fun (_, variants) ->
                        variants |>
                        List.exists (fun v ->
                            match v.usedBy with
                            | EqualityOnlyAndReflexive -> true
                            | EqualityAndInconsistency
                            | InconsistencyAndEquality
                            | EqualityOnly             -> false))
                let func_body = lm.atc.emitEqualityVariantTestCase sFuncName arrsVars td.programUnit td.typeName encAmper "" bStatic sEqualFunc blocks bReflexiveChecks bGuarded
                testFunctionParts lm bGuarded sFuncName func_body}]
    | true, None
    | false, _ -> []

/// Coverage cycle 15y: T_Equal must return TRUE both ways for two objects into which the same automatic test value was
/// written, each by its own run of the value's statements (oracle: the same value written twice is the same value, valid
/// or not; no variant, no skip). For the type assignments without a tested encoding, whose Equal no round trip calls
/// with TRUE (their only callers were the 14a Equal variants, all FALSE: no MC/DC pair of the Equal decisions). One test
/// per type assignment, every automatic test value in order; only on complete start values (completeTestValues: every
/// flag / component T_Equal reads is written). C fills the two objects with different bytes before each value
/// (equalitySameValueCheck), so storage the value does not write (data beyond a length, other union members) differs
/// and T_Equal must ignore it.
let sameValueEqualTestCases (lm:LanguageMacros) (t:Asn1Type) (sEqualFunc:string) : AtcTestFunctor list =
    match lm.lg.atcEmitsEqualityVariantTests, t.initFunction.automaticTestCases with
    | true, (_::_ as atcs) when completeTestValues lm t ->
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let encAmper, _ = gAmber lm t
        let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        [{AtcTestFunctor.guarded = false
          functor = fun idx ->
            let sFuncName = lm.lg.atcOwnTestName (sprintf "equal_same_%06d" idx)
            // round 2: the objects are named by the language (atcSameValueObjects: C `tc__data*`, Ada components of a
            // package nested in the test, named like the file's package), so no ASN.1 name can hide them or be hidden
            let sFilePkg = testCaseFileOfIndex idx
            let sObj1, sObj2 = lm.lg.atcSameValueObjects sFilePkg
            let p  = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath sObj1}
            let p2 = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath sObj2}
            let parts =
                atcs |>
                List.mapi (fun i atc ->
                    let a1 = atc.initTestCaseFunc p
                    let a2 = atc.initTestCaseFunc p2
                    let sWhat = sprintf "%s: automatic test value %d written twice" sTypeName (i + 1)
                    a1.localVariables @ a2.localVariables, lm.atc.equalitySameValueCheck td.programUnit encAmper a1.funcBody a2.funcBody sWhat sEqualFunc sFilePkg)
            let arrsVars = parts |> List.collect fst |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
            let func_body = lm.atc.emitEqualitySameValueTestCase sFuncName arrsVars td.programUnit td.typeName encAmper bStatic sEqualFunc (parts |> List.map snd) sFilePkg
            testFunctionParts lm false sFuncName func_body}]
    | true, _
    | false, _ -> []

/// Coverage cycle g100-3a (E): which trailing-bits Equal test a type assignment gets (trailingBitsEqualTestCases).
type TrailingBitsScope =
    | TrailingBitsSize of BigInteger    // a variable-size BIT STRING of its own: the size k of the test (k % 8 <> 0)
    | FixedSizeBitString                // a fixed size: Equal compares the fixed octets, there is no nCount to vary
    | NotOwnBitString                   // no BIT STRING of its own (an alias / subtype: its Equal may call another one)

/// The size k of the trailing-bits test: the minimum when it is not a multiple of 8, else the minimum + 1, which a
/// variable size (minimum < maximum) always holds. Bit k (k % 8 <> 0) lies in the octet of bit k - 1, so both are in the
/// typedef's array (ceil(max / 8) octets) whatever the constraints are (value sets included: Equal is a function of the
/// typedef, nCount and arr, and has no validity precondition).
let trailingBitsScope (t:Asn1Type) =
    match t.Kind with
    | BitString o ->
        let minSize, maxSize = o.baseInfo.minSize.uper, o.baseInfo.maxSize.uper
        match minSize = maxSize with
        | true  -> FixedSizeBitString
        | false -> TrailingBitsSize (match minSize % 8I <> 0I with | true -> minSize | false -> minSize + 1I)
    | _ -> NotOwnBitString

/// Coverage cycle g100-3a (E): the C Equal of a variable-size BIT STRING compares nCount, the full octets and, when
/// nCount % 8 <> 0, the last octet shifted right by 8 - nCount % 8; no automatic value has such a size in PUS-C (15y
/// residue K1), so `nCount % 8 == 0` was never FALSE and the last-octet compare never ran. One test per type assignment
/// (tested or not, Equal emitted), size k of trailingBitsScope, on two objects filled with different bytes before
/// (equalityTrailingBitsTestCase): the same k bits are equal both ways; bit k - 1 toggled: not equal both ways; toggled
/// back and bit k toggled (beyond the value, same octet): equal both ways. No validity claim, no skip.
let trailingBitsEqualTestCases (lm:LanguageMacros) (t:Asn1Type) (sEqualFunc:string) : AtcTestFunctor list =
    match lm.lg.atcEmitsTrailingBitsEqualTests, trailingBitsScope t with
    | true, TrailingBitsSize k ->
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let encAmper, _ = gAmber lm t
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        // the objects as the language names them (C `tc__data` / `tc__data2`, the 15y rule); the toggles change tc__data2
        let _, sObj2 = lm.lg.atcSameValueObjects ""
        let toggle b = lm.lg.atcEqualityToggle (ToggleBit b) (AccessPath.valueEmptyPath sObj2)
        match toggle (k - 1I), toggle k with
        | Some sToggleLast, Some sToggleBeyond ->
            [{AtcTestFunctor.guarded = false
              functor = fun idx ->
                let sFuncName = lm.lg.atcOwnTestName (sprintf "equal_bits_%06d" idx)
                // a fixed ASCII description (cycle 15p R3): numbers and ASN.1 names only
                let sWhat = atcSafeText (sprintf "%s with %A bits" sTypeName k)
                let func_body = lm.atc.emitEqualityTrailingBitsTestCase sFuncName td.programUnit td.typeName encAmper sEqualFunc k ((k + 7I) / 8I) sToggleLast sToggleBeyond sWhat
                testFunctionParts lm false sFuncName func_body}]
        | Some _, None
        | None, _ -> []
    | true, FixedSizeBitString
    | true, NotOwnBitString
    | false, _ -> []

/// Coverage cycle g100-3b: where an invalid value of a referenced type assignment E is copied into the value of the
/// tested type assignment H (closed; the walk from H's root goes through SEQUENCE nodes only, never into a CHOICE, a
/// SEQUENCE OF element or a reference).
type CopiedViolationTarget =
    | AbsentChildMadePresent    // C1: a SEQUENCE child marked ALWAYS ABSENT whose type is a reference to E
    | ListElement0              // D: element 0 of a SEQUENCE OF (the root or a node on the walk) of references to E
    // cycle g101-b: a reference to E with constraints of its own (the root of an alias type assignment, a node on the
    // walk) whose merged CHOICE marks these alternatives ALWAYS ABSENT; E's violation lies inside one of them
    | ExcludedAlternative of string list

/// Cycle g100-3b: a node of H's own tree that calls a validator of its own on its value (copiedViolationTargets).
type private CopiedTargetSite = {
    target          : CopiedViolationTarget
    node            : Asn1Type                  // the node whose validation calls E's validator (the child / element)
    reference       : ReferenceType
    holderId        : ReferenceToType           // the SEQUENCE holding the child / the SEQUENCE OF
    nodePath        : AccessPath                // the node in H's value (tc_data)
    soSetPresent    : string option             // the presence flag of an ALWAYS ABSENT child
    presentChildren : ReferenceToType list      // the OPTIONAL / ALWAYS PRESENT children on the way (H's start must have them)
    nonEmptySeqOfs  : ReferenceToType list      // the list whose element 0 is changed (H's start must have an element)
}

/// Cycle g100-3b (review R8): why a target site gets no copied test (closed, counted by the review).
type NoCopiedTest =
    | NotAPlainReference        // constraints / ACN arguments / children at the site (ids of its own, acn-v2 specialised)
    | NodeNotCalledByName       // H's validator calls no function at the node (AlwaysValid, nothing recorded)
    | TypedefDiffers            // the node's typedef is not E's (the copy would not have E's size)
    | PathVetoed                // an ancestor could reject first with its own code (appendedPathPasses)
    | NoPair                    // E has no plain violation of its own with a start value
    | NoStart                   // no automatic value of H holds the path
    | LocalsClash               // H's and E's statements declare one name with two types
    | MasterCoversList          // review R5: a master constraint-violation test of H with a start changes an element of the list

/// Cycle g101-b: the alternatives that the merged CHOICE of a reference with constraints of its own marks ALWAYS ABSENT
/// (WITH COMPONENTS), when the reference takes no ACN argument and is no CONTAINING; [] otherwise (closed: any other
/// shape gives no target).
let private excludedAlternativesOfSite (ref:ReferenceType) : string list =
    match ref.baseInfo.refCons, ref.baseInfo.acnArguments, ref.baseInfo.encodingOptions, ref.resolvedType.Kind with
    | _::_, [], None, Choice ch ->
        ch.children |>
        List.choose (fun c ->
            match c.Optionality with
            | Some Asn1AcnAst.ChoiceAlwaysAbsent            -> Some c.Name.Value
            | Some Asn1AcnAst.ChoiceAlwaysPresent | None    -> None)
    | [], _, _, _
    | _::_, _::_, _, _
    | _::_, [], Some _, _
    | _::_, [], None, (Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _ | SequenceOf _ | Sequence _ | ReferenceType _) -> []

/// Cycle g100-3b: the target sites of H's own tree, in walk order (g101-b: a reference node with an excluded CHOICE
/// alternative, the root included).
let private copiedViolationTargets (lm:LanguageMacros) (t:Asn1Type) : CopiedTargetSite list =
    let presentFlag = if lm.lg.usesBooleanPresenceBits then lm.lg.TrueLiteral else "1"
    let rec walk (path:AccessPath) (node:Asn1Type) (present:ReferenceToType list) : CopiedTargetSite list =
        match node.Kind with
        | Sequence sq ->
            sq.children |>
            List.choose (fun c -> match c with Asn1Child ch -> Some ch | AcnChild _ -> None) |>
            List.collect (fun ch ->
                let chName = lm.lg.getAsn1ChildBackendName ch
                let chPath = lm.lg.getSeqChild path chName ch.Type.isIA5String ch.Optionality.IsSome
                match ch.Optionality, ch.Type.Kind with
                | Some Asn1AcnAst.AlwaysAbsent, ReferenceType ref ->
                    [{target = AbsentChildMadePresent; node = ch.Type; reference = ref; holderId = node.id; nodePath = chPath
                      soSetPresent = Some ((lm.init.initSequence_optionalChild (path.joined lm.lg) (lm.lg.getAccess path) chName presentFlag "").TrimEnd())
                      presentChildren = present; nonEmptySeqOfs = []}]
                | Some Asn1AcnAst.AlwaysAbsent, _                               -> []
                | Some (Asn1AcnAst.AlwaysPresent | Asn1AcnAst.Optional _), _    -> walk chPath ch.Type (present @ [ch.Type.id])
                | None, _                                                       -> walk chPath ch.Type present)
        // never into the element: the elements get different test values (one SEQUENCE OF merges their maps)
        | SequenceOf o ->
            (match o.childType.Kind, o.baseInfo.maxSize.uper >= 1I with
             | ReferenceType ref, true ->
                [{target = ListElement0; node = o.childType; reference = ref; holderId = node.id
                  nodePath = lm.lg.getArrayItem path (string lm.lg.ArrayStartIndex) o.childType.isIA5String
                  soSetPresent = None; presentChildren = present; nonEmptySeqOfs = [node.id]}]
             | ReferenceType _, false -> []
             | (Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _ | SequenceOf _ | Sequence _ | Choice _), _ -> [])
        // cycle g101-b: never into the reference; the node itself when its CHOICE excludes an alternative
        | ReferenceType ref ->
            match excludedAlternativesOfSite ref with
            | []    -> []
            | names ->
                [{target = ExcludedAlternative names; node = node; reference = ref; holderId = node.id; nodePath = path
                  soSetPresent = None; presentChildren = present; nonEmptySeqOfs = []}]
        | Choice _
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
        | Enumerated _ | ObjectIdentifier _ | TimeType _ -> []
    walk (AccessPath.valueEmptyPath "tc_data") t []

/// Cycle g100-3b: a planned copied test (copiedViolationPlans).
type private CopiedViolationPlan = {
    site            : CopiedTargetSite
    sElemIsValidFunc: string                    // the function H's validator calls at the node
    elemType        : Asn1Type                  // E's type
    violation       : ConstraintViolation       // E's own violation, at tc__elem
    violationIndex  : int                       // its index in E's constraintViolations (rebuilt at the test's own path)
    elemStart       : AutomaticTestCase         // E's start value for it
    start           : AutomaticTestCase         // H's start value
    arrsVars        : string list
}

/// Cycle g100-3b (C1 / D, review R1-R8): for every target site of H, the plan of its copied test or why there is none.
/// The test copies E's own constraint violation (the first plain one with a start value: placed in order, checked
/// encoders only, no grown size, no loop over elements, no written-value check, no site roots) into the node and expects
/// H's validator and every checked encoder to reject with exactly the code the node's function gives the copied value at
/// run time. Exact because: the start value is valid at run time, so every check before the node passes; on the path
/// only SEQUENCEs, which check their components before their own constraints (DastValidate2.ownChecksOrder, single-
/// sourced through appendedPathPasses), so no ancestor's own check runs before the node's call; a list (D) checks its own
/// constraints first, but appendedPathPasses lets only pure SIZE constraints pass (they read the length, which the start
/// value keeps valid), and element 0 is the first element its loop checks; the node's call is made on the copied bytes;
/// after a FALSE ret no statement of the C validator writes *pErrCode again. D only where no master test of H already
/// changes an element of the list (R5, MasterCoversList). An ALWAYS ABSENT child
/// made present also fails the SEQUENCE's WITH COMPONENTS check, but that check comes after the components in the same
/// function body (orderedChecks), so the child's call rejects first (15p L2: the order of one function body is fixed).
/// Consequence: if a later change stops validating ALWAYS ABSENT children, these tests fail by design.
/// Cycle g101-b (ExcludedAlternative): the node is a reference with constraints of its own whose validation calls E's
/// validator first and checks the site's constraints only after it succeeded (DastValidate2: the 12d site rule), so a
/// value E rejects is rejected with E's code whatever the site excludes; E's violation is taken inside an alternative the
/// site excludes (no start value of H selects it, so no master test sends a value E rejects through that call), and the
/// node's typedef is E's or a subtype declared directly from it (the copy is an assignment of the same type).
/// selects: the target kinds the caller emits (the others are not planned).
let private copiedViolationPlans (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (selects:CopiedViolationTarget -> bool) : (CopiedTargetSite * Result<CopiedViolationPlan, NoCopiedTest>) list =
    let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
    let pe = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc__elem"}
    let synthetic (nodeId:ReferenceToType) (presentChildren:ReferenceToType list) (nonEmptySeqOfs:ReferenceToType list) =
        {nodeId = nodeId; contextNodes = []; presentChildren = presentChildren; nonEmptySeqOfs = nonEmptySeqOfs; everyElement = false; inAlternative = false
         setInvalid = ""; errCode = {errCodeValue = 0; errCodeName = ""; comment = None; fieldPath = ""}; errCodeModule = ""; what = ""; encoding = CheckedOnly; localVariables = []
         grows = false; placement = InOrder; siteRoots = []; writtenValueCheck = None; siteGrowth = NoSiteGrowth}
    let localName (lv:LocalVariable) =
        match lv with
        | SequenceOfIndex (i, _)                                                        -> sprintf "i%d" i
        | IntegerLocalVariable (n, _) | Asn1SIntLocalVariable (n, _) | Asn1UIntLocalVariable (n, _)
        | FlagLocalVariable (n, _) | BooleanLocalVariable (n, _) | AcnInsertedChild (n, _, _)  -> n
        | GenericLocalVariable g                                                        -> g.name
    let typeName (x:Asn1Type) = (lm.lg.getTypeDefinition x.FT_TypeDefinition).typeName
    // review R5: the lists an element of which a master constraint-violation test of H changes (the violations placed in
    // order or after all tests that have a start value, as constraintViolationTestCases emits them)
    let masterChangedLists =
        lazy (
            constraintViolations r lm false (uniqueReferenceSites r t) p.accessPath t |>
            List.filter (fun v ->
                match v.placement with
                | InOrder | AfterAllTests           -> true
                | AfterEverything | AfterCycle15y   -> false) |>
            List.filter (fun v -> t.initFunction.automaticTestCases |> List.exists (violationFits false t v)) |>
            List.collect (fun v -> v.nonEmptySeqOfs) |> Set.ofList)
    let masterCovers (site:CopiedTargetSite) =
        match site.target with
        | AbsentChildMadePresent    -> false
        | ListElement0              -> site.nonEmptySeqOfs |> List.exists (fun id -> masterChangedLists.Force().Contains id)
        // g101-b: no start value of H selects an alternative the site excludes
        | ExcludedAlternative _     -> false
    // g101-b: the reference node's own constraints are what the target needs (excludedAlternativesOfSite: no ACN
    // argument, no CONTAINING); C1 / D take plain references only
    let referenceFits (site:CopiedTargetSite) =
        match site.target with
        | AbsentChildMadePresent | ListElement0 -> not site.reference.baseInfo.hasExtraConstrainsOrChildrenOrAcnArgs
        | ExcludedAlternative _                 -> true
    // g101-b: the node's typedef must be E's (C1 / D: by name, C only), or (ExcludedAlternative, C and Ada) the
    // definition the merged CHOICE prints (createChoice_u: its own typedef, not the reference node's) is E's by program
    // unit and name, or a subtype declared directly from it (C `typedef E H;`, Ada `subtype H is E;`)
    let typedefFits (site:CopiedTargetSite) (e:Asn1Type) =
        match site.target, site.reference.resolvedType.Kind with
        | (AbsentChildMadePresent | ListElement0), _ -> typeName site.node = typeName e
        | ExcludedAlternative _, Choice ch ->
            let etd = lm.lg.getTypeDefinition e.FT_TypeDefinition
            let ntd = lm.lg.getChoiceTypeDefinition ch.baseInfo.typeDef
            let same (pu:string, n:string) = pu = etd.programUnit && n = etd.typeName
            same (ntd.programUnit, ntd.typeName) ||
            (match ntd.kind with
             | NonPrimitiveNewSubTypeDefinition sub                             -> same (sub.programUnit, sub.typeName)
             | NonPrimitiveNewTypeDefinition | NonPrimitiveReference2OtherType  -> false)
        | ExcludedAlternative _, (Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _ | SequenceOf _ | Sequence _ | ReferenceType _) -> false
    // g101-b: E's violation lies inside one of the excluded alternatives (by E's own ids); C1 / D take any
    let isUnder (a:ReferenceToType) (b:ReferenceToType) =
        let an, bn = a.ToScopeNodeList, b.ToScopeNodeList
        bn.Length >= an.Length && List.take an.Length bn = an
    let inTarget (site:CopiedTargetSite) (e:Asn1Type) (v:ConstraintViolation) =
        match site.target, e.Kind with
        | (AbsentChildMadePresent | ListElement0), _ -> true
        | ExcludedAlternative names, Choice ech ->
            ech.children |> List.exists (fun c -> names |> List.contains c.Name.Value && isUnder c.chType.id v.nodeId)
        | ExcludedAlternative _, (Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | TimeType _ | SequenceOf _ | Sequence _ | ReferenceType _) -> false
    copiedViolationTargets lm t |>
    List.filter (fun site -> selects site.target) |>
    List.map (fun site ->
        let ref = site.reference
        let plan =
            match referenceFits site, tryFindTypeAssignment r ref.baseInfo.modName.Value ref.baseInfo.tasName.Value with
            | false, _ | true, None -> Error NotAPlainReference
            | true, Some ts ->
                // R1: the function H's validator calls at the node (recorded where the call is made), on the node's value
                let called =
                    match site.node.isValidFunction, r.siteValidatorCalls.TryFind site.node.id.AsString with
                    | Some {outcome = MayBeInvalid}, Some f -> Some f
                    | Some {outcome = MayBeInvalid}, None
                    | Some {outcome = AlwaysValid}, _
                    | None, _                               -> None
                match called with
                | None -> Error NodeNotCalledByName
                | Some sElemIsValidFunc ->
                    match typedefFits site ts.Type with
                    | false -> Error TypedefDiffers
                    | true  ->
                        match appendedPathPasses r (synthetic site.node.id [] []), masterCovers site with
                        | false, _      -> Error PathVetoed
                        | true, true    -> Error MasterCoversList
                        | true, false   ->
                            let elemAtcs = ts.Type.initFunction.automaticTestCases
                            let pair =
                                constraintViolations r lm false (uniqueReferenceSites r ts.Type) pe.accessPath ts.Type |>
                                List.indexed |>
                                List.filter (fun (_, v) ->
                                    v.placement = InOrder && not v.grows && not v.everyElement && v.siteGrowth = NoSiteGrowth &&
                                    v.writtenValueCheck.IsNone && v.siteRoots.IsEmpty && inTarget site ts.Type v &&
                                    (match v.encoding with
                                     | CheckedOnly                          -> true
                                     | InvalidEnumItem _ | InvalidSelector _ -> false)) |>
                                List.tryPick (fun (i, v) -> elemAtcs |> List.tryFind (violationFits false ts.Type v) |> Option.map (fun a -> i, v, a))
                            match pair with
                            | None -> Error NoPair
                            | Some (vi, v, elemStart) ->
                                let fits = violationFits false t (synthetic site.holderId site.presentChildren site.nonEmptySeqOfs)
                                match t.initFunction.automaticTestCases |> List.tryFind fits with
                                | None -> Error NoStart
                                | Some start ->
                                    // R4: the locals of H's and E's statements, merged by name
                                    let locals = (start.initTestCaseFunc p).localVariables @ (elemStart.initTestCaseFunc pe).localVariables @ v.localVariables
                                    let decls = locals |> List.map (fun lv -> localName lv, lm.lg.getLocalVariableDeclaration lv) |> List.distinct
                                    match decls |> List.countBy fst |> List.exists (fun (_, n) -> n > 1) with
                                    | true  -> Error LocalsClash
                                    | false ->
                                        Ok {site = site; sElemIsValidFunc = sElemIsValidFunc; elemType = ts.Type; violation = v
                                            violationIndex = vi; elemStart = elemStart; start = start; arrsVars = decls |> List.map snd}
        site, plan)

/// Cycle g101-b (Codex r1): the value statements of a copied-violation test with every qualified expression `T'(` of a
/// type definition of the given trees written as ILangGeneric.atcQualifiedTypeName gives it (Ada `Standard.<unit>.T'(`:
/// in the test file `test_case_NNN` a type named `Test_case_NNN` is hidden by the file's package and the test's own one).
/// A type name that two program units define is left as generated (its bare name was ambiguous before: master's class).
/// The statements of C (no qualified expressions; None) are returned unchanged.
let private qualifyTypeNamesInStatements (lm:LanguageMacros) (trees:Asn1Type list) (sStatements:string) : string =
    let rec typedefs (n:Asn1Type) : (string * string) list =
        let own = let td = lm.lg.getTypeDefinition n.FT_TypeDefinition in [(td.programUnit, td.typeName)]
        match n.Kind with
        | Sequence sq ->
            own @ (sq.children |> List.collect (fun c -> match c with Asn1Child ch -> typedefs ch.Type | AcnChild _ -> []))
        | Choice ch ->
            let ctd = lm.lg.getChoiceTypeDefinition ch.baseInfo.typeDef
            own @ [(ctd.programUnit, ctd.typeName)] @ (ch.children |> List.collect (fun c -> typedefs c.chType))
        | SequenceOf o      -> own @ typedefs o.childType
        | ReferenceType ref -> own @ typedefs ref.resolvedType
        | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _ | Enumerated _
        | ObjectIdentifier _ | TimeType _ -> own
    let unique =
        trees |> List.collect typedefs |> List.distinct |> List.groupBy snd |>
        List.choose (fun (n, defs) -> match defs with [(pu, _)] -> Some (pu, n) | _ -> None)
    unique |>
    List.fold (fun (acc:string) (pu, n) ->
        match lm.lg.atcQualifiedTypeName pu n with
        | None   -> acc
        | Some q -> System.Text.RegularExpressions.Regex.Replace(acc, @"(?<![\w.])" + System.Text.RegularExpressions.Regex.Escape n + @"'\(", (q + "'(").Replace("$", "$$"))) sStatements

/// Cycle g100-3b (C1 / D): the copied-violation tests of a type assignment (copiedViolationPlans), guarded (macro
/// emitCopiedViolationTestCase): both start values must be valid and the node's function must reject the changed copy
/// with a nonzero code, else the check is skipped (printed, counted in the ATC_SKIPS total).
/// encoders: every tested encoding's checked encoder (encoding, function, encoding prefix), XER included (review r1:
/// master's 11c tests check uPER / ACN only).
/// selects: the target kinds of this group (cycle g101-b: its kind in a list of its own, after the g100-3b tests).
let private copiedTestCasesOf (selects:CopiedViolationTarget -> bool) (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(Asn1Encoding*string*string) list) : AtcTestFunctor list =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName with
    | true, Some sIsValidFunc ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        copiedViolationPlans r lm t selects |>
        List.choose (fun (_, plan) -> match plan with Ok x -> Some x | Error _ -> None) |>
        List.map (fun x ->
            {AtcTestFunctor.guarded = true
             functor = fun idx ->
                let sFuncName = lm.lg.atcOwnTestName (sprintf "constraint_copied_%06d" idx)
                let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
                let etd = lm.lg.getTypeDefinition x.elemType.FT_TypeDefinition
                let encAmper, _ = gAmber lm t
                let elemAmper, _ = gAmber lm x.elemType
                let sElemName = x.elemType.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue etd.typeName
                // R3: a fixed ASCII description (numbers and ASN.1 names only; E's violation text stays out of literals)
                let sWhat =
                    match x.site.target with
                    | AbsentChildMadePresent -> atcSafeText (sprintf "%s present with an invalid value of %s" x.site.node.id.AsString sElemName)
                    | ListElement0           -> atcSafeText (sprintf "element 0 of %s := an invalid value of %s" x.site.holderId.AsString sElemName)
                    | ExcludedAlternative _  -> atcSafeText (sprintf "%s := an invalid value of %s in an alternative it excludes" x.site.node.id.AsString sElemName)
                let sFilePkg = testCaseFileOfIndex idx
                // g101-b: the copied value as the language names it (C tc__elem as planned; Ada a component of the
                // package named like the file's package), E's start value and violation written at that path
                let sElemObj = lm.lg.atcCopiedElemObject sFilePkg
                let pe = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath sElemObj}
                let violation =
                    match sElemObj = "tc__elem" with
                    | true  -> x.violation
                    | false -> constraintViolations r lm false (uniqueReferenceSites r x.elemType) pe.accessPath x.elemType |> List.item x.violationIndex
                let checkedEncodes =
                    encoders |>
                    List.map (fun (e, sEncFunc, sEnc) ->
                        let bByteStream =
                            match e with
                            | Asn1Encoding.XER                                      -> true
                            | Asn1Encoding.UPER | Asn1Encoding.ACN | Asn1Encoding.BER -> false
                        lm.atc.copiedViolationEncodeCheck sEncFunc td.programUnit td.typeName sEnc encAmper bByteStream sFilePkg)
                // Codex r1: the qualified expressions of the value statements name their types through their unit (Ada)
                let qualified = qualifyTypeNamesInStatements lm [t; x.elemType]
                let func_body =
                    lm.atc.emitCopiedViolationTestCase sFuncName x.arrsVars td.programUnit td.typeName encAmper (qualified (x.start.initTestCaseFunc p).funcBody) sIsValidFunc
                        etd.programUnit etd.typeName elemAmper (qualified (x.elemStart.initTestCaseFunc pe).funcBody) (qualified violation.setInvalid) x.sElemIsValidFunc x.site.soSetPresent
                        (lm.lg.getValue x.site.nodePath) sWhat checkedEncodes sFilePkg
                testFunctionParts lm true sFuncName func_body})
    | true, None
    | false, _ -> []

/// Cycle g100-3b (C1 / D): an ALWAYS ABSENT reference child made present, element 0 of a list (C only).
let copiedViolationTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(Asn1Encoding*string*string) list) : AtcTestFunctor list =
    let selects (target:CopiedViolationTarget) =
        match target with
        | AbsentChildMadePresent | ListElement0 -> lm.lg.atcEmitsCopiedViolationTests
        | ExcludedAlternative _                 -> false
    copiedTestCasesOf selects r lm t encoders

/// Cycle g101-b: a reference node whose CHOICE excludes an alternative, E's violation inside it (C and Ada).
let excludedAlternativeCopiedTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(Asn1Encoding*string*string) list) : AtcTestFunctor list =
    let selects (target:CopiedViolationTarget) =
        match target with
        | AbsentChildMadePresent | ListElement0 -> false
        | ExcludedAlternative _                 -> lm.lg.atcEmitsExcludedAlternativeCopiedTests
    copiedTestCasesOf selects r lm t encoders

/// Coverage cycle 15v (M): the presence flags set against a WITH COMPONENTS mark (AtcVariantChange.MarkViolation: an
/// ALWAYS PRESENT child made absent, an ALWAYS ABSENT child made present), lifted like every variant, so each is built
/// with its start value and writes only at a path that value holds (no node-id lookup, none of the 11c selection
/// pitfalls). The value is invalid by the marks (a mark comes from a top-level WITH COMPONENTS only), so the oracle is
/// the 15h A2 template (emitGuardedConstraintViolationTestCase): the start value must be valid (else the check is
/// skipped, counted), the changed value must be rejected with a nonzero code by the validator and every checked encoder
/// alike (not necessarily the mark's code: a check before it may reject first), and a validator that accepts it fails
/// the test unless Equal says nothing changed (never for a flag change). Static rules as A2: complete start values
/// (completeTestValues), an emitted Equal function. One test per mark variant, on the first start value that has it.
let markViolationTestCases (lm:LanguageMacros) (t:Asn1Type) (encoders:(string*string) list) (soEqualFunc:string option) : AtcTestFunctor list =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName, soEqualFunc with
    | true, Some sIsValidFunc, Some sEqualFunc when completeTestValues lm t ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        let isMark (v:AtcVariant) =
            match v.change with
            | MarkViolation (MadeAbsent | MadePresent)              -> true
            | PresenceFlip | ValueChange | CountChange | Witness    -> false
        let _, starts =
            t.initFunction.automaticTestCases |>
            List.fold (fun (seen:Set<string>, acc) atc ->
                let fresh = atc.variants |> List.filter isMark |> List.distinctBy (fun v -> v.what) |> List.filter (fun v -> not (seen.Contains v.what))
                (fresh |> List.fold (fun (s:Set<string>) v -> s.Add v.what) seen, acc @ (fresh |> List.map (fun v -> atc, v)))) (Set.empty, [])
        starts |>
        List.map (fun (atc, v) ->
            {AtcTestFunctor.guarded = true
             functor = fun idx ->
                let sFuncName = lm.lg.atcOwnTestName (sprintf "constraint_marks_%06d" idx)
                let initStatement = atc.initTestCaseFunc p
                let change = v.applyFnc p
                let arrsVars = initStatement.localVariables @ change.localVariables |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
                let encAmper, _ = gAmber lm t
                let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                let checkedEncodes = encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.guardedViolationEncodeCheck sEncFunc td.programUnit td.typeName sEnc encAmper (testCaseFileOfIndex idx))
                let func_body = lm.atc.emitGuardedConstraintViolationTestCase sFuncName arrsVars td.programUnit td.typeName encAmper initStatement.funcBody bStatic change.funcBody (variantText t sTypeName v) sIsValidFunc checkedEncodes sEqualFunc (testCaseFileOfIndex idx)
                testFunctionParts lm true sFuncName func_body})
    | true, Some _, Some _
    | true, Some _, None
    | true, None, _
    | false, _, _ -> []

/// A node of the type assignment's tree, or of the type assignment its id names (tryFindNode searches only the ids
/// under t's: a node of a referenced type assignment reached through a plain reference keeps that one's ids).
let private findNodeAnywhere (r:DAst.AstRoot) (t:Asn1Type) (id:ReferenceToType) =
    match tryFindNode id t with
    | Some n -> Some n
    | None   ->
        match id.ToScopeNodeList with
        | MD md :: TA ta :: _ -> tryFindTypeAssignment r md ta |> Option.bind (fun ts -> tryFindNode id ts.Type)
        | _                   -> None

/// Coverage cycle 15v (W): a violation of a string node's own constraints (11c's values for that node: size, alphabet)
/// written at a witness of the node in a start value (AtcVariantChange.Witness, built with the value: the path holds
/// the node, through CHOICE alternatives, OPTIONAL children, SEQUENCE OF element 0, references with several sites),
/// for the nodes where master's 11c places no violation for this type assignment. Only violations of the node alone
/// (no context, selection or alternative), CheckedOnly (no NONE selector / enum item), that write no storage the start
/// value did not (not grows: no C string without its NUL). The node's own constraint violated makes the whole value
/// invalid, so the oracle is the 15h A2 template, as markViolationTestCases; one test per node and violation.
let witnessViolationTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) (encoders:(string*string) list) (soEqualFunc:string option) : AtcTestFunctor list =
    let isValidFuncName = t.isValidFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsConstraintViolationTests, isValidFuncName, soEqualFunc with
    | true, Some sIsValidFunc, Some sEqualFunc when completeTestValues lm t ->
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        let atcs = t.initFunction.automaticTestCases
        // the nodes master's 11c places a violation on for t (its own fit predicate)
        let placed =
            constraintViolations r lm false (uniqueReferenceSites r t) p.accessPath t |>
            List.filter (fun v -> v.placement = InOrder && atcs |> List.exists (violationFits false t v)) |>
            List.map (fun v -> v.nodeId) |> Set.ofList
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        let ownOnly (node:Asn1Type) (cv:ConstraintViolation) =
            match cv.encoding with
            | CheckedOnly                           ->
                cv.nodeId = node.id && cv.placement = InOrder && not cv.grows && cv.contextNodes.IsEmpty &&
                cv.presentChildren.IsEmpty && not cv.inAlternative
            | InvalidEnumItem _ | InvalidSelector _ -> false
        atcs |>
        List.collect (fun atc ->
            atc.variants |>
            List.filter (fun w ->
                match w.change with
                | Witness                                                   -> not (placed.Contains w.nodeId)
                | MarkViolation _ | PresenceFlip | ValueChange | CountChange -> false) |>
            List.collect (fun w ->
                match findNodeAnywhere r t w.nodeId with
                | None      -> []
                | Some node ->
                    constraintViolations r lm false Set.empty (w.nodeScope p).accessPath node |>
                    List.filter (ownOnly node) |>
                    List.map (fun cv -> atc, w, cv))) |>
        List.distinctBy (fun (_, w, cv) -> w.nodeId, cv.what) |>
        List.map (fun (atc, w, cv) ->
            {AtcTestFunctor.guarded = true
             functor = fun idx ->
                let sFuncName = lm.lg.atcOwnTestName (sprintf "constraint_witness_%06d" idx)
                let initStatement = atc.initTestCaseFunc p
                let arrsVars = initStatement.localVariables @ cv.localVariables |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
                let encAmper, _ = gAmber lm t
                let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
                let checkedEncodes = encoders |> List.map (fun (sEncFunc, sEnc) -> lm.atc.guardedViolationEncodeCheck sEncFunc td.programUnit td.typeName sEnc encAmper (testCaseFileOfIndex idx))
                // the text goes into a comment and a string literal
                let sWhat = (variantText t sTypeName w) + " " + cv.what.Replace("\"", "'").Replace("\\", "/").Replace("*/", "* /")
                let func_body = lm.atc.emitGuardedConstraintViolationTestCase sFuncName arrsVars td.programUnit td.typeName encAmper initStatement.funcBody bStatic cv.setInvalid sWhat sIsValidFunc checkedEncodes sEqualFunc (testCaseFileOfIndex idx)
                testFunctionParts lm true sFuncName func_body})
    | true, Some _, Some _
    | true, Some _, None
    | true, None, _
    | false, _, _ -> []

/// Coverage step 14j (task 0): IsConstraintValid of a type assignment without a test of its own (no encoding tested,
/// e.g. ACN parameters with -ACN only: no ACN codec, so no _enc_dec test calls it, and a parent whose validator does not
/// call an AlwaysValid child leaves it never executed). One test per type assignment: every automatic test value must be
/// valid (they are ASN.1-valid by construction).
let validityTestCases (lm:LanguageMacros) (t:Asn1Type) =
    match lm.lg.atcEmitsValidityTests, t.isValidFunction |> Option.bind (fun f -> f.funcName), t.initFunction.automaticTestCases with
    | true, Some sIsValidFunc, (_::_ as atcs) ->
        [fun idx ->
            let sFuncName = sprintf "test_case_valid_%06d" idx
            let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
            let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
            let encAmper, _ = gAmber lm t
            let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
            let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
            let parts =
                atcs |> List.mapi (fun i atc ->
                    let initStatement = atc.initTestCaseFunc p
                    let sWhat = sprintf "%s: automatic test value %d" sTypeName (i + 1)
                    initStatement.localVariables, lm.atc.validityCheck td.programUnit encAmper initStatement.funcBody sWhat sIsValidFunc)
            let arrsVars = parts |> List.collect fst |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
            let func_body = lm.atc.emitValidityTestCase sFuncName arrsVars td.programUnit td.typeName encAmper bStatic sIsValidFunc (parts |> List.map snd)
            (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)]
    | true, Some _, []
    | true, None, _
    | false, _, _ -> []

/// Coverage cycle 15l: the init value of a type assignment must be accepted by its own validator. One test per type
/// assignment that has an init function and a validator (every one, tested or not): call the init function (C
/// T_Initialize, Ada T_Init), then IsConstraintValid must return TRUE / Success with error code 0. childInitCalls: the
/// children's init functions the test also calls (Ada, type assignments without a tested encoding: no other test calls
/// them; they are call-only, their values are checked through the parent's value). soEqualFunc (round 2, used by C):
/// the Equal function, when emitted: a second object filled with another pattern is initialised too and must compare
/// equal (the init value must not depend on prior memory).
let initValidityTestCases (lm:LanguageMacros) (t:Asn1Type) (sInitFunc:string) (sIsValidFunc:string) (soEqualFunc:string option) (childInitCalls:DummyInitCall list) =
    [fun idx ->
        let sFuncName = sprintf "test_case_init_%06d" idx
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let encAmper, initAmper = gAmber lm t
        let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
        let arrsChildInitCalls =
            childInitCalls |>
            List.map (fun c ->
                // the dummy statements' type name is qualified by its package (Ada): the call names that package
                let sPkg, sType =
                    match c.sTypeName.LastIndexOf '.' with
                    | i when i > 0 -> c.sTypeName.Substring(0, i), c.sTypeName.Substring(i + 1)
                    | _            -> c.sProgramUnit, c.sTypeName
                lm.atc.initValidityChildCall sPkg sType c.sFuncName)
        let func_body = lm.atc.emitInitValidityTestCase sFuncName td.programUnit td.typeName encAmper initAmper bStatic sInitFunc sIsValidFunc soEqualFunc arrsChildInitCalls
        (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)]

/// Coverage cycle 15o: one more round trip of a tested encoding (uPER, ACN) of a type assignment: the first automatic
/// test value that holds a SEQUENCE OF of minimum size 0 (with elements), with every such list empty
/// (AutomaticTestCase.emptied for uPER, emptiedAcn for ACN, then isTestVaseValid). Master's
/// automatic values never hold an empty list of minimum size 0 (DAstInitialize.seqOfCase_aux: no size-0 value), so the
/// decode sweep never reached the length fields of their maximum-size values (PUS-C S3 / S15). The emptied value is
/// not an automatic test value (no other test takes it), and the tests come after all other tests, so the existing
/// ones and their names do not change. Guarded by the generated validator (an emptied list can violate a constraint
/// the generator does not see, e.g. a WITH COMPONENTS union).
let emptiedListTestCases (r:DAst.AstRoot) (lm:LanguageMacros) (e:Asn1Encoding) (t:Asn1Type) (sIsValidFunc:string) : AtcTestFunctor list =
    // round 2: with ACN the value and its emptied value must be accepted by the type's isTestVaseValid and by its
    // resolved type's: the wrapper of a plain alias accepts every value (AcnReference, q/issues.md Issue 291), and R-ACN
    // keeps an emptied value consistent only when the value it comes from is
    let acnValid (atc:AutomaticTestCase) =
        match e, t.acnEncFunction with
        | Asn1Encoding.ACN, Some acnEnc -> acnEnc.isTestVaseValid atc && (t.ActualType.acnEncFunction |> Option.forall (fun f -> f.isTestVaseValid atc))
        | Asn1Encoding.ACN, None        -> false
        | (Asn1Encoding.UPER | Asn1Encoding.XER | Asn1Encoding.BER), _ -> true
    // round 2: uPER takes the value without ACN logic (emptied), ACN the value consistent by construction
    // (emptiedAcn, rule R-ACN); the isTestVaseValid filter stays as an extra
    let emptiedOf (atc:AutomaticTestCase) =
        match e with
        | Asn1Encoding.ACN                                      -> atc.emptiedAcn
        | Asn1Encoding.UPER | Asn1Encoding.XER | Asn1Encoding.BER -> atc.emptied
    let chosen =
        t.initFunction.automaticTestCases |>
        List.indexed |>
        List.tryPick (fun (i, atc) ->
            match acnValid atc with
            | true  -> emptiedOf atc |> Option.filter acnValid |> Option.map (fun em -> (i, em))
            | false -> None)
    match lm.lg.atcEmitsEmptiedListTests, e, chosen with
    | true, (Asn1Encoding.UPER | Asn1Encoding.ACN), Some (i, em) ->
        [{AtcTestFunctor.guarded = true
          functor = fun idx ->
            let sFuncName = lm.lg.atcOwnTestName (sprintf "emptied_%A_%06d" e idx)
            let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
            let initStatement = em.initTestCaseFunc p
            let arrsVars = initStatement.localVariables |> List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
            let encAmper, _ = gAmber lm t
            let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
            let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
            let soEncDecPrefix = if isAmbiguousTypeFunc (atcAmbiguousTypeNames r) (td.typeName + "_enc_dec") then Some (lm.lg.atcQualifiedFuncName (td.programUnit + "_auto_tcs") "") else None
            // the encode / decode test of the same encoding that round-trips the value it comes from (the k-th one of
            // the type: printAllTestCasesAndTestCaseRunner emits one per value its isTestVaseValid accepts)
            let k =
                t.initFunction.automaticTestCases |> List.take (i + 1) |>
                List.filter (fun atc -> e <> Asn1Encoding.ACN || (t.acnEncFunction |> Option.exists (fun f -> f.isTestVaseValid atc))) |>
                List.length
            let sWhat = sprintf "automatic test value %d (the value of %s test %d of the type) with every SEQUENCE OF of minimum size 0 empty" (i + 1) (sprintf "%A" e) k
            let func_body = lm.atc.emitEmptiedListTestCase sFuncName arrsVars td.programUnit td.typeName encAmper (GetEncodingString lm e) initStatement.funcBody bStatic sIsValidFunc sWhat (testCaseFileOfIndex idx) soEncDecPrefix
            testFunctionParts lm true sFuncName func_body}]
    | true, (Asn1Encoding.UPER | Asn1Encoding.ACN), None
    | true, (Asn1Encoding.XER | Asn1Encoding.BER), _
    | false, _, _ -> []

/// Coverage step 14d: values whose ACN fields disagree. A variant that writes another test value at one node
/// (AtcVariant.replaces) of an ACN-valid automatic test value, after which the value is no longer ACN-valid
/// (isTestVaseValid: the consumers of an ACN field disagree, e.g. CHOICEs sharing a determinant select different
/// alternatives, or sizes / presences differ), must be rejected by the ACN encoder with a nonzero error code. One test
/// per such variant (each description once).
/// Coverage cycle 15h (Issue 144, George: Q2 = A): every such test checks its prediction at run time. When the encoder
/// accepts the value, the value must round-trip (decode, Equal both ways, the same bits when encoded again): then the
/// fields agreed after all (a decoded value is consistent, and Equal compares every presence flag, size and alternative),
/// so the test misjudged the value and its check is skipped (printed, counted); any other outcome fails as before. No
/// test that passes on master can fail. Needs the ACN decoder and Equal (-atc implies -equal); without them, master's
/// test.
let inconsistentValueTestCases (lm:LanguageMacros) (t:Asn1Type) (sEncFunc:string) (sEnc:string) : AtcTestFunctor list =
    match lm.lg.atcEmitsConstraintViolationTests, t.acnEncFunction with
    | true, Some acnEnc ->
        let soDecFunc, sEqualFunc =
            match t.acnDecFunction |> Option.bind (fun f -> f.funcName), t.equalFunction.isEqualFuncName with
            | Some sDec, Some sEq -> Some sDec, sEq
            | Some _, None
            | None, _             -> None, ""
        let bDeduced = Asn1AcnAstUtilFunctions.isLiveDeduced t.toAsn1AcnAst
        let atcs = t.initFunction.automaticTestCases |> List.toArray
        let under (node:ReferenceToType) (id:ReferenceToType) =
            let a, b = node.ToScopeNodeList, id.ToScopeNodeList
            a.Length <= b.Length && List.take a.Length b = a
        // the start value's map with the node's subtree replaced by the written test value's map
        let changedMap (atc:AutomaticTestCase) (node:ReferenceToType, written:Map<ReferenceToType, TestCaseValue>) =
            written |> Map.fold (fun (m:Map<ReferenceToType, TestCaseValue>) k v -> m.Add (k, v)) (atc.testCaseTypeIDsMap |> Map.filter (fun k _ -> not (under node k)))
        let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let encAmper, _ = gAmber lm t
        let bStatic = match t.ActualType.Kind with Integer _ | Enumerated(_) -> false | _ -> true
        let sTypeName = t.id.tasInfo |> Option.map (fun ti -> ti.tasName) |> Option.defaultValue td.typeName
        let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
        atcs |> Array.toList |> List.indexed |>
        List.filter (fun (_, atc) -> acnEnc.isTestVaseValid atc) |>
        List.collect (fun (i, atc) ->
            startVariants t atcs i atc |>
            List.choose (fun v ->
                let replaces =
                    match v.usedBy with
                    | EqualityAndInconsistency
                    | InconsistencyAndEquality -> v.replaces
                    | EqualityOnly
                    | EqualityOnlyAndReflexive -> None
                replaces |>
                Option.bind (fun replaced ->
                    match acnEnc.isTestVaseValid {atc with testCaseTypeIDsMap = changedMap atc replaced} with
                    | true  -> None
                    | false -> Some (atc, v)))) |>
        List.distinctBy (fun (_, v) -> v.what) |>
        List.map (fun (atc, v) ->
            {AtcTestFunctor.guarded = soDecFunc.IsSome
             functor = fun idx ->
                let sFuncName = sprintf "test_case_inconsistent_%06d" idx
                let initStatement = atc.initTestCaseFunc p
                let change = v.applyFnc p
                let arrsVars =
                    initStatement.localVariables @ change.localVariables |>
                    List.map lm.lg.getLocalVariableDeclaration |> Seq.distinct |> Seq.toList
                let func_body = lm.atc.emitInconsistentValueTestCase sFuncName arrsVars td.programUnit td.typeName encAmper initStatement.funcBody bStatic change.funcBody (variantText t sTypeName v) sEncFunc sEnc soDecFunc sEqualFunc bDeduced (testCaseFileOfIndex idx)
                testFunctionParts lm soDecFunc.IsSome sFuncName func_body})
    | true, None
    | false, _ -> []

/// One automatic test per ENUMERATED type assignment whose ACN item values leave a
/// gap: the ACN decoder must reject a stream that holds the smallest unused code
/// (AcnEnum.createInvalidCodeStream), which executes its default arm.
let invalidStreamTestCases (lm:LanguageMacros) (e:Asn1Encoding) (t:Asn1Type) =
    let decFuncName = t.acnDecFunction |> Option.bind (fun f -> f.funcName)
    match lm.lg.atcEmitsInvalidStreamTests, e, t.Kind, decFuncName with
    | true, Asn1Encoding.ACN, Enumerated en, Some sDecFunc ->
        match en.acnInvalidCodeStream with
        | None    -> []
        | Some st ->
            [fun idx ->
                let sFuncName = sprintf "test_case_invalid_stream_%A_%06d" e idx
                let td = lm.lg.getTypeDefinition t.FT_TypeDefinition
                let arrsVars = st.localVariables |> List.map(fun lv -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct |> Seq.toList
                let func_body = lm.atc.emitInvalidStreamTestCase sFuncName arrsVars td.programUnit td.typeName (GetEncodingString lm e) st.codeVarName st.codeVarType st.code st.encodeStatement sDecFunc
                (emitTestCaseAsFunc_h lm sFuncName, func_body, invokeTestCaseAsFunc lm sFuncName)]
    | _ -> []

/// cycle i379: whether the automatic tests may compare with the type assignment's _Equal: generated and in the -icdPdus
/// closure (emitted = callersSet), also when an explicit -equal prints every _Equal (GenerateFiles.equalPrinted)
let equalEmitted (r:DAst.AstRoot) (emitted:FunctionType -> bool) =
    match r.args.equalFunctions with
    | NoEqualFunctions -> false
    | EqualFunctionsForAutomaticTests | EqualFunctionsRequested -> emitted EqualFunctionType

let asn1EncodingMapping = function
    | UPER  -> UperEncDecFunctionType
    | ACN   -> AcnEncDecFunctionType 
    | BER   -> BerEncDecFunctionType 
    | XER   -> XerEncDecFunctionType 

let printAllTestCasesAndTestCaseRunner (r:DAst.AstRoot) (lm:LanguageMacros) outDir =
    let ambiguousTypeNames = atcAmbiguousTypeNames r
    let declaredChoices = declaredChoiceTypes r lm
    // Invalid-value tests follow all other tests, so the names of the existing ones do not change.
    let invalidValueFunctors = ResizeArray<int -> string*string*string>()
    // Invalid-stream tests come last, after the invalid-value tests.
    let invalidStreamFunctors = ResizeArray<int -> string*string*string>()
    let validFunctors =
        seq {
            for m in r.Files |> List.collect(fun f -> f.Modules) do
                for e in r.args.encodings do
                    for t in m.TypeAssignments do
                        let encDecTestFunc = t.Type.getEncDecTestFunc e
                        match encDecTestFunc with
                        | Some _    ->
                            let hasEncodeFunc = e <> Asn1Encoding.ACN ||  hasAcnEncodeFunction t.Type.acnEncFunction t.Type.acnParameters t.Type.id.tasInfo
                            let typeAssignmentInfo = t.Type.id.tasInfo.Value
                            let f cl = {Caller.typeId = typeAssignmentInfo; funcType = cl}
                            let requiresTestCaseFunc = r.callersSet |> Set.contains (f (asn1EncodingMapping e))
                            if hasEncodeFunc && requiresTestCaseFunc  then
                                let isTestCaseValid atc =
                                    match t.Type.acnEncFunction with
                                    | None  -> false
                                    |Some ancEncFnc -> ancEncFnc.isTestVaseValid atc
                                let atcsToUse =
                                    let allAtcs = t.Type.initFunction.automaticTestCases
                                    if e = Asn1Encoding.XER && lm.lg.isObjectOriented then
                                        let sizeOf (atc:AutomaticTestCase) =
                                            atc.testCaseTypeIDsMap
                                            |> Map.toList
                                            |> List.sumBy (fun (_, tcv) -> match tcv with TcvSizeableTypeValue n -> n | _ -> 0I)
                                        match allAtcs with
                                        | [] -> []
                                        | _  ->
                                            let minSize = allAtcs |> List.map sizeOf |> List.min
                                            allAtcs |> List.filter (fun atc -> sizeOf atc = minSize)
                                    else
                                        allAtcs
                                let usedAtcs = atcsToUse |> List.filter (fun atc -> e <> Asn1Encoding.ACN || (isTestCaseValid atc))
                                invalidValueFunctors.AddRange (invalidValueTestCases lm e t.Type usedAtcs)
                                invalidStreamFunctors.AddRange (invalidStreamTestCases lm e t.Type)
                                for atc in atcsToUse do
                                    let testCaseIsValid = e <> Asn1Encoding.ACN || (isTestCaseValid atc)
                                    if testCaseIsValid then
                                        let generateTcFun idx =
                                            let p = {CodegenScope.modName = ToC "MainProgram"; accessPath = AccessPath.valueEmptyPath "tc_data"}
                                            let initStatement = atc.initTestCaseFunc p
                                            let dummyInitStatementsNeededForStatementCoverage = (emitDummyInitStatementsNeededForStatementCoverage ambiguousTypeNames lm t.Type)//t.Type.initFunction.initFuncName

                                            PrintAutomaticTestCase r lm e initStatement.funcBody initStatement.localVariables  m t.Type ((lm.lg.getTypeDefinition t.Type.FT_TypeDefinition).programUnit) ((lm.lg.getTypeDefinition t.Type.FT_TypeDefinition).typeName) idx dummyInitStatementsNeededForStatementCoverage
                                        yield generateTcFun
                        | None  -> ()
                    for v in m.ValueAssignments do

                        let encDecTestFunc, typeModName, tasName =
                            match v.Type.Kind with
                            | ReferenceType   ref ->
                                ref.resolvedType.getEncDecTestFunc e, (ToC ref.baseInfo.modName.Value), tasTypeName r lm ref.baseInfo.modName.Value ref.baseInfo.tasName.Value
                            | _                  -> v.Type.getEncDecTestFunc e,  (ToC m.Name.Value), lm.lg.getLongTypedefName v.Type.typeDefinitionOrReference
                        match encDecTestFunc with
                        | Some _    ->
                            let generateTcFun idx =
                                let dummyInitStatementsNeededForStatementCoverage = (emitDummyInitStatementsNeededForStatementCoverage ambiguousTypeNames lm v.Type)
                                PrintValueAssignmentAsTestCase r lm e v m typeModName tasName (*(getTypeDecl r (ToC m.Name.Value) l v )*)  idx dummyInitStatementsNeededForStatementCoverage
                            yield generateTcFun
                        | None         -> ()
        } |> Seq.toList
    // Coverage cycle 15h (A2): the guarded violation tests come after all other tests, so the names of the existing ones
    // do not change.
    let guardedViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle 15n: the violations placed after all other tests (C unterminated strings), in the order of the
    // type assignments, tested ones (with their checked encoders) and untested ones (none) as the 11c tests.
    let afterAllViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle 15p: violations of reference sites' own constraints and master's violations behind alias roots,
    // appended after every other test (so every existing test keeps its name), in the order of the type assignments.
    let appendedViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle 15v: violations of WITH COMPONENTS marks built with the value (markViolationTestCases), in a group
    // of their own after the 15p tests, in the order of the type assignments
    let markViolationFunctors = ResizeArray<AtcTestFunctor>()
    // ... then the string violations at witnesses (witnessViolationTestCases)
    let witnessViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle g100-3a (F): the highest character outside an alphabet (constraintViolationTestCases ...
    // AfterCycle15y), in the g100 group after the 15y tests, in the order of the type assignments
    let topCharViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle g100-3b (C1 / D): invalid values of referenced type assignments copied into the value
    // (copiedViolationTestCases), in the g100 group after the trailing-bits tests, in the order of the type assignments
    let copiedViolationFunctors = ResizeArray<AtcTestFunctor>()
    // Coverage cycle g101-b: ... then the copied violations inside an alternative a reference site excludes
    // (excludedAlternativeCopiedTestCases), after every g100-3b test (so each keeps its name), in the same order
    let excludedAlternativeFunctors = ResizeArray<AtcTestFunctor>()
    // Constraint-violation tests (coverage step 11c) come last, one set per type assignment with automatic tests.
    let constraintFunctors =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let tested (e:Asn1Encoding) =
                    let typeAssignmentInfo = t.Type.id.tasInfo.Value
                    (t.Type.getEncDecTestFunc e).IsSome &&
                    r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = asn1EncodingMapping e}
                let encoders =
                    r.args.encodings |>
                    List.choose (fun e ->
                        match e with
                        | Asn1Encoding.UPER when tested e ->
                            t.Type.uperEncFunction.funcName |> Option.map (fun f -> (f, GetEncodingString lm e))
                        | Asn1Encoding.ACN when tested e && hasAcnEncodeFunction t.Type.acnEncFunction t.Type.acnParameters t.Type.id.tasInfo ->
                            t.Type.acnEncFunction |> Option.bind (fun f -> f.funcName) |> Option.map (fun f -> (f, GetEncodingString lm e))
                        | Asn1Encoding.UPER | Asn1Encoding.ACN | Asn1Encoding.XER | Asn1Encoding.BER -> None)
                // the test functions of a tested type assignment call its Equal (EncodeDecodeTestCase)
                match r.args.encodings |> List.exists tested with
                | true  ->
                    guardedViolationFunctors.AddRange (guardedConstraintViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName OwnSelectorInInvalidValueTests)
                    afterAllViolationFunctors.AddRange (plainTests (constraintViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName OwnSelectorInInvalidValueTests AfterAllTests))
                    appendedViolationFunctors.AddRange (appendedViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName OwnSelectorInInvalidValueTests)
                    markViolationFunctors.AddRange (markViolationTestCases lm t.Type encoders t.Type.equalFunction.isEqualFuncName)
                    witnessViolationFunctors.AddRange (witnessViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName)
                    topCharViolationFunctors.AddRange (plainTests (constraintViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName OwnSelectorInInvalidValueTests AfterCycle15y))
                    // cycle g100-3b review r1: the copied tests check every tested encoding's checked encoder, XER included
                    let copiedEncoders =
                        r.args.encodings |>
                        List.choose (fun e ->
                            let xerFuncName =
                                match t.Type.xerEncFunction with
                                | XerFunction f     -> f.funcName
                                | XerFunctionDummy  -> None
                            match e with
                            | Asn1Encoding.XER when tested e -> xerFuncName |> Option.map (fun f -> (e, f, GetEncodingString lm e))
                            | Asn1Encoding.UPER | Asn1Encoding.ACN ->
                                encoders |> List.tryFind (fun (_, sEnc) -> sEnc = GetEncodingString lm e) |> Option.map (fun (f, sEnc) -> (e, f, sEnc))
                            | Asn1Encoding.XER | Asn1Encoding.BER -> None)
                    copiedViolationFunctors.AddRange (copiedViolationTestCases r lm t.Type copiedEncoders)
                    excludedAlternativeFunctors.AddRange (excludedAlternativeCopiedTestCases r lm t.Type copiedEncoders)
                    yield! constraintViolationTestCases r lm t.Type encoders t.Type.equalFunction.isEqualFuncName OwnSelectorInInvalidValueTests InOrder
                | false -> () ]
    // Equal tests with two different values (coverage step 14a) come after them.
    let equalityFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let tested (e:Asn1Encoding) =
                    let typeAssignmentInfo = t.Type.id.tasInfo.Value
                    (t.Type.getEncDecTestFunc e).IsSome &&
                    r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = asn1EncodingMapping e}
                match r.args.encodings |> List.exists tested with
                | true  -> yield! equalityVariantTestCases lm declaredChoices MasterEqualSet t.Type
                | false -> () ]
    // Values whose ACN fields disagree (coverage step 14d), the ACN encoder of each type assignment tested with ACN.
    let inconsistentFunctors =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let testedAcn =
                    r.args.encodings |> List.contains Asn1Encoding.ACN &&
                    (t.Type.getEncDecTestFunc Asn1Encoding.ACN).IsSome &&
                    r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = asn1EncodingMapping Asn1Encoding.ACN} &&
                    hasAcnEncodeFunction t.Type.acnEncFunction t.Type.acnParameters t.Type.id.tasInfo
                match testedAcn, t.Type.acnEncFunction |> Option.bind (fun f -> f.funcName) with
                | true, Some sEncFunc -> yield! inconsistentValueTestCases lm t.Type sEncFunc (GetEncodingString lm Asn1Encoding.ACN)
                | true, None
                | false, _ -> () ]
    // An encoding of the type assignment is tested (an encode / decode test function is emitted for it): the 14j
    // predicate, shared by the untested-type tests and the 15l init tests.
    let hasTestedEncoding (t:TypeAssignment) =
        let typeAssignmentInfo = t.Type.id.tasInfo.Value
        let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
        let tested (e:Asn1Encoding) = (t.Type.getEncDecTestFunc e).IsSome && emitted (asn1EncodingMapping e)
        r.args.encodings |> List.exists tested
    // Type assignments without a test of their own (coverage step 14j task 0): no encoding is tested (e.g. ACN
    // parameters with -ACN only), so no test calls their validator or Equal. Their validity test, constraint violations
    // (no encoder to check) and Equal variants come after all other tests, so the names of the existing ones do not change.
    let untestedFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                match hasTestedEncoding t with
                | true  -> ()
                | false ->
                    match emitted IsValidFunctionType with
                    | true  ->
                        yield! plainTests (validityTestCases lm t.Type)
                        let soEqualFunc =
                            match equalEmitted r emitted with
                            | true  -> t.Type.equalFunction.isEqualFuncName
                            | false -> None
                        guardedViolationFunctors.AddRange (guardedConstraintViolationTestCases r lm t.Type [] soEqualFunc OwnSelectorInViolationTests)
                        afterAllViolationFunctors.AddRange (plainTests (constraintViolationTestCases r lm t.Type [] soEqualFunc OwnSelectorInViolationTests AfterAllTests))
                        appendedViolationFunctors.AddRange (appendedViolationTestCases r lm t.Type [] soEqualFunc OwnSelectorInViolationTests)
                        markViolationFunctors.AddRange (markViolationTestCases lm t.Type [] soEqualFunc)
                        witnessViolationFunctors.AddRange (witnessViolationTestCases r lm t.Type [] soEqualFunc)
                        topCharViolationFunctors.AddRange (plainTests (constraintViolationTestCases r lm t.Type [] soEqualFunc OwnSelectorInViolationTests AfterCycle15y))
                        copiedViolationFunctors.AddRange (copiedViolationTestCases r lm t.Type [])
                        excludedAlternativeFunctors.AddRange (excludedAlternativeCopiedTestCases r lm t.Type [])
                        yield! plainTests (constraintViolationTestCases r lm t.Type [] soEqualFunc OwnSelectorInViolationTests InOrder)
                    | false -> ()
                    match equalEmitted r emitted with
                    | true  -> yield! equalityVariantTestCases lm declaredChoices MasterEqualSet t.Type
                    | false -> () ]
    // Coverage cycle 15l: the init value of every type assignment that has an init function and a validator must be
    // valid. After all other tests, so the names of the existing ones do not change. Also generated without an encoding
    // flag (every type assignment is then untested and calls its children's init functions in Ada).
    let initFunctors : AtcTestFunctor list =
        match lm.lg.atcEmitsInitValidityTests with
        | false -> []
        | true  ->
            [ for m in r.Files |> List.collect(fun f -> f.Modules) do
                for t in m.TypeAssignments do
                    let typeAssignmentInfo = t.Type.id.tasInfo.Value
                    let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                    let sIsValidFunc = t.Type.isValidFunction |> Option.bind (fun f -> f.funcName)
                    match emitted InitFunctionType, t.Type.initFunction.initProcedure, emitted IsValidFunctionType, sIsValidFunc with
                    | true, Some initProc, true, Some sIsValidFunc ->
                        let childInitCalls =
                            match lm.lg.atcInitTestCallsChildInits && not (hasTestedEncoding t) with
                            | true  ->
                                dummyInitCalls ambiguousTypeNames lm t.Type |>
                                List.filter (fun c -> c.sFuncName <> initProc.funcName)
                            | false -> []
                        let soEqualFunc =
                            match equalEmitted r emitted with
                            | true  -> t.Type.equalFunction.isEqualFuncName
                            | false -> None
                        yield! plainTests (initValidityTestCases lm t.Type initProc.funcName sIsValidFunc soEqualFunc childInitCalls)
                    | true, Some _, true, None
                    | true, Some _, false, _
                    | true, None, _, _
                    | false, _, _, _ -> () ]
    // Coverage cycle 15o: the emptied values of the tested type assignments (emptiedListTestCases), after all other
    // tests, so the names of the existing ones do not change; in the order of the encode / decode tests
    let emptiedFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for e in r.args.encodings do
                for t in m.TypeAssignments do
                    let typeAssignmentInfo = t.Type.id.tasInfo.Value
                    let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                    let tested =
                        (t.Type.getEncDecTestFunc e).IsSome && emitted (asn1EncodingMapping e) &&
                        (e <> Asn1Encoding.ACN || hasAcnEncodeFunction t.Type.acnEncFunction t.Type.acnParameters t.Type.id.tasInfo)
                    match tested && emitted IsValidFunctionType, t.Type.isValidFunction |> Option.bind (fun f -> f.funcName) with
                    | true, Some sIsValidFunc   -> yield! emptiedListTestCases r lm e t.Type sIsValidFunc
                    | true, None
                    | false, _                  -> () ]
    // Coverage cycle 15o round 2: the Equal checks of the emptied lists (CountChange variants), new tests after all
    // other tests, for the type assignments whose test_case_unequal_* tests are emitted (tested, or untested with an
    // emitted Equal), in their order
    let countFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                match hasTestedEncoding t || (equalEmitted r emitted) with
                | true  -> yield! equalityVariantTestCases lm declaredChoices CountEqualSet t.Type
                | false -> () ]
    // Coverage cycle 15v: the Equal checks of the ALWAYS ABSENT children made present (MarkEqualSet), for the type
    // assignments of countFunctors, in their order
    let markEqualFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                match hasTestedEncoding t || (equalEmitted r emitted) with
                | true  -> yield! equalityVariantTestCases lm declaredChoices MarkEqualSet t.Type
                | false -> () ]
    // Coverage cycle 15v: its tests, a group of their own after the 15p tests (each kind after the kinds before it, so
    // every kind keeps the names of the kinds before it)
    let cycle15vTests = markEqualFunctors @ List.ofSeq markViolationFunctors @ List.ofSeq witnessViolationFunctors
    // Coverage cycle 15y: Equal TRUE for the same value written twice (sameValueEqualTestCases), for the type
    // assignments without a tested encoding whose Equal is emitted (those of the 14j Equal variants); a group of its own
    // after the 15v tests, so every existing test keeps its name and its file
    let cycle15yTests : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                match hasTestedEncoding t, equalEmitted r emitted, t.Type.equalFunction.isEqualFuncName with
                | false, true, Some sEqualFunc -> yield! sameValueEqualTestCases lm t.Type sEqualFunc
                | false, true, None
                | false, false, _
                | true, _, _                   -> () ]
    // Coverage cycle g100-3a (E): the trailing-bits Equal test of every variable-size BIT STRING type assignment whose
    // Equal is emitted (tested, or untested with an emitted Equal: the type assignments of countFunctors), in their order
    let trailingBitsFunctors : AtcTestFunctor list =
        [ for m in r.Files |> List.collect(fun f -> f.Modules) do
            for t in m.TypeAssignments do
                let typeAssignmentInfo = t.Type.id.tasInfo.Value
                let emitted ft = r.callersSet |> Set.contains {Caller.typeId = typeAssignmentInfo; funcType = ft}
                match hasTestedEncoding t || (equalEmitted r emitted), t.Type.equalFunction.isEqualFuncName with
                | true, Some sEqualFunc -> yield! trailingBitsEqualTestCases lm t.Type sEqualFunc
                | true, None
                | false, _              -> () ]
    // Coverage cycle g100-3a / g100-3b: its tests, a group of their own after the 15y tests (F, then E, then the copied
    // violations: each kind after the kinds before it), so every existing test keeps its name and its file; cycle g101-b:
    // its copied violations last
    let cycleG100Tests = List.ofSeq topCharViolationFunctors @ trailingBitsFunctors @ List.ofSeq copiedViolationFunctors @ List.ofSeq excludedAlternativeFunctors
    let allTests = plainTests (validFunctors @ List.ofSeq invalidValueFunctors @ List.ofSeq invalidStreamFunctors @ constraintFunctors) @ equalityFunctors @ inconsistentFunctors @ untestedFunctors @ List.ofSeq guardedViolationFunctors @ List.ofSeq afterAllViolationFunctors @ initFunctors @ emptiedFunctors @ countFunctors @ List.ofSeq appendedViolationFunctors @ cycle15vTests @ cycle15yTests @ cycleG100Tests
    let tcFunctors = allTests |> List.map (fun x -> x.functor)
    let bSkips = allTests |> List.exists (fun x -> x.guarded)
    let invalidStreamFunctorCount = invalidStreamFunctors.Count
    let maxTestCasesPerFile = double atcTestsPerFile
    let nMaxTestCasesPerFile = int maxTestCasesPerFile

    // cycle 15p round 3 (P5): the appended tests start a file of their own (fileIndexOf); cycle 15v: each appended
    // group does (cycle 15y: a third group; cycle g100-3a: a fourth)
    let filesOf (n:int) = int (Math.Ceiling( (double n) / maxTestCasesPerFile))
    let appendedGroupSizes = [appendedViolationFunctors.Count; cycle15vTests.Length; cycle15yTests.Length; cycleG100Tests.Length]
    let nBefore = tcFunctors.Length - List.sum appendedGroupSizes
    let groups, nFiles =
        appendedGroupSizes |>
        List.fold (fun (acc, (first, files)) n ->
            match n with
            | 0 -> (acc, (first, files))
            | _ -> (acc @ [(first, files)], (first + n, files + filesOf n))) ([], (nBefore + 1, filesOf nBefore)) |>
        fun (acc, (_, files)) -> acc, files
    appendedTestGroups <- groups

    let printTestCaseFileDef       =         lm.atc.printTestCaseFileDef
    let printTestCaseFileBody      =         lm.atc.printTestCaseFileBody

    let arrsSrcTstFiles, arrsHdrTstFiles =
        [1 .. nFiles] |>
        List.map (fun fileIndex ->
            let testCaseFileName = sprintf "test_case_%03d" fileIndex
            testCaseFileName + "." + lm.lg.BodyExtension, testCaseFileName + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension) |>
        List.unzip

    let fileHasGuardedTests (fileIndex:int) =
        allTests |> List.indexed |> List.exists (fun (i, x) -> x.guarded && fileIndexOf (i + 1) = fileIndex)

    [1 .. nFiles] |>
    List.iter (fun fileIndex ->
        let arrsTestFunctionDefs, arrsTestFunctionBodies,_ =
            tcFunctors |>
            Seq.mapi (fun i f -> i+1,f) |>
            Seq.filter(fun (i,_) -> fileIndexOf i = fileIndex) |>
            Seq.map(fun (i, fnc) -> fnc i) |>
            Seq.toList |> List.unzip3


        let testCaseFileName = sprintf "test_case_%03d" fileIndex

        // Invalid-stream tests write the stream with the ACN runtime.
        let rtlUnits =
            match invalidStreamFunctorCount > 0 with
            | true  -> lm.lg.atcInvalidStreamPackages
            | false -> []
        let contentC = printTestCaseFileBody testCaseFileName (includedPackages r lm) arrsTestFunctionBodies (r.programUnits |> List.map (fun pu -> lm.lg.sanitizeModuleName pu.name)) rtlUnits
        let outCFileName = Path.Combine(outDir, testCaseFileName + "." + lm.lg.BodyExtension)
        File.WriteAllText(outCFileName, contentC.Replace("\r",""))

        // coverage cycle 15h: the skip counter of a file with guarded tests (Ada; C counts in the runner)
        let skipCounterDecl =
            match fileHasGuardedTests fileIndex, lm.atc.atcSkipCounterDecl testCaseFileName with
            | true, sDecl when sDecl <> "" -> [sDecl]
            | true, _ | false, _           -> []
        let contentH = printTestCaseFileDef testCaseFileName (includedPackages r lm) (skipCounterDecl @ arrsTestFunctionDefs)
        let outHFileName = Path.Combine(outDir, testCaseFileName + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension)
        if lm.lg.shouldAppendTestCaseFile then
            File.AppendAllText(outHFileName, contentH.Replace("\r",""))
        else
            File.WriteAllText(outHFileName, contentH.Replace("\r",""))
        )

    let _, _, func_invocations =
        tcFunctors |>
        Seq.mapi (fun i f -> i+1,f) |>
        Seq.map(fun (i, fnc) -> fnc i) |>
        Seq.toList |> List.unzip3

    let autoTcsMods =
        if lm.lg.atcRunnerImportsAutoTcsUnits then
            r.programUnits |> List.map (fun pu -> lm.lg.sanitizeModuleName pu.testcase_name)
        else
            []
    let atcIncludedPackages =
        ([1 .. nFiles] |>
        List.map (fun fileIndex -> sprintf "test_case_%03d" fileIndex ))
        @ autoTcsMods
    let contentH = lm.atc.PrintATCRunnerDefinition()
    let hasTestSuiteRunner = not (String.IsNullOrWhiteSpace contentH)

    let skipCounters = [1 .. nFiles] |> List.filter fileHasGuardedTests |> List.map testCaseFileName
    let contentC = lm.atc.PrintATCRunner TestSuiteFileName atcIncludedPackages [] func_invocations [] [] false bSkips skipCounters
    let outCFileName =
        match hasTestSuiteRunner with
        | true  -> Path.Combine(outDir, TestSuiteFileName + "." + lm.lg.BodyExtension)
        | false -> Path.Combine(outDir, "mainprogram" + "." + lm.lg.BodyExtension)
    File.WriteAllText(outCFileName, contentC.Replace("\r",""))

    if hasTestSuiteRunner then
        let outHFileName = Path.Combine(outDir, TestSuiteFileName + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension)
        if lm.lg.shouldWriteThenAppendTestSuite then
            File.WriteAllText(outHFileName, contentH.Replace("\r",""))
            File.AppendAllText(outHFileName, contentC.Replace("\r", ""))
        else
            File.WriteAllText(outHFileName, contentH.Replace("\r",""))

    appendedTestGroups <- []
    arrsSrcTstFiles, arrsHdrTstFiles

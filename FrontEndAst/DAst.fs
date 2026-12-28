module DAst

open Antlr.Runtime.Tree
open Antlr.Runtime
open System
open System.Numerics
open FsUtils
open CommonTypes
open AcnGenericTypes
open AbstractMacros
open System.Collections.Generic

open System.Security.Cryptography
open System.Text

//open Constraints





/// Code-generation scope threaded through backend lambdas (e.g., encode/decode, validation builders etc).
/// It binds a name/module domain with the current access path, so generators can
/// render path-aware expressions (e.g., `pVal->y.z[i]`)
type CodegenScope = {
    modName : string
    /// The current access path from the root parameter to the target.
    accessPath     : AccessPath
}

type AlphaFunc   = {
    funcName            : string
    funcBody            : CodegenScope -> string
}


type IcdTypeCol =
    | TypeHash of string
    | IcdPlainType of string

(*
let getIcdTypeCol_label  l =
    match l with
    | IcdRefType (l,_)
    | IcdPlainType l -> l
*)

type IcdRowType =
    | FieldRow
    | ReferenceToCompositeTypeRow
    | LengthDeterminantRow
    | PresentDeterminantRow
    // 0 .. alignment-1 bits inserted in front of a type carrying the ACN
    // align-to-next property; prepended by the alignment wrappers in
    // BackendAst/Acn/AcnAlignment.fs (roadmap B3).
    | PaddingRow
    // A repeated-element row of a SEQUENCE OF that has been collapsed into its
    // parent's row group (roadmap D2).  Rendered indented and sub-numbered
    // ("N.k") under the SEQUENCE OF's header FieldRow, and treated as
    // transparent by the parent's bit-offset fold (the header row already
    // carries the SEQUENCE OF's full size range).
    | SubItemRow
    | ThreeDOTs

type IcdRow = {
    idxOffset :int option
    fieldName : string
    comments  : string list
    sPresent  : string
    sType     : IcdTypeCol
    sConstraint : string option
    minLengthInBits : BigInteger
    maxLengthInBits : BigInteger
    sUnits      : string option
    rowType     : IcdRowType
}
//The following function provides the content of the inner table of an ICD table for a given type.
//The function takes as input the field name (when embedded in a sequence or choice), the presence textual description and any comments linked with this type
// Primitive types such as INTEGER, BOOLEAN will return a sinle IcdRow and an empty list of IcdTypeAss
// An Octet string may return multiple IcdRow (e.g. one for length determinant and one for the body content) and an empty list of IcdTypeAss
// A composite type such as SEQUENCE will return multiple IcdRow one for each asn1/acn child.
// if the child can be embedded in the parent type then the rows of the child are returned as rows of the parent type.
// if the child cannot be embedded in the parent type then a single IcdRow is returned for this child (of type ReferenceToCompositeTypeRow) and
// the child IcdTypeAss is included in the list of the returned IcdTypeAss
type IcdInnerTableFunc = string-> string -> string list -> ((IcdRow list)*(IcdTypeAss list))

// Type of an ACN parameter as presented in the ICD (the "ACN Parameters"
// rows above a parameterized type's table, e.g. PayloadData<buffer-len>).
and IcdAcnParameterType =
    | IcdPrmBasic  of string          // INTEGER / BOOLEAN / NULL — plain text label
    | IcdPrmRefTas of string*string   // modName, tasName — links to that TAS's table when it is emitted

and IcdAcnParameter = {
    name    : string
    prmType : IcdAcnParameterType
}

and IcdTypeAss = {
    typeId  : ReferenceToType
    tasInfo : TypeAssignmentInfo option
    asn1Link : string option
    acnLink : string option
    name : string
    kind : string
    comments : string list
    // The ACN parameters of a parameterized type (empty for ordinary types).
    // They are part of the rendered table and therefore of the MD5 identity.
    acnParameters : IcdAcnParameter list
    rows : IcdRow list
    compositeChildren : IcdTypeAss list
    minLengthInBytes : BigInteger
    maxLengthInBytes : BigInteger
    hash            : string
    canBeEmbedded  : bool
    hasAcnDefinition : bool
    createRowsFunc : IcdInnerTableFunc
}


type FunctionType =
    | InitFunctionType
    | IsValidFunctionType
    | EqualFunctionType
    | UperEncDecFunctionType
    | AcnEncDecFunctionType
    | XerEncDecFunctionType
    | BerEncDecFunctionType


type Caller = {
    typeId : TypeAssignmentInfo
    funcType : FunctionType
}

type Callee = {
    typeId : TypeAssignmentInfo
    funcType : FunctionType
}

/// How an encode part writes ret / result (coverage step 12b). The Ada encoder initialises result only when its body
/// does not write it on every path before reading it (else gnatprove reports an unused assignment).
type ResultWrites =
    | NoWrite           // RTL procedures only
    | AlwaysWrites      // writes result on every path before any read of it
    | SometimesWrites   // writes it on some paths only (OPTIONAL child, loop that may run zero times), reads it nowhere
    | ReadsFirst        // may read result before writing it (a check after a part that may not have written it)
    | WritesUnknown     // not classified: the encoder keeps its validity call and initialisation (as before 12b)

/// What an encode part does (coverage step 12b, DAstUtilFunctions.nestEncodeParts): whether it can return FALSE / a
/// failed result for a valid value and a buffer of REQUIRED_BYTES, and how it writes the result. Set where the part's
/// template is chosen (ILangGeneric.encodeTemplateOutcome: what a template writes depends on the language); callee:
/// the encoder the part calls, named in the comment that replaces the check after it.
type EncodeOutcome = {
    canFail : bool
    writes  : ResultWrites
    callee  : EncodeCallee option
    // cycle 15t-b2: a part that cannot fail (canFail = false) only by an assumption: the success of an --acn-v2
    // specialised function without contract (CannotFailBasis.ByCompilerAnalysis) or an Ada `pragma Assume
    // (result.Success)` in it. Such a part never makes an encoder's `Post => result.Success`, nor an Assert after it
    // (Fable 15t V3 / C1: a Post proved from an Assume passes the assumption on). Composition: any part assumed.
    // Meaningless when canFail.
    assumed : bool
    // cycle 15t-b2: whether the part can fail by master's analysis (before 15t-b2's contracts, empty epilogues and
    // fallback outcomes), = canFail in every language but Ada. A part that cannot fail only by an assumption is never
    // newly cannot-fail: it can fail where master's analysis said so (EncodeOutcome.normalise), so no join turns into a
    // new pragma Assume (George: never a new Assume) nor into an Assert that rests on one.
    canFailMaster : bool
    // cycle g101-c (ASN1SCC-COV-013): Some refs when, on every path on which the part writes the result, its last write
    // is a success that rests on no assumption: the call of an encoder whose contract states result.Success (Ada
    // asserts it after the call), or an unguarded first Acn_PatchDet_* of one of refs (RTL Post: an unset ref takes any
    // value) outside any loop. refs: the names of those refs in the function holding the part (EndRef.isLocal: a local
    // `(others => <>)` of that function, else one of its formal parameters). None: not shown.
    provedEnd : EndRef list option
}

and EndRef = {
    name    : string
    isLocal : bool
}

/// Why a called encoder cannot fail (coverage step 14e, E1): its contract states it (Ada `Post => result.Success`, the
/// caller asserts it), or the compiler's analysis of the body of an --acn-v2 specialised function, which has no
/// contract (the caller assumes it: Ada `pragma Assume`, as 13b does for the only PatchDet of a field).
and CannotFailBasis =
    | ByContract
    | ByCompilerAnalysis
    // cycle b4b (kappa-P): the call of a split type assignment's _aux in another package (its body, without the entry
    // validation, is declared in that package's body only) whose body cannot fail, on a value that the caller's entry
    // validation accepted through the validator named here (the callee's validator, or one that calls it first on the
    // same value: DAstUtilFunctions.validatorSameValueClosure). The callee's Post `(if V(val).Success then
    // result.Success)`, the caller body's Pre `V_entry(val).Success` and the validator Posts (cycle b4a) prove its
    // success: Ada states it with the call itself (encodeCallStatement: a comment + pragma Assert (result.Success))
    | ByValidatorContract of string
    // cycle b4b: the call statement above already ends with that pragma Assert (encodeCallStatement after
    // ByValidatorContract): a join after it adds nothing
    | AssertedWithCall

and EncodeCallee = {
    name  : string
    basis : CannotFailBasis
}

[<RequireQualifiedAccess>]
module EncodeOutcome =
    /// A part that is not classified: may fail, writes unknown (the code around it is unchanged).
    let unknown = {canFail = true; writes = WritesUnknown; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
    /// Cycle 15t-b2: a part that cannot fail by an assumption where master's analysis said it can fail, can fail.
    let normalise (o:EncodeOutcome) : EncodeOutcome =
        match o.canFail, o.assumed, o.canFailMaster with
        | false, true, true -> {o with canFail = true}
        | _                 -> o
    /// Cycle g101-c: the end of a call of an encoder whose contract states what canFail says (Ada asserts its success
    /// after it, or its Post states it): a proved success when it cannot fail.
    let provedCallEnd (canFail:bool) : EndRef list option =
        match canFail with
        | false -> Some []
        | true  -> None
    /// Cycle g101-c: the proved end of a part as its neighbours see it: a part that writes no result ends nothing.
    let private endOf (o:EncodeOutcome) : EndRef list option =
        match o.writes with
        | NoWrite                                                       -> Some []
        | AlwaysWrites | SometimesWrites | ReadsFirst | WritesUnknown   -> o.provedEnd
    /// Cycle g101-c: both ends are possible (one of two parts writes last, depending on the path).
    let private eitherEnd (a:EndRef list option) (b:EndRef list option) : EndRef list option =
        match a, b with
        | Some x, Some y    -> Some (List.distinct (x @ y))
        | None, _ | _, None -> None
    /// RTL procedures only: cannot fail, no write.
    let noWrite = {canFail = false; writes = NoWrite; callee = None; assumed = false; canFailMaster = false; provedEnd = Some []}
    /// A call of an encoder, which sets ret / result on every path.
    let call (sFuncName:string) (canFail:bool) = {canFail = canFail; writes = AlwaysWrites; callee = Some {name = sFuncName; basis = ByContract}; assumed = false; canFailMaster = canFail; provedEnd = provedCallEnd canFail}
    /// Cycle 15t-b2: the call of an encoder whose contract states what canFail says, and which master's analysis judged
    /// canFailMaster (a contracted --acn-v2 specialised function; a type assignment's encoder newly cannot fail).
    let callWithMaster (sFuncName:string) (canFail:bool) (canFailMaster:bool) =
        {canFail = canFail; writes = AlwaysWrites; callee = Some {name = sFuncName; basis = ByContract}; assumed = false; canFailMaster = canFailMaster; provedEnd = provedCallEnd canFail}
    /// A call of an --acn-v2 specialised function, whose outcome comes from the analysis of its body (step 14e, E1).
    let specialisedCall (sFuncName:string) (canFail:bool) (canFailMaster:bool) =
        normalise {canFail = canFail; writes = AlwaysWrites; callee = Some {name = sFuncName; basis = ByCompilerAnalysis}; assumed = not canFail; canFailMaster = canFailMaster; provedEnd = None}
    /// A call of an encoder whose outcome is not recorded (coverage step 14b; e.g. an --acn-v2 specialised function):
    /// it may fail, but it sets ret / result on every path (Ada: an out parameter).
    let unknownCall = {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}

    /// part a, then part b. The join after a part that writes reads the result (the check, or the Ada assertion after
    /// a part that cannot fail), so after a part that writes on some paths only, b starts with a read. What b does
    /// after a part that writes or reads first does not change how the result is first used (coverage step 14b: an
    /// unknown b no longer hides that a writes first, which left an unused result initialisation in Ada).
    let seq2 (a:EncodeOutcome) (b:EncodeOutcome) : EncodeOutcome =
        let writes =
            match a.writes, b.writes with
            | AlwaysWrites, _                        -> AlwaysWrites
            | ReadsFirst, _                          -> ReadsFirst
            | SometimesWrites, _                     -> ReadsFirst
            | WritesUnknown, _                       -> WritesUnknown
            | NoWrite, w                             -> w
        // cycle g101-c: after a part that may fail the rest is nested under its check, so the part can also end with a
        let provedEnd =
            match a.canFail, b.writes with
            | _, NoWrite                                -> endOf a
            | false, AlwaysWrites                       -> endOf b
            | true, AlwaysWrites
            | _, (SometimesWrites | ReadsFirst)         -> eitherEnd (endOf a) (endOf b)
            | _, WritesUnknown                          -> None
        normalise {canFail = a.canFail || b.canFail; writes = writes; callee = None; assumed = a.assumed || b.assumed; canFailMaster = a.canFailMaster || b.canFailMaster; provedEnd = provedEnd}

    /// The parts of a body in order; no part: noWrite.
    let sequence (parts:EncodeOutcome list) : EncodeOutcome =
        match List.rev parts with
        | []        -> noWrite
        | x::xs     -> xs |> List.fold (fun acc a -> seq2 a acc) x

    /// A part that runs on some paths only (OPTIONAL child, loop body that may run zero times).
    let conditional (a:EncodeOutcome) : EncodeOutcome =
        let writes =
            match a.writes with
            | NoWrite                       -> NoWrite
            | AlwaysWrites | SometimesWrites -> SometimesWrites
            | ReadsFirst                    -> ReadsFirst
            | WritesUnknown                 -> WritesUnknown
        {a with writes = writes; callee = None}

    /// The element of a loop (SEQUENCE OF): runs on some paths only. When it writes the result, the loop reads it
    /// before the first element: in pragma Loop_Invariant (result.Success) (Ada) when the element cannot fail, in the
    /// loop condition (C && ret, Ada and result.Success, Issue 49) when it may fail.
    let loopElement (a:EncodeOutcome) : EncodeOutcome =
        // cycle g101-c: a later element runs after an earlier one (no first patch, Fable g101 §3.5): no proved end
        let c = {conditional a with provedEnd = (match a.writes with NoWrite -> Some [] | AlwaysWrites | SometimesWrites | ReadsFirst | WritesUnknown -> None)}
        match a.writes with
        | AlwaysWrites | SometimesWrites | ReadsFirst  -> {c with writes = ReadsFirst}
        | NoWrite | WritesUnknown                      -> c

    /// One of several arms runs (CHOICE alternatives); bExhaustive: no path runs none of them.
    let alternatives (bExhaustive:bool) (arms:EncodeOutcome list) : EncodeOutcome =
        let all = if bExhaustive then arms else noWrite::arms
        let writes =
            match all with
            | _ when all |> List.exists (fun a -> a.writes = WritesUnknown)  -> WritesUnknown
            | _ when all |> List.exists (fun a -> a.writes = ReadsFirst)     -> ReadsFirst
            | _ when all |> List.forall (fun a -> a.writes = AlwaysWrites)   -> AlwaysWrites
            | _ when all |> List.forall (fun a -> a.writes = NoWrite)        -> NoWrite
            | _                                                             -> SometimesWrites
        let provedEnd = all |> List.map endOf |> List.fold eitherEnd (Some [])
        normalise {canFail = all |> List.exists (fun a -> a.canFail); writes = writes; callee = None; assumed = all |> List.exists (fun a -> a.assumed); canFailMaster = all |> List.exists (fun a -> a.canFailMaster); provedEnd = provedEnd}

/// The length check of a variable-size OCTET / BIT STRING or SEQUENCE OF encoder (coverage step 14b2): whether the
/// language type of the value already holds the length in the checked range (Ada: the Length subtype of the type's own
/// typedef, DastValidate2.varSizeLengthCheck), so that the template asserts the range instead of checking it.
type VarSizeLengthCheck =
    | LengthChecked
    | LengthEnforcedByTypedef

/// The encode templates whose writes to ret / result differ between languages (coverage step 12b): the part of the
/// template itself, without the parts nested in it (elements, children). ILangGeneric.encodeTemplateOutcome maps
/// each to what its text writes.
/// Whether the PatchDet calls of an --acn-v2 encode part are checked (coverage steps 13b / 14d / 14e: the only or first
/// patch of a field since its InitDet cannot fail and is not checked).
type DeferredPatchCheck =
    | PatchChecked
    | PatchUnchecked
    // cycle 15t-b2: unchecked first patches of a contracted --acn-v2 specialised encoder (Ada): its Pre states that
    // each patched ref is not set, the RTL PatchDet Post `(if not det.Is_Set'Old then result.Success)` proves them
    // (pragma Assert, not Assume)
    | PatchProved

type EncodeTemplate =
    | EncRtlWritesOnly          // INTEGER, REAL, BOOLEAN, NULL, OBJECT IDENTIFIER, TIME (uPER): RTL writes
    | EncMappedIntWrite         // ACN INTEGER with a mapping-function (q/issues.md Issue 475): f_encode(v) checked against
                                // the range of the encoding, written when within it (writes ret / result on every path)
    | EncIntExtensionAboveSignedMax // Issue 184: an extensible INTEGER of an unsigned typedef whose extension additions can
                                    // be above the signed maximum: such a value fails with the type's error code (the
                                    // unconstrained whole number RTL call is signed); the other values: RTL writes
    | EncPresenceBits           // the presence bits of a SEQUENCE
    | EncEnumerated             // the value -> index / encoded value map
    | EncOctetStringFixedSize
    | EncOctetStringVarSize of VarSizeLengthCheck   // incl. the length
    | EncOctetStringNoLength    // ACN: the bytes of an external-field / deduced size (C: the RTL call returns a flag)
    | EncBitStringFixedSize
    | EncBitStringVarSize of VarSizeLengthCheck
    | EncStringFixedSize        // IA5String, NumericString
    | EncStringVarSize
    | EncStringVarSizeUper      // uPER IA5String / NumericString with a length (Ada: writes result.Success only, coverage 14b)
    | EncSequenceOfFixedSize    // the loop, without the element
    | EncSequenceOfVarSize of VarSizeLengthCheck    // the length and the loop, without the element
    | EncFragmentation          // uPER fragmented SEQUENCE OF / OCTET / BIT STRING / IA5String, without the element
    | EncContainingUper         // uPER OCTET / BIT STRING (CONTAINING X) after the call of X's encoder: the general length
                                // and the contents (C: the RTL call returns a flag; Ada: a procedure without result)
    | EncSequenceOfOtherLoop    // ACN external-field / null-terminated / deduced SEQUENCE OF, without the element
    | EncLoopWithoutInvariant   // such a loop whose element writes result: Ada has no loop invariant on result there, so
                                // gnatprove could not prove an encoder's Post => result.Success after the loop
    | EncPresentWhenCheck       // ACN: the presence flag of an OPTIONAL child must match its present-when expression
    | EncChoiceDefaultArm       // CHOICE: the arm of a selector without alternative (C: defensive default, ret = FALSE)
    | EncChoiceAbsentArm        // ACN CHOICE: the arm of an ALWAYS ABSENT alternative (writes a failure)
    | EncDeferredPatch of DeferredPatchCheck  // --acn-v2: the PatchDet calls after a specialised body (write result;
                                              // checked: may fail; all unchecked (13b / 14d): cannot fail)
    | EncContainingDeferredWrapper of DeferredPatchCheck  // --acn-v2: the end of a CONTAINING region around an inline
                                    // body (checks the body's result, then the PatchDet of the region's size: reads
                                    // result first; may fail unless that PatchDet is unchecked, step 14e E3)
    | EncContainingRegionEnd of DeferredPatchCheck  // --acn-v2: the same end of a CONTAINING region after a body that
                                    // cannot fail, without the check of its result (coverage step 14q): the padding and
                                    // the PatchDet of the region's size, which writes the result (C ret = <PatchDet>(...))
    // coverage step 12c: the update of an ACN determinant (AcnDependencies), without the flag it may set
    | EncDeterminantAssign      // size / presence: an assignment
    | EncDeterminantRangeCheck  // IA5String size with a range check (Ada: result.Success := ..., a component write)
    | EncDeterminantSwitch      // CHOICE determinant: a switch over the selector (C: defensive default arm)
    | EncDeterminantMulti       // several sources that must agree (consistency check)

/// Coverage step 12c: whether the update of an ACN determinant sets it on every path that reaches its encoding (when the
/// update does not fail; a failing update is followed by a check). Only MaybeUninitialized keeps the _is_initialized
/// flag, its check and the _UNINITIALIZED arm (ILangGeneric.acnDeterminantFlagModel).
type DeterminantInit =
    | AlwaysInitialized
    | MaybeUninitialized        // a dependency path through an OPTIONAL child / CHOICE alternative, or no update text

/// Coverage step 12c: where the encoders keep the _is_initialized flag of an ACN determinant.
type DeterminantFlagModel =
    | FlagEveryDeterminant      // as before 12c
    | FlagMaybeUninitialized    // only where the update may leave the determinant unset (C, Ada)

/// Whether a validation function can return FALSE for a value of its language type (coverage step 11b): a parent does
/// not call the IsConstraintValid of an AlwaysValid child. Derived from the body the function emits
/// (DastValidate2.createIsValidFunction), so the two cannot disagree.
type ValidationOutcome =
    | AlwaysValid       // no check, or only checks that the language type already enforces
    | MayBeInvalid

/// Coverage step 14q (Q3 b): the body of a type assignment's encoder, which its Ada _aux calls after the validation.
type EncodeBodyCall = {
    bodyFuncName : string           // the name a call uses (the templates append _aux)
    outcome      : EncodeOutcome    // what a call of the body does
    validatorKey : string           // encodeCallKey of the IsConstraintValid the _aux calls first
    modName      : string           // ToC module name of the type assignment: only calls from the same package use the
                                    // body (it is not declared in the spec)
}

/// Cycle 15a2: a type assignment that is a reference is constructed twice (DAstConstruction.mapTas); the first
/// construction only yields the outcomes of the validators it creates.
type ConstructionPass =
    | EmittingPass              // the construction whose functions are emitted
    | ValidatorOutcomePass      // the first construction: its state is discarded, it prints no warning

type State = {
    currErrorCode   : int
    curErrCodeNames : Set<String>
    //allocatedTypeDefNames : (string*string) list        // program unit, typedef name
    //allocatedTypeDefNameInTas : Map<TypeAssignmentInfo, (string*string)>
    // the number of alphabet (FROM) functions with a base name, by (module when the language has modules, upper-case name)
    alphaIndexes : Map<string*string, int>
    alphaFuncs : AlphaFunc list // created by checks and not yet taken by a validator (DastValidate2.createIsValidFunctionWithFacts)
    typeIdsSet : Map<String,int>
    newTypesMap : Dictionary<ReferenceToType, System.Object>
    icdHashes   : Map<String, IcdTypeAss list>
    // This map stores function calls made by various generated functions,
    // such as init, isValid, etc., for a type identified by ReferenceToType.
    // The key is a Caller Type (ReferenceToType and FunctionType which identifies the caller), 
    // while the value is a list of Callee types (ReferenceToType identifies the callee types, FunctionType, 
    // and the actual function name as a string).
    // This map helps identify functions called by PDU types recursively.
    // Functions not called by PDU types recursively will not be generated.
    functionCalls : Map<Caller, Callee list>
    // coverage step 12b: what a call of a type assignment's encoder does, by function name (uPER and ACN), so that
    // the parent's join after the call knows whether it can fail. sortTypes creates the referenced type assignments
    // first; a function that is not in the map is EncodeOutcome.unknown.
    encodeCallOutcomes : Map<string, EncodeOutcome>
    // coverage step 14p: the outcome of every IsConstraintValid function created so far, by its qualified name
    // (DAstUtilFunctions.encodeCallKey), so that a reference decides from the function it calls, not from the copy of
    // the referenced type at the site (whose inline children lose the typedef that enforces their ranges, 11b). The
    // last function created under a name wins: a reference's function is created after its resolved type.
    validatorOutcomes : Map<string, ValidationOutcome>
    // coverage step 14q (Q3 b): the encoder bodies of type assignments (Ada: <X>_Encode_Body_aux / <X>_ACN_Encode_Body_aux,
    // the encoding without the entry validation), by the encodeCallKey of the encoder (<X>_Encode)
    encodeBodies : Map<string, EncodeBodyCall>
    // coverage step 14q (Q3 b): the validator a reference site's validation calls (encodeCallKey), by the site's id
    // (ReferenceToType.AsString); absent when it calls none
    siteValidatorCalls : Map<string, string>
    // cycle b4: the validator that a validator calls first, on its whole value, by encodeCallKey of both: the function of
    // a reference type assignment (IntValue ::= NumericValue (WITH COMPONENTS ...), WrapN ::= OCTET STRING (CONTAINING
    // Narrow)) returns success only when the referenced type assignment's validator accepted the same value. Set by
    // DastValidate2.createReferenceTypeFunction, cleared for every other function created under the name (the last
    // function created under a name is the emitted one)
    validatorSameValueCalls : Map<string, string>
    // coverage step 12e: NestingScope.checkedSelectors at the end of the last SEQUENCE encoder body generated inline;
    // a parent SEQUENCE clears it before a child and reads it after a mandatory SEQUENCE child (same function)
    acnSequenceCheckedSelectors : (string * string) list
    // cycle 15a2: which construction of the type assignment runs (DAstConstruction.mapTas)
    constructionPass : ConstructionPass
    // cycle 15a2: the encodeCallKey of every IsConstraintValid created since the start of the type assignment's
    // construction (DastValidate2.createIsValidFunction; reset by DAstConstruction.mapTas)
    tasValidatorKeys : Set<string>
    // cycle 15a2: the outcome of the IsConstraintValid functions that the type assignment under construction emits, by
    // encodeCallKey, taken from a first construction of that type assignment (DAstConstruction.mapTas). A chained alias
    // creates one validator per construction level under the same name, and the encoder is built (or lent) at an inner
    // level, before the function finally emitted under the name exists, so validatorOutcomes cannot tell the encoder
    // what the function it calls does. Map.empty outside a type assignment that is a reference.
    emittedValidatorOutcomes : Map<string, ValidationOutcome>
    // cycle b4b: the body of an --acn-v2 specialised function is being built (DAstACNDeferred.createDeferredReferenceFunction).
    // Such a function has no entry validation and no Pre, so no validator contract proves a call in it: encodeCallTarget
    // keeps the check after a call of another package's _aux there
    inSpecialisedBody : bool
    // cycle 15q S4 (C, ILangGeneric.decodeJoinsByWrites): whether a call of a type assignment's decoder (uPER T_Decode,
    // ACN T_ACN_Decode) cannot return FALSE, by encodeCallKey; recorded by DAstUPer.createUperFunction /
    // AcnFunctionWrapper.createAcnFunction from the emitted body text (decoderBodyCannotFail) and its final validity
    // call. The last decoder created under a name wins; --acn-v2 specialised functions are not recorded (unknown =
    // the check after the call stays)
    decodeCallCannotFail : Map<string, bool>
    // cycle 15t-b2: the --acn-v2 reference sites (t.id.AsString) whose specialised encoder got a contract (Ada,
    // DAstACNDeferred.createDeferredReferenceFunction); a later site of the same function is contracted only when every
    // specialised site encoded before it in that function is (each call's Post bounds the position)
    specialisedEncodeContracts : Set<string>
    // q/issues.md Issue 475 (cycle pw6): the name of the ACN encode error code of every ACN-inserted INTEGER field with a
    // mapping-function, by field id (AcnPrimitives.createAcnIntegerFunction): the --acn-v2 patches of the field, also in
    // other functions than its InitDet, fail with it when the mapped value does not fit the encoding
    acnMappedFieldEncodeErrCodes : Map<ReferenceToType, string>
}


let emptyState = {currErrorCode=0; curErrCodeNames=Set.empty; alphaIndexes=Map.empty; alphaFuncs=[]; typeIdsSet=Map.empty; newTypesMap = new Dictionary<ReferenceToType, System.Object>(); icdHashes = Map.empty; functionCalls=Map.empty; encodeCallOutcomes=Map.empty; validatorOutcomes=Map.empty; encodeBodies=Map.empty; siteValidatorCalls=Map.empty; validatorSameValueCalls=Map.empty; acnSequenceCheckedSelectors=[]; emittedValidatorOutcomes=Map.empty; constructionPass=EmittingPass; tasValidatorKeys=Set.empty; inSpecialisedBody=false; decodeCallCannotFail=Map.empty; specialisedEncodeContracts=Set.empty; acnMappedFieldEncodeErrCodes=Map.empty}

/// Parent context passed from the fold's pre-functions to child callbacks.
/// Allows seqAcnChildFunc to know about the parent SEQUENCE's deferred children.
type ParentData =
    | SequenceParentData of deferredAcnChildren: Set<ReferenceToType>
    | ChoiceParentData
    | SequenceOfParentData

let addFunctionCallToState (state:State) (caller:Caller) (callee:Callee) =
    match state.functionCalls.TryFind caller  with
    | Some lst -> {state with functionCalls = state.functionCalls.Add(caller, callee::lst)}
    | None -> {state with functionCalls = state.functionCalls.Add(caller, [callee])}



/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
////// ASN1 VALUES DEFINITION    ////////////////////////////////////////////////////////////////////////////////////////////////////////////////
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

type IntegerValue         = BigInteger
type RealValue            = double
type StringValue          = (SingleStringValue list*SrcLoc)         //see details-docs/asn1/IA5String-values.md for details about the representation of string values
type BooleanValue         = bool
type BitStringValue       = string
type OctetStringValue     = list<byte>
type EnumValue            = string
type NullValue            = unit
type SeqOfValue           = list<Asn1Value>
and SeqValue              = list<NamedValue>
and ChValue               = NamedValue
and RefValue              = ((string*string)*Asn1Value)
and TimeValue             = Asn1DateTimeValue
and ObjectIdentifierValue   =
    | Asn1DefinedObjectIdentifierValue of ((ResolvedObjectIdentifierValueComponent list)*(ObjectIdentifierValueComponent list))
    | InternalObjectIdentifierValue of BigInteger list

and NamedValue = {
    name        : string
    Value       : Asn1Value
}

and Asn1Value = {
    kind : Asn1ValueKind
    loc  : SrcLoc
    id   : ReferenceToValue
    moduleName      : string
}

and Asn1ValueKind =
    | IntegerValue          of IntegerValue
    | RealValue             of RealValue
    | StringValue           of StringValue
    | TimeValue             of TimeValue
    | BooleanValue          of BooleanValue
    | BitStringValue        of BitStringValue
    | OctetStringValue      of OctetStringValue
    | EnumValue             of EnumValue
    | SeqOfValue            of SeqOfValue
    | SeqValue              of SeqValue
    | ChValue               of ChValue
    | NullValue             of NullValue
    | RefValue              of RefValue
    | ObjOrRelObjIdValue    of ObjectIdentifierValue

//type Asn1GenericValue = Asn1Value




type ExpOrStatement =
    | Expression
    | Statement

type GenericLocalVariable =
    {
        name     : string
        varType  : string
        arrSize  : string option     //if none then it is not an array
        isStatic : bool
        initExp  : string option
    }

type LocalVariable =
    | SequenceOfIndex       of int*string option     //i index, initialValue
    | IntegerLocalVariable  of string*string option  //variable name, initialValue
    | Asn1SIntLocalVariable of string*string option  //variable name, initialValue
    | Asn1UIntLocalVariable of string*string option  //variable name, initialValue
    | FlagLocalVariable     of string*string option  //variable name, initialValue
    | BooleanLocalVariable  of string*string option  //variable name, initialValue
    | AcnInsertedChild      of string*string*string  //variable name, type, initialValue
    | GenericLocalVariable  of GenericLocalVariable



(*an expression or statement that checks if a constraint is met or not. IT DOES NOT ASSIGN the error code field*)
type ValidationCodeBlock =
    | VCBTrue                                // always true
    | VCBFalse                               // always false
    | VCBExpression of string                // single expression
    | VCBStatement  of (string * LocalVariable list)                // statement that updates ret or Result.Success

(*a statement that checks if a constraint is met or not and which assigns the error code*)
type ValidationStatement =
    | ValidationStatementTrue   of (string * LocalVariable list)
    | ValidationStatementFalse  of (string * LocalVariable list)
    | ValidationStatement       of (string * LocalVariable list)
    // always true because the language type enforces the constraint (coverage step 11b, Ada); unlike
    // ValidationStatementTrue the statement still reads the value (pragma Assert of the check, for the proof)
    | ValidationStatementImplied of (string * LocalVariable list)

#if MOVE_TO_COMMON
type ReferenceToExistingDefinition = {
    /// the module where this type is defined
    /// if the value is not present then is the same as the "caller"
    programUnit     : string option
    /// The name of the defined type.
    typedefName     : string
    definedInRtl    : bool
}

type TypeDefinition = {
    // The program unit where this type is defined.
    // In C this is None
    //programUnitName : string option
    /// The name of the defined type. If type is a type assignment then is the name of the type assignment.
    /// if the type is an inner type (i.e. within a SEQUENCE/SEQUENCE OF/CHOICE) then name is created as
    /// parentType.typedefName + "_" + component_name
    typedefName : string

    /// the complete definition of the type
    /// e.g. C : typedef asn1SccSint MyInt4;
    /// and Ada: SUBTYPE MyInt4 IS adaasn1rtl.Asn1Int range 0..25;
    /// For composite types, typedefBody contains also the definition of any
    /// inner children
    typedefBody : unit -> string
    baseType    : ReferenceToExistingDefinition option

    /// extra information that is needed for the type definition
    /// E.g. the name of the array that is used to store the enumerated values, used in enum efficient encoding
    /// This information is not exposed to other types, it is used only in the implementation of the type
    /// and is not part of the public interface. That is why it should be defined in the implementation file, not in the header file
    privateTypeDefinition : string option
}

type TypeDefinitionOrReference =
    /// indicates that no extra type definition is required (e.g. INTEGER without constraints or type reference type without new constraints)
    | ReferenceToExistingDefinition    of ReferenceToExistingDefinition
    /// indicates that a new type is
    | TypeDefinition                of TypeDefinition

#endif
type ErrorCode = {
    errCodeValue    : int
    errCodeName     : string
    comment         : string option
    fieldPath       : string
}

type BaseTypesEquivalence<'T> = {
    typeDefinition  : 'T option
    uper            : 'T option
    acn             : 'T option
}

(*
Generates initialization statement(s) that initialize the type with the given Asn1GeneticValue.
*)
type InitFunctionResult = {
    funcBody            : string
    resultVar           : string
    localVariables      : LocalVariable list
}

type TestCaseValue =
    | TcvComponentPresent
    | TcvComponentAbsent
    | TcvAnyValue
    | TcvEnumeratedValue of String
    | TcvSizeableTypeValue of BigInteger       //length
    | TcvChoiceAlternativePresentWhenInt of BigInteger
    | TcvChoiceAlternativePresentWhenStr of String
    /// Not in a test value's map: the value of an ACN field none of whose consumers is in the value (q/issues.md Issue
    /// 123; AcnDependencies). The field takes its default value, so it agrees with any other consumer.
    | TcvNoConsumer

(*
In general, an automatic test involves many types (e.g. in sequences, choices etc). It consists of function (initTestCaseFunc) that returns
a string with the statements than initialize all involved types plus the local variables needed.
The id of the types that are involved in this automatic test case are stored within a map with name testCaseTypeIDsMap. The need for this map
is in order to generate valid ACN test cases. I.e. the ACN checks that test case provides values for all ACN inserted fields. Otherwise is invalid and not
generated.
*)
type AutomaticTestCase = {
    initTestCaseFunc        : CodegenScope  -> InitFunctionResult //returns a list of set the statement(s) that initialize this type accordingly
    testCaseTypeIDsMap      : Map<ReferenceToType, TestCaseValue>    //used by ACN to produce valid test cases
    variants                : AtcVariant list                        //this value with one node changed (coverage step 14a)
    // coverage cycle 15o: this value with every SEQUENCE OF of minimum size 0 that it holds (present, with elements)
    // emptied; None when it holds none. Built with the value by the same code (the children's values stay master's).
    // Used only by the test_case_emptied_* tests (DastTestCaseCreation.emptiedListTestCases), never as an automatic
    // test value
    emptied                 : AutomaticTestCase option
    // coverage cycle 15o round 2: the same for the ACN tests, ACN-consistent by construction: a list is emptied only
    // when its length is embedded, or its size determinant has no other dependency and its type admits 0
    // (DAstInitialize.createSequenceOfInitFunc, rule R-ACN); the children's values must be accepted by their own ACN
    // encoder (acnValidChildEmptied). Independent of `emptied`: the uPER value never depends on ACN
    emptiedAcn              : AutomaticTestCase option
}

/// Coverage step 14a: the value of an automatic test case with one node of the type's own tree changed (another
/// automatic test value of that node, or a language toggle). Built together with the value, so it holds for exactly
/// this value: no lookup by node id. Variants of a referenced type's inner nodes reach the parents for the Equal tests
/// only (coverage cycle 15c, AtcVariantUse).
and AtcVariant = {
    nodeId      : ReferenceToType                       // the node whose value differs
    what        : string                                // the node and the change, for the test's comment and message
    applyFnc    : CodegenScope -> InitFunctionResult    // writes the change on a copy of the value (same scope as initTestCaseFunc)
    // the node and the testCaseTypeIDsMap of the test value written there, when the change is another test value of
    // the node (coverage step 14d: the ACN validity of the changed value); None for a toggle or a SEQUENCE OF element
    replaces    : (ReferenceToType * Map<ReferenceToType, TestCaseValue>) option
    usedBy      : AtcVariantUse                         // which automatic tests may take the variant
    change      : AtcVariantChange                      // what the variant changes
    // coverage cycle 15h: the scope of the changed node from the value's scope (the scope applyFnc takes), so a test
    // can compare the node's active contents in the value and in its changed copy
    nodeScope   : CodegenScope -> CodegenScope
}

/// Coverage cycle 15c (round 7, George: option A): the variants that are new in the Equal tests since 15c are taken
/// only when they flip a presence flag, which T_Equal compares exactly. Another value may compare equal: a REAL within
/// Asn1Real_Equal's tolerance (`REAL (0.0 | 1.0 | 1.000001)`), or two automatic values that are the same value
/// (`data ('01'H | '00000001'B)`).
and AtcVariantChange =
    | PresenceFlip      // an OPTIONAL child's next test value (they alternate present / absent)
    | ValueChange       // another value, size, alternative, a toggle
    // coverage cycle 15o: a SEQUENCE OF of minimum size 0 emptied (0 elements instead of N > 0): T_Equal compares the
    // counts exactly, so the values differ for sure (as for a presence flip)
    | CountChange
    // coverage cycle 15v: a presence flag set against a WITH COMPONENTS mark (Asn1Child.Optionality AlwaysPresent /
    // AlwaysAbsent), so the value is invalid by the marks. MadeAbsent is the 15c variant (before 15v a PresenceFlip),
    // which every test of before 15v takes exactly as a PresenceFlip
    | MarkViolation of MarkFlip
    // coverage cycle 15v (W): no change; locates a node that this value holds (AtcVariant.nodeScope) for the witness
    // violation tests (DastTestCaseCreation.witnessViolationTestCases), which write the node's own constraint
    // violation there; never taken by an Equal or step-14d test
    | Witness

/// Coverage cycle 15v: which way a presence flag contradicts a WITH COMPONENTS mark.
and MarkFlip =
    | MadeAbsent        // an ALWAYS PRESENT child made absent
    | MadePresent       // an ALWAYS ABSENT child made present with its first automatic value

/// Coverage cycle 15c: the automatic tests that may take a variant. Monotone: a variant marked EqualityOnly stays
/// EqualityOnly when it is lifted further (DAstInitialize.ownTreeVariants), and it never has `replaces` (helper
/// DAstInitialize.equalityOnly), so it never reaches the step-14d tests. Every case but EqualityAndInconsistency is new
/// in the Equal tests since 15c and is taken there only when every automatic value of the type assignment sets every
/// component (DastTestCaseCreation.completeTestValues): T_Equal reads every presence flag, and the C / Ada initialisers
/// leave some unset (an OPTIONAL NULL, a child without automatic values), which the tests of before 15c already read.
and AtcVariantUse =
    // test_case_unequal_* (T_Equal must return FALSE) and, when `replaces` is Some, test_case_inconsistent_* (14d)
    | EqualityAndInconsistency
    // test_case_inconsistent_* (14d), and test_case_unequal_* on complete values: an inner node of an --acn-v2
    // reference site with ids of its own (14e E6-C; before 15c the step-14d tests only)
    | InconsistencyAndEquality
    // test_case_unequal_* only: an inner node of a reference whose ids the parent's test values do not key (an inner
    // variant of a reference lifted to its parent)
    | EqualityOnly
    // test_case_unequal_* only, and T_Equal(v2, v2) must return TRUE for the changed value: an ALWAYS PRESENT child
    // made absent (a value that must not be encoded). The reflexive check gives the MC/DC pair of `ret && exist.x`
    // (ret TRUE, x absent on both sides), which no other test value has. Lifted through inline parents only: through
    // a reference it becomes EqualityOnly (the referenced type's own test has the pair in the same function)
    | EqualityOnlyAndReflexive

type InitProcedure0 = {
    funcName:string;
    def:string;
    body:string
}
type InitGlobal = {
    globalName:string;
    def:string;
    body:string
}

type InitFunction = {
    initExpressionFnc       : unit -> string              // an expression that provides the default initialization.
    initExpressionGlobalFnc : unit -> string              // an expression that provides the default initialization for global constants.
                                                          // Always present; for empty sequences returns backend-specific syntax (C: "{}", Ada: "(null record)", Scala: "TypeName()").
    initProcedure           : InitProcedure0 option
    initFunction            : InitProcedure0 option                      // an expression that initializes the given type to a default value.
    initGlobal              : InitGlobal option                      // an expression that initializes the given type to a default value.

    initTas                 : (CodegenScope  -> InitFunctionResult)              // returns the statement(s) that defaults initialize this type (used in the init function)
    initByAsn1Value         : CodegenScope  -> Asn1ValueKind -> string           // returns the statement(s) that initialize according to the asn1value
    //initFuncBodyTestCases   : (CallerScope  -> InitFunctionResult) list         // returns a list of set the statement(s). Each set that initialize this type according to a specific test case
    automaticTestCases      : AutomaticTestCase list
    user_aux_functions      : (string*string) list
    nonEmbeddedChildrenFuncs  : InitFunction list      //a list with the first level child funcs which are not embedded by this
                                                       //InitFunction but the the function is called

}


type IsEqualBody =
    | EqualBodyExpression       of (CodegenScope -> CodegenScope -> (string*(LocalVariable list)) option)
    | EqualBodyStatementList    of (CodegenScope -> CodegenScope -> (string*(LocalVariable list)) option)

type EqualFunction = {
    isEqualFuncName     : string option               // the name of the equal function.
    isEqualFunc         : string option               // the body of the equal function
    isEqualFuncDef      : string option
    isEqualBody         : IsEqualBody                 // a function that  returns an expression or a statement list
    //isEqualBody2        : IsEqualBody2
}


type AnonymousVariable = {
    valueName           : string
    valueExpression      : string
    typeDefinitionName  : string
    valKind             : Asn1ValueKind        // the value
}

/// Whether the typedef of a constrained type already enforces its range (coverage step 11b): Ada declares ranged
/// subtypes (INTEGER, the Length of SIZE-constrained types) and enumerations, so a value of the type cannot violate
/// those constraints and IsConstraintValid does not check them at run time; C, Scala, Python and Rust typedefs
/// are base types.
type TypedefConstraintModel =
    | TypedefsAreBaseTypes
    | TypedefsEnforceRanges

/// Coverage step 14a: a change of one node's value for the Equal tests that another automatic test value cannot
/// give (a node with one test value; the content of a string with the same length). The result may violate the
/// node's constraints: only Equal is called on it.
type EqualityToggle =
    | ToggleInteger
    | ToggleReal
    | ToggleEnumerated
    | ToggleFirstChar               // IA5String / NumericString: character 0
    | ToggleByte of BigInteger      // OCTET STRING: this byte; BIT STRING: the first bit of this byte
    | ToggleBit of BigInteger       // BIT STRING: this bit (0-based)

/// Coverage cycle 15i: how the guarded Equal checks (value replacements) write the comparison of a node that holds
/// nothing to compare (a BIT / OCTET STRING or SEQUENCE OF fixed to SIZE (0); a node without contents).
type AtcEmptyComparison =
    /// statements that set the difference flag: the general form, which sets nothing here (C: a loop or memcmp over 0
    /// elements; an empty text for a node without contents)
    | EmptyComparisonAsWritten
    /// an expression that holds when the two values are the same there: this text (Ada "True"; a quantifier or a
    /// slice over 1 .. 0 is a GNAT "null range" warning, and `if  then` does not compile)
    | EmptyComparisonExpression of string

/// What a SEQUENCE component contributes to the Equal function of its SEQUENCE (coverage step 14i, E2).
type EqualChildPart =
    | EqualChildCompares of string * LocalVariable list    // a comparison: writes ret
    | EqualChildOmitted of string * (string * LocalVariable list)
                                    // a comment instead of a comparison that cannot find a difference (writes no ret);
                                    // the comparison is kept for a SEQUENCE that would compare nothing else
    | EqualChildCannotFail of string * string * LocalVariable list
    | EqualChildDataLess of string  // cycle 15w (Ada): a comment instead of the call of the Equal of a mandatory component
                                    // whose type holds no data (always TRUE); never compared
                                    // cycle 15q S8 (C): the call of the Equal of a type that holds no data (writes ret,
                                    // always TRUE), the comment that replaces the check after it when a part follows:
                                    // guarded by the check of the part before it, no check after it

/// How the init functions choose a primitive type's value (cycle i231a, q/issues.md Issues 231, 233, 234): C
/// `<T>_Initialize` (initTas, without -ig), the C -ig `<T>_constant` and the Ada `<T>_Init` (the constant's expression)
/// used to compute it separately, and for value sets, ENUMERATED subsets, BOOLEAN single values, string subtypes with a
/// narrower SIZE, string value sets and OBJECT IDENTIFIERs they gave values the type's own validator rejects.
/// InitValuesTheValidatorAccepts (C, Ada): one value per type, printed by all three, the first candidate (today's value
/// first) that a generation-time evaluator with the validator's semantics accepts (DAstInitialize.initValueCandidates);
/// none accepted: today's value. InitValuesAsMaster: Scala, Python, Rust keep their output.
type InitValueModel =
    | InitValuesAsMaster
    | InitValuesTheValidatorAccepts

/// Cycle i256 (q/issues.md Issues 256, 244): how the generated validator compares a REAL value with a constraint's
/// bounds once the value is stored in the target's REAL type. RealCheckDouble: value and bounds in double (C
/// -fpWordSize 8, Ada x86: Long_Float). RealCheckFloatValue: the value is stored as a float and compared with the
/// double literals (C -fpWordSize 4: asn1Real is float, promoted in the comparison). RealCheckFloatValueAndBounds:
/// value and literals are both Float (Ada stm32 / msp430 boards: Asn1Real is Standard.Float, a literal's printed text
/// is converted to it statically: rounded to 24 significant bits, truncated toward zero in the subnormal range, as
/// GNAT 13 evaluates it; DAstInitialize.gnatStaticFloat).
type InitRealCheck =
    | RealCheckDouble
    | RealCheckFloatValue
    | RealCheckFloatValueAndBounds

/// Cycle i231a: how the generated validator reads a string literal of a constraint that holds a NUL
/// ({"a", nul, "b"}). UpToFirstNul (C): strcmp / strchr stop at the NUL, so the literal equals the value "a" and its
/// characters after the NUL are not in a FROM set. WholeLiteral (Ada): ExpStringEqual compares getStringSize (the
/// characters before the first NUL) with the whole literal's length, so no value equals it, and stringContainsChar
/// searches the whole literal.
type StringLiteralNul =
    | UpToFirstNul
    | WholeLiteral

/// Whether a type's encoder calls its IsConstraintValid when that function cannot fail (coverage step 12a): C and
/// Ada skip the call and its check (a comment says why); Scala, Python and Rust keep it.
type EncoderValidationModel =
    | EncodersCallEveryValidation
    | EncodersSkipAlwaysValid               // C: ret is TRUE until a part sets it
    // Ada: without the call the encoder initialises result only where its body needs it (step 12b: the body's
    // EncodeOutcome.writes), so a body whose writes are not classified (a CHOICE, CONTAINING, ACN inserted fields)
    // keeps the call; primitives skip it as in 12a.
    | EncodersSkipAlwaysValidPrimitives

/// How a type's public decoder ends with its IsConstraintValid (cycle 15j). Ada, Scala, Python and Rust keep their
/// form (`return ret && V(...)` / Ada's `if result.Success then result := V(val); end if;`).
/// C (George, Q1 = b): a validator that cannot fail for any value is not called (stage A: `return ret;` + comment,
/// DAstUtilFunctions.decoderSkipsValidation); any other is called only after a successful decode, as its own
/// statement (`if (ret) { ret = V(...); } return ret;`, the C decode templates), or directly (`(void)ret; return
/// V(...);`) after a body that cannot fail (DAstUtilFunctions.decoderBodyCannotFail). The calls, their order and
/// *pErrCode are those of `return ret && V(...)`; the validator call is no longer a condition of a decision.
type DecoderValidationModel =
    | DecodersCallEveryValidation
    | DecodersSkipAlwaysValidGuardOthers

/// Cycle b4a (kappa-P, George 2026-11-28): what the success of a validator implies about its value, built by the same
/// function that builds the statement which establishes it (one per child / constraint), rendered as the validator's
/// `Post` (Ada, ILangGeneric.validatorPostconditions). A fact only names what the body checks on the path to success.
type ValidatorFact =
    | VfExp    of string                                                // a boolean expression: a child validator's
                                                                        // Success, a presence flag, a site SIZE
    | VfOptional of ValidatorFactOptional                               // OPTIONAL child: its facts under its presence
    | VfCase   of ValidatorFactCase                                     // CHOICE: the facts of each alternative
    | VfForAll of ValidatorFactForAll                                   // SEQUENCE OF: the facts of every element
and ValidatorFactOptional = {
    p            : string                                               // the SEQUENCE (as Sequence_OptionalChild)
    sAcc         : string
    sChName      : string
    childFacts   : ValidatorFact list
}
and ValidatorFactCase = {
    p            : string                                               // the CHOICE (p, sAcc of the `choice` macro)
    sAcc         : string
    alternatives : (string * ValidatorFact list) list                   // present-when name, facts
}
and ValidatorFactForAll = {
    p            : string                                               // the SEQUENCE OF and its bounds, as in the
    sAcc         : string                                               // validator loop (sequenceOf2)
    bIsFixedSize : bool
    nFixedSize   : BigInteger
    sIdx         : string                                               // the quantified index (j<level>)
    elementFacts : ValidatorFact list                                   // the facts of element sIdx
}

type IsValidFunction = {
    errCodes            : ErrorCode list
    funcName            : string option               // the name of the function. Valid only for TASes)
    func                : string option               // the body of the function
    funcDef             : string option               // function definition in header file
    funcBody            : CodegenScope -> ValidationStatement            //returns a list of validations statements

    alphaFuncs          : AlphaFunc list
    localVariables      : LocalVariable list
    anonymousVariables  : AnonymousVariable  list      //list with the anonymous asn1 values used in constraints and which must be declared.
                                                       //these are the bit and octet string values which cannot be expressed as single primitives in C/Ada
    nonEmbeddedChildrenValidFuncs  : IsValidFunction list         //a list with the first level child funcs which are not embedded by this
                                                       //IsValidFunction but the the function is called
    outcome             : ValidationOutcome
    postFacts           : CodegenScope -> ValidatorFact list    // cycle b4a: what success implies ([] when AlwaysValid)
}


/////////////////////////////////////////////////////////////////////


type IntegerSignedness =
    | Positive
    | TwosComplement

type IntegerEndiannessSize =
    | S16
    | S32
    | S64
with
    member this.bitSize =
        match this with
        | S16 -> 16
        | S32 -> 32
        | S64 -> 64

type IntegerEndianness =
    | Byte
    | Unbounded
    | LittleEndian of IntegerEndiannessSize
    | BigEndian of IntegerEndiannessSize

type AcnIntegerEncodingType = {
    signedness: IntegerSignedness
    endianness: IntegerEndianness
}

type AcnRealEncodingType =
    | BigEndian32
    | BigEndian64
    | LittleEndian32
    | LittleEndian64

type Asn1IntegerEncodingType =
    | FullyConstrainedPositive of bigint * bigint
    | FullyConstrained of bigint * bigint
    | SemiConstrainedPositive of bigint
    | SemiConstrained of bigint
    | UnconstrainedMax of bigint
    | Unconstrained

/////////////////////////////////////////////////////////////////////

type NestingScope = {
    acnOuterMaxSize: bigint
    uperOuterMaxSize: bigint
    nestingLevel: bigint
    nestingIx: bigint
    acnOffset: bigint
    uperOffset: bigint
    acnRelativeOffset: bigint
    uperRelativeOffset: bigint
    acnSiblingMaxSize: bigint option
    uperSiblingMaxSize: bigint option
    // The parents are ordered in ascendant (i.e. the head is a child of the second parent etc.)
    parents: (CodegenScope * Asn1AcnAst.Asn1Type) list
    // When a parent SEQUENCE has a post-encoding/pre-decoding function, this holds its
    // bitStreamPositions local variable name so nested SEQUENCEs can use it for save-position fields.
    parentSavePositionVar: string option
    // 'size deduced' support: total ACN size in bits of all components that follow the
    // current node up to the enclosing decoding-region boundary (CONTAINING container or
    // top-level PDU).  Compile-time constant by the region rules of Docs/deduced-size-spec.md.
    // The budget end of a deduced decode loop is <end of bitstream> - deducedTrailingBits.
    deducedTrailingBits: bigint
    // True for a traversal deliberately started in isolation from a type's real usage
    isStandaloneRender: bool
    // coverage step 12e: (selector, exemption ID) of the switch selectors whose value an earlier part of the same
    // function body has already restricted to the labels of a later switch on them: a CHOICE selector that a
    // determinant update switch rejected unless valid (ASN1SCC-COV-004), a determinant local that every update sets to
    // an enum item (ASN1SCC-COV-005). Every function body starts from NestingScope.init, so it never crosses a call.
    checkedSelectors: (string * string) list
    // coverage cycle 15s: the residues mod 8 of (position - alignment origin) at the start of this node, before its own
    // align-to-next, when the enclosing SEQUENCE proves them (set only for a SEQUENCE child, RegionPadding
    // alignResiduesBeforeChild; the alignment wrappers of AcnAlignment consume and clear it, so nested constructs never
    // inherit it)
    acnAlignResidues: Set<int> option
} with
    static member init (acnOuterMaxSize: bigint) (uperOuterMaxSize: bigint) (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list): NestingScope =
        {acnOuterMaxSize = acnOuterMaxSize; uperOuterMaxSize = uperOuterMaxSize; nestingLevel = 0I; nestingIx = 0I;
        acnRelativeOffset = 0I; uperRelativeOffset = 0I; acnOffset = 0I; uperOffset = 0I; acnSiblingMaxSize = None; uperSiblingMaxSize = None;
        parents = parents; parentSavePositionVar = None; deducedTrailingBits = 0I; isStandaloneRender = false; checkedSelectors = []; acnAlignResidues = None}
    /// coverage step 12e: the exemption that proves the default arm of a switch on `selector` unreachable here
    member this.selectorExemption (selector: string) (id: string) : string option =
        this.checkedSelectors |> List.tryPick (fun (s, i) -> if s = selector && i = id then Some id else None)
    member this.isInit: bool = this.nestingLevel = 0I && this.nestingIx = 0I

/// Whether the reads of a decoder can fail in the target language. C (and Scala, Python, Rust) decode
/// from a buffer of any length, so every read can fail (truncated stream). The Ada decoders require
/// the full-size stream in their precondition, so only value checks can fail.
type ReadFailureModel =
    | ReadsCanFail
    | ReadsCannotFail

/// Where the decoder of an ACN INTEGER with a mapping-function puts the wire value (q/issues.md Issues 58, 436). The
/// mapping-functions take and return the RTL integer type of the field's encoding (asn1SccUint / asn1SccSint, Asn1UInt /
/// Asn1Int: AcnPrimitives.mappingRtlType), and the wire value need not be a value of the field.
type MappedIntDecode =
    /// read into a temporary of that RTL type, mapped, checked against the field's range, then assigned (Ada)
    | MappedViaTemporary
    /// as MappedViaTemporary under -slim, where the field's type follows its range and may be narrower than the RTL
    /// type; without -slim the field has the RTL type and is decoded and mapped in place (C)
    | MappedViaTemporaryUnderSlim
    /// the field is decoded and mapped in place (Scala, Python, Rust)
    | MappedInPlace

/// How the encoder of an ACN INTEGER with a mapping-function writes the mapped value (q/issues.md Issue 475): the front
/// end does not check the field's range against the encoding when a mapping-function is present
/// (AcnCreateFromAntlr.checkIntHasEnoughSpace), so f_encode(v) may be a value the encoding cannot write.
type MappedIntEncode =
    /// f_encode(v) into a temporary of the RTL type, checked against the range the encoding writes (only the bounds
    /// narrower than that type), then written; out of range: the field's ACN encode error code (C, Ada)
    | MappedEncodeChecked
    /// f_encode(v) passed to the RTL write as it is (Scala, Python, Rust)
    | MappedEncodeUnchecked

/// q/issues.md Issue 460 (cycle ad1): where a known number meets the unsigned value of an --acn-v2 determinant ref
/// (ILangGeneric.acnDetValueLiteral): C converts a negative number implicitly on assignment and in a case label, but
/// gcc -Wsign-compare rejects it in a comparison; Ada needs the unsigned form everywhere.
type DetLiteralUse =
    /// assigned to the ref's value, passed to a PatchDet, a case label of a switch on the ref
    | DetAssigned
    /// compared with the ref's value (the present-when condition on a parameter, the Ada encoder contract)
    | DetCompared

/// q/issues.md Issue 460 (cycle ad1 code review R3): what the --acn-v2 literal of a negative number is
/// (ILangGeneric.acnDetNegativeLiteral). Decides whether the decode copy of an ENUMERATED field may store the item's
/// representation value as the ref's value.
type DetNegativeLiteral =
    /// the number itself (C converts it to the unsigned value; the representation value is the ref's value)
    | DetNegativeAsNumber
    /// the ref's unsigned value of the number (Ada Asn1UInt'Last - k): a negative representation value is not it
    | DetNegativeAsUnsignedValue

/// What a decode part does with `result` when it cannot fail (coverage step 10b).
type ResultWrite =
    | WritesResult          // an RTL call or a generated decoder that sets result (Post: result.Success)
    | NoResultWrite         // only _FullRange calls, which do not touch result

/// Whether a decode part can fail; decides the join with the next part (DAstUtilFunctions.nestItemsByOutcome).
type DecodeOutcome =
    | MayFail
    | AlwaysSucceeds of ResultWrite

type UPERFuncBodyResult = {
    funcBody            : string
    errCodes            : ErrorCode list
    localVariables      : LocalVariable list
    bValIsUnReferenced  : bool
    bBsIsUnReferenced   : bool
    resultExpr          : string option
    auxiliaries         : string list
    encOutcome          : EncodeOutcome     // encode only (coverage step 12b); decode bodies: EncodeOutcome.unknown
}
type UPerFunction = {
    funcName            : string option               // the name of the function
    func                : string option               // the body of the function
    funcDef             : string option               // function definition in header file
    funcBody            : NestingScope -> CodegenScope -> bool -> UPERFuncBodyResult option            // returns a list of validations statements. The bool indicates whether this was called from ACN context
    funcBody_e          : ErrorCode -> NestingScope -> CodegenScope -> bool -> UPERFuncBodyResult option // bool: whether called from ACN context
    auxiliaries         : string list
}

type IcdArgAux = {
    canBeEmbedded  : bool
    baseAsn1Kind   : string
    rowsFunc : IcdInnerTableFunc
    commentsForTas : string list
    scope : string
    name  : string option
}

type AcnFuncBodyResult = {
    funcBody            : string
    errCodes            : ErrorCode list
    localVariables      : LocalVariable list
    bValIsUnReferenced  : bool
    bBsIsUnReferenced   : bool
    resultExpr          : string option
    auxiliaries         : string list
    icdResult           : IcdArgAux option
    userDefinedFunctions : UserDefinedFunction list //a list of user defined functions prototypes used in this function body. Emitted at the begining of the source file
    encOutcome          : EncodeOutcome     // encode only (coverage step 12b); decode bodies: EncodeOutcome.unknown
}

type XERFuncBodyResult = {
    funcBody            : string
    errCodes            : ErrorCode list
    localVariables      : LocalVariable list
    encodingSizeInBytes : BigInteger
}

type XerTag =
    | XerLiteralConstant   of string        //tagValue
    | XerFunctionParameter of string*string //tagValue, prmName holding the tag value

type XerFunctionRec = {
    funcName            : string option               // the name of the function
    func                : string option               // the body of the function
    funcDef             : string option               // function definition in header file
    encodingSizeInBytes : BigInteger
    funcBody            : CodegenScope -> (XerTag option) -> (XERFuncBodyResult option)
    funcBody_e          : ErrorCode -> CodegenScope -> (XerTag option) -> (XERFuncBodyResult option)            //p, XmlTag,   returns a list of encoding/decoding statements
}

type XerFunction =
    | XerFunction of XerFunctionRec
    | XerFunctionDummy





type AcnFuncBody = State-> (AcnGenericTypes.RelativePath * AcnGenericTypes.AcnParameter) list -> NestingScope -> CodegenScope -> AcnFuncBodyResult option * State
type AcnFuncBodySeqComp = State-> (AcnGenericTypes.RelativePath * AcnGenericTypes.AcnParameter) list -> NestingScope -> CodegenScope -> string -> string -> AcnFuncBodyResult option * State

type AcnFunction = {
    funcName            : string option               // the name of the function. Valid only for TASes)
    func                : string option               // the body of the function
    funcDef             : string option               // function definition
    auxiliaries         : string list
    encodingSizeConstant: string                 // this string contains the constants with the number of bytes and bits needed for encoding this type
    // takes as input (a) any acn arguments and (b) the field where the encoding/decoding takes place
    // returns a list of acn encoding statements
    funcBody            : AcnFuncBody
    funcBodyAsSeqComp   : AcnFuncBodySeqComp
    isTestVaseValid     : AutomaticTestCase -> bool
    userDefinedFunctions : UserDefinedFunction list //a list of user defined functions prototypes used in this function body. Emitted at the begining of the source file
    icdTas              : IcdTypeAss option (* always present in Encode, always None in Decode *)
    // the error code of the type's own failures (q/issues.md Issue 108: the guard a SEQUENCE emits around a component
    // that is present when a BOOLEAN field is TRUE fails with the component's code)
    errCode             : ErrorCode
}

type EncodeDecodeTestFunc = {
    funcName            : string               // the name of the function
    func                : string               // the body of the function
    funcDef             : string               // function definition in header file
    filePrelude         : string option        // code emitted once at the top of the file holding the function (C: decode sweep helper)
}

type TestCaseFunction = {
    funcName            : string               // the name of the function
    func                : string               // the body of the function
    funcDef             : string               // function definition in header file
}

type Integer = {
    //bast inherited properties
    baseInfo             : Asn1AcnAst.Integer

    //DAst properties
    //baseTypeEquivalence: BaseTypesEquivalence<Integer>
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints

    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : IntegerValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction

    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    ////automaticTestCasesValues     : Asn1Value list

}

/// An ACN stream that holds only an ENUMERATED code which no item uses, for the
/// automatic tests of the ACN decoder's default arm (see AcnEnum.createInvalidCodeStream).
type AcnInvalidCodeStream = {
    code            : BigInteger
    codeVarName     : string        // constant that holds the code
    codeVarType     : string        // its target-language integer type
    encodeStatement : string        // writes codeVarName with the type's ACN integer encoding
    localVariables  : LocalVariable list
}

type Enumerated = {
    baseInfo             : Asn1AcnAst.Enumerated

    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //DAst properties
    //baseTypeEquivalence: BaseTypesEquivalence<Enumerated>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : EnumValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    acnInvalidCodeStream : AcnInvalidCodeStream option
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    ////automaticTestCasesValues     : Asn1Value list
}

type ObjectIdentifier = {
    baseInfo             : Asn1AcnAst.ObjectIdentifier

    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : ObjectIdentifierValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}

type TimeType = {
    baseInfo             : Asn1AcnAst.TimeType

    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : TimeValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}

type Real = {
    baseInfo             : Asn1AcnAst.Real

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints


    //baseTypeEquivalence: BaseTypesEquivalence<Real>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : RealValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}


type Boolean = {
    baseInfo             : Asn1AcnAst.Boolean

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //baseTypeEquivalence: BaseTypesEquivalence<Boolean>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : BooleanValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}


type NullType = {
    baseInfo             : Asn1AcnAst.NullType

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //baseTypeEquivalence: BaseTypesEquivalence<NullType>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    initFunction        : InitFunction
    //initialValue        : NullValue
    equalFunction       : EqualFunction
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option
}


type StringType = {
    baseInfo             : Asn1AcnAst.StringType

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //baseTypeEquivalence: BaseTypesEquivalence<StringType>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        :  StringValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}


type OctetString = {
    baseInfo             : Asn1AcnAst.OctetString


    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //baseTypeEquivalence: BaseTypesEquivalence<OctetString>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : OctetStringValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}



type BitString = {
    baseInfo             : Asn1AcnAst.BitString

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    //baseTypeEquivalence: BaseTypesEquivalence<BitString>
    //typeDefinition      : TypeDefinitionCommon
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    //initialValue        : BitStringValue
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option

    //automaticTestCasesValues     : Asn1Value list
}


type SequenceOf = {
    baseInfo            : Asn1AcnAst.SequenceOf
    childType           : Asn1Type

    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option
}


and AcnChild = {
    Name                        : StringLoc
    c_name                      : string
    rust_name                    : string
    id                          : ReferenceToType
    Type                        : Asn1AcnAst.AcnInsertedType
    typeDefinitionBodyWithinSeq : string
    funcBody                    : CommonTypes.Codec -> ((AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) -> NestingScope -> CodegenScope -> string-> (AcnFuncBodyResult option)            // returns a list of validations statements
    funcUpdateStatement         : AcnChildUpdateResult option                                    // vTarget,  pSrcRoot, return the update statement
    // --acn-v2 deferred determinant (no funcUpdateStatement): the value it takes for an
    // automatic test value, used only to filter the automatic tests
    deferredTestCaseFnc         : (AutomaticTestCase -> TestCaseValue option) option
    Comments                    : string array
    deps                        : Asn1AcnAst.AcnInsertedFieldDependencies
    initExpression              : string
} with
    member this.toAsn1AcnAst: Asn1AcnAst.AcnChild =
        {
            Name = this.Name
            id = this.id
            c_name = this.c_name
            rust_name = this.rust_name
            Type = this.Type
            Comments = this.Comments
        }

and SeqChildInfo =
    | Asn1Child of Asn1Child
    | AcnChild  of AcnChild
with
    member this.toAsn1AcnAst: Asn1AcnAst.SeqChildInfo =
        match this with
        | Asn1Child child -> Asn1AcnAst.Asn1Child child.toAsn1AcnAst
        | AcnChild child -> Asn1AcnAst.AcnChild child.toAsn1AcnAst

and Asn1Child = {
    Name                        : StringLoc
    _c_name                     : string
    _scala_name                 : string
    _python_name                 : string
    _ada_name                   : string
    _rust_name                  : string
    isEqualBodyStats            : CodegenScope -> CodegenScope -> EqualChildPart option
    Type                        : Asn1Type
    Optionality                 : Asn1AcnAst.Asn1Optionality option
    Comments                    : string array
} with
    member this.toAsn1AcnAst: Asn1AcnAst.Asn1Child =
        {
            Name = this.Name
            _c_name = this._c_name
            _scala_name = this._scala_name
            _python_name = this._python_name
            _ada_name = this._ada_name
            _rust_name = this._rust_name
            Type = this.Type.toAsn1AcnAst
            Optionality = this.Optionality
            asn1Comments = this.Comments |> Array.toList
            acnComments = []
        }




and Sequence = {
    baseInfo            : Asn1AcnAst.Sequence
    children            : SeqChildInfo list


    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option      // it is optional because some types do not require an IsValid function (e.g. an unconstrained integer)
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    //
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option
}




and ChChildInfo = {
    Name                        : StringLoc
    _c_name                     : string
    _scala_name                 : string
    _python_name                : string
    _ada_name                   : string
    _rust_name                  : string
    _present_when_name_private  : string // Does not contain the "_PRESENT". Not to be used directly by backends. Backends should use presentWhenName
    acnPresentWhenConditions    : AcnGenericTypes.AcnPresentWhenConditionChoiceChild list
    Comments                    : string array

    chType                      : Asn1Type
    Optionality                 : Asn1AcnAst.Asn1ChoiceOptionality option

    //DAst properties
    isEqualBodyStats    : CodegenScope -> CodegenScope  -> string*(LocalVariable list)
}

and AcnChoiceEncClass =
    | CEC_uper
    | CEC_enum          of (Asn1AcnAst.ReferenceToEnumerated * Asn1AcnAst.Determinant)
    | CEC_presWhen
    with
        override this.ToString () =
            match this with
            | CEC_uper           -> "CEC_uper"
            | CEC_enum  (a,b)    -> sprintf "CEC_enum(%s)" b.id.AsString
            | CEC_presWhen       -> "CEC_presWhen"



and Choice = {
    baseInfo            : Asn1AcnAst.Choice
    children            : ChChildInfo list
    ancEncClass         : AcnChoiceEncClass
    //DAst properties
    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option
}


and ReferenceType = {
    baseInfo            : Asn1AcnAst.ReferenceType
    resolvedType        : Asn1Type

    constraintsAsn1Str  : string list   //an ASN.1 representation of the constraints
    definitionOrRef     : TypeDefinitionOrReference
    printValue          : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string
    initFunction        : InitFunction
    equalFunction       : EqualFunction
    isValidFunction     : IsValidFunction option
    uperEncFunction     : UPerFunction
    uperDecFunction     : UPerFunction
    acnEncFunction      : AcnFunction
    acnDecFunction      : AcnFunction
    xerEncFunction      : XerFunction
    xerDecFunction      : XerFunction
    uperEncDecTestFunc  : EncodeDecodeTestFunc option
    acnEncDecTestFunc   : EncodeDecodeTestFunc option
    xerEncDecTestFunc   : EncodeDecodeTestFunc option
}

/// The update of an ACN determinant (coverage step 12c): its text, whether it sets the determinant on every path, and
/// what it writes to ret / result.
and AcnChildUpdate = {
    updateBody  : string
    init        : DeterminantInit
    updOutcome  : EncodeOutcome
    // coverage step 12e: the CHOICE selectors (`<choice path><access>kind`) whose switch in the update rejects every
    // value without an alternative (default arm: ret = FALSE), and whether every assignment of the update writes an enum
    // item (CHOICE determinant updates only)
    checkedSelectors    : string list
    writesOnlyEnumItems : bool
}

and AcnChildUpdateResult = {
    icdComments              : string list
    // bForceInitFlag: set the _is_initialized flag whatever the flag model (the sources of a MultiAcnUpdate: it reads them)
    updateAcnChildFnc        : AcnChild -> NestingScope -> CodegenScope -> CodegenScope -> bool -> AcnChildUpdate
    //Given an automatic test case (which includes a map with the IDs of the involved types), this function
    //checks if the automatic test case contains a type which depends on this acn Child. If this is true
    // it returns the value of the dependency, otherwise none
    //if the acn child depends on multiple ASN.1 types then this function (multi ACN update) checks that all ASN.1 types
    //have value and the value is the same. In this case the value is returned. Otherwise none
    testCaseFnc : AutomaticTestCase -> TestCaseValue option
    errCodes    : ErrorCode list
    localVariables      : LocalVariable list
    //userDefinedFunctions : UserDefinedFunction list //a list of user defined functions prototypes used in this function body. Emitted at the begining of the source file
}

and DastAcnParameter = {
    name        : string
    c_name      : string
    rust_name   : string
    asn1Type    : AcnGenericTypes.AcnParamType
    loc         : SrcLoc
    id          : ReferenceToType
    typeDefinitionBodyWithinSeq : string
} with
    member this.toAcnGeneric: AcnGenericTypes.AcnParameter =
        {
            name = this.name
            asn1Type = this.asn1Type
            loc = this.loc
            id = this.id
        }


and Asn1Type = {
    id              : ReferenceToType
    acnAlignment    : AcnGenericTypes.AcnAlignment option
    acnParameters   : DastAcnParameter list
    Location        : SrcLoc //Line no, Char pos
    moduleName      : string
    //when inheritInfo has a value it indicates that this type is
    //a specialization of a reference type.
    inheritInfo   : InheritanceInfo option

    //it simply indicates that this type is under a type assignment
    typeAssignmentInfo  : AssignmentInfo option

    Kind            : Asn1TypeKind
    unitsOfMeasure  : string option
    referencedBy    : TypeAssignmentInfo list
} with
    member this.toAsn1AcnAst: Asn1AcnAst.Asn1Type =
        {
            id = this.id
            parameterizedTypeInstance = false
            Kind = this.Kind.baseKind
            acnAlignment = this.acnAlignment
            acnParameters = this.acnParameters |> List.map (fun p -> p.toAcnGeneric)
            Location = this.Location
            moduleName = this.moduleName
            acnLocation = None
            inheritInfo = this.inheritInfo
            typeAssignmentInfo = this.typeAssignmentInfo
            acnEncSpecPosition = None
            acnEncSpecAntlrSubTree = None
            unitsOfMeasure = this.unitsOfMeasure
            referencedBy = this.referencedBy
        }


and Asn1TypeKind =
    | Integer           of Integer
    | Real              of Real
    | IA5String         of StringType
    | OctetString       of OctetString
    | NullType          of NullType
    | BitString         of BitString
    | Boolean           of Boolean
    | Enumerated        of Enumerated
    | ObjectIdentifier  of ObjectIdentifier
    | SequenceOf        of SequenceOf
    | Sequence          of Sequence
    | Choice            of Choice
    | ReferenceType     of ReferenceType
    | TimeType          of TimeType
with
    member this.baseKind: Asn1AcnAst.Asn1TypeKind =
        match this with
        | Integer k -> Asn1AcnAst.Integer k.baseInfo
        | Real k -> Asn1AcnAst.Real k.baseInfo
        | IA5String k -> Asn1AcnAst.IA5String k.baseInfo
        | OctetString k -> Asn1AcnAst.OctetString k.baseInfo
        | NullType k -> Asn1AcnAst.NullType k.baseInfo
        | BitString k -> Asn1AcnAst.BitString k.baseInfo
        | Boolean k -> Asn1AcnAst.Boolean k.baseInfo
        | Enumerated k -> Asn1AcnAst.Enumerated k.baseInfo
        | ObjectIdentifier k -> Asn1AcnAst.ObjectIdentifier k.baseInfo
        | SequenceOf k -> Asn1AcnAst.SequenceOf k.baseInfo
        | Sequence k -> Asn1AcnAst.Sequence k.baseInfo
        | Choice k -> Asn1AcnAst.Choice k.baseInfo
        | ReferenceType k -> Asn1AcnAst.ReferenceType k.baseInfo
        | TimeType k -> Asn1AcnAst.TimeType k.baseInfo
    member this.isValidFunction: IsValidFunction option =
        match this with
        | Integer k -> k.isValidFunction
        | Real k -> k.isValidFunction
        | IA5String k -> k.isValidFunction
        | OctetString k -> k.isValidFunction
        | NullType k -> None
        | BitString k -> k.isValidFunction
        | Boolean k -> k.isValidFunction
        | Enumerated k -> k.isValidFunction
        | ObjectIdentifier k -> k.isValidFunction
        | SequenceOf k -> k.isValidFunction
        | Sequence k -> k.isValidFunction
        | Choice k -> k.isValidFunction
        | ReferenceType k -> k.isValidFunction
        | TimeType k -> k.isValidFunction
    member this.BaseAsn1Type =
        match this with
        | Integer _ -> "INTEGER"
        | Real _ -> "REAL"
        | IA5String _ -> "IA5String"
        | OctetString _ -> "OCTET STRING"
        | NullType _ -> "NULL"
        | BitString _ -> "BIT STRING"
        | Boolean _ -> "BOOLEAN"
        | Enumerated _ -> "ENUMERATED"
        | ObjectIdentifier _ -> "OBJECT IDENTIFIER"
        | SequenceOf _ -> "SEQUENCE OF"
        | Sequence _ -> "SEQUENCE"
        | Choice _ -> "CHOICE"
        | ReferenceType _ -> "REFERENCE"
        | TimeType _ -> "TIME"

let getNextValidErrorCode (cur:State) (errCodeName:string) (comment:string option) (fieldPath: string) =
    TL "getNextValidErrorCode" (fun () ->
    let rec getErrorCode (errCodeName:string) =
        match cur.curErrCodeNames.Contains errCodeName with
        | false -> {ErrorCode.errCodeName = errCodeName; errCodeValue = cur.currErrorCode; comment=comment; fieldPath=fieldPath}
        | true  ->
            getErrorCode (errCodeName + "_2")

    let errCode = getErrorCode (errCodeName.ToUpper())
    errCode, {cur with currErrorCode = cur.currErrorCode + 1; curErrCodeNames = cur.curErrCodeNames.Add errCode.errCodeName})


let getStateHash (state:State) =
    let getMd5Hash (input: string) =
        use md5 = MD5.Create()
        let inputBytes = Encoding.UTF8.GetBytes(input)
        let hashBytes = md5.ComputeHash(inputBytes)
        BitConverter.ToString(hashBytes).Replace("-", "").ToLowerInvariant()
    let complete_state = state.curErrCodeNames |> Seq.StrJoin "#"
    let hash = getMd5Hash complete_state
    hash


type TypeAssignment = {
    Name:StringLoc
    c_name:string
    scala_name:string
    python_name:string
    ada_name:string
    rust_name:string
    Type:Asn1Type
    Comments: string array
}

type ValueAssignment = {
    Name    :StringLoc
    c_name  :string
    scala_name:string
    python_name:string
    ada_name:string
    rust_name:string
    Type    :Asn1Type
    Value   :Asn1Value
}




type Asn1Module = {
    Name : StringLoc
    TypeAssignments : list<TypeAssignment>
    ValueAssignments : list<ValueAssignment>
    Imports : list<Asn1Ast.ImportedModule>
    Exports : Asn1Ast.Exports
    Comments : string array
}

type Asn1File = {
    FileName:string;
    Tokens: IToken array
    Modules : list<Asn1Module>
}

type ProgramUnit = {
    name                    : string
    testcase_name           : string
    specFileName            : string
    bodyFileName            : string
    testcase_specFileName   : string
    testcase_bodyFileName   : string
    sortedTypeAssignments   : TypeAssignment list
    valueAssignments        : ValueAssignment list
    importedProgramUnits    : string list
    importedTypes           : string list
    importedUserModules     : string list
}


type AstRoot = {
    Files        : Asn1File list
    deps         :Asn1AcnAst.AcnInsertedFieldDependencies
    acnConstants : Map<string, BigInteger>
    args         : CommandLineSettings
    programUnits : ProgramUnit list
    lang         : ProgrammingLanguage
    acnParseResults:CommonTypes.AntlrParserResult list //used in ICDs to regenerate with collors the initial ACN input
    icdHashes   : Map<String, IcdTypeAss list>
    callersSet  : Set<Caller>
    // cycle g100-3b: State.siteValidatorCalls at the end of the construction (the validator a reference node's validation
    // calls, by the node's id), for the automatic tests that need the function a node calls
    siteValidatorCalls : Map<string, string>
}


type TC_Param_Direction = TC_IN | TC_OUT | TC_INOUT
type TC_Param = {
    name : string
    direction : TC_Param_Direction
    typeName : string
}

type TC_ExpressionType =
    | TC_INTEGER
    | TC_REAL
    | TC_STRING
    | TC_BOOL
    | TC_COMPLEX

type TC_Statement =
    | ReturnStatement       of      TC_Expression
    | CompositeStatement    of      TC_Statement list
    | AssignmentStatement   of      TC_Expression*TC_Expression
    | ForStatement          of      {|initExp:TC_Expression; termination : TC_Expression; incrementExpression : TC_Expression; innerStatement:TC_Statement|}
    | WhileStatement        of      {|whileTrueExp : TC_Expression; innerStatement:TC_Statement|}
    | IfStatement           of      {| ifelsif : {|whileTrueExp : TC_Expression; innerStatement:TC_Statement|} list; elseStatement: TC_Statement option |}


and TC_Expression =
    | TC_EqExpression              of TC_Expression*TC_Expression
    | TC_GtExpression              of TC_Expression*TC_Expression
    | TC_GteExpression             of TC_Expression*TC_Expression
    | TC_ReferenceToVariable       of TC_ExpressionType*string
    | TC_Literal                   of TC_ExpressionType*string
    | TC_AccessToField             of TC_Expression * string
    | TC_AccessToArrayElement      of TC_Expression * TC_Expression


type TC_Function = {
    name            : string
    returnTypeName  : string
    parameters      : TC_Param list
    body            : TC_Statement list
}

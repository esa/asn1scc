module DAstUPer
open System
open System.Numerics
open System.Globalization
open System.IO

open FsUtils
open CommonTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language
open FragmentationLayout

let callBaseTypeFunc (lm:LanguageMacros) = lm.uper.call_base_type_func
let callSuperclassFunc (lm:LanguageMacros) = lm.uper.call_superclass_func

let sparkAnnotations (lm:LanguageMacros)  = lm.uper.sparkAnnotations

let nestChildItems  (lm:LanguageMacros) (codec:CommonTypes.Codec) children =
    DAstUtilFunctions.nestItems lm.isvalid.JoinItems2 children

let adaptArgument (lm: LanguageMacros) (codec: CommonTypes.Codec) (p: CodegenScope): string * string option =
    // For Copy decoding kind, the return expression is the variable in which we save the decoding result
    match codec with
    | Encode ->
        let v = lm.lg.getValue p.accessPath
        v, None
    | Decode ->
        match lm.lg.decodingKind with
        | InPlace ->
            let v = lm.lg.getPointer p.accessPath
            v, None
        | Copy ->
            let res = p.accessPath.asIdentifier lm.lg
            res, Some res

let adaptArgumentPtr (lm: LanguageMacros) (codec: CommonTypes.Codec) (p: CodegenScope): string * string option =
    match codec, lm.lg.decodingKind with
    | Decode, Copy ->
        let res = p.accessPath.asIdentifier lm.lg
        res, Some res
    | Encode, _ ->
        let v = lm.lg.getPointer p.accessPath
        v, None
    | Decode, _ ->
        let v = lm.lg.getPointer p.accessPath
        v, None

let adaptArgumentValue (lm: LanguageMacros) (codec: CommonTypes.Codec) (p: CodegenScope): string * string option =
    match codec, lm.lg.decodingKind with
    | Decode, Copy ->
        let res = p.accessPath.asIdentifier lm.lg
        res, Some res
    | _ -> lm.lg.getValue p.accessPath, None

let joinedOrAsIdentifier (lm: LanguageMacros) (codec: CommonTypes.Codec) (p: CodegenScope) : string * string option =
    match codec, lm.lg.decodingKind with
    | Decode, Copy ->
        let resExpr = p.accessPath.asIdentifier lm.lg
        resExpr, Some resExpr
    | _ -> p.accessPath.joined lm.lg, None

let paramValueOrIdentifier (lm: LanguageMacros) (codec: CommonTypes.Codec) (t: Asn1AcnAst.Asn1Type) (p: CodegenScope) : string * string option =
    match codec, lm.lg.decodingKind with
    | Decode, Copy ->
        let resExpr = ToC (lm.lg.getParamValue t p.accessPath codec)
        resExpr, Some resExpr
    | _ -> lm.lg.getParamValue t p.accessPath codec, None

//TODO
//1.Decode functions (and perhaps encode function) must check if the decode value is within the constraints (currently, implemented only for Integers and for case IntUnconstrainedMax )
//2.Fragmentation


let internal createUperFunction (r:Asn1AcnAst.AstRoot)
                                (lm:LanguageMacros)
                                (codec:CommonTypes.Codec)
                                (t:Asn1AcnAst.Asn1Type)
                                (typeDefinition:TypeDefinitionOrReference)
                                (baseTypeUperFunc : UPerFunction option)
                                (isValidFunc: IsValidFunction option)
                                (funcBody_e: ErrorCode -> NestingScope -> CodegenScope -> bool -> UPERFuncBodyResult option)
                                soSparkAnnotations
                                (funcDefAnnots: string list)
                                (us:State)  =
    let typeDef = lm.lg.getTypeDefinition t.FT_TypeDefinition
    let funcName = lm.lg.getUPerFuncName r codec t typeDef
    let errCodeName = ToC ("ERR_UPER" + ((lm.lg.codecSuffix codec).ToUpper()) + "_" + ((t.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")))
    let errFieldPath = match t.id.AcnAbsPath |> Seq.skip 1 |> Seq.toList with [] -> "" | first :: rest -> (String.concat "." ((r.args.TypePrefix + first) :: rest)).Replace("#","elm")
    let errCode, ns = getNextValidErrorCode us errCodeName None errFieldPath
    let soInitFuncName = lm.lg.getFuncNameGeneric typeDefinition (lm.init.methodNameSuffix())
    let EmitTypeAssignment = lm.uper.EmitTypeAssignment
    let EmitTypeAssignment_def = lm.uper.EmitTypeAssignment_def
    let EmitTypeAssignment_def_err_code = lm.uper.EmitTypeAssignment_def_err_code

    let funcBody = (funcBody_e errCode)
    // coverage step 10b: a decoder that cannot fail states result.Success in its contract and its wrapper does not
    // test it; one that never writes result (only _FullRange calls) defines it first (DecodeOutcome.fs)
    let decodeOutcome =
        match codec with
        | Decode -> DecodeOutcome.uper r lm t
        | Encode -> MayFail
    let soSparkAnnotations =
        match decodeOutcome, soSparkAnnotations with
        | AlwaysSucceeds _, Some _  -> Some (lm.uper.sparkAnnotationsAlwaysSucceeds (lm.lg.getLongTypedefName typeDefinition))
        | AlwaysSucceeds _, None
        | MayFail, _                -> soSparkAnnotations
    let bAlwaysSucceeds =
        match decodeOutcome with
        | AlwaysSucceeds _ -> true
        | MayFail          -> false
    // coverage step 10c: val is `in out` when the decoder may leave it partly written; the wrapper initialises it
    // (a type assignment that is a reference has no init function of its own: the referenced type's)
    let soValInitFuncName =
        match soInitFuncName with
        | Some _ -> soInitFuncName
        | None   -> Some (lm.lg.getLongTypedefName typeDefinition + lm.init.methodNameSuffix())
    let bValInOut =
        match codec with
        | Decode -> DecodeOutcome.valInOut (DecodeOutcome.uperValWrite r lm t) soValInitFuncName
        | Encode -> false
    let p = lm.lg.getParamType t codec
    let varName = p.accessPath.rootId
    let sStar = lm.lg.getStar p.accessPath
    let isValidFuncName = match isValidFunc with None -> None | Some f -> f.funcName
    let func, funcDef, auxiliaries,ns2 =
            match funcName  with
            | None              -> None, None, [], ns
            | Some funcName     ->
                let content = funcBody (NestingScope.init t.acnMaxSizeInBits t.uperMaxSizeInBits []) p false
                // coverage step 12b: what the encoder's body does (an empty body writes nothing)
                let bodyOutcome =
                    match content with
                    | Some c -> encodeOutcomeOf codec c.encOutcome
                    | None   -> encodeOutcomeOf codec EncodeOutcome.noWrite
                // coverage step 12a: an encoder does not call a validity function that cannot fail; cycle 15j: nor
                // does the decoder end with one (C)
                let bValidityCannotFail = DAstUtilFunctions.codecSkipsValidation lm codec us.emittedValidatorOutcomes isValidFunc t bodyOutcome
                let bValidityCalled = isValidFuncName.IsSome && not bValidityCannotFail
                // coverage step 12b: an encoder that cannot fail states result.Success in its contract (Ada)
                let soSparkAnnotations =
                    match codec, bodyOutcome.canFail || bValidityCalled, soSparkAnnotations with
                    | Encode, false, Some _ -> Some (lm.uper.sparkAnnotationsAlwaysSucceeds (lm.lg.getLongTypedefName typeDefinition))
                    | Encode, _, _
                    | Decode, _, _          -> soSparkAnnotations
                // coverage step 12b: without a validity call the Ada encoder initialises result before the body,
                // unless the body writes it on every path before reading it (C: ret is initialised in its
                // declaration, the macro is empty)
                let encodeResultInit (bValidity:bool) (body:string) =
                    match codec, bValidity, bodyOutcome.writes, lm.uper.decode_result_init () with
                    | Encode, false, (NoWrite | SometimesWrites | ReadsFirst | WritesUnknown), sInit when sInit <> "" -> sInit + "\n" + body
                    | Encode, _, _, _
                    | Decode, _, _, _   -> body
                let withEncodeResultInit = encodeResultInit bValidityCalled
                // coverage step 14q (Q3 b): an encoder that validates its value is split (Ada): the body without the
                // validation, and the _aux = validation + call of the body. Not when the body's writes are unknown (the
                // body's result initialisation could be an unused assignment) or empty
                let bSplit =
                    match codec, lm.lg.encoderBodySplit && bValidityCalled, content, bodyOutcome.writes with
                    | Encode, true, Some _, (NoWrite | AlwaysWrites | SometimesWrites | ReadsFirst) -> true
                    | Encode, _, _, _
                    | Decode, _, _, _ -> false
                let bodyFuncName = funcName + "_Body"
                // cycle b4a (kappa-P): a split encoder whose body cannot fail succeeds on every valid value (it validates
                // and calls the body, whose Post states result.Success); stated in its contract for the callers of other
                // packages
                let soSparkAnnotations =
                    match lm.lg.validatorPostconditions && bSplit && not bodyOutcome.canFail, isValidFuncName, soSparkAnnotations with
                    | true, Some vf, Some _ -> Some (lm.uper.sparkAnnotationsEncValidSucceeds (lm.lg.getLongTypedefName typeDefinition) vf varName)
                    | _, _, _               -> soSparkAnnotations
                let sInitialExp =
                    // ST wraps non-null strings, including "", as truthy values.
                    match content with
                    | Some _ -> null
                    | None ->
                        match codec, lm.lg.initMethod with
                        | Decode, InitMethod.Function -> soInitFuncName.orElse null
                        | Encode, InitMethod.Function
                        | Encode, InitMethod.Procedure
                        | Decode, InitMethod.Procedure -> null
                let bodyResult_funcBody, errCodes,  bodyResult_localVariables, bBsIsUnreferenced, bVarNameIsUnreferenced, auxiliaries =
                    match content with
                    | None              ->
                        let emptyStatement = withEncodeResultInit lm.lg.emptyStatement
                        emptyStatement, [], [], true, isValidFuncName.IsNone || bValidityCannotFail, []
                    | Some bodyResult   ->
                        let body =
                            match codec, lm.lg.decodeReadFailureModel with
                            | Decode, ReadsCannotFail when DecodeOutcome.uperNeedsResultInit r lm t ->
                                lm.uper.decode_result_init () + "\n" + bodyResult.funcBody
                            | Decode, ReadsCannotFail
                            | Decode, ReadsCanFail      -> bodyResult.funcBody
                            | Encode, _                 -> withEncodeResultInit bodyResult.funcBody
                        // an encoder's val is referenced by its validity call when it makes one (coverage step 12a)
                        let bValIsUnReferenced = bodyResult.bValIsUnReferenced && not (codec = Encode && isValidFuncName.IsSome && not bValidityCannotFail)
                        // cycle 15j: a decoder without its final validity call (C) references val only in its body
                        let bValIsUnReferenced =
                            match codec, bValidityCannotFail && isValidFuncName.IsSome with
                            | Decode, true  ->
                                bValIsUnReferenced ||
                                    not (DAstUtilFunctions.decoderBodyNamesValue varName (body :: (bodyResult.localVariables |> List.map lm.lg.getLocalVariableDeclaration)))
                            | Decode, false
                            | Encode, _     -> bValIsUnReferenced
                        body, bodyResult.errCodes, bodyResult.localVariables, bodyResult.bBsIsUnReferenced, bValIsUnReferenced, bodyResult.auxiliaries
                // cycle 15j round 4: a C decoder whose body cannot fail calls its validator directly (bAlwaysSucceeds of
                // the C decode templates; for C DecodeOutcome is always MayFail, so this is the only way it becomes true)
                let bAlwaysSucceedsT =
                    match codec, isValidFuncName.IsSome && not bValidityCannotFail with
                    | Decode, true  -> bAlwaysSucceeds || DAstUtilFunctions.decoderBodyCannotFail lm bodyResult_funcBody
                    | Decode, false
                    | Encode, _     -> bAlwaysSucceeds
                let lvars = bodyResult_localVariables |> List.map(fun (lv:LocalVariable) -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct
                let precondAnnots = lm.lg.generatePrecond r UPER t codec
                let postcondAnnots = lm.lg.generatePostcond r UPER p t codec
                let func =
                    match bSplit, content with
                    | true, Some bodyResult ->
                        // the body states result.Success in its contract when it cannot fail; the _aux keeps its own.
                        // Cycle b4a (kappa-P): the body requires a valid value (its callers validated it: the _aux, the
                        // bodies of the same package after their own validation, DAstUtilFunctions.encodeCallTarget)
                        let soBodyAnnotations =
                            match lm.lg.validatorPostconditions, isValidFuncName, bodyOutcome.canFail, soSparkAnnotations with
                            | true, Some vf, bCanFail, Some _ -> Some (lm.uper.sparkAnnotationsEncBody (lm.lg.getLongTypedefName typeDefinition) vf varName (not bCanFail))
                            | _, _, false, Some _             -> Some (lm.uper.sparkAnnotationsAlwaysSucceeds (lm.lg.getLongTypedefName typeDefinition))
                            | _, _, _, _                      -> soSparkAnnotations
                        let body = lm.uper.EmitEncodeBodyProcedure varName bodyFuncName (lm.lg.getLongTypedefName typeDefinition) lvars (encodeResultInit false bodyResult.funcBody) soBodyAnnotations bodyResult.bBsIsUnReferenced bodyResult.bValIsUnReferenced (bodyResult.funcBody.Contains "nCurOffset")
                        let callBody = lm.uper.call_base_type_func varName bodyFuncName codec
                        let aux = EmitTypeAssignment varName sStar funcName isValidFuncName  (lm.lg.getLongTypedefName typeDefinition) Seq.empty callBody soSparkAnnotations sInitialExp (t.uperMaxSizeInBits = 0I) false false soValInitFuncName funcDefAnnots precondAnnots postcondAnnots bAlwaysSucceeds false bValidityCannotFail codec
                        Some (body + "\n\n" + aux)
                    | _, _ ->
                        Some(EmitTypeAssignment varName sStar funcName isValidFuncName  (lm.lg.getLongTypedefName typeDefinition) lvars  bodyResult_funcBody soSparkAnnotations sInitialExp (t.uperMaxSizeInBits = 0I) bBsIsUnreferenced bVarNameIsUnreferenced soValInitFuncName funcDefAnnots precondAnnots postcondAnnots bAlwaysSucceedsT (bValInOut && not bVarNameIsUnreferenced) bValidityCannotFail codec)

                let errCodStr = errCodes |> List.map(fun x -> (EmitTypeAssignment_def_err_code x.errCodeName) (BigInteger x.errCodeValue) x.fieldPath)
                // coverage step 14c2a: a full-index CHOICE writes all of its `in out` val (DecodeOutcome.uperValInitUnused)
                let bValInitUnused = bValInOut && not bVarNameIsUnreferenced && codec = Decode && DecodeOutcome.uperValInitUnused r lm t
                let funcDef = Some(EmitTypeAssignment_def varName sStar funcName  (lm.lg.getLongTypedefName typeDefinition) errCodStr (t.uperMaxSizeInBits = 0I) (BigInteger (ceil ((double t.uperMaxSizeInBits)/8.0))) ( t.uperMaxSizeInBits) soSparkAnnotations (t.uperMaxSizeInBits = 0I) (bValInOut && not bVarNameIsUnreferenced) bValInitUnused codec)
                // coverage step 12b: what a call of this encoder does, for the parents' joins (C calls it with
                // bCheckConstraints = FALSE; Ada's call validates unless the encoder skips it)
                let ns =
                    match codec with
                    | Encode ->
                        let callCanFail = bodyOutcome.canFail || (lm.lg.encodeCallValidates && bValidityCalled)
                        let ns = {ns with encodeCallOutcomes = ns.encodeCallOutcomes.Add (encodeCallKey lm t.id.ModName funcName, EncodeOutcome.call funcName callCanFail)}
                        // coverage step 14q (Q3 b): the body of a split encoder, for the callers of the same package
                        match bSplit, isValidFuncName with
                        | true, Some vf ->
                            let b = {bodyFuncName = bodyFuncName; outcome = EncodeOutcome.call bodyFuncName bodyOutcome.canFail; validatorKey = encodeCallKey lm t.id.ModName vf; modName = ToC t.id.ModName}
                            {ns with encodeBodies = ns.encodeBodies.Add (encodeCallKey lm t.id.ModName funcName, b)}
                        | true, None
                        | false, _ -> ns
                    | Decode ->
                        // cycle 15q S4 (C): whether a call of this decoder can return FALSE (State.decodeCallCannotFail;
                        // the rule of AcnFunctionWrapper.createAcnFunction)
                        match lm.lg.decodeJoinsByWrites with
                        | true  ->
                            let bBodyCannotFail = DAstUtilFunctions.decoderBodyCannotFail lm bodyResult_funcBody
                            let bValidityCannotFail = isValidFuncName.IsNone || bValidityCannotFail || DecodeOutcome.intOneValueAccepted lm false t
                            {ns with decodeCallCannotFail = ns.decodeCallCannotFail.Add (encodeCallKey lm t.id.ModName funcName, bBodyCannotFail && bValidityCannotFail)}
                        | false -> ns
                let ns2 =
                    match t.id.topLevelTas with
                    | None -> ns
                    | Some tasInfo ->
                        let caller = {Caller.typeId = tasInfo; funcType= UperEncDecFunctionType}
                        let callee = {Callee.typeId = tasInfo; funcType=IsValidFunctionType}
                        let ns2 = addFunctionCallToState ns caller callee
                        match codec, lm.lg.initMethod with
                        | Decode, InitMethod.Function ->
                            // Ada decoders start from the init value (`val := T_Init` in the wrappers of an
                            // empty or `in out` decoder, the init expressions of the CHOICE decode arms).
                            // Retain that initializer when -icdPdus selects a caller (cycle i231b round 2: for
                            // every decoder, not only the empty ones).
                            addFunctionCallToState ns2 caller {callee with funcType=InitFunctionType}
                        | Encode, InitMethod.Function
                        | Encode, InitMethod.Procedure
                        | Decode, InitMethod.Procedure -> ns2

                func, funcDef, auxiliaries, ns2


    let ret =
        {
            UPerFunction.funcName      = funcName
            func                       = func
            funcDef                    = funcDef
            funcBody                   = funcBody
            funcBody_e                 = funcBody_e
            auxiliaries                = auxiliaries
        }
    ret, ns2

let getIntDecFuncSuffix (intClass:Asn1AcnAst.IntegerClass) =
    match intClass with
    | Asn1AcnAst.ASN1SCC_Int8      _ -> "Int8"
    | Asn1AcnAst.ASN1SCC_Int16     _ -> "Int16"
    | Asn1AcnAst.ASN1SCC_Int32     _ -> "Int32"
    | Asn1AcnAst.ASN1SCC_Int64     _ -> ""
    | Asn1AcnAst.ASN1SCC_Int       _ -> ""
    | Asn1AcnAst.ASN1SCC_UInt8     _ -> "UInt8"
    | Asn1AcnAst.ASN1SCC_UInt16    _ -> "UInt16"
    | Asn1AcnAst.ASN1SCC_UInt32    _ -> "UInt32"
    | Asn1AcnAst.ASN1SCC_UInt64    _ -> ""
    | Asn1AcnAst.ASN1SCC_UInt      _ -> ""

let castPp (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) codec pp (intClass:Asn1AcnAst.IntegerClass) encFuncBits =
    match codec with
    | CommonTypes.Encode ->
        match intClass with
        | Asn1AcnAst.ASN1SCC_Int8      _ -> (lm.lg.castExpression pp (lm.typeDef.Declare_Integer()))
        | Asn1AcnAst.ASN1SCC_Int16     _ -> (lm.lg.castExpression pp (lm.typeDef.Declare_Integer()))
//        | Asn1AcnAst.ASN1SCC_Int32     _ when r.args.integerSizeInBytes <> 4I -> if encFuncBits = 32 then pp  else (lm.lg.castExpression pp (lm.typeDef.Declare_Integer()))
        | Asn1AcnAst.ASN1SCC_Int32     _ -> if encFuncBits = 32 && r.args.integerSizeInBytes = 4I then pp  else (lm.lg.castExpression pp (lm.typeDef.Declare_Integer()))
        | Asn1AcnAst.ASN1SCC_Int64     _ -> if encFuncBits = 64 then pp  else (lm.lg.castExpression pp (lm.typeDef.Declare_Integer()))
        | Asn1AcnAst.ASN1SCC_Int       _ -> pp
        | Asn1AcnAst.ASN1SCC_UInt8     _ -> (lm.lg.castExpression pp (lm.typeDef.Declare_PosInteger()))
        | Asn1AcnAst.ASN1SCC_UInt16    _ -> (lm.lg.castExpression pp (lm.typeDef.Declare_PosInteger()))
//        | Asn1AcnAst.ASN1SCC_UInt32    _ when r.args.integerSizeInBytes <> 4I -> (lm.lg.castExpression pp (lm.typeDef.Declare_PosInteger()))
        | Asn1AcnAst.ASN1SCC_UInt32    _ -> if encFuncBits = 32 && r.args.integerSizeInBytes = 4I then pp  else (lm.lg.castExpression pp (lm.typeDef.Declare_PosInteger()))
        | Asn1AcnAst.ASN1SCC_UInt64    _ -> if encFuncBits = 64 then pp  else (lm.lg.castExpression pp (lm.typeDef.Declare_PosInteger()))
        | Asn1AcnAst.ASN1SCC_UInt      _ -> pp
    | CommonTypes.Decode -> pp


let getIntfuncBodyByCons (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (uperRange:BigIntegerUperRange) errLoc (intClass:Asn1AcnAst.IntegerClass) (cons: IntegerTypeConstraint list) (allCons: IntegerTypeConstraint list) (typeId: ReferenceToType) (typeDefinition:TypeDefinitionOrReference) (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fullRangeUse: DecodeOutcome.FullRangeUse) (soExtTypeName: string option) =
    let pp, resultExpr = adaptArgument lm codec p
    let IntNoneRequired         = lm.uper.IntNoneRequired
    let IntFullyConstraintPos   = lm.uper.IntFullyConstraintPos
    let IntFullyConstraint      = lm.uper.IntFullyConstraint
    let IntSemiConstraintPos    = lm.uper.IntSemiConstraintPos
    let IntSemiConstraint       = lm.uper.IntSemiConstraint
    let IntUnconstrained        = lm.uper.IntUnconstrained
    let IntUnconstrainedMax     = lm.uper.IntUnconstrainedMax
    let IntRootExt              = lm.uper.IntRootExt
    let IntRootExt2             = lm.uper.IntRootExt2
    let rootCons = cons |> List.choose(fun x -> match x with RangeRootConstraint(_, a) |RangeRootConstraint2(_, a,_) -> Some(x) |_ -> None)

    let suffix = lm.lg.getIntDecFuncSuffix intClass
    let castPp encFuncBits = castPp r lm codec pp intClass encFuncBits

    let sType = lm.lg.getLongTypedefNameFromReferenceToTypeAndCodegenScope typeId typeDefinition p

    let rangeAssert =
        match typeId.topLevelTas with
        | Some tasInfo ->
            lm.lg.generateIntFullyConstraintRangeAssert (ToC (r.args.TypePrefix + tasInfo.tasName)) p codec
        | None -> None
    // coverage step 10b: a field whose every bit pattern is a valid value is decoded with the RTL _FullRange
    // twin (no Result), except for ACN inserted fields (DecodeOutcome.FullRangeUse)
    let fullRange =
        match codec, fullRangeUse with
        | Decode, DecodeOutcome.UseFullRange    -> DecodeOutcome.uperIntegerFullRange r lm uperRange intClass cons
        | Decode, DecodeOutcome.KeepCheckedCall
        | Encode, _                             -> None
    let IntBod (uperRange: uperRange<BigInteger>) (extCon: bool) : string * bool * bool * Asn1IntegerEncodingType option =
        match uperRange, fullRange with
        | Concrete (min, max), _ when min=max -> IntNoneRequired (lm.lg.getValue p.accessPath) (lm.lg.intValueToString min intClass) errCode.errCodeName sType codec, true, true, None
        | Concrete (min, max), Some fr when intClass.IsPositive && (not extCon) -> lm.uper.IntFullyConstraintPos_fullRange pp min fr.nBits suffix, false, false, Some (FullyConstrainedPositive (min, max))
        | Concrete (min, max), Some fr when (not extCon) -> lm.uper.IntFullyConstraint_fullRange pp min fr.nBits suffix, false, false, Some (FullyConstrained (min, max))
        | Concrete (min, max), _ when intClass.IsPositive -> IntFullyConstraintPos (castPp ((int r.args.integerSizeInBytes)*8)) min max (GetNumberOfBitsForNonNegativeInteger (max-min)) suffix errCode.errCodeName rangeAssert sType codec, false, false, Some (FullyConstrainedPositive (min, max))
        | Concrete (min, max), _ -> IntFullyConstraint (castPp ((int r.args.integerSizeInBytes)*8)) min max (GetNumberOfBitsForNonNegativeInteger (max-min)) suffix errCode.errCodeName sType codec, false, false, Some (FullyConstrained (min, max))
        // the Pos form takes the unsigned RTL type: a subtype of a signed base (Pos ::= MyInt (0..MAX), MyInt ::= INTEGER) keeps
        // the signed type of its base (mergeInteger) and takes the signed form, which writes the same bits (Issue 258)
        | PosInf a, _  when intClass.IsPositive -> IntSemiConstraintPos pp a  errCode.errCodeName sType codec, false, false, Some (SemiConstrainedPositive a)
        | PosInf a, _ -> IntSemiConstraint pp a  errCode.errCodeName sType codec, false, false, Some (SemiConstrained a)
        | NegInf max, _ -> IntUnconstrainedMax pp max None errCode.errCodeName sType codec, false, false, Some (UnconstrainedMax max)
        | Full, _ -> IntUnconstrained pp errCode.errCodeName false sType codec, false, false, Some Unconstrained

    let getValueByConstraint uperRange =
        match uperRange with
        | Concrete(a, _)  -> a
        | PosInf(a)       -> a
        | NegInf(b)       -> b
        | Full            -> 0I
    // Issue 184: the extension path of the decoder reads an unconstrained whole number (X.691 12.1, 10.8), which the RTL
    // returns as a signed integer. A typedef that does not hold every signed value (unsigned, or a range from the
    // constraints before the extensible one: uperRange) takes it through a signed temporary, which must lie within the
    // typedef's range. Each bound is emitted only when it is tighter than the signed range (a comparison with the
    // type's own limit is always true: gcc -Wtype-limits at -wordSize 4, GNAT -gnatwc). Neither bound: master's text.
    let sint = Asn1AcnAst.ASN1SCC_Int (r.args.SIntMin, r.args.SIntMax)
    let soExtMin, soExtMax =
        let lo, hi =
            match uperRange with
            | Full when intClass.IsPositive -> Some 0I, None
            | Full                          -> None, None
            | Concrete (lo, hi)             -> Some lo, Some hi
            | PosInf lo                     -> Some lo, None
            | NegInf hi                     -> None, Some hi
        (lo |> Option.filter (fun v -> v > r.args.SIntMin) |> Option.map (fun v -> lm.lg.intValueToString v sint)),
        (hi |> Option.filter (fun v -> v < r.args.SIntMax) |> Option.map (fun v -> lm.lg.intValueToString v sint))
    let bExtViaTemp = soExtMin.IsSome || soExtMax.IsSome
    // the type of the value written by the extension path (Ada converts the temporary to it): the typedef, or for an
    // ACN inserted field (soExtTypeName) the type of its local
    let sExtType = soExtTypeName |> Option.defaultWith (fun () -> lm.lg.getLongTypedefName typeDefinition)
    // Issue 184 (R1): the encoder writes an extension addition as a signed unconstrained whole number (the RTL call is
    // signed), so a value of an unsigned typedef above the signed maximum cannot be encoded: the encoder fails with the
    // type's error code. Emitted only when an addition can be above the signed maximum (the hull of the additions and
    // of the constraints before them), else that check could never fail.
    let soExtUnsignedMax (additions: IntegerTypeConstraint) =
        let hiOf (rng: BigIntegerUperRange) =
            match rng with
            | Concrete (_, hi) | NegInf hi  -> Some hi
            | PosInf _ | Full               -> None
        let addHi =
            match hiOf uperRange, hiOf (uPER.getIntTypeConstraintUperRange [additions] errLoc) with
            | Some a, Some b    -> Some (min a b)
            | Some a, None      -> Some a
            | None, b           -> b
        match intClass.IsPositive, addHi with
        | true, None                                -> Some (lm.lg.intValueToString r.args.SIntMax intClass)
        | true, Some hi when hi > r.args.SIntMax    -> Some (lm.lg.intValueToString r.args.SIntMax intClass)
        | true, Some _ | false, _                   -> None
    let funcBodyContent, bValIsUnReferenced, bBsIsUnReferenced, intEncodingType, extOutcome =
        match rootCons with
        | []                            ->
            let body, b1, b2, t = IntBod uperRange false
            body, b1, b2, t, None
        | (RangeRootConstraint (_, a))::rest      ->
            // Issue 184: the root of every constraint intersected (only the last can be extensible, AcnCreateFromAntlr.serialRoots)
            let uperR    = uPER.getIntTypeConstraintRootRange cons errLoc
            let cc,_ = DastValidate2.integerConstraint2ValidationCodeBlock r lm intClass a 0
            let cc = DastValidate2.ValidationBlockAsStringExpr (cc p)
            let rootBody, _,_, intEncodingType = IntBod uperR true
            IntRootExt pp (getValueByConstraint uperR) cc rootBody errCode.errCodeName bExtViaTemp soExtMin soExtMax sExtType codec, false, false, intEncodingType, None
        | (RangeRootConstraint2(_,a,b))::rest  ->
            let uperR    = uPER.getIntTypeConstraintRootRange cons errLoc
            let cc,_ = DastValidate2.integerConstraint2ValidationCodeBlock r lm intClass a 0
            let cc = DastValidate2.ValidationBlockAsStringExpr (cc p)
            let rootBody, _,_, intEncodingType = IntBod uperR true
            let soUnsignedMax = match codec with Encode -> soExtUnsignedMax b | Decode -> None
            let extOutcome = soUnsignedMax |> Option.map (fun _ -> lm.lg.encodeTemplateOutcome EncIntExtensionAboveSignedMax)
            IntRootExt2 pp (getValueByConstraint uperR) cc rootBody errCode.errCodeName (ToC typeId.dropModule.AsString) bExtViaTemp soExtMin soExtMax sExtType soUnsignedMax codec, false, false, intEncodingType, extOutcome
        | _                             -> raise(BugErrorException "")
    Some({UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=bValIsUnReferenced; bBsIsUnReferenced=bBsIsUnReferenced; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (extOutcome |> Option.defaultValue (lm.lg.encodeTemplateOutcome EncRtlWritesOnly))})


let createIntegerFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let res = getIntfuncBodyByCons r lm codec o.uperRange t.Location o.intClass o.cons o.AllCons t.id typeDefinition errCode nestingScope p DecodeOutcome.UseFullRange None
        res |> Option.map (fun res ->
            let aux = lm.lg.generateIntegerAuxiliaries r UPER t o nestingScope p.accessPath codec
            {res with auxiliaries = res.auxiliaries @ aux}
        )
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e p -> funcBody e p) soSparkAnnotations [] us


let createBooleanFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Boolean) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =

    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, resultExpr = adaptArgument lm codec p
        let Boolean         = lm.uper.Boolean
        let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk (lm.lg.moduleOfCodecBody t)
        let funcBodyContent =
            // coverage step 10b: a BOOLEAN cannot fail and leaves the error code alone (DecodeOutcome.fs)
            match codec, lm.lg.decodeReadFailureModel with
            | Decode, ReadsCannotFail -> lm.uper.BooleanNoErrCode pp
            | Decode, ReadsCanFail
            | Encode, _               -> Boolean pp errCode.errCodeName sType codec
        let aux = lm.lg.generateBooleanAuxiliaries r UPER t o nestingScope p.accessPath codec
        {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = aux; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)}
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)

    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations [] us

let castRPp  = DAstEqual.castRPp

let createRealFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let cls = o.getClass r.args
    let sSuffix = lm.lg.getRealEncodingSuffix r.args.floatingPointSizeInBytes cls

    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, resultExpr = adaptArgument lm codec p
        let castPp = castRPp lm codec (o.getClass r.args) pp
        let Real         = lm.uper.Real
        let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk (lm.lg.moduleOfCodecBody t)
        let funcBodyContent = Real castPp sSuffix errCode.errCodeName sType codec
        {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)}
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    let annots = lm.lg.funcDefAnnotations UperEncDecFunctionType
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations annots us

/// Python: the value that a decode body built from its parts, of the class of the type (the body can be printed in the method of
/// another class, so the templates do not know it).
let private withPythonClass (lm:LanguageMacros) (codec:CommonTypes.Codec) (sType:string) (pp:string) (args:string list) (body:string) =
    match codec, lm.lg.isObjectOriented with
    | Decode, true               -> body + "\n" + lm.uper.sequence_build pp sType false args
    | Decode, false | Encode, _  -> body

let createObjectIdentifierFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, resultExpr = adaptArgumentPtr lm codec p
        let ObjectIdentifier         =
            if o.relativeObjectId then
                lm.uper.RelativeOID
            else
                lm.uper.ObjectIdentifier
        let td = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)
        let funcBodyContent = ObjectIdentifier pp errCode.errCodeName codec |> withPythonClass lm codec td pp [pp + ".n_count"; pp + ".values"]
        {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)}
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations [] us

let getTimeSubTypeByClass (tc) =
    match tc with
    |Asn1LocalTime                      _ -> "Asn1LocalTime"
    |Asn1UtcTime                        _ -> "Asn1UtcTime"
    |Asn1LocalTimeWithTimeZone          _ -> "Asn1TimeWithTimeZone"
    |Asn1Date                             -> "Asn1Date"
    |Asn1Date_LocalTime                 _ -> "Asn1DateLocalTime"
    |Asn1Date_UtcTime                   _ -> "Asn1DateUtcTime"
    |Asn1Date_LocalTimeWithTimeZone     _ -> "Asn1DateTimeWithTimeZone"


let createTimeTypeFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.TimeType) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, resultExpr = adaptArgumentPtr lm codec p
        let TimeType         =  lm.uper.Time
        let funcBodyContent = TimeType pp (getTimeSubTypeByClass o.timeClass) errCode.errCodeName codec
        {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)}
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations [] us

let createNullTypeFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.NullType) (typeDefinition:TypeDefinitionOrReference) (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, _ = adaptArgument lm codec p
        let aux = lm.lg.generateNullTypeAuxiliaries r UPER t o nestingScope p.accessPath codec
        let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        match codec, lm.lg.decodingKind with
        | Decode, Copy ->
            Some ({UPERFuncBodyResult.funcBody = lm.uper.Null_declare pp sType; errCodes = []; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=Some pp; auxiliaries = aux; encOutcome = EncodeOutcome.unknown})
        | _ -> None
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  funcBody soSparkAnnotations [] us

let createEnumeratedFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (typeDefinition:TypeDefinitionOrReference)  (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =

    let Enumerated         = lm.uper.Enumerated
    let Enumerated_item    = lm.uper.Enumerated_item
    let Enumerated_no_switch = lm.uper.Enumerated_no_switch


    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let p = {p with accessPath = lm.lg.enumInPlacePath codec p.accessPath |> Option.defaultValue p.accessPath}
        let nMax = BigInteger(Seq.length o.items) - 1I
        let nLastItemIndex      = nMax
        let typeDef0 = lm.lg.getEnumTypeDefinition o.typeDef
        let td =  typeDef0.longTypedefName2 (lm.lg.hasModules) (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let pp, resultExpr = adaptArgumentValue lm codec p
        let sFirstItemName = lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) o.items.Head
        let nMin = 0I
        let aux = lm.lg.generateEnumAuxiliaries r UPER t o nestingScope p.accessPath codec
        match r.args.isEnumEfficientEnabled o.items.Length with
        | false ->
            // cycle g101-a: the arms of the items the node's constraints exclude (ASN1SCC-COV-012); uPER has no specialised
            // functions; an ACN encoding never inlines this body (fromACN: no exemption, as for an unknown context)
            let itemExemption = DastValidate2.excludedItemArmExemption lm codec t o p.accessPath nestingScope.parents fromACN
            // q/issues.md Issue 461 (cycle en1): the encoded number is the enumeration index of X.691 13.1 / X.680 3.6.10,
            // the position of the item after sorting the items by value (before: the declaration position). The -eee
            // code writes the same index (the position in the values array, sorted by value).
            let enumerationIndex = enumerationIndexes o.items
            let items =
                o.items |> List.map(fun itm -> Enumerated_item pp (lm.lg.getNamedItemBackendName (Some typeDefinition) (o.itemsUnitIn (ToC t.id.ModName)) itm) enumerationIndex.[itm.Name.Value] nLastItemIndex (itemExemption itm) codec)
            let nBits = (GetNumberOfBitsForNonNegativeInteger (nMax-nMin))
            // coverage step 14c2a: 2^nBits items, the index is read with the _FullRange twin (DecodeOutcome.uperEnumFullIndex)
            // coverage step 14c3: one item, nothing to read (DecodeOutcome.uperEnumOneItem)
            let funcBodyContent, bBsIsUnReferenced =
                match codec, DecodeOutcome.uperEnumFullIndex r lm o, DecodeOutcome.uperEnumOneItem r lm o with
                | Decode, _, true           -> lm.uper.one_value_assign pp sFirstItemName, true
                | Decode, Some nFullBits, false -> lm.uper.Enumerated_fullIndex pp td items nFullBits, false
                | Decode, None, false
                | Encode, _, _              -> Enumerated pp td items nMin nMax nBits errCode.errCodeName nLastItemIndex sFirstItemName codec, false
            {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=bBsIsUnReferenced; resultExpr=resultExpr; auxiliaries = aux; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncEnumerated)}
        | true ->
            let sEnumIndex = "nEnumIndex"
            let enumIndexVar = (Asn1SIntLocalVariable (sEnumIndex, None))
            let funcBodyContent = Enumerated_no_switch pp td errCode.errCodeName sEnumIndex nLastItemIndex  sFirstItemName codec
            {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = [enumIndexVar]; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = aux; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncEnumerated)}

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations [] us



/// itemOutcome: what the encoding of one element does (coverage step 14p: the blocks are joined by it)
let handleFixedSizeFragmentation (lm:LanguageMacros) (sType:string) (p:CodegenScope) (codec:CommonTypes.Codec) (errCode:ErrorCode) ii uperMaxSizeInBits (fixSize:BigInteger) internalItem_funcBody nIntItemMaxSize bIsBitStringType bIsAsciiString (itemOutcome:EncodeOutcome) (bItemCannotFail:bool) =
    let fixedSize_Fragmentation_sqf_64K          = lm.uper.FixedSize_Fragmentation_sqf_64K
    let fixedSize_Fragmentation_sqf_small_block  = lm.uper.FixedSize_Fragmentation_sqf_small_block
    let fixedSize_Fragmentation_sqf_remaining    = lm.uper.FixedSize_Fragmentation_sqf_remaining
    let fixedSize_Fragmentation_sqf              = lm.uper.FixedSize_Fragmentation_sqf
    let sRemainingItemsVar = sprintf "%s%d" "nRemainingItemsVar" ii
    let sCurBlockSize      = sprintf "%s%d" "nCurBlockSize" ii
    let sBlockIndex        = sprintf "%s%d" "nBlockIndex" ii
    let sCurOffset         = sprintf "%s%d" "nCurOffset" ii
    let sBLI               = sprintf "i%d" ii
    //let lv = SequenceOfIndex (ii, None)
    let r = FragmentationParts fixSize
    //let nBlocks64K = fixSize / C64K
    let parts =
        let part = fixedSize_Fragmentation_sqf_64K (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) sCurOffset sCurBlockSize sBlockIndex r.nBlocks64K internalItem_funcBody sBLI sRemainingItemsVar bIsBitStringType errCode.errCodeName bItemCannotFail codec
        [part]
    let smallBlockParts =
        [(r.has48KBlock, lm.lg.toHex 195, C48K);(r.has32KBlock, lm.lg.toHex 194, C32K);(r.has16KBlock, lm.lg.toHex 193, C16K)] |>  //0xC3, 0xC2, 0xC1
        List.filter (fun (a,_,_) -> a) |>
        List.map (fun (_, sBlockId, nBlockSize) -> fixedSize_Fragmentation_sqf_small_block (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) internalItem_funcBody nBlockSize sBlockId sCurOffset sCurBlockSize sBLI sRemainingItemsVar bIsBitStringType errCode.errCodeName bItemCannotFail codec)
    let parts = parts@smallBlockParts

    let bRemainingItemsWithinByte = r.nRemainingItemsVar <= C_127
    // each part with its encode outcome: the blocks and the remaining items encode elements; the final zero length
    // (Issue 151: the last fragment holds a multiple of 16K items, X.691 10.9.3.8.3 NOTE) is one RTL write
    let parts =
        let blockOutcome = EncodeOutcome.loopElement itemOutcome
        let parts = parts |> List.map (fun x -> x, blockOutcome)
        match r.nRemainingItemsVar > 0I with
        | true  ->
            let part = fixedSize_Fragmentation_sqf_remaining (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) internalItem_funcBody bRemainingItemsWithinByte r.nRemainingItemsVar sCurOffset sBLI sRemainingItemsVar bIsBitStringType errCode.errCodeName bItemCannotFail codec
            parts@[(part, blockOutcome)]
        | false ->
            let part = lm.uper.FixedSize_Fragmentation_sqf_final_zero sCurOffset fixSize sRemainingItemsVar errCode.errCodeName codec
            parts@[(part, lm.lg.encodeTemplateOutcome EncRtlWritesOnly)]

    let createLv = lm.lg.uper.createLv


    let fragmentationVars = [createLv sCurBlockSize; createLv sCurOffset]
    let fragmentationVars = fragmentationVars |> List.addIf (codec = Decode) (createLv sRemainingItemsVar)
    let fragmentationVars = fragmentationVars |> List.addIf (lm.lg.uper.requires_sBlockIndex) (createLv sBlockIndex)
    //let fragmentationVars = fragmentationVars |> List.addIf (l = C) (lv)
    // coverage step 14p: the encode blocks are joined by what an element does (no check after blocks of elements that
    // write no result, e.g. the octets of an OCTET STRING); decoding as before
    let singleNestedPart =
        match codec with
        | Encode -> DAstUtilFunctions.nestEncodeParts lm parts |> Option.toList
        | Decode -> nestChildItems lm  codec (parts |> List.map fst) |> Option.toList
    let pp = p.accessPath.joined lm.lg
    fixedSize_Fragmentation_sqf pp (lm.lg.getAccess p.accessPath) singleNestedPart fixSize bIsAsciiString codec
    |> withPythonClass lm codec sType pp ["arr=" + pp + "_arr"], fragmentationVars

let handleFragmentationNarrowed (narrowedMax:BigInteger option) (lm:LanguageMacros) (sType:string) (p:CodegenScope) (codec:CommonTypes.Codec) (errCode:ErrorCode) ii uperMaxSizeInBits (minSize:BigInteger) (maxSize:BigInteger) internalItem_funcBody nIntItemMaxSize bIsBitStringType bIsAsciiString (itemOutcome:EncodeOutcome) (item:DecodeOutcome.FragmentItem) =
    // 15g-b2: decode items that cannot fail get loops without a check of result (DecodeOutcome.fragmentItemCannotFail)
    let bItemCannotFail =
        match codec with
        | Decode -> DecodeOutcome.fragmentItemCannotFail lm item
        | Encode -> false
    match minSize = maxSize with
    | true ->
        handleFixedSizeFragmentation lm sType p codec errCode ii uperMaxSizeInBits minSize internalItem_funcBody nIntItemMaxSize bIsBitStringType bIsAsciiString itemOutcome bItemCannotFail
    | false ->
        let fragmentation   = lm.uper.Fragmentation_sqf
        let sRemainingItemsVar = sprintf "%s%d" "nRemainingItemsVar" ii
        let sCurBlockSize      = sprintf "%s%d" "nCurBlockSize" ii
        let sBlockIndex        = sprintf "%s%d" "nBlockIndex" ii
        let sCurOffset         = sprintf "%s%d" "nCurOffset" ii
        let sBLJ               = sprintf "%s%d" "nBLJ" ii
        let sLengthTmp         = sprintf "%s%d" "nLengthTmp" ii
        let sBLI               = sprintf "i%d" ii
        //let lv = SequenceOfIndex (ii, None)

        let createLv = lm.lg.uper.createLv

        let fragmentationVars = [createLv sRemainingItemsVar; createLv sCurBlockSize; createLv sCurOffset ]

        let fragmentationVars = fragmentationVars |> List.addIf (codec = Encode && lm.lg.uper.requires_sBLJ) (createLv sBLJ)
        let fragmentationVars = fragmentationVars |> List.addIf (codec = Encode) (createLv sBlockIndex)
        let fragmentationVars = fragmentationVars |> List.addIf (codec = Decode && minSize <> maxSize) (createLv sLengthTmp)
        // an ACN string narrowed at a WITH COMPONENTS site or by a value: the decoder checks the blocks, the last part and the total
        // against the narrowed maximum (the length forms still follow the PER-visible range: no wire change)
        let chkMax =
            match codec, narrowedMax with
            | Decode, Some aMax       -> aMax
            | Decode, None | Encode, _ -> maxSize
        let pp = p.accessPath.joined lm.lg
        fragmentation pp (lm.lg.getAccess p.accessPath) internalItem_funcBody  nIntItemMaxSize ( minSize) chkMax uperMaxSizeInBits (minSize <> maxSize) errCode.errCodeName sRemainingItemsVar sCurBlockSize sBlockIndex sCurOffset sBLJ sBLI sLengthTmp bIsBitStringType bIsAsciiString bItemCannotFail codec
        |> withPythonClass lm codec sType pp (if bIsAsciiString then [$"{pp}_arr[:{sLengthTmp}]"] else [sLengthTmp; pp + "_arr"]), fragmentationVars

let handleFragmentation (lm:LanguageMacros) = handleFragmentationNarrowed None lm

/// The fragmentation decoder pads a string only up to the narrowed maximum + 1 (Ada compares whole arrays): pad the rest of
/// the PER-visible array (no text in the backends without padding)
let padNarrowedString (lm:LanguageMacros) (pp:string) (narrowedMax:BigInteger option) (maxSize:BigInteger) (funcBody:string) =
    match narrowedMax with
    | Some aMax ->
        match lm.uper.str_pad_to_typedef_size pp (aMax + 2I) (maxSize + 1I) with
        | ""  -> funcBody
        | pad -> funcBody + "\n" + pad
    | None      -> funcBody

/// Decoding a string subtype whose typedef is the longer array of its base type (VeryShortString ::=
/// ShortString (SIZE(1..16)), a String(1..65) in Ada): the decoder sets only the positions up to the
/// subtype's maximum + 1, so the rest of the array is set to NUL too (Ada compares whole arrays).
let withStringTypedefPadding (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) (p:CodegenScope) (funcBody:string) =
    let typedefMax = typedefMaxSize r t
    match codec, typedefMax > o.maxSize.uper with
    | Decode, true  ->
        let pp, _ = joinedOrAsIdentifier lm codec p
        funcBody + "\n" + lm.uper.str_pad_to_typedef_size pp (o.maxSize.uper + 2I) (typedefMax + 1I)
    | Decode, false
    | Encode, _     -> funcBody

let createIA5StringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) (typeDefinition:TypeDefinitionOrReference)   (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =
    let charIndex =
        match lm.lg.uper.requires_charIndex with
        | false     -> []
        | true   -> [IntegerLocalVariable ("charIndex", None)]
    let nStringLength =
        match o.minSize.uper = o.maxSize.uper with
        | true  -> []
        | false -> [lm.lg.uper.createLv "nStringLength"]
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let lv = SequenceOfIndex (ii, None)
        let td0 = lm.lg.getStrTypeDefinition o.typeDef
        let td = td0.longTypedefName2 (lm.lg.hasModules) (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let InternalItem_string_no_alpha   = lm.uper.InternalItem_string_no_alpha
        let InternalItem_string_with_alpha = lm.uper.InternalItem_string_with_alpha
        let str_FixedSize       = lm.uper.str_FixedSize
        let str_VarSize         = lm.uper.str_VarSize
        let typeDefinitionName = lm.lg.getLongTypedefName typeDefinition

        let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length-1))
        let pp, resultExpr = joinedOrAsIdentifier lm codec p
        let internalItem =
            match o.uperCharSet.Length = 128 with
            | true  -> InternalItem_string_no_alpha pp errCode.errCodeName i codec
            | false ->
                let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length-1))
                let arrAsciiCodes = o.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
                InternalItem_string_with_alpha (p.accessPath.joined lm.lg) errCode.errCodeName td i (BigInteger (o.uperCharSet.Length-1)) arrAsciiCodes (BigInteger (o.uperCharSet.Length)) nBits  codec
        let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (o.maxSize.uper - o.minSize.uper))
        let initExpr =
            match codec, lm.lg.decodingKind with
            | Decode, Copy -> Some (lm.lg.initializeString None (int o.maxSize.uper))
            | _ -> None
        let pp, resultExpr = joinedOrAsIdentifier lm codec p

        let sqfProofGen = {
            SequenceOfLikeProofGen.t = Asn1TypeOrAcnRefIA5.Asn1 t
            acnOuterMaxSize = nestingScope.acnOuterMaxSize
            uperOuterMaxSize = nestingScope.uperOuterMaxSize
            nestingLevel = nestingScope.nestingLevel
            nestingIx = nestingScope.nestingIx
            acnMaxOffset = nestingScope.acnOffset
            uperMaxOffset = nestingScope.uperOffset
            nestingScope = nestingScope
            cs = p
            encDec = Some internalItem
            elemDecodeFn = None
            ixVariable = i
        }
        let introSnap = nestingScope.nestingLevel = 0I
        let auxiliaries, callAux = lm.lg.generateSequenceOfLikeAuxiliaries r (if fromACN then ACN else UPER) (StrType o) sqfProofGen codec

        // coverage step 14c2b (B2): length and character index fill their fields: the reads cannot fail, no check
        // (DecodeOutcome.uperStringCannotFail decides the same)
        let internalItemFullRange () =
            match o.uperCharSet.Length = 128 with
            | true  -> lm.uper.InternalItem_string_no_alpha_fullRange pp i
            | false -> lm.uper.InternalItem_string_with_alpha_fullRange (p.accessPath.joined lm.lg) td i nBits
        // the ACN body of a string narrowed at a WITH COMPONENTS site or by a value (Issue 594) reads the length field of the PER-visible range:
        // its decoder rejects a length above the narrowed maximum before reading the characters (REQUIRED_BITS counts
        // only the narrowed characters); no _fullRange forms then (DecodeOutcome.acn: MayFail)
        let noNarrowedMax =
            match fromACN, codec with
            | true, Decode           -> DecodeOutcome.acnStringNarrowedMax o
            | true, Encode | false, _ -> None
        let cannotFail =
            match codec, noNarrowedMax with
            | Decode, None   -> DecodeOutcome.uperStringCannotFail lm o
            | Decode, Some _ -> false
            | Encode, _      -> false
        let funcBodyContent,localVariables, encTemplate =
            match o.minSize with
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper && cannotFail ->
                lm.uper.str_FixedSize_fullRange pp i (internalItemFullRange ()) o.minSize.uper nBits, lv::charIndex@nStringLength, EncStringFixedSize
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper && cannotFail ->
                lm.uper.str_VarSize_fullRange pp i (internalItemFullRange ()) o.minSize.uper o.maxSize.uper nSizeInBits nBits, lv::charIndex@nStringLength, EncStringVarSizeUper
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper ->
                str_FixedSize pp typeDefinitionName i internalItem o.minSize.uper nBits nBits 0I initExpr introSnap callAux codec, lv::charIndex@nStringLength, EncStringFixedSize
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper ->
                // the encoder: what the validation accepted (Ada: the pragma Assume from which REQUIRED_BITS is proved)
                let longest =
                    match fromACN with
                    | true  -> DecodeOutcome.acnStringNarrowedMax o
                    | false -> None
                str_VarSize pp (p.accessPath.joined lm.lg) typeDefinitionName i internalItem o.minSize.uper o.maxSize.uper nSizeInBits nBits nBits 0I initExpr callAux typeDefinitionName errCode.errCodeName longest codec, lv::charIndex@nStringLength, EncStringVarSizeUper
            | _ ->
                let funcBodyContent,localVariables = handleFragmentationNarrowed noNarrowedMax lm typeDefinitionName p codec errCode ii o.uperMaxSizeInBits o.minSize.uper o.maxSize.uper internalItem nBits false true (lm.lg.encodeTemplateOutcome EncRtlWritesOnly) DecodeOutcome.Character
                let funcBodyContent = padNarrowedString lm pp noNarrowedMax o.maxSize.uper funcBodyContent
                let localVariables = localVariables |> List.addIf (lm.lg.uper.requires_IA5String_i || o.maxSize.uper<>o.minSize.uper) lv
                funcBodyContent, charIndex@localVariables, EncFragmentation

        {UPERFuncBodyResult.funcBody = withStringTypedefPadding r lm codec t o p funcBodyContent; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = auxiliaries; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome encTemplate)}

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations  [] us


/// Decoding a fixed-size subtype of a variable-size type (ByteFlags ::= BitFlags (SIZE(8))): the
/// fixed-size decoder fills only the data of the shared typedef, so its length field is set too
/// (Ada: Length stayed uninitialised and the decoded value failed; C: nCount stayed 0).
let withFixedSizeCount (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (isFixedSize:bool) (nFixedSize:BigInteger) (p:CodegenScope) (funcBody:string) =
    match codec, isFixedSize && not (typedefIsFixedSize r t) with
    | Decode, true  ->
        let pp, _ = joinedOrAsIdentifier lm codec p
        funcBody + "\n" + lm.uper.sizeable_fixed_count_set pp (lm.lg.getAccess p.accessPath) nFixedSize
    | Decode, false
    | Encode, _     -> funcBody

let createOctetStringFunction_funcBody (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (id : ReferenceToType) (typeDefinition:TypeDefinitionOrReference) isFixedSize  uperMaxSizeInBits minSize maxSize (lengthCheck:VarSizeLengthCheck) (o:Asn1AcnAst.OctetString) (errCode:ErrorCode) (p:CodegenScope) =
    let ii = p.accessPath.SequenceOfLevel + 1;
    let i = sprintf "i%d" ii
    let lv = SequenceOfIndex (ii, None)

    let td = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules id.ModName
    let pp, resultExpr = joinedOrAsIdentifier lm codec p
    let access = lm.lg.getAccess p.accessPath

    let InternalItem_oct_str = lm.uper.InternalItem_oct_str
    let fixedSize = lm.uper.octet_FixedSize
    let varSize  = lm.uper.octet_VarSize

    let nIntItemMaxSize = 8I
    let internalItem = InternalItem_oct_str pp access i  errCode.errCodeName codec
    let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (maxSize - minSize))
    let funcBodyContent, localVariables, encTemplate =
        let nStringLength =
            match isFixedSize,  codec with
            | true , _    -> []
            | false, Encode -> []
            | false, Decode -> [lm.lg.uper.count_var]

        match minSize with
        | _ when maxSize < 65536I && isFixedSize ->
            // coverage step 10b: the RTL call cannot fail, no failure branch (DecodeOutcome.fixedStringCannotFail)
            match codec, DecodeOutcome.fixedStringCannotFail lm DecodeOutcome.FixedOctets true with
            | Decode, true -> lm.uper.octet_FixedSize_noCheck pp access minSize, nStringLength, EncOctetStringFixedSize
            | Decode, false
            | Encode, _    -> fixedSize td pp access minSize errCode.errCodeName codec, (if false then lv::nStringLength else nStringLength), EncOctetStringFixedSize
        // coverage step 14c2b (B2): the length fills its field, the read cannot fail (DecodeOutcome.uperVarSizeCannotFail)
        | _ when codec = Decode && DecodeOutcome.varSizeStringCannotFail lm DecodeOutcome.FixedOctets isFixedSize minSize maxSize nSizeInBits ->
            lm.uper.octet_VarSize_fullRange pp access minSize nSizeInBits, nStringLength, EncOctetStringVarSize lengthCheck
        | _ when maxSize < 65536I && (not isFixedSize) -> varSize td pp access minSize maxSize nSizeInBits  errCode.errCodeName (lengthEnforced lengthCheck) codec, (if false  then lv::nStringLength else nStringLength), EncOctetStringVarSize lengthCheck
        | _ ->
            let funcBodyContent,localVariables = handleFragmentation lm td p codec errCode ii uperMaxSizeInBits minSize maxSize internalItem nIntItemMaxSize false false (lm.lg.encodeTemplateOutcome EncRtlWritesOnly) DecodeOutcome.RtlOctet
            let localVariables = localVariables |> List.addIf (lm.lg.uper.requires_IA5String_i || (not isFixedSize)) (lv)
            funcBodyContent, localVariables, EncFragmentation

    {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome encTemplate)}



let createOctetStringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type)  (o:Asn1AcnAst.OctetString) (typeDefinition:TypeDefinitionOrReference)  (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =

    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let aux = lm.lg.generateOctetStringAuxiliaries r UPER t o nestingScope p.accessPath codec
        let lengthCheck = DastValidate2.varSizeLengthCheck r lm t typeDefinition (o.minSize.uper, o.maxSize.uper) (o.minSize.uper, o.maxSize.uper)
        let funcBodyResult = createOctetStringFunction_funcBody r lm codec t.id  typeDefinition o.isFixedSize  o.uperMaxSizeInBits o.minSize.uper o.maxSize.uper lengthCheck o (errCode:ErrorCode) (p:CodegenScope)
        {funcBodyResult with funcBody = withFixedSizeCount r lm codec t o.isFixedSize o.minSize.uper p funcBodyResult.funcBody; auxiliaries = aux}

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b)) soSparkAnnotations  [] us



(*
let createBitStringFunction_funcBody (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (id : ReferenceToType) (typeDefinition:TypeDefinitionOrReference) isFixedSize  uperMaxSizeInBits minSize maxSize (errCode:ErrorCode) (p:CallerScope) =
    lm.lg.uper.createBitStringFunction (handleFragmentation lm) codec id typeDefinition isFixedSize  uperMaxSizeInBits minSize maxSize errCode p
*)

let createBitStringFunction_funcBody (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (id : ReferenceToType) (typeDefinition:TypeDefinitionOrReference) isFixedSize  uperMaxSizeInBits minSize maxSize (lengthCheck:VarSizeLengthCheck) (o:Asn1AcnAst.BitString) (errCode:ErrorCode) (p:CodegenScope) =
    let bitString_FixSize = lm.uper.bitString_FixSize
    let bitString_VarSize = lm.uper.bitString_VarSize
    let ii = p.accessPath.SequenceOfLevel + 1;
    let i = sprintf "i%d" ii
    let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (maxSize - minSize))
    let internalItem = lm.uper.InternalItem_bit_str (p.accessPath.joined lm.lg) i  errCode.errCodeName codec
    let iVar = SequenceOfIndex (ii, None)
    let td = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules id.ModName
    let pp, resultExpr = joinedOrAsIdentifier lm codec p
    let access = lm.lg.getAccess p.accessPath

    let funcBodyContent, localVariables, encTemplate =
        let nStringLength =
            match isFixedSize,  codec with
            | true , _    -> []
            | false, Encode -> []
            | false, Decode -> [lm.lg.uper.count_var]

        match minSize with
        | _ when maxSize < 65536I && isFixedSize ->
            // coverage step 10b: the RTL call cannot fail, no failure branch (DecodeOutcome.fixedStringCannotFail)
            match codec, DecodeOutcome.fixedStringCannotFail lm DecodeOutcome.FixedBits true with
            | Decode, true -> lm.uper.bitString_FixSize_noCheck pp access minSize, nStringLength, EncBitStringFixedSize
            | Decode, false
            | Encode, _    -> bitString_FixSize td pp access minSize errCode.errCodeName codec, nStringLength, EncBitStringFixedSize
        // coverage step 14c2b (B2): the length fills its field, the read cannot fail (DecodeOutcome.uperVarSizeCannotFail)
        | _ when codec = Decode && DecodeOutcome.varSizeStringCannotFail lm DecodeOutcome.FixedBits isFixedSize minSize maxSize nSizeInBits ->
            lm.uper.bitString_VarSize_fullRange pp access minSize nSizeInBits, nStringLength, EncBitStringVarSize lengthCheck
        | _ when maxSize < 65536I && (not isFixedSize) -> bitString_VarSize td pp access minSize maxSize errCode.errCodeName nSizeInBits (lengthEnforced lengthCheck) codec, nStringLength, EncBitStringVarSize lengthCheck
        | _ ->
            let funcBodyContent, fragmentationLvars = handleFragmentation lm td p codec errCode ii uperMaxSizeInBits minSize maxSize internalItem 1I true false (lm.lg.encodeTemplateOutcome EncRtlWritesOnly) DecodeOutcome.RtlBit
            let fragmentationLvars = fragmentationLvars |> List.addIf ((not isFixedSize) &&  lm.lg.uper.requires_sBLJ) (iVar)
            (funcBodyContent,fragmentationLvars, EncFragmentation)

    {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome encTemplate)}


let createBitStringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) (typeDefinition:TypeDefinitionOrReference)  (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (us:State)  =

    let funcBody  (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let aux = lm.lg.generateBitStringAuxiliaries r UPER t o nestingScope p.accessPath codec
        let lengthCheck = DastValidate2.varSizeLengthCheck r lm t typeDefinition (o.minSize.uper, o.maxSize.uper) (o.minSize.uper, o.maxSize.uper)
        let funcBodyResult = createBitStringFunction_funcBody r lm codec t.id typeDefinition o.isFixedSize  o.uperMaxSizeInBits o.minSize.uper o.maxSize.uper lengthCheck o (errCode:ErrorCode) (p:CodegenScope)
        {funcBodyResult with funcBody = withFixedSizeCount r lm codec t o.isFixedSize o.minSize.uper p funcBodyResult.funcBody; auxiliaries = aux}

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  (fun e ns p b -> Some (funcBody e ns p b))  soSparkAnnotations  [] us


let createSequenceOfFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf) (typeDefinition:TypeDefinitionOrReference)  (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (child:Asn1Type) (us:State)  =
    let fixedSize       = lm.uper.seqOf_FixedSize
    let varSize         = lm.uper.seqOf_VarSize
    let td = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)
    let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (o.maxSize.uper - o.minSize.uper))
    let nIntItemMaxSize = ( child.uperMaxSizeInBits)

    let baseFuncName =  match baseTypeUperFunc  with None -> None | Some baseFunc -> baseFunc.funcName
    let baseFuncOutcome = baseFuncName |> Option.map (encodeCallOutcome lm t.id.ModName us codec)
    // coverage step 12b: the part of the SEQUENCE OF itself (length, loop), then the element on some paths
    let lengthCheck = DastValidate2.varSizeLengthCheck r lm t typeDefinition (o.minSize.uper, o.maxSize.uper) (o.minSize.uper, o.maxSize.uper)
    let encTemplate =
        match o.minSize with
        | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper  -> EncSequenceOfFixedSize
        | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper -> EncSequenceOfVarSize lengthCheck
        | _                                                                 -> EncFragmentation
    let ownOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome encTemplate)
    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        match baseFuncName with
        | None ->
            let pp, resultExpr = joinedOrAsIdentifier lm codec p
            let childNestingScope = {nestingScope with nestingLevel = nestingScope.nestingLevel + 1I; parents = (p, t) :: nestingScope.parents}
            let access = lm.lg.getAccess p.accessPath
            // `childInitExpr` is used to initialize the array of elements in which we will write their decoded values
            // It is only meaningful for "Copy" decoding kind, since InPlace will directly modify `p`'s array
            let childInitExpr = DAstInitialize.getChildExpression lm child

            let ii = p.accessPath.SequenceOfLevel + 1
            let i = sprintf "i%d" ii
            let lv = lm.lg.uper.seqof_lv t.id o.minSize.uper o.maxSize.uper

            let nStringLength =
                match o.minSize.uper = o.maxSize.uper,  codec with
                | true , _    -> []
                | false, Encode -> []
                | false, Decode -> [lm.lg.uper.count_var]

            let chFunc = child.getUperFunction codec
            let chp =
                // For Copy+Decode, use asIdentifier to get temp variable names (needed for phantomArrayDepth/SequenceOfLevel tracking).
                // For Copy+Encode: languages with ArrayInitByAppend (Python) need the actual path for correct nested access (e.g. self.arr[i1]);
                // languages without it (Scala) need asIdentifier so loop-extracted helpers receive the array as a named parameter.
                let recv =
                    match lm.lg.decodingKind, codec with
                    | Copy, Decode -> AccessPath.emptyPath (p.accessPath.asIdentifier lm.lg) p.accessPath.selectionType
                    | Copy, Encode when not lm.lg.ArrayInitByAppend ->
                        AccessPath.emptyPath (p.accessPath.asIdentifier lm.lg) p.accessPath.selectionType
                    | _ -> p.accessPath
                if lm.lg.ArrayInitByAppend && codec = Decode then
                    let tempPath = AccessPath.emptyPath (pp + lm.lg.TempArrayItemSuffix) ByValue
                    {p with accessPath = { tempPath with phantomArrayDepth = recv.SequenceOfLevel + 1 }}
                else
                    {p with accessPath = lm.lg.getArrayItem recv i child.isIA5String}
            let internalItem = chFunc.funcBody childNestingScope chp fromACN

            let sqfProofGen = {
                SequenceOfLikeProofGen.t = Asn1TypeOrAcnRefIA5.Asn1 t
                acnOuterMaxSize = nestingScope.acnOuterMaxSize
                uperOuterMaxSize = nestingScope.uperOuterMaxSize
                nestingLevel = nestingScope.nestingLevel
                nestingIx = nestingScope.nestingIx
                acnMaxOffset = nestingScope.acnOffset
                uperMaxOffset = nestingScope.uperOffset
                nestingScope = nestingScope
                cs = p
                encDec = internalItem |> Option.map (fun ii -> ii.funcBody)
                elemDecodeFn = None
                ixVariable = i
            }
            let auxiliaries, callAux = lm.lg.generateSequenceOfLikeAuxiliaries r (if fromACN then ACN else UPER) (SqOf o) sqfProofGen codec

            let absOffset = nestingScope.uperOffset
            let remBits = nestingScope.uperOuterMaxSize - nestingScope.uperOffset
            let lvl = max 0I (nestingScope.nestingLevel - 1I)
            let ix = nestingScope.nestingIx + 1I
            let offset = nestingScope.uperRelativeOffset
            let introSnap = nestingScope.nestingLevel = 0I

            match internalItem with
            | None  ->
                match o.minSize with
                | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper  -> None
                | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper ->
                    // Pass null (not "") so templates can use <if(sInternalItem)> to detect empty body (e.g. NULL element type)
                    let funcBody = varSize pp access  td i (null : string) o.minSize.uper o.maxSize.uper nSizeInBits child.uperMinSizeInBits nIntItemMaxSize 0I childInitExpr errCode.errCodeName absOffset remBits lvl ix offset introSnap callAux false false (lengthEnforced lengthCheck) codec
                    Some ({UPERFuncBodyResult.funcBody = funcBody; errCodes = [errCode]; localVariables = lv@nStringLength; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = auxiliaries; encOutcome = ownOutcome})
                | _                                                ->
                    let funcBody, localVariables = handleFragmentation lm td p codec errCode ii ( o.uperMaxSizeInBits) o.minSize.uper o.maxSize.uper "" nIntItemMaxSize false false EncodeOutcome.noWrite DecodeOutcome.Element
                    Some ({UPERFuncBodyResult.funcBody = funcBody; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = auxiliaries; encOutcome = ownOutcome})
            | Some internalItem ->
                let childErrCodes =  internalItem.errCodes
                let internalItemBody =
                    match codec, lm.lg.decodingKind with
                    | Decode, Copy ->
                        assert internalItem.resultExpr.IsSome
                        internalItem.funcBody + "\n" + (lm.uper.update_array_item pp i internalItem.resultExpr.Value)
                    | _ -> internalItem.funcBody
                // coverage step 12b: the loop does not test ret after an element that cannot fail (Ada: it states
                // result.Success as a loop invariant when the element writes it)
                let itemOutcome = encodeOutcomeOf codec internalItem.encOutcome
                let bItemCannotFail = codec = Encode && not itemOutcome.canFail
                let bItemWritesResult = itemOutcome.writes <> NoWrite
                // coverage step 14j (G1): the decode loop of a fixed size does not test result after an element that
                // cannot fail (Ada: Loop_Invariant (result.Success) when the element writes it)
                let bFixedItemCannotFail, bFixedItemWritesResult =
                    match codec, DecodeOutcome.uperSeqOfFixedElement r lm o with
                    | Encode, _                             -> bItemCannotFail, bItemWritesResult
                    | Decode, AlwaysSucceeds WritesResult   -> true, true
                    | Decode, AlwaysSucceeds NoResultWrite  -> true, false
                    | Decode, MayFail                       -> false, true
                // coverage step 14k (G1b): a variable size whose length fills its field and an element that cannot fail
                let varFullRange =
                    match codec, DecodeOutcome.uperSeqOfVarFullRangeElement r lm o with
                    | Decode, AlwaysSucceeds w -> Some (w = WritesResult)
                    | Decode, MayFail | Encode, _ -> None
                let ret,localVariables =
                    match o.minSize with
                    | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper -> fixedSize pp td i internalItemBody o.minSize.uper child.uperMinSizeInBits nIntItemMaxSize 0I childInitExpr callAux bFixedItemCannotFail bFixedItemWritesResult codec, nStringLength
                    | _ when varFullRange.IsSome -> lm.uper.seqOf_VarSize_fullRange pp access i internalItemBody o.minSize.uper o.maxSize.uper nSizeInBits nIntItemMaxSize varFullRange.Value, nStringLength
                    | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper -> varSize pp access  td i internalItemBody o.minSize.uper o.maxSize.uper nSizeInBits child.uperMinSizeInBits nIntItemMaxSize 0I childInitExpr errCode.errCodeName absOffset remBits lvl ix offset introSnap callAux bItemCannotFail bItemWritesResult (lengthEnforced lengthCheck) codec, nStringLength
                    | _ -> handleFragmentation lm td p codec errCode ii ( o.uperMaxSizeInBits) o.minSize.uper o.maxSize.uper internalItemBody nIntItemMaxSize false false internalItem.encOutcome DecodeOutcome.Element
                let ret = withFixedSizeCount r lm codec t o.isFixedSize o.minSize.uper p ret
                let encOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [ownOutcome; EncodeOutcome.loopElement internalItem.encOutcome])
                Some ({UPERFuncBodyResult.funcBody = ret; errCodes = errCode::childErrCodes; localVariables = lv@(localVariables@internalItem.localVariables); bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=internalItem.auxiliaries@auxiliaries; encOutcome = encOutcome})
        | Some baseFuncName ->
            let pp, resultExpr = adaptArgumentPtr lm codec p
            let funcBodyContent =  callBaseTypeFunc lm pp baseFuncName codec
            let funcBodyContent = funcBodyContent
            Some ({UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = baseFuncOutcome.Value})
    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  funcBody soSparkAnnotations  [] us

type private SequenceChildState = {
    childIx: bigint
    uperAccBits: bigint
    acnAccBits: bigint
}
type private SequenceChildStmt = {
    body: string option
    lvs: LocalVariable list
    errCodes: ErrorCode list
}
type private SequenceChildResult = {
    stmt: SequenceChildStmt option
    resultExpr: string option
    props: SequenceChildProps
    auxiliaries: string list
    bsReferenced: bool      // the child's code uses the bitstream (e.g. a call of a NULL type's codec)
    encOutcome: EncodeOutcome   // coverage step 12b: the child's encode part (an OPTIONAL child's runs on some paths)
    valReferenced: bool         // coverage step 14p: the child's code (or its presence handling) reads the value
}

/// Decoding a SEQUENCE whose children have no encoded content. A truly empty SEQUENCE gets
/// decodeEmptySeq (Ada: the null-record aggregate), but a SEQUENCE whose mandatory children are
/// all NULL is a record with these components (Ada: "record aggregate cannot be null", PUS-C
/// advanced test model), so each of them is set (decode_nullType).
let decodeSequenceWithoutContent (lm:LanguageMacros) (p:CodegenScope) (children:Asn1Child list) : string option =
    let isNullType (ch:Asn1Child) =
        match ch.Type.ActualType.Kind with
        | NullType _    -> true
        | _             -> false
    let nullChildren = children |> List.filter (fun ch -> ch.Optionality.IsNone && isNullType ch)
    let nullChildDecodes =
        nullChildren |> List.map (fun ch ->
            lm.lg.decode_nullType ((lm.lg.getSeqChild p.accessPath (lm.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String false).joined lm.lg))
    match nullChildDecodes with
    | []                                            -> lm.lg.decodeEmptySeq (p.accessPath.joined lm.lg)
    | stmts when stmts |> List.forall Option.isSome -> stmts |> List.choose id |> nestChildItems lm Decode
    | _                                             -> lm.lg.decodeEmptySeq (p.accessPath.joined lm.lg)

let createSequenceFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Sequence) (typeDefinition:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (children:SeqChildInfo list) (us:State)  =
    // stg macros
    let sequence_presence_bit       = lm.uper.sequence_presence_bit
    let sequence_presence_bit_fix   = lm.uper.sequence_presence_bit_fix
    let sequence_mandatory_child    = lm.uper.sequence_mandatory_child
    let sequence_optional_child     = lm.uper.sequence_optional_child
    let sequence_default_child      = lm.uper.sequence_default_child
    let sequence_build              = lm.uper.sequence_build

    let td = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)

    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let nonAcnChildren = children |> List.choose(fun c -> match c with Asn1Child c -> Some c | AcnChild _ -> None)
        let localVariables =
            match nonAcnChildren |> Seq.exists(fun x -> x.Optionality.IsSome) with
            | true when codec = CommonTypes.Decode && lm.lg.uper.requires_presenceBit -> [(FlagLocalVariable ("presenceBit", None))]
            | _ -> []
        let pp, resultExpr = joinedOrAsIdentifier lm codec p
        let access = lm.lg.getAccess p.accessPath

        let printPresenceBit (child: Asn1Child): string option =
            let childName = lm.lg.getAsn1ChildBackendName child
            let existVar =
                match codec, lm.lg.decodingKind with
                | Decode, Copy -> Some (lm.lg.existLocalName p.accessPath child)
                | _ -> None
            let absent, present =
                if lm.lg.usesBooleanPresenceBits then lm.lg.FalseLiteral, lm.lg.TrueLiteral
                else "0", "1"
            // please note that in decode, macro uper_sequence_presence_bit_fix
            // calls macro uper_sequence_presence_bit (i.e. behaves like optional)
            let seq_presence_bit_fix (value: string) =
                sequence_presence_bit_fix pp access childName existVar errCode.errCodeName value codec
            match child.Optionality, codec, lm.lg.decodeReadFailureModel with
            | None, _, _ -> None
            // coverage step 10b: a presence bit cannot fail and leaves the error code alone (DecodeOutcome.fs);
            // the fix bits decode like an optional one
            | Some _, Decode, ReadsCannotFail -> Some (lm.uper.sequence_presence_bit_noErrCode pp childName)
            | Some Asn1AcnAst.AlwaysAbsent, _, _ -> Some (seq_presence_bit_fix absent)
            | Some Asn1AcnAst.AlwaysPresent, _, _ -> Some (seq_presence_bit_fix present)
            | Some (Asn1AcnAst.Optional opt), _, _ -> Some (sequence_presence_bit pp access childName existVar errCode.errCodeName codec)

        let handleChild (s: SequenceChildState) (child:Asn1Child): SequenceChildResult * SequenceChildState =
            let childName =  TL "handleChild_01" (fun () -> lm.lg.getAsn1ChildBackendName child)
            let childTypeDef = TL "handleChild_02" (fun () ->
                // Issue 91: a child of a CONTAINING type assignment (whose typedef is the contents') is decoded by the
                // type assignment's own function; only the Python templates use this name (`<class>.decode_uper`)
                let typedefName () = child.Type.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)
                match child.Type.Kind with
                | ReferenceType rf ->
                    match containingTasTypeName r lm rf.baseInfo t with
                    | Some n -> n
                    | None   -> typedefName ()
                | _ -> typedefName ())
            let childNestingScope =
                TL "handleChild_03" (fun () -> 
                {nestingScope with
                    nestingLevel = nestingScope.nestingLevel + 1I
                    nestingIx = nestingScope.nestingIx + s.childIx
                    uperRelativeOffset = s.uperAccBits
                    uperOffset = nestingScope.uperOffset + s.uperAccBits
                    parents = (p, t) :: nestingScope.parents})
            let chFunc = TL "handleChild_04" (fun () -> child.Type.getUperFunction codec)
            let childSel = TL "handleChild_05" (fun () -> lm.lg.getSeqChild p.accessPath childName child.Type.isIA5String child.Optionality.IsSome)
            let childP =
                TL "handleChild_06" (fun () -> 
                let newArg = if lm.lg.usesWrappedOptional && childSel.isOptional && codec = Encode then childSel.asLast else childSel
                {p with accessPath = lm.lg.componentPath codec newArg})
            let log_name = "HC_" + child.Type.Kind.BaseAsn1Type
            let childContentResult = TL log_name (fun () -> chFunc.funcBody childNestingScope childP fromACN)
            let existVar =
                TL "handleChild_08" (fun () -> 
                match codec, lm.lg.decodingKind with
                | Decode, Copy -> Some (lm.lg.existLocalName p.accessPath child)
                | _ -> None)

            let props = TL "handleChild_09" (fun () -> {info=(Asn1Child child).toAsn1AcnAst; sel=childSel; uperMaxOffset=s.uperAccBits; acnMaxOffset=s.acnAccBits})
            let newAcc = TL "handleChild_10" (fun () -> {childIx=s.childIx + 1I; uperAccBits=s.uperAccBits + child.uperMaxSizeInBits; acnAccBits=s.acnAccBits + child.acnMaxSizeInBits})

            let childContentResult =
                match childContentResult with
                | Some c -> Some c
                | None when lm.lg.emitOptionalChildWithEmptyBody && child.Optionality.IsSome ->
                    Some { funcBody = ""; errCodes = []; localVariables = []; bValIsUnReferenced = true; bBsIsUnReferenced = true; resultExpr = None; auxiliaries = []; encOutcome = EncodeOutcome.unknown }
                | None -> None

            match childContentResult with
            | None ->
                // Copy-decoding expects to have a result expression (even if unused), so we pick the initExpression
                let childResultExpr =
                    TL "handleChild_11" (fun () -> 
                    match codec, lm.lg.decodingKind with
                    | Decode, Copy -> Some (child.Type.initFunction.initExpressionFnc ())
                    | _ -> None)
                {stmt=None; resultExpr=childResultExpr; props=props; auxiliaries = []; bsReferenced = false; encOutcome = EncodeOutcome.noWrite; valReferenced = presenceReadsVal child.Optionality}, newAcc
            | Some childContent ->
                let isPrimitiveType =
                    match lm.lg.getTypeDefinition child.Type.FT_TypeDefinition with
                    | FE_PrimitiveTypeDefinition t -> t.kind.IsPrimitiveReference2RTL
                    | _ -> false
                
                
                let bInPlace = isPrimitiveType || lm.lg.isUperInlineRequired child.Type.toAsn1AcnAst
                let childBody, child_localVariables =
                    match child.Optionality with
                    | None -> TL "handleChild_12" (fun () -> Some (sequence_mandatory_child pp (lm.lg.getAccess p.accessPath) childName childContent.funcBody childTypeDef bInPlace codec) , childContent.localVariables)
                    | Some Asn1AcnAst.AlwaysAbsent ->
                        TL "handleChild_13" (fun () -> 
                        match codec with
                        | CommonTypes.Encode -> None, []
                        | CommonTypes.Decode -> Some (sequence_optional_child pp access childName childContent.funcBody existVar childContent.resultExpr childTypeDef bInPlace codec), childContent.localVariables)
                    | Some Asn1AcnAst.AlwaysPresent ->
                        TL "handleChild_14" (fun () -> 
                        let childBody = if String.IsNullOrWhiteSpace childContent.funcBody then lm.lg.emptyStatement else childContent.funcBody
                        if lm.lg.usesWrappedOptional then
                            Some (sequence_optional_child pp access childName childBody existVar childContent.resultExpr childTypeDef bInPlace codec), childContent.localVariables
                        else
                            match codec with
                            | CommonTypes.Encode -> Some childBody, childContent.localVariables
                            | CommonTypes.Decode -> Some (sequence_optional_child pp access childName childBody existVar childContent.resultExpr childTypeDef bInPlace codec), childContent.localVariables)
                    | Some (Asn1AcnAst.Optional opt) ->
                        TL "handleChild_15" (fun () ->
                        match opt.defaultValue with
                        | None -> Some (sequence_optional_child pp access childName childContent.funcBody existVar childContent.resultExpr childTypeDef bInPlace codec), childContent.localVariables
                        | Some v ->
                            let defInit= child.Type.initFunction.initByAsn1Value childP (mapValue v).kind
                            Some (sequence_default_child pp access childName childContent.funcBody existVar childContent.resultExpr childTypeDef defInit bInPlace codec), childContent.localVariables)
                TL "handleChild_16" (fun () ->
                // For non-primitive children in decode mode for python, the template assigns the child's local (asIdentifier)
                // So we need to override the resultExpr to match what the template generates
                let adjustedResultExpr =
                    lm.lg.adjustChildDecodeResultExpr codec isPrimitiveType pp childName childContent.resultExpr
                {
                    stmt = Some {
                        body = childBody
                        lvs = child_localVariables
                        errCodes = childContent.errCodes
                    }
                    resultExpr = adjustedResultExpr
                    props = props
                    auxiliaries = childContent.auxiliaries
                    // an ALWAYS ABSENT child only clears its presence flag: its codec is not emitted
                    bsReferenced =
                        match child.Optionality with
                        | Some Asn1AcnAst.AlwaysAbsent  -> false
                        | _                             -> not childContent.bBsIsUnReferenced
                    encOutcome =
                        match child.Optionality with
                        | None
                        | Some Asn1AcnAst.AlwaysPresent     -> childContent.encOutcome
                        | Some Asn1AcnAst.AlwaysAbsent      -> EncodeOutcome.noWrite     // no encode statement
                        | Some (Asn1AcnAst.Optional _)      -> EncodeOutcome.conditional childContent.encOutcome
                    // (14q: an ALWAYS ABSENT child has no encode statement)
                    valReferenced =
                        match child.Optionality with
                        | Some Asn1AcnAst.AlwaysAbsent -> codec = Decode
                        | _                            -> presenceReadsVal child.Optionality || not childContent.bValIsUnReferenced
                }, newAcc)

        let presenceBits = TL "SQ_UPER_presenceBits" (fun () -> nonAcnChildren |> List.map printPresenceBit)
        let nbPresenceBits = TL "SQ_UPER_nbPresenceBits" (fun () -> presenceBits |> List.sumBy (fun s -> if s.IsSome then 1I else 0I))
        let childrenStatements00, _ = TL "SQ_UPER_handleChild" (fun () -> nonAcnChildren |> foldMap handleChild {childIx=nbPresenceBits; uperAccBits=nbPresenceBits; acnAccBits=nbPresenceBits})

        let seqProofGen =
            TL "SQ_UPER_seqProofGen" (fun () -> 
                let children = childrenStatements00 |> List.map (fun xs -> xs.props)
                {SequenceProofGen.t = t; sq = o; sel = p.accessPath; acnOuterMaxSize = nestingScope.acnOuterMaxSize; uperOuterMaxSize = nestingScope.uperOuterMaxSize;
                nestingLevel = nestingScope.nestingLevel; nestingIx = nestingScope.nestingIx;
                uperMaxOffset = nestingScope.uperOffset; acnMaxOffset = nestingScope.acnOffset;
                acnSiblingMaxSize = nestingScope.acnSiblingMaxSize; uperSiblingMaxSize = nestingScope.uperSiblingMaxSize;
                children = children})
        let allStmts =
            TL "SQ_UPER_allStmts" (fun () -> 
                let children = childrenStatements00 |> List.map (fun s -> s.stmt |> Option.bind (fun stmt -> stmt.body))
                presenceBits @ children)
        let childrenStatements = lm.lg.generateSequenceChildProof r UPER allStmts seqProofGen codec

        let childrenStatements0 = TL "SQ_UPER_1" (fun () -> childrenStatements00 |> List.choose(fun s -> s.stmt))
        let childrenLocalVars = childrenStatements0 |> List.collect(fun s -> s.lvs)
        let childrenErrCodes = childrenStatements0 |> List.collect(fun s -> s.errCodes)
        let childrenResultExpr = childrenStatements00 |> List.choose(fun res -> res.resultExpr)
        let childrenAuxiliaries = childrenStatements00 |> List.collect (fun s -> s.auxiliaries)

        // If we are Decoding with Copy decoding kind, then all children `resultExpr` must be defined as well (i.e. we must have the same number of `resultExpr` as children)
        assert (resultExpr.IsNone || childrenResultExpr.Length = nonAcnChildren.Length)
        let seqBuild    = resultExpr |> Option.map (fun res -> sequence_build res td p.accessPath.isOptional childrenResultExpr) |> Option.toList
        let proof = lm.lg.generateSequenceProof r UPER t o nestingScope p.accessPath codec
        let aux = lm.lg.generateSequenceAuxiliaries r UPER t o nestingScope p.accessPath codec
        let seqContent  =
            match codec, lm.lg.decodeReadFailureModel with
            | Decode, ReadsCannotFail ->
                // coverage step 10b: no check after a part that cannot fail (DecodeOutcome.fs)
                let partOutcomes =
                    (presenceBits |> List.map (fun _ -> AlwaysSucceeds WritesResult)) @
                    (nonAcnChildren |> List.map (fun c -> DecodeOutcome.uperChild r lm c.Type.toAsn1AcnAst))
                let parts = List.zip allStmts partOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, o))
                (parts @ ((seqBuild@proof) |> List.map (fun s -> s, MayFail))) |> nestItemsByOutcome lm
            | Encode, _ when lm.lg.encoderValidationModel <> EncodersCallEveryValidation ->
                // coverage step 12b: no check after a part that cannot fail (DAstUtilFunctions.nestEncodeParts)
                let partOutcomes =
                    (presenceBits |> List.map (fun _ -> lm.lg.encodeTemplateOutcome EncPresenceBits)) @
                    (childrenStatements00 |> List.map (fun c -> c.encOutcome))
                let parts = List.zip allStmts partOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, o))
                (parts @ ((seqBuild@proof) |> List.map (fun s -> s, EncodeOutcome.unknown))) |> nestEncodeParts lm
            | Decode, ReadsCanFail when lm.lg.decodeJoinsByWrites ->
                // coverage step 14c3: no check after a part that writes no ret (DecodeOutcome.decodeChildPartWrites)
                let partOutcomes =
                    (presenceBits |> List.map (fun _ -> EncodeOutcome.unknown)) @
                    (nonAcnChildren |> List.map (fun c ->
                        // cycle 15q S4: a mandatory (or ALWAYS PRESENT) reference decoded by a call (uperEquivalence, as
                        // createReferenceFunction) of a type assignment's decoder that cannot fail (State.decodeCallCannotFail)
                        let cannotFailCall =
                            match c.Optionality with
                            | Some (Asn1AcnAst.AlwaysAbsent | Asn1AcnAst.Optional _) -> None
                            | None | Some Asn1AcnAst.AlwaysPresent ->
                                match c.Type.Kind with
                                | ReferenceType rt ->
                                    let isCall () =
                                        let t1 = Asn1AcnAstUtilFunctions.GetActualTypeByName r rt.baseInfo.modName rt.baseInfo.tasName
                                        TypesEquivalence.uperEquivalence t1 rt.baseInfo.resolvedType
                                    match rt.baseInfo.encodingOptions.IsNone && isCall () with
                                    | true  ->
                                        let _, fn = getReferenceCallFuncName r lm rt.definitionOrRef rt.baseInfo c.Type.toAsn1AcnAst "" Decode
                                        match us.decodeCallCannotFail.TryFind (encodeCallKey lm t.id.ModName fn) with
                                        | Some true         -> Some (EncodeOutcome.call fn false)
                                        | Some false | None -> None
                                    | false -> None
                                | Integer _ | Real _ | IA5String _ | OctetString _ | NullType _ | BitString _ | Boolean _
                                | Enumerated _ | ObjectIdentifier _ | SequenceOf _ | Sequence _ | Choice _ | TimeType _ -> None
                        match cannotFailCall with
                        | Some callOutcome -> callOutcome
                        | None             -> DecodeOutcome.decodeChildPartWrites (DecodeOutcome.uperOneValue r lm) c.Optionality c.Type.toAsn1AcnAst))
                // cycle 15q (Issue 301): a claim holds only when the part's text agrees
                let parts = List.zip allStmts partOutcomes |> List.choose (fun (stmt, o) -> stmt |> Option.map (fun s -> s, DAstUtilFunctions.decodePartOutcome lm s o))
                (parts @ ((seqBuild@proof) |> List.map (fun s -> s, EncodeOutcome.unknown))) |> nestEncodeParts lm
            | Decode, ReadsCanFail
            | Encode, _               -> (childrenStatements@seqBuild@proof) |> nestChildItems lm codec
        // coverage step 12b: the parts of the body in order, an OPTIONAL child's on some paths only
        let encOutcome =
            encodeOutcomeOf codec (
                EncodeOutcome.sequence (
                    (presenceBits |> List.choose id |> List.map (fun _ -> lm.lg.encodeTemplateOutcome EncPresenceBits)) @
                    (childrenStatements00 |> List.filter (fun c -> c.stmt |> Option.exists (fun st -> st.body.IsSome)) |> List.map (fun c -> c.encOutcome))))
        TL "SQ_UPER_8" (fun () ->
            match seqContent, codec with
            | None, CommonTypes.Decode ->
                match decodeSequenceWithoutContent lm p nonAcnChildren with
                | None -> None
                | Some decodeEmptySeq -> Some ({UPERFuncBodyResult.funcBody = decodeEmptySeq; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=true; resultExpr=resultExpr; auxiliaries=[]; encOutcome = EncodeOutcome.unknown})
            | None, _ -> None
            | Some ret, _ ->
                // coverage step 14p: an encoder that does not call its validator (12a) and whose children read nothing of
                // the value (e.g. INTEGER (100), encoded in no bits) does not reference val (Ada: pragma Unreferenced)
                let bValIsUnReferenced =
                    // (14q: the fixed presence bits of ALWAYS ABSENT / PRESENT children are constants)
                    codec = Encode && (nonAcnChildren |> List.forall (fun c -> match c.Optionality with Some (Asn1AcnAst.Optional _) -> false | _ -> true)) &&
                        List.isEmpty seqBuild && List.isEmpty proof &&
                        not (childrenStatements00 |> List.exists (fun c -> c.valReferenced))
                Some ({UPERFuncBodyResult.funcBody = ret; errCodes = errCode::childrenErrCodes; localVariables = localVariables@childrenLocalVars; bValIsUnReferenced=bValIsUnReferenced; bBsIsUnReferenced=(o.uperMaxSizeInBits = 0I) && not (childrenStatements00 |> List.exists (fun s -> s.bsReferenced)); resultExpr=resultExpr; auxiliaries=childrenAuxiliaries @ aux; encOutcome = encOutcome}))

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
    createUperFunction r lm codec t typeDefinition None  isValidFunc  funcBody soSparkAnnotations  [] us



let createChoiceFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Choice) (typeDefinition:TypeDefinitionOrReference)  (baseTypeUperFunc : UPerFunction option) (isValidFunc: IsValidFunction option) (children:ChChildInfo list) (us:State)  =
    let baseFuncOutcome = baseTypeUperFunc |> Option.bind (fun f -> f.funcName) |> Option.map (encodeCallOutcome lm t.id.ModName us codec)
    // stg macros
    let choice_child       = lm.uper.choice_child
    let choice             = lm.uper.choice

    let baseFuncName =  match baseTypeUperFunc  with None -> None | Some baseFunc -> baseFunc.funcName
    let sChoiceIndexName = (lm.lg.getLongTypedefName typeDefinition) + "_index_tmp"
    // coverage step 14c3: one alternative, the index is not read (DecodeOutcome.choiceOneAlternative)
    let bOneAlternative = codec = CommonTypes.Decode && DecodeOutcome.choiceOneAlternative lm o
    let localVariables =
        match codec, bOneAlternative with
        | CommonTypes.Encode, _         -> []
        | CommonTypes.Decode, true      -> []
        | CommonTypes.Decode, false     -> [(Asn1SIntLocalVariable (sChoiceIndexName, None))]

    let typeDefinitionName = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)

    let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let td0 = lm.lg.getChoiceTypeDefinition o.typeDef
        let td = td0.longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let acnSiblingMaxSize = children |> List.map (fun c -> c.chType.acnMaxSizeInBits) |> List.max
        let uperSiblingMaxSize = children |> List.map (fun c -> c.chType.uperMaxSizeInBits) |> List.max

        let handleChild (nIndexSizeInBits: BigInteger) (i: int) (child: ChChildInfo): (string * LocalVariable list * ErrorCode list * string list) * EncodeOutcome * bool =
            let childNestingScope =
                {nestingScope with
                    nestingLevel = nestingScope.nestingLevel + 1I
                    uperSiblingMaxSize = Some uperSiblingMaxSize
                    acnSiblingMaxSize = Some acnSiblingMaxSize
                    parents = (p, t) :: nestingScope.parents}
            let chFunc = child.chType.getUperFunction codec
            let sChildName = (lm.lg.getAsn1ChChildBackendName child)
            let sChildTypeDef = child.chType.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules (lm.lg.moduleOfCodecBody t)
            let uperChildRes =
                match lm.lg.uper.catd with
                | false   ->
                    let childPath =
                        match codec, lm.lg.choiceChildDecodePath p.accessPath sChildName with
                        | Decode, Some customPath -> customPath
                        | _ -> lm.lg.getChChild p.accessPath sChildName child.chType.isIA5String
                    chFunc.funcBody childNestingScope ({p with accessPath = childPath}) fromACN
                | true when codec = CommonTypes.Decode -> chFunc.funcBody childNestingScope {p with accessPath = AccessPath.valueEmptyPath (sChildName + "_tmp")} fromACN
                | true -> chFunc.funcBody childNestingScope ({p with accessPath = lm.lg.getChChild p.accessPath (lm.lg.getAsn1ChChildBackendName child) child.chType.isIA5String}) fromACN
            let isSequence = match child.chType.Kind with | Sequence _ -> true | _ -> false
            let isEnum = match child.chType.Kind with | Enumerated _ -> true | _ -> false
            let sChildInitExpr = child.chType.initFunction.initExpressionFnc()
            let sChoiceTypeName = typeDefinitionName

            let mk_choice_child (childContent: string): string =
                let pp, _ = joinedOrAsIdentifier lm codec p
                let sChildLocal = lm.lg.choiceChildDecodePath p.accessPath sChildName |> Option.map (fun path -> path.rootId) |> Option.defaultValue sChildName
                let childContent = lm.lg.adaptFuncBodyChoice child.chType.Kind codec lm.uper UPER childContent sChildTypeDef sChildLocal
                match bOneAlternative with
                | true  -> lm.uper.choice_one_alternative pp (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some typeDefinition) child) childContent
                | false -> choice_child pp (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some typeDefinition) child) (BigInteger i) nIndexSizeInBits (BigInteger (children.Length - 1)) childContent sChildName sChildTypeDef sChoiceTypeName sChildInitExpr isSequence isEnum codec

            match uperChildRes with
            | None              ->
                let childContent =
                    match lm.lg.uper.catd with
                    | false -> lm.lg.createSingleLineComment "no encoding/decoding is required"
                    | true when codec=Decode ->
                        let childp = ({p with accessPath = AccessPath.valueEmptyPath ((lm.lg.getAsn1ChChildBackendName child) + "_tmp")})
                        match child.chType.ActualType.Kind with
                        | NullType _    -> lm.uper.decode_nullType childp.accessPath.rootId
                        | Sequence _    -> lm.uper.decode_empty_sequence_emptySeq childp.accessPath.rootId
                        | _             -> lm.lg.createSingleLineComment "no encoding/decoding is required"
                    | true   -> lm.lg.createSingleLineComment "no encoding/decoding is required"
                (mk_choice_child childContent, [], [], []), lm.lg.encodeTemplateOutcome EncRtlWritesOnly, true
            | Some childContent ->
                // coverage step 12b: the arm writes the index, then encodes the child
                (mk_choice_child childContent.funcBody, childContent.localVariables, childContent.errCodes, childContent.auxiliaries),
                    EncodeOutcome.sequence [lm.lg.encodeTemplateOutcome EncRtlWritesOnly; childContent.encOutcome], childContent.bBsIsUnReferenced

        let aux = lm.lg.generateChoiceAuxiliaries r UPER t o nestingScope p.accessPath codec
        match baseFuncName with
        | None ->
            let nIndexSizeInBits = (GetNumberOfBitsForNonNegativeInteger (BigInteger (children.Length - 1)))
            let childrenContent3, armOutcomes, armsBsUnReferenced = children |> List.mapi (handleChild nIndexSizeInBits) |> List.unzip3
            // coverage step 14c3: without the index read, the decoder reads the stream only in its alternative
            let bBsIsUnReferenced = bOneAlternative && List.forall id armsBsUnReferenced
            // coverage step 12b: one arm runs, then (C) the default arm of an invalid selector
            let encOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [EncodeOutcome.alternatives true armOutcomes; lm.lg.encodeTemplateOutcome EncChoiceDefaultArm])
            let childrenContent = childrenContent3 |> List.map(fun (s,_,_,_) -> s)
            let childrenLocalvars = childrenContent3 |> List.collect(fun (_,s,_,_) -> s)
            let childrenErrCodes = childrenContent3 |> List.collect(fun (_,_,s,_) -> s)
            let childrenAuxiliaries = childrenContent3 |> List.collect(fun (_,_,_,a) -> a)
            let introSnap = nestingScope.nestingLevel = 0I
            let pp, resultExpr = joinedOrAsIdentifier lm codec p
            // coverage step 14c2a: 2^nIndexSizeInBits alternatives that cannot fail (DecodeOutcome.uperChoiceFullIndex)
            let ret =
                match codec, bOneAlternative, DecodeOutcome.uperChoiceFullIndex r lm o with
                | Decode, true, _                    -> childrenContent.Head
                | Decode, false, Some (nFullBits, _) -> lm.uper.choice_fullIndex pp (lm.lg.getAccess p.accessPath) childrenContent sChoiceIndexName td nFullBits
                | Decode, false, None
                | Encode, _, _                       -> choice pp (lm.lg.getAccess p.accessPath) childrenContent (BigInteger (children.Length - 1)) sChoiceIndexName errCode.errCodeName td nIndexSizeInBits introSnap codec
            let ret = lm.lg.generateChoiceProof r UPER t o ret p.accessPath codec
            Some ({UPERFuncBodyResult.funcBody = ret; errCodes = errCode::childrenErrCodes; localVariables = localVariables@childrenLocalvars; bValIsUnReferenced=false; bBsIsUnReferenced=bBsIsUnReferenced; resultExpr=resultExpr; auxiliaries=childrenAuxiliaries @ aux; encOutcome = encOutcome})
        | Some baseFuncName ->
            let pp, resultExpr = adaptArgumentPtr lm codec p
            let funcBodyContent = callBaseTypeFunc lm pp baseFuncName codec
            let ret = lm.lg.generateChoiceProof r UPER t o funcBodyContent p.accessPath codec
            Some ({UPERFuncBodyResult.funcBody = ret; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=aux; encOutcome = baseFuncOutcome.Value})

    let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)

    createUperFunction r lm codec t typeDefinition baseTypeUperFunc  isValidFunc  funcBody soSparkAnnotations  [] us

let createReferenceFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) (typeDefinition:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (baseType:Asn1Type) (us:State)  =
    let baseTypeDefinitionName, baseFncName = getReferenceCallFuncName r lm typeDefinition o t "" codec

    match o.encodingOptions with
    | None          ->
        let t1              = Asn1AcnAstUtilFunctions.GetActualTypeByName r o.modName o.tasName
        let t1WithExtensions = o.resolvedType;
        let areUperTypesEquivalent = TL "UPER_REF_01" (fun () -> TypesEquivalence.uperEquivalence t1 t1WithExtensions)
        match areUperTypesEquivalent with
        | true  ->
            let soSparkAnnotations = TL "UPER_REF_02" (fun () -> Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec))
            let ns =
                match t.id.topLevelTas with
                | None -> us
                | Some tasInfo ->
                    let caller = {Caller.typeId = tasInfo; funcType=UperEncDecFunctionType}
                    let callee = {Callee.typeId = {TypeAssignmentInfo.modName = o.modName.Value; tasName=o.tasName.Value} ; funcType=UperEncDecFunctionType}
                    addFunctionCallToState us caller callee

            // coverage step 12b: what the call of the referenced type's encoder does; 14q (Q3 b): its body when this site's
            // validation is the one the encoder would repeat
            let callTarget, callOutcome = encodeCallTarget lm t.id.ModName us codec t.id baseFncName
            let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
                let pp, resultExpr = paramValueOrIdentifier lm codec t p
                let funcBodyContent = TL "UPER_REF_05" (fun () ->
                    match p.accessPath.steps with
                    | [] ->
                        let baseContent = callSuperclassFunc lm pp callTarget codec
                        match codec with
                        | Decode when nestingScope.nestingLevel = 0I ->
                            let rec isPrimitive (kind: Asn1AcnAst.Asn1TypeKind) =
                                match kind with
                                | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _ -> true
                                | Asn1AcnAst.ReferenceType refType -> isPrimitive refType.resolvedType.Kind
                                | _ -> false
                            match lm.lg.subtypeDecodeWrap pp (lm.lg.getLongTypedefName typeDefinition) (isPrimitive o.resolvedType.Kind) with
                            | Some wrapLine -> baseContent + "\n" + wrapLine
                            | None -> baseContent
                        | _ -> baseContent
                    | _ -> callBaseTypeFunc lm pp callTarget codec
                )
                // cycle b4b: a call proved by the validator contracts states it right after the call (encodeCallStatement);
                // inside the loops of a fragmented SEQUENCE OF the check stays (dropValidatorContract)
                let _, callOutcome = dropValidatorContract lm t.id.ModName us codec (callTarget, callOutcome) (underUperFragmentedSequenceOf nestingScope.parents)
                let funcBodyContent, callOutcome = encodeCallStatement lm codec funcBodyContent callOutcome
                Some {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = callOutcome}
            TL "UPER_REF_06" (fun () -> createUperFunction r lm codec t typeDefinition None  isValidFunc  funcBody soSparkAnnotations [] ns)
        | false ->
            // the resolved type's function is reused (a merged type with ids of its own, i.e. constraints at the site; since
            // Issue 384 never an unconstrained reference): its calls are recorded under baseType's type assignment, the caller
            // gets the same callees (cycle i379 stage c round 2, DAstUtilFunctions.addReusedFunctionCallees, a guard since i384)
            baseType.getUperFunction codec, addReusedFunctionCallees us t baseType UperEncDecFunctionType
    | Some opts  ->
        TL "UPER_REF_50" (fun () -> 
            let octet_string_containing_func  = lm.uper.octet_string_containing_func
            let bit_string_containing_func  = lm.uper.bit_string_containing_func
            let soSparkAnnotations = Some(sparkAnnotations lm (lm.lg.getLongTypedefName typeDefinition) codec)
            // coverage step 14p: the call of X's encoder, then the general length and the contents (C: a flag)
            let callTarget0, callOutcome0 = encodeCallTarget lm t.id.ModName us codec t.id baseFncName
            // Issue 94: emitted also when X encodes nothing (NULL, an empty SEQUENCE): X.691 10.1.3 sends one zero octet
            let funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
                // cycle b4b: inside the loops of a fragmented SEQUENCE OF the check stays (dropValidatorContract)
                let callTarget, callOutcome = dropValidatorContract lm t.id.ModName us codec (callTarget0, callOutcome0) (underUperFragmentedSequenceOf nestingScope.parents)
                let bCallCannotFail = codec = Encode && not callOutcome.canFail
                // cycle b4b: after a call of another package's _aux proved by the validator contracts, the template prints that
                // note instead of its own (Post => result.Success) comment
                let soCallNote = encodeCallProvedNote lm codec callOutcome
                let containingOutcome = encodeOutcomeOf codec (EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncContainingUper])
                let pp, resultExpr = paramValueOrIdentifier lm codec t p
                // Issue 94 (X.691 10.1.3, 9.3.16): general length, contents padded to whole octets, at least one octet.
                // The decoder accepts 0 .. the maximum (octets, or bits for a BIT STRING).
                let nContentsOctets = uPER.containingOctets o.resolvedType.uperMaxSizeInBits
                // Issue 134: the region never exceeds the temporary buffer (sBufferBytes, the callee's maximum): the
                // site has no uPER encoding of its own, so a larger region is a compiler bug, not a user error.
                let calleeType =
                    match containedCalleeTas r o with
                    | Some tas -> tas.Type
                    | None     -> GetActualTypeByName r o.modName o.tasName
                let calleeOctets = max 1I ((calleeType.uperMaxSizeInBits + 7I) / 8I)
                match nContentsOctets > calleeOctets with
                | true  -> raise (BugErrorException (sprintf "uPER CONTAINING region of %s octets larger than the buffer of %s (%s octets) at %s" (nContentsOctets.ToString()) o.tasName.Value (calleeOctets.ToString()) t.id.AsString))
                | false -> ()
                let sBufferBytes =
                    match o.resolvedType.uperMaxSizeInBits > 0I with
                    | true  -> sprintf "%s_REQUIRED_BYTES_FOR_ENCODING" baseTypeDefinitionName
                    | false -> "1"
                let funcBodyContent =
                    match opts.octOrBitStr with
                    | ContainedInOctString  -> octet_string_containing_func pp callTarget baseTypeDefinitionName sBufferBytes nContentsOctets errCode.errCodeName bCallCannotFail soCallNote codec
                    | ContainedInBitString  -> bit_string_containing_func pp callTarget baseTypeDefinitionName sBufferBytes (nContentsOctets * 8I) errCode.errCodeName bCallCannotFail soCallNote codec
                Some {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries = []; encOutcome = containingOutcome}
            createUperFunction r lm codec t typeDefinition None  isValidFunc  funcBody soSparkAnnotations  [] (addContainedCallEdge r us t o UperEncDecFunctionType))

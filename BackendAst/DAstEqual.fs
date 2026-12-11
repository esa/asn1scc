module DAstEqual
open System
open System.Numerics
open System.IO

open FsUtils
open CommonTypes
open Asn1AcnAstUtilFunctions

open DAst
open DAstUtilFunctions
open Language


// TODO
// 1 In sequences with default components, default value must be taken into account when component not present.

let callBaseTypeFunc (lm:LanguageMacros)          = lm.equal.call_base_type_func
let makeExpressionToStatement (lm:LanguageMacros) = lm.equal.makeExpressionToStatement


let isEqualBodyPrimitive (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    Some (lm.equal.isEqual_Primitive (lm.lg.getValue v1.accessPath) (lm.lg.getValue v2.accessPath)  , [])

let isEqualBodyBoolean (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    Some (lm.equal.isEqual_Boolean (lm.lg.getValue v1.accessPath) (lm.lg.getValue v2.accessPath)  , [])
    
let isEqualBodyEnumerated (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    Some (lm.equal.isEqual_Enumerated (lm.lg.getValue v1.accessPath) (lm.lg.getValue v2.accessPath)  , [])
  
let isEqualBodyInteger (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    Some (lm.equal.isEqual_Integer (lm.lg.getValue v1.accessPath) (lm.lg.getValue v2.accessPath) , [])  
let isEqualBodyString (lm:LanguageMacros) (nMax:BigInteger) (v1:CodegenScope) (v2:CodegenScope) =
    Some (lm.equal.isEqual_String (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) nMax, [])

let isEqualBodyObjectIdentifier (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    let p1 = lm.lg.getPointer v1.accessPath
    let p2 = lm.lg.getPointer v2.accessPath
    Some (lm.equal.isObjectIdentifier_equal p1 p2, [])

let isEqualBodyTimeType (o:Asn1AcnAst.TimeType) (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
    let namespacePrefix = lm.lg.rtlModuleName
    let getRtlTypeName  =
        match o.timeClass with
        |Asn1LocalTime                      _ -> lm.typeDef.Declare_Asn1LocalTimeNoRTL
        |Asn1UtcTime                        _ -> lm.typeDef.Declare_Asn1UtcTimeNoRTL
        |Asn1LocalTimeWithTimeZone          _ -> lm.typeDef.Declare_Asn1LocalTimeWithTimeZoneNoRTL
        |Asn1Date                             -> lm.typeDef.Declare_Asn1DateNoRTL
        |Asn1Date_LocalTime                 _ -> lm.typeDef.Declare_Asn1Date_LocalTimeNoRTL
        |Asn1Date_UtcTime                   _ -> lm.typeDef.Declare_Asn1Date_UtcTimeNoRTL
        |Asn1Date_LocalTimeWithTimeZone     _ -> lm.typeDef.Declare_Asn1Date_LocalTimeWithTimeZoneNoRTL
    let timeTypeName = getRtlTypeName ()
    Some (sprintf "%s%s_equal(%s, %s)" namespacePrefix timeTypeName (lm.lg.getPointer v1.accessPath) (lm.lg.getPointer v2.accessPath)  , [])


let isEqualBodyOctetString (lm:LanguageMacros) sMin sMax (v1:CodegenScope) (v2:CodegenScope) =
    let v1 = sprintf "%s%s" (v1.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath)
    let v2 = sprintf "%s%s" (v2.accessPath.joined lm.lg) (lm.lg.getAccess v2.accessPath)
    Some (lm.equal.isEqual_OctetString v1 v2 (sMin = sMax) sMax, [])

let isEqualBodyBitString  (lm:LanguageMacros) sMin sMax (v1:CodegenScope) (v2:CodegenScope) =
    let v1 = sprintf "%s%s" (v1.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath)
    let v2 = sprintf "%s%s" (v2.accessPath.joined lm.lg) (lm.lg.getAccess v2.accessPath)
    Some (lm.equal.isEqual_BitString v1 v2 (sMin = sMax) sMax (sMax / 8I > 0I) (sMax % 8I > 0I), [])


/// Cycle 15q S8: a type whose values hold no data, so its Equal returns TRUE for any two values: NULL, a reference to
/// such a type, a SEQUENCE whose ASN.1 components are all mandatory and hold no data (ACN fields are not compared).
/// Closed by default: an OPTIONAL / ALWAYS PRESENT / ALWAYS ABSENT component compares its presence flag, a CHOICE its
/// selector, a SEQUENCE OF its count.
let rec typeHoldsNoData (t:Asn1AcnAst.Asn1Type) : bool =
    match t.Kind with
    | Asn1AcnAst.NullType _         -> true
    | Asn1AcnAst.ReferenceType rf   -> typeHoldsNoData rf.resolvedType
    | Asn1AcnAst.Sequence sq ->
        sq.children |> List.forall (fun c ->
            match c with
            | Asn1AcnAst.Asn1Child a    -> a.Optionality.IsNone && typeHoldsNoData a.Type
            | Asn1AcnAst.AcnChild _     -> true)
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _
    | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Choice _ -> false

/// Cycle 15w (S8 / G2, Ada): a type whose values hold no data and whose Equal calls no Equal function of a type
/// assignment: NULL (also through a reference: its Equal has no body), a SEQUENCE of such mandatory components (ACN
/// fields are not compared), and, where the selector can only name an alternative (choiceSelectorHoldsOnlyAlternatives),
/// a CHOICE with one such alternative. A reference to any other type assignment is excluded on purpose: its Equal
/// function is emitted anyway and must keep its caller (else its statements are no longer run by the tests).
let rec typeHoldsNoDataLm (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : bool =
    match t.Kind with
    | Asn1AcnAst.NullType _         -> true
    | Asn1AcnAst.ReferenceType rf   ->
        match rf.resolvedType.ActualType.Kind with
        | Asn1AcnAst.NullType _ -> true
        | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
        | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _
        | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _
        | Asn1AcnAst.Choice _ | Asn1AcnAst.ReferenceType _ -> false
    | Asn1AcnAst.Sequence sq ->
        sq.children |> List.forall (fun c ->
            match c with
            | Asn1AcnAst.Asn1Child a    -> a.Optionality.IsNone && typeHoldsNoDataLm lm a.Type
            | Asn1AcnAst.AcnChild _     -> true)
    | Asn1AcnAst.Choice ch ->
        match lm.lg.choiceSelectorHoldsOnlyAlternatives, ch.children with
        | true, [c]         -> typeHoldsNoDataLm lm c.Type
        | true, _
        | false, _          -> false
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _
    | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.SequenceOf _ -> false

/// Cycle 15w (Ada): an inline type (not directly under a type assignment) whose values hold no data has no Equal
/// function: its parent compares nothing for it (a SEQUENCE: a comment; a CHOICE alternative: ret := True).
let equalFunctionOmitted (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) : bool =
    lm.lg.equalOmitsDataLessComponent && t.typeAssignmentInfo.IsNone && typeHoldsNoDataLm lm t

/// Cycle 15w: NULL, also through a reference: master had no statement for it either (no comment needed where it is
/// not compared).
let isNullLike (t:Asn1AcnAst.Asn1Type) : bool =
    match t.ActualType.Kind with
    | Asn1AcnAst.NullType _ -> true
    | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
    | Asn1AcnAst.OctetString _ | Asn1AcnAst.BitString _ | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _
    | Asn1AcnAst.ObjectIdentifier _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.SequenceOf _ | Asn1AcnAst.Sequence _
    | Asn1AcnAst.Choice _ | Asn1AcnAst.ReferenceType _ -> false

/// Cycle 15w: the comment that replaces the comparison of a component / alternative / element whose type holds no data
/// (George's rule: a dropped call says why).
let dataLessNote (lm:LanguageMacros) (sName:string) =
    lm.lg.createSingleLineComment (sprintf " %s: not compared, its type holds no data (its Equal is TRUE for any two values)" sName)

/// Coverage step 14i (E2): a component whose language type holds one value (typeHoldsOneValue: Ada `range a .. a`, an
/// enumeration of one item) is not compared; a comment says why (an OPTIONAL one still compares its presence).
let isEqualBodySequenceChild (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros)  (o:Asn1AcnAst.Asn1Child) (newChild:Asn1Type) (v1:CodegenScope) (v2:CodegenScope)  =
    let c_name = lm.lg.getAsn1ChildBackendName0 o
    let callChildEqualFunc  = lm.equal.callChildEqualFunc
    let sOneValueComment = lm.lg.createSingleLineComment (sprintf " %s: not compared, its type holds one value" c_name)
    let sInnerStatement =
        let chp1 = {v1 with accessPath = lm.lg.getSeqChild v1.accessPath c_name newChild.isIA5String o.Optionality.IsSome}
        let chp2 = {v2 with accessPath = lm.lg.getSeqChild v2.accessPath c_name newChild.isIA5String o.Optionality.IsSome}
        match newChild.equalFunction.isEqualFuncName with
        | None  ->
            match newChild.equalFunction.isEqualBody with
            | EqualBodyExpression func  ->
                match func chp1 chp2 with
                | Some (exp, lvars)  -> Some (lm.equal.makeExpressionToStatement exp, lvars)
                | None      -> None
            | EqualBodyStatementList  func   -> func chp1 chp2
        | Some  fncName ->
            Some ((callChildEqualFunc (lm.lg.getPointerUnchecked chp1.accessPath FullAccess) (lm.lg.getPointerUnchecked chp2.accessPath FullAccess) fncName), [])
    let presenceCompare soInner =
        lm.equal.isEqual_Sequence_child (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath) o.Optionality.IsSome c_name soInner

    // cycle 15q S8 (C): a mandatory component whose type holds no data: its Equal returns TRUE for any two values; the
    // call stays, no check after it. Only when the statement is that call alone (`ret = X_Equal(...);`)
    let isOnlyCall (stmt:string) =
        Text.RegularExpressions.Regex.IsMatch (stmt.Trim(), @"^ret\s*=\s*[A-Za-z_]\w*\s*\([^;]*\)\s*;$")
    // cycle 15w (S8 / G2, Ada): a mandatory component whose type holds no data is not compared; a comment says why where
    // master called its Equal (not for NULL, which had no statement)
    let bDataLessOmitted = lm.lg.equalOmitsDataLessComponent && o.Optionality.IsNone && typeHoldsNoDataLm lm o.Type
    match bDataLessOmitted, isNullLike o.Type with
    | true, true  -> None
    | true, false -> Some (EqualChildDataLess (dataLessNote lm c_name))
    | false, (true | false) ->
    // cycle 15w (F4): an OPTIONAL inline component whose type holds no data has no Equal function (equalFunctionOmitted):
    // only its presence is compared, a comment says why its content is not
    match o.Optionality, equalFunctionOmitted lm o.Type && not (isNullLike o.Type) with
    | Some _, true -> Some (EqualChildCompares (presenceCompare None + "\n" + dataLessNote lm c_name, []))
    | Some _, false
    | None, (true | false) ->
    match lm.lg.equalSkipsCheckAfterDataLessCall && o.Optionality.IsNone && typeHoldsNoData o.Type, sInnerStatement with
    | true, Some (sInner, lvars) when isOnlyCall sInner ->
        let sNote = lm.lg.createSingleLineComment (sprintf " no check of ret: %s holds no data, its Equal returns TRUE " c_name)
        Some (EqualChildCannotFail (presenceCompare (Some sInner), sNote, lvars))
    | true, (Some _ | None)
    | false, (Some _ | None) ->
    match sInnerStatement, typeHoldsOneValue r lm o.Type, o.Optionality.IsSome with
    | None, _, true                             -> Some (EqualChildCompares (presenceCompare None, []))
    | None, _, false                            -> None
    | Some _, true, true                        -> Some (EqualChildCompares (presenceCompare None + "\n" + sOneValueComment, []))
    | Some (sInnerStatement, lvars), true, false -> Some (EqualChildOmitted (sOneValueComment, (presenceCompare (Some sInnerStatement), lvars)))
    | Some (sInnerStatement, lvars), false, _   -> Some (EqualChildCompares (presenceCompare (Some sInnerStatement), lvars))


let isEqualBodyChoiceChild  (choiceTypeDefName:string)  (lm:LanguageMacros) (o:Asn1AcnAst.ChChildInfo) (newChild:Asn1Type) (v1:CodegenScope) (v2:CodegenScope)  =
    let childName = lm.lg.getAsn1ChChildBackendName0 o
    let name1, name2 = lm.lg.getChoiceChildComparisonNames o (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) childName
    let p1,p2 =
        ({v1 with accessPath = lm.lg.getChChild v1.accessPath name1 newChild.isIA5String}),
        ({v2 with accessPath = lm.lg.getChChild v2.accessPath name2 newChild.isIA5String})

    let sInnerStatement, lvars =
        match newChild.equalFunction.isEqualFuncName with
        | None  ->
            // cycle 15w (F4): an inline alternative whose type holds no data has no Equal function: a comment says why
            let assignTrue () =
                match equalFunctionOmitted lm o.Type && not (isNullLike o.Type) with
                | true  -> dataLessNote lm childName + "\n" + lm.equal.AssignTrue ()
                | false -> lm.equal.AssignTrue ()
            match newChild.equalFunction.isEqualBody with
            | EqualBodyExpression func  ->
                match func p1 p2 with
                | Some (exp, lvars)     -> lm.equal.makeExpressionToStatement exp, lvars
                | None                  -> assignTrue (), []
            | EqualBodyStatementList  func   ->
                match func p1 p2 with
                | Some a    -> a
                | None      -> assignTrue (), []
        | Some fncName  ->
            let exp = callBaseTypeFunc lm (lm.lg.getPointer p1.accessPath) (lm.lg.getPointer p2.accessPath) fncName p1.accessPath.isOptional p2.accessPath.isOptional
            makeExpressionToStatement lm exp, []

    lm.equal.isEqual_Choice_Child choiceTypeDefName (lm.lg.presentWhenName0 None o) sInnerStatement (p1.accessPath.joined lm.lg) (p2.accessPath.joined lm.lg), lvars





let getFuncName (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros)  (typeDefinition:TypeDefinitionOrReference) =
    //getFuncNameGeneric r "_Equal" tasInfo inhInfo typeKind typeDefinition
    lm.lg.getFuncNameGeneric  typeDefinition "_Equal"

let createEqualFunction_any (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) isEqualBody  =
    let equalTypeAssignment      = lm.equal.equalTypeAssignment
    let equalTypeAssignment_def  = lm.equal.equalTypeAssignment_def
    let alwaysTrue               = lm.lg.TrueLiteral
    let p1 = lm.lg.getParamTypeSuffixForEquals t "1" CommonTypes.Codec.Encode
    let p2 = lm.lg.getParamTypeSuffixForEquals t "2" CommonTypes.Codec.Encode
    let funcName            = getFuncName r lm  typeDefinition
    let varName1 = p1.accessPath.rootId
    let varName2 = p2.accessPath.rootId
    let sStar = lm.lg.getStar p1.accessPath

    let  isEqualFunc, isEqualFuncDef  =
            match funcName  with
            | None              -> None, None
            | Some funcName     ->
                let isPrimitiveType =
                    match lm.lg.getTypeDefinition t.FT_TypeDefinition with
                    | FE_PrimitiveTypeDefinition _ -> true
                    | _ -> false
                let hasBaseType =
                    match typeDefinition with
                    | TypeDefinition td -> td.baseType.IsSome
                    | _ -> false
                let bInherit = isPrimitiveType || hasBaseType
                let content, lvars, bExp, bUnreferenced =
                    match isEqualBody with
                    | EqualBodyExpression       expFunc ->
                        match expFunc p1 p2 with
                        | Some (content, lvars) -> content, lvars, true, false
                        | None                  -> alwaysTrue, [], true, true
                    | EqualBodyStatementList    stmFunc ->
                        match stmFunc p1 p2 with
                        | Some (content, lvars) -> content, lvars, false, false
                        | None                  -> alwaysTrue, [], true, true
                let lvarsStr = lvars |> List.map(fun (lv:LocalVariable) -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct
                let isEqualFunc = equalTypeAssignment varName1 varName2 sStar funcName (lm.lg.getLongTypedefName typeDefinition) content lvarsStr bExp bUnreferenced bInherit
                let isEqualFuncDef = equalTypeAssignment_def varName1 varName2 sStar funcName (lm.lg.getLongTypedefName typeDefinition)
                Some  isEqualFunc, Some isEqualFuncDef

    {
        EqualFunction.isEqualFuncName  = funcName
        isEqualBody                    = isEqualBody
        isEqualFunc                    = isEqualFunc
        isEqualFuncDef                 = isEqualFuncDef
    }




/// Cycle 15w: createEqualFunction_any, except that an inline data-less type (equalFunctionOmitted) gets no function: its
/// parent compares nothing for it (isEqualFuncName = None, the body gives nothing).
/// soDroppedNote (cycle 15w, F4): Some note when the body compares nothing only because of the 15w rule (master compared
/// something): the emitted function (`return True;`) is preceded by the note.
let createEqualFunctionOrOmit (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (soDroppedNote:string option) isEqualBody =
    match equalFunctionOmitted lm t with
    | true  -> {EqualFunction.isEqualFuncName = None; isEqualBody = EqualBodyStatementList (fun _ _ -> None); isEqualFunc = None; isEqualFuncDef = None}
    | false ->
        let ret = createEqualFunction_any r lm t typeDefinition isEqualBody
        match soDroppedNote, ret.isEqualFunc with
        | Some sNote, Some sFunc -> {ret with isEqualFunc = Some (lm.lg.createSingleLineComment sNote + "\n" + sFunc)}
        | Some _, None
        | None, (Some _ | None)  -> ret

/// Cycle 15w (F4): the note of an Equal function whose body the 15w rule emptied (bodyBefore p1 p2 = Some: it compared
/// something before the rule, now nothing).
let droppedBodyNote (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (bDropped:bool) (bodyBefore:CodegenScope -> CodegenScope -> (string * LocalVariable list) option) =
    match bDropped with
    | false -> None
    | true  ->
        let p1 = lm.lg.getParamTypeSuffixForEquals t "1" CommonTypes.Codec.Encode
        let p2 = lm.lg.getParamTypeSuffixForEquals t "2" CommonTypes.Codec.Encode
        match bodyBefore p1 p2 with
        | Some _ -> Some " TRUE for any two values: the type holds no data (nothing to compare)"
        | None   -> None

let castRPp (lm:LanguageMacros) codec realClass pp =
    match codec with
    | CommonTypes.Encode ->
        match realClass with
        | Asn1AcnAst.ASN1SCC_REAL   -> pp
        | Asn1AcnAst.ASN1SCC_FP32   -> (lm.lg.castExpression pp (lm.typeDef.Declare_Real()))
        | Asn1AcnAst.ASN1SCC_FP64   -> pp
    | CommonTypes.Decode -> pp


let createIntegerEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) (typeDefinition:TypeDefinitionOrReference) =
    let isEqualBody         = EqualBodyExpression (isEqualBodyInteger lm )
    createEqualFunction_any r lm   t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createRealEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real) (typeDefinition:TypeDefinitionOrReference) =
    let isEqualBodyPrimitive (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope) =
        let castPp pp = lm.lg.castRealForEquality r.args.floatingPointSizeInBytes (o.getClass r.args) pp (lm.typeDef.Declare_Real()) (lm.typeDef.Declare_Real32())
        Some(lm.equal.isEqual_Real (castPp (lm.lg.getValue v1.accessPath)) (castPp (lm.lg.getValue v2.accessPath)), [])
    let isEqualBody = EqualBodyExpression (isEqualBodyPrimitive lm)
    createEqualFunction_any r lm t typeDefinition isEqualBody

let createBooleanEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Boolean) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody = EqualBodyExpression (isEqualBodyBoolean lm)
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createEnumeratedEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody         = EqualBodyExpression (isEqualBodyEnumerated lm)
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createObjectIdentifierEqualFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody         = EqualBodyExpression (isEqualBodyObjectIdentifier lm)
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createTimeTypeEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.TimeType) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody         = EqualBodyExpression (isEqualBodyTimeType o lm)
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)


let createStringEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) (typeDefinition:TypeDefinitionOrReference)  =
    // the bound is the C array's capacity (a subtype shares a wider typedef): every NUL-terminated value it holds
    // compares as with strcmp, and the compare never reads past the array (coverage cycle 15n)
    let isEqualBody = EqualBodyExpression (isEqualBodyString lm (typedefMaxSize r t))
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createNullTypeEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.NullType) (typeDefinition:TypeDefinitionOrReference) =
    let isEqualBody = EqualBodyExpression (fun  v1 v2 -> None)
    createEqualFunction_any r lm t typeDefinition isEqualBody //(stgPrintEqualPrimitive l) (stgMacroPrimDefFunc l)

let createOctetStringEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody = isEqualBodyOctetString lm ( o.minSize.uper) ( o.maxSize.uper)
    createEqualFunction_any r lm t typeDefinition (EqualBodyExpression isEqualBody)
    //createOctetOrBitStringEqualFunction r l lm  t typeDefinition isEqualBody (stgMacroCompDefFunc l)

let createBitStringEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) (typeDefinition:TypeDefinitionOrReference)  =
    let isEqualBody = isEqualBodyBitString lm ( o.minSize.uper) ( o.maxSize.uper)
    createEqualFunction_any r lm t typeDefinition (EqualBodyExpression isEqualBody)
    //createOctetOrBitStringEqualFunction r l lm t typeDefinition isEqualBody (stgMacroCompDefFunc l)



let createSequenceOfEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf) (typeDefinition:TypeDefinitionOrReference) (childType:Asn1Type) =
    let isEqualBodySequenceOf  (childType:Asn1Type) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf)  (lm:LanguageMacros) (v1:CodegenScope) (v2:CodegenScope)  =
        let getInnerStatement i =
            let childAccesPath (p:CodegenScope) =  {p with accessPath = lm.lg.getArrayItem p.accessPath i childType.isIA5String} //v + childAccess + l.ArrName + (l.ArrayAccess i) //"[" + i + "]"
            match childType.equalFunction.isEqualFuncName with
            | None  ->
                match childType.equalFunction.isEqualBody with
                | EqualBodyExpression func  ->
                    match func (childAccesPath v1) (childAccesPath v2) with
                    | Some (exp, lvars)  -> Some (lm.equal.makeExpressionToStatement exp, lvars)
                    | None      -> None
                | EqualBodyStatementList  func   -> func (childAccesPath v1) (childAccesPath v2)
            | Some fncName  ->
                let p1 = childAccesPath v1
                let p2 = childAccesPath v2
                let exp = callBaseTypeFunc lm (lm.lg.getPointer p1.accessPath) (lm.lg.getPointer p2.accessPath) fncName p1.accessPath.isOptional p2.accessPath.isOptional
                Some(makeExpressionToStatement lm exp, [])

        let i = sprintf "i%d" (v1.accessPath.SequenceOfLevel + 1)
        let lv = SequenceOfIndex (v1.accessPath.SequenceOfLevel + 1, None)
        match getInnerStatement i with
        | None when o.minSize.uper = o.maxSize.uper        -> None
        | None                                   ->
            Some (lm.equal.isEqual_SequenceOf_var_size (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath) i None, [])
        | Some (innerStatement, lvars)           ->
            match (o.minSize.uper = o.maxSize.uper) with
            | true  -> Some (lm.equal.isEqual_SequenceOf_fix_size (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath) i  ( o.minSize.uper) innerStatement, lv::lvars)
            | false -> Some (lm.equal.isEqual_SequenceOf_var_size (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath) i  (Some innerStatement), lv::lvars)


    let isEqualBody         = isEqualBodySequenceOf childType t o lm
    // cycle 15w (F4, Ada): a fixed-size SEQUENCE OF whose inline element type holds no data compares nothing
    // (`return True`, a note says why; a variable-size one compares the lengths and says it in the template)
    let soDroppedNote =
        match equalFunctionOmitted lm o.child && not (isNullLike o.child), o.minSize.uper = o.maxSize.uper with
        | true, true   -> Some " TRUE for any two values: the elements hold no data (nothing to compare)"
        | true, false
        | false, (true | false) -> None
    createEqualFunctionOrOmit r lm t typeDefinition soDroppedNote (EqualBodyStatementList isEqualBody)
    //createCompositeEqualFunction r l lm  t typeDefinition isEqualBody (stgMacroCompDefFunc l)

let createSequenceEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Sequence) (typeDefinition:TypeDefinitionOrReference) (children:SeqChildInfo list)  =
    let isEqualBodySequence  (lm:LanguageMacros) (children:SeqChildInfo list) (v1:CodegenScope) (v2:CodegenScope)  =
        // A comment (EqualChildOmitted) writes no ret: what follows it is not guarded by an `if ret`, and parts that
        // are only comments are not put inside one (an Ada `if` needs a statement).
        let rec printChildren (children:EqualChildPart list) : (string * LocalVariable list * bool) option =
            match children with
            | []     -> None
            | x::xs  ->
                let rest = printChildren xs
                match x, rest with
                | EqualChildCompares (content, lvars), None                         -> Some (content, lvars, true)
                | EqualChildCompares (content, lvars), Some (cont, lv, true)        -> Some (lm.equal.JoinItems content (Some cont), lvars@lv, true)
                | EqualChildCompares (content, lvars), Some (cont, lv, false)       -> Some (content + "\n" + cont, lvars@lv, true)
                | EqualChildOmitted (sComment, _), None                             -> Some (sComment, [], false)
                | EqualChildOmitted (sComment, _), Some (cont, lv, bCompares)       -> Some (sComment + "\n" + cont, lv, bCompares)
                // cycle 15q S8: writes ret (TRUE), so the part before guards it; nothing guards what follows
                | EqualChildCannotFail (content, _, lvars), None                    -> Some (content, lvars, true)
                | EqualChildCannotFail (content, sNote, lvars), Some (cont, lv, _)  -> Some (content + "\n" + sNote + "\n" + cont, lvars@lv, true)
                // cycle 15w: a comment, like EqualChildOmitted
                | EqualChildDataLess sComment, None                                 -> Some (sComment, [], false)
                | EqualChildDataLess sComment, Some (cont, lv, bCompares)           -> Some (sComment + "\n" + cont, lv, bCompares)

        let childrenConent =
            children |>
            List.choose(fun c -> match c with Asn1Child x -> Some x | AcnChild _ -> None) |>
            List.choose(fun c -> c.isEqualBodyStats  v1 v2 )
        // When every component is omitted, the first one is compared anyway: the function keeps a body that references
        // both values, and no `if ret` follows it.
        let comparesSomething = childrenConent |> List.exists (fun p -> match p with EqualChildCompares _ | EqualChildCannotFail _ -> true | EqualChildOmitted _ | EqualChildDataLess _ -> false)
        // (cycle 15w: the first one-value component, data-less ones are never compared)
        let firstOmitted = childrenConent |> List.tryFindIndex (fun p -> match p with EqualChildOmitted _ -> true | EqualChildCompares _ | EqualChildCannotFail _ | EqualChildDataLess _ -> false)
        let childrenConent =
            match comparesSomething, firstOmitted with
            | false, Some k ->
                childrenConent |> List.mapi (fun j p ->
                    match j = k, p with
                    | true, EqualChildOmitted (_, compare) -> EqualChildCompares compare
                    | false, EqualChildOmitted _
                    | (true | false), (EqualChildCompares _ | EqualChildCannotFail _ | EqualChildDataLess _) -> p)
            | false, None
            | true, _                                       -> childrenConent
        match printChildren childrenConent with
        | Some (content, lvars, _)  -> Some (content, lvars)
        | None                      -> None
    let isEqualBody0        = isEqualBodySequence lm children
    // cycle 15w (Ada): a SEQUENCE that holds no data: return True (type assignment) / no function (inline)
    let bDataLess = lm.lg.equalOmitsDataLessComponent && typeHoldsNoDataLm lm t
    let isEqualBody =
        match bDataLess with
        | true  -> (fun (_:CodegenScope) (_:CodegenScope) -> None)
        | false -> isEqualBody0
    createEqualFunctionOrOmit r lm t typeDefinition (droppedBodyNote lm t bDataLess isEqualBody0) (EqualBodyStatementList isEqualBody)
    //createCompositeEqualFunction r l lm  t typeDefinition isEqualBody (stgMacroCompDefFunc l)

let createChoiceEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Choice) (typeDefinition:TypeDefinitionOrReference) (children:ChChildInfo list)  =
    let isEqualBodyChoice  (typeDefinition:TypeDefinitionOrReference) (lm:LanguageMacros) (children:ChChildInfo list) (v1:CodegenScope) (v2:CodegenScope)  =
        let childrenConent,lvars =
            children |>
            List.map(fun c -> c.isEqualBodyStats v1 v2)  |>
            List.unzip
        let lvars = lvars |> List.collect id
        // Coverage step 14i (E2): when the selector can only name an alternative (Ada: an enumeration of the
        // alternatives) and there is one alternative, the kinds of two values are always equal and are not compared.
        // Only when that alternative compares something: else the case would not reference the second value.
        let comparesValues (c:ChChildInfo) =
            match c.chType.equalFunction.isEqualFuncName, c.chType.equalFunction.isEqualBody with
            | Some _, _                         -> true
            | None, EqualBodyExpression f       -> (f v1 v2).IsSome
            | None, EqualBodyStatementList f    -> (f v1 v2).IsSome
        let bOneAlternative =
            match lm.lg.choiceSelectorHoldsOnlyAlternatives, children with
            | true, [c] -> comparesValues c
            | true, _
            | false, _  -> false
        Some(lm.equal.isEqual_Choice (v1.accessPath.joined lm.lg) (v2.accessPath.joined lm.lg) (lm.lg.getAccess v1.accessPath) childrenConent bOneAlternative, lvars)
    let isEqualBody0        = isEqualBodyChoice typeDefinition lm children
    // cycle 15w (G2, Ada): one alternative that holds no data: the kinds are equal and the alternative compares nothing
    let bDataLess = lm.lg.equalOmitsDataLessComponent && typeHoldsNoDataLm lm t
    let isEqualBody =
        match bDataLess with
        | true  -> (fun (_:CodegenScope) (_:CodegenScope) -> None)
        | false -> isEqualBody0
    createEqualFunctionOrOmit r lm t typeDefinition (droppedBodyNote lm t bDataLess isEqualBody0) (EqualBodyStatementList isEqualBody)
    //createCompositeEqualFunction r l lm  t typeDefinition isEqualBody (stgMacroCompDefFunc l)

/// Cycle i379 (Issue 252): the type assignment whose _Equal function the equality of a reference calls. It mirrors the
/// match of createReferenceTypeEqualFunction: a composite base calls `<typedef>_Equal`, the typedef being the one the
/// reference's definition names (referenceCallTypedef; it can be an alias's, `Outer ::= Alias ('010203'H)` calls
/// Alias_Equal while the ReferenceType names the chain's root Base), so the callee is that typedef's owner
/// (typedefOwnerTas); an alias base (itself a reference) reuses the base's body, i.e. calls what the base calls; a
/// primitive base compares inline and calls nothing. -icdPdus emits only what State.functionCalls reaches, so the edge
/// is keyed by this function (before, an alias recorded none and a typedef-sharing site recorded the chain's root).
let rec equalCalleeTas (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (tModName:string) (o:Asn1AcnAst.ReferenceType) (defOrRef:TypeDefinitionOrReference) (baseType:Asn1Type) : TypeAssignmentInfo option =
    match baseType.Kind with
    | ReferenceType rb -> equalCalleeTas r lm baseType.id.ModName rb.baseInfo rb.definitionOrRef rb.resolvedType
    | Integer _ | Real _ | Boolean _ | Enumerated _ | NullType _ | IA5String _ -> None
    | OctetString _ | BitString _ | ObjectIdentifier _ | TimeType _ | SequenceOf _ | Sequence _ | Choice _ ->
        let programUnit, typedefName = referenceCallTypedef defOrRef tModName
        match typedefOwnerTas r lm programUnit typedefName with
        | Some tas -> Some tas
        | None     -> Some {TypeAssignmentInfo.modName = o.modName.Value; tasName = o.tasName.Value}

let createReferenceTypeEqualFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType)  (defOrRef:TypeDefinitionOrReference) (baseType:Asn1Type) (us:State) =
    //let isEqualFuncName     = getEqualFuncName r l lm t.id
    let isEqualFuncName            = getFuncName r lm  defOrRef
    let typeDefinitionName = lm.lg.getLongTypedefName defOrRef


    let moduleName, typeDefinitionName0 = referenceCallTypedef defOrRef t.id.ModName


    let baseTypeDefName = typeDefinitionName0//ToC2(r.args.TypePrefix + o.tasName.Value)


    let baseEqName =
        match lm.lg.hasModules with
        | false     -> baseTypeDefName + "_Equal"
        | true   ->
            match t.id.ModName = o.modName.Value with
            | true  -> baseTypeDefName + "_Equal"
            | false -> lm.lg.constructCrossModuleFuncPrefix moduleName + baseTypeDefName + "_Equal"


    // cycle i379: one edge for both branches below, to the function the body calls (equalCalleeTas)
    let us =
        match t.id.topLevelTas, equalCalleeTas r lm t.id.ModName o defOrRef baseType with
        | Some tasInfo, Some calleeTas ->
            addFunctionCallToState us {Caller.typeId = tasInfo; funcType=EqualFunctionType} {Callee.typeId = calleeTas; funcType=EqualFunctionType}
        | None, _ | _, None -> us
    match baseType.Kind with
    | Integer _
    | Real _
    | Boolean _
    | Enumerated _
    | NullType _
    | IA5String _
    | ReferenceType _ ->
        let bs = baseType.equalFunction
        createEqualFunction_any r lm t defOrRef bs.isEqualBody, us
    | OctetString _
    | BitString  _
    | ObjectIdentifier _
    | TimeType _
    | SequenceOf _
    | Sequence _
    | Choice _ ->
        let isEqualBody (p1:CodegenScope) (p2:CodegenScope) =
            let exp = callBaseTypeFunc lm (lm.lg.getPointer p1.accessPath) (lm.lg.getPointer p2.accessPath) baseEqName p1.accessPath.isOptional p2.accessPath.isOptional
            Some(makeExpressionToStatement lm exp, [])

        let val1 = lm.lg.getParamTypeSuffixForEquals t "1" CommonTypes.Codec.Encode
        let val2 = lm.lg.getParamTypeSuffixForEquals t "2" CommonTypes.Codec.Encode

        let stgMacroDefFunc = lm.equal.PrintEqualDefinitionComposite
        let ns = us

        let isEqualFunc, isEqualFuncDef =
            match isEqualFuncName with
            | None  -> None, None
            | Some funcName ->
                match isEqualBody val1 val2 with
                | Some (funcBody,lvars) ->
                    let lvars = lvars |> List.map(fun (lv:LocalVariable) -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct
                    Some (lm.equal.PrintEqualComposite funcName typeDefinitionName funcBody lvars), Some (stgMacroDefFunc funcName typeDefinitionName)
                | None -> None, None
        {
            EqualFunction.isEqualFuncName  = isEqualFuncName
            isEqualBody                    = EqualBodyStatementList (isEqualBody )
            isEqualFunc                    = isEqualFunc
            isEqualFuncDef                 = isEqualFuncDef
        }, ns


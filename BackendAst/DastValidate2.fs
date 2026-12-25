module DastValidate2

open System
open System.Numerics
open System.Globalization
open System.IO

open FsUtils
open CommonTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open Asn1Fold
open DAst
open Language
open DAstUtilFunctions



/// Cycle 15p: where a validator puts the checks of a type's own constraints relative to the checks of its components. One
/// source for the generated validators (the three constructors below build their statement list with orderedChecks) and
/// for the 11c tests appended by DastTestCaseCreation, which must know whether an enclosing type's own check sees a
/// changed node before the node's own check does.
type OwnChecksOrder =
    | OwnChecksBeforeComponents     // own constraints, then the selected alternative / the elements
    | OwnChecksAfterComponents      // the components, then the own WITH COMPONENTS
type CheckedCompound =
    | SequenceChecks
    | ChoiceChecks
    | SequenceOfChecks
let ownChecksOrder (k:CheckedCompound) : OwnChecksOrder =
    match k with
    | SequenceChecks    -> OwnChecksAfterComponents
    | ChoiceChecks      -> OwnChecksBeforeComponents
    | SequenceOfChecks  -> OwnChecksBeforeComponents
let orderedChecks (k:CheckedCompound) (own:'a list) (components:'a list) : 'a list =
    match ownChecksOrder k with
    | OwnChecksBeforeComponents -> own @ components
    | OwnChecksAfterComponents  -> components @ own

let printGenericConAsAsn1  valToStrFunc    (c:Asn1AcnAst.GenericConstraint<'v>)  =
    Asn1Fold.foldGenericConstraint
        (fun _ e1 e2 b s      -> stg_asn1.Print_UnionConstraint e1 e2, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_IntersectionConstraint e1 e2, s)
        (fun _ e s            -> stg_asn1.Print_AllExceptConstraint e, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_ExceptConstraint e1 e2, s)
        (fun _ e s            -> stg_asn1.Print_RootConstraint e, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_RootConstraint2 e1 e2, s)
        (fun _ v  s           -> stg_asn1.Print_SingleValueConstraint (valToStrFunc v) ,s)
        c
        0 |> fst

let printRangeConAsAsn1 valToStrFunc   (c:Asn1AcnAst.RangeTypeConstraint<'v1,'v1>)  =
    Asn1Fold.foldRangeTypeConstraint
        (fun _ e1 e2 b s      -> stg_asn1.Print_UnionConstraint e1 e2, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_IntersectionConstraint e1 e2, s)
        (fun _ e s            -> stg_asn1.Print_AllExceptConstraint e, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_ExceptConstraint e1 e2, s)
        (fun _ e s            -> stg_asn1.Print_RootConstraint e, s)
        (fun _ e1 e2 s        -> stg_asn1.Print_RootConstraint2 e1 e2, s)
        (fun _ v  s           -> stg_asn1.Print_SingleValueConstraint (valToStrFunc v) ,s)
        (fun _ v1 v2  minIsIn maxIsIn s   ->
            stg_asn1.Print_RangeConstraint (valToStrFunc v1) (valToStrFunc v2) minIsIn maxIsIn, s)
        (fun _ v1 minIsIn s   -> stg_asn1.Print_RangeConstraint_val_MAX (valToStrFunc v1) minIsIn, s)
        (fun _ v2 maxIsIn s   -> stg_asn1.Print_RangeConstraint_MIN_val (valToStrFunc v2) maxIsIn, s)
        c
        0 |> fst


let ValidationBlockAsStringExpr = function
    | VCBTrue        -> "true"
    | VCBFalse       -> "false"
    | VCBExpression sExp -> sExp
    | VCBStatement (sStat,_) -> sStat


/// Cycle i174 round 2 (ILangGeneric.unionRestartsStatementOperand): the second operand of a union runs only after the
/// first one failed, so the result holds FALSE there, while a validation statement starts from a valid result (a loop
/// runs while it holds, an OPTIONAL / CHOICE child check that does not apply leaves it). The operand is preceded by a
/// reset to TRUE, except when its first line assigns the result anyway (the reset would be a dead store: gnatprove flow
/// "unused assignment" in Ada).
let unionStatementOperand (lm:LanguageMacros) (sStat:string) =
    match lm.lg.unionRestartsStatementOperand with
    | false -> sStat
    | true  ->
        let noSpace (s:string) = s.Replace(" ", "").Replace("\t", "")
        let assignPrefix = noSpace ((lm.isvalid.ExpressionToStatement "\u0001").Split('\u0001').[0])
        let firstLine = noSpace ((sStat.TrimStart().Split('\n').[0]))
        match firstLine.StartsWith assignPrefix with
        | true  -> sStat
        | false -> lm.isvalid.ExpressionToStatement lm.lg.TrueLiteral + "\n" + sStat

let ValidationCodeBlock_OR (lm:LanguageMacros) vp1 vp2 =
    let expressionOrStatement  =  lm.isvalid.ExpressionOrStatement
    let statementOrExpression  = lm.isvalid.StatementOrExpression
    let statementOrStatement  = lm.isvalid.StatementOrStatement
    let expOr = lm.isvalid.ExpOr
    match vp1, vp2 with
    | VCBTrue,   _                                       -> VCBTrue
    | _,VCBTrue                                          -> VCBTrue
    | VCBFalse, _                                        -> vp2
    | _, VCBFalse                                        -> vp1
    | VCBExpression sExp1, VCBExpression sExp2    -> VCBExpression (expOr sExp1 sExp2)
    | VCBExpression sExp1, VCBStatement (sStat2, lv2)    -> VCBStatement(expressionOrStatement sExp1 (unionStatementOperand lm sStat2), lv2)
    | VCBStatement (sStat1, lv1), VCBExpression sExp2    -> VCBStatement(statementOrExpression sStat1 sExp2, lv1)
    | VCBStatement (sStat1, lv1), VCBStatement (sStat2,lv2)    -> VCBStatement(statementOrStatement sStat1 (unionStatementOperand lm sStat2), lv1@lv2)

let ValidationCodeBlock_AND  (lm:LanguageMacros) vp1 vp2 =
    let expressionAndStatement  = lm.isvalid.ExpressionAndStatement
    let statementAndExpression  = lm.isvalid.StatementAndExpression
    let statementAndStatement  = lm.isvalid.StatementAndStatement
    match vp1, vp2 with
    | VCBTrue,   _                                       -> vp2
    | _,VCBTrue                                          -> vp1
    | VCBFalse, _                                        -> VCBFalse
    | _, VCBFalse                                        -> VCBFalse
    | VCBExpression sExp1, VCBExpression sExp2    -> VCBExpression (lm.isvalid.ExpAnd sExp1 sExp2)
    | VCBExpression sExp1, VCBStatement (sStat2,lv2)    -> VCBStatement(expressionAndStatement sExp1 sStat2, lv2)
    | VCBStatement (sStat1, lv1), VCBExpression sExp2    -> VCBStatement(statementAndExpression sStat1 sExp2, lv1)
    | VCBStatement (sStat1, lv1), VCBStatement (sStat2,lv2)    -> VCBStatement(statementAndStatement sStat1 sStat2, lv1@lv2)

let ValidationCodeBlock_Multiple_And  (lm:LanguageMacros) (vpList:ValidationCodeBlock list)  =
    let makeExpressionToStatement0  = lm.isvalid.makeExpressionToStatement0
    let expAndMulti = lm.isvalid.ExpAndMulti
    match vpList |> Seq.exists((=) VCBFalse) with
    | true  -> VCBFalse
    | false ->
        let vpList = vpList |> List.filter (fun z -> match z with VCBExpression _ -> true | VCBStatement _ -> true | _ -> false )
        let soJoinedStatement, lv =
            let children, lv =
                vpList |>
                List.map(fun z -> match z with VCBExpression s -> makeExpressionToStatement0 s, [] | VCBStatement s -> s | _ -> "invalid", []) |>
                List.unzip
            DAstUtilFunctions.nestItems_ret lm children, lv
        match soJoinedStatement with
        | Some s    -> VCBStatement (s, lv |> List.collect id)
        | None      -> VCBTrue

let ValidationCodeBlock_Not (lm:LanguageMacros) vp =
    let statementNot  = lm.isvalid.StatementNot
    let expNot        = lm.isvalid.ExpNot

    match vp with
    | VCBTrue        -> VCBFalse
    | VCBFalse       -> VCBTrue
    | VCBExpression sExp -> VCBExpression (expNot sExp)
    | VCBStatement (sStat, lv) -> VCBStatement ((statementNot sStat), lv)


let convertVCBToStatementAndAssignedErrCode (lm:LanguageMacros) vp  sErrCode =
    let convertVCBExpressionToStatementAndUpdateErrCode     = lm.isvalid.convertVCBExpressionToStatementAndUpdateErrCode
    let convertVCBStatementToStatementAndUpdateErrCode      = lm.isvalid.convertVCBStatementToStatementAndUpdateErrCode
    let convertVCBTRUEToStatementAndUpdateErrCode           = lm.isvalid.convertVCBTRUEToStatementAndUpdateErrCode
    let convertVCBFalseToStatementAndUpdateErrCode          = lm.isvalid.convertVCBFalseToStatementAndUpdateErrCode
    match vp with
    | VCBTrue        -> ValidationStatementTrue (convertVCBTRUEToStatementAndUpdateErrCode (), [])
    | VCBFalse       -> ValidationStatementFalse (convertVCBFalseToStatementAndUpdateErrCode sErrCode, [])
    | VCBExpression sExp -> ValidationStatement (convertVCBExpressionToStatementAndUpdateErrCode sExp sErrCode, [])
    | VCBStatement (sStat,lv) -> ValidationStatement (convertVCBStatementToStatementAndUpdateErrCode sStat sErrCode, lv)


let ValidationCodeBlock_Except  (lm:LanguageMacros) vp1 vp2 =
    // vp1 and (not vp2)
    let expressionExceptStatement     = lm.isvalid.ExpressionExceptStatement
    let statementExceptExpression   = lm.isvalid.StatementExceptExpression
    let statementExceptStatement      = lm.isvalid.StatementExceptStatement
    let expAnd                      = lm.isvalid.ExpAnd
    let expNot                      = lm.isvalid.ExpNot
    match vp1, vp2 with
    | _, VCBTrue                                         -> VCBFalse
    | VCBTrue, _                                         -> ValidationCodeBlock_Not lm vp2
    | VCBFalse, _                                        -> VCBFalse
    | _, VCBFalse                                        -> vp1
    | VCBExpression sExp1, VCBExpression sExp2    -> VCBExpression (expAnd sExp1 (expNot sExp2))
    | VCBExpression sExp1, VCBStatement (sStat2, lv2)    -> VCBStatement(expressionExceptStatement sExp1 sStat2, lv2)
    | VCBStatement (sStat1, lv1), VCBExpression sExp2    -> VCBStatement(statementExceptExpression sStat1 sExp2, lv1)
    | VCBStatement (sStat1, lv1), VCBStatement (sStat2, lv2)    -> VCBStatement(statementExceptStatement sStat1 sStat2, lv1@lv2)


let Lte (lm:LanguageMacros) eqIsInc  e1 e2 =
    match eqIsInc with
    | true   -> lm.isvalid.ExpLte e1 e2
    | false  -> lm.isvalid.ExpLt  e1 e2


let con_or  l _ (e1 : CodegenScope -> ValidationCodeBlock) (e2 : CodegenScope -> ValidationCodeBlock) b s =  (fun p -> ValidationCodeBlock_OR l (e1 p) (e2 p)), s
let con_and lm _ (e1 : CodegenScope -> ValidationCodeBlock) (e2 : CodegenScope -> ValidationCodeBlock) s =  (fun p -> ValidationCodeBlock_AND lm (e1 p) (e2 p)), s
let con_not lm _ (e : CodegenScope -> ValidationCodeBlock)  s =  (fun p -> ValidationCodeBlock_Not lm (e p)), s
let con_except lm _ (e1 : CodegenScope -> ValidationCodeBlock) (e2 : CodegenScope -> ValidationCodeBlock) s =  (fun p -> ValidationCodeBlock_Except lm (e1 p) (e2 p)), s
let con_root _ e s = e,s
let con_root2 lm _ (e1 : CodegenScope -> ValidationCodeBlock) (e2 : CodegenScope -> ValidationCodeBlock)  s =  (fun p -> ValidationCodeBlock_OR lm (e1 p) (e2 p)), s

(*  e.g. INTEGER (v1..MAX)  ==>          v1 <= p.p   *)
let con_rangeConstraint_val_MAX  (lm:LanguageMacros) minint maxint v1 eqIsInc valToStrFunc pToStrFunc =
    match v1 < minint with
    | true                              -> fun (p:CodegenScope) -> VCBTrue  (* e.g. for unsigned integer (-40 .. MAX) *)
    | false when v1 = minint && eqIsInc -> fun (p:CodegenScope) -> VCBTrue
    | false                             -> fun (p:CodegenScope) -> (VCBExpression (Lte lm eqIsInc (valToStrFunc v1) (pToStrFunc lm p (*p.arg.getValue l*) )))


(* e.g INTEGER (MIN .. v1) --> p.p <= v1 *)
let con_rangeConstraint_MIN_val  (lm:LanguageMacros) minint maxint v1 eqIsInc valToStrFunc pToStrFunc =
    match v1 > maxint with
    | true                              -> fun (p:CodegenScope) -> VCBTrue  (* e.g. for unsigned integer (MIN .. value_larger_than_maxint) *)
    | false when v1 = maxint && eqIsInc -> fun (p:CodegenScope) -> VCBTrue
    | false                             -> fun (p:CodegenScope) -> (VCBExpression (Lte lm eqIsInc (pToStrFunc lm p) (valToStrFunc v1)))


let foldGenericCon  (lm:LanguageMacros) valToStrFunc  (c:GenericConstraint<'v>)  st =
    foldGenericConstraint (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ v  s           -> (fun p -> VCBExpression (lm.isvalid.ExpEqual (lm.lg.getValue  p.accessPath) (valToStrFunc v))) ,s)
        c
        st


/// The SIZE range nothing is known about (every size a value can have).
let fullSizeRange : UInt32 * UInt32 = (UInt32.MinValue, UInt32.MaxValue)

/// sizeBounds (lo, hi): the sizes the value being checked can have when this check runs (fullSizeRange: any). A bound
/// of the constraint at or outside them is TRUE there and is not compared (con_rangeConstraint_val_MAX / _MIN_val); a
/// narrower range than fullSizeRange is passed only for a reference site's own constraints, checked after the
/// referenced type's validator succeeded (coverage cycle g100-2, createReferenceTypeFunction).
let foldSizeRangeTypeConstraint (r:Asn1AcnAst.AstRoot)   (lm:LanguageMacros)  getSizeFunc  (sizeBounds:UInt32 * UInt32) (c:PosIntTypeConstraint) st =
    let valToStrFunc (v:UInt32) = v.ToString()
    let minSize, maxSize = sizeBounds
    foldRangeTypeConstraint (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ v  (s:State)         -> (fun p -> VCBExpression (lm.isvalid.ExpEqual (getSizeFunc lm p) (valToStrFunc  v))) ,s)
        (fun _ v1 v2  minIsIn maxIsIn s   ->
            let exp1 = con_rangeConstraint_val_MAX  lm minSize maxSize v1 minIsIn valToStrFunc getSizeFunc
            let exp2 = con_rangeConstraint_MIN_val  lm minSize maxSize v2 maxIsIn valToStrFunc getSizeFunc
            con_and lm s exp1 exp2 s)
        (fun asn1 v1 minIsIn s   -> con_rangeConstraint_val_MAX  lm minSize maxSize v1 minIsIn valToStrFunc getSizeFunc, s)
        (fun asn1 v2 maxIsIn s   -> con_rangeConstraint_MIN_val  lm minSize maxSize v2 maxIsIn valToStrFunc getSizeFunc, s)
        c
        st


let foldSizableConstraint (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) hasCount compareSingValueFunc  getSizeFunc  (sizeBounds:UInt32 * UInt32) (c:SizableTypeConstraint<'v>) st =
    foldSizableTypeConstraint2 (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ v  s           -> (fun p -> compareSingValueFunc p v) ,s)
        (fun _ intCon s       ->
            match hasCount with
            | true  -> foldSizeRangeTypeConstraint r lm getSizeFunc sizeBounds intCon s
            | false -> (fun p -> VCBTrue), s)
        c
        st

/// maxChars: the most characters a value of the type can hold (its SIZE maximum). Cycle i174 round 4: a single value
/// longer than that is never equal (no comparison: Ada would take a slice past the typedef's array, a compile error).
/// sizeBounds: see foldSizeRangeTypeConstraint (the bounded length Asn1Scc_StrLen(str, maxChars) the check compares).
let ia5StringConstraint2ValidationCodeBlock  (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (typeId:ReferenceToType) (maxChars:BigInteger) (sizeBounds:UInt32 * UInt32) (c:IA5StringConstraint) (us0:State) =
    let print_AlphabetCheckFunc = lm.isvalid.Print_AlphabetCheckFunc
    let stringContainsChar    (v:String)  =
        let newStr =
            if v.Length>1 then
                lm.lg.quoteStringLiteral (lm.lg.escapeStringLiteral v)
            elif v.Length = 1 then
                let c = v.ToCharArray()[0]
                if   c = CommonTypes.CharCR  then lm.vars.PrintCR ()
                elif c = CommonTypes.CharLF  then lm.vars.PrintLF ()
                elif c = CommonTypes.CharHT  then lm.vars.PrintHT ()
                elif c = CommonTypes.CharNul then lm.vars.PrintStringValueNull ()
                else lm.lg.quoteStringLiteral (lm.lg.escapeStringLiteral v)
            else
                lm.lg.quoteStringLiteral (lm.lg.escapeStringLiteral v)
        lm.isvalid.stringContainsChar newStr

    let foldRangeCharCon (lm:LanguageMacros)   (c:CharTypeConstraint)  st =
        let valToStrFunc1 (v:char) = lm.lg.charToNumericValueExpression (lm.lg.charLiteral v)
        foldRangeTypeConstraint   (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
            (fun _ (v:string)  s  -> (fun p -> VCBExpression (stringContainsChar v (p.accessPath.joined lm.lg))) ,s)
            (fun _ v1 v2  minIsIn maxIsIn s   ->
                (fun p -> VCBExpression(lm.isvalid.ExpAnd (Lte lm minIsIn (valToStrFunc1 v1) (lm.lg.getValue p.accessPath)) (Lte lm maxIsIn (lm.lg.getValue p.accessPath) (valToStrFunc1 v2)))), s)
            (fun _ v1 minIsIn s   -> (fun p -> VCBExpression( Lte lm minIsIn (valToStrFunc1 v1) (lm.lg.getValue p.accessPath))), s)
            (fun _ v2 maxIsIn s   -> (fun p -> VCBExpression(Lte lm maxIsIn (lm.lg.getValue p.accessPath) (valToStrFunc1 v2))), s)
            c
            st

    let typeName = ToC ((typeId.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm"))
    foldStringTypeConstraint2 (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ v  s         ->
            match BigInteger v.Length > maxChars with
            | true  -> (fun p -> VCBFalse), s
            | false -> (fun p -> VCBExpression (lm.isvalid.ExpStringEqual (p.accessPath.joined lm.lg) (lm.lg.quoteStringLiteral (lm.lg.escapeStringLiteral v)) (BigInteger v.Length)))  ,s)
        (fun _ intCon s     ->
            match lm.lg.validatorStringLengthOnce with
            | false -> foldSizeRangeTypeConstraint r lm (fun l p -> lm.isvalid.StrLen (p.accessPath.joined lm.lg) maxChars) sizeBounds intCon s
            | true  ->
                // coverage cycle 15n: the bounds compare one local, assigned the bounded length before the check
                // (the name cannot come from ASN.1: no "__" in an ASN.1 identifier)
                let sLenVar = "str__len"
                let lenLocal = GenericLocalVariable {GenericLocalVariable.name = sLenVar; varType = "size_t"; arrSize = None; isStatic = false; initExp = None}
                let check, s = foldSizeRangeTypeConstraint r lm (fun _ _ -> sLenVar) sizeBounds intCon s
                let withLength (p:CodegenScope) (sStatement:string) = lm.isvalid.StatementWithStringLength sLenVar (p.accessPath.joined lm.lg) maxChars sStatement
                (fun p ->
                    match check p with
                    | VCBTrue                 -> VCBTrue
                    | VCBFalse                -> VCBFalse
                    | VCBExpression sExp      -> VCBStatement (withLength p (lm.isvalid.makeExpressionToStatement0 sExp), [lenLocal])
                    | VCBStatement (sSt, lv)  -> VCBStatement (withLength p sSt, lenLocal :: lv)), s)
        (fun _ alphcon (s:State)      ->
            let alphaBody p =
                let alphaFunc = foldRangeCharCon lm  alphcon 0 |> fst
                match alphaFunc p with
                | VCBExpression x   -> x
                | VCBStatement (x,_)    -> x
                | VCBTrue           -> "TRUE"
                | VCBFalse          -> "FALSE"

            // The next free index of the name in its name space (C: one for all modules; Ada ignores the case). The call below
            // stands for this check only as long as no other check gets the same index: whoever builds checks passes the state
            // on. A state may be dropped only when the same checks are built again from the same earlier state (the comparison
            // with every bound in createReferenceTypeFunction, the outcome pass of DAstConstruction.mapTas); otherwise the
            // validator calls the function of another check (q/issues.md Issues 169, 516), which compiles.
            let nameKey = (match lm.lg.hasModules with true -> typeId.ModName | false -> ""), typeName.ToUpperInvariant()
            let alphaIndex = s.alphaIndexes.TryFind nameKey |> Option.defaultValue 0
            let alphaFuncName = lm.isvalid.alphaFuncNameWithIndex typeName alphaIndex
            let funcBody p = print_AlphabetCheckFunc alphaFuncName [alphaBody p] maxChars
            let alphaFunc = {AlphaFunc.funcName = alphaFuncName; funcBody = funcBody }

            let newState = {s with alphaIndexes = s.alphaIndexes.Add (nameKey, alphaIndex + 1); alphaFuncs = alphaFunc::s.alphaFuncs}
            let retFnc p = VCBExpression (lm.isvalid.callAlphaFuncWithIndex typeName (p.accessPath.joined lm.lg) alphaIndex)
            retFnc, newState)
        c
        us0

let integerConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (intClass:Asn1AcnAst.IntegerClass)  (c:IntegerTypeConstraint) st =
    let valToStrFunc  (i:BigInteger) = lm.lg.intValueToString i intClass
    let p2StrFunc l (p:CodegenScope) = l.lg.getValue p.accessPath
    foldRangeTypeConstraint (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ v  s         -> (fun p -> VCBExpression (lm.isvalid.ExpEqual (lm.lg.getValue p.accessPath) (valToStrFunc  v))) ,s)
        (fun asn1 v1 v2  minIsIn maxIsIn s   ->
            match v1 = v2 && minIsIn && maxIsIn with
            | true  ->
                // a range of one value (field (0..0)): an equality. With the lower bound dropped as the
                // type's minimum, "x <= 0" on an Ada subtype 0..1 is a -gnatwc error ("can never be less than")
                (fun p -> VCBExpression (lm.isvalid.ExpEqual (lm.lg.getValue p.accessPath) (valToStrFunc v1))), s
            | false ->
                let exp1 = con_rangeConstraint_val_MAX  lm intClass.Min intClass.Max v1 minIsIn valToStrFunc p2StrFunc
                let exp2 = con_rangeConstraint_MIN_val  lm intClass.Min intClass.Max v2 maxIsIn valToStrFunc p2StrFunc
                con_and  lm asn1 exp1 exp2 s)
        (fun _ v1 minIsIn s   -> con_rangeConstraint_val_MAX  lm intClass.Min intClass.Max v1 minIsIn valToStrFunc p2StrFunc, s)
        (fun _ v2 maxIsIn s   -> con_rangeConstraint_MIN_val  lm intClass.Min intClass.Max v2 maxIsIn valToStrFunc p2StrFunc, s)
        c
        st


let realConstraint2ValidationCodeBlock  (l:LanguageMacros) (acnEncodingClass : RealEncodingClass) (c:RealTypeConstraint) (st:State) =
    let valToStrFunc (v:double) = 
        let d2str (v:double) = v.ToString(FsUtils.doubleParseString, NumberFormatInfo.InvariantInfo)
        let d2str_b (v:double) = v.ToString("G17", NumberFormatInfo.InvariantInfo)
        let f2str (v:float32) = v.ToString("G9", NumberFormatInfo.InvariantInfo)
        match acnEncodingClass with
        | Real_IEEE754_32_big_endian
        | Real_IEEE754_32_little_endian -> 
            match FsUtils.nearestFloat32 v with
            | None -> ()
            | Some (nearestLow, nearestHi) ->
                match st.constructionPass with
                | EmittingPass ->
                    printfn "Warning: The constant %A cannot be precisely represented in IEEE754-1985-32 encoding.\n The closest representable values are %A and %A" (d2str_b v) (f2str nearestLow) (f2str nearestHi)
                | ValidatorOutcomePass ->
                    // cycle 15a2: the emitting construction of the same type assignment prints it
                    ()
        | _ -> ()

        d2str v
    foldRangeTypeConstraint  (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ v  s         -> (fun p -> VCBExpression(l.isvalid.ExpEqual (l.lg.getValue p.accessPath) (valToStrFunc  v))) ,s)
        (fun _ v1 v2  minIsIn maxIsIn s   ->
            (fun p -> VCBExpression (l.isvalid.ExpAnd (Lte l minIsIn (valToStrFunc v1) (l.lg.getValue p.accessPath)) (Lte l maxIsIn (l.lg.getValue p.accessPath) (valToStrFunc v2)))), s)
        (fun _ v1 minIsIn s   -> (fun p -> VCBExpression(Lte l minIsIn (valToStrFunc v1) (l.lg.getValue p.accessPath))), s)
        (fun _ v2 maxIsIn s   -> (fun p -> VCBExpression(Lte l maxIsIn (l.lg.getValue p.accessPath) (valToStrFunc v2))), s)
        c
        st


/// Issue 235: a single value through ExpBoolEqual (Ada writes TRUE as the value itself: GNAT -gnatwr rejects
/// "= true"; the other backends print what ExpEqual printed)
let booleanConstraint2ValidationCodeBlock  (lm:LanguageMacros) (c:BoolConstraint) st =
    foldGenericConstraint (con_or lm) (con_and lm) (con_not lm) (con_except lm) con_root (con_root2 lm)
        (fun _ (v:bool) s     -> (fun (p:CodegenScope) -> VCBExpression (lm.isvalid.ExpBoolEqual (lm.lg.getValue p.accessPath) v)) ,s)
        c
        st


let objIdConstraint2ValidationCodeBlock  (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (c:ObjectIdConstraint) st =
    let objId_equal = l.isvalid.objId_equal

    let printObjectIdentifierValue = l.vars.PrintObjectIdentifierValueAsCompoundLiteral

    foldGenericConstraint (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ (a,b)  s           ->
            let v =  Asn1DefinedObjectIdentifierValue(a,b)
            (fun (p:CodegenScope) ->
                let oidValues = v.Values |> List.map fst
                let oidValues =
                    if l.lg.padByteArraysToMaxSize then
                        let maxLen = int r.args.objectIdentifierMaxLength
                        oidValues @ (List.init (maxLen - oidValues.Length) (fun _ -> 0I))
                    else oidValues
                let lit = printObjectIdentifierValue oidValues (BigInteger v.Values.Length)
                VCBExpression (objId_equal (l.lg.getPointer p.accessPath) lit)) ,s)
        c
        st

let timeConstraint2ValidationCodeBlock (l:LanguageMacros) (td) (c:TimeConstraint) st =
    let print_Asn1LocalTime                  = l.vars.PrintTimeValueAsCompoundLiteral_Asn1LocalTime
    let print_Asn1UtcTime                    = l.vars.PrintTimeValueAsCompoundLiteral_Asn1UtcTime
    let print_Asn1LocalTimeWithTimeZone      = l.vars.PrintTimeValueAsCompoundLiteral_Asn1LocalTimeWithTimeZone
    let print_Asn1Date                       = l.vars.PrintTimeValueAsCompoundLiteral_Asn1Date
    let print_Asn1Date_LocalTime             = l.vars.PrintTimeValueAsCompoundLiteral_Asn1Date_LocalTime
    let print_Asn1Date_UtcTime               = l.vars.PrintTimeValueAsCompoundLiteral_Asn1Date_UtcTime
    let print_Asn1Date_LocalTimeWithTimeZone = l.vars.PrintTimeValueAsCompoundLiteral_Asn1Date_LocalTimeWithTimeZone

    let printValueAsLiteral  (iv:Asn1DateTimeValue) =
        match iv with
        |Asn1LocalTimeValue                  tv        -> print_Asn1LocalTime td tv
        |Asn1UtcTimeValue                    tv        -> print_Asn1UtcTime td tv
        |Asn1LocalTimeWithTimeZoneValue      (tv,tz)   -> print_Asn1LocalTimeWithTimeZone td tv tz
        |Asn1DateValue                       dt        -> print_Asn1Date td dt
        |Asn1Date_LocalTimeValue             (dt,tv)   -> print_Asn1Date_LocalTime td dt tv
        |Asn1Date_UtcTimeValue               (dt,tv)   -> print_Asn1Date_UtcTime  td dt tv
        |Asn1Date_LocalTimeWithTimeZoneValue (dt,tv,tz)-> print_Asn1Date_LocalTimeWithTimeZone td dt tv tz

    foldGenericConstraint (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ v  s           ->
            (fun (p:CodegenScope) ->
                let lit = printValueAsLiteral v
                VCBExpression (l.isvalid.ExpEqual (p.accessPath.joined l.lg) lit)) ,s)
        c
        st


let enumeratedConstraint2ValidationCodeBlock  (l:LanguageMacros) (typeId:ReferenceToType) (o:Asn1AcnAst.Enumerated) (typeDefinition:TypeDefinitionOrReference) (c:EnumConstraint) st =
    let printNamedItem  (v:string) =
        let itm = o.items |> Seq.find (fun x -> x.Name.Value = v)
        let ret = l.lg.getNamedItemBackendName (Some typeDefinition ) (o.itemsUnitIn (ToC typeId.ModName)) itm
        ret
    foldGenericCon l  printNamedItem c st

/// typedefFixed: the layout of the typedef (Asn1AcnAstUtilFunctions.typedefIsFixedSize), not the type's size class: a
/// fixed-size subtype of a variable-size type (Octs4 ::= Octs (SIZE(4))) shares the typedef with the length field,
/// whose value must be checked against the fixed size (q/issues.md Issue 46).
let octetStringConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (typeId:ReferenceToType) (o:Asn1AcnAst.OctetString) (typedefFixed:bool) (equalFunc:EqualFunction) (sizeBounds:UInt32 * UInt32) (c:OctetStringConstraint) st =
    let getSizeFunc (lm:LanguageMacros) p =
        if typedefFixed then
            l.isvalid.StrLen (p.accessPath.joined l.lg) o.maxSize.uper
        else
            l.lg.Length (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)
    let compareSingleValueFunc (p:CodegenScope) (v:Asn1AcnAst.OctetStringValue, (id,loc))  =
        let octet_var_string_equal = l.isvalid.octet_var_string_equal
        let octet_fix_string_equal = l.isvalid.octet_fix_string_equal
        let printOctetArrayAsCompoundLiteral = l.vars.PrintOctetArrayAsCompoundLiteral
        let octArrLiteral = printOctetArrayAsCompoundLiteral  (v |> List.map (fun b -> b.Value))
        match typedefFixed with
        | true   -> VCBExpression (octet_fix_string_equal (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) o.minSize.uper (v.Length.AsBigInt) octArrLiteral)
        | false  -> VCBExpression (octet_var_string_equal (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)  (v.Length.AsBigInt) octArrLiteral)
    let hasCount = (not typedefFixed) || l.lg.FixedSizeSizableHasCount
    let fnc, ns = foldSizableConstraint r l hasCount compareSingleValueFunc getSizeFunc sizeBounds c st
    fnc, ns

/// typedefFixed: see octetStringConstraint2ValidationCodeBlock.
let bitStringConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) (typeId:ReferenceToType) (o:Asn1AcnAst.BitString) (typedefFixed:bool) (equalFunc:EqualFunction) (sizeBounds:UInt32 * UInt32) (c:BitStringConstraint) st =
    let getSizeFunc (l:LanguageMacros) p = l.lg.Length (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)
    let compareSingleValueFunc (p:CodegenScope) (v:Asn1AcnAst.BitStringValue, (id,loc))  =
        let bit_var_string_equal = l.isvalid.bit_var_string_equal
        let bit_fix_string_equal = l.isvalid.bit_fix_string_equal
        let printOctetArrayAsCompoundLiteral = l.vars.PrintOctetArrayAsCompoundLiteral
        let bytes = bitStringValueToByteArray (StringLoc.ByValue v.Value)
        let octArrLiteral = printOctetArrayAsCompoundLiteral  bytes
        let bitArrLiteral = variables_a.PrintBitArrayAsCompoundLiteral  (v.Value.ToCharArray() |> Seq.map(fun c -> if c = '0' then 0uy else 1uy))
        match typedefFixed with
        | true   -> VCBExpression (bit_fix_string_equal (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) o.minSize.uper (v.Value.Length.AsBigInt) octArrLiteral bitArrLiteral)
        | false  -> VCBExpression (bit_var_string_equal (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)  (v.Value.Length.AsBigInt) octArrLiteral bitArrLiteral)
    let fnc, ns = foldSizableConstraint r l (not typedefFixed) compareSingleValueFunc getSizeFunc sizeBounds c st
    fnc, ns


/// The presence test of an ALWAYS PRESENT / ABSENT child of a SEQUENCE (WITH COMPONENTS); for PRESENT also a fact of the
/// validator's Post (cycle b4a, sequenceConstraintFacts)
let private seqChildPresenceExp (l:LanguageMacros) (p:CodegenScope) (ch:Asn1Child) (bPresent:bool) =
    let flag =
        match bPresent, l.lg.usesBooleanPresenceBits with
        | true,  true  -> l.lg.TrueLiteral
        | true,  false -> "1"
        | false, true  -> l.lg.FalseLiteral
        | false, false -> "0"
    l.isvalid.Sequence_optional_child_always_present_or_absent_expr (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) (l.lg.getAsn1ChildBackendName ch) flag

/// Cycle b4a: drops the facts that state nothing (an OPTIONAL child, a CHOICE or a SEQUENCE OF without facts below)
let rec pruneFacts (fs:ValidatorFact list) : ValidatorFact list =
    fs |> List.choose (fun f ->
        match f with
        | VfExp _ -> Some f
        | VfOptional o ->
            match pruneFacts o.childFacts with
            | []  -> None
            | cfs -> Some (VfOptional {o with childFacts = cfs})
        | VfCase c ->
            let alts = c.alternatives |> List.map (fun (w, x) -> w, pruneFacts x)
            match alts |> List.forall (fun (_, x) -> x.IsEmpty) with
            | true  -> None
            | false -> Some (VfCase {c with alternatives = alts})
        | VfForAll a ->
            match pruneFacts a.elementFacts with
            | []  -> None
            | efs -> Some (VfForAll {a with elementFacts = efs}))

/// Cycle b4a: the facts as one boolean expression (Ada), one fact per line; None when there is none
let rec renderFacts (lm:LanguageMacros) (fs:ValidatorFact list) : string option =
    let one (f:ValidatorFact) =
        match f with
        | VfExp s      -> s
        | VfOptional o -> lm.isvalid.ValidatorFactOptional o.p o.sAcc o.sChName (renderFactsOrTrue lm o.childFacts)
        | VfCase c     ->
            let alts = c.alternatives |> List.map (fun (w, x) -> lm.isvalid.ValidatorFactCaseAlt w (renderFactsOrTrue lm x))
            lm.isvalid.ValidatorFactCase c.p c.sAcc alts
        | VfForAll a   -> lm.isvalid.ValidatorFactForAll a.p a.sAcc a.sIdx a.bIsFixedSize a.nFixedSize (renderFactsOrTrue lm a.elementFacts)
    match pruneFacts fs with
    | [] -> None
    | pfs -> Some (lm.isvalid.ValidatorFactsAnd (pfs |> List.map one))
and private renderFactsOrTrue (lm:LanguageMacros) (fs:ValidatorFact list) =
    match renderFacts lm fs with
    | Some s -> s
    | None   -> lm.lg.TrueLiteral

/// Cycle b4a (round 3): the one allocator of the index of a quantified fact (`for all <idx> in ...`, in a validator's
/// Post and in the invariant of the loop that carries it) at a SEQUENCE OF nesting level. The index is the only name the
/// contracts introduce, and inside the quantified expression it hides every outer entity of the same name (Ada is case
/// insensitive); the expression names other packages unqualified (`J1.N_IsConstraintValid(val.Data(<idx>))`, the call
/// text of the check). So the index is `j<level>`, else `j<level>_<k>`, the first that is no module (package) name, no
/// type or value assignment name (raw or with the type prefix) and none of the fixed names of a validator (val, ret,
/// result, bs, adaasn1rtl, standard). Distinct levels give distinct indexes. (Round 2 qualified the calls as
/// `Standard.<pkg>.<fn>` instead, which a declaration named `Standard` hides: Fable r2 F1.)
let private quantifierTakenNames = System.Runtime.CompilerServices.ConditionalWeakTable<Asn1AcnAst.AstRoot, Set<string>>()
let quantifierIndex (r:Asn1AcnAst.AstRoot) (level:int) : string =
    let taken = quantifierTakenNames.GetValue(r, fun r ->
        let names =
            r.Modules |> List.collect (fun m ->
                m.Name.Value ::
                (m.TypeAssignments |> List.collect (fun ta -> [ta.Name.Value; r.args.TypePrefix + ta.Name.Value])) @
                (m.ValueAssignments |> List.map (fun va -> va.Name.Value)))
        (names |> List.map (fun n -> (ToC n).ToLowerInvariant())) @ ["val"; "ret"; "result"; "bs"; "adaasn1rtl"; "standard"] |> Set.ofList)
    Seq.initInfinite (fun k -> match k with 0 -> sprintf "j%d" level | _ -> sprintf "j%d_%d" level k)
    |> Seq.find (fun c -> not (taken.Contains (c.ToLowerInvariant())))

/// Cycle b4a: the facts the checks of a constraint establish at p, built along the same structure as the checks
/// (anyConstraint2ValidationCodeBlock and the WITH COMPONENT(S) arms) and with the same helpers: the presence flag of a
/// child marked PRESENT (seqChildPresenceExp, the check's own expression; Fable F1: the encoder of an ALWAYS PRESENT
/// child does not look at the flag), the facts of a child's own constraint at the child (under its presence flag when
/// it is OPTIONAL: sequence_OptionalChild wraps that check), and those of an element constraint for every element (the
/// bounds of StatementForLoop). Only conjuncts give facts (WITH COMPONENT(S), intersection, before an extension marker);
/// nothing under a union, a negation or an exception, whose checks do not establish them. Each fact comes from a check
/// that is always emitted (a presence test) or from a nested fact, so a fact never outlives its check.
let rec constraintFacts (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1Type) (ac:Asn1AcnAst.AnyConstraint) (p:CodegenScope) : ValidatorFact list =
    match t.ActualType.Kind, ac with
    | Sequence o, Asn1AcnAst.SeqConstraint c            -> sequenceConstraintFacts r l o.Asn1Children [c] p
    | SequenceOf o, Asn1AcnAst.SequenceOfConstraint c   -> sequenceOfElementFacts r l o.baseInfo o.childType [c] p
    | Choice o, Asn1AcnAst.ChoiceConstraint c           -> choiceConstraintFacts r l o.children o.definitionOrRef [c] p
    | _                                                 -> []

and sequenceConstraintFacts (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (children:Asn1Child list) (cons:SeqConstraint list) (p:CodegenScope) : ValidatorFact list =
    let rec one (c:SeqConstraint) =
        match c with
        | SeqOrChWithComponentsConstraint (_, ncs) ->
            ncs |> List.collect (fun nc ->
                let ch = children |> Seq.find(fun x -> x.Name.Value = nc.Name.Value)
                let presence =
                    match nc.Mark with
                    | Asn1Ast.MarkPresent   -> [VfExp (seqChildPresenceExp l p ch true)]
                    | Asn1Ast.NoMark
                    | Asn1Ast.MarkOptional
                    | Asn1Ast.MarkAbsent    -> []
                let nested =
                    match nc.Constraint with
                    | None    -> []
                    | Some ac ->
                        let c_name = l.lg.getAsn1ChildBackendName ch
                        let child_arg = l.lg.getSeqChild p.accessPath c_name ch.Type.isIA5String ch.Optionality.IsSome
                        match constraintFacts r l ch.Type ac {p with accessPath = child_arg}, ch.Optionality with
                        | [], _       -> []
                        | fs, None    -> fs
                        | fs, Some _  -> [VfOptional {ValidatorFactOptional.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; sChName = c_name; childFacts = fs}]
                presence @ nested)
        | SeqOrChIntersectionConstraint (_, c1, c2) -> one c1 @ one c2
        | SeqOrChRootConstraint (_, c1)             -> one c1
        | SeqOrChUnionConstraint _
        | SeqOrChAllExceptConstraint _
        | SeqOrChExceptConstraint _
        | SeqOrChRootConstraint2 _
        | SeqOrChSingleValueConstraint _            -> []
    cons |> List.collect one

/// Cycle b4b (Codex r1 P2-1): the facts of the WITH COMPONENTS of a CHOICE (choiceConstraint2ValidationCodeBlock): an
/// alternative's own constraint is checked under its selection (choice_OptionalChild), so its facts hold in that arm of a
/// case over the selector (every other arm: no fact; a CHOICE with a nested `ca (WITH COMPONENTS {..., x PRESENT})` gives
/// `(case val.kind is when ca_PRESENT => val.ca.Exist.x = 1, when cb_PRESENT => True)`). Conjuncts only, as for a
/// SEQUENCE; a PRESENT / ABSENT mark of an alternative gives no fact (no encoder relies on it).
and choiceConstraintFacts (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (children:ChChildInfo list) (defOrRef:TypeDefinitionOrReference) (cons:ChoiceConstraint list) (p:CodegenScope) : ValidatorFact list =
    let rec one (c:ChoiceConstraint) : (string * ValidatorFact list) list =
        match c with
        | SeqOrChWithComponentsConstraint (_, ncs) ->
            ncs |> List.choose (fun nc ->
                let ch = children |> Seq.find(fun x -> x.Name.Value = nc.Name.Value)
                match nc.Constraint with
                | None    -> None
                | Some ac ->
                    let child_arg = l.lg.getChChild p.accessPath (l.lg.getAsn1ChChildBackendName ch) ch.chType.isIA5String
                    match constraintFacts r l ch.chType ac {p with accessPath = child_arg} with
                    | []  -> None
                    | fs  -> Some (l.lg.presentWhenName (Some defOrRef) ch, fs))
        | SeqOrChIntersectionConstraint (_, c1, c2) -> one c1 @ one c2
        | SeqOrChRootConstraint (_, c1)             -> one c1
        | SeqOrChUnionConstraint _
        | SeqOrChAllExceptConstraint _
        | SeqOrChExceptConstraint _
        | SeqOrChRootConstraint2 _
        | SeqOrChSingleValueConstraint _            -> []
    match cons |> List.collect one with
    | []    -> []
    | found ->
        // one arm per alternative (an Ada case expression covers every value of the selector)
        let alts =
            children |> List.map (fun ch ->
                let w = l.lg.presentWhenName (Some defOrRef) ch
                w, (found |> List.filter (fun (w2, _) -> w2 = w) |> List.collect snd))
        [VfCase {ValidatorFactCase.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; alternatives = alts}]

and sequenceOfElementFacts (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (o:Asn1AcnAst.SequenceOf) (child:Asn1Type) (cons:SequenceOfConstraint list) (p:CodegenScope) : ValidatorFact list =
    let rec one (c:SequenceOfConstraint) =
        match c with
        | SeqOfSeqWithComponentConstraint (_, ac, _) ->
            let j = quantifierIndex r (p.accessPath.SequenceOfLevel + 1)
            match constraintFacts r l child ac {p with accessPath = l.lg.getArrayItem p.accessPath j child.isIA5String} with
            | []  -> []
            | efs -> [VfForAll {ValidatorFactForAll.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; bIsFixedSize = o.isFixedSize; nFixedSize = o.minSize.uper; sIdx = j; elementFacts = efs}]
        | SeqOfSizeIntersectionConstraint (_, c1, c2) -> one c1 @ one c2
        | SeqOfSizeRootConstraint (_, c1)             -> one c1
        | SeqOfSizeConstraint _
        | SeqOfSizeUnionConstraint _
        | SeqOfSizeAllExceptConstraint _
        | SeqOfSizeExceptConstraint _
        | SeqOfSizeRootConstraint2 _
        | SeqOfSizeSingleValueConstraint _            -> []
    cons |> List.collect one

let rec anyConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) (erLoc:SrcLoc) (t:Asn1Type) (ac:AnyConstraint) st =
    match t.ActualType.Kind, ac with
    | Integer o, IntegerTypeConstraint c        -> integerConstraint2ValidationCodeBlock r l (o.baseInfo.intClass) c st
    | Real o, RealTypeConstraint   c            -> realConstraint2ValidationCodeBlock l o.baseInfo.acnEncodingClass c st
    | IA5String  o, IA5StringConstraint c       -> ia5StringConstraint2ValidationCodeBlock r l t.id o.baseInfo.maxSize.uper fullSizeRange c st
    | OctetString o, OctetStringConstraint c    -> octetStringConstraint2ValidationCodeBlock r l  t.id o.baseInfo (typedefIsFixedSize r t.ActualType.toAsn1AcnAst) o.equalFunction fullSizeRange c st
    | BitString o, BitStringConstraint c        -> bitStringConstraint2ValidationCodeBlock r l  t.id o.baseInfo (typedefIsFixedSize r t.ActualType.toAsn1AcnAst) o.equalFunction fullSizeRange c st
    | NullType o, NullConstraint                -> (fun p -> VCBTrue), st
    | Boolean o, BoolConstraint c               -> booleanConstraint2ValidationCodeBlock l c st
    | Enumerated o, EnumConstraint c            ->
        let fnc, ns = enumeratedConstraint2ValidationCodeBlock  l t.id o.baseInfo o.definitionOrRef c st
        (fun p -> fnc {p with accessPath = l.lg.adjustEnumAccessForValidation p.accessPath}), ns
    | ObjectIdentifier o, ObjectIdConstraint c  -> objIdConstraint2ValidationCodeBlock r l c st
    | TimeType o, TimeConstraint c              -> timeConstraint2ValidationCodeBlock l (l.lg.typeDef o.baseInfo.typeDef) c st
    | Sequence o, SeqConstraint c               ->
        let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.SeqValue) = VCBTrue //currently single value constraints are ignored.
        sequenceConstraint2ValidationCodeBlock r l t.id o.Asn1Children valToStrFunc  c st
    | SequenceOf o, SequenceOfConstraint c      -> sequenceOfConstraint2ValidationCodeBlock r l t.id o.baseInfo (typedefIsFixedSize r t.ActualType.toAsn1AcnAst) o.childType o.equalFunction fullSizeRange c st
    | Choice o, ChoiceConstraint c              ->
        let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.ChValue) = VCBTrue //currently single value constraints are ignored.
        choiceConstraint2ValidationCodeBlock r l t.id o.children valToStrFunc o.definitionOrRef c st
    | _                                         -> raise(SemanticError(erLoc, "Invalid combination of type/constraint type"))

and sequenceConstraint2ValidationCodeBlock (r: Asn1AcnAst.AstRoot) (l: LanguageMacros) (typeId: ReferenceToType) (children: Asn1Child list) valToStrFunc (c: SeqConstraint) st =
    let sequence_OptionalChild              = l.isvalid.Sequence_OptionalChild
    let expressionToStatement                 = l.isvalid.ExpressionToStatement

    let handleNamedConstraint curState (nc:NamedConstraint) =
        let ch = children |> Seq.find(fun x -> x.Name.Value = nc.Name.Value)

        let childCheck, ns =
            match nc.Constraint with
            | None       -> (fun p -> VCBTrue), curState
            | Some ac    ->
                let fnc, ns = anyConstraint2ValidationCodeBlock r l nc.Name.Location ch.Type ac curState
                (fun p ->
                    let child_arg = l.lg.getSeqChild p.accessPath (l.lg.getAsn1ChildBackendName ch) ch.Type.isIA5String ch.Optionality.IsSome
                    let chp = {p with accessPath = child_arg}
                    fnc chp), ns

        let childCheck =
            match ch.Optionality with
            | None      -> childCheck
            | Some _    ->
                let newChildCheckFnc (p:CodegenScope) =
                    match childCheck p with
                    | VCBExpression  exp -> VCBStatement (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) (l.lg.getAsn1ChildBackendName ch) (expressionToStatement exp), [])
                    | VCBStatement   (stat, lv1)-> VCBStatement (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) (l.lg.getAsn1ChildBackendName ch) stat, lv1)
                    | VCBTrue            -> VCBTrue
                    | VCBFalse           -> VCBStatement (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) (l.lg.getAsn1ChildBackendName ch) (expressionToStatement "FALSE"), [])

                newChildCheckFnc

        let presentAbsent =
            match nc.Mark with
            | Asn1Ast.NoMark        -> []
            | Asn1Ast.MarkOptional  -> []
            | Asn1Ast.MarkAbsent    ->
                let isExp = (fun (p:CodegenScope) -> VCBExpression (seqChildPresenceExp l p ch false))
                [isExp]
            | Asn1Ast.MarkPresent    ->
                let isExp = (fun (p:CodegenScope) -> VCBExpression (seqChildPresenceExp l p ch true))
                [isExp]

        presentAbsent@[childCheck], ns

    foldSeqConstraint (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ v  s           ->   (fun p -> valToStrFunc p v) ,s)
        (fun _ ncs  s         ->
            let withComponentItems, ns =  ncs |> Asn1Fold.foldMap handleNamedConstraint s
            let withComponentItems = withComponentItems |> List.collect id
            let fnc p =
                ValidationCodeBlock_Multiple_And l (withComponentItems |> List.map (fun fnc -> fnc p))
            fnc, ns)
        c
        st



and choiceConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (typeId:ReferenceToType) (children:ChChildInfo list) valToStrFunc (defOrRef:TypeDefinitionOrReference)     (c:ChoiceConstraint)  st =
    let choice_OptionalChild              = l.isvalid.Choice_OptionalChild
    let expressionToStatement               = l.isvalid.ExpressionToStatement
    let choice_child_always_present_Exp   = l.isvalid.Choice_child_always_present_Exp
    let choice_child_always_absent_Exp    = l.isvalid.Choice_child_always_absent_Exp
    let sChoiceTypeName = defOrRef.longTypedefName2 (Some l.lg) l.lg.hasModules typeId.ModName


    let handleNamedConstraint curState (nc:NamedConstraint) =
        let ch = children |> Seq.find(fun x -> x.Name.Value = nc.Name.Value)
        let presentWhenName = l.lg.presentWhenName (Some defOrRef) ch
        let childCheck, ns =
            match nc.Constraint with
            | None       -> (fun p -> VCBTrue), curState
            | Some ac    ->
                let fnc, ns = anyConstraint2ValidationCodeBlock r l nc.Name.Location ch.chType ac curState
                (fun p ->
                    let child_arg = l.lg.getChChild p.accessPath (l.lg.getAsn1ChChildBackendName ch) ch.chType.isIA5String
                    let chp = {p with accessPath = child_arg}
                    fnc chp), ns

        let childCheck =
            let sChildLocalName = l.lg.getAsn1ChChildBackendName ch
            let newChildCheckFnc (p:CodegenScope) =
                match childCheck p with
                | VCBExpression  exp -> VCBStatement (choice_OptionalChild (p.accessPath.joined l.lg) sChildLocalName (l.lg.getAccess p.accessPath) presentWhenName (expressionToStatement exp) sChoiceTypeName, [])
                | VCBStatement   (stat, lv1)-> VCBStatement (choice_OptionalChild (p.accessPath.joined l.lg) sChildLocalName (l.lg.getAccess p.accessPath) presentWhenName stat sChoiceTypeName, lv1)
                | VCBTrue            -> VCBTrue
                | VCBFalse           -> VCBStatement (choice_OptionalChild (p.accessPath.joined l.lg) sChildLocalName (l.lg.getAccess p.accessPath) (presentWhenName) (expressionToStatement "FALSE") sChoiceTypeName, [])

            newChildCheckFnc

        let presentAbsent =
            match nc.Mark with
            | Asn1Ast.NoMark        -> []
            | Asn1Ast.MarkOptional  -> []
            | Asn1Ast.MarkAbsent    ->
                let isExp = (fun (p:CodegenScope) -> VCBExpression (choice_child_always_absent_Exp (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) presentWhenName sChoiceTypeName ))
                [isExp]
            | Asn1Ast.MarkPresent    ->
                let isExp = (fun (p:CodegenScope) -> VCBExpression (choice_child_always_present_Exp (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) presentWhenName sChoiceTypeName ))
                [isExp]

        presentAbsent@[childCheck], ns


    foldChoiceConstraint (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ v  s           ->   (fun p -> valToStrFunc p v) ,s)
        (fun _ ncs  s         ->
            let withComponentItems, ns =  ncs |> Asn1Fold.foldMap handleNamedConstraint s
            let withComponentItems = withComponentItems |> List.collect id
            let fnc p =
                ValidationCodeBlock_Multiple_And l (withComponentItems |> List.map (fun fnc -> fnc p))
            fnc, ns)
        c
        st

/// typedefFixed: see octetStringConstraint2ValidationCodeBlock.
and sequenceOfConstraint2ValidationCodeBlock (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (typeId:ReferenceToType) (o:Asn1AcnAst.SequenceOf) (typedefFixed:bool) (child:Asn1Type) (equalFunc:EqualFunction) (sizeBounds:UInt32 * UInt32) (c:SequenceOfConstraint) st =

    let expressionToStatement              = l.isvalid.ExpressionToStatement
    let statementForLoop                 = l.isvalid.StatementForLoop

    let getSizeFunc (l:LanguageMacros) p = l.lg.Length (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)
    let compareSingleValueFunc (p:CodegenScope) (v:Asn1AcnAst.SeqOfValue)  =
        VCBTrue
    foldSequenceOfTypeConstraint2 (con_or l) (con_and l) (con_not l) (con_except l) con_root (con_root2 l)
        (fun _ v  s           -> (fun p -> compareSingleValueFunc p v) ,s)
        (fun _ intCon s       ->
            match typedefFixed with
            | false  -> foldSizeRangeTypeConstraint r l getSizeFunc sizeBounds intCon s
            | true  -> (fun p -> VCBTrue), s)
        (fun _ c loc s ->
            let fnc, ns = anyConstraint2ValidationCodeBlock r l loc child c s
            (fun (p:CodegenScope) ->
                let ii = p.accessPath.SequenceOfLevel + 1
                let i = sprintf "i%d" ii
                let lv = SequenceOfIndex (ii, None)
                let ch_arg = l.lg.getArrayItem p.accessPath i child.isIA5String
                let childCheck p = fnc ({p with accessPath = ch_arg})
                // cycle b4a (round 2): the facts of the element constraint at element j<level> (the Post states them
                // for every element: sequenceOfElementFacts), carried by the loop for the elements already checked
                let sIdx = quantifierIndex r ii
                let soElemFacts =
                    match l.lg.validatorPostconditions with
                    | true  -> renderFacts l (constraintFacts r l child c {p with accessPath = l.lg.getArrayItem p.accessPath sIdx child.isIA5String})
                    | false -> None
                let loop st = statementForLoop (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) i o.isFixedSize o.minSize.uper st sIdx soElemFacts
                let ret =
                    match childCheck p with
                    | VCBExpression  exp -> VCBStatement (loop (expressionToStatement exp), [lv])
                    | VCBStatement   (stat, lv2)-> VCBStatement (loop stat, lv::lv2)
                    | VCBTrue            -> VCBTrue
                    | VCBFalse           -> VCBStatement (loop (expressionToStatement "FALSE"), [lv])
                ret), ns)
        c
        st



let rec private seqOfHasSizeConstraint (c:SequenceOfConstraint) : bool =
    match c with
    | SeqOfSizeConstraint _                             -> true
    | SeqOfSizeUnionConstraint (_, c1, c2, _)
    | SeqOfSizeIntersectionConstraint (_, c1, c2)
    | SeqOfSizeExceptConstraint (_, c1, c2)
    | SeqOfSizeRootConstraint2 (_, c1, c2)              -> seqOfHasSizeConstraint c1 || seqOfHasSizeConstraint c2
    | SeqOfSizeAllExceptConstraint (_, c1)
    | SeqOfSizeRootConstraint (_, c1)                   -> seqOfHasSizeConstraint c1
    | SeqOfSizeSingleValueConstraint _
    | SeqOfSeqWithComponentConstraint _                 -> false

/// Cycle b4a (round 2, Codex P2-3): `Length = N` at a reference site whose merged type has the fixed size N that its
/// encoder loops to, while the typedef keeps a Length (not typedefFixed), when the site checks a SIZE of its own (else
/// sequenceOfConstraint2ValidationCodeBlock emits no size check here; `Two (WITH COMPONENT ...)` gets it from Two's Post).
/// Tied to the encoder's constant, not to the syntax of the constraint (`SIZE(1..2 ^ 2..3)`, `SIZE(1<..2)`): the site
/// check and the referenced type's (or its Length subtype's) range together hold only N.
let siteSizeFacts (l:LanguageMacros) (typedefFixed:bool) (merged:Asn1AcnAst.SequenceOf) (cons:SequenceOfConstraint list) (p:CodegenScope) : ValidatorFact list =
    match typedefFixed, merged.isFixedSize && (cons |> List.exists seqOfHasSizeConstraint) with
    | false, true -> [VfExp (l.isvalid.ExpEqual (l.lg.Length (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath)) (merged.minSize.uper.ToString()))]
    | false, false
    | true, _     -> []

let getIntSimplifiedConstraints (r:Asn1AcnAst.AstRoot) isUnsigned (allCons  : IntegerTypeConstraint list) =
    allCons

let hasValidationFunc allCons =
    match allCons with
    | []      -> false
    | _       -> true


let str_p (lm:LanguageMacros) (typeid:ReferenceToType) =
    let prefix = lm.lg.validationStringPrefix
    ({CodegenScope.modName = typeid.ModName; accessPath = (AccessPath.emptyPath prefix ArrayElem).append (ArrayAccess ("i", ByValue))})

type IsValidAux = {
    isValidStatement  : CodegenScope -> ValidationStatement
    localVars         : LocalVariable list
    alphaFuncs        : AlphaFunc list
    childErrCodes     : ErrorCode list

}

/// isValidStatement: the child's check at the parent's scope and the facts it establishes (cycle b4a), built together
type SeqCompIsValidAux =
    | IsValidEmbedded of {|
                            isValidStatement  : CodegenScope -> ValidationStatement * ValidatorFact list
                            localVars         : LocalVariable list
                            alphaFuncs        : AlphaFunc list
                            childErrCodes     : ErrorCode list
                         |}
    | IsValidProcCall of {|
                            isValidStatement    : CodegenScope -> ValidationStatement * ValidatorFact list
                            chidIsValidFunction : IsValidFunction
                        |}
    // coverage step 11b: the child's function always succeeds, so the parent does not call it
    | IsValidNotCalled of {|
                            childName           : string
                            chidIsValidFunction : IsValidFunction
                        |}

/// Coverage step 11b: the comment a parent emits for the children whose IsConstraintValid it does not call,
/// so that a reader does not take the missing check for a bug.
let notCheckedComment (l:LanguageMacros) (names:string list) =
    match names with
    | []      -> None
    | [name]  -> Some (l.isvalid.validation_comment (sprintf "%s is not checked: its type cannot hold an invalid value" name))
    | _       -> Some (l.isvalid.validation_comment (sprintf "not checked, their types cannot hold an invalid value: %s" (names |> Seq.StrJoin ", ")))

let prependComment (soComment:string option) (vs:ValidationStatement) =
    match soComment with
    | None          -> vs
    | Some comment  ->
        match vs with
        | ValidationStatementTrue   (st, lv) -> ValidationStatementTrue  (comment + "\n" + st, lv)
        | ValidationStatementFalse  (st, lv) -> ValidationStatementFalse (comment + "\n" + st, lv)
        | ValidationStatement       (st, lv) -> ValidationStatement      (comment + "\n" + st, lv)
        | ValidationStatementImplied (st, lv) -> ValidationStatementImplied (comment + "\n" + st, lv)


/// Cycle b4a: the Success of a validator call as a fact: the call text of the check (call_base_type_func_exp); inside a
/// quantifier nothing it names is hidden (quantifierIndex)
let factCall (l:LanguageMacros) (arg:string) (fncName:string) (soTypeCasting:string option) =
    VfExp (l.isvalid.call_base_type_func_exp arg fncName soTypeCasting)

/// Cycle b4a: the facts of a part of a validator body: only when the part is a check (a part that is always true or
/// implied by the typedef is not emitted as a check; the parents skip it)
let factsIfChecked (vs:ValidationStatement, fs:ValidatorFact list) : ValidatorFact list =
    match vs with
    | ValidationStatementTrue _
    | ValidationStatementImplied _ -> []
    | ValidationStatementFalse _
    | ValidationStatement _        -> fs

/// fncBodyE (cycle b4a): the body of the function and what its success implies about the value, built together: the
/// function that builds a part's statement returns the facts that statement establishes (ValidatorFact). The facts are
/// rendered as the function's Post when ILangGeneric.validatorPostconditions (Ada) and the function may fail.
let createIsValidFunctionWithFacts (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros)  (t:Asn1AcnAst.Asn1Type)  (fncBodyE : ErrorCode->CodegenScope->ValidationStatement*(ValidatorFact list)) (typeDefinition:TypeDefinitionOrReference) (alphaFuncs : AlphaFunc list) (localVars : LocalVariable list) (childErrCodes : ErrorCode list) nonEmbeddedChildrenValidFuncs errorCodeComment (us:State)  =
    let emitTasFnc    = lm.isvalid.EmitTypeAssignment_composite
    let emitTasFncDef = lm.isvalid.EmitTypeAssignment_composite_def
    let defErrCode    = lm.isvalid.EmitTypeAssignment_composite_def_err_code

    let funcName            = lm.lg.getFuncNameGeneric typeDefinition  (lm.isvalid.methodNameSuffix())
    let errCodeName         = ToC ("ERR_" + ((t.id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin("-")).Replace("#","elm")))
    let errCode, ns = getNextValidErrorCode us errCodeName errorCodeComment ""
    // alphaFuncs: those of the embedded children. The checks of this type (its own constraints, those at the use of a type,
    // WITH COMPONENT(S)) left theirs in the state: every validator takes the ones created since the previous validator
    let alphaFuncs = alphaFuncs @ us.alphaFuncs
    let ns = {ns with alphaFuncs = []}

    let funcBody (p:CodegenScope) = fst (fncBodyE errCode p)
    let errCodes = errCode::childErrCodes
    let sf = lm.lg.getTypeBasedSuffix FunctionType.IsValidFunctionType t.Kind
    let p  = lm.lg.getParamTypeSuffix t sf Encode
    let outcome =
        match funcBody p with
        | ValidationStatementTrue   _
        | ValidationStatementImplied _ -> AlwaysValid
        | ValidationStatementFalse  _
        | ValidationStatement       _ -> MayBeInvalid
    // cycle b4a: what success implies (nothing for a function that cannot fail: it gets no Post)
    let postFacts (p:CodegenScope) =
        match lm.lg.validatorPostconditions, outcome with
        | true, MayBeInvalid -> pruneFacts (snd (fncBodyE errCode p))
        | true, AlwaysValid
        | false, _           -> []
    let varName = p.accessPath.rootId
    let sStar = lm.lg.getStar p.accessPath
    let sPtrPrefix = lm.lg.getPtrPrefix p.accessPath
    let sPtrSuffix = lm.lg.getPtrSuffix p.accessPath
    let func, funcDef  =
            match funcName  with
            | None              -> None, None
            | Some funcName     ->
                let statement, stLVs, bUnreferenced =
                    match funcBody p with
                    | ValidationStatementTrue   (st,lv)
                    | ValidationStatementFalse  (st,lv) -> st, lv, true
                    | ValidationStatement       (st,lv)
                    | ValidationStatementImplied (st,lv) -> st, lv, false
                let lvars = (stLVs@localVars) |> List.map(fun (lv:LocalVariable) -> lm.lg.getLocalVariableDeclaration lv) |> Seq.distinct
                // a check that folds to TRUE (`SIZE (0..MAX) | WITH COMPONENT (FROM ("ab"))`) does not call its function
                let alphaFuncs = alphaFuncs |> List.filter (fun f -> Text.RegularExpressions.Regex.IsMatch (statement, "\\b" + f.funcName + "\\("))
                let fnc = emitTasFnc varName sPtrPrefix sPtrSuffix funcName (lm.lg.getLongTypedefName typeDefinition) statement (alphaFuncs |> List.map(fun x -> x.funcBody (str_p lm t.id))) lvars bUnreferenced
                let split (s:string option) =
                    match s with
                    | None -> []
                    | Some s -> s.Split('\n') |> Seq.toList
                let arrsErrcodes = errCodes |> List.map(fun s -> defErrCode s.errCodeName (BigInteger s.errCodeValue) (split s.comment))
                let fncH = emitTasFncDef varName sStar funcName  (lm.lg.getLongTypedefName typeDefinition) arrsErrcodes (renderFacts lm (postFacts p))
                Some fnc, Some fncH
    let ret =
        {
            IsValidFunction.funcName    = funcName
            errCodes                    = errCodes
            func                        = func
            funcDef                     = funcDef
            funcBody                    = funcBody
            alphaFuncs                  = alphaFuncs
            localVariables              = localVars
            anonymousVariables          = []
            nonEmbeddedChildrenValidFuncs          = nonEmbeddedChildrenValidFuncs
            outcome                     = outcome
            postFacts                   = postFacts
        }
    // coverage step 14p: callers (references) look the outcome up by the name of the function they call
    let ns =
        match funcName with
        | Some fn ->
            let key = DAstUtilFunctions.encodeCallKey lm t.id.ModName fn
            // cycle b4: a function created under the name calls no validator on its whole value unless the reference
            // that creates it records one after this (createReferenceTypeFunction)
            {ns with validatorOutcomes = ns.validatorOutcomes.Add (key, outcome); tasValidatorKeys = ns.tasValidatorKeys.Add key
                     validatorSameValueCalls = ns.validatorSameValueCalls.Remove key}
        | None    -> ns
    Some ret, ns

/// A validator whose body states no fact about the value (primitive types)
let createIsValidFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros)  (t:Asn1AcnAst.Asn1Type)  (fncBodyE : ErrorCode->CodegenScope->ValidationStatement) (typeDefinition:TypeDefinitionOrReference) (alphaFuncs : AlphaFunc list) (localVars : LocalVariable list) (childErrCodes : ErrorCode list) nonEmbeddedChildrenValidFuncs errorCodeComment (us:State)  =
    createIsValidFunctionWithFacts r lm t (fun e p -> fncBodyE e p, []) typeDefinition alphaFuncs localVars childErrCodes nonEmbeddedChildrenValidFuncs errorCodeComment us

let funcBody l fncs (e:ErrorCode) (p:CodegenScope) =
    let combinedVcb = fncs |> List.map (fun fnc -> fnc p) |> (ValidationCodeBlock_Multiple_And l)
    convertVCBToStatementAndAssignedErrCode l combinedVcb e.errCodeName

(* Coverage step 11b: constraints that the typedef already enforces (Ada ranged subtypes, see TypedefConstraintModel)
   are not checked at run time; the check becomes a pragma Assert, so gnatprove proves the classification on the
   RUN_SPARK files. *)

/// The value set of a range constraint is one interval, so the uPER range (the hull), which is the range the Ada
/// subtype declares, is exactly the constraint. Unions count only when they overlap or touch.
let rec private rangeIsOneInterval (succ:'v -> 'v) (pred:'v -> 'v) (c:RangeTypeConstraint<'v,'v>) : bool =
    match c with
    | RangeConstraint _
    | RangeConstraint_val_MAX _
    | RangeConstraint_MIN_val _
    | RangeSingleValueConstraint _          -> true
    | RangeIntersectionConstraint (_, c1, c2) -> rangeIsOneInterval succ pred c1 && rangeIsOneInterval succ pred c2
    | RangeUnionConstraint (_, c1, c2, _)   ->
        let hull c = uPER.getRangeTypeConstraintUperRange c succ pred emptyLocation |> fst
        rangeIsOneInterval succ pred c1 && rangeIsOneInterval succ pred c2 &&
            (match hull c1, hull c2 with
             | Concrete (a, b), Concrete (c, d) -> c <= succ b && a <= succ d
             | Concrete _, (NegInf _ | PosInf _ | Full)
             | (NegInf _ | PosInf _ | Full), _  -> false)
    | RangeAllExceptConstraint _
    | RangeExceptConstraint _
    | RangeRootConstraint _
    | RangeRootConstraint2 _                -> false

/// A SIZE constraint whose set of sizes is one interval (no value constraints).
let rec private sizeIsOneInterval (c:SizableTypeConstraint<'v>) : bool =
    match c with
    | SizeConstraint (_, sc)                 -> rangeIsOneInterval (fun (x:uint32) -> x + 1u) (fun x -> x - 1u) sc
    | SizeIntersectionConstraint (_, c1, c2) -> sizeIsOneInterval c1 && sizeIsOneInterval c2
    | SizeUnionConstraint _
    | SizeAllExceptConstraint _
    | SizeExceptConstraint _
    | SizeRootConstraint _
    | SizeRootConstraint2 _
    | SizeSingleValueConstraint _            -> false

/// The same for a SEQUENCE OF (its constraint type also has WITH COMPONENT, i.e. constraints on the elements).
let rec private seqOfSizeIsOneInterval (c:SequenceOfConstraint) : bool =
    match c with
    | SeqOfSizeConstraint (_, sc)                 -> rangeIsOneInterval (fun (x:uint32) -> x + 1u) (fun x -> x - 1u) sc
    | SeqOfSizeIntersectionConstraint (_, c1, c2) -> seqOfSizeIsOneInterval c1 && seqOfSizeIsOneInterval c2
    | SeqOfSizeUnionConstraint _
    | SeqOfSizeAllExceptConstraint _
    | SeqOfSizeExceptConstraint _
    | SeqOfSizeRootConstraint _
    | SeqOfSizeRootConstraint2 _
    | SeqOfSizeSingleValueConstraint _
    | SeqOfSeqWithComponentConstraint _          -> false

/// INTEGER: the typedef is a ranged subtype of the type's uPER range (DAstTypeDefinition.createInteger; a subtype
/// narrows the range too).
let private integerRangeEnforcedByTypedef (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (cons:IntegerTypeConstraint list) =
    match l.lg.typedefConstraintModel, declaringTypedef r l t typeDefinition with
    | TypedefsAreBaseTypes, _
    | TypedefsEnforceRanges, None   -> false
    | TypedefsEnforceRanges, Some _ -> cons |> List.forall (rangeIsOneInterval (fun x -> x + 1I) (fun x -> x - 1I))

/// OCTET / BIT STRING, SEQUENCE OF of variable size: a new typedef (not a subtype, which keeps the parent's Length
/// range) declares Length with the SIZE range.
let private sizeEnforcedByTypedef (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (isFixedSize:bool) (consAreOneInterval:bool) =
    match l.lg.typedefConstraintModel, declaringTypedef r l t typeDefinition, isFixedSize with
    | TypedefsAreBaseTypes, _, _
    | TypedefsEnforceRanges, None, _
    | TypedefsEnforceRanges, Some _, true          -> false
    | TypedefsEnforceRanges, Some td, false        ->
        match td.baseType with
        | Some _ -> false
        | None   -> consAreOneInterval

/// Coverage step 14b2: the length check of a variable-size OCTET / BIT STRING or SEQUENCE OF encoder
/// (Length >= checkedMin AND Length <= checkedMax) cannot fail when the value's own typedef declares Length with exactly
/// that range: a new typedef (not a subtype of a wider one, which keeps the parent's Length range) declares it as
/// typeMin .. typeMax, the type's uPER SIZE range (Define_new_octet_string / _bit_string / _sequence_of).
let varSizeLengthCheck (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (typeMin:BigInteger, typeMax:BigInteger) (checkedMin:BigInteger, checkedMax:BigInteger) =
    match l.lg.typedefConstraintModel, declaringTypedef r l t typeDefinition with
    | TypedefsAreBaseTypes, _
    | TypedefsEnforceRanges, None   -> LengthChecked
    | TypedefsEnforceRanges, Some td ->
        match td.baseType with
        | Some _                                                        -> LengthChecked
        | None when typeMin = checkedMin && typeMax = checkedMax        -> LengthEnforcedByTypedef
        | None                                                          -> LengthChecked

/// ENUMERATED: every item is valid, and an Ada enumeration holds only its items.
let private enumEnforcedByTypedef (l:LanguageMacros) (o:Asn1AcnAst.Enumerated) =
    match l.lg.typedefConstraintModel with
    | TypedefsAreBaseTypes  -> false
    | TypedefsEnforceRanges -> o.validItems.Length = o.items.Length

/// The pragma Assert that replaces a check the typedef enforces (None when the check is not one expression).
let private impliedCheck (l:LanguageMacros) fncs (sConstraint:string) (p:CodegenScope) : string option =
    let exps =
        fncs |> List.map (fun fnc -> fnc p) |>
        List.choose (fun vcb ->
            match vcb with
            | VCBTrue           -> None
            | VCBExpression e   -> Some (Some e)
            | VCBFalse
            | VCBStatement _    -> Some None)
    match exps with
    | []                                          -> None
    | _ when exps |> List.exists Option.isNone    -> None
    | [Some e]                                    -> Some (l.isvalid.implied_by_type_check e sConstraint)
    | _                                           -> Some (l.isvalid.implied_by_type_check (l.isvalid.ExpAndMulti (exps |> List.choose id)) sConstraint)

/// funcBody, or (enforced = true) the assertion and an always-true result.
let private funcBodyOrImplied (l:LanguageMacros) (enforced:bool) fncs (sConstraint:string) (e:ErrorCode) (p:CodegenScope) =
    match enforced, (if enforced then impliedCheck l fncs sConstraint p else None) with
    | true, Some st         -> ValidationStatementImplied (st + "\n" + l.isvalid.convertVCBTRUEToStatementAndUpdateErrCode (), [])
    | true, None
    | false, _              -> funcBody l fncs e p

let createIntegerFunction (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) (typeDefinition:TypeDefinitionOrReference) (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> integerConstraint2ValidationCodeBlock r l (o.intClass) c us) us
    // Some backends (e.g. Python) need an explicit >= 0 lower bound for unsigned integer types
    // because their native int is untyped and the constraint would otherwise be skipped.
    let lowerBoundFncs =
        match l.lg.integerIsAlwaysSigned, o.uperRange with
        | true, (Concrete (min, _) | PosInf min) when min = 0I ->
            [fun (p:CodegenScope) -> VCBExpression (l.isvalid.ExpLte "0" (l.lg.getValue p.accessPath))]
        | _ -> []
    let allFncs = lowerBoundFncs @ fncs
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let enforced = (not o.cons.IsEmpty) && integerRangeEnforcedByTypedef r l t typeDefinition o.cons
    createIsValidFunction r l t (funcBodyOrImplied l enforced allFncs errorCodeComment) typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createIntegerFunctionByCons (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) isUnsigned (allCons  : IntegerTypeConstraint list) =
    match allCons with
    | []        -> None
    | _         ->
        let fncs, ns = allCons |> Asn1Fold.foldMap (fun us c -> integerConstraint2ValidationCodeBlock r l isUnsigned c us) 0
        let funcExp (p:CodegenScope) =
            let vp = fncs |> List.map (fun fnc -> fnc p) |> (ValidationCodeBlock_Multiple_And l)
            vp
        Some funcExp

let createRealFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real) (typeDefinition:TypeDefinitionOrReference)  (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> realConstraint2ValidationCodeBlock l o.acnEncodingClass c us) us
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunction r l t (funcBody l fncs) typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createBoolFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Boolean) (typeDefinition:TypeDefinitionOrReference) (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> booleanConstraint2ValidationCodeBlock l c us) us
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunction r l t (funcBody l fncs)  typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createOctetStringFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) (typeDefinition:TypeDefinitionOrReference) (equalFunc:EqualFunction) (printValue  : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string) (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> octetStringConstraint2ValidationCodeBlock r l  t.id o (typedefIsFixedSize r t) equalFunc fullSizeRange c us) us
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let enforced = (not o.cons.IsEmpty) && sizeEnforcedByTypedef r l t typeDefinition o.isFixedSize (o.cons |> List.forall sizeIsOneInterval)
    createIsValidFunction r l t (funcBodyOrImplied l enforced fncs errorCodeComment)  typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createBitStringFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) (typeDefinition:TypeDefinitionOrReference) (defOrRef:TypeDefinitionOrReference) (equalFunc:EqualFunction) (printValue  : string -> (Asn1ValueKind option) -> (Asn1ValueKind) -> string) (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> bitStringConstraint2ValidationCodeBlock r l  t.id o (typedefIsFixedSize r t) equalFunc fullSizeRange c us) us
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let enforced = (not o.cons.IsEmpty) && sizeEnforcedByTypedef r l t typeDefinition o.isFixedSize (o.cons |> List.forall sizeIsOneInterval)
    createIsValidFunction r l t (funcBodyOrImplied l enforced fncs errorCodeComment)  typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createStringFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) (typeDefinition:TypeDefinitionOrReference) (us:State)  =
    let fncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> ia5StringConstraint2ValidationCodeBlock r  l t.id o.maxSize.uper fullSizeRange c us) us
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    // cycle 15t-b2 (Fable C4): with --acn-v2 the Ada string validator states the checks of its body that are expressions
    // (the size range) in its Post: a contracted specialised encoder patches a string's size into a field of n bits (the
    // RTL Pre `V <= 2^n - 1`), proved from the site's validation through this Post, not from a 14q3 pragma Assume
    let facts (p:CodegenScope) =
        match r.args.acnDeferred && l.lg.specialisedEncoderContracts with
        | false -> []
        | true  ->
            // (not a check that calls an alphabet function: those are declared in the package body, invisible to the .ads)
            let callsAlphaFunc (e:string) = ns.alphaFuncs |> List.exists (fun a -> e.Contains a.funcName)
            fncs |> List.choose (fun f ->
                match f p with
                | VCBExpression e when not (callsAlphaFunc e) -> Some (VfExp e)
                | VCBExpression _ | VCBTrue | VCBFalse | VCBStatement _ -> None)
    createIsValidFunctionWithFacts r l t (fun e p -> funcBody l fncs e p, facts p) typeDefinition [] [] [] [] (Some errorCodeComment) ns

let createObjectIdentifierFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) (typeDefinition:TypeDefinitionOrReference) (us:State)  =
    let conToStrFunc_basic (p:CodegenScope)  =
        VCBExpression (l.lg.getObjectIdentifierIsValidExpr p o.relativeObjectId)

    let fnc, ns = o.cons |> Asn1Fold.foldMap (fun us c -> objIdConstraint2ValidationCodeBlock r l c us) us
    let fncs = conToStrFunc_basic::fnc
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunction r l t (funcBody l fncs)  typeDefinition [] [] [] [] (Some errorCodeComment) ns


let createTimeTypeFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.TimeType) (typeDefinition:TypeDefinitionOrReference) (us:State)  =
    let conToStrFunc_basic (p:CodegenScope)  =
        let namespacePrefix = l.lg.rtlModuleName
        VCBExpression (sprintf "%sTimeType_isValid(%s)" namespacePrefix (l.lg.getPointer p.accessPath))
    let fnc, ns = o.cons |> Asn1Fold.foldMap (fun us c -> timeConstraint2ValidationCodeBlock l (l.lg.typeDef o.typeDef) c us) us
    let fncs = conToStrFunc_basic::fnc
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunction r l t (funcBody l fncs)  typeDefinition [] [] [] [] (Some errorCodeComment) ns


let createEfficientEnumValidation (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (o:Asn1AcnAst.Enumerated)   (us:State)  =
    let getEnumIndexByName = l.isvalid.GetEnumIndexByName
    let td = (l.lg.getEnumTypeDefinition o.typeDef)
    let bSorted =
        let sortedItems = o.validItems |> List.map(fun x -> x.definitionValue) |> List.sort
        let items = o.validItems |> List.map(fun x -> x.definitionValue)
        sortedItems = items
    let optimizedValidation (p:CodegenScope) =
        let ret = getEnumIndexByName td.values_array td.values_array_count (l.lg.getValue p.accessPath) bSorted
        VCBExpression (ret)
    [optimizedValidation], us


let createEnumeratedFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (typeDefinition:TypeDefinitionOrReference)  (us:State)  =
    let fncs, ns =
        match r.args.isEnumEfficientEnabled o.items.Length with
        | false -> o.cons |> Asn1Fold.foldMap (fun us c -> enumeratedConstraint2ValidationCodeBlock  l t.id o typeDefinition c us) us
        | true  ->
            let efficient, ns = createEfficientEnumValidation r l o us
            // q/issues.md Issue 462 (cycle en1): the values array of a new type definition holds every item (the -eee
            // codecs map an index to its value through it, StgC/header_c.stg Define_new_enumerated_private), so the
            // membership check no longer applies the type's constraints: they are checked as without -eee. A subtype's
            // array holds its valid items (Define_subType_enumerated_private): its membership check is the constraint.
            match (l.lg.getEnumTypeDefinition o.typeDef).kind, o.validItems.Length = o.items.Length with
            | NonPrimitiveNewTypeDefinition, false ->
                let consFncs, ns = o.cons |> Asn1Fold.foldMap (fun us c -> enumeratedConstraint2ValidationCodeBlock  l t.id o typeDefinition c us) ns
                efficient@consFncs, ns
            | NonPrimitiveNewTypeDefinition, true
            | NonPrimitiveNewSubTypeDefinition _, _
            | NonPrimitiveReference2OtherType, _ -> efficient, ns
    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let enforced = (not o.cons.IsEmpty) && enumEnforcedByTypedef l o
    createIsValidFunction r l t (funcBodyOrImplied l enforced fncs errorCodeComment)  typeDefinition [] [] [] [] (Some errorCodeComment) ns

let convertMultipleVCBsToStatementAndSetErrorCode l p (errCode: ErrorCode) vcbs =
    let combinedVcb =
        vcbs |>
        List.map (fun fnc -> fnc p) |>
        List.filter(fun vcb ->
            match vcb with
            | VCBTrue        -> false
            | VCBFalse       -> true
            | VCBExpression sExp -> true
            | VCBStatement sStat -> true) |>
        ValidationCodeBlock_Multiple_And l
    let st = convertVCBToStatementAndAssignedErrCode l combinedVcb errCode.errCodeName
    match st with
    | ValidationStatementTrue _ -> []
    | ValidationStatementFalse  st
    | ValidationStatement       st
    | ValidationStatementImplied st -> [st]

/// The call name of the validator of a type with a definition of its own: its funcName; for Python, whose funcName is the
/// name of a method, with the class (Issue 527).
let private validatorCallName (l:LanguageMacros) (t:Asn1Type) (fncName:string) =
    match t.typeDefinitionOrReference with
    | TypeDefinition td                 -> l.lg.constructReferenceFuncName td.typedefName "" (l.isvalid.methodNameSuffix())
    | ReferenceToExistingDefinition _   -> fncName

let createSequenceOfFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf) (typeDefinition:TypeDefinitionOrReference) (childType:Asn1Type) (equalFunc:EqualFunction) (us:State)  =
    let sequenceOf          = l.isvalid.sequenceOf2
    let callBaseTypeFunc    = l.isvalid.call_base_type_func

    let vcbs, ns2 = o.cons |> Asn1Fold.foldMap(fun cs c -> sequenceOfConstraint2ValidationCodeBlock r l t.id o (typedefIsFixedSize r t) (childType:Asn1Type) equalFunc fullSizeRange c cs) us

    let elementScope (p:CodegenScope) (idx:string) =
        {p with accessPath = l.lg.getArrayItem p.accessPath idx childType.isIA5String}
    let chp (p:CodegenScope) = elementScope p (sprintf "i%d" (p.accessPath.SequenceOfLevel + 1))

    // the check of the element at a scope and the facts it establishes there (cycle b4a)
    let childFunc, childErrCodes, childAlphaFuncs, childLocalVars, nonEmbeddedChildValidFuncs, soNotCheckedComment =
        match childType.isValidFunction with
        | None ->   None, [], [], [], [], None
        | Some cvf ->
            match cvf.funcName, cvf.outcome with
            | Some _, AlwaysValid ->
                // coverage step 11b: the element function always succeeds, so the elements are not checked
                let kept = match l.lg.keepsUncalledChildValidators with true -> [cvf] | false -> []
                None, [], [], [], kept, Some (l.isvalid.validation_comment "the elements are not checked: their type cannot hold an invalid value")
            | Some fncName, MayBeInvalid  ->
                let fncName = validatorCallName l childType fncName
                let f1 (ep:CodegenScope)  =
                    let arg = l.lg.getPointer ep.accessPath
                    ValidationStatement (callBaseTypeFunc arg fncName None, []), [factCall l arg fncName None]
                Some f1, [], [], [], [cvf], None
            | None, _          ->
                let f1 (ep:CodegenScope)  =  cvf.funcBody ep, cvf.postFacts ep
                Some f1, cvf.errCodes, cvf.alphaFuncs, cvf.localVariables, [], None

    let sizeEnforced = (not o.cons.IsEmpty) && sizeEnforcedByTypedef r l t typeDefinition o.isFixedSize (o.cons |> List.forall seqOfSizeIsOneInterval)
    let sizeConstraint = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let funBody (errCode: ErrorCode) (p:CodegenScope) =
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let lv = SequenceOfIndex (ii, None)
        // coverage step 11b: a SIZE that the typedef enforces is asserted before the elements are checked
        let soImpliedSize = if sizeEnforced then impliedCheck l vcbs sizeConstraint p else None
        let with_component_check, lllvs =
            match soImpliedSize with
            | Some _ -> [], []
            | None   -> convertMultipleVCBsToStatementAndSetErrorCode l p errCode vcbs |> List.unzip
        // cycle b4a: when the loop checks the elements, the facts of element j<level> (the same function as the check):
        // the Post states them for every element, the loop invariant for the elements already checked
        let sIdx = quantifierIndex r ii
        let elementFacts () =
            match l.lg.validatorPostconditions, childFunc with
            | true, Some chFunc -> pruneFacts (factsIfChecked (chFunc (elementScope p sIdx)))
            | true, None
            | false, _          -> []
        let childCheck, funFacts =
            match childFunc with
            | None -> [], []
            | Some chFunc ->
                let innerStatement, _ = chFunc (chp p)
                let loop st clv =
                    let efs = elementFacts ()
                    let soElemFacts = renderFacts l efs
                    let facts =
                        match efs with
                        | []  -> []
                        | _   -> [VfForAll {ValidatorFactForAll.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; bIsFixedSize = o.isFixedSize; nFixedSize = o.minSize.uper; sIdx = sIdx; elementFacts = efs}]
                    [sequenceOf (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) i o.isFixedSize o.minSize.uper st sIdx soElemFacts, lv::clv], facts
                match innerStatement with
                | ValidationStatementTrue   (_,_)
                | ValidationStatementImplied (_,_) -> [], []    // see elementsComment
                | ValidationStatementFalse  (st,clv)  -> loop st clv
                | ValidationStatement       (st,clv)  -> loop st clv
        let childCheck, lllvs2 = childCheck |> List.unzip
        // the element constraints of the type's own WITH COMPONENT checks (with_component_check)
        let funFacts =
            match with_component_check with
            | [] -> funFacts
            | _  -> funFacts @ sequenceOfElementFacts r l o childType o.cons p
        let elementsComment =
            match soNotCheckedComment, childFunc |> Option.map (fun chFunc -> fst (chFunc (chp p))) with
            | Some c, _                                  -> Some c
            | None, Some (ValidationStatementTrue _)
            | None, Some (ValidationStatementImplied _)  -> Some (l.isvalid.validation_comment "the elements are not checked: their type cannot hold an invalid value")
            | None, Some (ValidationStatementFalse _)
            | None, Some (ValidationStatement _)
            | None, None                                 -> None
        let body =
            match orderedChecks SequenceOfChecks with_component_check childCheck |> DAstUtilFunctions.nestItems_ret l, soImpliedSize  with
            | None, None     -> convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName
            | None, Some st  -> ValidationStatementImplied (st + "\n" + l.isvalid.convertVCBTRUEToStatementAndUpdateErrCode (), [])
            | Some s, None   -> ValidationStatement (s, (lllvs@lllvs2) |> List.collect id)
            | Some s, Some st -> ValidationStatement (st + "\n" + s, (lllvs@lllvs2) |> List.collect id)
        prependComment elementsComment body, funFacts

    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunctionWithFacts r l t funBody  typeDefinition childAlphaFuncs childLocalVars childErrCodes nonEmbeddedChildValidFuncs (Some errorCodeComment) ns2


let createSequenceFunction (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Sequence) (typeDefinition:TypeDefinitionOrReference) (children:SeqChildInfo list)  (us:State)  =
    let sequence_OptionalChild           = l.isvalid.Sequence_OptionalChild
    let callBaseTypeFunc                 = l.isvalid.call_base_type_func
    let asn1Children = children |> List.choose(fun c -> match c with Asn1Child x -> Some x | AcnChild _ -> None)
    let handleChild0 (child:Asn1Child) (us:State) =
        let c_name = l.lg.getAsn1ChildBackendName child
        match child.Type.isValidFunction with
        | None                      -> None, us
        | Some (isValidFunction)    ->
            let func =
                (*component's is validation statement. If the component has a separate function then make a call otherwise embed the code*)
                (* with the facts the check establishes (cycle b4a): the callee's success, or the embedded body's facts *)
                fun (p:CodegenScope)  ->
                    let newArg = l.lg.getSeqChild p.accessPath c_name child.Type.isIA5String child.Optionality.IsSome
                    let newArg = if l.lg.usesWrappedOptional && newArg.isOptional then newArg.asLast else newArg
                    let chp = {p with accessPath = newArg}
                    match isValidFunction.funcName with
                    | Some fncName  ->
                        let fncName = validatorCallName l child.Type fncName
                        let arg = l.lg.getPointer chp.accessPath
                        ValidationStatement (callBaseTypeFunc arg fncName None, []), [factCall l arg fncName None]
                    | None ->
                        isValidFunction.funcBody chp, isValidFunction.postFacts chp
            let childFnc =
                (*handle optionality*)
                match child.Optionality with
                | Some _    ->
                    let newFunc =
                        (fun (p:CodegenScope) ->
                            let vs, facts = func p
                            let st =
                                match vs with
                                | ValidationStatementTrue   (st,lv)  -> ValidationStatementTrue (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) c_name st, lv)
                                | ValidationStatementFalse  (st,lv)  -> ValidationStatement (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) c_name st, lv)
                                | ValidationStatement       (st,lv)  -> ValidationStatement (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) c_name st, lv)
                                | ValidationStatementImplied (st,lv) -> ValidationStatementImplied (sequence_OptionalChild (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) c_name st, lv)
                            // the facts hold when the child is present (the test of Sequence_OptionalChild)
                            st, [VfOptional {ValidatorFactOptional.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; sChName = c_name; childFacts = factsIfChecked (vs, facts)}])
                    newFunc
                | None      -> func
            (*return new local variables, errorcodes or alphaFuncs*)
            match isValidFunction.funcName, isValidFunction.outcome with
            | Some _, AlwaysValid ->
                Some(IsValidNotCalled {|childName = c_name; chidIsValidFunction=isValidFunction|}), us
            | Some fncName, MayBeInvalid ->
                Some(IsValidProcCall {|isValidStatement= childFnc; chidIsValidFunction=isValidFunction|}), us
            | None, _ ->
                Some(IsValidEmbedded {|isValidStatement = childFnc; localVars = isValidFunction.localVariables; alphaFuncs = isValidFunction.alphaFuncs; childErrCodes = isValidFunction.errCodes|}), us
    let handleChild (child:Asn1Child) (us:State) =
        let content, us = handleChild0 child us
        content |> Option.map (fun c -> (l.lg.getAsn1ChildBackendName child, c)), us
    let childrenContent, ns1 =  asn1Children |> Asn1Fold.foldMap (fun us child -> handleChild child us) us
    let childNames = childrenContent |> List.choose (Option.map fst)
    let childrenContent = childrenContent |> List.choose (Option.map snd)
    let childrenErrCodes = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.childErrCodes | IsValidProcCall _ | IsValidNotCalled _ -> [])
    let alphaFuncs = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.alphaFuncs | IsValidProcCall _ | IsValidNotCalled _ -> []) //childrenContent |> List.collect(fun c -> c.alphaFuncs)
    let localVars = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.localVars | IsValidProcCall _ | IsValidNotCalled _ -> []) //childrenContent |> List.collect(fun c -> c.localVars)
    // a child function that is not called is not emitted where only its parent called it (an inline child type)
    let nonEmbeddedChildrenValidFuncs =
        childrenContent |>
        List.choose(fun s ->
            match s with
            | IsValidEmbedded c  -> None
            | IsValidProcCall c  -> Some c.chidIsValidFunction
            | IsValidNotCalled c ->
                match l.lg.keepsUncalledChildValidators with
                | true  -> Some c.chidIsValidFunction
                | false -> None)
    let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.SeqValue) = VCBTrue
    let vcbs, ns2 =  o.cons |> Asn1Fold.foldMap(fun cs c -> sequenceConstraint2ValidationCodeBlock r l t.id asn1Children valToStrFunc  c cs) ns1
    let x = 1


    let funBody (errCode: ErrorCode) (p:CodegenScope) =
        // per child: Choice1Of2 = its check, Choice2Of2 = its name when it is not checked (cannot be invalid)
        // (cycle b4a: with the facts of each check)
        let checkOrSkip =
            List.zip childNames childrenContent |>
            List.map(fun (name, z) ->
                let statementOrSkip (vs, facts) =
                    match vs with
                    | ValidationStatementTrue _
                    | ValidationStatementImplied _ -> Choice2Of2 name
                    | ValidationStatementFalse  (st,lv)
                    | ValidationStatement       (st,lv) -> Choice1Of2 ((st, lv), facts)
                match z with
                | IsValidNotCalled c -> Choice2Of2 c.childName
                | IsValidEmbedded c  -> statementOrSkip (c.isValidStatement p)
                | IsValidProcCall c  -> statementOrSkip (c.isValidStatement p))
        let notCalled = checkOrSkip |> List.choose (fun x -> match x with Choice2Of2 name -> Some name | Choice1Of2 _ -> None)
        let checks, childrenFacts = checkOrSkip |> List.choose (fun x -> match x with Choice1Of2 c -> Some c | Choice2Of2 _ -> None) |> List.unzip
        let childrenChecks, lv =
            let aaa, lv = checks |> List.unzip
            aaa |> DAstUtilFunctions.nestItems_ret l  |> Option.toList, (lv |> List.collect id)
        let with_component_check, lv2 =
            convertMultipleVCBsToStatementAndSetErrorCode l p errCode vcbs |>
            List.unzip
        let body =
            match orderedChecks SequenceChecks with_component_check childrenChecks |> DAstUtilFunctions.nestItems_ret l  with
            | None   -> convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName
            | Some s ->ValidationStatement (s, lv@(lv2 |>List.collect id))
        // the WITH COMPONENTS checks (with_component_check) establish the presence of the children marked PRESENT
        let constraintFacts =
            match with_component_check with
            | [] -> []
            | _  -> sequenceConstraintFacts r l asn1Children o.cons p
        prependComment (notCheckedComment l notCalled) body, (childrenFacts |> List.collect id) @ constraintFacts


    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunctionWithFacts r l t funBody  typeDefinition alphaFuncs localVars childrenErrCodes nonEmbeddedChildrenValidFuncs (Some errorCodeComment) ns2

let createChoiceFunction (r:Asn1AcnAst.AstRoot)  (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Choice) (typeDefinition:TypeDefinitionOrReference) (defOrRef:TypeDefinitionOrReference) (children:ChChildInfo list) (baseTypeValFunc : IsValidFunction option) (us:State)  =
    let choice_OptionalChild              = l.isvalid.Choice_OptionalChild
    let callBaseTypeFunc                  = l.isvalid.call_base_type_func
    let choice_child                      = l.isvalid.choice_child
    let choice_check_children             = l.isvalid.choice
    let always_true_statement             = l.isvalid.always_true_statement
    let always_false_statement            = l.isvalid.always_false_statement
    let sChoiceTypeName                    = typeDefinition.longTypedefName2 (Some l.lg) l.lg.hasModules t.moduleName


    let handleChild (child:ChChildInfo) (us:State) =
        let c_name = l.lg.getAsn1ChChildBackendName child
        let presentWhenName = l.lg.presentWhenName (Some defOrRef) child
        let sChildTypeName = child.chType.typeDefinitionOrReference.longTypedefName2 (Some l.lg) l.lg.hasModules t.moduleName
        match child.chType.isValidFunction with
        | None                      ->
            let childFnc =
                let newFunc =
                    (fun (p:CodegenScope) ->
                        ValidationStatement (choice_child presentWhenName (always_true_statement()) false c_name sChoiceTypeName sChildTypeName, []), [])
                newFunc
            Some(IsValidEmbedded {|isValidStatement = childFnc; localVars = []; alphaFuncs = []; childErrCodes = [] |}), us
        | Some (isValidFunction)    ->
            let func =
                (*alternative's is validation statement. If the alternative has a separate function then make a call otherwise embed the code*)
                (* with the facts the check establishes (cycle b4a), as for a SEQUENCE child *)
                fun (p:CodegenScope)  ->
                    let chp = {p with accessPath = l.lg.getChChild p.accessPath c_name child.chType.isIA5String}
                    match isValidFunction.funcName with
                    | Some fncName ->
                        let fncName = validatorCallName l child.chType fncName
                        let arg = l.lg.getPointer  chp.accessPath
                        ValidationStatement (callBaseTypeFunc arg  fncName None, []), [factCall l arg fncName None]
                    | None ->
                        isValidFunction.funcBody chp, isValidFunction.postFacts chp
            let childFnc =
                let newFunc =
                    (fun (p:CodegenScope) ->
                        let localTmpVarName = ""
                        let vs, facts = func p
                        // the facts hold when the alternative is selected: the arm of the case (VfCase, funBody below)
                        let facts = factsIfChecked (vs, facts)
                        match vs with
                        | ValidationStatementTrue   (st,lv)  -> ValidationStatementTrue (choice_child presentWhenName st true c_name sChoiceTypeName sChildTypeName, lv), facts
                        | ValidationStatementFalse   (st,lv)
                        | ValidationStatement   (st,lv)
                        | ValidationStatementImplied (st,lv) -> ValidationStatement (choice_child presentWhenName st false c_name sChoiceTypeName sChildTypeName, lv), facts )
                        //| ValidationStatementTrue   (st,lv)  -> ValidationStatementTrue (choice_OptionalChild (p.arg.joined l.lg) localTmpVarName (l.lg.getAccess p.arg) presentWhenName st, lv)
                        //| ValidationStatementFalse  (st,lv)  -> ValidationStatement (choice_OptionalChild (p.arg.joined l.lg) localTmpVarName (l.lg.getAccess p.arg) presentWhenName st, lv)
                        //| ValidationStatement       (st,lv)  -> ValidationStatement (choice_OptionalChild (p.arg.joined l.lg) localTmpVarName (l.lg.getAccess p.arg) presentWhenName st, lv) )
                newFunc
            (*return new local variables, errorcodes or alphaFuncs*)
            match isValidFunction.funcName with
            | None ->
                Some(IsValidEmbedded {|isValidStatement = childFnc; localVars = isValidFunction.localVariables; alphaFuncs = isValidFunction.alphaFuncs; childErrCodes = isValidFunction.errCodes |}), us
            | Some fncName ->
                Some(IsValidProcCall {|isValidStatement = childFnc; chidIsValidFunction=isValidFunction|}), us

    let childrenContent, ns1 =  children |> Asn1Fold.foldMap (fun us child -> handleChild child us) us
    let childrenContent = childrenContent |> List.choose id
    // Coverage step 14i: when the selector can only name an alternative (Ada) and no alternative can be invalid, the
    // CHOICE cannot be invalid either (no constraint of its own): the validator calls nothing and always succeeds, and
    // the functions of inline alternatives that only it called are not emitted (as for a SEQUENCE child, 11b).
    // Otherwise a CHOICE still calls every alternative's function.
    let alternativeCannotBeInvalid (child:ChChildInfo) =
        match child.chType.isValidFunction with
        | None                                  -> true
        | Some {IsValidFunction.outcome = AlwaysValid}  -> true
        | Some {IsValidFunction.outcome = MayBeInvalid} -> false
    let noAlternativeChecked =
        match l.lg.choiceSelectorHoldsOnlyAlternatives with
        | false -> false
        | true  -> o.cons.IsEmpty && (children |> List.forall alternativeCannotBeInvalid)
    let childrenContent =
        match noAlternativeChecked with
        | false -> childrenContent
        | true  ->
            List.zip children childrenContent |>
            List.map (fun (child, z) ->
                match z, child.chType.isValidFunction with
                | IsValidProcCall c, _       -> IsValidNotCalled {|childName = l.lg.getAsn1ChChildBackendName child; chidIsValidFunction = c.chidIsValidFunction|}
                | IsValidEmbedded _, _
                | IsValidNotCalled _, _      -> z)
    let childrenErrCodes = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.childErrCodes | IsValidProcCall _ | IsValidNotCalled _ -> [])
    let alphaFuncs = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.alphaFuncs | IsValidProcCall _ | IsValidNotCalled _ -> []) //childrenContent |> List.collect(fun c -> c.alphaFuncs)
    let localVars = childrenContent |> List.collect(fun s -> match s with IsValidEmbedded c -> c.localVars | IsValidProcCall _ | IsValidNotCalled _ -> []) //childrenContent |> List.collect(fun c -> c.localVars)
    let nonEmbeddedChildrenValidFuncs =
        childrenContent |>
        List.choose(fun s ->
            match s with
            | IsValidEmbedded c  -> None
            | IsValidProcCall c  -> Some c.chidIsValidFunction
            | IsValidNotCalled c ->
                match noAlternativeChecked && not l.lg.keepsUncalledChildValidators with
                | true  -> None
                | false -> Some c.chidIsValidFunction)
    let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.ChValue) = VCBTrue
    let vcbs, ns2 =  o.cons |> Asn1Fold.foldMap(fun cs c -> choiceConstraint2ValidationCodeBlock r l t.id children valToStrFunc defOrRef  c cs) ns1
    let funBody (errCode: ErrorCode) (p:CodegenScope) =
      match noAlternativeChecked with
      | true  ->
        prependComment
            (Some (l.isvalid.validation_comment "no alternative can hold an invalid value, and the selector can only name an alternative"))
            (convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName), []
      | false ->
        // (cycle b4a: the facts of each arm, under its present-when name)
        let choice_switch_check, lv1, armFacts =
            let childrenChecks, armFacts =
                List.zip children childrenContent |>
                List.choose(fun (child, z) ->
                    let arm (vs, facts) =
                        match vs with
                        | ValidationStatementTrue st
                        | ValidationStatementFalse  st
                        | ValidationStatement       st
                        | ValidationStatementImplied st -> Some (st, (l.lg.presentWhenName (Some defOrRef) child, facts))
                    match z with
                    | IsValidNotCalled _ -> None    // only when no alternative is checked (that body is above)
                    | IsValidEmbedded c -> arm (c.isValidStatement p)
                    | IsValidProcCall c -> arm (c.isValidStatement p)) |>
                List.unzip
            let childrenChecks, lv1 = childrenChecks |> List.unzip
            //aaa |> DAstUtilFunctions.nestItems_ret l  |> Option.toList, (lv1|> List.collect id)
            let choice_switch_check =
                choice_check_children (p.accessPath.joined l.lg) (l.lg.getAccess p.accessPath) childrenChecks errCode.errCodeName

            [choice_switch_check],(lv1|> List.collect id), armFacts

        let with_component_check, lv2 =
            let a, b = convertMultipleVCBsToStatementAndSetErrorCode l p errCode vcbs |> List.unzip
            a, (b |> List.collect id)
        let facts = [VfCase {ValidatorFactCase.p = p.accessPath.joined l.lg; sAcc = l.lg.getAccess p.accessPath; alternatives = armFacts}]
        // cycle b4b: and the facts of its own WITH COMPONENTS checks (nothing when none is emitted)
        let facts =
            match with_component_check with
            | [] -> facts
            | _  -> facts @ choiceConstraintFacts r l children defOrRef o.cons p
        match orderedChecks ChoiceChecks with_component_check choice_switch_check |> DAstUtilFunctions.nestItems_ret l  with
        | None   -> convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName, []
        | Some s ->ValidationStatement (s, lv1@lv2), facts

    let errorCodeComment = o.cons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    createIsValidFunctionWithFacts r l t funBody  typeDefinition alphaFuncs localVars childrenErrCodes nonEmbeddedChildrenValidFuncs (Some errorCodeComment) ns2


/// t: the reference type; its actual type (the merged type) decides the typedef layout of a sizeable type.
/// Cycle b4a: also the facts the checks of the site constraints establish (sequenceConstraintFacts, siteSizeFacts,
/// sequenceOfElementFacts)
/// Coverage cycle g100-2: siteSizeRange = the sizes every value that reaches these checks has (referencedSizeRange:
/// elements / octets / bits, characters before the NUL); fullSizeRange when nothing is known.
let rec createReferenceTypeFunction_this_type (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (refTypeId:ReferenceToType) (refCons:Asn1AcnAst.AnyConstraint list) (siteSizeRange:UInt32 * UInt32) (typeDefinition:TypeDefinitionOrReference) (resolvedType:Asn1Type)  (us:State) : ((CodegenScope -> ValidationCodeBlock) list * (CodegenScope -> ValidatorFact list)) * State =
    let noFacts (fncs, ns) = (fncs, (fun (_:CodegenScope) -> [])), ns
    // the bounds the size of the check may skip: the length field, only on a variable-size typedef (a fixed-size one
    // has no SIZE check, Issue 46)
    let countBounds () =
        match typedefIsFixedSize r t.ActualType with
        | true  -> fullSizeRange
        | false -> siteSizeRange
    match resolvedType.Kind with
    | Sequence sq    ->
        let asn1Children = sq.children |> List.choose(fun c -> match c with Asn1Child x -> Some x | AcnChild _ -> None)
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.SeqConstraint z -> Some z | _ -> None )
        let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.SeqValue) = VCBTrue
        let fncs, ns = cons |> Asn1Fold.foldMap(fun cs c -> sequenceConstraint2ValidationCodeBlock r l refTypeId asn1Children valToStrFunc  c cs) us
        (fncs, sequenceConstraintFacts r l asn1Children cons), ns
    | ReferenceType rt    ->
        createReferenceTypeFunction_this_type r l t refTypeId refCons siteSizeRange typeDefinition rt.resolvedType  us
    | Integer rt ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.IntegerTypeConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> integerConstraint2ValidationCodeBlock r l (rt.baseInfo.intClass) c us) us |> noFacts
    | Real o ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.RealTypeConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> realConstraint2ValidationCodeBlock l o.baseInfo.acnEncodingClass c us) us |> noFacts
    | Boolean _ ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.BoolConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> booleanConstraint2ValidationCodeBlock l c us) us |> noFacts
    | OctetString oc ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.OctetStringConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> octetStringConstraint2ValidationCodeBlock r l  refTypeId oc.baseInfo (typedefIsFixedSize r t.ActualType) resolvedType.equalFunction (countBounds ()) c us) us |> noFacts
    | BitString bs ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.BitStringConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> bitStringConstraint2ValidationCodeBlock r l  refTypeId bs.baseInfo (typedefIsFixedSize r t.ActualType) resolvedType.equalFunction (countBounds ()) c us) us |> noFacts
    | IA5String st ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.IA5StringConstraint z -> Some z | _ -> None )
        // the check compares the bounded length Asn1Scc_StrLen(str, M) = min(characters before the NUL, M + 1)
        let strBounds =
            let lo, hi = siteSizeRange
            let mPlus1 = st.baseInfo.maxSize.uper + 1I
            (if BigInteger lo <= mPlus1 then lo else (if mPlus1 >= BigInteger UInt32.MaxValue then UInt32.MaxValue else uint32 mPlus1)), hi
        cons |> Asn1Fold.foldMap (fun us c -> ia5StringConstraint2ValidationCodeBlock r  l refTypeId st.baseInfo.maxSize.uper strBounds c us) us |> noFacts
    | ObjectIdentifier _ ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.ObjectIdConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> objIdConstraint2ValidationCodeBlock r l c us) us |> noFacts
    | TimeType tt   ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.TimeConstraint z -> Some z | _ -> None )
        cons |> Asn1Fold.foldMap (fun us c -> timeConstraint2ValidationCodeBlock l (l.lg.typeDef tt.baseInfo.typeDef) c us) us |> noFacts
    | NullType _    ->
        ([], (fun (_:CodegenScope) -> [])), us
    | Enumerated en  ->
        match r.args.isEnumEfficientEnabled en.baseInfo.items.Length with
        | false ->
            let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.EnumConstraint z -> Some z | _ -> None )
            let fncs, ns = cons |> Asn1Fold.foldMap (fun us c -> enumeratedConstraint2ValidationCodeBlock  l refTypeId en.baseInfo typeDefinition c us) us
            // For Python, enum types wrap their value in a .val field. The reference type's p.accessPath
            // is "self" (not "self.val"), so we must redirect the constraint check to self.val.
            let fncs =
                if l.lg.isObjectOriented then
                    fncs |> List.map (fun fnc ->
                        fun (p: CodegenScope) ->
                            fnc {p with accessPath = l.lg.adjustEnumAccessForValidation p.accessPath})
                else fncs
            (fncs, ns) |> noFacts
        | true  -> createEfficientEnumValidation r l en.baseInfo us |> noFacts
    | Choice ch ->
        let valToStrFunc (p:CodegenScope) (v:Asn1AcnAst.ChValue) = VCBTrue
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.ChoiceConstraint z -> Some z | _ -> None )
        // cycle b4b: with the facts of the site's WITH COMPONENTS (choiceConstraintFacts, the same structure as the checks)
        let fncs, ns = cons |> Asn1Fold.foldMap(fun cs c -> choiceConstraint2ValidationCodeBlock r l refTypeId ch.children valToStrFunc typeDefinition  c cs) us
        (fncs, (fun p -> choiceConstraintFacts r l ch.children typeDefinition cons p)), ns
    | SequenceOf sqo ->
        let cons = refCons |> List.choose(fun c -> match c with Asn1AcnAst.SequenceOfConstraint z -> Some z | _ -> None )
        let typedefFixed = typedefIsFixedSize r t.ActualType
        let fncs, ns = cons |> Asn1Fold.foldMap(fun cs c -> sequenceOfConstraint2ValidationCodeBlock r l refTypeId sqo.baseInfo typedefFixed sqo.childType resolvedType.equalFunction (countBounds ()) c cs) us
        (fncs, (fun p -> siteSizeFacts l typedefFixed sqo.baseInfo cons p @ sequenceOfElementFacts r l sqo.baseInfo sqo.childType cons p)), ns


/// Issue 184: an extension marker with additions (rangeAdd) / any extension marker (rangeRoot) in a range constraint.
let rec private rangeAdd (c:RangeTypeConstraint<'a,'b>) =
    match c with
    | RangeRootConstraint2 _                                                -> true
    | RangeRootConstraint (_, a) | RangeAllExceptConstraint (_, a)          -> rangeAdd a
    | RangeUnionConstraint (_, a, b, _) | RangeIntersectionConstraint (_, a, b)
    | RangeExceptConstraint (_, a, b)                                       -> rangeAdd a || rangeAdd b
    | RangeSingleValueConstraint _ | RangeConstraint _
    | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _                 -> false
let rec private rangeRoot (c:RangeTypeConstraint<'a,'b>) =
    match c with
    | RangeRootConstraint _ | RangeRootConstraint2 _                        -> true
    | RangeAllExceptConstraint (_, a)                                       -> rangeRoot a
    | RangeUnionConstraint (_, a, b, _) | RangeIntersectionConstraint (_, a, b)
    | RangeExceptConstraint (_, a, b)                                       -> rangeRoot a || rangeRoot b
    | RangeSingleValueConstraint _ | RangeConstraint _
    | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _                 -> false
/// Issue 184 (X.680 46.8, G.4.2.3): constraints applied at a reference site discard the extension additions of the
/// referenced type (its last constraint), so the values of the site are the site's constraints applied to the referenced
/// type's ROOT. The referenced type's validator accepts its additions (T0 ::= INTEGER (0..10, ..., -3): -3), while the
/// encoder of the site uses the merged type, whose constraints are the roots (AcnCreateFromAntlr.serialRoots): the site
/// checks that root itself. Returns the root (taken from the merged type) when the referenced type's last constraint has
/// extension additions and the merged one has none left (a string type with a FROM with additions of its own keeps them:
/// AcnCreateFromAntlr.strSerialRoots). referencedActual: the merged type of the referenced type assignment, whose last
/// constraint can be the one of any link of the chain (S3 ::= T0 (0..5, ..., 6..7), S5 ::= S3 (1..6): 0..5, Issue 300).
let private discardedAdditionsRootOf (referencedActual:Asn1AcnAst.Asn1TypeKind) (mergedActual:Asn1AcnAst.Asn1TypeKind) (siteCons:Asn1AcnAst.AnyConstraint list) : Asn1AcnAst.AnyConstraint list =
    // add = true: an extension marker with additions anywhere; add = false: any extension marker anywhere
    let rec sizeExt (add:bool) (c:SizableTypeConstraint<'v>) =
        match c with
        | SizeRootConstraint2 _                                                 -> true
        | SizeRootConstraint (_, a)                                             -> not add || sizeExt add a
        | SizeAllExceptConstraint (_, a)                                        -> sizeExt add a
        | SizeUnionConstraint (_, a, b, _) | SizeIntersectionConstraint (_, a, b)
        | SizeExceptConstraint (_, a, b)                                        -> sizeExt add a || sizeExt add b
        | SizeConstraint (_, x)                                                 -> if add then rangeAdd x else rangeRoot x
        | SizeSingleValueConstraint _                                           -> false
    let rec strExt (add:bool) (c:IA5StringConstraint) =
        match c with
        | StrRootConstraint2 _                                                  -> true
        | StrRootConstraint (_, a)                                              -> not add || strExt add a
        | StrAllExceptConstraint (_, a)                                         -> strExt add a
        | StrUnionConstraint (_, a, b, _) | StrIntersectionConstraint (_, a, b)
        | StrExceptConstraint (_, a, b)                                         -> strExt add a || strExt add b
        | StrSizeConstraint (_, x)                                              -> if add then rangeAdd x else rangeRoot x
        | AlphabetConstraint (_, x)                                             -> if add then rangeAdd x else rangeRoot x
        | StrSingleValueConstraint _                                            -> false
    let rec seqOfExt (add:bool) (c:SequenceOfConstraint) =
        match c with
        | SeqOfSizeRootConstraint2 _                                            -> true
        | SeqOfSizeRootConstraint (_, a)                                        -> not add || seqOfExt add a
        | SeqOfSizeAllExceptConstraint (_, a)                                   -> seqOfExt add a
        | SeqOfSizeUnionConstraint (_, a, b, _) | SeqOfSizeIntersectionConstraint (_, a, b)
        | SeqOfSizeExceptConstraint (_, a, b)                                   -> seqOfExt add a || seqOfExt add b
        | SeqOfSizeConstraint (_, x)                                            -> if add then rangeAdd x else rangeRoot x
        | SeqOfSizeSingleValueConstraint _ | SeqOfSeqWithComponentConstraint _  -> false
    // the stripped twin of the referenced type's last constraint: same position in the merged list (the merged list is
    // the referenced type's constraints followed by the site's)
    let pick (hasAdditions: 'c -> bool) (hasRoot: 'c -> bool) (wrap: 'c -> AnyConstraint) (refCons: 'c list) (merged: 'c list) =
        match List.tryLast refCons with
        | Some last when hasAdditions last && merged.Length > refCons.Length ->
            let x = merged.[refCons.Length - 1]
            match hasRoot x with
            | true  -> []
            | false -> [wrap x]
        | Some _ | None -> []
    match siteCons with
    | [] -> []
    | _  ->
        match referencedActual, mergedActual with
        | Asn1AcnAst.Integer a, Asn1AcnAst.Integer m          -> pick rangeAdd rangeRoot IntegerTypeConstraint a.cons m.cons
        | Asn1AcnAst.Real a, Asn1AcnAst.Real m                -> pick rangeAdd rangeRoot RealTypeConstraint a.cons m.cons
        | Asn1AcnAst.IA5String a, Asn1AcnAst.IA5String m
        | Asn1AcnAst.NumericString a, Asn1AcnAst.NumericString m -> pick (strExt true) (strExt false) IA5StringConstraint a.cons m.cons
        | Asn1AcnAst.OctetString a, Asn1AcnAst.OctetString m  -> pick (sizeExt true) (sizeExt false) OctetStringConstraint a.cons m.cons
        | Asn1AcnAst.BitString a, Asn1AcnAst.BitString m      -> pick (sizeExt true) (sizeExt false) BitStringConstraint a.cons m.cons
        | Asn1AcnAst.SequenceOf a, Asn1AcnAst.SequenceOf m    -> pick (seqOfExt true) (seqOfExt false) SequenceOfConstraint a.cons m.cons
        | _                             -> []

/// Cycle 15p: the checks of a reference site's own constraints, in the order its validator makes them (after the call of
/// the referenced validator, one error code): the discarded root of the referenced type's extension additions, then the
/// site's constraints. Shared by the validator and the 11c site tests (which must know the first check to reject).
let siteCheckList (referencedActual:Asn1AcnAst.Asn1TypeKind) (mergedActual:Asn1AcnAst.Asn1TypeKind) (siteCons:Asn1AcnAst.AnyConstraint list) : Asn1AcnAst.AnyConstraint list =
    discardedAdditionsRootOf referencedActual mergedActual siteCons @ siteCons

let private intersectSizeRanges ((a1:UInt32), (b1:UInt32)) ((a2:UInt32), (b2:UInt32)) = (max a1 a2, min b1 b2)

/// Coverage cycle g100-2: the sizes a SIZE range constraint admits, as the inclusive hull its check compares against;
/// strict: a range with inclusive bounds, one value, or their intersection; anything else (union, EXCEPT, an extension
/// marker, an exclusive bound) gives fullSizeRange (nothing known).
let rec private sizeRangeHull (c:PosIntTypeConstraint) : UInt32 * UInt32 =
    match c with
    | RangeConstraint (_, a, b, true, true)             -> (a, b)
    | RangeConstraint_val_MAX (_, a, true)              -> (a, UInt32.MaxValue)
    | RangeConstraint_MIN_val (_, b, true)              -> (UInt32.MinValue, b)
    | RangeSingleValueConstraint (_, v)                 -> (v, v)
    | RangeIntersectionConstraint (_, x, y)             -> intersectSizeRanges (sizeRangeHull x) (sizeRangeHull y)
    | RangeConstraint _ | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _
    | RangeUnionConstraint _ | RangeAllExceptConstraint _ | RangeExceptConstraint _
    | RangeRootConstraint _ | RangeRootConstraint2 _    -> fullSizeRange

let rec private sizableSizeHull (c:SizableTypeConstraint<'v>) : UInt32 * UInt32 =
    match c with
    | SizeConstraint (_, x)                             -> sizeRangeHull x
    | SizeIntersectionConstraint (_, x, y)              -> intersectSizeRanges (sizableSizeHull x) (sizableSizeHull y)
    | SizeUnionConstraint _ | SizeAllExceptConstraint _ | SizeExceptConstraint _
    | SizeRootConstraint _ | SizeRootConstraint2 _ | SizeSingleValueConstraint _ -> fullSizeRange

let rec private stringSizeHull (c:IA5StringConstraint) : UInt32 * UInt32 =
    match c with
    | StrSizeConstraint (_, x)                          -> sizeRangeHull x
    | StrIntersectionConstraint (_, x, y)               -> intersectSizeRanges (stringSizeHull x) (stringSizeHull y)
    | AlphabetConstraint _                              -> fullSizeRange    // no SIZE: nothing about the length
    | StrUnionConstraint _ | StrAllExceptConstraint _ | StrExceptConstraint _
    | StrRootConstraint _ | StrRootConstraint2 _ | StrSingleValueConstraint _ -> fullSizeRange

let rec private seqOfSizeHull (c:SequenceOfConstraint) : UInt32 * UInt32 =
    match c with
    | SeqOfSizeConstraint (_, x)                        -> sizeRangeHull x
    | SeqOfSizeIntersectionConstraint (_, x, y)         -> intersectSizeRanges (seqOfSizeHull x) (seqOfSizeHull y)
    | SeqOfSeqWithComponentConstraint _                 -> fullSizeRange    // the elements, not the size
    | SeqOfSizeUnionConstraint _ | SeqOfSizeAllExceptConstraint _ | SeqOfSizeExceptConstraint _
    | SeqOfSizeRootConstraint _ | SeqOfSizeRootConstraint2 _ | SeqOfSizeSingleValueConstraint _ -> fullSizeRange

/// Coverage cycle g100-2: the sizes every value accepted by the validator of the type assignment modName.tasName has
/// (inclusive; elements / octets / bits, or the characters before the terminating NUL of a string); fullSizeRange when
/// nothing is known. Only from SIZE checks that validator makes on the value (sizeRangeHull shapes, conjunctions of the
/// constraint list): on a variable-size typedef (a fixed-size one has no SIZE check, Issue 46); for a string, the check
/// compares Asn1Scc_StrLen(str, M) = min(length, M + 1), so lo <= it gives length >= lo, and it <= hi gives length <= hi
/// only when hi <= M. A reference type assignment's validator calls its referenced validator first (or does not, when
/// that one accepts every value) and then checks its own constraints: the intersection of both.
let rec private referencedSizeRange (r:Asn1AcnAst.AstRoot) (modName:StringLoc) (tasName:StringLoc) : UInt32 * UInt32 =
    let tas = (r.GetModuleByName modName).GetTypeAssignmentByName tasName r
    let t = tas.Type
    let ofList hull cons = cons |> List.fold (fun acc c -> intersectSizeRanges acc (hull c)) fullSizeRange
    let ofString (maxChars:BigInteger) (lo, hi) = (lo, (if BigInteger (hi:UInt32) <= maxChars then hi else UInt32.MaxValue))
    // the typedef layout as the validator of that layer asks it: the type's own (createOctetStringFunction & al.:
    // typedefIsFixedSize r t), a reference's merged type (createReferenceTypeFunction_this_type: t.ActualType)
    let layoutType =
        match t.Kind with
        | Asn1AcnAst.ReferenceType _ -> t.ActualType
        | _                          -> t
    let ofCount (cons: 'c list) hull =
        match typedefIsFixedSize r layoutType with
        | true  -> fullSizeRange
        | false -> ofList hull cons
    match t.Kind with
    | Asn1AcnAst.ReferenceType rt ->
        let baseRange = referencedSizeRange r rt.modName rt.tasName
        let ownRange =
            match t.ActualType.Kind with
            | Asn1AcnAst.IA5String m | Asn1AcnAst.NumericString m ->
                rt.refCons |> List.choose (fun c -> match c with Asn1AcnAst.IA5StringConstraint z -> Some z | _ -> None) |> ofList stringSizeHull |> ofString m.maxSize.uper
            | Asn1AcnAst.OctetString _ -> ofCount (rt.refCons |> List.choose (fun c -> match c with Asn1AcnAst.OctetStringConstraint z -> Some z | _ -> None)) sizableSizeHull
            | Asn1AcnAst.BitString _   -> ofCount (rt.refCons |> List.choose (fun c -> match c with Asn1AcnAst.BitStringConstraint z -> Some z | _ -> None)) sizableSizeHull
            | Asn1AcnAst.SequenceOf _  -> ofCount (rt.refCons |> List.choose (fun c -> match c with Asn1AcnAst.SequenceOfConstraint z -> Some z | _ -> None)) seqOfSizeHull
            | _                        -> fullSizeRange
        intersectSizeRanges baseRange ownRange
    | Asn1AcnAst.IA5String o | Asn1AcnAst.NumericString o -> o.cons |> ofList stringSizeHull |> ofString o.maxSize.uper
    | Asn1AcnAst.OctetString o -> ofCount o.cons sizableSizeHull
    | Asn1AcnAst.BitString o   -> ofCount o.cons sizableSizeHull
    | Asn1AcnAst.SequenceOf o  -> ofCount o.cons seqOfSizeHull
    | _                        -> fullSizeRange

let createReferenceTypeFunction (r:Asn1AcnAst.AstRoot) (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) (typeDefinition:TypeDefinitionOrReference) (resolvedType:Asn1Type)  (us:State)  =
    let callBaseTypeFunc = l.isvalid.call_base_type_func
    let callSuperclassFunc = l.isvalid.call_superclass_func
    let referencedTas = (r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r
    let siteCons = siteCheckList referencedTas.Type.ActualType.Kind t.ActualType.Kind o.refCons

    let moduleName, typeDefinitionName, typeDefinitionName0 =
        match typeDefinition with
        | ReferenceToExistingDefinition refToExist   ->
            match refToExist.programUnit with
            | Some md -> md, refToExist.typedefName, refToExist.typedefName
            | None    -> ToC t.id.ModName, refToExist.typedefName, refToExist.typedefName
        | TypeDefinition                tdDef        ->
            match tdDef.baseType with
            | None ->
                let tasTypeDef = l.lg.getTypeDefinition ((r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r).Type.FT_TypeDefinition
                tasTypeDef.programUnit, tdDef.typedefName, tasTypeDef.typeName
            | Some refToExist ->
                match refToExist.programUnit with
                | Some md -> md, refToExist.typedefName, refToExist.typedefName
                | None    -> ToC t.id.ModName, refToExist.typedefName, refToExist.typedefName
    let soTypeCasting =
        let actType = Asn1AcnAstUtilFunctions.GetActualTypeByName r o.modName o.tasName
        match t.ActualType.Kind, actType.Kind with
        | Asn1AcnAst.Integer o,  Asn1AcnAst.Integer res ->
            match o.intClass = res.intClass with
            | true -> None
            | false -> Some typeDefinitionName
        | _         -> None

    let baseTypeDefinitionName: string = getBaseTypeDefName l typeDefinitionName0 moduleName t o
    let rec containsSubtypeConstraints (resolved:Asn1AcnAst.Asn1Type) =
        match resolved.Kind with
        | Asn1AcnAst.ReferenceType refType ->
            refType.refCons.Length > 0 || containsSubtypeConstraints refType.resolvedType
        | _ -> false
    let checkedTypeDefinitionName =
        // A referenced subtype with constraints of its own (e.g. ActiveDataRecord ::=
        // DataRecord (WITH COMPONENTS {...})) can share the base type's typedef, so the
        // typedef name would call the base type's validator and skip those constraints.
        // Call the validator of the referenced type assignment instead (also for CONTAINING,
        // which has the base type's layout).
        // The name comes from the type assignment's own type definition (C renames types
        // that exist in several modules, e.g. T_MOD_C_Sub).
        if containsSubtypeConstraints o.resolvedType then
            let tas = (r.GetModuleByName o.modName).GetTypeAssignmentByName o.tasName r
            let tasTypeDef = l.lg.getTypeDefinition tas.Type.FT_TypeDefinition
            if l.lg.hasModules && ToC t.id.ModName <> tasTypeDef.programUnit then
                // Qualify with the language's cross-module function prefix: it is
                // "<mod>." for Ada/C, but Rust functions live in the body module
                // and must be reached as "crate::<mod>::" (a bare "DV." is not a
                // Rust path and fails to compile with E0425).
                l.lg.constructCrossModuleFuncPrefix tasTypeDef.programUnit + tasTypeDef.typeName
            else tasTypeDef.typeName
        else baseTypeDefinitionName
    let baseFncName = l.lg.constructReferenceFuncName checkedTypeDefinitionName "" (l.isvalid.methodNameSuffix())

    // coverage step 11b: the referenced type's function always succeeds, so it is not called. Only without
    // constraints at the reference site: with them resolvedType is the narrower merged type (e.g. a fixed SIZE),
    // whose outcome says nothing about the called function of the wider referenced type.
    // Coverage step 14p: first the outcome of the function the reference calls (State.validatorOutcomes; sortTypes
    // creates referenced type assignments first). The copy of the referenced type at a site with ids of its own (ACN
    // arguments, CONTAINING) has inline children whose typedefs are references to the type assignment's, so the 11b
    // rules do not see the ranges they enforce and the copy is MayBeInvalid while the called function is AlwaysValid.
    // The site's own constraints (vcbs) are still checked below.
    let calledFunctionOutcome = us.validatorOutcomes.TryFind (DAstUtilFunctions.encodeCallKey l t.id.ModName baseFncName)
    let referencedNotCalled =
        match resolvedType.isValidFunction, calledFunctionOutcome with
        | Some _, Some AlwaysValid       -> true
        | Some rf, (Some MayBeInvalid | None) -> rf.outcome = AlwaysValid && o.refCons.IsEmpty && not (containsSubtypeConstraints o.resolvedType)
        | None, _                        -> false
    // Coverage cycle g100-2: the site's checks run only after the referenced validator succeeded (funBody: the call,
    // then the checks nested under its success), so a SIZE bound that validator already checks is TRUE on every value
    // they see and is not compared again (the truth value of every check, so the accepted values and error codes, stay
    // the same). Not when the referenced validator is not called.
    let siteSizeRange =
        match l.lg.validatorDropsImpliedSiteSizeBounds, resolvedType.isValidFunction, referencedNotCalled, siteCons with
        | true, Some _, false, _::_ -> referencedSizeRange r o.modName o.tasName
        | true, Some _, false, []
        | true, Some _, true, _
        | true, None, _, _
        | false, _, _, _            -> fullSizeRange
    let (vcbs, siteFacts),us1 = createReferenceTypeFunction_this_type r l t t.id siteCons siteSizeRange typeDefinition resolvedType us
    // the same checks with every bound compared: a comment where they differ (a comparison is omitted)
    let vcbsAllBounds =
        match siteSizeRange = fullSizeRange with
        | true  -> None
        | false -> Some (createReferenceTypeFunction_this_type r l t t.id siteCons fullSizeRange typeDefinition resolvedType us |> fst |> fst)
    let us = us1
    // Coverage step 14p: an INTEGER reference with constraints of its own (MyPDU ::= T1 (0 .. 100)) declares the
    // subtype `range a .. b` of the merged uPER range (DAstTypeDefinition.createInteger_u); when every constraint at the
    // site is one interval, the range holds them all (the merged range is their intersection with the base's), so
    // with the typedefs enforcing ranges (Ada) the check becomes a pragma Assert, as 11b does for a type's own range.
    let siteRangeEnforced =
        match l.lg.typedefConstraintModel, typeDefinition, t.ActualType.Kind with
        | TypedefsEnforceRanges, TypeDefinition _, Asn1AcnAst.Integer io ->
            let intCons = o.refCons |> List.choose (fun c -> match c with Asn1AcnAst.IntegerTypeConstraint z -> Some z | _ -> None)
            let declaresRange =
                match io.uperRange with
                | Concrete _ | NegInf _     -> true
                | PosInf a                  -> a <> 0I      // `range 0 .. MAX` declares no range (createInteger)
                | Full                      -> false
            declaresRange && not intCons.IsEmpty && intCons.Length = o.refCons.Length &&
                intCons |> List.forall (rangeIsOneInterval (fun x -> x + 1I) (fun x -> x - 1I))
        | TypedefsAreBaseTypes, _, _
        | TypedefsEnforceRanges, ReferenceToExistingDefinition _, _
        | TypedefsEnforceRanges, TypeDefinition _, _ -> false
    let ns =
        // the call is registered only when it is made (else the referenced function would be emitted as dead
        // code when nothing else calls it); Scala's ACN encoders of OPTIONAL children call it anyway
        match resolvedType.isValidFunction, referencedNotCalled && not l.lg.keepsUncalledChildValidators with
        | Some _, false ->
            match t.id.topLevelTas with
            | None -> us
            | Some tasInfo ->
                let caller = {Caller.typeId = tasInfo; funcType=IsValidFunctionType}
                let callee = {Callee.typeId = {TypeAssignmentInfo.modName = o.modName.Value; tasName=o.tasName.Value} ; funcType=IsValidFunctionType}
                addFunctionCallToState us caller callee
        | Some _, true
        | None, _      -> us
    // coverage step 14q (Q3 b): the function this site's validation calls, so that an encoder of the site may call the
    // referenced encoder's body (without its validation) only when that validation is the one done here
    let ns =
        match resolvedType.isValidFunction, referencedNotCalled with
        | Some _, false -> {ns with siteValidatorCalls = ns.siteValidatorCalls.Add (t.id.AsString, DAstUtilFunctions.encodeCallKey l t.id.ModName baseFncName)}
        | Some _, true
        | None, _       -> ns
    let errorCodeComment0 = o.refCons |> List.map(fun z -> z.ASN1) |> Seq.StrJoin ""
    let funBody (errCode: ErrorCode) (p:CodegenScope) =
        let with_component_check, lv2 =
            convertMultipleVCBsToStatementAndSetErrorCode l p errCode vcbs |>
            List.unzip
        // cycle b4a: the facts the checks of the site constraints establish (nothing when none is emitted)
        let constraintFacts =
            match with_component_check with
            | [] -> []
            | _  -> siteFacts p

        match resolvedType.isValidFunction with
        | Some _ when referencedNotCalled && siteRangeEnforced && (impliedCheck l vcbs errorCodeComment0 p).IsSome ->
            let comment = l.isvalid.validation_comment "the referenced type is not checked: it cannot hold an invalid value"
            let st = (impliedCheck l vcbs errorCodeComment0 p).Value
            ValidationStatementImplied (comment + "\n" + st + "\n" + l.isvalid.convertVCBTRUEToStatementAndUpdateErrCode (), []), []
        | Some _ when referencedNotCalled ->
            let comment = l.isvalid.validation_comment "the referenced type is not checked: it cannot hold an invalid value"
            match (with_component_check) |> DAstUtilFunctions.nestItems_ret l  with
            | None   -> prependComment (Some comment) (convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName), []
            | Some s -> ValidationStatement (comment + "\n" + s, (lv2 |>List.collect id)), constraintFacts
        | Some _    ->
            // cycle b4a: the referenced validator's success on the whole value (the call made first)
            let funcBodyContent, callFacts =
              match p.accessPath.selectionType with
              | ByPointer -> callSuperclassFunc (l.lg.getParamValue t p.accessPath Encode) baseFncName soTypeCasting, []
              | _ ->
                  let pp = (l.lg.getParamValue t p.accessPath Encode)
                  match pp with
                  | "self" -> callSuperclassFunc (l.lg.getParamValue t p.accessPath Encode) baseFncName soTypeCasting, []
                  | _ -> callBaseTypeFunc pp baseFncName soTypeCasting, [factCall l pp baseFncName soTypeCasting]
                  
            // coverage cycle g100-2: the comment on SIZE bounds not compared again (siteSizeRange)
            let omittedBoundsComment =
                match vcbsAllBounds with
                | None -> None
                | Some allBounds ->
                    let withAllBounds = convertMultipleVCBsToStatementAndSetErrorCode l p errCode allBounds |> List.map fst
                    match withAllBounds = with_component_check with
                    | true  -> None
                    | false -> Some (l.isvalid.validation_comment "SIZE bounds that the referenced type's validator, called above, already checks are not compared again")
            let items =
                match omittedBoundsComment, with_component_check with
                | None, _                   -> funcBodyContent::with_component_check
                | Some sComment, []         -> [funcBodyContent + "\n" + sComment]
                | Some sComment, st1::rest  -> funcBodyContent :: (sComment + "\n" + st1) :: rest
            match items |> DAstUtilFunctions.nestItems_ret l  with
            | None   -> convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName, []
            | Some s ->ValidationStatement (s, (lv2 |>List.collect id)), callFacts @ constraintFacts
        | None      ->
            match (with_component_check) |> DAstUtilFunctions.nestItems_ret l  with
            | None   -> convertVCBToStatementAndAssignedErrCode l VCBTrue errCode.errCodeName, []
            | Some s ->ValidationStatement (s, (lv2 |>List.collect id)), constraintFacts

    let ret, ns = createIsValidFunctionWithFacts r l t funBody  typeDefinition [] [] [] [] (Some errorCodeComment0) ns
    // cycle b4: the function of a reference type assignment calls the referenced validator first, on its whole value (the
    // site constraints are nested under its success: funBody above), so its success implies that validator's success
    let ns =
        match ret, resolvedType.isValidFunction, referencedNotCalled with
        | Some {funcName = Some fn}, Some _, false ->
            let ownKey = DAstUtilFunctions.encodeCallKey l t.id.ModName fn
            {ns with validatorSameValueCalls = ns.validatorSameValueCalls.Add (ownKey, DAstUtilFunctions.encodeCallKey l t.id.ModName baseFncName)}
        | Some {funcName = Some _}, Some _, true
        | Some {funcName = Some _}, None, _
        | Some {funcName = None}, _, _
        | None, _, _ -> ns
    ret, ns




// ASN1SCC-COV-012 (cycle g101-a, Docs/statement-coverage-exemptions.md): an encoder arm for a value that the validation at
// the entry of the encoder rejects. The proof is checked on the generated code by v4Tests/coverage/classifyStatements.py
// (cov012_ada); the backend decides only where to emit the region.
let cov012Justification = "ASN1SCC-COV-012: the validation at the entry of the encoder rejects this value, see Docs/statement-coverage-exemptions.md"

/// The exemption of an encoder arm that the value's entry validation rejects, for the backends whose encoders all validate
/// at their entry (ILangGeneric.encoderArmsRejectedByEntryValidation). The arm's selector (path) must be a component of the
/// encoder's value parameter outside any SEQUENCE OF (the classifier does not follow the loop index of an element, which
/// the validators check in a loop of their own). Never inside an --acn-v2 specialised function: its body has no entry
/// validation and is reached through its callers (State.inSpecialisedBody; Fable review F2).
let entryValidationArmExemption (l:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (path:AccessPath) (inSpecialisedBody:bool) =
    let componentOfValue = path.SequenceOfLevel = 0 && path.rootId = (l.lg.getParamType t Encode).accessPath.rootId
    match l.lg.encoderArmsRejectedByEntryValidation, inSpecialisedBody, componentOfValue with
    | true, false, true -> Some cov012Justification
    | true, false, false
    | true, true, _
    | false, _, _       -> None

/// Cycle g101-a r1 (Codex #3): whether the constraint `c` of an enclosing SEQUENCE / CHOICE rejects every value whose
/// component at `path` (ASN.1 names from that type down to the ENUMERATED) holds `item`, evaluated as the validator
/// evaluates it with everything else unknown: a union (and extension additions, con_root2) rejects when both sides do,
/// an intersection when one side does, EXCEPT when its left side does; WITH COMPONENTS follows the inner constraints
/// down the path (an ENUMERATED constraint as Asn1Fold.isValidValueGeneric); anything else rejects nothing.
let rec private enclosingConsRejects<'v> (path: string list) (item: Asn1AcnAst.NamedItem) (c: Asn1AcnAst.SeqOrChoiceConstraint<'v>) : bool =
    match c with
    | Asn1AcnAst.SeqOrChUnionConstraint (_, a, b, _)
    | Asn1AcnAst.SeqOrChRootConstraint2 (_, a, b)       -> enclosingConsRejects path item a && enclosingConsRejects path item b
    | Asn1AcnAst.SeqOrChIntersectionConstraint (_, a, b) -> enclosingConsRejects path item a || enclosingConsRejects path item b
    | Asn1AcnAst.SeqOrChExceptConstraint (_, a, _)
    | Asn1AcnAst.SeqOrChRootConstraint (_, a)           -> enclosingConsRejects path item a
    | Asn1AcnAst.SeqOrChAllExceptConstraint _
    | Asn1AcnAst.SeqOrChSingleValueConstraint _         -> false
    | Asn1AcnAst.SeqOrChWithComponentsConstraint (_, named) ->
        match path with
        | []            -> false
        | name :: rest  ->
            match named |> List.tryFind (fun nc -> nc.Name.Value = name) |> Option.bind (fun nc -> nc.Constraint), rest with
            | Some (Asn1AcnAst.EnumConstraint ec), []       -> not (Asn1Fold.isValidValueGeneric [ec] (fun a (b:Asn1AcnAst.NamedItem) -> a = b.Name.Value) item)
            | Some (Asn1AcnAst.SeqConstraint sc), _ :: _    -> sc |> enclosingConsRejects rest item
            | Some (Asn1AcnAst.ChoiceConstraint cc), _ :: _ -> cc |> enclosingConsRejects rest item
            | _                                             -> false

/// The ASN.1 name of the component of `parent` that is `node` (directly, or a reference whose resolved type it is).
let private componentName (parent:Asn1AcnAst.Asn1Type) (node:Asn1AcnAst.Asn1Type) =
    let isNode (ct:Asn1AcnAst.Asn1Type) =
        ct.id = node.id ||
        match ct.Kind with
        | Asn1AcnAst.ReferenceType rf -> rf.resolvedType.id = node.id
        | _                           -> false
    match parent.Kind with
    | Asn1AcnAst.Sequence sq ->
        sq.children |> List.tryPick (fun c ->
            match c with
            | Asn1AcnAst.Asn1Child ac when isNode ac.Type -> Some ac.Name.Value
            | Asn1AcnAst.Asn1Child _
            | Asn1AcnAst.AcnChild _                       -> None)
    | Asn1AcnAst.Choice ch -> ch.children |> List.tryPick (fun c -> match isNode c.Type with true -> Some c.Name.Value | false -> None)
    | _                    -> None

/// Whether a constraint of an enclosing SEQUENCE / CHOICE of the encoding (NestingScope.parents, innermost first, up to the
/// type assignment whose encoder holds the arm: their constraints are checked by its validator) rejects `item` at `node`.
/// The walk stops at the first parent it cannot follow (fewer exemptions, never a wrong one).
let private enclosingTypesReject (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list) (node:Asn1AcnAst.Asn1Type) (item:Asn1AcnAst.NamedItem) =
    let rec walk (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list) (below:Asn1AcnAst.Asn1Type) (path: string list) =
        match parents with
        | [] -> false
        | (_, parent) :: rest ->
            match componentName parent below with
            | None      -> false
            | Some name ->
                let path = name :: path
                let rejects =
                    match parent.Kind with
                    | Asn1AcnAst.Sequence sq -> (sq.cons @ sq.withcons) |> List.exists (enclosingConsRejects path item)
                    | Asn1AcnAst.Choice ch   -> (ch.cons @ ch.withcons) |> List.exists (enclosingConsRejects path item)
                    | _                      -> false
                rejects || walk rest parent path
    walk parents node []

/// ASN1SCC-COV-012 for the item arms of the encoding of an ASN.1 ENUMERATED: the items the node's own constraints exclude
/// (cons @ withcons, and the constraints of the enclosing types, enclosingTypesReject: the type's constraints and the top-level WITH COMPONENTS of its parents, evaluated as the validators
/// do, Asn1Fold.isValidValueGeneric; not validItems, which ignores withcons; Fable review F3). Only for the encoding of a
/// component of the encoded value: an ACN-inserted ENUMERATED field takes its value from its dependency and no validator
/// checks it (the callers pass no exemption; Fable review F1).
let excludedItemArmExemption (l:LanguageMacros) (codec:Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (path:AccessPath) (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list) (inSpecialisedBody:bool) : Asn1AcnAst.NamedItem -> string option =
    match codec, entryValidationArmExemption l t path inSpecialisedBody with
    | Encode, Some sJustification ->
        let permitted =
            o.items |>
            List.filter (Asn1Fold.isValidValueGeneric (o.cons @ o.withcons) (fun a (b:Asn1AcnAst.NamedItem) -> a = b.Name.Value)) |>
            List.map (fun it -> it.Name.Value) |> Set.ofList
        fun it ->
            // cycle g101-a r1 (Codex #3): also the unions / intersections of WITH COMPONENTS of the enclosing types, which
            // stay in their cons (only top-level WITH COMPONENTS are pushed into withcons)
            match permitted.Contains it.Name.Value && not (enclosingTypesReject parents t it) with
            | true  -> None
            | false -> Some sJustification
    | Encode, None
    | Decode, _     -> fun _ -> None

// Cycle g101-a r2 (Fable design, entry-only): an ASN1SCC-COV-012 region stays only in the encoding without validation
// `<T>_[ACN_]Encode_Body_aux` of a type assignment whose name has exactly one use besides its declaration, its body and
// its `end`: the call in its own `<T>_[ACN_]Encode_aux`, directly inside `result := <T>_IsConstraintValid(val); if
// result.Success then`. The proof then needs only that wrapper and T's own validator (classifyStatements.cov012_ada
// checks the same text). Decided on the final text of the package body, where every call is visible (a body that
// another encoder of the package calls by name, through DAstUtilFunctions.encodeCallTarget or otherwise, keeps no
// region), so no State path can lose a caller.
let private cov012On = "pragma Annotate (Xcov, Exempt_On, \"" + cov012Justification.Split(':').[0] + ":"
let private cov012Off = " pragma Annotate (Xcov, Exempt_Off);"

let private adaCode (line:string) =
    match line.IndexOf "--" with
    | -1 -> line
    | i  -> line.Substring(0, i)

/// [(header index, end index, name)] of the procedure bodies (`procedure X(...)` then `is`, up to `end X;`).
let private adaProcedureBodies (lines:string[]) =
    let header = System.Text.RegularExpressions.Regex(@"^procedure\s+(\w+)\s*\(.*\)\s*$", System.Text.RegularExpressions.RegexOptions.IgnoreCase)
    [ for i in 0 .. lines.Length - 2 do
        let m = header.Match(adaCode lines.[i])
        if m.Success && (adaCode lines.[i + 1]).Trim().ToLower() = "is" then
            let name = m.Groups.[1].Value
            let endRx = System.Text.RegularExpressions.Regex(@"^\s*end\s+" + System.Text.RegularExpressions.Regex.Escape name + @"\s*;", System.Text.RegularExpressions.RegexOptions.IgnoreCase)
            match [i + 1 .. lines.Length - 1] |> List.tryFind (fun j -> endRx.IsMatch lines.[j]) with
            | Some j -> yield (i, j, name)
            | None   -> () ]

/// Whether the body `name` is entry-only in the package body `lines` (see above).
let private cov012EntryOnly (lines:string[]) (bodies:(int * int * string) list) (name:string) =
    let rxOpt = System.Text.RegularExpressions.RegexOptions.IgnoreCase
    let suffix =
        [ "_ACN_Encode_Body_aux"; "_Encode_Body_aux" ] |>
        List.tryFind (fun s -> name.EndsWith(s, StringComparison.OrdinalIgnoreCase))
    match suffix with
    | None -> false
    | Some s ->
        let tName = name.Substring(0, name.Length - s.Length)
        let wrapper = name.Substring(0, name.Length - "_Body_aux".Length) + "_aux"
        let esc = System.Text.RegularExpressions.Regex.Escape
        let useRx = System.Text.RegularExpressions.Regex(@"(?<!\w)" + esc name + @"\b", rxOpt)
        let ownRx = System.Text.RegularExpressions.Regex(@"^\s*(procedure\s+" + esc name + @"\s*(\(|$)|end\s+" + esc name + @"\s*;)", rxOpt)
        let uses =
            [ for i in 0 .. lines.Length - 1 do
                let code = adaCode lines.[i]
                if useRx.IsMatch code && not (ownRx.IsMatch code && not (code.ToLower().Contains "renames")) then yield i ]
        match uses, bodies |> List.tryFind (fun (_, _, n) -> String.Equals(n, wrapper, StringComparison.OrdinalIgnoreCase)) with
        | [u], Some (h, e, _) when h < u && u < e ->
            let statements =
                lines.[h + 2 .. e - 1] |> Array.map (fun l -> (adaCode l).Trim()) |> Array.filter (fun l -> l <> "") |> Array.toList
            let shape =
                [ @"^begin$"
                  @"^result\s*:=\s*" + esc (tName + "_IsConstraintValid") + @"\s*\(\s*val\s*\)\s*;$"
                  @"^if\s+result\.Success\s+then$"
                  @"^" + esc name + @"\s*\(\s*val\s*,\s*bs\s*,\s*result\s*\)\s*;$"
                  @"^end\s+if\s*;$" ]
            statements.Length = shape.Length &&
            List.forall2 (fun (st:string) (rx:string) -> System.Text.RegularExpressions.Regex.IsMatch(st, rx, rxOpt)) statements shape
        | _ -> false

/// The package body text with the ASN1SCC-COV-012 regions outside entry-only encoder bodies removed (each region: its
/// Exempt_On and the next Exempt_Off; the lines become the text the templates print without the exemption).
let restrictCov012ToEntryOnlyBodies (body:string) : string =
    match body.Contains cov012On with
    | false -> body
    | true ->
        let lines = body.Split('\n')
        let bodies = adaProcedureBodies lines
        let keep = Collections.Generic.Dictionary<string, bool>()
        let entryOnly name =
            match keep.TryGetValue name with
            | true, v  -> v
            | false, _ ->
                let v = cov012EntryOnly lines bodies name
                keep.[name] <- v
                v
        let mutable pendingOff = false
        for i in 0 .. lines.Length - 1 do
            let line = lines.[i]
            let onAt = line.IndexOf cov012On
            match onAt >= 0, pendingOff with
            | true, _ ->
                let owner = bodies |> List.tryFind (fun (h, e, _) -> h < i && i < e)
                match owner |> Option.map (fun (_, _, n) -> entryOnly n) with
                | Some true -> ()
                | Some false
                | None ->
                    let closeAt = line.IndexOf("\");", onAt)
                    let start = match onAt > 0 && line.[onAt - 1] = ' ' with true -> onAt - 1 | false -> onAt
                    let removed = line.Remove(start, closeAt + 3 - start)
                    match removed.IndexOf cov012Off with
                    | -1 ->
                        lines.[i] <- removed
                        pendingOff <- true
                    | k ->
                        lines.[i] <- removed.Remove(k, cov012Off.Length)
            | false, true ->
                match line.IndexOf cov012Off with
                | -1 -> ()
                | k  ->
                    lines.[i] <- line.Remove(k, cov012Off.Length)
                    pendingOff <- false
            | false, false -> ()
        String.Join("\n", lines)

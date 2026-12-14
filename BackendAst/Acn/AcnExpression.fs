module AcnExpression

open System.Globalization
open System.Numerics

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language


// Convert an ACN boolean expression (e.g. as used in `present-when` clauses)
// into the equivalent target-language expression string.
//
// `seq` is the SEQUENCE the expression belongs to (used to resolve field
// references via `getChildResult`); `pSeq` is the access path of `seq` in
// the generated code; `lm` provides the per-language operator names and
// access-path helpers; `sIntMax` is the largest value of the signed integer
// type (CommandLineSettings.SIntMax, from the word size).
//
// Issue 402: INTEGER operands are evaluated in the signed integer type
// (ILangGeneric.acnExpressionIntOperand: C casts an unsigned field to
// asn1SccSint, Ada converts every field that is not an Asn1Int), so the
// expression has its mathematical value (as in Python) while every
// intermediate value fits that type (Issue 422: overflow is not checked).
// Before, C and Ada evaluated an unsigned field in unsigned / modular
// arithmetic (1 - 3 > 2 was true) or did not compile (a comparison with a
// negative constant or a signed field). When an unsigned operand does not fit
// the signed type (INTEGER (0..MAX), a full 64-bit range) the whole
// expression keeps the fields' own types (Issue 424).
let acnExpressionToBackendExpression (lm: LanguageMacros) (sIntMax: BigInteger) (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (exp: AcnExpression) =
    let unaryNotOperator = lm.lg.unaryNotOperator
    let modOp            = lm.lg.modOp
    let eqOp             = lm.lg.eqOp
    let neqOp            = lm.lg.neqOp
    let andOp            = lm.lg.andOp
    let orOp             = lm.lg.orOp

    let printUnary op chExpPriority expStr minePriority =
        minePriority, if chExpPriority >= minePriority then sprintf "%s(%s)" op expStr else sprintf "%s%s" op expStr
    let printBinary op (chExpPriority1, expStr1) (chExpPriority2, expStr2) minePriority =
        minePriority, (if chExpPriority1 >= minePriority then "(" + expStr1 + ")" else expStr1 ) + " " + op + " " + (if chExpPriority2 >= minePriority then "(" + expStr2 + ")" else expStr2 )
    // Issue 416: a unary operand of an arithmetic operator is parenthesised: Ada rejects "a + -3" / "a * -3" ("unary
    // minus" is no primary there) and reads "-a mod 3" as -(a mod 3); C reads both as written.
    let unaryPriority = 1
    let printArithmetic op (chExpPriority1, expStr1) (chExpPriority2, expStr2) minePriority =
        let operand chExpPriority expStr = if chExpPriority >= minePriority || chExpPriority = unaryPriority then "(" + expStr + ")" else expStr
        minePriority, operand chExpPriority1 expStr1 + " " + op + " " + operand chExpPriority2 expStr2


    let rec getChildResult (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (RelativePath lp) =
        match lp with
        | []    -> raise(BugErrorException "empty relative path")
        | x1::xs ->
            match seq.children |> Seq.tryFind(fun c -> c.Name = x1) with
            | None ->
                raise (SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (lp |> Seq.StrJoin "."))))
            | Some ch ->
                match ch with
                | Asn1AcnAst.AcnChild ch  -> raise (SemanticError(x1.Location, (sprintf "Invalid reference '%s'. Expecting an ASN.1 child" (lp |> Seq.StrJoin "."))))
                | Asn1AcnAst.Asn1Child ch  ->
                    match ch.Type.ActualType.Kind with
                    | Asn1AcnAst.Integer        _
                    | Asn1AcnAst.Real           _
                    | Asn1AcnAst.Boolean        _  -> {pSeq with accessPath = lm.lg.getSeqChild pSeq.accessPath (lm.lg.getAsn1ChildBackendName0 ch) false ch.Optionality.IsSome}, ch.Type.ActualType.Kind
                    | Asn1AcnAst.Sequence s when xs.Length > 1 -> getChildResult s {pSeq with accessPath = lm.lg.getSeqChild pSeq.accessPath (lm.lg.getAsn1ChildBackendName0 ch) false ch.Optionality.IsSome} (RelativePath xs)
                    | _                 -> raise (SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (lp |> Seq.StrJoin "."))))


    // the field references of the expression
    let rec fieldReferences (e: AcnExpression) : RelativePath list =
        match e with
        | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _    -> []
        | Asn1LongField lf                                                                          -> [lf]
        | NotUnaryExpression (_, e1) | MinusUnaryExpression (_, e1)                                 -> fieldReferences e1
        | AdditionExpression (_, e1, e2) | SubtractionExpression (_, e1, e2) | MultiplicationExpression (_, e1, e2)
        | DivisionExpression (_, e1, e2) | ModuloExpression (_, e1, e2) | LessThanEqualExpression (_, e1, e2)
        | LessThanExpression (_, e1, e2) | GreaterThanEqualExpression (_, e1, e2) | GreaterThanExpression (_, e1, e2)
        | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2) | AndExpression (_, e1, e2)
        | OrExpression (_, e1, e2)                                                                  -> fieldReferences e1 @ fieldReferences e2
    // Issue 402 (Fable C1): signed evaluation only when every unsigned INTEGER operand fits the signed type; converting
    // only some operands would mix signed with unsigned (C -Wsign-compare, Ada "invalid operand types") where master
    // compiles (int1 == big, big INTEGER (0..MAX))
    let fitsSigned (o: Asn1AcnAst.Integer) =
        match o.isUnsigned, o.uperRange with
        | false, _                                  -> true
        | true, Concrete (_, mx)                    -> mx <= sIntMax
        | true, (NegInf _ | PosInf _ | Full)        -> false
    let signedEvaluation =
        fieldReferences exp |> List.forall (fun lf ->
            match getChildResult seq pSeq lf |> snd with
            | Asn1AcnAst.Integer o                      -> fitsSigned o
            | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _  -> true
            | _                                         -> raise (BugErrorException "acnExpressionToBackendExpression: getChildResult accepts INTEGER, REAL and BOOLEAN fields only"))

    let ret =
        AcnGenericTypes.foldAcnExpression
            (fun i s -> ( (0, i.Value.ToString()) , 0))
            (fun i s -> ( (0,"") , 0))
            (fun i s -> ( (0, i.Value.ToString(FsUtils.doubleParseString, NumberFormatInfo.InvariantInfo)) , 0))
            (fun i s -> ( (0, i.Value.ToString().ToLower()) , 0))
            (fun lf s ->
                let plf, kind = getChildResult seq pSeq lf
                let sField = plf.accessPath.joined lm.lg
                let sOperand =
                    match signedEvaluation, kind with
                    | true, Asn1AcnAst.Integer o    -> lm.lg.acnExpressionIntOperand o.intClass sField
                    | true, _ | false, _            -> sField
                (0, sOperand) , 0)
            (fun loc (chExpPriority, expStr) s -> printUnary unaryNotOperator chExpPriority expStr 1, 0) //NotUnaryExpression
            (fun loc (chExpPriority, expStr) s -> printUnary "-" chExpPriority expStr 1, 0)//MinusUnaryExpression
            (fun l e1 e2  s -> printArithmetic "+" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "-" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "*" e1 e2 2, 0 )
            (fun l e1 e2  s -> printArithmetic "/" e1 e2 2, 0 )
            (fun l e1 e2  s -> printArithmetic modOp e1 e2 2, 0 )
            (fun l e1 e2  s -> printBinary "<=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printBinary "<" e1 e2 4, 0 )
            (fun l e1 e2  s -> printBinary ">=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printBinary ">" e1 e2 4, 0 )
            (fun l e1 e2  s -> printBinary eqOp e1 e2 5, 0 )
            (fun l e1 e2  s -> printBinary neqOp e1 e2 5, 0 )
            (fun lc e1 e2  s -> printBinary andOp  e1 e2 6, 0 )
            (fun lc e1 e2  s -> printBinary orOp e1 e2 6, 0 )
            exp 0 |> fst |> snd

    ret

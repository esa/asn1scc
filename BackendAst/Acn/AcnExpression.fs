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


/// The type of a printed sub-expression (Issue 473: a comparison can have an INTEGER and a REAL side).
type private ExpressionNode =
    | IntNode
    | RealNode
    | BooleanNode

// Convert an ACN boolean expression (e.g. as used in `present-when` clauses)
// into the equivalent target-language expression string.
//
// `seq` is the SEQUENCE the expression belongs to (used to resolve field
// references via `getChildResult`); `pSeq` is the access path of `seq` in
// the generated code; `lm` provides the per-language operator names and
// access-path helpers; `args` gives the word size.
//
// Issue 402 / cycle pw2 (Issues 422 / 424, George Q1 = A): the INTEGER operands
// of each comparison are converted to the type PresentWhenArithmetic.evaluationType
// chose for that comparison: the signed integer type
// (ILangGeneric.acnExpressionIntOperand) when every INTEGER sub-expression of the
// comparison fits it, else the unsigned one (acnExpressionUIntOperand) when none
// can be negative; the front end rejected every other expression, so the
// expression has its mathematical value. Before, an expression that did not fit
// the signed type kept the fields' own types (unsigned wrap, Issue 424) and a
// signed overflow was C undefined behaviour / Ada Constraint_Error (Issue 422).
// Constant sub-expressions that C would compute outside its minimum `int` range
// are printed as their value (PresentWhenArithmetic.foldConstants).
let acnExpressionToBackendExpression (lm: LanguageMacros) (codec: CommonTypes.Codec) (args: CommandLineSettings) (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (exp: AcnExpression) =
    let unaryNotOperator = lm.lg.unaryNotOperator
    let modOp            = lm.lg.modOp
    let eqOp             = lm.lg.eqOp
    let neqOp            = lm.lg.neqOp
    let andOp            = lm.lg.andOp
    let orOp             = lm.lg.orOp

    // Issue 425: the priority of a "not" expression (binds like an atom, but is parenthesised as an operand of a
    // comparison or of another unary operator: Ada has no "not not x")
    let notPriority = -1
    // Issue 425 (b): a word operator (Ada / Python "not") needs a blank before a bare operand ("notval.d" before)
    let printUnary op chExpPriority expStr minePriority =
        let sep = match op |> Seq.forall System.Char.IsLetter with true -> " " | false -> ""
        minePriority, if chExpPriority >= minePriority || chExpPriority = notPriority then sprintf "%s(%s)" op expStr else sprintf "%s%s%s" op sep expStr
    let printBinary op (chExpPriority1, expStr1, _) (chExpPriority2, expStr2, _) minePriority =
        minePriority, (if chExpPriority1 >= minePriority then "(" + expStr1 + ")" else expStr1 ) + " " + op + " " + (if chExpPriority2 >= minePriority then "(" + expStr2 + ")" else expStr2 ), BooleanNode
    // Issue 425 (a): comparisons are not associative: a comparison operand of a comparison is parenthesised ("d < 2 ==
    // f": Ada / Rust do not compile it, C -Wparentheses, Python chains it); so is a "not" operand ("not d == f" is
    // not (d == f) in Python; C -Wlogical-not-parentheses)
    // Issue 473: `<`, `<=`, `>`, `>=` accept an INTEGER and a REAL side (the front end rejects the mix everywhere else): the
    // INTEGER side is converted to the RTL's REAL type, as C does (Ada compares no Asn1Int with a REAL, and no integer
    // literal either: `r > 0`)
    let commonType e1 e2 =
        let toReal (_, s, _) = 0, lm.lg.acnExpressionIntToReal s, RealNode
        let isIdentity = lm.lg.acnExpressionIntToReal "x" = "x"
        match e1, e2 with
        | (_, _, IntNode), (_, _, RealNode) when not isIdentity -> toReal e1, e2
        | (_, _, RealNode), (_, _, IntNode) when not isIdentity -> e1, toReal e2
        | _                                                     -> e1, e2
    let printComparison op e1 e2 minePriority =
        let (chExpPriority1, expStr1, _), (chExpPriority2, expStr2, _) = commonType e1 e2
        let operand chExpPriority expStr = if chExpPriority >= 4 || chExpPriority = notPriority then "(" + expStr + ")" else expStr
        minePriority, operand chExpPriority1 expStr1 + " " + op + " " + operand chExpPriority2 expStr2, BooleanNode
    // Issue 416: a unary operand of an arithmetic operator is parenthesised: Ada rejects "a + -3" / "a * -3" ("unary
    // minus" is no primary there) and reads "-a mod 3" as -(a mod 3); C reads both as written.
    let unaryPriority = 1
    let printArithmetic op (chExpPriority1, expStr1, kind) (chExpPriority2, expStr2, _) minePriority =
        let operand chExpPriority expStr = if chExpPriority >= minePriority || chExpPriority = unaryPriority || chExpPriority = notPriority then "(" + expStr + ")" else expStr
        minePriority, operand chExpPriority1 expStr1 + " " + op + " " + operand chExpPriority2 expStr2, kind
    let printDivision op ((_, expStr1, kind) as e1) ((_, expStr2, _) as e2) =
        match kind, lm.lg.acnExpressionIntDivision op expStr1 expStr2 with
        | IntNode, Some call                            -> 0, call, IntNode
        | IntNode, None | (RealNode | BooleanNode), _   -> printArithmetic op e1 e2 2


    // cycle i399 (Issue 408): the operand is resolved by the front end's resolver (one component of `seq`; the front
    // end has already rejected every other path with the same message); cycle i402: the field's kind goes with it
    let getChildResult (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (lf: RelativePath) =
        match resolvePresentWhenOperand seq lf with
        | Ok op             -> {pSeq with accessPath = lm.lg.componentPath codec (lm.lg.getSeqChild pSeq.accessPath (lm.lg.getAsn1ChildBackendName0 op.child) false op.child.Optionality.IsSome)}, op.child.Type.ActualType.Kind
        | Error (loc, msg)  -> raise (SemanticError(loc, msg))


    // Cycle pw2 (Issues 422 / 424, George Q1 = A): the front end's judge chose, per comparison, the type in which
    // every INTEGER sub-expression has its mathematical value (signed, else unsigned when nothing can be negative) and
    // rejected every other expression (PresentWhenArithmetic.evaluationType, called by CheckLongReferences); the same
    // function here, so the generated code evaluates in the type the judge proved exact. It gives one type per INTEGER
    // field operand, left to right: the order in which foldAcnExpression visits them (foldConstants replaces only
    // sub-expressions without a field).
    let evaluations =
        match PresentWhenArithmetic.evaluationType args seq exp with
        | Ok ts             -> Array.ofList ts
        | Error (loc, msg)  -> raise (SemanticError (loc, msg))
    let nextIntOperand = ref 0

    let ret =
        AcnGenericTypes.foldAcnExpression
            // integers in the invariant culture: BigInteger.ToString() follows the current culture, whose negative sign
            // can be U+2212 (e.g. sv-SE with ICU), which no target language reads
            (fun i s -> ( (0, i.Value.ToString(CultureInfo.InvariantCulture), IntNode) , 0))
            // Issue 432: the constant's value; a negative one prints like a unary minus (Issue 416: Ada needs "a + (-2)")
            (fun (_, v: BigInteger) s -> ( ((if v.Sign < 0 then unaryPriority else 0), v.ToString(CultureInfo.InvariantCulture), IntNode) , 0))
            (fun i s -> ( (0, i.Value.ToString(FsUtils.doubleParseString, NumberFormatInfo.InvariantInfo), RealNode) , 0))
            (fun i s -> ( (0, i.Value.ToString().ToLower(), BooleanNode) , 0))
            (fun lf s ->
                let plf, kind = getChildResult seq pSeq lf
                let sField = plf.accessPath.joined lm.lg
                let sOperand, node =
                    match kind with
                    | Asn1AcnAst.Integer o  ->
                        let i = nextIntOperand.Value
                        nextIntOperand.Value <- i + 1
                        // a component of an unconstrained INTEGER / INTEGER (0..MAX) has the RTL type of its sign
                        // (asn1SccSint / Asn1Int, asn1SccUint / Asn1UInt) also under -slim, where its class is the
                        // 64-bit one: no conversion when that is the evaluation type (Ada -gnatwr "redundant
                        // conversion"; master printed no conversion for an unbounded range)
                        let rtlTyped =
                            match (lm.lg.typeDef o.typeDef).kind with
                            | PrimitiveReference2RTL                                            -> true
                            | PrimitiveNewTypeDefinition | PrimitiveNewSubTypeDefinition _
                            | PrimitiveReference2OtherType                                      -> false
                        match evaluations.[i], rtlTyped, o.isUnsigned with
                        | PresentWhenArithmetic.SignedEvaluation, true, false
                        | PresentWhenArithmetic.UnsignedEvaluation, true, true  -> sField, IntNode
                        | PresentWhenArithmetic.SignedEvaluation, _, _          -> lm.lg.acnExpressionIntOperand o.intClass sField, IntNode
                        | PresentWhenArithmetic.UnsignedEvaluation, _, _        -> lm.lg.acnExpressionUIntOperand o.intClass sField, IntNode
                    | Asn1AcnAst.Real o     -> lm.lg.acnExpressionRealOperand (o.getClass args) sField, RealNode
                    | _                     -> sField, BooleanNode
                (0, sOperand, node) , 0)
            (fun loc (chExpPriority, expStr, _) s -> (notPriority, snd (printUnary unaryNotOperator chExpPriority expStr 1), BooleanNode), 0) //NotUnaryExpression
            (fun loc (chExpPriority, expStr, kind) s -> (let priority, text = printUnary "-" chExpPriority expStr 1 in priority, text, kind), 0)//MinusUnaryExpression
            (fun l e1 e2  s -> printArithmetic "+" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "-" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "*" e1 e2 2, 0 )
            (fun l e1 e2  s -> printDivision "/" e1 e2, 0 )
            (fun l e1 e2  s -> printDivision modOp e1 e2, 0 )
            (fun l e1 e2  s -> printComparison "<=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison "<" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison ">=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison ">" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison eqOp e1 e2 5, 0 )
            (fun l e1 e2  s -> printComparison neqOp e1 e2 5, 0 )
            (fun lc e1 e2  s -> printBinary andOp  e1 e2 6, 0 )
            (fun lc e1 e2  s -> printBinary orOp e1 e2 6, 0 )
            (PresentWhenArithmetic.foldConstants exp) 0 |> fst |> fun (_, text, _) -> text
    match nextIntOperand.Value = evaluations.Length with
    | true  -> ()
    | false -> raise (BugErrorException (sprintf "acnExpressionToBackendExpression: %d INTEGER operands printed, %d judged" nextIntOperand.Value evaluations.Length))

    ret

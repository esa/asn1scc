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
// access-path helpers; `sIntMin` / `sIntMax` are the bounds of the signed
// integer type (CommandLineSettings.SIntMin / SIntMax, from the word size).
//
// Issue 402: INTEGER operands are evaluated in the signed integer type
// (ILangGeneric.acnExpressionIntOperand: C casts an unsigned field to
// asn1SccSint, Ada converts every field that is not an Asn1Int), so the
// expression has its mathematical value (as in Python), when the interval of
// every sub-expression and literal fits that type (below).
// Before, C and Ada evaluated an unsigned field in unsigned / modular
// arithmetic (1 - 3 > 2 was true) or did not compile (a comparison with a
// negative constant or a signed field). When an interval does not fit the
// signed type (INTEGER (0..MAX), a sum above the signed maximum, a literal
// above it) the whole expression keeps the fields' own types (Issue 424).
let acnExpressionToBackendExpression (lm: LanguageMacros) (sIntMin: BigInteger) (sIntMax: BigInteger) (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (exp: AcnExpression) =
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
    let printBinary op (chExpPriority1, expStr1) (chExpPriority2, expStr2) minePriority =
        minePriority, (if chExpPriority1 >= minePriority then "(" + expStr1 + ")" else expStr1 ) + " " + op + " " + (if chExpPriority2 >= minePriority then "(" + expStr2 + ")" else expStr2 )
    // Issue 425 (a): comparisons are not associative: a comparison operand of a comparison is parenthesised ("d < 2 ==
    // f": Ada / Rust do not compile it, C -Wparentheses, Python chains it); so is a "not" operand ("not d == f" is
    // not (d == f) in Python; C -Wlogical-not-parentheses)
    let printComparison op (chExpPriority1, expStr1) (chExpPriority2, expStr2) minePriority =
        let operand chExpPriority expStr = if chExpPriority >= 4 || chExpPriority = notPriority then "(" + expStr + ")" else expStr
        minePriority, operand chExpPriority1 expStr1 + " " + op + " " + operand chExpPriority2 expStr2
    // Issue 416: a unary operand of an arithmetic operator is parenthesised: Ada rejects "a + -3" / "a * -3" ("unary
    // minus" is no primary there) and reads "-a mod 3" as -(a mod 3); C reads both as written.
    let unaryPriority = 1
    let printArithmetic op (chExpPriority1, expStr1) (chExpPriority2, expStr2) minePriority =
        let operand chExpPriority expStr = if chExpPriority >= minePriority || chExpPriority = unaryPriority || chExpPriority = notPriority then "(" + expStr + ")" else expStr
        minePriority, operand chExpPriority1 expStr1 + " " + op + " " + operand chExpPriority2 expStr2


    // cycle i399 (Issue 408): the operand is resolved by the front end's resolver (one component of `seq`; the front
    // end has already rejected every other path with the same message); cycle i402: the field's kind goes with it
    let getChildResult (seq: Asn1AcnAst.Sequence) (pSeq: CodegenScope) (lf: RelativePath) =
        match resolvePresentWhenOperand seq lf with
        | Ok op             -> {pSeq with accessPath = lm.lg.getSeqChild pSeq.accessPath (lm.lg.getAsn1ChildBackendName0 op.child) false op.child.Optionality.IsSome}, op.child.Type.ActualType.Kind
        | Error (loc, msg)  -> raise (SemanticError(loc, msg))


    // Issue 402 (Fable i402 code review F1): the interval of every sub-expression, from the operands' ranges and the
    // literals; None = unknown (a REAL, an unbounded range, a named constant, a division by an interval that holds 0)
    // or outside sIntMin .. sIntMax. Comparisons and logical operators give 0 .. 1 when their operands have intervals.
    // Signed evaluation only when the whole expression has an interval: then no operand, literal or intermediate value
    // leaves the signed type and the expression has its mathematical value. Otherwise the whole expression keeps the
    // fields' own types (master's text, Issue 424): converting only some operands would mix signed with unsigned (C
    // -Wsign-compare, Ada "invalid operand types"), and converting an unsigned sum above the signed maximum would
    // overflow where the unsigned evaluation was right (u + w > 5 with two 31-bit fields at word size 4).
    let fits (lo: BigInteger, hi: BigInteger) =
        match lo >= sIntMin && hi <= sIntMax with
        | true  -> Some (lo, hi)
        | false -> None
    let corners (f: BigInteger -> BigInteger -> BigInteger) (a: BigInteger, b: BigInteger) (c: BigInteger, d: BigInteger) =
        let xs = [f a c; f a d; f b c; f b d]
        fits (List.min xs, List.max xs)
    let holdsZero (c: BigInteger, d: BigInteger) = c <= 0I && 0I <= d
    let boolean = Some (0I, 1I)
    let rec interval (e: AcnExpression) : (BigInteger * BigInteger) option =
        let both e1 e2 k =
            match interval e1, interval e2 with
            | Some i1, Some i2  -> k i1 i2
            | _                 -> None
        match e with
        | IntegerConstantExp (v, _)                         -> fits (v.Value, v.Value)
        | AcnIntegerConstExp (_, v)                         -> fits (v, v)
        | RealConstantExp _                                 -> None
        | BooleanConstantExp _                              -> boolean
        | Asn1LongField lf                                  ->
            (match getChildResult seq pSeq lf |> snd with
             | Asn1AcnAst.Integer o                         ->
                (match o.uperRange with
                 | Concrete (lo, hi)                        -> fits (lo, hi)
                 | NegInf _ | PosInf _ | Full               -> None)
             | Asn1AcnAst.Boolean _                         -> boolean
             | Asn1AcnAst.Real _                            -> None
             | _                                            -> raise (BugErrorException "acnExpressionToBackendExpression: getChildResult accepts INTEGER, REAL and BOOLEAN fields only"))
        | NotUnaryExpression (_, e1)                        -> interval e1 |> Option.bind (fun _ -> boolean)
        | MinusUnaryExpression (_, e1)                      -> interval e1 |> Option.bind (fun (a, b) -> fits (-b, -a))
        | AdditionExpression (_, e1, e2)                    -> both e1 e2 (fun (a, b) (c, d) -> fits (a + c, b + d))
        | SubtractionExpression (_, e1, e2)                 -> both e1 e2 (fun (a, b) (c, d) -> fits (a - d, b - c))
        | MultiplicationExpression (_, e1, e2)              -> both e1 e2 (corners (fun x y -> x * y))
        // C and Ada '/' truncate toward zero, as BigInteger.Divide; monotone in each operand when the divisor keeps its
        // sign, so the bounds are at the corners
        | DivisionExpression (_, e1, e2)                    ->
            both e1 e2 (fun i1 i2 ->
                match holdsZero i2 with
                | true  -> None
                | false -> corners (fun x y -> BigInteger.Divide (x, y)) i1 i2)
        // C '%' takes the dividend's sign, Ada 'mod' the divisor's (Issue 423): bound both by the divisor's magnitude
        | ModuloExpression (_, e1, e2)                      ->
            both e1 e2 (fun _ (c, d) ->
                match holdsZero (c, d) with
                | true  -> None
                | false ->
                    let m = (max (BigInteger.Abs c) (BigInteger.Abs d)) - 1I
                    fits (-m, m))
        | LessThanEqualExpression (_, e1, e2) | LessThanExpression (_, e1, e2) | GreaterThanEqualExpression (_, e1, e2)
        | GreaterThanExpression (_, e1, e2) | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2)
        | AndExpression (_, e1, e2) | OrExpression (_, e1, e2) -> both e1 e2 (fun _ _ -> boolean)
    let signedEvaluation = (interval exp).IsSome

    let ret =
        AcnGenericTypes.foldAcnExpression
            // integers in the invariant culture: BigInteger.ToString() follows the current culture, whose negative sign
            // can be U+2212 (e.g. sv-SE with ICU), which no target language reads
            (fun i s -> ( (0, i.Value.ToString(CultureInfo.InvariantCulture)) , 0))
            // Issue 432: the constant's value; a negative one prints like a unary minus (Issue 416: Ada needs "a + (-2)")
            (fun (_, v: BigInteger) s -> ( ((if v.Sign < 0 then unaryPriority else 0), v.ToString(CultureInfo.InvariantCulture)) , 0))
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
            (fun loc (chExpPriority, expStr) s -> (notPriority, snd (printUnary unaryNotOperator chExpPriority expStr 1)), 0) //NotUnaryExpression
            (fun loc (chExpPriority, expStr) s -> printUnary "-" chExpPriority expStr 1, 0)//MinusUnaryExpression
            (fun l e1 e2  s -> printArithmetic "+" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "-" e1 e2 3, 0 )
            (fun l e1 e2  s -> printArithmetic "*" e1 e2 2, 0 )
            (fun l e1 e2  s -> printArithmetic "/" e1 e2 2, 0 )
            (fun l e1 e2  s -> printArithmetic modOp e1 e2 2, 0 )
            (fun l e1 e2  s -> printComparison "<=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison "<" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison ">=" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison ">" e1 e2 4, 0 )
            (fun l e1 e2  s -> printComparison eqOp e1 e2 5, 0 )
            (fun l e1 e2  s -> printComparison neqOp e1 e2 5, 0 )
            (fun lc e1 e2  s -> printBinary andOp  e1 e2 6, 0 )
            (fun lc e1 e2  s -> printBinary orOp e1 e2 6, 0 )
            exp 0 |> fst |> snd

    ret

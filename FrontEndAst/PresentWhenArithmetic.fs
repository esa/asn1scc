/// Cycle pw2 (Issues 422 / 424, George Q1 = A, 2026-12-18): exact-or-error integer arithmetic in ACN present-when
/// expressions. The compiler computes the range of every INTEGER sub-expression from the operands' ranges. Each
/// comparison is evaluated on its own (its two operands share one type; `and` / `or` / `not` only join booleans): in
/// the signed integer type of the word size when every sub-expression of the comparison fits it, else in the unsigned
/// type when none can be negative and every one fits it, else the grammar is rejected with a located error naming the
/// sub-expression. Division and remainder by a range that holds 0, and the signed INT_MIN % -1 trap, are rejected too.
/// The judge (front end, CheckLongReferences) and the code generator (BackendAst AcnExpression) call the one function
/// `evaluationType`, so the type the generated code evaluates in is the type the judge proved exact.
module PresentWhenArithmetic

open System.Globalization
open System.Numerics
open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions

type EvaluationType =
    | SignedEvaluation
    | UnsignedEvaluation

/// Which values of an INTEGER operand a judge pass assumes.
type private Domain =
    /// the type's range: the values the encoder (after its validation) and the Ada decoder (its reads take min / max)
    /// see; it decides the evaluation type, as George's rule says
    | TypeValues
    /// what a received message can carry when the C decoder evaluates the expression, in the comparison's evaluation
    /// type: a field read inline with an ACN encoding is range-checked only at the end of the decoder
    /// (`<T>_IsConstraintValid`), so it can carry any value of its encoding (Issue 422: `w INTEGER (0..20) [encoding
    /// pos-int, size 64]`). Over-approximation: a field decoded by its own type's function is checked before (Fable
    /// pw2 F3); the messages say "can carry", not "is not checked".
    | CDecoderValues of EvaluationType

let private num (v: BigInteger) = v.ToString(CultureInfo.InvariantCulture)

/// The range of an INTEGER operand in a domain, and a note for the messages. Type range: an unbounded end = the end of
/// the field's integer class at the word size. Received message: the hull of the type range and the encoding's values
/// (a uPER read checks min / max, `BitStream_DecodeConstraintWholeNumber`; a mapping function returns any value of the
/// class; a variable-size ASCII / BCD encoding any value of the class), and in signed evaluation an unsigned field
/// above the signed maximum becomes negative in the conversion to the signed type, so it can be any signed value.
let private operandRange (args: CommandLineSettings) (domain: Domain) (o: Integer) : BigInteger * BigInteger * string =
    let clsLo, clsHi = args.IntMin o.isUnsigned, args.IntMax o.isUnsigned
    let ws = num args.integerSizeInBytes
    let typeLo, typeHi, typeNote =
        match o.uperRange with
        | Concrete (a, b)   -> a, b, ""
        | NegInf b          -> clsLo, b, sprintf " (MIN at word size %s)" ws
        | PosInf a          -> a, clsHi, sprintf " (MAX at word size %s)" ws
        | Full              -> clsLo, clsHi, sprintf " (no range constraint: its integer type at word size %s)" ws
    match domain with
    | TypeValues -> typeLo, typeHi, typeNote
    | CDecoderValues evaluation ->
        let decLo, decHi, decNote =
            match o.acnProperties.mappingFunction with
            | Some _ -> clsLo, clsHi, "its mapping function can return any value of its integer type"
            | None   ->
                match o.acnEncodingClass, AcnEncodingClasses.intEncodingValueRange o.acnEncodingClass with
                | Integer_uPER, _                       -> typeLo, typeHi, ""
                | _, AcnEncodingClasses.EncRange (a, b) -> a, b, "any value of its ACN encoding"
                | _, AcnEncodingClasses.EncNoFixedLimit -> clsLo, clsHi, "any value of its integer type, its ACN encoding has a variable size"
                | _, AcnEncodingClasses.EncNoValue      -> typeLo, typeHi, ""
        let lo = max (min typeLo decLo) args.SIntMin
        let hi = min (max typeHi decHi) args.UIntMax
        match evaluation, hi > args.SIntMax, lo < typeLo || hi > typeHi with
        | SignedEvaluation, true, _ ->
            args.SIntMin, args.SIntMax,
            sprintf " (a received message can carry %s .. %s: %s; the conversion to the signed type makes the values above %s negative)" (num lo) (num hi) decNote (num args.SIntMax)
        | _, _, true                -> lo, hi, sprintf " (in a received message: %s)" decNote
        | _, _, false               -> lo, hi, typeNote

/// C prints a literal as a bare decimal constant: INT64_MIN and anything above INT64_MAX do not compile cleanly
/// ("integer constant is so large that it is unsigned"; cycle pw3 H2, the same window for CHOICE literals).
let private literalMin = BigInteger(System.Int64.MinValue) + 1I
let private literalMax = BigInteger(System.Int64.MaxValue)
/// C computes an operator of two constants in `int`, whose range is at least -32767 .. 32767 (Issue 422 addendum:
/// `50000 * 50000` overflows a 32-bit int before the 64-bit addition): such a constant sub-expression is printed as
/// its value (`foldConstants`).
let private cIntMin = -32767I
let private cIntMax = 32767I

let private text (e: AcnExpression) = AcnGenericCreateFromAntlr.printDebug e |> snd

let private nodeLoc (e: AcnExpression) =
    match e with
    | NotUnaryExpression (l, _) | MinusUnaryExpression (l, _)
    | AdditionExpression (l, _, _) | SubtractionExpression (l, _, _) | MultiplicationExpression (l, _, _)
    | DivisionExpression (l, _, _) | ModuloExpression (l, _, _) | LessThanEqualExpression (l, _, _)
    | LessThanExpression (l, _, _) | GreaterThanEqualExpression (l, _, _) | GreaterThanExpression (l, _, _)
    | EqualExpression (l, _, _) | NotEqualExpression (l, _, _) | AndExpression (l, _, _) | OrExpression (l, _, _) -> l
    | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _ -> acnExpressionLocation e

/// One INTEGER sub-expression: its range, whether it has no field operand (a constant), the INTEGER field operands
/// under it (name, range, note; for the messages).
type private IntNode = {
    exp         : AcnExpression
    lo          : BigInteger
    hi          : BigInteger
    constant    : bool
    fields      : (string * BigInteger * BigInteger * string) list
}

/// A division or remainder: its divisor and every INTEGER node of the divisor's sub-tree (the divisor last).
type private Division = {
    exp         : AcnExpression
    opText      : string
    divisor     : IntNode
    subtree     : IntNode list
}

/// The INTEGER nodes (post-order) and divisions under one comparison: they share one evaluation type.
type private Group = {
    nodes       : IntNode list
    divisions   : Division list
}

let private fieldsText (fields: (string * BigInteger * BigInteger * string) list) =
    fields |> List.distinctBy (fun (name, _, _, _) -> name)
    |> List.map (fun (name, lo, hi, note) -> sprintf "'%s': %s .. %s%s" name (num lo) (num hi) note)
    |> String.concat "; "

exception private Reject of SrcLoc * string

let private outOfWindow (e: AcnExpression) (v: BigInteger) =
    let what =
        match e with
        | IntegerConstantExp _  -> sprintf "the literal %s" (num v)
        | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _ | NotUnaryExpression _
        | MinusUnaryExpression _ | AdditionExpression _ | SubtractionExpression _ | MultiplicationExpression _
        | DivisionExpression _ | ModuloExpression _ | LessThanEqualExpression _ | LessThanExpression _
        | GreaterThanEqualExpression _ | GreaterThanExpression _ | EqualExpression _ | NotEqualExpression _
        | AndExpression _ | OrExpression _ -> sprintf "the value %s of '%s'" (num v) (text e)
    Reject (nodeLoc e, sprintf "present-when expression: %s is outside %s .. %s (C prints it as a signed 64-bit constant)" what (num literalMin) (num literalMax))

/// The comparisons (pre-order) with their INTEGER nodes and divisions, and the comparison of every INTEGER field
/// operand (left to right, the order in which foldAcnExpression visits them), or a rejection (a constant outside the
/// C-printable window, an operand the resolver rejects). `domainOf` gives the domain of each comparison's operands.
/// REAL and BOOLEAN sub-expressions are not judged (REAL arithmetic is the target's floating point; the front end's
/// type check keeps INTEGER and REAL apart in arithmetic).
let private analyse (args: CommandLineSettings) (domainOf: int -> Domain) (seq: Sequence) (exp: AcnExpression) : Group list * int list =
    let groups = ResizeArray<ResizeArray<IntNode> * ResizeArray<Division>>()
    let fieldGroups = ResizeArray<int>()
    let current = ref -1
    let currentGroup () =
        match current.Value with
        | -1    -> raise (BugErrorException "PresentWhenArithmetic: an INTEGER operand outside any comparison (the front end requires a boolean expression)")
        | g     -> g
    let nodesOf () = fst groups.[currentGroup ()]
    let add (n: IntNode) = (nodesOf ()).Add n; Some n
    let constantInWindow (e: AcnExpression) (isConstant: bool) (v: BigInteger) =
        match isConstant && not (literalMin <= v && v <= literalMax) with
        | true  -> raise (outOfWindow e v)
        | false -> ()
    let corners (f: BigInteger -> BigInteger -> BigInteger) (aLo: BigInteger, aHi: BigInteger) (bLo: BigInteger, bHi: BigInteger) =
        let xs = [f aLo bLo; f aLo bHi; f aHi bLo; f aHi bHi]
        List.min xs, List.max xs
    let rec walk (e: AcnExpression) : IntNode option =
        let combine (n1: IntNode) (n2: IntNode) (lo: BigInteger, hi: BigInteger) =
            let constant = n1.constant && n2.constant
            // a constant sub-expression may be printed as its value (foldConstants): the same window as a literal
            constantInWindow e constant lo
            constantInWindow e constant hi
            add { exp = e; lo = lo; hi = hi; constant = constant; fields = n1.fields @ n2.fields }
        let bin (e1: AcnExpression) (e2: AcnExpression) (k: IntNode -> IntNode -> BigInteger * BigInteger) =
            let r1 = walk e1
            let r2 = walk e2
            match r1, r2 with
            | Some n1, Some n2  -> combine n1 n2 (k n1 n2)
            | _                 -> None
        // a division / remainder: its divisor's sub-tree is recorded for the divisor checks (made after the walk, in
        // the domain the comparison's evaluation type gives)
        let divisionLike (e1: AcnExpression) (e2: AcnExpression) (opText: string) (k: IntNode -> IntNode -> BigInteger * BigInteger) =
            let r1 = walk e1
            let start = (nodesOf ()).Count
            let r2 = walk e2
            match r1, r2 with
            | Some n1, Some n2  ->
                let ns = nodesOf ()
                (snd groups.[currentGroup ()]).Add { exp = e; opText = opText; divisor = n2; subtree = [ for i in start .. ns.Count - 1 -> ns.[i] ] }
                combine n1 n2 (k n1 n2)
            | _                 -> None
        let leaf (v: BigInteger) =
            match literalMin <= v && v <= literalMax with
            | true  -> add { exp = e; lo = v; hi = v; constant = true; fields = [] }
            | false -> raise (outOfWindow e v)
        let comparison (e1: AcnExpression) (e2: AcnExpression) =
            let saved = current.Value
            groups.Add ((ResizeArray<IntNode> (), ResizeArray<Division> ()))
            current.Value <- groups.Count - 1
            walk e1 |> ignore
            walk e2 |> ignore
            current.Value <- saved
            None
        match e with
        | IntegerConstantExp (v, _)         -> leaf v.Value
        | AcnIntegerConstExp (_, v)         -> leaf v
        | RealConstantExp _                 -> None
        | BooleanConstantExp _              -> None
        | Asn1LongField lf                  ->
            (match resolvePresentWhenOperand seq lf with
             | Ok (IntOperand (ch, o))   ->
                let g = currentGroup ()
                let lo, hi, note = operandRange args (domainOf g) o
                fieldGroups.Add g
                add { exp = e; lo = lo; hi = hi; constant = false; fields = [ (ch.Name.Value, lo, hi, note) ] }
             | Ok (RealOperand _) | Ok (BoolOperand _) -> None
             | Error (l, msg)            -> raise (Reject (l, msg)))
        | NotUnaryExpression (_, e1)        -> walk e1 |> ignore; None
        | MinusUnaryExpression (_, e1)      ->
            (match walk e1 with
             | Some n1   ->
                constantInWindow e n1.constant (-n1.hi)
                constantInWindow e n1.constant (-n1.lo)
                add { exp = e; lo = -n1.hi; hi = -n1.lo; constant = n1.constant; fields = n1.fields }
             | None      -> None)
        | AdditionExpression (_, e1, e2)        -> bin e1 e2 (fun a b -> a.lo + b.lo, a.hi + b.hi)
        | SubtractionExpression (_, e1, e2)     -> bin e1 e2 (fun a b -> a.lo - b.hi, a.hi - b.lo)
        | MultiplicationExpression (_, e1, e2)  -> bin e1 e2 (fun a b -> corners (fun x y -> x * y) (a.lo, a.hi) (b.lo, b.hi))
        // C and Ada '/' truncate toward zero (BigInteger.Divide); with a divisor of one sign the quotient is monotone in
        // each operand, so its bounds are at the corners of the negative and of the positive part of the divisor (a
        // divisor that can be 0 is rejected by the divisor checks)
        | DivisionExpression (_, e1, e2)        ->
            divisionLike e1 e2 "divisor" (fun a b ->
                let parts = [ if b.lo <= -1I then yield (b.lo, min b.hi -1I)
                              if b.hi >= 1I then yield (max b.lo 1I, b.hi) ]
                match parts |> List.map (corners (fun x y -> BigInteger.Divide (x, y)) (a.lo, a.hi)) with
                | []    -> 0I, 0I
                | qs    -> qs |> List.map fst |> List.min, qs |> List.map snd |> List.max)
        // '%' is the C remainder everywhere (George Q2 = A, Issue 423: Ada prints 'rem'): the sign of the dividend,
        // |a % b| < |b| and |a % b| <= |a|
        | ModuloExpression (_, e1, e2)          ->
            divisionLike e1 e2 "right operand" (fun a b ->
                let m = (max (BigInteger.Abs b.lo) (BigInteger.Abs b.hi)) - 1I
                match m < 0I with
                | true  -> 0I, 0I
                | false -> max (-m) (min a.lo 0I), min m (max a.hi 0I))
        | LessThanEqualExpression (_, e1, e2) | LessThanExpression (_, e1, e2) | GreaterThanEqualExpression (_, e1, e2)
        | GreaterThanExpression (_, e1, e2) | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2) -> comparison e1 e2
        | AndExpression (_, e1, e2) | OrExpression (_, e1, e2) -> walk e1 |> ignore; walk e2 |> ignore; None
    walk exp |> ignore
    (groups |> Seq.map (fun (ns, ds) -> { nodes = List.ofSeq ns; divisions = List.ofSeq ds }) |> List.ofSeq), List.ofSeq fieldGroups

/// The type every INTEGER field operand of the expression is evaluated in (left to right, one per operand: the type of
/// its comparison), or the located reason why a comparison has no exact type.
/// Pass 1 (type ranges) chooses each comparison's type. Pass 2 (what a received message can carry, C decoder) moves a
/// signed comparison that could overflow there to the unsigned type when no value of the type is negative (an unsigned
/// wrap is defined and only gives a presence for a message the decoder rejects at its end), else rejects it (George's
/// open question Q-A, default (a) "reject"; the alternative, a run-time range guard in the C decoder, would replace
/// passes 2 and 3 only). Pass 3 checks the divisors on what a received message can carry, in the final type: signed,
/// the divisor cannot be 0; unsigned, it cannot be 0 and nothing under it wraps (Fable pw2 F1: `10 / (w + 1)` with
/// w = 2^64 - 1 divided by 0).
let evaluationType (args: CommandLineSettings) (seq: Sequence) (exp: AcnExpression) : Result<EvaluationType list, SrcLoc * string> =
    let fitsSigned (n: IntNode) = args.SIntMin <= n.lo && n.hi <= args.SIntMax
    let fitsUnsigned (n: IntNode) = 0I <= n.lo && n.hi <= args.UIntMax
    let ws = num args.integerSizeInBytes
    let fieldsOf (fields: (string * BigInteger * BigInteger * string) list) = match fields with [] -> "" | fs -> " (" + fieldsText fs + ")"
    let remedy = "constrain the fields or rewrite the expression"
    let holdsZero (n: IntNode) = n.lo <= 0I && 0I <= n.hi
    // the signed trap INT_MIN % -1 (INT_MIN / -1 does not fit: fitsSigned)
    let signedTraps (g: Group) (where: string) =
        g.divisions |> List.iter (fun d ->
            match d.exp with
            | ModuloExpression (l, e1, _) ->
                (match g.nodes |> List.tryFind (fun x -> obj.ReferenceEquals (x.exp, e1)) with
                 | Some a when a.lo = args.SIntMin && d.divisor.lo <= -1I && -1I <= d.divisor.hi ->
                    raise (Reject (l, sprintf "present-when expression: '%s' can compute %s %% -1%s, which traps (C SIGFPE)%s; %s" (text d.exp) (num args.SIntMin) where (fieldsOf (a.fields @ d.divisor.fields)) remedy))
                 | _ -> ())
            | _ -> ())
    try
        // pass 1: the types' ranges
        let groups1, fieldGroups = analyse args (fun _ -> TypeValues) seq exp
        groups1 |> List.iter (fun g ->
            g.divisions |> List.iter (fun d ->
                match holdsZero d.divisor with
                | true  -> raise (Reject (nodeLoc d.exp, sprintf "present-when expression: the %s '%s' of '%s' can be 0%s; it must exclude 0 by its range, also where another condition excludes it" d.opText (text d.divisor.exp) (text d.exp) (fieldsOf d.divisor.fields)))
                | false -> ()))
        let types1 =
            groups1 |> List.map (fun g ->
                match List.forall fitsSigned g.nodes, List.forall fitsUnsigned g.nodes with
                | true, _       -> signedTraps g ""; SignedEvaluation
                | false, true   -> UnsignedEvaluation
                | false, false  ->
                    match g.nodes |> List.tryFind (fun n -> not (fitsSigned n) && not (fitsUnsigned n)) with
                    | Some n    ->
                        raise (Reject (nodeLoc n.exp, sprintf "present-when expression: '%s' can be %s .. %s, which neither the signed nor the unsigned integer type of word size %s holds%s; %s" (text n.exp) (num n.lo) (num n.hi) ws (fieldsOf n.fields) remedy))
                    | None      ->
                        let big = g.nodes |> List.find (fun n -> not (fitsSigned n))
                        let neg = g.nodes |> List.find (fun n -> not (fitsUnsigned n))
                        raise (Reject (nodeLoc big.exp, sprintf "present-when expression: '%s' can exceed %s and '%s' can be negative, so no integer type of word size %s holds both%s; %s" (text big.exp) (num args.SIntMax) (text neg.exp) ws (fieldsOf (big.fields @ neg.fields)) remedy)))
            |> Array.ofList
        // pass 2: what a received message can carry (C decoder). A signed comparison must still fit, else (no value of
        // its types negative) it is evaluated unsigned, else an error
        let groups2, _ = analyse args (fun i -> CDecoderValues types1.[i]) seq exp
        let types2 =
            List.zip groups1 groups2 |> List.mapi (fun i (g1, g2) ->
                match types1.[i] with
                | UnsignedEvaluation -> UnsignedEvaluation
                | SignedEvaluation ->
                    match g2.nodes |> List.tryFind (fun n -> not (fitsSigned n)) with
                    | None   -> signedTraps g2 " in a received message"; SignedEvaluation
                    | Some _ when List.forall fitsUnsigned g1.nodes -> UnsignedEvaluation
                    | Some _ when g2.divisions |> List.exists (fun d -> holdsZero d.divisor) ->
                        // the divide-by-zero reason first (Fable pw2 r1 R4): a divisor that can be 0 in a received
                        // message is rejected whatever the type; its quotient's range is the second-best reason
                        let d = g2.divisions |> List.find (fun d -> holdsZero d.divisor)
                        raise (Reject (nodeLoc d.exp, sprintf "present-when expression: in a received message the %s '%s' of '%s' can be 0%s; constrain the fields' types and ACN encodings so that it cannot" d.opText (text d.divisor.exp) (text d.exp) (fieldsOf (d.subtree |> List.collect (fun n -> n.fields)))))
                    | Some _ ->
                        // the message names a sub-expression with the values a received message can carry, without
                        // the wrap of the conversion to the signed type (the hull: the unsigned domain)
                        let hull, _ = analyse args (fun _ -> CDecoderValues UnsignedEvaluation) seq exp
                        let big = hull.[i].nodes |> List.find (fun x -> not (fitsSigned x))
                        let neg = g1.nodes |> List.find (fun x -> not (fitsUnsigned x))
                        raise (Reject (nodeLoc big.exp, sprintf "present-when expression: in a received message '%s' can be %s .. %s, beyond the signed integer type of word size %s, and '%s' can be negative, so no integer type holds the comparison%s; constrain the fields' types or ACN encodings, or rewrite the expression" (text big.exp) (num big.lo) (num big.hi) ws (text neg.exp) (fieldsOf big.fields))))
            |> Array.ofList
        // pass 3: the divisors, on what a received message can carry, in the final type (a division by 0 is SIGFPE)
        let groups3, _ = analyse args (fun i -> CDecoderValues types2.[i]) seq exp
        groups3 |> List.iteri (fun i g ->
            g.divisions |> List.iter (fun d ->
                let ok =
                    match types2.[i] with
                    | SignedEvaluation      -> not (holdsZero d.divisor)
                    | UnsignedEvaluation    -> d.divisor.lo > 0I && List.forall fitsUnsigned d.subtree
                match ok with
                | true  -> ()
                | false ->
                    let what = match holdsZero d.divisor with true -> "be 0" | false -> "wrap to 0"
                    raise (Reject (nodeLoc d.exp, sprintf "present-when expression: in a received message the %s '%s' of '%s' can %s%s; constrain the fields' types and ACN encodings so that it cannot" d.opText (text d.divisor.exp) (text d.exp) what (fieldsOf (d.subtree |> List.collect (fun n -> n.fields)))))))
        Ok (fieldGroups |> List.map (fun g -> types2.[g]))
    with Reject (l, msg) -> Error (l, msg)

/// Issue 422 addendum: a sub-expression of constants only whose computation leaves C's minimum `int` range
/// (-32767 .. 32767) is replaced by its value (printed like a named constant, so a negative value gets the unary
/// parentheses of Issue 416); every other sub-expression is printed as written. It changes the text of every backend
/// (C, Ada, Python, Rust, Scala) for such a constant sub-expression; no corpus expression has one.
let foldConstants (exp: AcnExpression) : AcnExpression =
    let rec value (e: AcnExpression) : (BigInteger * bool) option =     // value, every intermediate within C int
        let inInt (v: BigInteger) = cIntMin <= v && v <= cIntMax
        let bin e1 e2 f =
            match value e1, value e2 with
            | Some (a, ok1), Some (b, ok2) ->
                (match f a b with
                 | Some v -> Some (v, ok1 && ok2 && inInt v)
                 | None   -> None)
            | _ -> None
        match e with
        | IntegerConstantExp (v, _)             -> Some (v.Value, inInt v.Value)
        | AcnIntegerConstExp (_, v)             -> Some (v, inInt v)
        | MinusUnaryExpression (_, e1)          -> value e1 |> Option.map (fun (v, ok) -> -v, ok && inInt (-v))
        | AdditionExpression (_, e1, e2)        -> bin e1 e2 (fun a b -> Some (a + b))
        | SubtractionExpression (_, e1, e2)     -> bin e1 e2 (fun a b -> Some (a - b))
        | MultiplicationExpression (_, e1, e2)  -> bin e1 e2 (fun a b -> Some (a * b))
        | DivisionExpression (_, e1, e2)        -> bin e1 e2 (fun a b -> match b.IsZero with true -> None | false -> Some (BigInteger.Divide (a, b)))
        | ModuloExpression (_, e1, e2)          -> bin e1 e2 (fun a b -> match b.IsZero with true -> None | false -> Some (BigInteger.Remainder (a, b)))
        | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _ | NotUnaryExpression _
        | LessThanEqualExpression _ | LessThanExpression _ | GreaterThanEqualExpression _ | GreaterThanExpression _
        | EqualExpression _ | NotEqualExpression _ | AndExpression _ | OrExpression _ -> None
    let rec loop (e: AcnExpression) : AcnExpression =
        let isOperator =
            match e with
            | AdditionExpression _ | SubtractionExpression _ | MultiplicationExpression _ | DivisionExpression _
            | ModuloExpression _ -> true
            | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _
            | NotUnaryExpression _ | MinusUnaryExpression _ | LessThanEqualExpression _ | LessThanExpression _
            | GreaterThanEqualExpression _ | GreaterThanExpression _ | EqualExpression _ | NotEqualExpression _
            | AndExpression _ | OrExpression _ -> false
        match isOperator, value e with
        | true, Some (v, false) -> AcnIntegerConstExp ({ StringLoc.Value = text e; Location = nodeLoc e }, v)
        | _                     ->
            match e with
            | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _ -> e
            | NotUnaryExpression (l, e1)                -> NotUnaryExpression (l, loop e1)
            | MinusUnaryExpression (l, e1)              -> MinusUnaryExpression (l, loop e1)
            | AdditionExpression (l, e1, e2)            -> AdditionExpression (l, loop e1, loop e2)
            | SubtractionExpression (l, e1, e2)         -> SubtractionExpression (l, loop e1, loop e2)
            | MultiplicationExpression (l, e1, e2)      -> MultiplicationExpression (l, loop e1, loop e2)
            | DivisionExpression (l, e1, e2)            -> DivisionExpression (l, loop e1, loop e2)
            | ModuloExpression (l, e1, e2)              -> ModuloExpression (l, loop e1, loop e2)
            | LessThanEqualExpression (l, e1, e2)       -> LessThanEqualExpression (l, loop e1, loop e2)
            | LessThanExpression (l, e1, e2)            -> LessThanExpression (l, loop e1, loop e2)
            | GreaterThanEqualExpression (l, e1, e2)    -> GreaterThanEqualExpression (l, loop e1, loop e2)
            | GreaterThanExpression (l, e1, e2)         -> GreaterThanExpression (l, loop e1, loop e2)
            | EqualExpression (l, e1, e2)               -> EqualExpression (l, loop e1, loop e2)
            | NotEqualExpression (l, e1, e2)            -> NotEqualExpression (l, loop e1, loop e2)
            | AndExpression (l, e1, e2)                 -> AndExpression (l, loop e1, loop e2)
            | OrExpression (l, e1, e2)                  -> OrExpression (l, loop e1, loop e2)
    loop exp

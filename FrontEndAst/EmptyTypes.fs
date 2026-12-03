module EmptyTypes

// Types that no value satisfies (q/issues.md Issue 272, cycle i268a; George 2026-12-02: "a grammar with a type that
// cannot take a valid value is a user error").
//
// valueSet decides, three-valued, whether the constraints of a type admit a value: Empty is claimed only where the
// generated validators of every target reject every value. Each kind is judged on a finite set of representative values
// that is complete for the constraint shape (one value per region of the Boolean combination of the constraint's atoms)
// with the semantics of the generated validator, constraint by constraint (Asn1Fold evaluators); where a target's
// validator is known to deviate from ASN.1 (q/issues.md Issues 243, 263; REAL infinities / NaN; Float boards; a string
// literal holding a NUL) Empty is claimed only when every semantics gives Empty, else the answer is Undecided.
//
// checkAst rejects (rule E3 of details-docs/coverage/cycles/i268/spec.md section 2.2, with review-fable.md F3 / F4):
// (a) every node whose OWN constraints (cons: its own, a site's or an alias's; pushed WITH COMPONENT(S) ignored) admit
//     no value: a primitive node (type assignment, component, OPTIONAL component, alternative, element), a reference
//     node with constraints of its own whose referenced type assignment has values (an unconstrained reference, or one
//     to an empty type assignment, is never reported: the type assignment is, F3), a SEQUENCE OF whose admitted counts
//     all need an element while the element has values. SEQUENCE and CHOICE nodes are never reported themselves (their
//     emptiness comes from a reported child).
// (b) a type assignment whose type, WITH the constraints pushed into it (withcons), admits no value, unless that comes
//     only from an unconstrained reference to another such type assignment (which is reported instead).
// (c) a pushed constraint that empties a node where emptiness is absorbed (an OPTIONAL component, which is then
//     absent; another CHOICE alternative; a SEQUENCE OF that admits 0 elements) is accepted: the type has values. A
//     reference site's own WITH COMPONENTS is, after the merge, a push into the components (withcons), so it follows
//     (c) too (`a Base (WITH COMPONENTS {..., x (ALL EXCEPT (0..9))}) OPTIONAL` is accepted; with `a` mandatory the
//     enclosing type assignment is rejected by (b), at the type assignment).
// Undecided is accepted. The error is the one master gives for an empty intersection of PER ranges.

open System
open System.Numerics
open System.Collections.Generic
open System.Runtime.CompilerServices
open FsUtils
open CommonTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAstUtilFunctions

type ValueSet =
    | Empty
    | NonEmpty
    | Undecided

/// The search of one type ran out of its work budget: the answer is Undecided (review r2 #5)
exception private BudgetExhausted

/// A deterministic work budget per type, counted in atom evaluations (never wall time: the verdict is the same on every
/// machine): max(2*10^5, 500*A) for a constraint of A atoms and literals; one candidate costs A. Exhausted → Undecided
/// (accepted, never a false rejection).
type private Budget (atoms:int) =
    let cost = int64 (max atoms 1)
    let limit = max 200000L (500L * cost)
    let mutable used = 0L
    member _.Tick () =
        used <- used + cost
        match used > limit with
        | true  -> raise BudgetExhausted
        | false -> ()

let private budgeted (atoms:int) (search:Budget -> ValueSet) : ValueSet =
    try search (Budget atoms) with BudgetExhausted -> Undecided

let private ofExists (cands: seq<'a>) (accepts: 'a -> bool) (complete: bool) =
    match Seq.exists accepts cands with
    | true  -> NonEmpty
    | false ->
        match complete with
        | true  -> Empty
        | false -> Undecided

let private allOf (vs:ValueSet list) =
    match vs |> List.contains Empty, vs |> List.forall ((=) NonEmpty) with
    | true, (true | false) -> Empty
    | false, true          -> NonEmpty
    | false, false         -> Undecided

let private anyOf (vs:ValueSet list) =
    match vs |> List.contains NonEmpty, vs |> List.forall ((=) Empty) with
    | true, (true | false) -> NonEmpty
    | false, true          -> Empty
    | false, false         -> Undecided

/// INTEGER: the regions of a Boolean combination of ranges and single values are bounded by the named values e or
/// e +/- 1, so 0 and every e - 1, e, e + 1 is complete. An unsigned typedef validated against a negative literal
/// (Issue 263) deviates from ASN.1: never Empty then.
let integerSet (isUnsigned:bool) (allCons:IntegerTypeConstraint list) (cons:IntegerTypeConstraint list) =
    let es = cons |> List.collect Asn1Fold.rangeConEndpoints |> List.distinct
    let cands = 0I :: (es |> List.collect (fun e -> [e - 1I; e; e + 1I])) |> List.distinct
    let search (b:Budget) = ofExists cands (fun v -> b.Tick (); Asn1Fold.isValidValueRanged cons v) true
    // a literal outside the target's 64-bit integer (signed typedef: above INT64_MAX; any: outside INT64_MIN ..
    // UINT64_MAX) is read by the C compiler in a compiler-dependent type (gcc: __int128, others: unsigned long long):
    // a target-dependent spelling, as for strings (review a3 F3)
    let beyond64 =
        allCons |> List.collect Asn1Fold.rangeConEndpoints |> List.exists (fun v ->
            v < BigInteger Int64.MinValue || v > BigInteger UInt64.MaxValue || ((not isUnsigned) && v > BigInteger Int64.MaxValue))
    let deviates = Asn1Fold.unsignedWithNegativeLiteral isUnsigned allCons || beyond64
    match budgeted (cons |> List.sumBy (Asn1Fold.rangeConEndpoints >> List.length)) search, deviates with
    | Empty, true                           -> Undecided
    | Empty, false                          -> Empty
    | NonEmpty, (true | false)              -> NonEmpty
    | Undecided, (true | false)             -> Undecided

/// A REAL value against one constraint with IEEE 754 comparisons, in the shape the C / Ada validators print
/// (DastValidate2: a range is `a <= v && v <= b`, MIN / MAX bounds are not compared, ALL EXCEPT / EXCEPT negate), so
/// +/-infinity and NaN pass where the generated code lets them (review-fable.md F1)
let private realAccepts (v:float) (c:RealTypeConstraint) : bool =
    let lower (a:float) inclusive = if inclusive then a <= v else a < v
    let upper (b:float) inclusive = if inclusive then v <= b else v < b
    Asn1Fold.foldRangeTypeConstraint
        (fun _ e1 e2 _ s      -> e1 || e2, s)
        (fun _ e1 e2 s        -> e1 && e2, s)
        (fun _ e s            -> not e, s)
        (fun _ e1 e2 s        -> e1 && (not e2), s)
        (fun _ e s            -> e, s)
        (fun _ e1 e2 s        -> e1 || e2, s)
        (fun _ (x:float) s    -> v = x, s)
        (fun _ (a:float) (b:float) ai bi s -> lower a ai && upper b bi, s)
        (fun _ (a:float) ai s -> lower a ai, s)
        (fun _ (b:float) bi s -> upper b bi, s)
        c
        0 |> fst

let private realAcceptsAll (cons:RealTypeConstraint list) (v:float) = cons |> List.forall (realAccepts v)

/// The values a Float board (Ada msp430 / stm32, Asn1Real = Float) may give a REAL literal e: GNAT converts the printed
/// decimal text (round to 24 bits, truncation in the subnormal range), i.e. one of the two Floats around e. None where
/// that is not modelled (subnormal or beyond the Float range): the caller does not claim Empty.
let private floatChoices (e:float) : float list option =
    let minNormal = 1.1754943508222875e-38
    match e = 0.0, abs e < minNormal || abs e > float Single.MaxValue with
    | true, _      -> Some [0.0]
    | false, true  -> None
    | false, false ->
        let f = float32 e
        match float f = e with
        | true  -> Some [e]
        | false ->
            let lo, hi = (if float f < e then f, MathF.BitIncrement f else MathF.BitDecrement f, f)
            Some [float lo; float hi]

/// REAL, double semantics (the AST holds doubles; C ws 8 and Ada x86 store doubles; C -fpWordSize 4 stores a subset of
/// them, floats, and compares them with the double literals): 0, every endpoint e, the doubles next to it. Undecided when
/// an endpoint is not finite, when two consecutive endpoints are adjacent doubles (an open region between them holds
/// reals but no double), when +/-infinity or NaN passes the validator's comparisons, or when a Float board's rounding of
/// the literals may leave a value.
let private realSetB (b:Budget) (cons:RealTypeConstraint list) =
    let accAll (cs:RealTypeConstraint list) (v:float) = b.Tick (); realAcceptsAll cs v
    let es = cons |> List.collect Asn1Fold.rangeConEndpoints |> List.distinct |> List.sort
    match es |> List.forall Double.IsFinite with
    | false -> Undecided
    | true  ->
        let finiteCands (es:float list) (next:float -> float) (prev:float -> float) =
            0.0 :: es @ (es |> List.map next) @ (es |> List.map prev) |> List.filter Double.IsFinite
        let adjacent = es |> List.pairwise |> List.exists (fun (a, b) -> Math.BitIncrement a >= b)
        let specials (cons:RealTypeConstraint list) = [infinity; -infinity; nan] |> List.exists (accAll cons)
        match ofExists (finiteCands es Math.BitIncrement Math.BitDecrement) (accAll cons) (not adjacent) with
        | NonEmpty  -> NonEmpty
        | Undecided -> Undecided
        | Empty when specials cons -> Undecided
        | Empty ->
            // every target: also empty on a Float board, for every rounding of the literals (at most 2^8 cases)
            let choices = es |> List.map (fun e -> floatChoices e |> Option.map (fun cs -> e, cs))
            match choices |> List.forall Option.isSome with
            | false -> Undecided
            | true  ->
                let choices = choices |> List.choose id
                match choices |> List.filter (fun (_, cs) -> cs.Length > 1) |> List.length > 8 with
                | true  -> Undecided
                | false ->
                    let combos =
                        choices |> List.fold (fun acc (e, cs) -> acc |> List.collect (fun m -> cs |> List.map (fun c -> Map.add e c m))) [Map.empty]
                    let floatEmpty (m:Map<float, float>) =
                        let mapped = cons |> List.map (Asn1Fold.mapRangeConValues (fun v -> m.[v]))
                        let fes = es |> List.map (fun e -> m.[e]) |> List.distinct
                        let next (v:float) = float (MathF.BitIncrement (float32 v))
                        let prev (v:float) = float (MathF.BitDecrement (float32 v))
                        not (finiteCands fes next prev |> List.exists (accAll mapped)) && not (specials mapped)
                    match combos |> List.forall floatEmpty with
                    | true  -> Empty
                    | false -> Undecided

let realSet (cons:RealTypeConstraint list) =
    budgeted (cons |> List.sumBy (Asn1Fold.rangeConEndpoints >> List.length)) (fun b -> realSetB b cons)

/// The number of single values of a generic constraint (its work-budget size)
let private genericAtoms (cons:GenericConstraint<'v> list) =
    cons |> List.sumBy (fun c ->
        Asn1Fold.foldGenericConstraint
            (fun _ e1 e2 _ s -> e1 + e2, s) (fun _ e1 e2 s -> e1 + e2, s) (fun _ e s -> e, s)
            (fun _ e1 e2 s -> e1 + e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 + e2, s)
            (fun _ _ s -> 1, s) c 0 |> fst)

let boolSet (cons:BoolConstraint list) =
    budgeted (genericAtoms cons) (fun b -> ofExists [false; true] (fun v -> b.Tick (); Asn1Fold.isValidValueGeneric cons (=) v) true)

let enumSet (o:Enumerated) (cons:EnumConstraint list) =
    budgeted (genericAtoms cons) (fun b ->
        ofExists o.items (fun it -> b.Tick (); Asn1Fold.isValidValueGeneric cons (fun a (b:NamedItem) -> a = b.Name.Value) it) true)

/// OBJECT IDENTIFIER / RELATIVE-OID: the atoms are single values, so every literal and one value equal to none
let oidSet (cons:ObjectIdConstraint list) =
    let arcsOf (cv:ObjectIdentifierValue) = (DAst.Asn1DefinedObjectIdentifierValue (fst cv, snd cv)).Values |> List.map fst
    let lits =
        cons |> List.collect (fun c ->
            Asn1Fold.foldGenericConstraint
                (fun _ e1 e2 _ s -> e1 @ e2, s) (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s)
                (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 @ e2, s)
                (fun _ (v:ObjectIdentifierValue) s -> [arcsOf v], s) c 0 |> fst)
    let fresh = (match lits with [] -> [0I; 1I] | _ :: _ -> (lits |> List.maxBy List.length) @ [0I; 0I])
    budgeted (genericAtoms cons) (fun b ->
        ofExists (lits @ [fresh]) (fun arcs -> b.Tick (); cons |> List.forall (fun c -> Asn1Fold.evalGenericCon c (fun cv a -> arcsOf cv = a) arcs)) true)

/// Representative sizes (completeness argument of the size dimension, review r2 #1): every size a constraint names is a
/// breakpoint — a SIZE endpoint (Asn1Fold.sizableConSizes / stringConSizes already give e - 1, e, e + 1) and **every
/// literal length** L (litLengths gives L - 1, L, L + 1) — plus 0, 1 and the PER bounds. Between breakpoints every SIZE
/// atom has one value and no literal has that length, so all lengths of such an interval are judged alike except by
/// "a value of this length equal to no literal exists" (OCTET / BIT: always there) and, for strings, "|S| <= n" (true
/// for the larger lengths): the interval's smallest and largest lengths — its ends, which are breakpoint neighbours —
/// represent it; a length holding literals is a breakpoint itself (judged by region counting). The same rule as INTEGER
/// ("every named number +/- 1") applied to the lengths; SEQUENCE OF has no literals (single values: Undecided).
let private litLengths (lens:BigInteger list) = lens |> List.collect (fun n -> [n - 1I; n; n + 1I])

let private sizeCands (named:BigInteger list) (extra:BigInteger list) =
    (named @ extra @ [0I; 1I]) |> List.filter (fun n -> n >= 0I && n <= BigInteger UInt32.MaxValue) |> List.distinct |> List.sort

/// The validator semantics of SIZE for a sizeable type: (hasCount, the only size a value can have). On a fixed-size
/// typedef the validator treats every SIZE constraint as TRUE (Issue 243) and the value has the typedef's size; Empty is
/// claimed only when it holds under that rule and under the ASN.1 one.
let private sizeSemantics (r:AstRoot) (t:Asn1Type) =
    match typedefIsFixedSize r t with
    | true  -> [(true, None); (false, Some (typedefSizeableMaxSize r t))]
    | false -> [(true, None)]

/// OCTET / BIT STRING: a candidate is (size, Some literal) or (size, None = a value of that size equal to no literal,
/// when one exists)
let private sizeableSet (semantics:(bool * BigInteger option) list) (cons:SizableTypeConstraint<'v> list) (litOf:'v -> 'k) (sizeOfLit:'k -> BigInteger) (bitsPerUnit:int) (extra:BigInteger list) =
    let lits =
        cons |> List.collect (fun c ->
            Asn1Fold.foldSizableTypeConstraint2
                (fun _ e1 e2 _ s -> e1 @ e2, s) (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s)
                (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 @ e2, s)
                (fun _ v s -> [litOf v], s) (fun _ _ s -> [], s) c 0 |> fst) |> List.distinct
    let fixedSizes = semantics |> List.choose snd
    let sizes = sizeCands (cons |> List.collect Asn1Fold.sizableConSizes) (extra @ litLengths (lits |> List.map sizeOfLit) @ fixedSizes)
    let cands =
        (lits |> List.map (fun l -> (sizeOfLit l, Some l))) @
        (sizes |> List.choose (fun n ->
            let nLits = lits |> List.filter (fun l -> sizeOfLit l = n) |> List.length
            let total = if n * BigInteger bitsPerUnit > 64I then None else Some (BigInteger.Pow (2I, int n * bitsPerUnit))
            match total with
            | Some t when BigInteger nLits >= t -> None
            | Some _ | None -> Some (n, None)))
    let accepts (b:Budget) (n, lit) =
        semantics |> List.exists (fun (hasCount, fixedN) ->
            b.Tick ()
            (match fixedN with Some fn -> n = fn | None -> true) &&
            cons |> List.forall (fun c ->
                Asn1Fold.evalSizableCon hasCount (fun (n, _) -> n) (fun cv (_, l) -> match l with Some l -> litOf cv = l | None -> false) c (n, lit)))
    let atoms = lits.Length + (cons |> List.collect Asn1Fold.sizableConSizes |> List.length) / 3
    budgeted atoms (fun b -> ofExists cands (accepts b) true)

let private octetSet semantics (o:OctetString) (cons:OctetStringConstraint list) =
    sizeableSet semantics cons (fun (v:OctetStringValue, _) -> v |> List.map (fun b -> b.Value)) (fun l -> BigInteger (List.length l)) 8 [o.minSize.uper; o.maxSize.uper]

let private bitSet semantics (o:BitString) (cons:BitStringConstraint list) =
    sizeableSet semantics cons (fun (v:BitStringValue, _) -> v.Value) (fun (l:string) -> BigInteger l.Length) 1 [o.minSize.uper; o.maxSize.uper]

let rec private strAlphabetAtoms (c:IA5StringConstraint) : CharTypeConstraint list =
    match c with
    | StrUnionConstraint (_, c1, c2, _) | StrIntersectionConstraint (_, c1, c2) | StrRootConstraint2 (_, c1, c2)
    | StrExceptConstraint (_, c1, c2) -> strAlphabetAtoms c1 @ strAlphabetAtoms c2
    | StrRootConstraint (_, c1) | StrAllExceptConstraint (_, c1) -> strAlphabetAtoms c1
    | StrSingleValueConstraint _ | StrSizeConstraint _ -> []
    | AlphabetConstraint (_, ac) -> [ac]

let rec private strLiterals (c:IA5StringConstraint) : string list =
    match c with
    | StrUnionConstraint (_, c1, c2, _) | StrIntersectionConstraint (_, c1, c2) | StrRootConstraint2 (_, c1, c2)
    | StrExceptConstraint (_, c1, c2) -> strLiterals c1 @ strLiterals c2
    | StrRootConstraint (_, c1) | StrAllExceptConstraint (_, c1) -> strLiterals c1
    | StrSingleValueConstraint (_, v) -> [v]
    | StrSizeConstraint _ | AlphabetConstraint _ -> []

let private charLiterals (c:CharTypeConstraint) : string list =
    Asn1Fold.foldRangeTypeConstraint
        (fun _ e1 e2 _ s -> e1 @ e2, s) (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s)
        (fun _ e1 e2 s -> e1 @ e2, s) (fun _ e s -> e, s) (fun _ e1 e2 s -> e1 @ e2, s)
        (fun _ (v:string) s -> [v], s) (fun _ _ _ _ _ s -> [], s) (fun _ _ _ s -> [], s) (fun _ _ _ s -> [], s) c 0 |> fst

/// IA5String / NumericString: the characters are grouped in classes by their membership in every FROM atom; a value is
/// judged by its length, the set of classes its characters come from and whether it equals a literal. Representatives:
/// every literal, the empty string, and for each representative size n and each non-empty set S of at most n classes a
/// string with one character of each class of S equal to no literal, when the region holds one (it has more strings
/// than literals). The characters are 0..255 (what C and Ada store, NUL included as a superset) for IA5String and
/// NumericString: the validators check only the constraint's FROM atoms. Literals are compared both as the validator
/// does (one longer than the type's maximum is never equal) and in full. Undecided: a literal the targets may spell
/// differently (NUL, "??", control or non-ASCII characters), more than 10 classes, or an exhausted work budget.
/// The character classes of a string constraint: the characters the targets store (C char, Ada Character: 0..255), for
/// IA5String and NumericString alike (the validators judge only the constraint's own FROM atoms, not the built-in
/// alphabet, review r2 #3), grouped by their membership in every FROM atom (also the init candidates of cycle i268b,
/// DAstInitialize.stringInitValue)
let stringCharClasses (cons:IA5StringConstraint list) : char list list =
    let alphabet = [ for i in 0 .. 255 -> char i ]
    let atoms = cons |> List.collect strAlphabetAtoms
    alphabet |> List.groupBy (fun ch -> atoms |> List.map (fun a -> Asn1Fold.evalCharCon id a ch)) |> List.map snd

/// The non-empty sets of class indices 0 .. nClasses - 1, built lazily as bit masks in this order: the full set, the
/// single classes, then the rest (largest first): a value of a union of FROM atoms lies in one class, of an intersection
/// / complement in all of them (review a3 F2)
let stringClassSubsets (nClasses:int) : seq<Set<int>> =
    let popCount (m:int) = System.Numerics.BitOperations.PopCount (uint32 m)
    let full = (1 <<< nClasses) - 1
    let toSet (m:int) = Set.ofList [ for i in 0 .. nClasses - 1 do if m &&& (1 <<< i) <> 0 then yield i ]
    seq {
        yield full
        for i in 0 .. nClasses - 1 do
            if (1 <<< i) <> full then yield 1 <<< i
        for k in nClasses - 1 .. -1 .. 2 do
            for m in 1 .. full - 1 do
                if popCount m = k then yield m }
    |> Seq.map toSet

let stringSet (isNumeric:bool) (maxChars:BigInteger) (storeMax:BigInteger) (extraSizes:BigInteger list) (cons:IA5StringConstraint list) =
    let lits = cons |> List.collect strLiterals |> List.distinct
    let atoms = cons |> List.collect strAlphabetAtoms
    let classes = stringCharClasses cons
    // a literal whose printed text the targets may read differently: NUL (C strcmp / strchr stop there), a C trigraph
    // "??x" (ISO C reads "??=" as "#", review r2 #2, q/issues.md Issue 278), a control or non-ASCII character (escaped /
    // encoded by the printers)
    let targetSpelling (l:string) =
        l.Contains "??" || (l |> Seq.exists (fun ch -> int ch < 32 || int ch > 126))
    let spelled = (lits @ (atoms |> List.collect charLiterals)) |> List.exists targetSpelling
    match spelled || classes.Length > 10 with
    | true  -> Undecided
    | false ->
      budgeted (lits.Length + atoms.Length + (cons |> List.collect Asn1Fold.stringConSizes |> List.length) / 3) (fun b ->
        // descending: a value usually lies at a large size in a large set of classes (the budget is the bound)
        // no target stores a string longer than its typedef's array (storeMax): such lengths are no witness (review a3
        // F2: the first size tried was max + 1, where every class set fails)
        let sizes =
            sizeCands (cons |> List.collect Asn1Fold.stringConSizes) (extraSizes @ litLengths (lits |> List.map (fun l -> BigInteger l.Length)))
            |> List.filter (fun n -> n <= storeMax) |> List.rev
        let nClasses = classes.Length
        let classOf = classes |> List.mapi (fun i cl -> cl |> List.map (fun ch -> ch, i)) |> List.concat |> Map.ofList
        // the set of classes of a literal (None: a character outside the alphabet, the literal is in no region)
        let litClasses (l:string) =
            let ids = l |> Seq.map (fun ch -> classOf.TryFind ch) |> Seq.toList
            match ids |> List.forall Option.isSome with
            | true  -> Some (ids |> List.choose id |> Set.ofList)
            | false -> None
        // the class sets (stringClassSubsets: full set, single classes, the rest largest first)
        let subsets : seq<Set<int>> = stringClassSubsets nClasses
        // the number of strings of length n whose characters come from exactly the classes s (inclusion-exclusion)
        let regionSize (n:int) (s:Set<int>) =
            let ids = Set.toList s
            [ for m in 0 .. (1 <<< ids.Length) - 1 ->
                let t = ids |> List.indexed |> List.filter (fun (j, _) -> m &&& (1 <<< j) <> 0) |> List.map snd
                let size = t |> List.sumBy (fun i -> classes.[i].Length)
                let sign = if (ids.Length - t.Length) % 2 = 0 then 1I else -1I
                b.Tick ()
                sign * BigInteger.Pow (BigInteger size, n) ] |> List.sum
        let evalOne (n:BigInteger) (chars:char list) (built:string option) =
            [maxChars; BigInteger UInt32.MaxValue] |> List.exists (fun cap ->
                b.Tick ()
                cons |> List.forall (fun c ->
                    Asn1Fold.evalStringConOf id cap n (fun pred -> chars |> List.forall pred)
                        (fun lit -> match built with Some b -> b = lit | None -> false) c))
        // a literal is judged as itself; a region (size n, classes s) holds a value equal to no literal when it has more
        // strings than literals, judged by one character of each class of s
        let freshInRegion (n:BigInteger) (s:Set<int>) =
            match BigInteger s.Count <= n with
            | false -> false
            | true  ->
                let inRegion = lits |> List.filter (fun l -> BigInteger l.Length = n && litClasses l = Some s) |> List.length
                inRegion = 0 || regionSize (int n) s > BigInteger inRegion
        let found =
            (lits |> List.exists (fun l -> evalOne (BigInteger l.Length) (Seq.toList l |> List.distinct) (Some l))) ||
            (sizes |> List.exists (fun n ->
                match n = 0I with
                | true  -> evalOne 0I [] (Some "")
                | false ->
                    subsets |> Seq.exists (fun s ->
                        BigInteger s.Count <= n && evalOne n (s |> Set.toList |> List.map (fun i -> List.head classes.[i])) None && freshInRegion n s)))
        match found with
        | true  -> NonEmpty
        | false -> Empty)

/// The count n of a SEQUENCE OF against one constraint, as the generated validator judges it (None: not decided here).
/// conj: the constraint stands in a conjunctive position (a list element, a side of an intersection, the root of an
/// extensible constraint without additions: the validator checks the root only), where a WITH COMPONENT constrains the
/// elements (the element is judged with it, see seqOfElementCons; TRUE for the count). sizeTrue: the validator's rule
/// for a fixed-size typedef (Issue 243): every SIZE constraint is TRUE.
let rec private seqOfCount (sizeTrue:bool) (conj:bool) (n:BigInteger) (c:SequenceOfConstraint) : bool option =
    let rc = seqOfCount sizeTrue false n
    match c with
    | SeqOfSizeUnionConstraint (_, a, b, _)     -> Option.map2 (||) (rc a) (rc b)
    | SeqOfSizeIntersectionConstraint (_, a, b) -> Option.map2 (&&) (seqOfCount sizeTrue conj n a) (seqOfCount sizeTrue conj n b)
    | SeqOfSizeAllExceptConstraint (_, a)       -> Option.map not (rc a)
    | SeqOfSizeExceptConstraint (_, a, b)       -> Option.map2 (fun x y -> x && not y) (rc a) (rc b)
    | SeqOfSizeRootConstraint (_, a)            -> seqOfCount sizeTrue conj n a
    | SeqOfSizeRootConstraint2 (_, a, b)        -> Option.map2 (||) (rc a) (rc b)
    | SeqOfSizeSingleValueConstraint _          -> None
    | SeqOfSizeConstraint (_, ic)               ->
        match sizeTrue with
        | true  -> Some true
        | false -> Some (n <= BigInteger UInt32.MaxValue && Asn1Fold.evalRangeCon ic (uint32 n))
    | SeqOfSeqWithComponentConstraint _         ->
        match conj with
        | true  -> Some true
        | false -> None

/// The WITH COMPONENT constraints of a SEQUENCE OF constraint in conjunctive positions (see seqOfCount)
let rec private seqOfElementCons (c:SequenceOfConstraint) : AnyConstraint list =
    match c with
    | SeqOfSizeIntersectionConstraint (_, a, b) -> seqOfElementCons a @ seqOfElementCons b
    | SeqOfSizeRootConstraint (_, a)            -> seqOfElementCons a
    | SeqOfSeqWithComponentConstraint (_, ac, _) -> [ac]
    | SeqOfSizeUnionConstraint _ | SeqOfSizeAllExceptConstraint _ | SeqOfSizeExceptConstraint _
    | SeqOfSizeRootConstraint2 _ | SeqOfSizeSingleValueConstraint _ | SeqOfSizeConstraint _ -> []

/// The SIZE endpoints of a SEQUENCE OF constraint and their neighbours (also the init count candidates, DAstInitialize
/// seqOfInitCount, cycle i268b)
let rec seqOfSizes (c:SequenceOfConstraint) : BigInteger list =
    match c with
    | SeqOfSizeUnionConstraint (_, a, b, _) | SeqOfSizeIntersectionConstraint (_, a, b)
    | SeqOfSizeExceptConstraint (_, a, b) | SeqOfSizeRootConstraint2 (_, a, b) -> seqOfSizes a @ seqOfSizes b
    | SeqOfSizeAllExceptConstraint (_, a) | SeqOfSizeRootConstraint (_, a) -> seqOfSizes a
    | SeqOfSizeSingleValueConstraint _ | SeqOfSeqWithComponentConstraint _ -> []
    | SeqOfSizeConstraint (_, ic) -> Asn1Fold.rangeConEndpoints ic |> List.map BigInteger |> List.collect (fun n -> [n - 1I; n; n + 1I])

let private seqConPushed (c:SeqOrChoiceConstraint<'v>) =
    match c with
    | SeqOrChWithComponentsConstraint _ -> true
    | SeqOrChUnionConstraint _ | SeqOrChIntersectionConstraint _ | SeqOrChAllExceptConstraint _ | SeqOrChExceptConstraint _
    | SeqOrChRootConstraint _ | SeqOrChRootConstraint2 _ | SeqOrChSingleValueConstraint _ -> false

/// The WITH COMPONENTS of a SEQUENCE / CHOICE constraint in conjunctive positions: list elements, both sides of an
/// intersection, the root of an extensible constraint without additions (DastValidate2 con_root: the root only); their
/// marks and component constraints all hold (the validator ANDs them, ValidationCodeBlock_Multiple_And). complete =
/// false when a constraint is not of that form (union, EXCEPT, ALL EXCEPT, extension additions, a single value)
let rec private seqConjuncts (c:SeqOrChoiceConstraint<'v>) : NamedConstraint list * bool =
    match c with
    | SeqOrChWithComponentsConstraint (_, ncs)  -> ncs, true
    | SeqOrChIntersectionConstraint (_, a, b)   ->
        let (x, cx), (y, cy) = seqConjuncts a, seqConjuncts b
        x @ y, cx && cy
    | SeqOrChRootConstraint (_, a)              -> seqConjuncts a
    | SeqOrChUnionConstraint _ | SeqOrChAllExceptConstraint _ | SeqOrChExceptConstraint _
    | SeqOrChRootConstraint2 _ | SeqOrChSingleValueConstraint _ -> [], false

let private allConjuncts (cons:SeqOrChoiceConstraint<'v> list) : NamedConstraint list * bool =
    let parts = cons |> List.map seqConjuncts
    parts |> List.collect fst, parts |> List.forall snd

/// The marks a component gets from WITH COMPONENTS conjuncts
let private marksOf (ncs:NamedConstraint list) (name:string) : bool * bool =
    let marks = ncs |> List.filter (fun nc -> nc.Name.Value = name) |> List.map (fun nc -> nc.Mark)
    let isPresent m = match m with Asn1Ast.MarkPresent -> true | Asn1Ast.MarkAbsent | Asn1Ast.NoMark | Asn1Ast.MarkOptional -> false
    let isAbsent m = match m with Asn1Ast.MarkAbsent -> true | Asn1Ast.MarkPresent | Asn1Ast.NoMark | Asn1Ast.MarkOptional -> false
    marks |> List.exists isPresent, marks |> List.exists isAbsent

/// t with one more (pushed) constraint, when the constraint is of t's kind (None: not modelled, the caller is
/// Undecided); a reference gets it on its resolved type
let rec private withExtra (t:Asn1Type) (ac:AnyConstraint) : Asn1Type option =
    let k kind = Some {t with Kind = kind}
    match t.Kind with
    | ReferenceType rf ->
        withExtra rf.resolvedType ac |> Option.map (fun rt -> {t with Kind = ReferenceType {rf with resolvedType = rt; hasConstraints = true}})
    | Integer o ->
        match ac with
        | IntegerTypeConstraint c -> k (Integer {o with withcons = o.withcons @ [c]})
        | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | Real o ->
        match ac with
        | RealTypeConstraint c -> k (Real {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | IA5String o | NumericString o ->
        match ac with
        | IA5StringConstraint c ->
            let o2 = {o with withcons = o.withcons @ [c]}
            match t.Kind with
            | NumericString _ -> k (NumericString o2)
            | IA5String _ | Integer _ | Real _ | OctetString _ | NullType _ | TimeType _ | BitString _ | Boolean _ | Enumerated _
            | SequenceOf _ | Sequence _ | Choice _ | ObjectIdentifier _ | ReferenceType _ -> k (IA5String o2)
        | IntegerTypeConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | OctetString o ->
        match ac with
        | OctetStringConstraint c -> k (OctetString {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | BitStringConstraint _ | BoolConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | BitString o ->
        match ac with
        | BitStringConstraint c -> k (BitString {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BoolConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | Boolean o ->
        match ac with
        | BoolConstraint c -> k (Boolean {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | EnumConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | Enumerated o ->
        match ac with
        | EnumConstraint c -> k (Enumerated {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | ObjectIdentifier o ->
        match ac with
        | ObjectIdConstraint c -> k (ObjectIdentifier {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | SequenceOf o ->
        match ac with
        | SequenceOfConstraint c -> k (SequenceOf {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | ObjectIdConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | Sequence o ->
        match ac with
        | SeqConstraint c -> k (Sequence {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | ObjectIdConstraint _ | SequenceOfConstraint _ | ChoiceConstraint _ | NullConstraint | TimeConstraint _ -> None
    | Choice o ->
        match ac with
        | ChoiceConstraint c -> k (Choice {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | NullConstraint | TimeConstraint _ -> None
    | NullType _ ->
        match ac with
        | NullConstraint -> Some t
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | TimeConstraint _ -> None
    | TimeType o ->
        match ac with
        | TimeConstraint c -> k (TimeType {o with withcons = o.withcons @ [c]})
        | IntegerTypeConstraint _ | IA5StringConstraint _ | RealTypeConstraint _ | OctetStringConstraint _ | BitStringConstraint _ | BoolConstraint _
        | EnumConstraint _ | ObjectIdConstraint _ | SequenceOfConstraint _ | SeqConstraint _ | ChoiceConstraint _ | NullConstraint -> None

let private withExtras (t:Asn1Type) (acs:AnyConstraint list) : Asn1Type option =
    acs |> List.fold (fun st ac -> st |> Option.bind (fun t -> withExtra t ac)) (Some t)

/// How a reference node is judged: by its resolved (merged) type, or, for an unconstrained reference, through the
/// referenced type assignment's verdict (refTas, memoised by name)
type private Ctx = {
    r           : AstRoot
    useWithcons : bool
    /// the verdict of a type assignment (module, name) reached by an unconstrained reference
    refTas      : string * string -> ValueSet
}

let rec private valueSetC (ctx:Ctx) (t:Asn1Type) : ValueSet =
    let r = ctx.r
    let pick (o:'c list) (w:'c list) = if ctx.useWithcons then o @ w else o
    // a component / alternative / element with the constraints of WITH COMPONENT(S) conjuncts (effective value set only:
    // in the own value set these are pushes, rule (c))
    let withConjuncts (ct:Asn1Type) (acs:AnyConstraint list) =
        match acs with
        | []     -> valueSetC ctx ct
        | _ :: _ ->
            match withExtras ct acs with
            | Some ct2 -> valueSetC ctx ct2
            | None     -> Undecided
    match t.Kind with
    | Integer o          -> integerSet o.isUnsigned o.AllCons (pick o.cons o.withcons)
    | Real o             -> realSet (pick o.cons o.withcons)
    | Boolean o          -> boolSet (pick o.cons o.withcons)
    | Enumerated o       -> enumSet o (pick o.cons o.withcons)
    | ObjectIdentifier o -> oidSet (pick o.cons o.withcons)
    | OctetString o      -> octetSet (sizeSemantics r t) o (pick o.cons o.withcons)
    | BitString o        -> bitSet (sizeSemantics r t) o (pick o.cons o.withcons)
    | IA5String o
    | NumericString o    -> stringSet o.isNumeric o.maxSize.uper (typedefMaxSize r t) [o.minSize.uper; o.maxSize.uper] (pick o.cons o.withcons)
    | NullType _         -> NonEmpty
    | TimeType _         -> Undecided
    | ReferenceType rf   ->
        match rf.hasConstraints with
        | false -> ctx.refTas (rf.modName.Value, rf.tasName.Value)
        | true  -> valueSetC ctx rf.resolvedType
    | SequenceOf o       ->
        let cons = pick o.cons o.withcons
        let child =
            match ctx.useWithcons with
            | true  -> withConjuncts o.child (cons |> List.collect seqOfElementCons)
            | false -> valueSetC ctx o.child
        let fixedSize = match typedefIsFixedSize r t with true -> Some (typedefSizeableMaxSize r t) | false -> None
        let sizes = sizeCands (cons |> List.collect seqOfSizes) ([o.minSize.uper; o.maxSize.uper] @ Option.toList fixedSize)
        let budget = Budget (cons.Length)
        let admitted (sizeTrue:bool) (n:BigInteger) =
            budget.Tick ()
            cons |> List.map (seqOfCount sizeTrue true n)
            |> List.fold (fun acc v -> Option.map2 (&&) acc v) (Some true)
        let verdict (n:BigInteger, adm:bool option) =
            match adm, n = 0I with
            | Some false, (true | false) -> Empty
            | Some true, true -> NonEmpty
            | Some true, false -> child
            | None, (true | false) -> Undecided
        // ASN.1 semantics over the representative counts, and (fixed-size typedef, Issue 243) the validator's: the value
        // has the typedef's size and every SIZE constraint is TRUE; Empty only when empty under both (review a1 F1)
        // every tick inside the handler (review a3 F1: an exhausted budget escaped as an internal error)
        try
            let asn1 = sizes |> List.map (fun n -> n, admitted false n)
            let validator =
                match fixedSize with
                | Some fs -> [fs, admitted true fs]
                | None    -> []
            (asn1 @ validator) |> List.map verdict |> anyOf
        with BudgetExhausted -> Undecided
    | Sequence o         ->
        let cons = pick o.cons o.withcons
        match ctx.useWithcons with
        | false ->
            let mandatory =
                o.children |> List.choose (fun c ->
                    match c with
                    | Asn1Child a ->
                        match a.Optionality with
                        | None | Some AlwaysPresent -> Some (valueSetC ctx a.Type)
                        | Some AlwaysAbsent | Some (Optional _) -> None
                    | AcnChild _ -> None)
            match allOf mandatory, cons |> List.forall seqConPushed with
            | Empty, (true | false)        -> Empty
            | NonEmpty, true               -> NonEmpty
            | NonEmpty, false              -> Undecided
            | Undecided, (true | false)    -> Undecided
        | true  ->
            // the marks and component constraints of every WITH COMPONENTS conjunct hold together (review a1 F2, F3): a
            // component marked PRESENT and ABSENT leaves no value; a present component needs a value under all of them
            let ncs, complete = allConjuncts cons
            let parts =
                o.children |> List.choose (fun c ->
                    match c with
                    | AcnChild _  -> None
                    | Asn1Child a ->
                        let markedPresent, markedAbsent = marksOf ncs a.Name.Value
                        let present =
                            markedPresent ||
                            (match a.Optionality with
                             | None | Some AlwaysPresent -> true
                             | Some AlwaysAbsent | Some (Optional _) -> false)
                        let absent =
                            markedAbsent ||
                            (match a.Optionality with
                             | Some AlwaysAbsent -> true
                             | None | Some AlwaysPresent | Some (Optional _) -> false)
                        match present, absent with
                        | true, true   -> Some Empty
                        | true, false  ->
                            let acs = ncs |> List.filter (fun nc -> nc.Name.Value = a.Name.Value) |> List.choose (fun nc -> nc.Constraint)
                            Some (withConjuncts a.Type acs)
                        | false, (true | false) -> None)
            match allOf parts, complete with
            | Empty, (true | false)        -> Empty
            | NonEmpty, true               -> NonEmpty
            | NonEmpty, false              -> Undecided
            | Undecided, (true | false)    -> Undecided
    | Choice o           ->
        let cons = pick o.cons o.withcons
        match ctx.useWithcons with
        | false ->
            let alts =
                o.children |> List.filter (fun c -> c.Optionality <> Some ChoiceAlwaysAbsent) |> List.map (fun c -> valueSetC ctx c.Type)
            match anyOf alts, cons |> List.forall seqConPushed with
            | Empty, (true | false)        -> Empty
            | NonEmpty, true               -> NonEmpty
            | NonEmpty, false              -> Undecided
            | Undecided, (true | false)    -> Undecided
        | true  ->
            // an alternative marked ABSENT is never selected; marked PRESENT, it is the only one; two different PRESENT
            // alternatives leave no value (the validator's two "kind == X" tests cannot both hold)
            let ncs, complete = allConjuncts cons
            let marked = o.children |> List.map (fun c -> c, marksOf ncs c.Name.Value)
            let absent (c:ChChildInfo, (_, markedAbsent)) =
                markedAbsent ||
                (match c.Optionality with
                 | Some ChoiceAlwaysAbsent -> true
                 | Some ChoiceAlwaysPresent | None -> false)
            let present (c:ChChildInfo, (markedPresent, _)) =
                markedPresent ||
                (match c.Optionality with
                 | Some ChoiceAlwaysPresent -> true
                 | Some ChoiceAlwaysAbsent | None -> false)
            let judge (selectable:(ChChildInfo * (bool * bool)) list) =
                let alts =
                    selectable |> List.map (fun (c, _) ->
                        let acs = ncs |> List.filter (fun nc -> nc.Name.Value = c.Name.Value) |> List.choose (fun nc -> nc.Constraint)
                        withConjuncts c.Type acs)
                match anyOf alts, complete with
                | Empty, (true | false)        -> Empty
                | NonEmpty, true               -> NonEmpty
                | NonEmpty, false              -> Undecided
                | Undecided, (true | false)    -> Undecided
            match marked |> List.filter present with
            | []           -> judge (marked |> List.filter (absent >> not))
            | [p]          -> judge ([p] |> List.filter (absent >> not))
            | _ :: _ :: _  -> Empty

/// Verdicts of type assignments by (module, name) and flag, per AstRoot (computed once; a cycle is Undecided)
let private tasMemo = ConditionalWeakTable<AstRoot, Dictionary<string * string * bool, ValueSet option>>()

let rec private tasVerdict (r:AstRoot) (useWithcons:bool) (key:string * string) : ValueSet =
    let memo = tasMemo.GetValue (r, fun _ -> Dictionary<_, _>())
    let k = (fst key, snd key, useWithcons)
    match memo.TryGetValue k with
    | true, Some v -> v
    | true, None   -> Undecided
    | false, _     ->
        match r.typeAssignmentsMap.TryFind key with
        | None     -> Undecided
        | Some tas ->
            memo.[k] <- None
            let v = valueSetC (ctxOf r useWithcons) tas.Type
            memo.[k] <- Some v
            v

and private ctxOf (r:AstRoot) (useWithcons:bool) : Ctx =
    {Ctx.r = r; useWithcons = useWithcons; refTas = tasVerdict r useWithcons}

/// Whether the constraints of t admit a value. useWithcons = false: the constraints of each node of t's own tree only
/// (cons), the pushed WITH COMPONENT(S) ignored; true: with them (withcons), the effective value set
let valueSet (r:AstRoot) (useWithcons:bool) (t:Asn1Type) : ValueSet = valueSetC (ctxOf r useWithcons) t

type EmptyTypeFinding = {
    loc     : SrcLoc
    /// 0: a primitive node; 1: a reference site or a SEQUENCE OF; 2: a type assignment empty with its pushes (b)
    rank    : int
    tasName : string
    path    : string
}

/// Every node checkAst would reject (rules (a) and (b) above)
let findEmptyTypes (r:AstRoot) : EmptyTypeFinding list =
    let own = valueSet r false
    let findings = List<EmptyTypeFinding>()
    let add rank tasName path (l:SrcLoc) = findings.Add {loc = l; rank = rank; tasName = tasName; path = path}
    // (a): the nodes of each type assignment's own tree; a reference is not entered (its type assignment is walked)
    let rec walk (tasName:string) (path:string) (t:Asn1Type) =
        match t.Kind with
        | Integer _ | Real _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | OctetString _ | BitString _
        | IA5String _ | NumericString _ ->
            match own t with
            | Empty -> add 0 tasName path t.Location
            | NonEmpty | Undecided -> ()
        | NullType _ | TimeType _ -> ()
        | ReferenceType rf ->
            match own t, tasVerdict r false (rf.modName.Value, rf.tasName.Value) with
            | Empty, Empty -> ()
            | Empty, (NonEmpty | Undecided) -> add 1 tasName path t.Location
            | (NonEmpty | Undecided), (Empty | NonEmpty | Undecided) -> ()
        | SequenceOf o ->
            match own t, own o.child with
            | Empty, Empty -> ()
            | Empty, (NonEmpty | Undecided) -> add 1 tasName path t.Location
            | (NonEmpty | Undecided), (Empty | NonEmpty | Undecided) -> ()
            walk tasName (path + ".#") o.child
        | Sequence o ->
            o.children |> List.iter (fun c ->
                match c with
                | Asn1Child a -> walk tasName (path + "." + a.Name.Value) a.Type
                | AcnChild _  -> ())
        | Choice o ->
            o.children |> List.iter (fun c -> walk tasName (path + "." + c.Name.Value) c.Type)
    let tases = r.Files |> List.collect (fun f -> f.Modules |> List.collect (fun m -> m.TypeAssignments |> List.map (fun tas -> m, tas)))
    tases |> List.iter (fun (m, tas) -> walk (m.Name.Value + "." + tas.Name.Value) tas.Name.Value tas.Type)
    // (b): empty with the pushed constraints. A type assignment is reported only when none of the type assignments its
    // own tree references (any reference node, constrained or not) is itself empty: the reference graph decides, not
    // the declaration order (review r2 #4). The graph is finite and a cycle is Undecided, so a minimal empty type
    // assignment exists and is always a finding (rank 0 / 1 inside it, or rank 2 here): no rejection is lost.
    let rec references (t:Asn1Type) : (string * string) list =
        match t.Kind with
        | ReferenceType rf -> [(rf.modName.Value, rf.tasName.Value)]
        | Sequence o ->
            o.children |> List.collect (fun c ->
                match c with
                | Asn1Child a -> references a.Type
                | AcnChild _  -> [])
        | Choice o     -> o.children |> List.collect (fun c -> references c.Type)
        | SequenceOf o -> references o.child
        | Integer _ | Real _ | IA5String _ | NumericString _ | OctetString _ | NullType _ | TimeType _ | BitString _
        | Boolean _ | Enumerated _ | ObjectIdentifier _ -> []
    let eff (m:Asn1Module) (tas:TypeAssignment) = tasVerdict r true (m.Name.Value, tas.Name.Value)
    tases |> List.iter (fun (m, tas) ->
        match own tas.Type, eff m tas with
        | (NonEmpty | Undecided), Empty ->
            let referencesEmpty =
                references tas.Type |> List.exists (fun key ->
                    match tasVerdict r true key with
                    | Empty -> true
                    | NonEmpty | Undecided -> false)
            match referencesEmpty with
            | false -> add 2 (m.Name.Value + "." + tas.Name.Value) tas.Name.Value tas.Type.Location
            | true  -> ()
        | Empty, (Empty | NonEmpty | Undecided)
        | (NonEmpty | Undecided), (NonEmpty | Undecided) -> ())
    findings |> Seq.toList |> List.sortBy (fun f -> f.rank, f.loc.srcFilename, f.loc.srcLine, f.loc.charPos)

/// The front-end check: the first finding (innermost kind first, then by position) is a located user error
let checkAst (r:AstRoot) =
    match findEmptyTypes r with
    | []     -> ()
    | f :: _ -> raise (SemanticError (f.loc, "The constraints defined for this type do not allow any value"))

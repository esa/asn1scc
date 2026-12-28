module CheckLongReferences


open System
open System.Numerics
open System.IO
open System.Xml.Linq
open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1Fold
open Asn1AcnAstUtilFunctions


let private addParameter (cur:AcnInsertedFieldDependencies) (asn1Type:Asn1Type) (p:AcnParameter) (d:AcnDependencyKind) =
    {acnDependencies = {AcnDependency.asn1Type = asn1Type.id; determinant = (AcnParameterDeterminant p); dependencyKind = d}::cur.acnDependencies }

let private addAcnChild (tasPositions:Map<ReferenceToType,int>) (cur:AcnInsertedFieldDependencies) (asn1Type:Asn1Type) (acnChild:AcnChild) (d:AcnDependencyKind) =
    let determinantPos =
        match tasPositions.ContainsKey acnChild.id with
        | true  -> tasPositions.[acnChild.id]
        | false ->
            let errMsg = sprintf "ACN determinant field '%s' not found in the dictionary" acnChild.id.AsString
            raise(SemanticError(acnChild.Name.Location, errMsg))

    let asn1TypePos    =
        match tasPositions.ContainsKey asn1Type.id with
        | true  -> tasPositions.[asn1Type.id]
        | false ->
            let errMsg = sprintf "ASN.1 TYPE '%s' not found in the dictionary" asn1Type.id.AsString
            raise(SemanticError(acnChild.Name.Location, errMsg))
    if asn1TypePos < determinantPos then
        let errMsg = sprintf "ACN determinant field '%s' must appear before ASN.1 type '%s'" acnChild.id.AsString asn1Type.id.AsString
        raise(SemanticError(acnChild.Name.Location, errMsg))
    {acnDependencies = {AcnDependency.asn1Type = asn1Type.id; determinant = (AcnChildDeterminant acnChild); dependencyKind = d}::cur.acnDependencies }

let private checkRelativePath (tasPositions:Map<ReferenceToType,int>) (curState:AcnInsertedFieldDependencies) (parents: Asn1Type list) (asn1TypeWithDependency:Asn1Type ) (visibleParameters:(ReferenceToType*AcnParameter) list) (RelativePath path : RelativePath) checkParameter checkAcnType =
    match path with
    | []        -> raise (BugErrorException("Invalid Argument"))
    | x1::_    ->
        match visibleParameters |> Seq.tryFind(fun (ref, p) -> p.name = x1.Value) with
        | Some  (rf,p)   ->
            //x1 is a parameter
            let d = checkParameter p
            addParameter curState asn1TypeWithDependency p d
        | None      ->
        (*
            //x1 is silbing child
            match parents |> List.rev with
            | []    -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" x1.Value)))
            | parent::_ ->
                match parent.Kind with
                | Sequence seq ->
                    match seq.children |> Seq.tryFind(fun (c:SeqChildInfo) -> c.Name = x1) with
                    | Some ch   ->
                        match ch with
                        | Asn1Child ch  -> raise(SemanticError(x1.Location, (sprintf "ASN.1 fields cannot act as encoding determinants. Remove field '%s' from the ASN.1 grammar and introduce it in the ACN grammar" x1.Value)))
                        | AcnChild ch  ->
                            let d = checkAcnType ch
                            addAcnChild tasPositions curState asn1TypeWithDependency ch d
                    | None      -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" x1.Value)))
                | _                 -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" x1.Value)))
                *)
//    | x1::_  ->
            //x1 may be a silbing child or a child to one of my parents
            // so, find the first parent that has a child x1

            let parSeq =
                let rec findSeq p =
                    match p.Kind with
                    | Sequence seq      -> seq.children |> Seq.exists(fun c -> c.Name = x1)
                    | ReferenceType ref ->findSeq ref.resolvedType
                    | _            -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))
                parents |>
                List.rev |>
                List.filter(fun z ->
                    match z.Kind with
                    | Sequence _ -> true
                    | ReferenceType r ->
                        match r.resolvedType.Kind with
                        | Sequence _  -> true
                        | _           -> false
                    | _ -> false ) |>  Seq.tryFind findSeq
            // The dependent component is present whenever the SEQUENCE where the path starts is: every step down to
            // it is a mandatory SEQUENCE component. An OPTIONAL component, a CHOICE alternative or a SEQUENCE OF
            // element on the way may be absent together with the determinant; the values where it is present and
            // the determinant is not are the user's responsibility (e.g. a chain of OPTIONAL components, each present
            // when a field of the one before says so: 25-ACNV2-BOUNDARIES/021).
            let dependencyAlwaysPresent =
                match parSeq with
                | None   -> false
                | Some p ->
                    let (ReferenceToType seqPath) = p.id
                    let (ReferenceToType dependencyPath) = asn1TypeWithDependency.id
                    List.isPrefixOf seqPath dependencyPath &&
                    dependencyPath |> List.skip seqPath.Length |> List.forall (fun n -> match n with SEQ_CHILD (_, false) -> true | _ -> false)
            // the ACN fields of an OPTIONAL component are not encoded when the component is absent, so a component
            // that is always present cannot depend on them (Issue 53)
            let checkComponentOnPathIsPresent (ch:Asn1Child) (x1:StringLoc) =
                match ch.Optionality, dependencyAlwaysPresent with
                | None, _
                | Some AlwaysPresent, _
                | Some AlwaysAbsent, false
                | Some (Optional _), false -> ()
                | Some AlwaysAbsent, true
                | Some (Optional _), true ->
                    let errMsg = sprintf "Invalid reference '%s': component '%s' is OPTIONAL, so the ACN fields inside it are not encoded when it is absent, but the component that depends on them is always present." (path |> Seq.StrJoin ".") x1.Value
                    raise(SemanticError(x1.Location, errMsg))
            let rec checkSeqWithPath (seq:Asn1Type) (path : StringLoc list)=
                match seq.Kind with
                | Sequence seq ->
                    match path with
                    | []       -> raise(BugErrorException "111")
                    | x1::[]   ->
                        match seq.children |> Seq.tryFind(fun c -> c.Name = x1) with
                        | None -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))
                        | Some ch ->
                            match ch with
                            | Asn1Child ch  -> raise(SemanticError(x1.Location, (sprintf "ASN.1 fields cannot act as encoding determinants. Remove field '%s' from the ASN.1 grammar and introduce it in the ACN grammar" x1.Value)))
                            | AcnChild ch  ->
                                let d = checkAcnType ch
                                addAcnChild tasPositions curState asn1TypeWithDependency ch d
                    | x1::xs     ->
                        match seq.children |> Seq.tryFind(fun c -> c.Name = x1) with
                        | None -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))
                        | Some ch ->
                            match ch with
                            | Asn1Child ch ->
                                checkComponentOnPathIsPresent ch x1
                                checkSeqWithPath ch.Type xs
                            | _            -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))
                | ReferenceType ref -> checkSeqWithPath ref.resolvedType path
                | _            -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))

            match parSeq with
            | None  -> raise(SemanticError(x1.Location, (sprintf "Invalid reference '%s'" (path |> Seq.StrJoin "."))))
            | Some p ->
                checkSeqWithPath p path


let checkParamIsActuallyInteger (r:AstRoot) (prmMod0:StringLoc) (tasName0:StringLoc) =
    let rec checkParamIsActuallyInteger_aux (r:AstRoot) (prmMod:StringLoc) (tasName:StringLoc) =
        match r.Modules |> Seq.tryFind(fun z -> z.Name.Value = prmMod.Value) with
        | None      -> raise(SemanticError (prmMod.Location, (sprintf "No module defined with name '%s'"  prmMod.Value)))
        | Some md   ->
            match md.TypeAssignments |> Seq.tryFind(fun z -> z.Name.Value = tasName.Value) with
            | None      -> raise(SemanticError (tasName.Location, (sprintf "No type assignment defined with name '%s' in module '%s'"  tasName.Value prmMod.Value)))
            | Some ts   ->
                match ts.Type.Kind with
                | Integer   intInfo     -> intInfo
                | ReferenceType refInfo -> checkParamIsActuallyInteger_aux r refInfo.modName refInfo.tasName
                | _                     ->
                    raise(SemanticError (tasName.Location, (sprintf "Type assignment '%s' defined in module '%s' does not resolve to an Integer"  tasName.Value prmMod.Value)))
    checkParamIsActuallyInteger_aux r prmMod0 tasName0

let sizeReference (r:AstRoot) (tasPositions:Map<ReferenceToType,int>) (curState:AcnInsertedFieldDependencies) (parents: Asn1Type list) (t:Asn1Type) (sizeMin:BigInteger) (sizeMax:BigInteger) (visibleParameters:(ReferenceToType*AcnParameter) list)  (rp :RelativePath  option) (d:AcnDependencyKind) =
    match rp with
    | None      -> curState
    | Some (RelativePath path) ->
        let loc = path.Head.Location

        let checkParameter (p:AcnParameter) =
            match p.asn1Type with
            | AcnPrmInteger acnInt ->
                d
            | AcnPrmRefType  (mdName,tsName)    ->
                let intInfo = checkParamIsActuallyInteger r mdName tsName
                d

            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting INTEGER got %s "  (p.asn1Type.ToString()))))
        let checkAcnType (c:AcnChild) =
            match c.Type with
            | AcnInteger    ai ->
                ai.checkIntHasEnoughSpace sizeMin sizeMax
                d
            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting INTEGER got %s "  (c.Type.AsString))))

        // first check the sizeable type is a fixed size type (i.e. sizeMin = sizeMax). In this case emit a user error
//        match sizeMin = sizeMax with
//        | true  -> raise(SemanticError(loc, (sprintf "size acn property cannot be assigned to fixed size types. To fix this error remove 'size %s'." (path |> Seq.StrJoin "."))))
//        | false ->
        checkRelativePath tasPositions curState parents t visibleParameters   (RelativePath path) checkParameter checkAcnType


/// Cycle h1 (option 3, George 2026-12-13): a HEX / BIT literal in present-when ('7F'H, '01111111'B) is the unsigned
/// number of its digits, and it is accepted only where that number is the determinant's wire bits, i.e. where an ICD's
/// hex value can be copied as is. None = accepted; Some d = the field is encoded otherwise (d says how). Accepted:
/// pos-int / twos-complement of a fixed size > 0, big-endian or at most 8 bits, and the uPER-like encoding of a
/// non-extensible range 0 .. N (N > 0). This decides from the class only; the value must also fit the wire bits as
/// that number (judgeHexBitLiteral). Rejected: little-endian 16 / 32 / 64, BCD, ASCII (also null-terminated), uPER-like with min <> 0,
/// unbounded or extensible, any field with a mapping function (the wire holds the mapped value), zero-width fields.
let hexBitWireMismatch (encClass:IntEncodingClass) (uperRange:BigIntegerUperRange) (cons:IntegerTypeConstraint list) (mappingFunction:MappingFunction option) : string option =
    // the extension test of DecodeOutcome.intHasExtension (an extension marker gives a root constraint)
    let hasExtension =
        cons |> List.exists (fun c ->
            match c with
            | RangeRootConstraint _ | RangeRootConstraint2 _ -> true
            | RangeUnionConstraint _ | RangeIntersectionConstraint _ | RangeAllExceptConstraint _ | RangeExceptConstraint _
            | RangeSingleValueConstraint _ | RangeConstraint _ | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _ -> false)
    let fixedSize (bits:BigInteger) =
        match bits > 0I with
        | true  -> None
        | false -> Some "zero bits wide"
    match mappingFunction with
    | Some (MappingFunction (_, fn)) -> Some (sprintf "encoded through the mapping function '%s'" fn.Value)
    | None ->
        match encClass with
        | PositiveInteger_ConstSize_8
        | PositiveInteger_ConstSize_big_endian_16
        | PositiveInteger_ConstSize_big_endian_32
        | PositiveInteger_ConstSize_big_endian_64
        | TwosComplement_ConstSize_8
        | TwosComplement_ConstSize_big_endian_16
        | TwosComplement_ConstSize_big_endian_32
        | TwosComplement_ConstSize_big_endian_64          -> None
        | PositiveInteger_ConstSize bits
        | TwosComplement_ConstSize bits                   -> fixedSize bits      // other sizes are big-endian only
        | PositiveInteger_ConstSize_little_endian_16
        | TwosComplement_ConstSize_little_endian_16       -> Some "little-endian (16 bits)"
        | PositiveInteger_ConstSize_little_endian_32
        | TwosComplement_ConstSize_little_endian_32       -> Some "little-endian (32 bits)"
        | PositiveInteger_ConstSize_little_endian_64
        | TwosComplement_ConstSize_little_endian_64       -> Some "little-endian (64 bits)"
        | BCD_ConstSize _
        | BCD_VarSize_NullTerminated _                    -> Some "BCD-encoded"
        | ASCII_ConstSize _
        | ASCII_VarSize_NullTerminated _
        | ASCII_UINT_ConstSize _
        | ASCII_UINT_VarSize_NullTerminated _             -> Some "ASCII-encoded"
        | Integer_uPER ->
            match hasExtension, uperRange with
            | true, _                                     -> Some "an extensible INTEGER (its encoding starts with an extension bit)"
            | false, Concrete (a, b) when a = 0I && b > 0I -> None
            | false, Concrete (a, b) when a = b           -> Some "zero bits wide (a single value)"
            | false, Concrete (a, b)                      -> Some (sprintf "encoded with the offset from its minimum (range %A .. %A: the wire holds the value minus %A)" a b a)
            | false, NegInf _
            | false, PosInf _
            | false, Full                                 -> Some "encoded without a fixed range (the number of bits varies)"

/// The error for a HEX / BIT literal whose number is not the wire bits of the field it is compared with (cycle h1).
let hexBitWireMismatchError (fieldText:string) (encodingText:string) (literal:string) (v:IntLoc) =
    SemanticError(v.Location, sprintf "%s is %s: %s would be the number %A, not the field's wire bits; write the value in decimal" fieldText encodingText literal v.Value)

/// A HEX / BIT literal in a present-when expression that is not an operand of '==' / '!=' compared directly with an
/// INTEGER field (cycle h1, George: rejected everywhere else).
let hexBitOutsideComparisonError (literal:string) (v:IntLoc) =
    SemanticError(v.Location, hexBitOutsideComparisonMessage literal v)

/// Cycle h1 (round 4, structural): everything a HEX / BIT literal must satisfy against one INTEGER field, the same
/// function in the three places a literal meets a field: a determinant field of the CHOICE form, every argument field
/// of a parameter determinant (every reference site), an operand of a present-when expression.
///   1. the encoding writes the number as plain binary (hexBitWireMismatch: class, mapping function, 0 bits);
///   2. the value fits the wire bits as that number = the Issue 357 ACN encoding range check (`intEncodingValueRange`;
///      for the accepted binary classes, with the twos-complement top bit spelled out);
///   3. the Issue 357 type range check: the value is one of the field type's values (`uperRange`; for the uPER-like
///      0 .. N this is also its wire range).
/// Raises the located error; every message ends with the decimal guidance. fieldText names the field ("Field 'k'",
/// plus the site for an argument). Decimal literals never come here (their checks are unchanged).
let judgeHexBitLiteral (fieldText:string) (encClass:IntEncodingClass) (uperRange:BigIntegerUperRange) (cons:IntegerTypeConstraint list) (mappingFunction:MappingFunction option) (literal:string) (v:IntLoc) : unit =
    let guidance = "write the value in decimal"
    match hexBitWireMismatch encClass uperRange cons mappingFunction with
    | Some enc -> raise (hexBitWireMismatchError fieldText enc literal v)
    | None ->
        // 2. the ACN encoding range (Issue 357 (b)); hexBitWireMismatch let only binary classes without mapping
        //    function through, whose range is EncRange
        let bitsOf (count:BigInteger) = int (count.GetBitLength()) - 1      // count = 2^n -> n
        match mappingFunction, AcnEncodingClasses.intEncodingValueRange encClass with
        | None, AcnEncodingClasses.EncRange (lo, hi) when v.Value < lo || hi < v.Value ->
            let n = bitsOf (hi - lo + 1I)
            match lo < 0I && v.Value < BigInteger.Pow(2I, n) with
            | true  -> raise (SemanticError(v.Location, sprintf "%s is twos-complement (%d bits): %s has its top bit set, so these wire bits are the number %A, not %A; %s" fieldText n literal (v.Value - BigInteger.Pow(2I, n)) v.Value guidance))
            | false -> raise (SemanticError(v.Location, sprintf "%s has %d wire bits: %s (the number %A) does not fit in them; %s" fieldText n literal v.Value guidance))
        // not reached (hexBitWireMismatch rejects 0-bit fields first); kept so that the match stays total
        | None, AcnEncodingClasses.EncNoValue ->
            raise (SemanticError(v.Location, sprintf "%s holds no value (its size is too small): %s (the number %A) cannot be encoded; %s" fieldText literal v.Value guidance))
        | None, AcnEncodingClasses.EncRange _
        | None, AcnEncodingClasses.EncNoFixedLimit
        // `Some _` not reached (hexBitWireMismatch rejects every mapping function first)
        | Some _, _ ->
            // 3. the field type's range (Issue 357 (a))
            let rangeText, inRange =
                match uperRange with
                | Concrete (a, b) -> sprintf "%A .. %A" a b, (a <= v.Value && v.Value <= b)
                | NegInf b        -> sprintf "MIN .. %A" b, v.Value <= b
                | PosInf a        -> sprintf "%A .. MAX" a, a <= v.Value
                | Full            -> "MIN .. MAX", true
            match inRange with
            | true  -> ()
            | false -> raise (SemanticError(v.Location, sprintf "%s holds the values %s: %s (the number %A) is not one of them; %s" fieldText rangeText literal v.Value guidance))

/// Cycle h1: the HEX / BIT literals of a present-when expression. Each must be an operand of '==' / '!=' whose other
/// operand is an INTEGER field (either order) that passes hexBitWireMismatch; anywhere else (ordering comparisons,
/// arithmetic, unary minus, a comparison with no field) it is an error. fieldOf resolves a field of the expression to
/// its name and INTEGER type (None: not an INTEGER).
type HexBitOperandField =
    | IntegerOperand of string*Integer      // a non-optional INTEGER child of the SEQUENCE: name, type
    | NotIntegerOperand                     // a resolved operand that is not an INTEGER (BOOLEAN, REAL, ...)
    | UnresolvedOperand                     // anything else: a path of several components, an OPTIONAL / ACN /
                                            // unknown child (fail closed; since i399 the general validation rejects
                                            // them too, resolvePresentWhenOperand)

let checkHexBitLiteralsOfExpression (fieldOf: RelativePath -> HexBitOperandField) (exp:AcnExpression) =
    let rec loop (e:AcnExpression) =
        match e with
        | IntegerConstantExp (v, notation) ->
            match notation with
            | DecimalLiteral                    -> ()
            | HexLiteral txt | BitLiteral txt   -> raise (hexBitOutsideComparisonError txt v)
        | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _ -> ()
        | NotUnaryExpression (_, e1) | MinusUnaryExpression (_, e1) -> loop e1
        | AdditionExpression (_, e1, e2) | SubtractionExpression (_, e1, e2) | MultiplicationExpression (_, e1, e2)
        | DivisionExpression (_, e1, e2) | ModuloExpression (_, e1, e2)
        | LessThanEqualExpression (_, e1, e2) | LessThanExpression (_, e1, e2)
        | GreaterThanEqualExpression (_, e1, e2) | GreaterThanExpression (_, e1, e2)
        | AndExpression (_, e1, e2) | OrExpression (_, e1, e2) -> loop e1; loop e2
        | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2) ->
            // the one accepted shape: field == literal or literal == field; every other operand pair goes through
            // loop, which is exhaustive (a literal found there is an error)
            match e1, e2 with
            | Asn1LongField f, IntegerConstantExp (v, notation)
            | IntegerConstantExp (v, notation), Asn1LongField f ->
                match notation with
                | DecimalLiteral                    -> ()
                | HexLiteral txt | BitLiteral txt   ->
                    match fieldOf f with
                    | NotIntegerOperand
                    | UnresolvedOperand          -> raise (hexBitOutsideComparisonError txt v)
                    | IntegerOperand (name, intInfo) ->
                        judgeHexBitLiteral (sprintf "Field '%s'" name) intInfo.acnEncodingClass intInfo.uperRange intInfo.cons intInfo.acnProperties.mappingFunction txt v
            | _ -> loop e1; loop e2
    loop exp

/// Cycle i399 (Issue 405): the kinds of ACN field that can be passed as argument to a parameter typed with an ASN.1 type
/// (`<K:d>`). acnArgumentKindOfParameterType = None: no ACN field can be such an argument.
type AcnArgumentKind =
    | IntegerArgument
    | BooleanArgument
    | NullArgument
    | EnumeratedArgument
    | StringArgument

let acnArgumentKindOfField (t:AcnInsertedType) : AcnArgumentKind =
    match t with
    | AcnInteger _                  -> IntegerArgument
    | AcnBoolean _                  -> BooleanArgument
    | AcnNullType _                 -> NullArgument
    | AcnReferenceToEnumerated _    -> EnumeratedArgument
    | AcnReferenceToIA5String _     -> StringArgument

let acnArgumentKindOfParameterType (k:Asn1TypeKind) : AcnArgumentKind option =
    match k with
    | Integer _                     -> Some IntegerArgument
    | Boolean _                     -> Some BooleanArgument
    | NullType _                    -> Some NullArgument
    | Enumerated _                  -> Some EnumeratedArgument
    | IA5String _ | NumericString _ -> Some StringArgument
    | Real _ | OctetString _ | TimeType _ | BitString _ | SequenceOf _ | Sequence _ | Choice _ | ObjectIdentifier _
    | ReferenceType _               -> None

/// Cycle i399 (Issue 405, review F1): whether an ACN field of kind `actual` can be the argument of a parameter whose
/// type is of kind `expected`: the same kind, and an INTEGER field for an ENUMERATED parameter (a determinant that holds
/// the item's value: worked on master in C, both modes, and Ada --acn-v2, so it stays accepted).
let acnArgumentAccepted (expected:AcnArgumentKind) (actual:AcnArgumentKind) : bool =
    match expected with
    | EnumeratedArgument ->
        match actual with
        | EnumeratedArgument | IntegerArgument                  -> true
        | BooleanArgument | NullArgument | StringArgument       -> false
    | IntegerArgument | BooleanArgument | NullArgument | StringArgument -> expected = actual

/// Cycle i399 (N1): a present-when expression reads only components encoded before the OPTIONAL component it
/// applies to. The decoder evaluates the expression where the component stands (both modes), so a later component
/// was read before it was decoded (`T [] { x [present-when (m == 3)], m [] }`: `x_exist = (pVal->m == 3)` before `m`
/// was decoded; the encoder checked the real `m`). ACN cannot reorder ASN.1 components: the order of seq.children is
/// the wire order. Called after the validation, so every operand is one non-optional component (Issue 408).
let checkPresentWhenExpressionOrder (seq:Sequence) (ac:Asn1Child) (exp:AcnExpression) =
    let rec fields (e:AcnExpression) : RelativePath list =
        match e with
        | Asn1LongField f -> [f]
        | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ -> []
        | NotUnaryExpression (_, e1) | MinusUnaryExpression (_, e1) -> fields e1
        | AdditionExpression (_, e1, e2) | SubtractionExpression (_, e1, e2) | MultiplicationExpression (_, e1, e2)
        | DivisionExpression (_, e1, e2) | ModuloExpression (_, e1, e2)
        | LessThanEqualExpression (_, e1, e2) | LessThanExpression (_, e1, e2)
        | GreaterThanEqualExpression (_, e1, e2) | GreaterThanExpression (_, e1, e2)
        | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2)
        | AndExpression (_, e1, e2) | OrExpression (_, e1, e2) -> fields e1 @ fields e2
    let indexOf (name:StringLoc) = seq.children |> List.tryFindIndex (fun c -> c.Name = name)
    match indexOf ac.Name with
    | None    -> raise (BugErrorException (sprintf "present-when component '%s' not found in its SEQUENCE" ac.Name.Value))
    | Some me ->
        fields exp |> List.iter (fun (RelativePath lp) ->
            match lp with
            | []    -> ()
            | x1::_ ->
                match indexOf x1 with
                | Some i when i > me ->
                    raise (SemanticError (x1.Location, sprintf "'%s' is encoded after component '%s': a present-when expression can use only components encoded before the component it applies to" x1.Value ac.Name.Value))
                | Some _ | None -> ())

/// Where a CHOICE present-when literal meets an ACN field (cycle i399): the determinant field of the condition itself,
/// or an ACN field passed (at some reference site, through any number of levels) as argument to the parameter the
/// condition reads.
type PresentWhenFieldPlace =
    | DeterminantField  of string       // the field's name
    | ArgumentField     of string       // "field 'k' (a.acn:3:7), the argument of parameter 'd' at 'M.S.item'"

/// Cycle i399 (Issue 399; the Issue 357 checks, moved here unchanged): an INTEGER literal of a CHOICE present-when
/// condition must be one of the field type's values and one the field's ACN encoding can write (no encoding check with
/// a mapping function: the encoder writes the mapped value), and a field whose size holds no value takes none. The one
/// function of both places (the determinant field, every argument field of a parameter determinant); the messages of
/// a determinant field are those of Issue 357 (pinned by 00-ExpectToFail/040, 041). Before, a parameter's argument
/// fields were never checked: `C <INTEGER:d> [] { x [present-when d == 255] ... }` with an argument `k INTEGER [size 8,
/// encoding twos-complement]` compiled, and the alternative could never be selected.
let judgePresenceIntValue (args:CommandLineSettings) (place:PresentWhenFieldPlace) (ai:AcnInteger) (intVal:IntLoc) : unit =
    // Cycle pw3 (Issue 433): an unbounded end of the type range (MIN / MAX) is the limit of the field's integer class
    // at the word size (signed or unsigned, 32 or 64 bits); before, such an end accepted any literal, so a signed
    // ASCII / BCD null-terminated or uPER field got 2^63 (C: "integer constant is so large that it is unsigned", Ada:
    // out of Asn1Int).
    let wsMin, wsMax = args.IntMin ai.isUnsigned, args.IntMax ai.isUnsigned
    let limitText =
        sprintf "the type's range within the %s %d-bit integer"
            (match ai.isUnsigned with true -> "unsigned" | false -> "signed") (int (args.integerSizeInBytes * 8I))
    // a value outside a bounded end of the range keeps master's messages (00-ExpectToFail/041: -1 on a pos-int field)
    let v = intVal.Value
    let masterRangeText, withinBoundedEnds =
        match ai.uperRange with
        | Concrete   (a,b)   -> sprintf "%A .. %A" a b, a <= v && v <= b
        | NegInf     b       -> sprintf "MIN .. %A" b, v <= b
        | PosInf     a       -> sprintf "%A .. MAX" a, a <= v
        | Full               -> "MIN .. MAX", true
    match withinBoundedEnds, place with
    | true, _                       -> ()
    | false, DeterminantField _     -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits"  v )))
    | false, ArgumentField txt      -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of %s (%s)"  v txt masterRangeText)))
    // The value must also be one the field's ACN encoding can write (Issue 357: a plain ACN INTEGER field's range is the
    // encoding kind's only, so `k==9` passed for `size 2`, and the encoder then failed on the alternative); with a
    // mapping function the encoder writes the mapped value, which the front end cannot compute: no range check. A field
    // whose size holds no value (EncNoValue: signed 0 bits / 0 ASCII characters) cannot encode any literal, mapped or
    // not (before: C backend crash for twos-complement, failing encoder for ASCII)
    match ai.acnProperties.mappingFunction, AcnEncodingClasses.intEncodingValueRange ai.acnEncodingClass with
    | None, AcnEncodingClasses.EncRange (minEnc, maxEnc) when intVal.Value < minEnc || maxEnc < intVal.Value ->
        match place with
        | DeterminantField name -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of the ACN encoding of field '%s' (%A .. %A)"  intVal.Value name minEnc maxEnc)))
        | ArgumentField txt     -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of the ACN encoding of %s (%A .. %A)"  intVal.Value txt minEnc maxEnc)))
    | None, AcnEncodingClasses.EncNoValue
    | Some _, AcnEncodingClasses.EncNoValue ->
        match place with
        | DeterminantField name -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' cannot be encoded: the ACN encoding of field '%s' holds no value (its size is too small)"  intVal.Value name)))
        | ArgumentField txt     -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' cannot be encoded: the ACN encoding of %s, holds no value (its size is too small)"  intVal.Value txt)))
    | None, AcnEncodingClasses.EncRange _
    | None, AcnEncodingClasses.EncNoFixedLimit
    | Some _, AcnEncodingClasses.EncRange _
    | Some _, AcnEncodingClasses.EncNoFixedLimit -> ()
    // Cycle pw3: the new checks run after master's (type range bounded ends, ACN encoding), so a present-when literal
    // master rejected keeps master's message; they reject only what master accepted. Both ends of the type range are
    // intersected with the field's integer (an unbounded end, but also a bound beyond it: `INTEGER (MIN..4294967295)`
    // at -wordSize 4 is a signed 32-bit field, review r1 finding 1).
    let lo, hi =
        match ai.uperRange with
        | Concrete   (a,b)   -> max a wsMin, min b wsMax
        | NegInf     b       -> wsMin, min b wsMax
        | PosInf     a       -> max a wsMin, wsMax
        | Full               -> wsMin, wsMax
    match wsMin <= v && v <= wsMax, place with
    | true, _                       -> ()
    | false, DeterminantField name  -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of field '%s' (%A .. %A, %s)"  v name lo hi limitText)))
    | false, ArgumentField txt      -> raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of %s (%A .. %A, %s)"  v txt lo hi limitText)))
    // Cycle pw3 (H2, Fable F1): the C backend prints the literal as a bare decimal constant, which gcc can type as a
    // signed 64-bit constant only in INT64_MIN + 1 .. INT64_MAX ("integer constant is so large that it is unsigned"
    // above, and for -9223372036854775808, whose 9223372036854775808 is out of range before the minus): a valid value
    // of an unsigned 64-bit field above INT64_MAX, or INT64_MIN through an ACN constant, never builds in C. Rare shape,
    // so a front-end error (George 2026-12-18) instead of a backend literal change.
    let cMin, cMax = System.Numerics.BigInteger(System.Int64.MinValue) + 1I, System.Numerics.BigInteger(System.Int64.MaxValue)
    match intVal.Value < cMin || cMax < intVal.Value with
    | false -> ()
    | true  ->
        let placeText =
            match place with
            | DeterminantField name -> sprintf "field '%s'" name
            | ArgumentField txt     -> txt
        raise(SemanticError(intVal.Location, (sprintf "Value '%A' of %s is not supported in a present-when condition: the C backend writes present-when values only in %A .. %A"  intVal.Value placeText cMin cMax)))

/// Cycle i399 (Issue 332): a string literal of a CHOICE present-when condition must fit the SIZE of the field it is
/// copied into: the determinant field, or every argument field of a parameter determinant (before, only the parameter's
/// own type was checked, so a field narrower than the parameter's type got a longer literal: legacy C `strcpy` past the
/// field's buffer). The determinant field's message is the one of master.
let judgePresenceStrValue (place:PresentWhenFieldPlace) (str:StringType) (strVal:StringLoc) : unit =
    match  str.minSize.acn <= strVal.Value.Length.AsBigInt && strVal.Value.Length.AsBigInt <= str.maxSize.acn with
    | true  -> ()
    | false ->
        match place with
        | DeterminantField _    -> raise(SemanticError(strVal.Location, (sprintf "Length of value '%s' is not within the expected range: i.e. %d not in (%A .. %A)"  strVal.Value  strVal.Value.Length str.minSize str.maxSize)))
        | ArgumentField txt     -> raise(SemanticError(strVal.Location, (sprintf "Length of value '%s' is not within the SIZE of %s: i.e. %d not in (%A .. %A)"  strVal.Value  txt strVal.Value.Length str.minSize.acn str.maxSize.acn)))

let checkChoicePresentWhen (r:AstRoot) (tasPositions:Map<ReferenceToType,int>) (curState:AcnInsertedFieldDependencies) (parents: Asn1Type list) (t:Asn1Type)  (ch:Choice) (visibleParameters:(ReferenceToType*AcnParameter) list)    =
    match ch.acnProperties.enumDeterminant with
    | Some _        ->
        //1 check that there is no child with present-when property
        match ch.children |> List.collect(fun z -> z.acnPresentWhenConditions) with
        | c1::_         -> raise(SemanticError(c1.location, (sprintf "‘present-when’ attribute cannot appear when ‘determinant’ is present in the parent choice type"  )))
        | []            -> curState
    | None          ->
        let childrenConditions = ch.children |>  List.filter(fun z -> z.acnPresentWhenConditions.Length > 0) |> List.map(fun z -> z.acnPresentWhenConditions |> List.map(fun pc -> (pc.kind, pc.relativePath.AsString, pc.valueAsString)) |> List.sortBy (fun (_,p,_) -> p) |> Seq.toList)
        let duplicateCondtions =  childrenConditions |> Seq.groupBy id |> Seq.map(fun (key, vals) -> Seq.length vals) |> Seq.filter(fun z -> z > 1) |> Seq.length
        match duplicateCondtions > 0 with
        | false     -> ()
        | true      -> raise(SemanticError(ch.acnLoc.Value, (sprintf "Duplicate condition found in choice alternatives" )))



        //2 check that all children have the same present when attributes
        match ch.children with
        | []        -> curState
        | c1::cs    ->
            let firstChildPresentWhenAttr = c1.acnPresentWhenConditions |> List.sortBy(fun z -> z.relativePath.AsString) |> List.map(fun z -> (z.kind, z.relativePath))
            cs |>
            Seq.iter(fun c ->
                let curChildPresentWhenAttr = c.acnPresentWhenConditions |> List.sortBy(fun z -> z.relativePath.AsString) |> List.map(fun z -> (z.kind, z.relativePath))
                match curChildPresentWhenAttr = firstChildPresentWhenAttr with
                | true  -> ()
                | false ->
                    match curChildPresentWhenAttr, firstChildPresentWhenAttr with
                    | [], []    -> ()
                    | [], (_,z)::_   -> raise(SemanticError(z.location, (sprintf "‘present-when’ attributes must appear in all alternatives" )))
                    | (_,z)::_,_     -> raise(SemanticError(z.location, (sprintf "‘present-when’ attributes must appear in all alternatives" ))) )


            let checkAcnPresentWhenConditionChoiceChild (curState:AcnInsertedFieldDependencies) (a:AcnPresentWhenConditionChoiceChild) =
                match a with
                | PresenceInt   ((RelativePath path),intVal,notation) ->
                    let loc = path.Head.Location
                    let checkParameter (p:AcnParameter) =
                        match p.asn1Type with
                        | AcnPrmInteger _                   -> AcnDepPresence ((RelativePath path), ch)
                        | AcnPrmRefType    (prmMod, prmTas) ->
                            let intInfo = checkParamIsActuallyInteger r prmMod prmTas
                            let isWithinRange =
                                match intInfo.uperRange with
                                | Concrete   (a,b)   -> a <= intVal.Value && intVal.Value <= b
                                | NegInf     b       -> intVal.Value <= b
                                | PosInf     a       -> a <= intVal.Value
                                | Full               -> true
                            match isWithinRange with
                            | true  -> ()
                            | false ->
                                // cycle h1: a HEX / BIT literal's message ends with the decimal guidance (decimal: unchanged)
                                let guidance =
                                    match notation with
                                    | DecimalLiteral                 -> ""
                                    | HexLiteral _ | BitLiteral _    -> "; write the value in decimal"
                                raise(SemanticError(intVal.Location, (sprintf "Value '%A' is not within the allowed limits of type %s%s"  intVal.Value (p.asn1Type.ToString()) guidance)))
                            AcnDepPresence ((RelativePath path), ch)
                        | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting INTEGER got %s "  (p.asn1Type.ToString()))))
                    let rec checkAcnType (c:AcnChild) =
                        match c.Type with
                        | AcnInteger    intInfo ->
                            // cycle h1: a HEX / BIT literal is judged by judgeHexBitLiteral, the function of every
                            // path (it holds the Issue 357 checks below, with messages that ask for decimal); the
                            // checks below still run (decimal literals: unchanged)
                            match notation with
                            | DecimalLiteral                    -> ()
                            | HexLiteral txt | BitLiteral txt   ->
                                judgeHexBitLiteral (sprintf "Field '%s'" c.Name.Value) intInfo.acnEncodingClass intInfo.uperRange intInfo.cons intInfo.acnProperties.mappingFunction txt intVal
                            // the Issue 357 checks (type range, ACN encoding range, 0-bit size): judgePresenceIntValue, the
                            // function of this place and of every argument field of a parameter (checkPresenceArguments)
                            judgePresenceIntValue r.args (DeterminantField c.Name.Value) intInfo intVal
                            AcnDepPresence ((RelativePath path), ch)
                        | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting INTEGER got %s "  (c.Type.AsString))))
                    checkRelativePath tasPositions curState parents t visibleParameters   (RelativePath path)  checkParameter checkAcnType
                | PresenceStr   ((RelativePath path), strVal)->
                    let loc = path.Head.Location
                    let checkParameter (p:AcnParameter) =
                        match p.asn1Type with
                        | AcnPrmRefType (md,ts) ->
                            let actType = GetActualTypeByName r md ts
                            match actType.Kind with
                            | IA5String str ->
                                match  str.minSize.acn <= strVal.Value.Length.AsBigInt && strVal.Value.Length.AsBigInt <= str.maxSize.acn with
                                | true  -> AcnDepPresenceStr ((RelativePath path), ch, str)
                                | false -> raise(SemanticError(strVal.Location, (sprintf "Length of value '%s' is not within the expected range: i.e. %d not in (%A .. %A)"  strVal.Value  strVal.Value.Length str.minSize str.maxSize)))

                            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting STRING got %s "  (p.asn1Type.ToString()))))
                        | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting STRING got %s "  (p.asn1Type.ToString()))))
                    let rec checkAcnType (c:AcnChild) =
                        match c.Type with
                        | AcnReferenceToIA5String    str ->
                            // judgePresenceStrValue: the function of this place and of every argument field of a
                            // parameter (checkPresenceArguments)
                            judgePresenceStrValue (DeterminantField c.Name.Value) str.str strVal
                            AcnDepPresenceStr ((RelativePath path), ch, str.str)
                        | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting STRING got %s "  (c.Type.AsString))))
                    checkRelativePath tasPositions curState parents t visibleParameters   (RelativePath path)  checkParameter checkAcnType



            // The dependencies come from the first alternative's conditions, one per condition path (step 2 above
            // makes every alternative use the same paths). The literals of every alternative are checked against the
            // determinant (Issue 357: before, only the first alternative's, so a longer string literal of a later
            // alternative was copied past the determinant's buffer by the C encoder); the states built from the other
            // alternatives hold the same dependencies and are dropped.
            let ns = c1.acnPresentWhenConditions |> List.fold(fun ns pc -> checkAcnPresentWhenConditionChoiceChild ns pc ) curState
            cs |> List.iter (fun c -> c.acnPresentWhenConditions |> List.iter (fun pc -> checkAcnPresentWhenConditionChoiceChild curState pc |> ignore))
            ns



let choiceEnumReference (r:AstRoot) (tasPositions:Map<ReferenceToType,int>) (curState:AcnInsertedFieldDependencies) (parents: Asn1Type list) (t:Asn1Type) (ch:Choice) (visibleParameters:(ReferenceToType*AcnParameter) list)  (rp :RelativePath  option)  =
    let children = ch.children
    let checkEnumNamesConsistency loc (nmItems:NamedItem list) =
        match children.Length <> nmItems.Length with
        | true  -> raise(SemanticError(loc, (sprintf "expecting an enumerated field with names matching the choice names" )))
        | false ->
            let allNamesMatch = List.zip (children |> List.map(fun z -> z.Name.Value)) (nmItems |> List.map(fun z -> z.Name.Value)) |> Seq.forall(fun (x1,x2) -> x1 = x2)
            match allNamesMatch with
            | true  -> ()
            | false -> raise(SemanticError(loc, (sprintf "expecting an enumerated field with names matching the choice names" )))

    match rp with
    | None      -> curState
    | Some (RelativePath path) ->
        let loc = path.Head.Location
        let checkParameter (p:AcnParameter) =
            match p.asn1Type with
            | AcnPrmRefType (md,ts) ->
                let actType = GetActualTypeByName r md ts
                match actType.Kind with
                | Enumerated enm  ->
                    checkEnumNamesConsistency ts.Location enm.items
                    AcnDepChoiceDeterminant ({ReferenceToEnumerated.modName = md.Value; tasName = ts.Value; enm = enm} ,ch, t.id.lastItemIsOptional)
                | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting ENUMERATED got %s "  (p.asn1Type.ToString()))))
            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting ENUMERATED got %s "  (p.asn1Type.ToString()))))
        let checkAcnType (c:AcnChild) =
            match c.Type with
            | AcnReferenceToEnumerated    enm ->
                checkEnumNamesConsistency c.Name.Location enm.enumerated.items
                AcnDepChoiceDeterminant ({ReferenceToEnumerated.modName = enm.modName.Value; tasName = enm.tasName.Value; enm = enm.enumerated}, ch, t.id.lastItemIsOptional)
            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting ENUMERATED got %s "  (c.Type.AsString))))
        checkRelativePath tasPositions curState parents t visibleParameters   (RelativePath path) checkParameter checkAcnType

/// scopeStart / childScopeStart: the number of parents outside the type assignment whose tree is being walked, for
/// this node / for its children. The ACN parameters visible in a type are those of the enclosing types inside its own
/// type assignment: below the resolved type of a reference, the parameters of the types around the reference site are
/// not visible (they are passed explicitly as arguments). The resolved type itself still sees the site's scope: the
/// reference site's ACN properties (`p [size len]`) are merged into it. Before (q/issues.md Issue 81), an argument or
/// size path of a referenced type that named one of its own ACN fields resolved to a parameter of the same name of an
/// enclosing type (wrong RefTypeArgument dependency: legacy read an unset SEQUENCE OF index, acn-v2 counted a consumer
/// too many).
let rec private checkType (r:AstRoot) (tasPositions:Map<ReferenceToType,int>) (scopeStart:int, childScopeStart:int) (parents: Asn1Type list) (curentPath : ScopeNode list) (t:Asn1Type) (curState:AcnInsertedFieldDependencies) =
    let checkTypeInScope r tasPositions scopes parents curentPath t curState = checkType r tasPositions scopes parents curentPath t curState
    let checkType r tasPositions = checkType r tasPositions (childScopeStart, childScopeStart)
    let visibleParameters =
        (parents@[t])
        |> List.skip scopeStart
        |> List.rev
        |> List.collect (fun p -> p.acnParameters |> List.map (fun prm -> (p.id, prm)))
        |> List.distinctBy (fun (_,prm) -> prm.name)

    match t.Kind with
    | Integer        _
    | Real           _
    | NullType       _
    | Boolean        _
    | Enumerated     _      -> curState
    | ObjectIdentifier   _ -> curState
    | TimeType      _      -> curState
    | IA5String      a
    | NumericString  a      ->
        match a.acnProperties.sizeProp with
        | Some (StrExternalField   relPath)    ->
            sizeReference r tasPositions curState parents t a.minSize.acn a.maxSize.acn visibleParameters (Some relPath) (AcnDepIA5StringSizeDeterminant (a.minSize, a.maxSize, a.acnProperties))
        | _          -> curState
    | OctetString    a      ->
        let rp =
            match a.acnProperties.sizeProp with
            | None -> None
            | Some (SzExternalField ef) -> Some ef
            | Some (SzNullTerminated _) -> None
            | Some SzDeduced            -> None
        sizeReference r tasPositions curState parents t a.minSize.acn a.maxSize.acn visibleParameters rp (AcnDepSizeDeterminant (a.minSize, a.maxSize, a.acnProperties))
    | BitString      a      ->
        let rp =
            match a.acnProperties.sizeProp with
            | None -> None
            | Some (SzExternalField ef) -> Some ef
            | Some (SzNullTerminated _) -> None
            | Some SzDeduced            -> None
        sizeReference r tasPositions curState parents t a.minSize.acn a.maxSize.acn visibleParameters rp (AcnDepSizeDeterminant (a.minSize, a.maxSize, a.acnProperties))
    | SequenceOf   seqOf    ->
        let rp =
            match seqOf.acnProperties.sizeProp with
            | None -> None
            | Some (SzExternalField ef) -> Some ef
            | Some (SzNullTerminated _) -> None
            | Some SzDeduced            -> None

        let ns = sizeReference r tasPositions curState (parents) t seqOf.minSize.acn seqOf.maxSize.acn visibleParameters rp (AcnDepSizeDeterminant (seqOf.minSize, seqOf.maxSize, seqOf.acnProperties))
        checkType r tasPositions (parents@[t]) (curentPath@[SQF]) seqOf.child ns
    | Sequence   seq        ->
        seq.children |>
        List.choose (fun c -> match c with Asn1Child ac -> Some ac | AcnChild _ -> None) |>
        List.fold (fun ns ac ->
            let ns1 =
                match ac.Optionality with
                | Some (Optional opt)   ->
                    match opt.acnPresentWhen with
                    | None  -> ns
                    | Some   (PresenceWhenBool (RelativePath path)) ->
                        let loc = path.Head.Location
                        let checkParameter (p:AcnParameter) =
                            match p.asn1Type with
                            | AcnPrmBoolean _ -> AcnDepPresenceBool
                            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting BOOLEAN got %s "  (p.asn1Type.ToString()))))
                        let rec checkAcnType (c:AcnChild) =
                            match c.Type with
                            | AcnBoolean    _ -> AcnDepPresenceBool
                            | _              -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting BOOLEAN got %s "  (c.Type.AsString))))
                        checkRelativePath tasPositions ns (parents@[t]) ac.Type visibleParameters   (RelativePath path)  checkParameter checkAcnType
                    | Some (PresenceWhenBoolExpression exp)  ->
                        // cycle i399 (Issue 408): one resolver (resolvePresentWhenOperand) for this validation, the
                        // HEX / BIT operand below and the code generator (AcnExpression)
                        let getChildResult (seq:Sequence) (lf:RelativePath) =
                            match resolvePresentWhenOperand seq lf with
                            | Ok (IntOperand _)     -> ValResultOK (NonBooleanExpression IntExpType)
                            | Ok (RealOperand _)    -> ValResultOK (NonBooleanExpression RealExpType)
                            | Ok (BoolOperand _)    -> ValResultOK (BoolExpression)
                            | Error (l, msg)        -> ValResultError (l, msg)

                        // cycle h1: HEX / BIT literals only in field == literal, on fields whose wire bits are the
                        // number; checked before the general validation, so that a literal compared with a field that
                        // is not an INTEGER gets the HEX / BIT message (with the decimal guidance). Only a direct
                        // non-optional INTEGER child of this SEQUENCE takes a HEX / BIT literal; any other operand
                        // (several components, OPTIONAL, ACN, unknown) makes the literal an error (fail closed).
                        let operandField (lf:RelativePath) =
                            match resolvePresentWhenOperand seq lf with
                            | Ok (IntOperand (ch, intInfo)) -> IntegerOperand (ch.Name.Value, intInfo)
                            | Ok (RealOperand _)
                            | Ok (BoolOperand _)            -> NotIntegerOperand
                            | Error _                       -> UnresolvedOperand
                        checkHexBitLiteralsOfExpression operandField exp
                        let valResult = AcnGenericTypes.validateAcnExpression (fun lf -> getChildResult seq lf) exp
                        match valResult with
                        | ValResultOK   BoolExpression ->
                            checkPresentWhenExpressionOrder seq ac exp
                            // Cycle pw2 (Issues 422 / 424, George Q1 = A): in each comparison every INTEGER
                            // sub-expression fits the signed or (no negative value) the unsigned integer type of the
                            // word size, also on what a received message can carry; no division / remainder by a range
                            // that holds 0, no INT_MIN % -1; else a located error (after the older checks, so that
                            // their messages do not change)
                            match PresentWhenArithmetic.evaluationType r.args seq exp with
                            | Ok _              -> ()
                            | Error (l, msg)    -> raise (SemanticError (l, msg))
                            ns
                        | ValResultOK   (NonBooleanExpression net) ->
                            // Cycle pw3 (Issue 445): the top level must be boolean; before, `(d + 3)` was accepted (C tested it for non-zero,
                            // Ada did not compile)
                            let kindText =
                                match net with
                                | IntExpType    -> "an integer expression"
                                | RealExpType   -> "a real expression"
                            raise(SemanticError(acnExpressionLocation exp, sprintf "A present-when expression must be boolean (a comparison, a BOOLEAN component, or 'and' / 'or' / '!' of these); this one is %s" kindText))
                        | ValResultError (l,errMsg) -> raise(SemanticError(l, errMsg))
                | _                     -> ns
            checkType r tasPositions (parents@[t]) (curentPath@[SEQ_CHILD (ac.Name.Value, ac.Optionality.IsSome)]) ac.Type ns1
        ) curState
    | Choice ch ->
        let ns0 = checkChoicePresentWhen r tasPositions curState (parents) t ch visibleParameters
        let ns1 = choiceEnumReference r tasPositions ns0 (parents) t ch visibleParameters ch.acnProperties.enumDeterminant
        ch.children |>
        List.fold (fun ns ac -> checkType r tasPositions (parents@[t]) (curentPath@[SEQ_CHILD (ac.Name.Value, ac.Optionality.IsSome)])  ac.Type ns ) ns1
    | ReferenceType ref ->
        let dummy = ref.tasName
        let aaa = t.id.AsString

        let curState =
            match ref.encodingOptions with
            | None -> curState
            | Some props  ->

                let rp =
                    match props.acnEncodingClass with
                    | SZ_EC_FIXED_SIZE
                    | SZ_EC_LENGTH_EMBEDDED     _  -> None
                    | SZ_EC_ExternalField ef        -> Some ef
                    | SZ_EC_TerminationPattern _    -> None
                    | SZ_EC_Deduced                 -> None
                sizeReference r tasPositions curState parents t props.minSize.acn props.maxSize.acn visibleParameters rp (AcnDepSizeDeterminant_bit_oct_str_contain ref)

        let checkArgument (curState:AcnInsertedFieldDependencies) ((RelativePath path : RelativePath), (prm:AcnParameter)) =
            let loc = path.Head.Location
            let checkParameter (p:AcnParameter) =
                match p.asn1Type = prm.asn1Type with
                | true  -> AcnDepRefTypeArgument prm
                | false -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting %s got %s " (prm.asn1Type.ToString()) (p.asn1Type.ToString()))))
            let rec checkAcnType (c:AcnChild) =
                match c.Type, prm.asn1Type with
                | AcnInteger    _, AcnPrmInteger _   -> AcnDepRefTypeArgument prm
                | AcnNullType   _, AcnPrmNullType _  -> AcnDepRefTypeArgument prm
                | AcnBoolean    _, AcnPrmBoolean _   -> AcnDepRefTypeArgument prm
                | _             , AcnPrmRefType (md,ts)    ->
                    // cycle i399 (Issue 405): the argument field must be of the kind of the parameter's type (before:
                    // not checked; a NULL argument of an INTEGER parameter gave C that did not compile, a BOOLEAN one a
                    // backend crash in legacy). An ENUMERATED / string argument of another type than the parameter's
                    // is not judged here (aliases).
                    match acnArgumentKindOfParameterType (GetActualTypeByName r md ts).Kind with
                    | Some expected when acnArgumentAccepted expected (acnArgumentKindOfField c.Type) -> AcnDepRefTypeArgument prm
                    | Some _
                    | None  ->
                        // the text of the other argument checks without their trailing blank (runTests compares the
                        // whole stderr, so a message ending with a blank cannot be pinned by a TCLFC row)
                        raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting %s got %s" (prm.asn1Type.ToString()) (c.Type.AsString))))
                | _                                  -> raise(SemanticError(loc, (sprintf "Invalid argument type. Expecting %s got %s " (prm.asn1Type.ToString()) (c.Type.AsString))))
            checkRelativePath tasPositions  curState parents t visibleParameters   (RelativePath path)  checkParameter checkAcnType

        let acnLoc =
            match ref.acnArguments with
            | []        -> t.Location
            | arg1::_   -> arg1.location

        match ref.acnArguments.Length = ref.resolvedType.acnParameters.Length with
        | true  -> 
            let ziped = List.zip ref.acnArguments ref.resolvedType.acnParameters
            let ns = ziped |> List.fold(fun s c -> checkArgument s c) curState
            let ns2 = checkTypeInScope r tasPositions (scopeStart, parents.Length) parents curentPath ref.resolvedType ns
            // Every ACN parameter of the referenced type must be used by the encoding of the resolved type, otherwise the
            // argument passed for it has no consumer (backend: "Could not find dependency for parameter"). The ACN
            // parameters of a type assignment are checked to be referenced in its own ACN spec, but a reference with a
            // WITH COMPONENT(S) constraint takes its ACN spec only from the reference site, not from the referenced type
            // (AcnCreateFromAntlr.mergeType, mantis 807), so the properties that used the parameter may be gone.
            ziped |>
            List.iter(fun ((RelativePath path), prm) ->
                match ns2.acnDependencies |> List.exists(fun d -> d.determinant.id = prm.id) with
                | true  -> ()
                | false ->
                    let loc = match path with x1::_ -> x1.Location | [] -> acnLoc
                    let errMsg = sprintf "ACN parameter '%s' of type '%s' is not used by the encoding of this component. A reference with a WITH COMPONENT(S) constraint takes its ACN encoding properties only from the reference site, not from '%s': repeat at the reference site the properties that use '%s'." prm.name ref.tasName.Value ref.tasName.Value prm.name
                    raise(SemanticError(loc, errMsg)))
            ns2

        | false ->
            curState
            //let errMgs = sprintf "Expecting %d ACN arguments, provide %d" ref.resolvedType.acnParameters.Length ref.acnArguments.Length
            //raise(SemanticError(acnLoc, errMgs))


let checkAst (r:AstRoot) =
    let rec GetReferences (t:Asn1Type) : ReferenceToType list =
        seq {
            yield t.id
            match t.ActualType.Kind with
            | SequenceOf(conType) ->  yield! GetReferences conType.child
            | Sequence seq ->
                for ch in seq.children do
                    match ch with
                    | Asn1Child a   -> yield! GetReferences a.Type
                    | AcnChild  a   -> yield a.id

            | Choice(ch)->
                for ch in ch.children do
                    yield! GetReferences ch.Type
            |_ -> ()
        } |> Seq.toList

    let allTasses =
        r.Files |>
            List.collect (fun f -> f.Modules) |>
            List.map (fun m -> m.TypeAssignments |> List.map(fun tas -> (m,tas)) ) |>
            List.collect id

    let positions =  allTasses

    let emptyState = {AcnInsertedFieldDependencies.acnDependencies=[]}

    let result =
        allTasses |>
        List.fold (fun ns (m,tas) ->
            let tasPositions = GetReferences tas.Type |> List.mapi(fun i ref -> (ref,i)) |> Map.ofList
            checkType r tasPositions (0, 0) [] [MD m.Name.Value; TA tas.Name.Value] tas.Type ns) emptyState

    result

(*
   'size deduced' placement validation — region rules R1-R3 of Docs/deduced-size-spec.md.

   A type with the ACN property 'size deduced' derives its element count from the
   size of the enclosing decoding region.  A region is established either by a
   CONTAINING octet/bit string container or by the top-level PDU bitstream.  For
   the decoding to be well defined, on every usage path from the deduced type up
   to its region boundary:
     R1  every intermediate node must be a SEQUENCE (no CHOICE / SEQUENCE OF)
     R2  at each SEQUENCE level, every component that follows the on-path child
         must be non-optional, of compile-time-constant ACN size, without
         alignment properties, and must not itself consume the rest of the region
     R3  the on-path components themselves must not be OPTIONAL
*)
module private DeducedSizePlacement =

    //isSelfDeduced / isLiveDeduced are shared with the backend, see Asn1AcnAstUtilFunctions.fs

    let private checkFollower (deducedName:string) (f:SeqChildInfo) : (SrcLoc*string) list =
        let problem =
            match f with
            | Asn1Child a ->
                match a.Optionality, isLiveDeduced a.Type with
                | Some _, _     -> Some "it is OPTIONAL"
                | _, true       -> Some "it also consumes the rest of the decoding region ('size deduced'); only one such component may exist per region"
                | _ ->
                    match a.Type.acnMinSizeInBits = a.Type.acnMaxSizeInBits, a.Type.maxAlignment with
                    | false, _      -> Some (sprintf "its ACN encoding size is variable (%A..%A bits)" a.Type.acnMinSizeInBits a.Type.acnMaxSizeInBits)
                    | _, Some _     -> Some "it uses 'align-to-next'"
                    | _             -> None
            | AcnChild a ->
                match a.Type.acnMinSizeInBits = a.Type.acnMaxSizeInBits, a.Type.acnAlignment with
                | false, _  -> Some (sprintf "its ACN encoding size is variable (%A..%A bits)" a.Type.acnMinSizeInBits a.Type.acnMaxSizeInBits)
                | _, Some _ -> Some "it uses 'align-to-next'"
                | _         -> None
        let loc, name =
            match f with
            | Asn1Child a -> a.Name.Location, a.Name.Value
            | AcnChild a  -> a.Name.Location, a.Name.Value
        match problem with
        | None -> []
        | Some problem ->
            [(loc, sprintf "component '%s' follows the 'size deduced' component '%s' and must be a non-optional, fixed-size component: %s" name deducedName problem)]

    //walks the inline structure of a type assignment; ReferenceTypes are not
    //descended into (their targets are separate type assignments, validated on
    //their own), but isLiveDeduced looks through them
    let rec private checkType (t:Asn1Type) : (SrcLoc*string) list =
        match t.Kind with
        | Sequence sq ->
            let localErrs =
                sq.children |> List.mapi(fun i c -> (i,c)) |> List.collect(fun (i,c) ->
                    match c with
                    | AcnChild _ -> []
                    | Asn1Child ch ->
                        match isLiveDeduced ch.Type with
                        | false -> []
                        | true  ->
                            let optErr =
                                match ch.Optionality with
                                | Some _ -> [(ch.Name.Location, sprintf "the 'size deduced' component '%s' may not be OPTIONAL" ch.Name.Value)]
                                | None   -> []
                            let followerErrs = sq.children |> List.skip (i+1) |> List.collect (checkFollower ch.Name.Value)
                            optErr@followerErrs)
            let childErrs = sq.children |> List.collect(fun c -> match c with Asn1Child a -> checkType a.Type | AcnChild _ -> [])
            localErrs@childErrs
        | Choice ch ->
            let localErrs =
                ch.children |> List.collect(fun c ->
                    match isLiveDeduced c.Type with
                    | true  -> [(c.Name.Location, sprintf "a 'size deduced' type may only be nested inside SEQUENCEs up to the enclosing CONTAINING container or top-level PDU; alternative '%s' of this CHOICE consumes the rest of the decoding region" c.Name.Value)]
                    | false -> [])
            let childErrs = ch.children |> List.collect(fun c -> checkType c.Type)
            localErrs@childErrs
        | SequenceOf sqf ->
            let localErrs =
                match isLiveDeduced sqf.child, sqf.acnEncodingClass with
                | true, SZ_EC_Deduced ->
                    [(t.Location, "the element of a 'size deduced' SEQUENCE OF must have a self-delimiting encoding; it may not consume the rest of the decoding region itself")]
                | true, _ ->
                    [(t.Location, "a 'size deduced' type may only be nested inside SEQUENCEs up to the enclosing CONTAINING container or top-level PDU; here it is used as the element of a SEQUENCE OF")]
                | false, _ -> []
            localErrs @ checkType sqf.child
        | ReferenceType _ -> []
        | _ -> []

    let check (r:AstRoot) =
        let errs =
            r.Files
            |> List.collect(fun f -> f.Modules)
            |> List.collect(fun m -> m.TypeAssignments)
            |> List.collect(fun tas -> checkType tas.Type)
            |> List.distinct
        match errs with
        | []            -> ()
        | (loc,msg)::_  -> raise(SemanticError(loc, msg))

let checkDeducedSizePlacement (r:AstRoot) = DeducedSizePlacement.check r

/// GitHub issue 264: 'post-encoding-function', 'post-decoding-validator' and 'save-position' only work together. The two
/// functions of a SEQUENCE take the positions of its save-position fields, its own and those of the SEQUENCEs written in
/// place in it (DAstTypeDefinition: <T>_extension_function_positions). Every other combination generated code that did
/// not compile (no such type, or no variable to save the position in), C and Ada. A field alone does no harm without an ACN
/// codec, nor in Python, which ignores it.
let checkSavePosition (r:AstRoot) (languages:ProgrammingLanguage list) =
    let rec savePositionFields (sq:Sequence) : StringLoc list =
        sq.children |> List.collect (fun c ->
            match c with
            | Asn1Child a when c.savePosition               -> [a.Name]
            | AcnChild a when c.savePosition                -> [a.Name]
            | Asn1Child {Type = {Kind = Sequence inner}}    -> savePositionFields inner
            | Asn1Child _ | AcnChild _                      -> [])
    let positionsAreSaved = r.args.hasAcn && not (languages |> List.contains Python)
    let misplaced (loc:SrcLoc) =
        if positionsAreSaved then raise(SemanticError(loc, "'save-position' is only supported for a NULL field of a SEQUENCE with a 'post-encoding-function' and a 'post-decoding-validator', or of a SEQUENCE written in place in it"))
    let rec check (inFunctions:bool) (t:Asn1Type) =
        match t.Kind with
        | Sequence sq   ->
            let inFunctions =
                match sq.acnProperties.postEncodingFunction, sq.acnProperties.preDecodingFunction with
                | None, None                                    -> inFunctions
                | Some (PostEncodingFunction (_, f)), None      ->
                    raise(SemanticError(f.Location, "'post-encoding-function' without a 'post-decoding-validator' is not supported"))
                | None, Some (PreDecodingFunction (_, f))       ->
                    raise(SemanticError(f.Location, "'post-decoding-validator' without a 'post-encoding-function' is not supported"))
                | Some (PostEncodingFunction (_, f)), Some _    ->
                    match savePositionFields sq |> List.groupBy (fun n -> ToC n.Value) with
                    | []        -> raise(SemanticError(f.Location, "'post-encoding-function' and 'post-decoding-validator' need at least one NULL field with 'save-position' in the SEQUENCE"))
                    | groups    ->
                        // the positions are the fields of one record, named as the fields
                        match groups |> List.tryPick (fun (_, ns) -> match ns with _::n2::_ -> Some n2 | [_] | [] -> None) with
                        | Some n2   -> raise(SemanticError(n2.Location, sprintf "the 'save-position' field name '%s' is used twice below one 'post-encoding-function': rename one" n2.Value))
                        | None      -> true
            sq.children |> List.iter (fun c ->
                match c with
                | Asn1Child {Type = {Kind = Sequence _} as inner}   -> check inFunctions inner
                | _ when c.savePosition && inFunctions              -> ()
                | AcnChild a when c.savePosition                    -> misplaced a.Name.Location
                | Asn1Child a                                       -> check false a.Type
                | AcnChild _                                        -> ())
        | Choice ch                                     -> ch.children |> List.iter (fun c -> check false c.Type)
        | SequenceOf sqf                                -> check false sqf.child
        | ReferenceType rt when rt.hasAcnSpecAtSite     -> check false rt.resolvedType
        | NullType nt when nt.acnProperties.savePosition -> misplaced (t.acnLocation |> Option.defaultValue t.Location)
        | ReferenceType _ | NullType _ | Integer _ | Real _ | IA5String _ | NumericString _ | OctetString _ | BitString _
        | TimeType _ | Boolean _ | Enumerated _ | ObjectIdentifier _ -> ()
    for f in r.Files do
        for m in f.Modules do
            m.TypeAssignments |> List.iter (fun tas -> check false tas.Type)

/// Legacy ACN only (without --acn-v2): an ACN field passed as an argument to
/// the elements of a SEQUENCE OF would have to be computed by the encoder from
/// every element, which the legacy code generator cannot do (it read the
/// value of an uninitialized element index). --acn-v2 supports it (each
/// element patches the determinant).
let checkLegacySequenceOfArguments (deps:AcnInsertedFieldDependencies) =
    let sequenceOfBelow (ReferenceToType parentPath) (ReferenceToType argPath) =
        match List.length argPath > List.length parentPath with
        | false -> None
        | true ->
            argPath
            |> List.skip (List.length parentPath)
            |> List.pairwise
            |> List.tryPick (fun (prev, cur) ->
                match prev, cur with
                | SEQ_CHILD (name, _), SQF -> Some name
                | _ -> None)
    deps.acnDependencies |> List.iter (fun d ->
        match d.determinant with
        | AcnParameterDeterminant _ -> ()
        | AcnChildDeterminant acnChild ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument _ ->
                match sequenceOfBelow acnChild.id.dropLast d.asn1Type with
                | None -> ()
                | Some seqOfName ->
                    let errMsg =
                        sprintf "ACN field '%s' is passed as an argument to the elements of SEQUENCE OF '%s'. This is supported only with --acn-v2." acnChild.Name.Value seqOfName
                    raise(SemanticError(acnChild.Name.Location, errMsg))
            | AcnDepIA5StringSizeDeterminant _
            | AcnDepSizeDeterminant _
            | AcnDepSizeDeterminant_bit_oct_str_contain _
            | AcnDepPresenceBool
            | AcnDepPresence _
            | AcnDepPresenceStr _
            | AcnDepChoiceDeterminant _ -> ())

/// What a dependency does with its determinant, for the SEQUENCE OF consumer checks (q/issues.md Issues 122 / 124).
type private LoopDependencyKind =
    /// The value of every consumer is the same constant (SIZE min = max): no element has to be read.
    | ConstantConsumer
    /// A size (also of a CONTAINING) / presence / CHOICE determinant consumer: the encoder takes the value from it.
    | ValueConsumer
    /// A CONTAINING's measured length: --acn-v2 encodes every element's region in a function of its own.
    | ContainingConsumer
    /// The determinant is passed on as an ACN argument.
    | ArgumentLink of AcnParameter

let private loopDependencyKind (d: AcnDependency) =
    match d.dependencyKind with
    | AcnDepSizeDeterminant (minSize, maxSize, _) ->
        match minSize.acn = maxSize.acn with
        | true  -> ConstantConsumer
        | false -> ValueConsumer
    | AcnDepSizeDeterminant_bit_oct_str_contain _ -> ContainingConsumer
    | AcnDepRefTypeArgument prm -> ArgumentLink prm
    | AcnDepIA5StringSizeDeterminant _
    | AcnDepPresenceBool
    | AcnDepPresence _
    | AcnDepPresenceStr _
    | AcnDepChoiceDeterminant _ -> ValueConsumer

/// The type at a path (MD, TA, then component / alternative / element nodes; references followed), None when the path
/// leaves the type.
let private typeAtPath (r: AstRoot) (nodes: ScopeNode list) : Asn1Type option =
    let rec walk (t: Asn1Type) (nodes: ScopeNode list) =
        match nodes with
        | [] -> Some t
        | n :: rest ->
            let child =
                match n, t.ActualType.Kind with
                | SEQ_CHILD (name, _), Sequence s ->
                    s.children |> List.tryPick (fun c -> match c with Asn1Child c when c.Name.Value = name -> Some c.Type | Asn1Child _ | AcnChild _ -> None)
                | CH_CHILD (name, _, _), Choice ch -> ch.children |> List.tryFind (fun c -> c.Name.Value = name) |> Option.map (fun c -> c.Type)
                | SQF, SequenceOf sqf -> Some sqf.child
                | _ -> None
            child |> Option.bind (fun c -> walk c rest)
    match nodes with
    | (MD md) :: (TA tas) :: rest -> r.typeAssignmentsMap.TryFind (md, tas) |> Option.bind (fun ts -> walk ts.Type rest)
    | _ -> None

/// The name of the type a parameter belongs to: the type assignment a reference site refers to (the dependencies are
/// built per reference site, so a parameter's id is the site's path + the parameter).
let private parameterTypeName (r: AstRoot) (prm: AcnParameter) =
    let sitePath = prm.id.ToScopeNodeList |> List.take (prm.id.ToScopeNodeList.Length - 1)
    match typeAtPath r sitePath |> Option.map (fun t -> t.Kind) with
    | Some (ReferenceType rf) -> rf.tasName.Value
    | Some _ | None -> (List.last sitePath).StrValue

/// A dependency whose dependent lies inside the elements of a SEQUENCE OF that does not hold its determinant: one
/// determinant for every element. The holder of a field is the deepest node its path shares with the dependent's (a
/// field of an element consumed in the same element is not such a case); the holder of a parameter is its reference
/// site. Gives the SEQUENCE OF's name (the parameterized type's when the type is the SEQUENCE OF), the dependent's
/// path below the holder and the holder's length.
let private sequenceOfBetween (r: AstRoot) (d: AcnDependency) : (string * ScopeNode list * int) option =
    let depPath = d.asn1Type.ToScopeNodeList
    let commonLength (a: ScopeNode list) = Seq.zip a depPath |> Seq.takeWhile (fun (x, y) -> x = y) |> Seq.length
    let holderLength =
        match d.determinant with
        | AcnChildDeterminant ac      -> commonLength ac.id.ToScopeNodeList
        | AcnParameterDeterminant prm ->
            let site = prm.id.ToScopeNodeList |> List.take (prm.id.ToScopeNodeList.Length - 1)
            match commonLength site = site.Length with
            | true  -> site.Length
            // --acn-v2 after closure conversion (Issue 309 review): a consumer outside the reference site reads the
            // producer parameter of a field that site exposes upward; the field's holder relation is the site's
            | false -> commonLength site
    let below = depPath |> List.skip (min holderLength depPath.Length)
    match below |> List.tryFindIndex (fun n -> match n with SQF -> true | _ -> false) with
    | None   -> None
    | Some i ->
        let seqOf =
            match i, d.determinant with
            | 0, AcnParameterDeterminant prm -> parameterTypeName r prm
            | 0, AcnChildDeterminant _       -> (List.item (holderLength - 1) depPath).StrValue
            | _, _                           -> (List.item (i - 1) below).StrValue
        Some (seqOf, below, holderLength)

/// Whether the dependent's path, below its first `fromLength` nodes, passes an OPTIONAL component or a CHOICE
/// alternative: a check that the update / patch evaluates on that part of the path (getAccessFromScopeNodeList emits one
/// for every SEQ_CHILD marked optional and every CH_CHILD).
let private checksBelow (d: AcnDependency) (fromLength: int) =
    d.asn1Type.ToScopeNodeList |> List.skip fromLength |> List.exists (fun n ->
        match n with
        | SEQ_CHILD (_, isOptional) -> isOptional
        | CH_CHILD _                -> true
        | SQF | MD _ | TA _ | PRM _ | VA _ -> false)

/// loopDependencyKind for a dependency inside the elements of a SEQUENCE OF (q/issues.md Issue 124, Codex i124a F3): a
/// constant consumer whose path below the first SEQUENCE OF passes an OPTIONAL component or a CHOICE alternative reads
/// the element (its exist flag / kind) to know whether it is encoded, so it is a value consumer there; checks above the
/// SEQUENCE OF need no element and keep it constant.
let private loopKind (r: AstRoot) (d: AcnDependency) =
    match loopDependencyKind d, sequenceOfBetween r d with
    | ConstantConsumer, Some (_, below, holderLength) ->
        let firstSqf = below |> List.findIndex (fun n -> match n with SQF -> true | SEQ_CHILD _ | CH_CHILD _ | MD _ | TA _ | PRM _ | VA _ -> false)
        match checksBelow d (holderLength + firstSqf) with
        | true  -> ValueConsumer
        | false -> ConstantConsumer
    | ConstantConsumer, None
    | (ValueConsumer | ContainingConsumer | ArgumentLink _), _ -> loopDependencyKind d

let private pathText (nodes: ScopeNode list) = nodes |> List.map (fun n -> n.StrValue) |> String.concat "."

/// Whether a type assignment (ReferenceType) lies on the dependent's path below the determinant's holder: --acn-v2
/// closure conversion makes every such reference a function of its own that receives the field as a parameter
/// (AcnClosureConversion.transformType), and the consumer inside it a consumer of that parameter, which the
/// specialised encoder patches from every element (DAstACNDeferred patchLoopBlock). Unknown paths count as references.
let private referenceBelowHolder (r: AstRoot) (d: AcnDependency) (holderLength: int) : bool =
    let depPath = d.asn1Type.ToScopeNodeList
    [holderLength + 1 .. depPath.Length] |> List.exists (fun n ->
        match typeAtPath r (List.take n depPath) |> Option.map (fun t -> t.Kind) with
        | None                    -> true
        | Some (ReferenceType _)  -> true
        | Some _                  -> false)

/// A field consumed inside the elements of a SEQUENCE OF by a consumer that no type assignment separates from it
/// (`items SEQUENCE OF OCTET STRING [size n]`, a present-when / CHOICE determinant in an inline element): --acn-v2
/// encodes the field in the same function as the elements and has no per-element patch for it yet (cycle i124b);
/// constant and CONTAINING consumers excepted (handled in both shapes). `exemptReferences` = false after closure
/// conversion, where such a consumer can no longer be inside a reference.
/// --acn-v2 after closure conversion: the field a producer parameter stands for when the dependency's consumer lies
/// outside the parameter's reference site (a field exposed upward by a referenced component, read outside it): the
/// RefTypeArgument link that passes the field itself to the parameter (closure conversion adds it at the outermost
/// boundary). None for a parameter whose consumer is inside its site (an ordinary ACN parameter).
let private exposedProducerField (deps: AcnInsertedFieldDependencies) (d: AcnDependency) (prm: AcnParameter) : AcnChild option =
    let site = prm.id.ToScopeNodeList |> List.take (prm.id.ToScopeNodeList.Length - 1)
    let depPath = d.asn1Type.ToScopeNodeList
    match site.Length <= depPath.Length && List.take site.Length depPath = site with
    | true  -> None
    | false ->
        deps.acnDependencies |> List.tryPick (fun x ->
            match x.dependencyKind, x.determinant with
            | AcnDepRefTypeArgument p, AcnChildDeterminant ac when p.id = prm.id -> Some ac
            | _ -> None)

let private sameFunctionLoopConsumer (r: AstRoot) (deps: AcnInsertedFieldDependencies) (exemptReferences: bool) (d: AcnDependency) : (AcnChild * string * ScopeNode list) option =
    match d.determinant, loopKind r d, sequenceOfBetween r d with
    | AcnChildDeterminant ac, ValueConsumer, Some (seqOf, below, holderLength) ->
        match exemptReferences && referenceBelowHolder r d holderLength with
        | true  -> None
        | false -> Some (ac, seqOf, below)
    // Issue 309 review (Codex F1): after closure conversion a consumer of a field exposed upward reads the producer
    // parameter; inside the elements of a SEQUENCE OF of the field's encoding function it has no per-element patch
    // either (the epilogue patched it once, after the loop, from the last element): the same rejection
    | AcnParameterDeterminant prm, ValueConsumer, Some (seqOf, below, holderLength) ->
        match exposedProducerField deps d prm, exemptReferences && referenceBelowHolder r d holderLength with
        | Some ac, false -> Some (ac, seqOf, below)
        | Some _, true | None, _ -> None
    | AcnChildDeterminant _, (ConstantConsumer | ContainingConsumer | ArgumentLink _), _
    | AcnChildDeterminant _, ValueConsumer, None
    | AcnParameterDeterminant _, (ConstantConsumer | ContainingConsumer | ArgumentLink _), _
    | AcnParameterDeterminant _, ValueConsumer, None -> None

let private sameFunctionLoopConsumerMessage (ac: AcnChild) (seqOf: string) (below: ScopeNode list) (bAcnV2: bool) =
    match bAcnV2 with
    | true ->
        sprintf "ACN field '%s' is consumed inside the elements of SEQUENCE OF '%s' (by '%s') with no type assignment between them. This is not supported yet: make the consumer, or a component that contains it inside the elements, a reference to a type assignment." ac.Name.Value seqOf (pathText below)
    | false ->
        sprintf "ACN field '%s' is consumed inside the elements of SEQUENCE OF '%s' (by '%s'). Legacy ACN does not support this; --acn-v2 supports it when the consumer, or a component that contains it inside the elements, is a reference to a type assignment." ac.Name.Value seqOf (pathText below)

/// --acn-v2 (q/issues.md Issue 124, cycle i124a): reject a field consumed inside the elements of a SEQUENCE OF of the
/// same encoding function (sameFunctionLoopConsumer). Run before closure conversion with references exempt, and after
/// it without (the dependencies it left to the encoding function of the field; the same message).
let checkSameFunctionLoopConsumers (r: AstRoot) (deps: AcnInsertedFieldDependencies) (exemptReferences: bool) =
    deps.acnDependencies |> List.iter (fun d ->
        match sameFunctionLoopConsumer r deps exemptReferences d with
        | None -> ()
        | Some (ac, seqOf, below) -> raise (SemanticError (ac.Name.Location, sameFunctionLoopConsumerMessage ac seqOf below true)))

/// Legacy ACN only (without --acn-v2), q/issues.md Issues 122 / 124 (cycle i124a): a determinant consumed inside the
/// elements of a SEQUENCE OF that does not hold it would have to be written from every element; the legacy update
/// reads one element, before the loop, with an index that is not set (or the index of an outer SEQUENCE OF on the
/// inner array, Issue 122). Rejected: a consumer, a CONTAINING length, an argument passed to the elements; a field or
/// a parameter (the consumer inside a parameterized type). Constant consumers (SIZE min = max) are right and stay; an
/// argument whose consumers are all constant too. Runs after checkLegacySequenceOfArguments (its message first).
let checkLegacySequenceOfConsumers (r: AstRoot) (deps: AcnInsertedFieldDependencies) =
    // whether a parameter reaches a consumer that is not a constant, or a constant one behind an OPTIONAL component /
    // CHOICE alternative of the element the argument is passed to (F3; R2-1: the check may also lie on the path of an
    // argument link, between the SEQUENCE OF and the reference site or between two sites of a chain, behindCheck)
    let rec readsValue (seen: Set<ReferenceToType>) (behindCheck: bool) (prm: AcnParameter) =
        match seen.Contains prm.id with
        | true  -> false
        | false ->
            deps.acnDependencies |> List.exists (fun d ->
                d.determinant.id = prm.id &&
                (let behindCheck = behindCheck || checksBelow d (prm.id.ToScopeNodeList.Length - 1)
                 match loopDependencyKind d with
                 | ConstantConsumer          -> behindCheck
                 | ValueConsumer
                 | ContainingConsumer        -> true
                 | ArgumentLink calleePrm    -> readsValue (seen.Add prm.id) behindCheck calleePrm))
    let determinantText (d: AcnDependency) =
        match d.determinant with
        | AcnChildDeterminant ac      -> sprintf "ACN field '%s'" ac.Name.Value, ac.Name.Location
        | AcnParameterDeterminant prm -> sprintf "ACN parameter '%s' of type '%s'" prm.name (parameterTypeName r prm), prm.loc
    deps.acnDependencies |> List.iter (fun d ->
        match sequenceOfBetween r d, loopKind r d with
        | None, _ | Some _, ConstantConsumer -> ()
        | Some (seqOf, below, holderLength), ArgumentLink prm ->
            let firstSqf = below |> List.findIndex (fun n -> match n with SQF -> true | SEQ_CHILD _ | CH_CHILD _ | MD _ | TA _ | PRM _ | VA _ -> false)
            match readsValue Set.empty (checksBelow d (holderLength + firstSqf)) prm with
            | false -> ()
            | true  ->
                let what, loc = determinantText d
                raise (SemanticError (loc, sprintf "%s is passed as an argument to the elements of SEQUENCE OF '%s' (to '%s'). This is supported only with --acn-v2." what seqOf (pathText below)))
        | Some (seqOf, below, _), (ValueConsumer | ContainingConsumer) ->
            match sameFunctionLoopConsumer r deps true d with
            | Some (ac, seqOf, below) -> raise (SemanticError (ac.Name.Location, sameFunctionLoopConsumerMessage ac seqOf below false))
            | None ->
                let what, loc = determinantText d
                raise (SemanticError (loc, sprintf "%s is consumed inside the elements of SEQUENCE OF '%s' (by '%s'). This is supported only with --acn-v2." what seqOf (pathText below))))

/// The ACN fields that reach parameter prmId through RefTypeArgument links.
let private fieldsOfParameter (deps:AcnInsertedFieldDependencies) : ReferenceToType -> AcnChild list =
    let links =
        deps.acnDependencies |> List.choose (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument prm -> Some (prm.id, d.determinant)
            | _                         -> None)
    let rec fieldsOf (seen:Set<ReferenceToType>) (prmId:ReferenceToType) : AcnChild list =
        match seen.Contains prmId with
        | true  -> []
        | false ->
            links |> List.filter (fun (p, _) -> p = prmId) |> List.collect (fun (_, det) ->
                match det with
                | AcnChildDeterminant ac      -> [ac]
                | AcnParameterDeterminant prm -> fieldsOf (seen.Add prmId) prm.id)
    fieldsOf Set.empty

/// The sizes of the dependent of a size determinant (None: another dependency).
let private dependentSizes (d:AcnDependency) : (BigInteger*BigInteger) option =
    match d.dependencyKind with
    | AcnDepSizeDeterminant (minSize, maxSize, _)          -> Some (minSize.acn, maxSize.acn)
    | AcnDepIA5StringSizeDeterminant (minSize, maxSize, _) -> Some (minSize.acn, maxSize.acn)
    | AcnDepSizeDeterminant_bit_oct_str_contain o          -> o.encodingOptions |> Option.map (fun e -> e.minSize.acn, e.maxSize.acn)
    | AcnDepRefTypeArgument _
    | AcnDepPresenceBool
    | AcnDepPresence _
    | AcnDepPresenceStr _
    | AcnDepChoiceDeterminant _                            -> None

/// A size determinant passed as an ACN argument (`Inner <INTEGER:len> [] { p [size len] }`, `Outer [] { len INTEGER
/// [size 8], w <len> [] }`) must hold the sizes of the dependent like a size field of the same SEQUENCE
/// (`checkIntHasEnoughSpace` in sizeReference): every ACN field that reaches the parameter through RefTypeArgument links
/// is checked against the dependent's SIZE range (q/issues.md Issue 78; before, the encoders wrote the low bits of a
/// larger size). A parameter of the outermost type (no field passes it) is not checked.
let checkSizeParameterRanges (deps:AcnInsertedFieldDependencies) =
    let fieldsOf = fieldsOfParameter deps
    deps.acnDependencies |> List.iter (fun d ->
        match d.determinant, dependentSizes d with
        | AcnParameterDeterminant prm, Some (minSize, maxSize) ->
            fieldsOf prm.id |> List.iter (fun ac ->
                match ac.Type with
                | AcnInteger ai -> ai.checkIntHasEnoughSpace minSize maxSize
                | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ | AcnReferenceToIA5String _ -> ())
        | AcnParameterDeterminant _, None
        | AcnChildDeterminant _, _ -> ())

/// q/issues.md Issue 292 (cycle ch1): the type of a size determinant field must hold every size of the dependent it
/// determines (`k Ch []`, `Ch ::= Base (0..3)`, `data OCTET STRING (SIZE(0..10))`, `[size k]`). Before, a size outside the
/// type's range aborted the encoder, or (C --acn-v2, Ada legacy) was written as its low bits with success; with an
/// encoding of its own (pos-int, size 8) C encoded and decoded it, and the Ada decoder rejected it. Each dependent is judged
/// alone, as by checkIntHasEnoughSpace. The range is the hull of the type's values (`(0..1 | 6..7)`
/// holds 0..7), the listed extension additions included (`(0..3, ..., 4..10)`); a marker alone (`(0..3, ...)`) adds none.
let private checkSizesWithinFieldType (ac:AcnChild) (ai:AcnInteger) (dependent:ReferenceToType) (sizeMin:BigInteger) (sizeMax:BigInteger) =
    let valueRange =
        match ai.cons with
        | []    -> ai.uperRange
        | cons  -> uPER.getIntTypeConstraintValueRange cons ai.Location
    let typeValues, holdsEverySize =
        match valueRange with
        | Concrete (a, b)   -> sprintf "%A .. %A" a b, a <= sizeMin && sizeMax <= b
        | PosInf a          -> sprintf "%A .. MAX" a, a <= sizeMin
        | NegInf b          -> sprintf "MIN .. %A" b, sizeMax <= b
        | Full              -> "MIN .. MAX", true
    match holdsEverySize with
    | true  -> ()
    | false ->
        let extension =
            ai.cons |> List.tryPick (fun c ->
                match c with
                | RangeRootConstraint _     -> Some " (the extension marker alone adds no values)"
                | RangeRootConstraint2 _    -> Some ", the extension additions included"
                | RangeUnionConstraint _ | RangeIntersectionConstraint _ | RangeAllExceptConstraint _ | RangeExceptConstraint _
                | RangeSingleValueConstraint _ | RangeConstraint _ | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _ -> None)
            |> Option.defaultValue ""
        raise(SemanticError(ai.Location, sprintf "ACN field '%s' determines the size of '%s', which can be %A .. %A, but the values of the field's type are %s%s. Use a type that holds every size (a wider range does not change the bytes of a field with a fixed size encoding, e.g. [encoding pos-int, size 8])." ac.id.AsString dependent.AsString sizeMin sizeMax typeValues extension))

/// checkSizesWithinFieldType for every size determinant field, also one that reaches the dependent through parameters.
/// Runs after the checks of what legacy ACN does not support, whose messages come first as before.
let checkSizeFieldTypes (deps:AcnInsertedFieldDependencies) =
    let fieldsOf = fieldsOfParameter deps
    deps.acnDependencies |> List.iter (fun d ->
        match dependentSizes d with
        | None                      -> ()
        | Some (minSize, maxSize)   ->
            let fields =
                match d.determinant with
                | AcnChildDeterminant ac        -> [ac]
                | AcnParameterDeterminant prm   -> fieldsOf prm.id
            fields |> List.iter (fun ac ->
                match ac.Type with
                | AcnInteger ai -> checkSizesWithinFieldType ac ai d.asn1Type minSize maxSize
                | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ | AcnReferenceToIA5String _ -> ()))

/// Cycle h1 (option 3) + i399: every literal of a CHOICE present-when condition whose determinant is an ACN parameter
/// (`Ch <INTEGER:d> [] { a [present-when d=='7F'H], b [present-when d == 2] }`) is judged against every ACN field that
/// reaches the parameter through RefTypeArgument links, at every reference site, through several levels and modules
/// (the link walk of checkSizeParameterRanges, Issue 78), with the functions of a determinant field: a HEX / BIT
/// literal by judgeHexBitLiteral (h1), every INTEGER literal by judgePresenceIntValue (Issue 399: before, a decimal
/// literal was checked only against the parameter's own type), every string literal by judgePresenceStrValue (Issue
/// 332). A parameter that no field reaches (a type without reference site, a parameter of the outermost type) is
/// accepted: no encoding uses the literal (George 2026-12-13).
let checkPresenceArguments (args:CommandLineSettings) (deps:AcnInsertedFieldDependencies) =
    let links =
        deps.acnDependencies |> List.choose (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument prm -> Some (prm.id, d.determinant, d.asn1Type)
            | AcnDepSizeDeterminant _ | AcnDepIA5StringSizeDeterminant _ | AcnDepSizeDeterminant_bit_oct_str_contain _
            | AcnDepPresenceBool | AcnDepPresence _ | AcnDepPresenceStr _ | AcnDepChoiceDeterminant _ -> None)
    // every field reaching the parameter, with the reference site whose argument it is
    let rec fieldsOf (seen:Set<ReferenceToType>) (prmId:ReferenceToType) : (AcnChild*ReferenceToType) list =
        match seen.Contains prmId with
        | true  -> []
        | false ->
            links |> List.filter (fun (p, _, _) -> p = prmId) |> List.collect (fun (_, det, site) ->
                match det with
                | AcnChildDeterminant ac      -> [(ac, site)]
                | AcnParameterDeterminant prm -> fieldsOf (seen.Add prmId) prm.id)
    let locText (l:SrcLoc) = sprintf "%s:%d:%d" (Path.GetFileName l.srcFilename) l.srcLine l.charPos
    let siteText (site:ReferenceToType) = site.ToScopeNodeList |> List.map (fun n -> n.StrValue) |> String.concat "."
    let argumentText (prm:AcnParameter) (ac:AcnChild) (site:ReferenceToType) =
        sprintf "field '%s' (%s), the argument of parameter '%s' at '%s'" ac.Name.Value (locText ac.Name.Location) prm.name (siteText site)
    // fail closed (not reached since i399: checkArgument accepts for an INTEGER / string parameter only an INTEGER /
    // string field, Issue 405)
    let notOfKind (prm:AcnParameter) (ac:AcnChild) (site:ReferenceToType) (loc:SrcLoc) (kind:string) =
        raise (SemanticError(loc, sprintf "The %s is not an %s field: a present-when value needs an %s determinant" (argumentText prm ac site) kind kind))
    deps.acnDependencies |> List.iter (fun d ->
        match d.determinant, d.dependencyKind with
        | AcnParameterDeterminant prm, AcnDepPresence (relPath, ch) ->
            let literals =
                ch.children |> List.collect (fun c ->
                    c.acnPresentWhenConditions |> List.choose (fun pc ->
                        match pc with
                        | PresenceInt (rp, v, notation) when rp = relPath -> Some (v, notation)
                        | PresenceInt _ | PresenceStr _ -> None))
            match literals with
            | [] -> ()
            | (v0, _)::_ ->
                fieldsOf Set.empty prm.id |> List.iter (fun (ac, site) ->
                    match ac.Type with
                    | AcnInteger ai ->
                        // every literal, judged against this argument as on a determinant field (checkAcnType of
                        // checkChoicePresentWhen): HEX / BIT first (their messages ask for decimal), then the value
                        literals |> List.iter (fun (v, notation) ->
                            match notation with
                            | DecimalLiteral                    -> ()
                            | HexLiteral txt | BitLiteral txt   ->
                                let fieldText = sprintf "Field '%s' (%s), the argument of parameter '%s' at '%s'," ac.Name.Value (locText ac.Name.Location) prm.name (siteText site)
                                judgeHexBitLiteral fieldText ai.acnEncodingClass ai.uperRange ai.cons ai.acnProperties.mappingFunction txt v
                            judgePresenceIntValue args (ArgumentField (argumentText prm ac site)) ai v)
                    | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ | AcnReferenceToIA5String _ ->
                        notOfKind prm ac site v0.Location "INTEGER")
        | AcnParameterDeterminant prm, AcnDepPresenceStr (relPath, ch, _) ->
            let literals =
                ch.children |> List.collect (fun c ->
                    c.acnPresentWhenConditions |> List.choose (fun pc ->
                        match pc with
                        | PresenceStr (rp, v) when rp = relPath -> Some v
                        | PresenceStr _ | PresenceInt _ -> None))
            match literals with
            | [] -> ()
            | v0::_ ->
                fieldsOf Set.empty prm.id |> List.iter (fun (ac, site) ->
                    match ac.Type with
                    | AcnReferenceToIA5String str ->
                        literals |> List.iter (fun v -> judgePresenceStrValue (ArgumentField (argumentText prm ac site)) str.str v)
                    | AcnInteger _ | AcnBoolean _ | AcnNullType _ | AcnReferenceToEnumerated _ ->
                        notOfKind prm ac site v0.Location "IA5String")
        // Cycle pw4 (Issue 435, George Q3 = C): an INTEGER field passed (through any number of parameters) to an
        // ENUMERATED determinant parameter holds the selected item's number. C legacy wrote the item's ASN.1 value (the C
        // enum constant), --acn-v2 (C + Ada) the item's ACN encoding value (acnEncodeValue: its enumeration index, or the
        // encode-values number of the parameter type's ACN), so the modes disagreed on the wire unless both are the
        // position. Accepted only then, and only when every position is a value of the field (type range and ACN
        // encoding; no encoding check with a mapping function, as judgePresenceIntValue). An ENUMERATED field: its type must
        // have every item of the parameter's type.
        | AcnParameterDeterminant prm, AcnDepChoiceDeterminant (enm, ch, _) ->
            let loc =
                match ch.acnProperties.enumDeterminant with
                | Some (RelativePath (p0::_)) -> p0.Location
                | Some (RelativePath [])
                | None                        -> prm.loc
            let items = enm.enm.items
            let lastPos = items.Length - 1
            fieldsOf Set.empty prm.id |> List.iter (fun (ac, site) ->
                match ac.Type with
                | AcnInteger ai ->
                    // the reason and the second remedy (the first: an ENUMERATED field of the parameter's type)
                    let valueDetail (itm:NamedItem) =
                        Some (sprintf "item '%s' has the value %A" itm.Name.Value itm.definitionValue,
                              sprintf "number the items 0 .. %d" lastPos)
                    let detail =
                        match enm.enm.encodeValues with
                        // with encode-values the ACN number is the item's value or its item number: per item, in
                        // declaration order
                        | true  ->
                            items |> List.indexed |> List.tryPick (fun (i, itm) ->
                                let pos = BigInteger i
                                match itm.definitionValue = pos, itm.acnEncodeValue = pos with
                                | true, true    -> None
                                | false, _      -> valueDetail itm
                                // the values are the positions, so the number comes from an item spec
                                | true, false   ->
                                    Some (sprintf "item '%s' is encoded as %A (encode-values)" itm.Name.Value itm.acnEncodeValue,
                                          sprintf "remove the item numbers of '%s' from its ACN encode-values specification" enm.tasName))
                        // without, the ACN number is the enumeration index (cycle en1), which is every item's position
                        // exactly when every value is its position: judge the values only (an item whose value is its
                        // position can have another index because of a later item's value)
                        | false ->
                            items |> List.indexed |> List.tryPick (fun (i, itm) ->
                                match itm.definitionValue = BigInteger i with
                                | true  -> None
                                | false -> valueDetail itm)
                    match detail with
                    | None                  -> ()
                    | Some (reason, remedy) ->
                        raise (SemanticError(loc, sprintf "The INTEGER %s holds the number of an item of ENUMERATED '%s', which is supported only when every item's value and ACN encoding are its position (0 .. %d): %s. Use an ENUMERATED field of type '%s', or %s" (argumentText prm ac site) enm.tasName lastPos reason enm.tasName remedy))
                    // every position is one of the field's values
                    let rangeText =
                        match ai.uperRange with
                        | Concrete (a, b) when a > 0I || b < BigInteger lastPos -> Some (sprintf "its range is %A .. %A" a b)
                        | NegInf b when b < BigInteger lastPos                  -> Some (sprintf "its range is MIN .. %A" b)
                        | PosInf a when a > 0I                                  -> Some (sprintf "its range is %A .. MAX" a)
                        | Concrete _ | NegInf _ | PosInf _ | Full               -> None
                    let encodingText =
                        match ai.acnProperties.mappingFunction, AcnEncodingClasses.intEncodingValueRange ai.acnEncodingClass with
                        | None, AcnEncodingClasses.EncRange (a, b) when a > 0I || b < BigInteger lastPos -> Some (sprintf "its ACN encoding holds %A .. %A" a b)
                        | _, AcnEncodingClasses.EncNoValue                                               -> Some "its ACN encoding holds no value (its size is too small)"
                        | None, AcnEncodingClasses.EncRange _
                        | None, AcnEncodingClasses.EncNoFixedLimit
                        | Some _, AcnEncodingClasses.EncRange _
                        | Some _, AcnEncodingClasses.EncNoFixedLimit                                     -> None
                    match rangeText |> Option.orElse encodingText with
                    | None   -> ()
                    | Some t -> raise (SemanticError(loc, sprintf "The INTEGER %s holds the number of an item of ENUMERATED '%s' (0 .. %d), but %s" (argumentText prm ac site) enm.tasName lastPos t))
                // an ENUMERATED field of another type must have every item of the parameter's type (the decoder's
                // case labels and the --acn-v2 numbers are looked up by item name; before, a missing name crashed
                // --acn-v2 generation and failed the legacy build). A superset type is not judged here (Issue 454).
                | AcnReferenceToEnumerated fe ->
                    let fieldItems = fe.enumerated.items |> List.map (fun itm -> itm.Name.Value) |> Set.ofList
                    match items |> List.tryFind (fun itm -> not (fieldItems.Contains itm.Name.Value)) with
                    | None     -> ()
                    | Some itm ->
                        raise (SemanticError(loc, sprintf "The ENUMERATED %s is of type '%s', which has no item '%s' of ENUMERATED '%s' (the parameter's type). Use an ENUMERATED field of type '%s'" (argumentText prm ac site) fe.tasName.Value itm.Name.Value enm.tasName enm.tasName))
                // rejected earlier (acnArgumentAccepted: an ENUMERATED parameter takes an ENUMERATED or INTEGER field)
                | AcnBoolean _ | AcnNullType _ | AcnReferenceToIA5String _ -> ())
        | AcnParameterDeterminant _, AcnDepRefTypeArgument _
        | AcnParameterDeterminant _, AcnDepSizeDeterminant _
        | AcnParameterDeterminant _, AcnDepIA5StringSizeDeterminant _
        | AcnParameterDeterminant _, AcnDepSizeDeterminant_bit_oct_str_contain _
        | AcnParameterDeterminant _, AcnDepPresenceBool
        | AcnChildDeterminant _, _ -> ())

/// Legacy ACN only (without --acn-v2), q/issues.md Issue 80: the update of the size field of an OCTET / BIT STRING
/// (CONTAINING X) with an external size encodes the contents into one temporary buffer of the encoding function
/// (C `arr` / `bitStrm`, Ada `tmpBs`), and the component copies it later. Two such components in one function (the
/// fields of one type assignment, the parameterized types it passes them to are inlined) share the buffer: every
/// update runs before the copies, so a component is written with the bytes of another. Rejected unless the components
/// are alternatives of one CHOICE (only one is encoded). --acn-v2 encodes each region in place.
let checkLegacyContainingSizeFields (deps:AcnInsertedFieldDependencies) =
    let links =
        deps.acnDependencies |> List.choose (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument prm -> Some (prm.id, d.determinant)
            | _                         -> None)
    let rec fieldsOf (seen:Set<ReferenceToType>) (det:Determinant) : AcnChild list =
        match det with
        | AcnChildDeterminant ac      -> [ac]
        | AcnParameterDeterminant prm ->
            match seen.Contains prm.id with
            | true  -> []
            | false -> links |> List.filter (fun (p, _) -> p = prm.id) |> List.collect (snd >> fieldsOf (seen.Add prm.id))
    let typeAssignmentOf (id:ReferenceToType) = id.ToScopeNodeList |> List.truncate 2
    // two components in different alternatives of one CHOICE are never encoded together
    let exclusive (ReferenceToType a) (ReferenceToType b) =
        List.zip (List.truncate (min a.Length b.Length) a) (List.truncate (min a.Length b.Length) b)
        |> List.tryFind (fun (x, y) -> x <> y)
        |> Option.exists (fun (x, y) ->
            match x, y with
            | CH_CHILD _, CH_CHILD _ -> true
            | _                      -> false)
    deps.acnDependencies
    |> List.choose (fun d ->
        match d.dependencyKind with
        | AcnDepSizeDeterminant_bit_oct_str_contain o ->
            match o.encodingOptions |> Option.map (fun e -> e.acnEncodingClass) with
            | Some (SZ_EC_ExternalField _) -> Some d
            | _                            -> None
        | _ -> None)
    |> List.collect (fun d -> fieldsOf Set.empty d.determinant |> List.map (fun ac -> typeAssignmentOf ac.id, d.asn1Type, ac))
    |> List.groupBy (fun (tas, _, _) -> tas)
    |> List.iter (fun (_, xs) ->
        let components = xs |> List.distinctBy (fun (_, dependent, _) -> dependent) |> List.sortBy (fun (_, dependent, _) -> dependent.ToScopeNodeList |> List.map (fun n -> n.StrValue))
        components |> List.iteri (fun i (_, dep2, field2) ->
            match components |> List.take i |> List.tryFind (fun (_, dep1, _) -> not (exclusive dep1 dep2)) with
            | None -> ()
            | Some (_, dep1, _) ->
                let name (id:ReferenceToType) = id.ToScopeNodeList |> List.skip 2 |> List.map (fun n -> n.StrValue) |> String.concat "."
                let errMsg =
                    sprintf "OCTET / BIT STRING (CONTAINING ...) components '%s' and '%s' take their sizes from ACN fields of one encoding function (here '%s'), which legacy ACN encodes through one shared temporary buffer. This is supported only with --acn-v2." (name dep1) (name dep2) field2.Name.Value
                raise(SemanticError(field2.Name.Location, errMsg))))

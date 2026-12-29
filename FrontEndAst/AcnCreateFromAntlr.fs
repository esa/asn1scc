(*
* Copyright (c) 2008-2012 Semantix and (c) 2012-2015 Neuropublic
*
* This file is part of the ASN1SCC tool.
*
* Licensed under the terms of GNU General Public Licence as published by
* the Free Software Foundation.
*
*  For more informations see License.txt file
*)

module AcnCreateFromAntlr

open System
open System.Linq
open System.Numerics
open Antlr.Acn
open Antlr.Runtime.Tree
open Antlr.Runtime
open CommonTypes
open FsUtils
open FE_TypeDefinition
open AcnGenericCreateFromAntlr


open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open Language

let private tryGetProp (props:GenericAcnProperty list) fnPropKind =
    match props |> List.choose fnPropKind  with
    | e::_  -> Some e
    | _     -> None

/// Cycle i399 (review F4, R2-2): the literal of `present-when f == -N`, the list form with a negative value, which
/// the parser reads as an expression (the form's value has no sign). Only this top-level shape: any other expression
/// (e.g. `(k > -1 and k < 5)`) is an expression the user wrote and gets the general message.
let private negatedLiteral (e:AcnExpression) : IntLoc option =
    match e with
    | EqualExpression (_, Asn1LongField _, MinusUnaryExpression (_, IntegerConstantExp (v, _))) -> Some v
    | EqualExpression _
    | IntegerConstantExp _ | AcnIntegerConstExp _ | RealConstantExp _ | BooleanConstantExp _ | Asn1LongField _
    | NotUnaryExpression _ | MinusUnaryExpression _ | AdditionExpression _ | SubtractionExpression _
    | MultiplicationExpression _ | DivisionExpression _ | ModuloExpression _ | LessThanEqualExpression _
    | LessThanExpression _ | GreaterThanEqualExpression _ | GreaterThanExpression _ | NotEqualExpression _
    | AndExpression _ | OrExpression _ -> None

/// Cycle i399: the location of a present-when property (its first condition / the first leaf of its expression); None
/// for any other property.
let private presentWhenPropertyLocation (fallback:SrcLoc) (p:GenericAcnProperty) : SrcLoc option =
    match p with
    | PRESENT_WHEN conds ->
        match conds with
        | (GP_PresenceBool rp | GP_PresenceInt (rp, _, _) | GP_PresenceStr (rp, _))::_ -> Some rp.location
        | [] -> Some fallback
    | PRESENT_WHEN_EXP e -> Some (acnExpressionLocation e)
    | ENCODING _ | SIZE _ | ALIGNTONEXT _ | ENCODE_VALUES | SAVE_POSITION | TRUE_VALUE _ | FALSE_VALUE _ | PATTERN _
    | CHOICE_DETERMINANT _ | ENDIANNESS _ | ENUM_SET_VALUE _ | TERMINATION_PATTERN _ | MAPPING_FUNCTION _
    | POST_ENCODING_FUNCTION _ | PRE_DECODING_FUNCTION _ -> None

/// Cycle i399 (cycle h1 for HEX / BIT, i399 for every form): a present-when is read only from the spec of a SEQUENCE
/// component and of a CHOICE alternative. On a type assignment's own spec, on an ACN-inserted field and on a SEQUENCE
/// OF element it was parsed and ignored, so it is an error there (any form: condition list, boolean field,
/// expression). The one function of these places (checkIgnoredPresentWhen, the SEQUENCE OF merge).
let private rejectIgnoredPresentWhen (spec:AcnTypeEncodingSpec) =
    match spec.acnProperties |> List.tryPick (presentWhenPropertyLocation spec.loc) with
    | None      -> ()
    | Some loc  -> raise (SemanticError (loc, "present-when cannot be applied here: it is used only on OPTIONAL SEQUENCE components and CHOICE alternatives; remove it"))

/// Cycle pw3 (Issue 434, George 2026-12-18 Q4 = A): a child specification under a type without components (a leaf
/// type, also through references and as the contents of a CONTAINING, an ENUMERATED item, an ACN-inserted field) was
/// parsed and ignored by the merge (rc 0, `m [] { zz [present-when f] }` under an INTEGER): an error at the first such
/// child. An empty `{ }` stays accepted. An unnamed child (`[size 3]`, the SEQUENCE OF element form) carries the
/// placeholder name "#" without a location: it is located at its `[`.
let private childSpecLocation (c:ChildSpec) =
    match c.name.Value with
    | "#"   -> c.childEncodingSpec.loc
    | _     -> c.name.Location
let private childSpecText (c:ChildSpec) =
    match c.name.Value with
    | "#"   -> "A child specification"
    | n     -> sprintf "The child specification '%s'" n
let private rejectChildSpecOfLeaf (kindText:string) (acnType:AcnTypeEncodingSpec option) =
    match acnType with
    | None      -> ()
    | Some ts   ->
        match ts.children with
        | []    -> ()
        | c::_  -> raise (SemanticError (childSpecLocation c, sprintf "%s cannot be applied to %s: the type has no components; remove it" (childSpecText c) kindText))
/// The children of an ENUMERATED spec are its item specifications (`E [encode-values] { e1 [5] }`, read by
/// mergeEnumerated with encode-values only): a child that names no item, and a child of an item, are ignored: errors.
/// An item specification without encode-values stays accepted (used: 04-ENUMERATED/001, 14-RealCases/02-PUS; pw3 Q-B).
let private rejectIgnoredEnumeratedChildSpecs (items:Asn1Ast.NamedItem list) (acnType:AcnTypeEncodingSpec option) =
    match acnType with
    | None      -> ()
    | Some ts   ->
        ts.children |> List.iter (fun c ->
            match c.name.Value, items |> List.exists (fun it -> it.Name.Value = c.name.Value) with
            | "#", _    -> raise (SemanticError (childSpecLocation c, "A child specification without a name cannot be applied to an ENUMERATED type: its child specifications name its items; remove it"))
            | n, false  -> raise (SemanticError (childSpecLocation c, sprintf "'%s' is not an item of this ENUMERATED type: its specification would be ignored; remove it" n))
            | n, true   ->
                match c.childEncodingSpec.children with
                | []        -> ()
                | c2::_     -> raise (SemanticError (childSpecLocation c2, sprintf "%s cannot be applied to ENUMERATED item '%s': an item has no components; remove it" (childSpecText c2) n))
                // review r1 finding 4: mergeEnumerated reads only the value of an item specification (`a [5,
                // present-when (3)]` dropped the present-when). Two values here are legal: a reference site's item
                // value overrides its type assignment's (merged specs, site first); two values in one spec are judged
                // before the merge (checkIgnoredPresentWhen).
                c.childEncodingSpec.acnProperties |> List.iter (fun p ->
                    match p with
                    | ENUM_SET_VALUE _ -> ()
                    | PRESENT_WHEN _ | PRESENT_WHEN_EXP _ | ENCODING _ | SIZE _ | ALIGNTONEXT _ | ENCODE_VALUES | SAVE_POSITION
                    | TRUE_VALUE _ | FALSE_VALUE _ | PATTERN _ | CHOICE_DETERMINANT _ | ENDIANNESS _ | TERMINATION_PATTERN _
                    | MAPPING_FUNCTION _ | POST_ENCODING_FUNCTION _ | PRE_DECODING_FUNCTION _ ->
                        let loc = presentWhenPropertyLocation c.childEncodingSpec.loc p |> Option.defaultValue c.childEncodingSpec.loc
                        raise (SemanticError (loc, sprintf "The specification of ENUMERATED item '%s' takes only the item's value (e.g. %s [5]); its other properties would be ignored: remove them" n n))))
/// An ACN-inserted field's own `{ ... }` is parsed and dropped (the merge reads only its properties). Checked after the
/// field's type is mapped, so a field of an invalid type (`k S [] { a [] }`, S a SEQUENCE) keeps master's "Invalid
/// type for ACN inserted type" (the real mistake) instead of this message.
let private rejectChildSpecOfInsertedField (acnChild:ChildSpec) =
    match acnChild.childEncodingSpec.children with
    | []    -> ()
    | c::_  -> raise (SemanticError (childSpecLocation c, sprintf "%s cannot be applied to the ACN-inserted field '%s': an ACN-inserted field takes no child specifications; remove it" (childSpecText c) acnChild.name.Value))

let private  getEndiannessProperty (props:GenericAcnProperty list) =
    tryGetProp props (fun x -> match x with ENDIANNESS e -> Some e | _ -> None)

let private getIntSizeProperty  errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with SIZE e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_Fixed           v)   -> Some(AcnGenericTypes.Fixed (v.Value))
    | Some (GP_NullTerminated   )   ->
        match tryGetProp props (fun x -> match x with TERMINATION_PATTERN e -> Some e | _ -> None) with
        | Some bitPattern    ->
            printfn "bitPattern: %A" bitPattern
            printfn "bitPattern.Value.Length: %A" bitPattern.Value.Length
            match bitPattern.Value.Length % 8 <> 0 with
            | true  -> raise(SemanticError(bitPattern.Location, sprintf "termination-pattern value must be a sequence of bytes"  ))
            | false ->
                let ba = bitStringValueToByteArray bitPattern |> Seq.toList
                if ba.Length > 10 then
                    raise(SemanticError(bitPattern.Location, "termination-pattern cannot exceed 10 bytes"))
                Some(AcnGenericTypes.IntNullTerminated ba)
        | None      -> Some(AcnGenericTypes.IntNullTerminated ([byte 0]))
    | Some (GP_Deduced          )   -> raise(SemanticError(errLoc ,"'size deduced' is not applicable to this type"))
    | Some (GP_SizeDeterminant _)   -> raise(SemanticError(errLoc ,"Expecting an Integer value or an ACN constant as value for the size property"))

let private getStringSizeProperty (minSize:BigInteger) (maxSize:BigInteger) errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with SIZE e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_Fixed           v)   ->
        match minSize = maxSize with
        | false ->
            let errMessage = sprintf "The size constraints of the ASN.1  allows variable items (%A .. %A). Therefore, you should either remove the size property (in which case the size determinant will be encoded automatically exactly like uPER), or use a an Integer field as size determinant"  minSize maxSize
            raise(SemanticError(errLoc ,errMessage))
        | true  ->
            match minSize = v.Value with
            | true  -> None
            | false -> raise(SemanticError(errLoc , (sprintf "The size property must either be ommited or have the fixed value %A" minSize)))
    | Some (GP_NullTerminated   )   ->
        match tryGetProp props (fun x -> match x with TERMINATION_PATTERN e -> Some e | _ -> None) with
        | Some bitPattern    ->
            match bitPattern.Value.Length % 8 <> 0 with
            | true  -> raise(SemanticError(bitPattern.Location, sprintf "termination-pattern value must be a sequence of bytes"  ))
            | false ->
                let ba = bitStringValueToByteArray bitPattern |> Seq.toList
                if ba.Length > 10 then
                    raise(SemanticError(bitPattern.Location, "termination-pattern cannot exceed 10 bytes"))
                Some(AcnGenericTypes.StrNullTerminated ba)
        | None      -> Some(AcnGenericTypes.StrNullTerminated ([byte 0]))
    | Some (GP_Deduced          )   ->
        match tryGetProp props (fun x -> match x with TERMINATION_PATTERN e -> Some e | _ -> None) with
        | Some b    -> raise(SemanticError(b.Location, "'termination-pattern' requires 'size null-terminated'"))
        | None      ->
            match minSize = maxSize with
            | true  -> raise(SemanticError(errLoc, "'size deduced' is pointless for a fixed-size type; remove the size property"))
            | false -> Some AcnGenericTypes.StrDeduced
    | Some (GP_SizeDeterminant fld)   -> (Some (AcnGenericTypes.StrExternalField fld))

let private getSizeableSizeProperty (minSize:BigInteger) (maxSize:BigInteger) errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with SIZE e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_Fixed           v)   ->
        match minSize = maxSize with
        | false ->
            let errMessage = sprintf "The size constraints of the ASN.1  allows variable items (%A .. %A). Therefore, you should either remove the size property (in which case the size determinant will be encoded automatically exactly like uPER), or use a an Integer field as size determinant"  minSize maxSize
            raise(SemanticError(errLoc ,errMessage))
        | true  ->
            match minSize = v.Value with
            | true  -> None
            | false -> raise(SemanticError(errLoc , (sprintf "The size property must either be ommited or have the fixed value %A" minSize)))
    | Some (GP_SizeDeterminant fld)   -> (Some (SzExternalField fld))
    | Some (GP_NullTerminated   )   ->
        match tryGetProp props (fun x -> match x with TERMINATION_PATTERN e -> Some e | _ -> None) with
        | Some b    -> Some(AcnGenericTypes.SzNullTerminated b)
        | None      -> raise(SemanticError(errLoc , (sprintf "No 'termination-pattern' was provided")))
    | Some (GP_Deduced          )   ->
        match tryGetProp props (fun x -> match x with TERMINATION_PATTERN e -> Some e | _ -> None) with
        | Some b    -> raise(SemanticError(b.Location, "'termination-pattern' requires 'size null-terminated'"))
        | None      ->
            match minSize = maxSize with
            | true  -> raise(SemanticError(errLoc, "'size deduced' is pointless for a fixed-size type; remove the size property"))
            | false -> Some AcnGenericTypes.SzDeduced

/// For messages about an OCTET / BIT STRING (CONTAINING X): its name (X can be a string too) and the unit of its size
let private containerText octOrBitStr =
    match octOrBitStr with
    | ContainedInOctString  -> "OCTET STRING", "octets"
    | ContainedInBitString  -> "BIT STRING", "bits"

/// getSizeableSizeProperty for the size of an OCTET / BIT STRING (CONTAINING contents), in octets / bits
let private getContainingSizeProperty octOrBitStr (contents:StringLoc) (minSize:BigInteger) (maxSize:BigInteger) errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with SIZE e -> Some e | _ -> None) with
    | Some (GP_Fixed _) when minSize <> maxSize ->
        let container, units = containerText octOrBitStr
        raise(SemanticError(errLoc, sprintf "The encoding of '%s' takes %A .. %A %s, so the size of the %s cannot be a constant: remove the size property (the %s then has a length of its own) or use an INTEGER field" contents.Value minSize maxSize units container container))
    | Some _ | None -> getSizeableSizeProperty minSize maxSize errLoc props

let private getIntEncodingProperty errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with ENCODING e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_PosInt         ) ->  Some (AcnGenericTypes.PosInt)
    | Some (GP_TwosComplement ) ->  Some (AcnGenericTypes.TwosComplement)
    | Some (GP_Ascii          ) ->  Some (AcnGenericTypes.IntAscii)
    | Some (GP_BCD            ) ->  Some (AcnGenericTypes.BCD)
    | Some (GP_IEEE754_32     )
    | Some (GP_IEEE754_64     ) ->   raise(SemanticError(errLoc ,"The encoding property was expected to be one of 'pos-int','twos-complement','BCD' or 'ASCII' "))

let private getMappingFunctionProperty acnErrLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with MAPPING_FUNCTION (md,fn) -> Some (md,fn) | _ -> None) with
    | None  -> None
    | Some (md,fn)  ->
        let newMd = md |> Option.map(fun m -> {StringLoc.Value = ToC m.Value; Location=m.Location})
        let newFn = {StringLoc.Value = ToC fn.Value; Location=fn.Location}
        Some (AcnGenericTypes.MappingFunction (newMd,newFn))

let private getPostEncodingFunction (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with POST_ENCODING_FUNCTION (md,fn)-> Some (md,fn) | _ -> None) with
    | None  -> None
    | Some (md,fn)  -> Some (AcnGenericTypes.POST_ENCODING_FUNCTION (md,fn))

let private getPreDecodingFunction  (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with PRE_DECODING_FUNCTION (md,fn) -> Some (md,fn) | _ -> None) with
    | None  -> None
    | Some (md,fn)  -> Some (AcnGenericTypes.PRE_DECODING_FUNCTION (md,fn))


let private getRealEncodingProperty errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with ENCODING e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_Ascii          )
    | Some (GP_BCD            ) ->  raise(SemanticError(errLoc ,"Invalid encoding property value. Expecting 'IEEE754-1985-32', 'IEEE754-1985-64', 'pos-int' or 'twos-complement'"))
    | Some (GP_PosInt         ) ->  Some (AcnGenericTypes.Real_PosInt)
    | Some (GP_TwosComplement ) ->  Some (AcnGenericTypes.Real_TwosComplement)
    | Some (GP_IEEE754_32     ) ->  Some (AcnGenericTypes.IEEE754_32)
    | Some (GP_IEEE754_64     ) ->  Some (AcnGenericTypes.IEEE754_64)

let private getStringEncodingProperty errLoc (props:GenericAcnProperty list) =
    match tryGetProp props (fun x -> match x with ENCODING e -> Some e | _ -> None) with
    | None  -> None
    | Some (GP_PosInt         )
    | Some (GP_TwosComplement )
    | Some (GP_IEEE754_32     )
    | Some (GP_IEEE754_64     )
    | Some (GP_BCD            ) ->  raise(SemanticError(errLoc ,"The encoding property was expected to be 'ASCII' or empty"))
    | Some (GP_Ascii          ) -> Some (AcnGenericTypes.StrAscii)

let private substAcnArg (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>) (arg: AcnGenericTypes.RelativePath): AcnGenericTypes.RelativePath =
    match arg with
    | RelativePath [] -> arg
    | RelativePath (hd :: rest) ->
        acnParamSubst.TryFind hd.Value |>
        Option.map (fun subst -> match subst with RelativePath subst -> RelativePath (subst @ rest)) |>
        Option.defaultValue arg

let private substAcnArgs (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>) (acnArgs : AcnGenericTypes.RelativePath list): AcnGenericTypes.RelativePath list =
    acnArgs |> List.map (substAcnArg acnParamSubst)

let private addAcnSubst (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>)
                        (acnParams: AcnParameter list)
                        (acnArgs : AcnGenericTypes.RelativePath list): Map<string, AcnGenericTypes.RelativePath> =
    assert (acnParams.Length = acnArgs.Length)
    let add (curr: Map<string, AcnGenericTypes.RelativePath>) (p: AcnParameter, acnArg: AcnGenericTypes.RelativePath): Map<string, AcnGenericTypes.RelativePath> =
        let substed = substAcnArg curr acnArg
        curr |> Map.add p.name substed

    List.fold add acnParamSubst (List.zip acnParams acnArgs)

let checkIntHasEnoughSpace acnEncodingClass (hasMappingFunction:bool) acnErrLoc0 asn1Min asn1Max =
    let check_ (minEnc : BigInteger) (maxEnc:BigInteger) =
        match minEnc <= asn1Min && asn1Max <= maxEnc with
        | true                              -> ()
        | false  when not (asn1Max <= maxEnc)     ->
            let errMessage = sprintf "The applied ACN encoding does not allow values larger than %A to be encoded, while the corresponding ASN.1 type allows values up to %A" maxEnc asn1Max
            raise(SemanticError(acnErrLoc0, errMessage))
        | false                             ->
            let errMessage = sprintf "The applied ACN encoding does not allow values smaller than %A to be encoded, while the corresponding ASN.1 type allows values up to %A" minEnc asn1Min
            raise(SemanticError(acnErrLoc0, errMessage))

    match hasMappingFunction with
    // when there is a mapping function we are performing no size check (the encoder checks the mapped value, q/issues.md
    // Issue 475), except for a signed ASCII field of 0 characters, which holds no value (the RTL writes a sign and a digit
    // whatever the value; pw6, appended after the earlier checks)
    | true  ->
        match acnEncodingClass, AcnEncodingClasses.intEncodingValueRange acnEncodingClass with
        | Asn1AcnAst.ASCII_ConstSize _, AcnEncodingClasses.EncNoValue ->
            raise(SemanticError(acnErrLoc0, "The applied ACN encoding cannot encode any value: its size is too small"))
        // a two's complement of 0 bits: checkMappedEncodingHoldsValues (Issue 480)
        | _, (AcnEncodingClasses.EncRange _ | AcnEncodingClasses.EncNoFixedLimit | AcnEncodingClasses.EncNoValue) -> ()
    | false ->
        // The limits come from AcnEncodingClasses.intEncodingValueRange (shared with the present-when literal check,
        // Issue 357). EncNoValue (signed 0 bits / 0 ASCII characters, negative size): before, the limit formula threw
        // (unlocated ArgumentOutOfRangeException); the grammar stays rejected, now with a located error
        match AcnEncodingClasses.intEncodingValueRange acnEncodingClass with
        | AcnEncodingClasses.EncRange (minEnc, maxEnc)  -> check_ minEnc maxEnc
        | AcnEncodingClasses.EncNoFixedLimit            -> ()
        | AcnEncodingClasses.EncNoValue                 ->
            raise(SemanticError(acnErrLoc0, "The applied ACN encoding cannot encode any value: its size is too small"))

let private removeTypePrefix (typePrefix : String) (typeName : string)=
    match typePrefix.Length > 0 with
    | false -> typeName
    | true  ->
        match typeName.StartsWith(typePrefix) with
        | false -> typeName
        | true  -> (typeName.Substring(typePrefix.Length))

/// The name of an ACN field / parameter in the generated code (Python: getAcnDeterminantName): the type assignment and
/// the path joined with `_` (`-` mapped to `_`, `#` to `elm`); a parameter of a type assignment keeps its own name.
let getAcnDeterminantLongName (id : ReferenceToType) =
    match id with
    | ReferenceToType ((MD _)::(TA _)::(PRM prmName)::[]) -> ToC2 prmName
    | ReferenceToType _ ->
        let longName = id.AcnAbsPath.Tail |> Seq.StrJoin "_"
        ToC2(longName.Replace("#","elm"))

/// A name that a Python codec method declares for what is at `steps` below `root` (cycle py1): every step between two
/// underscores (instance_T, a, x -> instance_T_a__x_). A step is an ASN.1 name (`-` mapped to `_`) or `arr_elem`, so it neither
/// starts nor ends with `_` nor contains `__`: two different paths never give the same name, whatever hyphens the names have, and
/// a derived local (<name>_exist, <name>_arr, ...: it does not end with `_`) never has the name of a path.
let pythonLocalName (root: string) (steps: string list) = root + (steps |> List.map (fun s -> "_" + s + "_") |> String.concat "")

/// The path of an ACN field or parameter as a name, also for a parameter (the locals of its sources, MultiAcnUpdate)
let getAcnDeterminantPathName (id : ReferenceToType) =
    match ProgrammingLanguage.ActiveLanguages, id.AcnAbsPath.Tail |> List.map (fun s -> ToC2 (s.Replace("#","elm"))) with
    | [Python], tas :: steps    -> pythonLocalName tas steps
    | _                         -> getAcnDeterminantLongName id

let getAcnDeterminantName (id : ReferenceToType) =
    match id with
    | ReferenceToType path ->
        match ProgrammingLanguage.ActiveLanguages, List.tryLast path with
        | [Python], Some (PRM prmName) -> ToC2 prmName + "_"      // a parameter of the class method; no local of a template ends with `_`
        | _ -> getAcnDeterminantPathName id


/// Issue 184 (X.680 46.8, 48.5, G.4.2.3; X.691 9.3.18, B.2.3.2): in a serial application of constraints the extension
/// marker and the extension additions of every constraint but the last are discarded, and a later constraint sees only
/// the root of the earlier ones (MIN / MAX included). rootOf replaces every extensible constraint inside a constraint by
/// its root: at the top, inside set arithmetic (X.680 46.4: the root of N ^ E, N | E, ... is the arithmetic on the
/// roots) and inside a SIZE / FROM (47.5, 47.7.4). Each node keeps the source text of the node it replaces (the text of
/// a root is that of its inner constraint, without the parentheses and the marker: the generated comments and the ICD
/// print it).
let private rangeWithText (s:string) (c:RangeTypeConstraint<'v1,'v2>) : RangeTypeConstraint<'v1,'v2> =
    match c with
    | RangeUnionConstraint (_, a, b, v)         -> RangeUnionConstraint (s, a, b, v)
    | RangeIntersectionConstraint (_, a, b)     -> RangeIntersectionConstraint (s, a, b)
    | RangeAllExceptConstraint (_, a)           -> RangeAllExceptConstraint (s, a)
    | RangeExceptConstraint (_, a, b)           -> RangeExceptConstraint (s, a, b)
    | RangeRootConstraint (_, a)                -> RangeRootConstraint (s, a)
    | RangeRootConstraint2 (_, a, b)            -> RangeRootConstraint2 (s, a, b)
    | RangeSingleValueConstraint (_, v)         -> RangeSingleValueConstraint (s, v)
    | RangeConstraint (_, a, b, i1, i2)         -> RangeConstraint (s, a, b, i1, i2)
    | RangeConstraint_val_MAX (_, a, i)         -> RangeConstraint_val_MAX (s, a, i)
    | RangeConstraint_MIN_val (_, b, i)         -> RangeConstraint_MIN_val (s, b, i)
let rec private rangeRootOf (c:RangeTypeConstraint<'v1,'v2>) : RangeTypeConstraint<'v1,'v2> =
    match c with
    | RangeRootConstraint (s, a) | RangeRootConstraint2 (s, a, _)   -> rangeWithText s (rangeRootOf a)
    | RangeUnionConstraint (s, a, b, v)                             -> RangeUnionConstraint (s, rangeRootOf a, rangeRootOf b, v)
    | RangeIntersectionConstraint (s, a, b)                         -> RangeIntersectionConstraint (s, rangeRootOf a, rangeRootOf b)
    | RangeAllExceptConstraint (s, a)                               -> RangeAllExceptConstraint (s, rangeRootOf a)
    | RangeExceptConstraint (s, a, b)                               -> RangeExceptConstraint (s, rangeRootOf a, rangeRootOf b)
    | RangeSingleValueConstraint _ | RangeConstraint _
    | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _         -> c
let private sizeWithText (s:string) (c:SizableTypeConstraint<'v>) : SizableTypeConstraint<'v> =
    match c with
    | SizeUnionConstraint (_, a, b, v)          -> SizeUnionConstraint (s, a, b, v)
    | SizeIntersectionConstraint (_, a, b)      -> SizeIntersectionConstraint (s, a, b)
    | SizeAllExceptConstraint (_, a)            -> SizeAllExceptConstraint (s, a)
    | SizeExceptConstraint (_, a, b)            -> SizeExceptConstraint (s, a, b)
    | SizeRootConstraint (_, a)                 -> SizeRootConstraint (s, a)
    | SizeRootConstraint2 (_, a, b)             -> SizeRootConstraint2 (s, a, b)
    | SizeSingleValueConstraint (_, v)          -> SizeSingleValueConstraint (s, v)
    | SizeConstraint (_, r)                     -> SizeConstraint (s, r)
let rec private sizeRootOf (c:SizableTypeConstraint<'v>) : SizableTypeConstraint<'v> =
    match c with
    | SizeRootConstraint (s, a) | SizeRootConstraint2 (s, a, _) -> sizeWithText s (sizeRootOf a)
    | SizeUnionConstraint (s, a, b, v)                          -> SizeUnionConstraint (s, sizeRootOf a, sizeRootOf b, v)
    | SizeIntersectionConstraint (s, a, b)                      -> SizeIntersectionConstraint (s, sizeRootOf a, sizeRootOf b)
    | SizeAllExceptConstraint (s, a)                            -> SizeAllExceptConstraint (s, sizeRootOf a)
    | SizeExceptConstraint (s, a, b)                            -> SizeExceptConstraint (s, sizeRootOf a, sizeRootOf b)
    | SizeConstraint (s, r)                                     -> SizeConstraint (s, rangeRootOf r)
    | SizeSingleValueConstraint _                               -> c
let private strWithText (s:string) (c:IA5StringConstraint) : IA5StringConstraint =
    match c with
    | StrUnionConstraint (_, a, b, v)           -> StrUnionConstraint (s, a, b, v)
    | StrIntersectionConstraint (_, a, b)       -> StrIntersectionConstraint (s, a, b)
    | StrAllExceptConstraint (_, a)             -> StrAllExceptConstraint (s, a)
    | StrExceptConstraint (_, a, b)             -> StrExceptConstraint (s, a, b)
    | StrRootConstraint (_, a)                  -> StrRootConstraint (s, a)
    | StrRootConstraint2 (_, a, b)              -> StrRootConstraint2 (s, a, b)
    | StrSingleValueConstraint (_, v)           -> StrSingleValueConstraint (s, v)
    | StrSizeConstraint (_, r)                  -> StrSizeConstraint (s, r)
    | AlphabetConstraint (_, r)                 -> AlphabetConstraint (s, r)
let rec private strRootOf (c:IA5StringConstraint) : IA5StringConstraint =
    match c with
    | StrRootConstraint (s, a) | StrRootConstraint2 (s, a, _)   -> strWithText s (strRootOf a)
    | StrUnionConstraint (s, a, b, v)                           -> StrUnionConstraint (s, strRootOf a, strRootOf b, v)
    | StrIntersectionConstraint (s, a, b)                       -> StrIntersectionConstraint (s, strRootOf a, strRootOf b)
    | StrAllExceptConstraint (s, a)                             -> StrAllExceptConstraint (s, strRootOf a)
    | StrExceptConstraint (s, a, b)                             -> StrExceptConstraint (s, strRootOf a, strRootOf b)
    | StrSizeConstraint (s, r)                                  -> StrSizeConstraint (s, rangeRootOf r)
    | AlphabetConstraint (s, r)                                 -> AlphabetConstraint (s, rangeRootOf r)
    | StrSingleValueConstraint _                                -> c
/// SEQUENCE OF: kept for symmetry; it cannot take effect today (a SEQUENCE OF takes one inline constraint, and a chain
/// needs a base with an extensible SIZE, which is rejected by itself: checkExtensibleSize).
let private seqOfWithText (s:string) (c:SequenceOfConstraint) : SequenceOfConstraint =
    match c with
    | SeqOfSizeUnionConstraint (_, a, b, v)     -> SeqOfSizeUnionConstraint (s, a, b, v)
    | SeqOfSizeIntersectionConstraint (_, a, b) -> SeqOfSizeIntersectionConstraint (s, a, b)
    | SeqOfSizeAllExceptConstraint (_, a)       -> SeqOfSizeAllExceptConstraint (s, a)
    | SeqOfSizeExceptConstraint (_, a, b)       -> SeqOfSizeExceptConstraint (s, a, b)
    | SeqOfSizeRootConstraint (_, a)            -> SeqOfSizeRootConstraint (s, a)
    | SeqOfSizeRootConstraint2 (_, a, b)        -> SeqOfSizeRootConstraint2 (s, a, b)
    | SeqOfSizeSingleValueConstraint (_, v)     -> SeqOfSizeSingleValueConstraint (s, v)
    | SeqOfSizeConstraint (_, r)                -> SeqOfSizeConstraint (s, r)
    | SeqOfSeqWithComponentConstraint (_, a, l) -> SeqOfSeqWithComponentConstraint (s, a, l)
let rec private seqOfRootOf (c:SequenceOfConstraint) : SequenceOfConstraint =
    match c with
    | SeqOfSizeRootConstraint (s, a) | SeqOfSizeRootConstraint2 (s, a, _)   -> seqOfWithText s (seqOfRootOf a)
    | SeqOfSizeUnionConstraint (s, a, b, v)                                 -> SeqOfSizeUnionConstraint (s, seqOfRootOf a, seqOfRootOf b, v)
    | SeqOfSizeIntersectionConstraint (s, a, b)                             -> SeqOfSizeIntersectionConstraint (s, seqOfRootOf a, seqOfRootOf b)
    | SeqOfSizeAllExceptConstraint (s, a)                                   -> SeqOfSizeAllExceptConstraint (s, seqOfRootOf a)
    | SeqOfSizeExceptConstraint (s, a, b)                                   -> SeqOfSizeExceptConstraint (s, seqOfRootOf a, seqOfRootOf b)
    | SeqOfSizeConstraint (s, r)                                            -> SeqOfSizeConstraint (s, rangeRootOf r)
    | SeqOfSizeSingleValueConstraint _ | SeqOfSeqWithComponentConstraint _  -> c
/// Every constraint but the last of a serial application, replaced by its root.
let private serialRoots (rootOf: 'c -> 'c) (cons: 'c list) : 'c list =
    match List.rev cons with
    | []              -> []
    | last :: earlier -> (List.rev earlier |> List.map rootOf) @ [last]


/// Issue 184 (S1): an extension marker in the PER-visible SIZE of the last serial constraint (X.680 47.5: SIZE(x, ...);
/// a root (x, ...) whose root holds a SIZE; X.691 9.3.18 and 16.3 / 27.4 then need an extension bit before the length)
/// is not supported by the size templates; before, such a marker was ignored after an earlier SIZE (no extension bit,
/// the length of the earlier SIZE) or the type was rejected with "infinite size". A marker inside a FROM is legal and
/// stays (an extensible permitted alphabet is not PER-visible, X.691 9.3.10).
let rec private rangeIsExtensible (c:RangeTypeConstraint<'v1,'v2>) =
    match c with
    | RangeRootConstraint _ | RangeRootConstraint2 _                    -> true
    | RangeUnionConstraint (_, a, b, _) | RangeIntersectionConstraint (_, a, b)
    | RangeExceptConstraint (_, a, b)                                   -> rangeIsExtensible a || rangeIsExtensible b
    | RangeAllExceptConstraint (_, a)                                   -> rangeIsExtensible a
    | RangeSingleValueConstraint _ | RangeConstraint _
    | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _             -> false
let rec private sizeHasExtensibleSize (inRoot:bool) (c:SizableTypeConstraint<'v>) =
    match c with
    | SizeRootConstraint (_, a) | SizeRootConstraint2 (_, a, _)         -> sizeHasExtensibleSize true a
    | SizeUnionConstraint (_, a, b, _) | SizeIntersectionConstraint (_, a, b)
    | SizeExceptConstraint (_, a, b)                                    -> sizeHasExtensibleSize inRoot a || sizeHasExtensibleSize inRoot b
    | SizeAllExceptConstraint (_, a)                                    -> sizeHasExtensibleSize inRoot a
    | SizeConstraint (_, r)                                             -> inRoot || rangeIsExtensible r
    | SizeSingleValueConstraint _                                       -> false
let rec private strHasExtensibleSize (inRoot:bool) (c:IA5StringConstraint) =
    match c with
    | StrRootConstraint (_, a) | StrRootConstraint2 (_, a, _)           -> strHasExtensibleSize true a
    | StrUnionConstraint (_, a, b, _) | StrIntersectionConstraint (_, a, b)
    | StrExceptConstraint (_, a, b)                                     -> strHasExtensibleSize inRoot a || strHasExtensibleSize inRoot b
    | StrAllExceptConstraint (_, a)                                     -> strHasExtensibleSize inRoot a
    | StrSizeConstraint (_, r)                                          -> inRoot || rangeIsExtensible r
    | AlphabetConstraint _ | StrSingleValueConstraint _                 -> false
let rec private seqOfHasExtensibleSize (inRoot:bool) (c:SequenceOfConstraint) =
    match c with
    | SeqOfSizeRootConstraint (_, a) | SeqOfSizeRootConstraint2 (_, a, _)   -> seqOfHasExtensibleSize true a
    | SeqOfSizeUnionConstraint (_, a, b, _) | SeqOfSizeIntersectionConstraint (_, a, b)
    | SeqOfSizeExceptConstraint (_, a, b)                                   -> seqOfHasExtensibleSize inRoot a || seqOfHasExtensibleSize inRoot b
    | SeqOfSizeAllExceptConstraint (_, a)                                   -> seqOfHasExtensibleSize inRoot a
    | SeqOfSizeConstraint (_, r)                                            -> inRoot || rangeIsExtensible r
    | SeqOfSizeSingleValueConstraint _ | SeqOfSeqWithComponentConstraint _  -> false
let rec private rangeAdditions (c:RangeTypeConstraint<'v1,'v2>) =
    match c with
    | RangeRootConstraint2 _                                                -> true
    | RangeRootConstraint (_, a) | RangeAllExceptConstraint (_, a)          -> rangeAdditions a
    | RangeUnionConstraint (_, a, b, _) | RangeIntersectionConstraint (_, a, b)
    | RangeExceptConstraint (_, a, b)                                       -> rangeAdditions a || rangeAdditions b
    | RangeSingleValueConstraint _ | RangeConstraint _
    | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _                 -> false
/// Strings: the constraints of a type (own) followed by those of the reference sites that apply it (site), serially.
/// Exception (Issue 184): when the last own constraint has extension additions in a permitted alphabet
/// (S0 ::= IA5String (SIZE(1..4)) (FROM("AB"), ..., FROM("CD")); S ::= S0 (SIZE(1..2))) it is kept as it is: a use of the
/// type keeps the encoding (the full alphabet) and the validity (the additions) of the releases before; a known deviation from
/// X.680. The additions of a link of the chain (S0 ::= Str (FROM("AB"), ..., FROM("CD"))) are discarded, and the site
/// checks the root alphabet (DastValidate2.discardedAdditionsRootOf).
let private strSerialRoots (own: IA5StringConstraint list) (site: IA5StringConstraint list) : IA5StringConstraint list =
    let rec hasAlphabet (c:IA5StringConstraint) =
        match c with
        | AlphabetConstraint _                                                  -> true
        | StrRootConstraint (_, a) | StrAllExceptConstraint (_, a)              -> hasAlphabet a
        | StrRootConstraint2 (_, a, b) | StrUnionConstraint (_, a, b, _)
        | StrIntersectionConstraint (_, a, b) | StrExceptConstraint (_, a, b)   -> hasAlphabet a || hasAlphabet b
        | StrSizeConstraint _ | StrSingleValueConstraint _                      -> false
    let rec additions (c:IA5StringConstraint) =
        match c with
        | StrRootConstraint2 _                                                  -> true
        | StrRootConstraint (_, a) | StrAllExceptConstraint (_, a)              -> additions a
        | StrUnionConstraint (_, a, b, _) | StrIntersectionConstraint (_, a, b)
        | StrExceptConstraint (_, a, b)                                         -> additions a || additions b
        | StrSizeConstraint (_, r)                                              -> rangeAdditions r
        | AlphabetConstraint (_, r)                                             -> rangeAdditions r
        | StrSingleValueConstraint _                                            -> false
    match List.rev own, site with
    | ownLast :: ownEarlier, _ :: _ when additions ownLast && hasAlphabet (strRootOf ownLast) && not (strHasExtensibleSize false ownLast) ->
        (List.rev ownEarlier |> List.map strRootOf) @ [ownLast] @ serialRoots strRootOf site
    | _ -> serialRoots strRootOf (own @ site)

/// cons: after serialRoots, so only the last constraint can still be extensible.
let private checkExtensibleSize (hasExtensibleSize: bool -> 'c -> bool) (loc:SrcLoc) (cons: 'c list) : 'c list =
    match cons |> List.exists (hasExtensibleSize false) with
    | true  -> raise(SemanticError(loc, "Extensible SIZE constraints are not supported"))
    | false -> cons

let private mergeInteger (asn1:Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (loc:SrcLoc)  (typeAssignmentInfo : AssignmentInfo option) (acnErrLoc: SrcLoc option) (props:GenericAcnProperty list) cons withcons thisTypeCons (tdarg:GetTypeDefinition_arg) (us:Asn1AcnMergeState) =
    let declare_IntegerNoRTL       (l:ProgrammingLanguage)     = (asn1.args.getBasicLang l).declare_IntegerNoRTL
    let declare_PosIntegerNoRTL    (l:ProgrammingLanguage)     = (asn1.args.getBasicLang l).declare_PosIntegerNoRTL

    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let rootCons = cons |> List.filter(fun c -> match c with RangeRootConstraint _  | RangeRootConstraint2 _ -> true | _ -> false)
    let uperRange    = uPER.getIntTypeConstraintUperRange cons  loc
    let thisTypeUperRange = uPER.getIntTypeConstraintUperRange thisTypeCons loc
    let intClass = getIntEncodingClassByUperRange asn1.args thisTypeUperRange
    uPER.getIntTypeConstraintUperRange (cons@withcons)  loc |> ignore
    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    ->
            {
                IntegerAcnProperties.encodingProp    = getIntEncodingProperty acnErrLoc props
                sizeProp                             = getIntSizeProperty acnErrLoc props
                endiannessProp                       = getEndiannessProperty props
                mappingFunction                      = getMappingFunctionProperty acnErrLoc props
            }
        | None  -> {IntegerAcnProperties.encodingProp = None; sizeProp = None; endiannessProp = None; mappingFunction = None }
    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getIntUperSizeInBits asn1.args.integerSizeInBytes cons uperRange loc

    let isUnsigned = intClass.IsPositive
        (*
        match uperRange with
        | Concrete  (a,b) when a >= 0I && rootCons.IsEmpty-> true      //[a, b]
        | Concrete  _                  -> false
        | NegInf    _                  -> false    //(-inf, b]
        | PosInf   a when a >= 0I  && rootCons.IsEmpty    -> true     //[a, +inf)
        | PosInf  _                    -> false    //[a, +inf)
        | Full    _                    -> false    // (-inf, +inf)
        *)

    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetIntEncodingClass asn1.args.integerSizeInBytes alignment acnErrLoc0 acnProperties uperMinSizeInBits uperMaxSizeInBits isUnsigned

    let asn1Min, asn1Max =
        match uperRange with
        | Concrete  (a,b)                   -> (a,b)
        | NegInf    b                       -> (asn1.args.SIntMin, b)    //(-inf, b]
        | PosInf   a                        -> (a, asn1.args.IntMax isUnsigned)     //[a, +inf)
        | Full                              -> (asn1.args.SIntMin, asn1.args.SIntMax)


    let rtlFnc =
        match uperRange with
        | Full                        -> Some declare_IntegerNoRTL
        | PosInf (a)  when a=0I       -> Some declare_PosIntegerNoRTL
        | _                           ->
            match typeAssignmentInfo with
            | Some (ValueAssignmentInfo _)  ->
                //this is a case where a new type should have been defined. However, the type is under a value assignment e.g. max-Instr INTEGER (12 .. 504) ::= 12
                //and currently, we do not declare a new type
                match asn1Min >= 0I with
                | true                       -> Some declare_PosIntegerNoRTL
                | false                      -> Some declare_IntegerNoRTL
            | _                             -> None

    checkIntHasEnoughSpace acnEncodingClass acnProperties.mappingFunction.IsSome acnErrLoc0 asn1Min asn1Max
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = rtlFnc} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createInteger_u lm (ReferenceToType tdarg.curPath) typeDef intClass uperRange)) |> Map.ofList
    {Integer.acnProperties = acnProperties; cons = cons; withcons = withcons; uperRange = uperRange;uperMinSizeInBits=uperMinSizeInBits;
        uperMaxSizeInBits=uperMaxSizeInBits; acnEncodingClass = acnEncodingClass; intClass=intClass;  acnMinSizeInBits=acnMinSizeInBits;
        acnMaxSizeInBits = acnMaxSizeInBits; isUnsigned= isUnsigned; typeDef=typeDef; defaultInitVal="0"; definitionOrRef=definitionOrRef}, us1

/// Issue 258: a subtype has the C / Ada type of the INTEGER at the end of its chain. A bound that a signed type does not
/// hold (`MyInt (0..18446744073709551615)`, `MyInt ::= INTEGER`) generated a C decoder that rejected every value and Ada
/// code that did not compile.
/// The encoders write the extension root with its own bounds. Without an encoding -slim may choose a wider type: no error.
let private checkBoundsOfSignedInteger (args:CommandLineSettings) (loc:SrcLoc) (o:Integer) =
    match uPER.getIntTypeConstraintRootRange o.cons loc with
    | Concrete (_, v) | PosInf v when not o.isUnsigned && v > args.SIntMax && not args.encodings.IsEmpty ->
        raise(SemanticError(loc, sprintf "%A cannot be a bound of this INTEGER: its base type allows negative values, so it is stored as a signed %A-byte integer (maximum %A)" v args.integerSizeInBytes args.SIntMax))
    | Concrete _ | PosInf _
    | NegInf _ | Full -> ()     // (MIN..v): an unconstrained whole number, right in C with any v

/// The class of the typedef of a REAL type assignment (Issue 99): a type assignment that references another type has
/// the referenced typedef (`typedef MyR0 MyR;`), so its class is the referenced one's; a REAL type assignment has a
/// typedef of the class of its own ACN encoding (-slim: IEEE754-1985-32 -> 32-bit, IEEE754-1985-64 -> 64-bit).
let rec private realTasStorageClass (asn1: Asn1Ast.AstRoot) (acn: AcnAst) (modName: string) (tasName: string) : RealClass option =
    let tas =
        asn1.Modules |> Seq.tryFind (fun m -> m.Name.Value = modName) |>
        Option.bind (fun m -> m.TypeAssignments |> Seq.tryFind (fun t -> t.Name.Value = tasName))
    match tas with
    | None     -> None
    | Some tas ->
        match tas.Type.Kind with
        | Asn1Ast.ReferenceType rf -> realTasStorageClass asn1 acn rf.modName.Value rf.tasName.Value
        | Asn1Ast.Real             ->
            let props = tas.Type.acnInfo |> Option.map (fun spec -> spec.acnProperties) |> Option.defaultValue []
            match asn1.args.slim, tryGetProp props (fun x -> match x with ENCODING e -> Some e | _ -> None) with
            | true, Some GP_IEEE754_32  -> Some ASN1SCC_FP32
            | true, Some GP_IEEE754_64  -> Some ASN1SCC_FP64
            | _                         -> Some ASN1SCC_REAL
        | _                        -> None

let private mergeReal (asn1: Asn1Ast.AstRoot) (acn: AcnAst) (lms:(ProgrammingLanguage*LanguageMacros) list) (loc: SrcLoc) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) cons withcons (tdarg: GetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let getRtlTypeName  (l:ProgrammingLanguage) = (asn1.args.getBasicLang l).getRealRtlTypeName
    //check for invalid properties
    props |>
    Seq.iter(fun pr ->
        match pr with
        | MAPPING_FUNCTION _   -> raise(SemanticError(acnErrLoc0, "Acn property 'mapping-function' cannot be applied to REAL types"))
        | _         -> ())

    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    ->
            {
                RealAcnProperties.encodingProp    = getRealEncodingProperty acnErrLoc props
                endiannessProp                    = getEndiannessProperty props
                sizeProp                          = getIntSizeProperty acnErrLoc props
            }
        | None  -> {RealAcnProperties.encodingProp = None; endiannessProp = None; sizeProp = None }
    let uperRange    = uPER.getRealTypeConstraintUperRange cons loc
    // length, header, 3 octets of exponent, and a mantissa as long as the longer of INTEGER and REAL (-wordSize, -fpWordSize)
    let uperMaxSizeInBits=(5I + max asn1.args.integerSizeInBytes asn1.args.floatingPointSizeInBytes)*8I
    let uperMinSizeInBits=8I
    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetRealEncodingClass asn1.args.integerSizeInBytes alignment acnErrLoc0 acnProperties uperMinSizeInBits uperMaxSizeInBits
    match acnEncodingClass with
    | Real_IEEE754_64_big_endian        when asn1.args.floatingPointSizeInBytes = 4I -> raise(SemanticError(acnErrLoc0, "Acn property 'IEEE754-1985-64' cannot be applied when -fpWordSize  4"))
    | Real_IEEE754_64_little_endian     when asn1.args.floatingPointSizeInBytes = 4I -> raise(SemanticError(acnErrLoc0, "Acn property 'IEEE754-1985-64' cannot be applied when -fpWordSize  4"))
    | Real_ScaledInt _ ->
        //the scaled-integer encoding maps the REAL range [a,b] linearly onto the integer range,
        //so a closed, non-degenerate range constraint is mandatory
        (match uperRange with
         | Concrete (a, b) when a < b -> ()
         | Concrete _                 -> raise(SemanticError(acnErrLoc0, "REAL types encoded as 'pos-int' or 'twos-complement' must have a range constraint (a..b) with a < b"))
         | NegInf _ | PosInf _ | Full -> raise(SemanticError(acnErrLoc0, "REAL types encoded as 'pos-int' or 'twos-complement' must have a closed range constraint (a..b)")))
        (match lms |> List.exists(fun (l,_) -> l = Scala) with
         | true  -> raise(SemanticError(acnErrLoc0, "The 'pos-int' and 'twos-complement' encodings of REAL types are not supported for Scala"))
         | false -> ())
    | Real_uPER | Real_IEEE754_32_big_endian | Real_IEEE754_32_little_endian
    | Real_IEEE754_64_big_endian | Real_IEEE754_64_little_endian                     -> ()
    // With -slim an IEEE 754 32-bit encoding is decoded into a 32-bit float (the _fp32 RTL twins): a component needs a
    // typedef of its own (Declare_Real32, as a type assignment gets in createReal_u), not the RTL REAL type (Issue 99).
    let rtlFnc =
        match Asn1AcnAstUtilFunctions.getRealEncodingClass asn1.args.slim acnEncodingClass with
        | ASN1SCC_FP32                -> None
        | ASN1SCC_REAL | ASN1SCC_FP64 -> Some getRtlTypeName
    let ownClass = Asn1AcnAstUtilFunctions.getRealEncodingClass asn1.args.slim acnEncodingClass
    let storageClass =
        match getTypedefKind {tdarg with rtlFnc = rtlFnc} with
        | FEI_NewTypeDefinition
        | FEI_Reference2RTL                 -> ownClass
        | FEI_NewSubTypeDefinition refId
        | FEI_Reference2OtherType refId     ->
            match refId.tasInfo with
            | Some ti   -> realTasStorageClass asn1 acn ti.modName ti.tasName |> Option.defaultValue ownClass
            | None      -> ownClass
    // With -slim, a REAL type encoded as IEEE754-1985-32 is stored in 32 bits; a reference site (or a type assignment
    // that references it) cannot change its encoding: there is no RTL decoder of a 64-bit IEEE 754 encoding into 32 bits
    // (no _fp32 twin), and the Ada scaled-integer templates convert from / to Asn1Real only.
    match storageClass, acnEncodingClass with
    | ASN1SCC_FP32, (Real_IEEE754_64_big_endian | Real_IEEE754_64_little_endian | Real_ScaledInt _) ->
        raise(SemanticError(acnErrLoc0, "With -slim, a REAL type encoded as IEEE754-1985-32 is stored in 32 bits and its encoding cannot be changed here"))
    | ASN1SCC_FP32, (Real_uPER | Real_IEEE754_32_big_endian | Real_IEEE754_32_little_endian)
    | (ASN1SCC_REAL | ASN1SCC_FP64), _ -> ()
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = rtlFnc} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createReal_u asn1.args lm (ReferenceToType tdarg.curPath) typeDef acnEncodingClass )) |> Map.ofList

    {Real.acnProperties = acnProperties; cons = cons; withcons = withcons; uperRange=uperRange; uperMaxSizeInBits=uperMaxSizeInBits;
        uperMinSizeInBits=uperMinSizeInBits; acnEncodingClass = acnEncodingClass; storageClass = storageClass; acnMinSizeInBits=acnMinSizeInBits;
        acnMaxSizeInBits = acnMaxSizeInBits; typeDef=typeDef; definitionOrRef=definitionOrRef; defaultInitVal="0"}, us1


let private mergeObjectIdentifier (asn1: Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (relativeId: bool) (loc: SrcLoc) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) cons withcons (tdarg: GetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let getRtlTypeName  (l:ProgrammingLanguage) = (asn1.args.getBasicLang l).getObjectIdentifierRtlTypeName relativeId

    //check for invalid properties
    props |> Seq.iter(fun pr -> raise(SemanticError(acnErrLoc0, "Acn property cannot be applied to OBJECT IDENTIFIER types")))

    let acnProperties =  {ObjectIdTypeAcnProperties.sizeProperties = None; itemProperties = None }

    let lengthSize = 16I //+++ SOS, must be valiader
    let compUperMinSizeInBits, compUperMaxSizeInBits = 8I, 16I*8I//uPER.getRequiredBitsForIntUperEncoding asn1.args.integerSizeInBytes Full
    let uperMaxSizeInBits= compUperMaxSizeInBits*asn1.args.objectIdentifierMaxLength + lengthSize
    let uperMinSizeInBits= lengthSize
    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnMinSizeInBits, acnMaxSizeInBits= uperMinSizeInBits, uperMaxSizeInBits
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = Some getRtlTypeName} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createObjectIdentifier_u lm (ReferenceToType tdarg.curPath) typeDef)) |> Map.ofList
    {ObjectIdentifier.acnProperties = acnProperties; cons = cons; withcons = withcons; relativeObjectId=relativeId; uperMaxSizeInBits=uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; typeDef=typeDef; definitionOrRef=definitionOrRef}, us1

let private mergeTimeType (asn1: Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (timeClass: TimeTypeClass) (loc: SrcLoc) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) cons withcons (tdarg: GetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let getRtlTypeName  (l:ProgrammingLanguage) = (asn1.args.getBasicLang l).getTimeRtlTypeName timeClass

    //check for invalid properties
    props |> Seq.iter(fun pr -> raise(SemanticError(acnErrLoc0, "Acn property cannot be applied to TIME types")))


    let uperMaxSizeInBits= 1I
    let uperMinSizeInBits= 400I  //+++
    let acnMinSizeInBits, acnMaxSizeInBits= uperMinSizeInBits, uperMaxSizeInBits
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = Some getRtlTypeName} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createTimeType_u lm (ReferenceToType tdarg.curPath) typeDef timeClass)) |> Map.ofList
    {TimeType.timeClass = timeClass; uperMaxSizeInBits=uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; typeDef=typeDef; cons = cons; withcons = withcons; definitionOrRef=definitionOrRef }, us1

type EnmStrGetTypeDefinition_arg =
    | EnmStrGetTypeDefinition_arg of GetTypeDefinition_arg
    | AcnPrmGetTypeDefinition of ((ScopeNode list)* string*string)

let isCharacterAllowedByAlphabetConstrains (cons:IA5StringConstraint list) (b:byte) =
    let ch = System.Convert.ToChar b
    let isCharacterAllowedByAlphabetConstrain (c:IA5StringConstraint)  =
        let con_or      _ e1 e2 _ s =  e1 || e2, s
        let con_and     _ e1 e2 s =  e1 && e2, s
        let con_not     _ e  s =  not e, s
        let con_except  _ e1 e2 s =  e1 && (not e2), s
        let con_root    _ e s = e,s
        let con_root2   _ e1 e2  s =  e1 || e2, s

        let foldRangeCharCon  (c:CharTypeConstraint)   =
            Asn1Fold.foldRangeTypeConstraint
                con_or con_and con_not con_except con_root con_root2
                (fun _ (v:string)  s  -> v.Contains ch ,s)
                (fun _ v1 v2  minIsIn maxIsIn s   ->
                    let ret =
                        match minIsIn, maxIsIn with
                        | true, true    -> v1 <= ch && ch <= v2
                        | true, false   -> v1 <= ch && ch < v2
                        | false, true   -> v1 < ch && ch <= v2
                        | false, false  -> v1 < ch && ch < v2
                    ret, s)
                (fun _ v1 minIsIn s   -> (if minIsIn then (v1 <= ch) else (v1 < ch)), s)
                (fun _ v2 maxIsIn s   -> (if maxIsIn then (ch<=v2) else (ch<v2)), s)
                c
                0 |> fst

        Asn1Fold.foldStringTypeConstraint2
            con_or con_and con_not con_except con_root con_root2
            (fun _ _  s           -> true ,s)
            (fun _ _ s            -> true, s)
            (fun _ alphcon s      -> foldRangeCharCon alphcon,s)
            c
            0 |> fst
    cons |> Seq.forall isCharacterAllowedByAlphabetConstrain

let private mergeStringType (asn1: Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (t: Asn1Ast.Asn1Type option) (loc: SrcLoc) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) cons withcons defaultCharSet isNumeric (tdarg: EnmStrGetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let sizeUperRange = uPER.getStringSizeUperRange uPER.PerVisible cons loc
    let sizeUperAcnRange = uPER.getStringSizeUperRange uPER.Values (cons@withcons) loc
    let uperCharSet = uPER.getSrtingAlphaUperRange cons defaultCharSet loc
    let uminSize, umaxSize = uPER.getSizeMinAndMaxValue loc sizeUperRange
    let aminSize, amaxSize = uPER.getSizeMinAndMaxValue loc sizeUperAcnRange
    let minSize = {SIZE.uper = uminSize; acn = aminSize }
    let maxSize = {SIZE.uper = umaxSize; acn = amaxSize }
    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    ->
            {
                StringAcnProperties.encodingProp    = getStringEncodingProperty acnErrLoc props
                sizeProp                            = getStringSizeProperty minSize.acn maxSize.acn acnErrLoc props
            }
        | None  -> {StringAcnProperties.encodingProp = None; sizeProp = None }

    let charSize =  GetNumberOfBitsForNonNegativeInteger (BigInteger (uperCharSet.Length-1))
    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getSizeableTypeSize minSize.uper maxSize.uper charSize
    // the sizes of the default ACN class (Acn_Enc_String_uPER), which encodes with the uPER body: the uPER length field
    // and the narrowed characters of a WITH COMPONENT(S) site (Issue 168; before, a length field of the narrowed range,
    // narrower than the one the encoder writes: REQUIRED_BITS too small)
    let acnUperMinSizeInBits, acnUperMaxSizeInBits = uPER.getNarrowedSizeableTypeSize minSize.uper maxSize.uper minSize.acn maxSize.acn charSize
    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)

    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetStringEncodingClass alignment loc acnProperties acnUperMinSizeInBits acnUperMaxSizeInBits minSize.acn maxSize.acn uperCharSet

    match acnEncodingClass with
    | Acn_Enc_String_uPER                                _                -> ()
    | Acn_Enc_String_uPER_Ascii                          _                -> ()
    | Acn_Enc_String_Ascii_Null_Terminated                (_, nullChars)     ->
        let errMsg = "The termination-pattern defines a character which belongs to the allowed values of the ASN.1 type. Use another value in the termination-pattern or apply different constraints in the ASN.1 type."
        match nullChars |> Seq.filter(fun c -> c <> 0uy) |> Seq.tryFind (isCharacterAllowedByAlphabetConstrains cons) with
        | Some _ -> raise(SemanticError(acnErrLoc0, errMsg))
        | None   -> ()
    | Acn_Enc_String_Ascii_External_Field_Determinant       (_,relativePath) -> ()
    | Acn_Enc_String_CharIndex_External_Field_Determinant   (_,relativePath) -> ()
    | Acn_Enc_String_Ascii_Deduced                           _                -> ()

    let typeDef, us1 =
        match tdarg with
        | EnmStrGetTypeDefinition_arg tdarg   -> getStringTypeDefinition tdarg us
        | AcnPrmGetTypeDefinition (curPath, md, ts)   ->
            let lanDefs, us1 =
                ProgrammingLanguage.ActiveLanguages |> foldMap (fun us l ->
                    let ib = asn1.args.getBasicLang l
                    let itm, ns = registerStringTypeDefinition us (l,ib) (ReferenceToType curPath) (FEI_Reference2OtherType (ReferenceToType [MD md; TA ts]))
                    (l,itm), ns) us
            lanDefs |> Map.ofList, us1
    let id =
        match tdarg with
        | EnmStrGetTypeDefinition_arg tdarg   -> ReferenceToType tdarg.curPath
        | AcnPrmGetTypeDefinition (curPath, md, ts)   -> ReferenceToType curPath
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createString_u lm id typeDef uperCharSet minSize maxSize)) |> Map.ofList

    {StringType.acnProperties = acnProperties; cons = cons; withcons = withcons; minSize=minSize; maxSize =maxSize;
        uperMaxSizeInBits = uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; uperCharSet=uperCharSet;
        acnEncodingClass = acnEncodingClass;  acnMinSizeInBits=acnMinSizeInBits;
        acnMaxSizeInBits = acnMaxSizeInBits;isNumeric=isNumeric; typeDef=typeDef; definitionOrRef=definitionOrRef}, us1

let private mergeOctetStringType (asn1: Asn1Ast.AstRoot)
                                 (lms:(ProgrammingLanguage*LanguageMacros) list)                         
                                 (loc: SrcLoc)
                                 (acnErrLoc: SrcLoc option)
                                 (props: GenericAcnProperty list)
                                 cons
                                 withcons
                                 (tdarg: GetTypeDefinition_arg)
                                 (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>)
                                 (us: Asn1AcnMergeState) =
    let sizeUperRange = uPER.getOctetStringUperRange uPER.PerVisible cons loc
    let sizeUperAcnRange = uPER.getOctetStringUperRange uPER.Values (cons@withcons) loc

    let uminSize, umaxSize = uPER.getSizeMinAndMaxValue loc sizeUperRange
    let aminSize, amaxSize = uPER.getSizeMinAndMaxValue loc sizeUperAcnRange
    let minSize = {SIZE.uper = uminSize; acn = aminSize }
    let maxSize = {SIZE.uper = umaxSize; acn = amaxSize }
    let hasNCount = minSize.uper <> maxSize.uper

    //let minSize, maxSize = uPER.getSizeMinAndMaxValue loc sizeUperRange
    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getSizeableTypeSize minSize.uper maxSize.uper 8I
    let acnUperMinSizeInBits, acnUperMaxSizeInBits = uPER.getSizeableTypeSize minSize.acn maxSize.acn 8I
    //let fixAsn1Size = match minSize = maxSize with true -> Some minSize | false -> None

    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    -> {SizeableAcnProperties.sizeProp = getSizeableSizeProperty minSize.acn maxSize.acn acnErrLoc props}
        | None              -> {SizeableAcnProperties.sizeProp = None}
    let sizeDetArg = acnProperties.sizeProp |> Option.bind (fun p ->
        match p with
        | SzExternalField f -> Some f
        | SzNullTerminated _ -> None
        | SzDeduced          -> None
    )
    let acnArgsSubsted = substAcnArgs acnParamSubst (sizeDetArg |> Option.toList)

    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetOctetStringEncodingClass alignment loc acnProperties acnUperMinSizeInBits acnUperMaxSizeInBits minSize.acn maxSize.acn hasNCount

    let typeDef, us1 = getSizeableTypeDefinition tdarg us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createOctetString_u lm (ReferenceToType tdarg.curPath) typeDef minSize maxSize)) |> Map.ofList
    {OctetString.acnProperties = acnProperties; cons = cons; withcons = withcons; minSize=minSize; maxSize =maxSize; uperMaxSizeInBits = uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; acnEncodingClass = acnEncodingClass;  acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; acnArgs = acnArgsSubsted; typeDef=typeDef; definitionOrRef=definitionOrRef}, us1

let private mergeBitStringType (asn1:Asn1Ast.AstRoot)
                               (lms:(ProgrammingLanguage*LanguageMacros) list)
                               (namedBitList: NamedBit0 list)
                               (loc:SrcLoc)
                               (acnErrLoc: SrcLoc option)
                               (props:GenericAcnProperty list)
                               cons
                               withcons
                               (tdarg:GetTypeDefinition_arg)
                               (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>)
                               (us:Asn1AcnMergeState) =
    let newNamedBitList =
        namedBitList |> List.map(fun nb ->
            let resolvedValue =
                match nb._value with
                | IDV_IntegerValue       intVal     -> intVal.Value
                | IDV_DefinedValue   (mdVal, refVal) -> Asn1Ast.GetValueAsInt (Asn1Ast.GetBaseValue mdVal refVal asn1) asn1
            {NamedBit1.Name = nb.Name;  _value = nb._value; resolvedValue = resolvedValue; Comments = nb.Comments})

    let sizeUperRange = uPER.getBitStringUperRange uPER.PerVisible cons loc
    let sizeUperAcnRange = uPER.getBitStringUperRange uPER.Values (cons@withcons) loc
    //let minSize, maxSize = uPER.getSizeMinAndMaxValue loc sizeUperRange

    let uminSize, umaxSize = uPER.getSizeMinAndMaxValue loc sizeUperRange
    let aminSize, amaxSize = uPER.getSizeMinAndMaxValue loc sizeUperAcnRange
    let minSize = {SIZE.uper = uminSize; acn = aminSize }
    let maxSize = {SIZE.uper = umaxSize; acn = amaxSize }
    let hasNCount = minSize.uper <> maxSize.uper
    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getSizeableTypeSize minSize.uper maxSize.uper 1I
    // (Issue 92 / 168: this pair used to rebind uperMaxSizeInBits, so the uPER maximum of a BIT STRING narrowed at a
    // WITH COMPONENT(S) site counted the narrowed bits while its uPER encoder writes the PER-visible length field)
    let acnUperMinSizeInBits, acnUperMaxSizeInBits = uPER.getSizeableTypeSize minSize.acn maxSize.acn 1I
    //let fixAsn1Size = match minSize = maxSize with true -> Some minSize | false -> None

    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    -> { SizeableAcnProperties.sizeProp  = getSizeableSizeProperty minSize.acn maxSize.acn acnErrLoc props}
        | None              -> {SizeableAcnProperties.sizeProp = None }
    let sizeDetArg = acnProperties.sizeProp |> Option.bind (fun p ->
        match p with
        | SzExternalField f -> Some f
        | SzNullTerminated _ -> None
        | SzDeduced          -> None
    )
    let acnArgsSubsted = substAcnArgs acnParamSubst (sizeDetArg |> Option.toList)

    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetBitStringEncodingClass alignment loc acnProperties acnUperMinSizeInBits acnUperMaxSizeInBits minSize.acn maxSize.acn hasNCount

    let typeDef, us1 = getSizeableTypeDefinition tdarg us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createBitString_u lm (ReferenceToType tdarg.curPath) typeDef minSize maxSize newNamedBitList)) |> Map.ofList
    {BitString.acnProperties = acnProperties; cons = cons; withcons = withcons; minSize=minSize; maxSize =maxSize;
        uperMaxSizeInBits = uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; acnEncodingClass = acnEncodingClass;
        acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; acnArgs = acnArgsSubsted; typeDef=typeDef; namedBitList = newNamedBitList; definitionOrRef=definitionOrRef}, us1

let private mergeNullType (args: CommandLineSettings) (lms:(ProgrammingLanguage*LanguageMacros) list) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) (tdarg: GetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let getRtlTypeName  (l:ProgrammingLanguage) = (args.getBasicLang l).getNullRtlTypeName

    //check for invalid properties
    let checkInvalidProperties (acnErrLoc: SrcLoc) (props: GenericAcnProperty list) =
        props |> Seq.iter(fun pr ->
            match pr with
            | SIZE  _   -> raise(SemanticError(acnErrLoc, "Acn property 'size' cannot be applied to NULL types"))
            | ENCODING          _      -> raise(SemanticError(acnErrLoc, "Acn property 'encoding' cannot be applied to NULL types"))
            | ALIGNTONEXT       _      -> ()
            | ENCODE_VALUES            -> raise(SemanticError(acnErrLoc, "Acn property 'encode-values' cannot be applied to NULL types"))
            | SAVE_POSITION            -> ()
            | PRESENT_WHEN      _      -> ()
            | PRESENT_WHEN_EXP  _      -> ()
            | TRUE_VALUE        _      -> raise(SemanticError(acnErrLoc, "Acn property 'true-value' cannot be applied to NULL types"))
            | FALSE_VALUE       _      -> raise(SemanticError(acnErrLoc, "Acn property 'false-value' cannot be applied to NULL types"))
            | PATTERN           _      -> ()  
            | CHOICE_DETERMINANT _     -> raise(SemanticError(acnErrLoc, "Acn property 'choice-determinant' cannot be applied to NULL types"))
            | ENDIANNESS        _      -> raise(SemanticError(acnErrLoc, "Acn property 'endianness' cannot be applied to NULL types"))
            | ENUM_SET_VALUE    _      -> raise(SemanticError(acnErrLoc, "Acn property 'enum-set-value' cannot be applied to NULL types"))
            | TERMINATION_PATTERN _    -> raise(SemanticError(acnErrLoc, "Acn property 'termination-pattern' cannot be applied to NULL types"))
            | MAPPING_FUNCTION  _      -> ()
            | POST_ENCODING_FUNCTION _ -> ()
            | PRE_DECODING_FUNCTION _  -> ())



    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    -> 
            checkInvalidProperties acnErrLoc props
            { NullTypeAcnProperties.encodingPattern  = tryGetProp props (fun x -> match x with PATTERN e -> Some e | _ -> None); savePosition = props |> Seq.exists(fun z -> match z with SAVE_POSITION -> true | _ -> false )}
        | None              -> {NullTypeAcnProperties.encodingPattern = None; savePosition = false }

    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetNullEncodingClass alignment loc acnProperties
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = Some getRtlTypeName} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createNull_u lm (ReferenceToType tdarg.curPath) typeDef)) |> Map.ofList
    {NullType.acnProperties = acnProperties; uperMaxSizeInBits = 0I; uperMinSizeInBits=0I;
        acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits;
        typeDef=typeDef; defaultInitVal="0"; definitionOrRef=definitionOrRef}, us1

let createAcnBooleanProperties (props: GenericAcnProperty list) (acnErrLoc: SrcLoc option) =
    match acnErrLoc with
    | Some acnErrLoc    ->
        let trueValue = tryGetProp props (fun x -> match x with TRUE_VALUE e -> Some e | _ -> None)
        let falseValue = tryGetProp props (fun x -> match x with FALSE_VALUE e -> Some e | _ -> None)
        match trueValue, falseValue with
        | Some tv, Some fv  ->
            //if both true and false values are defined, then the length of the values must be the same and greater than 0
            if tv.Value.Length = 0 || fv.Value.Length = 0 then
                raise(SemanticError(acnErrLoc, "The length of the 'true-value' and 'false-value' properties must be greater than 0"))
            else if tv.Value.Length <> fv.Value.Length then
                raise(SemanticError(acnErrLoc, "The length of the 'true-value' and 'false-value' properties must be the same"))
            else if tv.Value = fv.Value then
                raise(SemanticError(acnErrLoc, "The 'true-value' and 'false-value' properties must have different values"))
            else
                {BooleanAcnProperties.encodingPattern  = Some( TrueFalseValueEncoding(tv, fv))}
        | Some tv, None    ->
            if tv.Value.Length = 0 then
                raise(SemanticError(acnErrLoc, "The length of the 'true-value' property must be greater than 0"))
            else
                {BooleanAcnProperties.encodingPattern = Some( TrueValueEncoding(tv))}
        | None, Some fv    ->
            if fv.Value.Length = 0 then
                raise(SemanticError(acnErrLoc, "The length of the 'false-value' property must be greater than 0"))
            else
                {BooleanAcnProperties.encodingPattern = Some( FalseValueEncoding(fv))}
        | None, None        -> {BooleanAcnProperties.encodingPattern = None }
    | None              -> {BooleanAcnProperties.encodingPattern = None }

let private mergeBooleanType (args: CommandLineSettings) (lms:(ProgrammingLanguage*LanguageMacros) list) (acnErrLoc: SrcLoc option) (props: GenericAcnProperty list) cons withcons (tdarg: GetTypeDefinition_arg) (us: Asn1AcnMergeState)=
    let getRtlTypeName  (l:ProgrammingLanguage) = (args.getBasicLang l).getBoolRtlTypeName

    //if there is a size property, then raise an error. BOOLEAN types do not support size property
    match acnErrLoc with
    | Some acnErrLoc    ->
        match tryGetProp props (fun x -> match x with SIZE e -> Some e | _ -> None) with
        | None                -> ()
        | Some _   -> raise(SemanticError(acnErrLoc ,"ACN property 'size' cannot be applied to BOOLEAN types"))
    | None                    -> ()

    let acnProperties = createAcnBooleanProperties props acnErrLoc
    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetBooleanEncodingClass alignment loc acnProperties
    let typeDef, us1 = getPrimitiveTypeDefinition {tdarg with rtlFnc = Some getRtlTypeName} us
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createBoolean_u lm (ReferenceToType tdarg.curPath) typeDef)) |> Map.ofList
    {Boolean.acnProperties = acnProperties; cons = cons; withcons = withcons;uperMaxSizeInBits = 1I; uperMinSizeInBits=1I;
        acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; typeDef=typeDef; defaultInitVal="false"; definitionOrRef=definitionOrRef}, us1

let private mergeEnumerated (warn:SrcLoc -> string -> unit) (asn1: Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (items: Asn1Ast.NamedItem list) (originalLocation: SrcLoc option, loc: SrcLoc)
    (acnErrLoc: SrcLoc option) (acnType: AcnTypeEncodingSpec option) (props: GenericAcnProperty list) cons withcons (tdarg: EnmStrGetTypeDefinition_arg) (us: Asn1AcnMergeState) =
    let loc =
        match originalLocation with
        | None  -> loc
        | Some l -> l
    let encodeValues =
        match tryGetProp props (fun x -> match x with ENCODE_VALUES -> Some true | _ -> None) with
        | Some  true    -> true
        | _             -> false
    let typeDef, proposedEnmName, us1 =
        match tdarg with
        | EnmStrGetTypeDefinition_arg tdarg   ->
            let typeDef, us1 = getEnumeratedTypeDefinition tdarg us
            let proposedEnmName =
                ProgrammingLanguage.ActiveLanguages |> List.map(fun l ->
                    l, FE_TypeDefinition.getEnumItemsTypeName us1 l (ReferenceToType tdarg.enmItemTypeDefPath)) |> Map.ofList
            typeDef, proposedEnmName, us1
        | AcnPrmGetTypeDefinition (curPath, md, ts)   ->
            let proposedEnmName =
                ProgrammingLanguage.ActiveLanguages |> List.map(fun l ->
                    l, FE_TypeDefinition.getEnumItemsTypeName us l (ReferenceToType [MD md; TA ts])) |> Map.ofList
            let lanDefs, us1 =
                ProgrammingLanguage.ActiveLanguages |> foldMap (fun us l ->
                    let ib = asn1.args.getBasicLang l
                    let itm, ns = registerEnumeratedTypeDefinition us (l,ib) (ReferenceToType curPath) (FEI_Reference2OtherType (ReferenceToType [MD md; TA ts]))
                    (l,itm), ns) us
            lanDefs |> Map.ofList, proposedEnmName, us1

    let allocatedValuesToAllEnumItems (namedItems:Asn1Ast.NamedItem list) =
        let createAsn1ValueByBigInt biVal = {Asn1Ast.Asn1Value.Kind = Asn1Ast.IntegerValue (IntLoc.ByValue biVal); Asn1Ast.Asn1Value.moduleName="";  Asn1Ast.Location = emptyLocation; Asn1Ast.id = ReferenceToValue([],[])}
        let allocated   = namedItems |> List.filter(fun x -> x._value.IsSome)
        let unallocated = namedItems |> List.filter(fun x -> x._value.IsNone)
        let rec allocateItems (unallocated:Asn1Ast.NamedItem list) (allocated:Asn1Ast.NamedItem list) potentialValue: Asn1Ast.NamedItem list =
            match unallocated with
            | []    -> allocated
            |x::xs  ->
                let rec getValue (allocated:Asn1Ast.NamedItem list) (vl:BigInteger) =
                    match allocated |> Seq.exists(fun ni -> match ni._value with Some value -> vl = (Asn1Ast.GetValueAsInt value asn1) | None -> false) with
                    | false -> vl
                    | true  -> getValue allocated (vl + 1I)
                let vl = getValue allocated potentialValue
                let newAllocatedItems = allocated@[{x with _value = Some (createAsn1ValueByBigInt vl)} ]
                allocateItems xs newAllocatedItems (vl + 1I)
        let newItems = allocateItems unallocated allocated 0I |> List.sortBy(fun ni -> namedItems |> Seq.findIndex(fun x -> x.Name.Value = ni.Name.Value) )
        newItems

    // q/issues.md Issue 461 (ACN part, cycle en1): without encode-values the ACN number of an item is its enumeration
    // index (X.691 13.1, the position after sorting the items by value, counted over every item), the number uPER
    // writes (before: the declaration position). The documents define the default ACN encoding of an ENUMERATED as
    // uPER's.
    let enumerationIndex =
        allocatedValuesToAllEnumItems items |> List.map (fun itm -> itm.Name.Value, Asn1Ast.GetValueAsInt itm._value.Value asn1) |> enumerationIndexesOfValues

    let mapItem (itm:Asn1Ast.NamedItem) =
        let definitionValue = Asn1Ast.GetValueAsInt itm._value.Value asn1
        let c_name, s_name, p_name, a_name, r_name =
            match asn1.args.renamePolicy with
            | AlwaysPrefixTypeName      ->
                let typeName0 lang =
                    match ProgrammingLanguage.ActiveLanguages |> Seq.exists ((=) lang) with
                    | true -> proposedEnmName[lang]
                    | false -> ""
                    (*
                    let langTypeDef = typeDef.[lang]
                    let rec aux (langTypeDef:FE_EnumeratedTypeDefinition) =
                        match langTypeDef.kind with
                        | NonPrimitiveNewTypeDefinition         -> langTypeDef.typeName
                        | NonPrimitiveNewSubTypeDefinition sub  -> aux sub
                        | NonPrimitiveReference2OtherType       -> langTypeDef.typeName
                    aux langTypeDef
                    *)
                let c_tpname = removeTypePrefix  asn1.args.TypePrefix (typeName0 C)
                let s_tpname = removeTypePrefix  asn1.args.TypePrefix (typeName0 Scala)
                let p_tpname = removeTypePrefix  asn1.args.TypePrefix (typeName0 Python)
                let a_tpname = removeTypePrefix  asn1.args.TypePrefix (typeName0 Ada)
                let r_tpname = removeTypePrefix  asn1.args.TypePrefix (typeName0 Rust)
                c_tpname + "_" + itm.c_name, s_tpname + "_" + itm.scala_name, p_tpname + "_" + itm.python_name, a_tpname + "_" + itm.ada_name, r_tpname + "_" + itm.rust_name
            | _     ->
                asn1.args.TypePrefix + itm.c_name, asn1.args.TypePrefix + itm.scala_name, asn1.args.TypePrefix + itm.python_name, asn1.args.TypePrefix + itm.ada_name, asn1.args.TypePrefix + itm.rust_name

        match acnType with
        | None  ->
            let acnEncodeValue = enumerationIndex.[itm.Name.Value]
            {NamedItem.Name = itm.Name; Comments = itm.Comments; c_name = c_name; scala_name = s_name; python_name = p_name; ada_name = a_name; rust_name = r_name; definitionValue = definitionValue; acnEncodeValue = acnEncodeValue}
        | Some acnType ->
            let acnEncodeValue =
                match tryGetProp props (fun x -> match x with ENCODE_VALUES -> Some true | _ -> None) with
                | Some _    ->
                    match acnType.children |> Seq.tryFind(fun z -> z.name.Value = itm.Name.Value) with
                    | Some acnNameItem    ->
                        match tryGetProp acnNameItem.childEncodingSpec.acnProperties (fun x -> match x with ENUM_SET_VALUE newIntVal -> Some newIntVal | _ -> None) with
                        | Some intVal   -> intVal.Value
                        | None          -> definitionValue
                    | None      -> definitionValue
                | None      -> enumerationIndex.[itm.Name.Value]
            {NamedItem.Name = itm.Name; Comments = itm.Comments; c_name = c_name; scala_name = s_name; python_name = p_name; ada_name = a_name; rust_name = r_name; definitionValue = definitionValue; acnEncodeValue = acnEncodeValue}

    let items0, userDefinedValues =
        match items |> Seq.exists (fun nm -> nm._value.IsSome) with
        | false -> allocatedValuesToAllEnumItems items, false
        | true -> allocatedValuesToAllEnumItems items, true
    let uperSizeInBits = GetNumberOfBitsForNonNegativeInteger(BigInteger((Seq.length items) - 1))
    let items = items0|> List.map mapItem

    let acnProperties =
        match acnErrLoc with
        | Some acnErrLoc    ->
            {
                IntegerAcnProperties.encodingProp    = getIntEncodingProperty acnErrLoc props
                sizeProp                             = getIntSizeProperty  acnErrLoc props
                endiannessProp                       = getEndiannessProperty props
                mappingFunction                      = getMappingFunctionProperty acnErrLoc props
            }
        | None  -> {IntegerAcnProperties.encodingProp = None; sizeProp = None; endiannessProp = None; mappingFunction = None }

    let alignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetEnumeratedEncodingClassWith warn asn1.args.integerSizeInBytes items alignment loc acnProperties uperSizeInBits uperSizeInBits encodeValues

    let acnErrLoc0 = match acnErrLoc with Some a -> a | None -> loc
    let enumMinVal = items |> List.map(fun x -> x.acnEncodeValue) |> List.min
    let enumMaxVal = items |> List.map(fun x -> x.acnEncodeValue) |> List.max
    checkIntHasEnoughSpace acnEncodingClass false acnErrLoc0 enumMinVal enumMaxVal

    let validItems = items |> List.filter (Asn1Fold.isValidValueGeneric cons (fun a b -> a = b.Name.Value)) |> List.sortBy(fun x -> x.definitionValue)

    match validItems with
    | [] -> raise(SemanticError(loc, (sprintf "The constraints defined for this type do not allow any value" )))
    | _  -> ()
    // cycle en2 (Fable review F1): two items written with the same ACN number (item numbers of encode-values, or a site
    // item list that replaces the base list, so that an unnamed item falls back to its ASN.1 value) cannot be told apart
    // by a decoder. The switch codecs did not compile (duplicate case value); the table codecs of -eee would compile and
    // decode one item for both. Checked on the merged item list of every ENUMERATED site (type, component, SEQUENCE OF
    // element, ACN-inserted field: all come here), after the checks above, so that their messages are unchanged.
    let itemSpecLocation (itm:NamedItem) =
        acnType |> Option.bind (fun acnType -> acnType.children |> Seq.tryFind (fun z -> z.name.Value = itm.Name.Value)) |>
        Option.map (fun z -> z.name.Location)
    items |> List.indexed |>
    List.tryPick (fun (j, second) ->
        items |> List.take j |> List.tryFind (fun first -> first.acnEncodeValue = second.acnEncodeValue) |>
        Option.map (fun first -> first, second)) |>
    Option.iter (fun (first, second) ->
        let errLoc =
            match itemSpecLocation second, itemSpecLocation first with
            | Some l, _     -> l
            | None, Some l  -> l
            | None, None    -> acnErrLoc0
        raise (SemanticError (errLoc, sprintf "ENUMERATED items '%s' and '%s' are encoded with the same number %s: a decoder cannot tell them apart; give each item its own number" first.Name.Value second.Name.Value (second.acnEncodeValue.ToString(System.Globalization.CultureInfo.InvariantCulture)))))
    let id =
        match tdarg with
        | EnmStrGetTypeDefinition_arg tdarg   -> ReferenceToType tdarg.curPath
        | AcnPrmGetTypeDefinition (curPath, md, ts)   -> ReferenceToType curPath
    let definitionOrRef = 
        lms |> List.map(fun (l,lm) ->
           (l, DAstTypeDefinition.createEnumerated_u (asn1.args.forLanguage l) lm id typeDef items validItems)) |> Map.ofList
    let itemsModule =
        match tdarg with
        | EnmStrGetTypeDefinition_arg arg   -> (ReferenceToType arg.enmItemTypeDefPath).ModName
        | AcnPrmGetTypeDefinition (_, md, _) -> md
    {Enumerated.acnProperties = acnProperties; itemsModule=itemsModule; items=items; validItems=validItems; cons = cons; withcons = withcons;uperMaxSizeInBits = uperSizeInBits;
        uperMinSizeInBits=uperSizeInBits;encodeValues=encodeValues; acnEncodingClass = acnEncodingClass;  acnMinSizeInBits=acnMinSizeInBits;
        acnMaxSizeInBits = acnMaxSizeInBits;userDefinedValues=userDefinedValues; typeDef=typeDef; definitionOrRef=definitionOrRef}, us1

let rec private mergeAcnEncodingSpecs (thisType:AcnTypeEncodingSpec option) (baseType:AcnTypeEncodingSpec option) =
    match thisType, baseType with
    | None, None    -> None
    | None, Some x -> Some x
    | Some x, None -> Some x
    | Some thisType, Some baseType ->
        let mergedProperties = thisType.acnProperties@baseType.acnProperties
        let mergedChildren =
            let thisTypeNames = thisType.children |> List.map(fun x -> x.name)
            let baseTypeNames =
                baseType.children |>
                List.filter(fun x ->
                    match thisType.children with
                    | []    -> true                             //if this type has children specification then use this type children
                    | _     -> false (*x.asn1Type.IsNone*)) |>  //otherwise use base
                List.map(fun x -> x.name)
            let combinedNames = thisTypeNames@baseTypeNames |> Seq.distinctBy(fun x -> x.Value) |> Seq.toList
            combinedNames |>
                List.choose(fun nm ->
                    let e1 = thisType.children |> Seq.tryFind(fun x -> x.name = nm)
                    let e2 = baseType.children |> Seq.tryFind(fun x -> x.name = nm)
                    match e1, e2 with
                    | None, None    -> None
                    | None, Some x  -> Some x
                    | Some x, None  -> Some x
                    | Some thisChild, Some baseChild    ->
                        match mergeAcnEncodingSpecs (Some thisChild.childEncodingSpec) (Some baseChild.childEncodingSpec) with
                        | Some combinedEncodingSpec  ->
                            Some ({name = nm; childEncodingSpec = combinedEncodingSpec; asn1Type = thisChild.asn1Type; argumentList = thisChild.argumentList; comments=thisChild.comments})
                        | None                      -> None)

        Some {AcnTypeEncodingSpec.acnProperties = mergedProperties; children = mergedChildren; loc = thisType.loc; comments = thisType.comments; position=thisType.position; antlrSubTree=thisType.antlrSubTree}

(*
    match asn1Type with
    | AcnTypes.Integer   -> {Asn1Type.Kind = Ast.Integer; Constraints=[]; Location=emptyLocation; AcnProperties=acnChild.Properties}
    | AcnTypes.Boolean   -> {Asn1Type.Kind = Ast.Boolean; Constraints=[]; Location=emptyLocation; AcnProperties=acnChild.Properties}
    | AcnTypes.NullType  -> {Asn1Type.Kind = Ast.NullType; Constraints=[]; Location=emptyLocation; AcnProperties=acnChild.Properties}
    | AcnTypes.RefTypeCon(md,ts)  -> {Asn1Type.Kind = Ast.ReferenceType(md,ts, false); Constraints=[]; Location=emptyLocation; AcnProperties=acnChild.Properties}

*)

(*Removes Type inclusion and RangeConstraint_MIN_MAX constraints*)
let rec fixConstraint (asn1:Asn1Ast.AstRoot) (c:Asn1Ast.Asn1Constraint) =
    let intersect c1 cs =
        //let str = (c1::cs) |> List.map(fun (z:Asn1Ast.Asn1Constraint) -> z.Asn1Con) |> Seq.StrJoin (" | ")
        let str (a:Asn1Ast.Asn1Constraint) (b:Asn1Ast.Asn1Constraint) =
            sprintf "(%s) | (%s)" a.Asn1Con b.Asn1Con
        cs |> List.fold(fun fc cc -> (Asn1Ast.IntersectionConstraint (str fc cc, fc,cc))) c1
    let mergeConstraints (cc:Asn1Ast.Asn1Constraint list)  constConstr =
        match cc with
        | []        -> []
        | x1::[]    -> [constConstr x1]
        | x1::xs    ->
            let sc = intersect x1 xs
            [constConstr sc]
    let mergeConstraints2 (c1:Asn1Ast.Asn1Constraint list) (c2:Asn1Ast.Asn1Constraint list) constConstr =
        match c1,c2 with
        | [], []    -> []
        | _::_, []  -> c1
        | [], _::_  -> c2
        | x1::xs1, x2::xs2      -> [constConstr (intersect x1 xs1)  (intersect x2 xs2) ]

    Asn1Ast.foldConstraint
        (fun s v            -> [Asn1Ast.SingleValueConstraint(s, v)] )
        (fun s a b b1 b2    -> [Asn1Ast.RangeConstraint(s, a,b,b1,b2)])
        (fun s a b1         -> [Asn1Ast.RangeConstraint_val_MAX (s, a,b1)])
        (fun s a b1         -> [Asn1Ast.RangeConstraint_MIN_val (s, a,b1)])
        (fun ()         -> [])
        (fun s md ts      ->
            let actTypeAllCons = Asn1Ast.GetActualTypeByNameAllConsIncluded md ts asn1
            actTypeAllCons.Constraints |> List.collect (fixConstraint asn1))
        (fun s sc         -> mergeConstraints sc (fun c -> Asn1Ast.SizeConstraint (s, c)) )
        (fun s c          -> mergeConstraints (fixConstraint asn1 (CheckAsn1.charactersWrittenOut asn1 emptyLocation c)) (fun c -> Asn1Ast.AlphabetConstraint (s, c)) )
        (fun s sc l       -> mergeConstraints sc (fun c -> Asn1Ast.WithComponentConstraint(s, c, l)) )
        (fun s ni cons    ->
            match cons with
            | None          -> [{ni with Constraint = None}]
            | Some cons     -> cons |> List.map (fun c -> {ni with Constraint = Some c}))
        (fun s nameItems      -> [Asn1Ast.WithComponentsConstraint (s, nameItems |> List.collect id)])
        (fun s c1 c2 b        -> mergeConstraints2 c1 c2 (fun c1 c2 -> Asn1Ast.UnionConstraint   (s, c1,c2,b)))
        (fun s c1 c2          -> mergeConstraints2 c1 c2 (fun c1 c2 -> Asn1Ast.IntersectionConstraint  (s, c1,c2)))
        (fun s sc             -> mergeConstraints sc (fun c -> Asn1Ast.AllExceptConstraint (s,c)) )
        (fun s c1 c2          ->
            match c1,c2 with
            | [], []    -> []
            | _::_, []  -> c1
            | [], _::_  -> mergeConstraints c2 (fun c -> Asn1Ast.AllExceptConstraint (s, c))
            | _, _      -> mergeConstraints2 c1 c2 (fun c1 c2 -> Asn1Ast.ExceptConstraint   (s, c1,c2)))
        (fun s sc             -> mergeConstraints sc (fun c -> Asn1Ast.RootConstraint (s, c)) )
        (fun s c1 c2          -> mergeConstraints2 c1 c2 (fun c1 c2 -> Asn1Ast.RootConstraint2   (s, c1,c2)))
        c

/// Issue 594: PER does not see the size of a value: `OCTET STRING (SIZE(1..5)) ('0102'H)` has a length field. A warning where asn1scc up to
/// 4.9.281.0 took the size of the values, an error where nothing else limits the size. Each message stands at a value and names the sizes of
/// the constraint that holds it: they do not depend on the type that inherits the constraint, and added to it they give the earlier size.
/// asn1Cons: the constraints as written, cons: the same after fixConstraint and the mapping. Values of an included type: the message of that type.
let private checkSizeOfValues (asn1:Asn1Ast.AstRoot) (rangeOf:uPER.SizesOf -> 'c list -> SrcLoc -> UInt32UperRange) (asn1Cons:Asn1Ast.Asn1Constraint list) (hasNamedBits:bool) (loc:SrcLoc) (cons:'c list) (us:Asn1AcnMergeState) : Asn1AcnMergeState =
    let rec firstValue (c:Asn1Ast.Asn1Constraint) =
        match c with
        | Asn1Ast.SingleValueConstraint (_, v)                                                  -> Some v.Location
        | Asn1Ast.UnionConstraint (_, c1, c2, _) | Asn1Ast.IntersectionConstraint (_, c1, c2)
        | Asn1Ast.ExceptConstraint (_, c1, c2) | Asn1Ast.RootConstraint2 (_, c1, c2)            -> firstValue c1 |> Option.orElse (firstValue c2)
        | Asn1Ast.AllExceptConstraint (_, c1) | Asn1Ast.RootConstraint (_, c1)                  -> firstValue c1
        | Asn1Ast.SizeConstraint _ | Asn1Ast.AlphabetConstraint _ | Asn1Ast.TypeInclusionConstraint _ | Asn1Ast.WithComponentConstraint _ | Asn1Ast.WithComponentsConstraint _
        | Asn1Ast.RangeConstraint _ | Asn1Ast.RangeConstraint_val_MAX _ | Asn1Ast.RangeConstraint_MIN_val _ | Asn1Ast.RangeConstraint_MIN_MAX  -> None
    let size range =
        match range with
        | Concrete (a, b) when a = b    -> sprintf "SIZE (%d)" a
        | Concrete (a, b)               -> sprintf "SIZE (%d..%d)" a b
        | PosInf a                      -> sprintf "SIZE (%d..MAX)" a
        | NegInf b                      -> sprintf "SIZE (0..%d)" b
        | Full                          -> "SIZE (0..MAX)"
    let differs constraints = rangeOf uPER.PerVisible constraints loc <> rangeOf uPER.Values constraints loc
    match differs cons with
    | false -> us
    | true  ->
        let changes, _ =
            asn1Cons |> foldMap (fun rest c ->
                let own, rest = rest |> List.splitAt (fixConstraint asn1 c).Length
                (match firstValue c with
                 | Some location when differs own   -> Some (location, rangeOf uPER.Values own loc)
                 | Some _ | None                    -> None), rest) cons
        match rangeOf uPER.PerVisible cons loc, List.choose id changes with
        | Concrete _, changes               ->
            changes |> List.fold (fun us (location, range) ->
                let msg = sprintf "In PER a value does not limit the size (X.691). asn1scc up to 4.9.281.0 took %s from the values: the encoding and the generated type change. To keep them, add (%s)" (size range) (size range)
                {us with insertedFieldWarnings = us.insertedFieldWarnings.Add (location, msg)}) us
        | _, (location, range)::_           ->
            let namedBits =
                match hasNamedBits, range with
                | true, Concrete (a, b) when a <> b -> ", and write a list of named bits as '...'B: with a SIZE it is filled with zeros"
                | _, _                              -> ""
            raise(SemanticError(location, sprintf "In PER a value does not limit the size (X.691): add (%s)%s" (size range) namedBits))
        | _, []                             -> us       // the included type has the error, or uPER.getSizeMinAndMaxValue

/// The ACN specification of a type assignment: the one written for it; of an instance of a parameterised type (`Y ::= P{7}`)
/// merged over the one of the parameterised type (RemoveParameterizedTypes). None when module md only imports it
let private acnSpecOfTas (asn1:Asn1Ast.AstRoot) (md:StringLoc) (ts:StringLoc) : AcnTypeEncodingSpec option =
    (asn1.GetModuleByName md).TypeAssignments |> Seq.tryFind (fun tas -> tas.Name = ts) |> Option.bind (fun tas -> tas.Type.acnInfo)

/// q/issues.md Issue 449 (cycle pw4b): the ACN specification a component of type assignment md.ts gets when its site has
/// none, merged as mergeType's ReferenceType branch merges it: the assignment's own specification over the one of the
/// assignment it references, that result over the next link, and so on (outer link first: merging child specs is not
/// associative). Properties: the first link that sets one wins. Items: a link with an item list replaces the lists of
/// the links below it (mergeAcnEncodingSpecs keeps the base's children only when the referencing spec has none), an item
/// named in both gets both property lists, the outer one first.
let private effectiveTasEncodingSpec (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (md:StringLoc) (ts:StringLoc) : AcnTypeEncodingSpec option =
    let rec mergeDown (outer:AcnTypeEncodingSpec option) (md:StringLoc) (ts:StringLoc) =
        let merged = mergeAcnEncodingSpecs outer (acnSpecOfTas asn1 md ts)
        match (Asn1Ast.GetBaseTypeByName md ts asn1).Kind with
        | Asn1Ast.ReferenceType rf  -> mergeDown merged rf.modName rf.tasName
        | Asn1Ast.Integer | Asn1Ast.Real | Asn1Ast.IA5String | Asn1Ast.NumericString | Asn1Ast.OctetString
        | Asn1Ast.NullType | Asn1Ast.TimeType _ | Asn1Ast.BitString _ | Asn1Ast.Boolean | Asn1Ast.ObjectIdentifier
        | Asn1Ast.RelativeObjectIdentifier | Asn1Ast.Enumerated _ | Asn1Ast.SequenceOf _ | Asn1Ast.Sequence _
        | Asn1Ast.Choice _          -> merged
    mergeDown None md ts

/// Cycle ch1 (review r1, R1): the module that defines type assignment ts as seen from module md: md itself or, through its
/// IMPORTS, another one. A component's reference already carries that module (Asn1Ast.ReferenceType.modName); the type of an
/// ACN-inserted field has the module of the ACN file, where the ACN of an imported type is not found.
let rec private definingModule (asn1:Asn1Ast.AstRoot) (md:StringLoc) (ts:StringLoc) : StringLoc =
    let m = asn1.GetModuleByName md
    match m.TypeAssignments |> Seq.exists (fun t -> t.Name = ts) with
    | true  -> m.Name
    | false ->
        match m.Imports |> Seq.tryFind (fun imp -> imp.Types |> Seq.exists ((=) ts)) with
        | Some imp  -> definingModule asn1 imp.Name ts
        | None      -> md       // reported by GetTypeAssignmentByName

/// q/issues.md Issue 190 (cycle ch1): the type at the end of the reference chain of type assignment md.ts (its module, name
/// and type) and the constraints of the links above it, in the order mergeType applies them: those of the link next to the
/// end first, those of md.ts last.
let rec private chainEndOf (asn1:Asn1Ast.AstRoot) (md:StringLoc) (ts:StringLoc) : StringLoc*StringLoc*Asn1Ast.Asn1Type*Asn1Ast.Asn1Constraint list =
    let t = Asn1Ast.GetBaseTypeByName md ts asn1
    match t.Kind with
    | Asn1Ast.ReferenceType rf      ->
        let endMd, endTs, endType, linkCons = chainEndOf asn1 rf.modName rf.tasName
        endMd, endTs, endType, linkCons @ t.Constraints
    | Asn1Ast.Integer | Asn1Ast.Real | Asn1Ast.IA5String | Asn1Ast.NumericString | Asn1Ast.OctetString | Asn1Ast.NullType
    | Asn1Ast.TimeType _ | Asn1Ast.BitString _ | Asn1Ast.Boolean | Asn1Ast.ObjectIdentifier
    | Asn1Ast.RelativeObjectIdentifier | Asn1Ast.Enumerated _ | Asn1Ast.SequenceOf _ | Asn1Ast.Sequence _ | Asn1Ast.Choice _ -> md, ts, t, []

/// The properties an ACN-inserted field with properties of its own took from its type up to 4.9.248.0 (Issue 471): those of
/// the links of the reference chain, and those of the type at its end only for a BOOLEAN / NULL.
let private propertiesOfLinksOnly (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (md:StringLoc) (ts:StringLoc) : GenericAcnProperty list =
    let rec linkProperties (md:StringLoc) (ts:StringLoc) =
        let props = tryFindAcnTypeByName md ts acn |> Option.map (fun x -> x.typeEncodingSpec.acnProperties) |> Option.defaultValue []
        match (Asn1Ast.GetBaseTypeByName md ts asn1).Kind with
        | Asn1Ast.ReferenceType rf              -> props @ linkProperties rf.modName rf.tasName
        | Asn1Ast.Boolean | Asn1Ast.NullType    -> props
        | Asn1Ast.Integer | Asn1Ast.Real | Asn1Ast.IA5String | Asn1Ast.NumericString | Asn1Ast.OctetString
        | Asn1Ast.TimeType _ | Asn1Ast.BitString _ | Asn1Ast.ObjectIdentifier | Asn1Ast.RelativeObjectIdentifier
        | Asn1Ast.Enumerated _ | Asn1Ast.SequenceOf _ | Asn1Ast.Sequence _ | Asn1Ast.Choice _ -> []
    linkProperties md ts

/// The name of an ACN property as written in an ACN file.
let private acnPropertyName (p:GenericAcnProperty) =
    match p with
    | ENCODING _                -> "encoding"
    | SIZE _                    -> "size"
    | ALIGNTONEXT _             -> "align-to-next"
    | ENCODE_VALUES             -> "encode-values"
    | SAVE_POSITION             -> "save-position"
    | PRESENT_WHEN _
    | PRESENT_WHEN_EXP _        -> "present-when"
    | TRUE_VALUE _              -> "true-value"
    | FALSE_VALUE _             -> "false-value"
    | PATTERN _                 -> "pattern"
    | CHOICE_DETERMINANT _      -> "determinant"
    | ENDIANNESS _              -> "endianness"
    | ENUM_SET_VALUE _          -> "item number"
    | TERMINATION_PATTERN _     -> "termination-pattern"
    | MAPPING_FUNCTION _        -> "mapping-function"
    | POST_ENCODING_FUNCTION _  -> "post-encoding-function"
    | PRE_DECODING_FUNCTION _   -> "pre-decoding-function"

/// Issue 506: does type assignment md.ts, or one it refers to, take a part of its ACN specification from a parameterised type
/// (`Y ::= P{7}`)? contents: also one used inside it. Up to 4.9.252.0 acnSpecOfTas was read from the ACN file, without that part.
let rec private takesParameterisedSpec (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (contents:bool) (md:StringLoc) (ts:StringLoc) : bool =
    let effective (spec:AcnTypeEncodingSpec option) = spec |> Option.map (fun s -> s.acnProperties |> List.distinctBy acnPropertyName, s.children) |> Option.defaultValue ([], [])
    let rec insideType (t:Asn1Ast.Asn1Type) =
        match t.Kind with
        | Asn1Ast.ReferenceType rf      -> takesParameterisedSpec asn1 acn contents rf.modName rf.tasName
        | Asn1Ast.SequenceOf child      -> contents && insideType child
        | Asn1Ast.Sequence children | Asn1Ast.Choice children   -> contents && children |> List.exists (fun c -> insideType c.Type)
        | Asn1Ast.Integer | Asn1Ast.Real | Asn1Ast.IA5String | Asn1Ast.NumericString | Asn1Ast.OctetString | Asn1Ast.NullType | Asn1Ast.TimeType _
        | Asn1Ast.BitString _ | Asn1Ast.Boolean | Asn1Ast.ObjectIdentifier | Asn1Ast.RelativeObjectIdentifier | Asn1Ast.Enumerated _   -> false
    let tas = (asn1.GetModuleByName md).GetTypeAssignmentByName ts asn1
    (tas.Type.parameterizedTypeInstance && effective tas.Type.acnInfo <> effective (tryFindAcnTypeByName md ts acn |> Option.map (fun a -> a.typeEncodingSpec))) || insideType tas.Type

/// Issue 506: the warning for a use of such a type assignment. The one for `x P{7}` is in RemoveParameterizedTypes. May be removed after a few releases.
let private warnParameterisedSpec (location:SrcLoc) (ts:StringLoc) (us:Asn1AcnMergeState) : Asn1AcnMergeState =
    let msg = sprintf "The ACN specification of a parameterised type applies here through '%s' (asn1scc up to 4.9.252.0 ignored it): the encoding can differ from messages of earlier versions" ts.Value
    {us with insertedFieldWarnings = us.insertedFieldWarnings.Add (location, msg)}

/// The ACN specification of a component, element or alternative of type t: the one of the site over the one of its parameterised type
let private acnSpecOfComponent (t:Asn1Ast.Asn1Type) (site:AcnTypeEncodingSpec option) : AcnTypeEncodingSpec option =
    match t.parameterizedTypeInstance with
    | true  -> mergeAcnEncodingSpecs site t.acnInfo
    | false -> site

/// Cycle ch1: what an ACN-inserted field writes, in a form in which two encodings that write the same bits for every value
/// are equal (a uPER INTEGER of range 0 .. 255 and pos-int of 8 bits, a SIZE range that only the validator sees):
/// insertedFieldBits. Decides the warning about a field whose encoding changed.
type private IntegerBits =
    | NoBits
    /// value - offset in n bits, most significant bit first: uPER of a bounded range, pos-int
    | UnsignedBits      of BigInteger*BigInteger
    /// X.691 length octet(s), value - minimum
    | SemiConstrained   of BigInteger
    | Unconstrained
    /// an extension bit, then the root's bits or an unconstrained INTEGER
    | ExtensibleBits    of IntegerBits
    | OtherClass        of IntEncodingClass
type private LengthBits =
    | FixedLength       of BigInteger
    /// length - minimum in n bits
    | CountedLength     of BigInteger*BigInteger
    /// from 64K characters: fragments
    | GeneralLength     of BigInteger*BigInteger
    | TerminatedBy      of byte list
    /// an external field or deduced
    | NoLength
type private InsertedFieldBits =
    | IntegerFieldBits      of AcnAlignment option*IntegerBits*(string option*string) option                      // mapping function
    | EnumeratedFieldBits   of AcnAlignment option*IntegerBits*(string*BigInteger) list                           // number of each item
    | StringFieldBits       of AcnAlignment option*LengthBits*(char list) option                                  // None: ASCII octets
    | BooleanFieldBits      of AcnAlignment option*string*string                                                  // the bits of TRUE, of FALSE
    | NullFieldBits         of AcnAlignment option*string                                                         // pattern

let private insertedFieldBits (t:AcnInsertedType) : InsertedFieldBits =
    let ofRange (range:BigIntegerUperRange) =
        match range with
        | Concrete (a, b) when a = b    -> NoBits
        | Concrete (a, b)               -> UnsignedBits (a, GetNumberOfBitsForNonNegativeInteger (b - a))
        | PosInf a                      -> SemiConstrained a
        | NegInf _ | Full               -> Unconstrained
    let ofClass (cls:IntEncodingClass) (uperBits:unit -> IntegerBits) =
        match cls with
        | Integer_uPER                              -> uperBits ()
        | PositiveInteger_ConstSize_8               -> UnsignedBits (0I, 8I)
        | PositiveInteger_ConstSize_big_endian_16   -> UnsignedBits (0I, 16I)
        | PositiveInteger_ConstSize_big_endian_32   -> UnsignedBits (0I, 32I)
        | PositiveInteger_ConstSize_big_endian_64   -> UnsignedBits (0I, 64I)
        | PositiveInteger_ConstSize n when n = 0I   -> NoBits
        | PositiveInteger_ConstSize n               -> UnsignedBits (0I, n)
        | PositiveInteger_ConstSize_little_endian_16 | PositiveInteger_ConstSize_little_endian_32 | PositiveInteger_ConstSize_little_endian_64
        | TwosComplement_ConstSize_8 | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_little_endian_16
        | TwosComplement_ConstSize_big_endian_32 | TwosComplement_ConstSize_little_endian_32 | TwosComplement_ConstSize_big_endian_64
        | TwosComplement_ConstSize_little_endian_64 | TwosComplement_ConstSize _
        | ASCII_ConstSize _ | ASCII_VarSize_NullTerminated _ | ASCII_UINT_ConstSize _ | ASCII_UINT_VarSize_NullTerminated _
        | BCD_ConstSize _ | BCD_VarSize_NullTerminated _ -> OtherClass cls
    match t with
    | AcnInteger i      ->
        let extensible =
            i.cons |> List.exists (fun c ->
                match c with
                | RangeRootConstraint _ | RangeRootConstraint2 _ -> true
                | RangeUnionConstraint _ | RangeIntersectionConstraint _ | RangeAllExceptConstraint _ | RangeExceptConstraint _
                | RangeSingleValueConstraint _ | RangeConstraint _ | RangeConstraint_val_MAX _ | RangeConstraint_MIN_val _ -> false)
        let bits =
            ofClass i.acnEncodingClass (fun () ->
                match extensible with
                | true  -> ExtensibleBits (ofRange (uPER.getIntTypeConstraintRootRange i.cons i.Location))
                | false -> ofRange i.uperRange)
        // a uPER field never calls its mapping function (Issue 476)
        let mapping =
            match i.acnEncodingClass, i.acnProperties.mappingFunction with
            | Integer_uPER, _
            | _, None                                   -> None
            | _, Some (MappingFunction (md, fnc))       -> Some (md |> Option.map (fun m -> m.Value), fnc.Value)
        IntegerFieldBits (i.acnAlignment, bits, mapping)
    | AcnReferenceToEnumerated e    ->
        let numbers = e.enumerated.items |> List.map (fun i -> i.acnEncodeValue)
        let bits = ofClass e.enumerated.acnEncodingClass (fun () -> ofRange (Concrete (List.min numbers, List.max numbers)))
        let offset, bits =
            match bits with
            | UnsignedBits (offset, n)                                                          -> offset, UnsignedBits (0I, n)
            | NoBits | SemiConstrained _ | Unconstrained | ExtensibleBits _ | OtherClass _      -> 0I, bits
        let written =
            match bits with
            | NoBits                                                                            -> []
            | UnsignedBits _ | SemiConstrained _ | Unconstrained | ExtensibleBits _ | OtherClass _ ->
                e.enumerated.items |> List.map (fun i -> i.Name.Value, i.acnEncodeValue - offset)
        EnumeratedFieldBits (e.acnAlignment, bits, written)
    | AcnReferenceToIA5String str   ->
        let o = str.str
        let length =
            match o.minSize.acn, o.maxSize.acn with
            | _, b when b >= 65536I -> GeneralLength (o.minSize.acn, b)
            | a, b when a = b       -> FixedLength a
            | a, b                  -> CountedLength (a, GetNumberOfBitsForNonNegativeInteger (b - a))
        let index = Some (o.uperCharSet |> List.ofArray)
        let length, chars =
            match o.acnEncodingClass with
            | Acn_Enc_String_uPER _                                 -> length, index
            | Acn_Enc_String_uPER_Ascii _                           -> length, None
            | Acn_Enc_String_Ascii_Null_Terminated (_, nullChars)   -> TerminatedBy nullChars, None
            | Acn_Enc_String_Ascii_External_Field_Determinant _
            | Acn_Enc_String_Ascii_Deduced _                        -> NoLength, None
            | Acn_Enc_String_CharIndex_External_Field_Determinant _ -> NoLength, index
        StringFieldBits (str.acnAlignment, length, chars)
    | AcnBoolean b      ->
        let inverted (bits:string) = bits |> String.map (fun c -> match c with '1' -> '0' | _ -> '1')
        let bitsOfTrue, bitsOfFalse =
            match b.acnProperties.encodingPattern with
            | None                                  -> "1", "0"
            | Some (TrueValueEncoding t)            -> t.Value, inverted t.Value
            | Some (FalseValueEncoding f)           -> inverted f.Value, f.Value
            | Some (TrueFalseValueEncoding (t, f))  -> t.Value, f.Value
        BooleanFieldBits (b.acnAlignment, bitsOfTrue, bitsOfFalse)
    | AcnNullType n     ->
        let pattern =
            match n.acnProperties.encodingPattern with
            | None                                      -> ""
            | Some (PATTERN_PROP_BITSTR_VALUE v)        -> v.Value
            | Some (PATTERN_PROP_OCTSTR_VALUE octets)   -> octets |> List.map (fun o -> System.Convert.ToString(int o.Value, 2).PadLeft(8, '0')) |> String.concat ""
        NullFieldBits (n.acnAlignment, pattern)

/// q/issues.md Issue 480 (cycle fe1): an INTEGER with a mapping function and an encoding without values (a two's complement of 0
/// bits, ASCII of 0 characters): the backend crashed on it. An unsigned field of 0 bits is legal: a field that is not on
/// the wire, whose value the mapping function supplies. For every INTEGER site (component, type assignment, ACN-inserted
/// field, also one that nothing uses), after its other checks.
let private checkMappedEncodingHoldsValues (errLoc:SrcLoc) (mappingFunction:AcnGenericTypes.MappingFunction option) (cls:IntEncodingClass) : unit =
    match mappingFunction, AcnEncodingClasses.intEncodingValueRange cls, cls with
    | Some _, AcnEncodingClasses.EncNoValue, TwosComplement_ConstSize _ ->
        raise (SemanticError (errLoc, "The applied ACN encoding cannot encode any value: its size is too small (a field that is not on the wire, whose value its mapping-function supplies, needs a non negative INTEGER type and encoding pos-int, size 0)"))
    | Some _, AcnEncodingClasses.EncNoValue, _      -> raise (SemanticError (errLoc, "The applied ACN encoding cannot encode any value: its size is too small"))
    | Some _, (AcnEncodingClasses.EncRange _ | AcnEncodingClasses.EncNoFixedLimit), _
    | None, _, _                                    -> ()

/// Whether an INTEGER site is a field (component, element, ACN-inserted field) or a type / value assignment's own type.
type private IntegerSite =
    | FieldSite of ReferenceToType
    | AssignmentSite

/// q/issues.md Issue 476 (cycle fe1): a uPER-encoded INTEGER (no encoding property) never calls its mapping function, which was ignored
/// without a word. props: the merged properties of the site. A field: an error. A type assignment can give the function to the
/// fields of its type, which add the encoding (`Len [mapping-function f]`, `n Len [encoding pos-int, size 8]`): an error only
/// when no site does (rejectUncalledMappingFunctions, after the merge).
let private recordMappingFunction (errLoc:SrcLoc) (site:IntegerSite) (mappingFunction:AcnGenericTypes.MappingFunction option) (cls:IntEncodingClass) (us:Asn1AcnMergeState) : Asn1AcnMergeState =
    match mappingFunction with
    | None                          -> us
    | Some (MappingFunction (_, fn))    ->
        let acnName = fn.Value.Replace('_', '-')      // as written: an ACN identifier has no '_'
        match AcnEncodingClasses.intEncodingIsSigned cls, site, us.mappingFunctionUses.TryFind fn.Location with
        | Some _, _, _                      -> {us with mappingFunctionUses = us.mappingFunctionUses.Add (fn.Location, MappingFunctionCalled)}
        | None, FieldSite id, _             ->
            raise (SemanticError (errLoc, sprintf "The mapping-function '%s' is not called for the INTEGER field %s: this field has no 'encoding' property, so it is encoded as in uPER, without a mapping. Add an encoding to the field or to its type (e.g. encoding pos-int, size 8) or remove the mapping-function" acnName (id.AcnAbsPath |> Seq.skip 1 |> Seq.StrJoin ".")))
        | None, AssignmentSite, Some _      -> us
        | None, AssignmentSite, None        -> {us with mappingFunctionUses = us.mappingFunctionUses.Add (fn.Location, MappingFunctionNotCalled (acnName, errLoc))}

let private rejectUncalledMappingFunctions (us:Asn1AcnMergeState) : unit =
    us.mappingFunctionUses |> Map.iter (fun _ usage ->
        match usage with
        | MappingFunctionCalled                         -> ()
        | MappingFunctionNotCalled (acnName, errLoc)    ->
            raise (SemanticError (errLoc, sprintf "The mapping-function '%s' would be ignored: this INTEGER type has no 'encoding' property and no field of the type adds one, so it is encoded as in uPER, without a mapping. Add an encoding (e.g. encoding pos-int, size 8) or remove the mapping-function" acnName)))

/// Cycle fe1 (Issue 476, George Q3): C declares a mapping function with the integer type of the encoding, so one function for a
/// signed and for an unsigned encoding got two declarations (in one file the C compiler rejects them, in two files the
/// behaviour is undefined). Not for Ada, which overloads, nor in the LSP server (no language: lms is empty).
let private checkMappingFunctionSign (lms:(ProgrammingLanguage*LanguageMacros) list) (errLoc:SrcLoc) (mappingFunction:AcnGenericTypes.MappingFunction option) (cls:IntEncodingClass) (us:Asn1AcnMergeState) : Asn1AcnMergeState =
    match lms |> List.exists (fun (l, _) -> l = C), mappingFunction, AcnEncodingClasses.intEncodingIsSigned cls with
    | false, _, _ | true, None, _ | true, Some _, None      -> us
    | true, Some (MappingFunction (_, fn)), Some isSigned   ->
        match us.mappingFunctionSigns.TryFind (ToC fn.Value) with
        | None                                              -> {us with mappingFunctionSigns = us.mappingFunctionSigns.Add (ToC fn.Value, (isSigned, errLoc))}
        | Some (firstSigned, _) when firstSigned = isSigned -> us
        | Some (firstSigned, firstLoc)                      ->
            let text s = match s with true -> "a signed" | false -> "an unsigned"
            raise (SemanticError (errLoc, sprintf "The mapping-function '%s' is used here with %s encoding and in %s, line %d, with %s one: a C function takes one integer type. Use two functions" (fn.Value.Replace('_', '-')) (text isSigned) (System.IO.Path.GetFileName firstLoc.srcFilename) firstLoc.srcLine (text firstSigned)))

/// Issue 476: a mapping-function on any other type was ignored as well (REAL: mergeReal has the same message).
let private rejectMappingFunction (errLoc:SrcLoc) (typeName:string) (props:GenericAcnProperty list) : unit =
    match tryGetProp props (fun x -> match x with MAPPING_FUNCTION (md,fn) -> Some (md,fn) | _ -> None) with
    | None      -> ()
    | Some _    -> raise (SemanticError (errLoc, sprintf "Acn property 'mapping-function' cannot be applied to %s types" typeName))

/// The checks of mapping functions on an ACN-inserted field, on its final form. own: the properties written at the field.
let private checkMappingFunctionOfInsertedField (lms:(ProgrammingLanguage*LanguageMacros) list) (p:AcnParamType) (own:GenericAcnProperty list) (id:ReferenceToType) (t:AcnInsertedType, us:Asn1AcnMergeState) : AcnInsertedType*Asn1AcnMergeState =
    let errLoc =
        match p with
        | AcnPrmInteger loc | AcnPrmBoolean loc | AcnPrmNullType loc    -> loc
        | AcnPrmRefType (_, ts)                                         -> ts.Location
    match t with
    | AcnInteger i  ->
        checkMappedEncodingHoldsValues i.Location i.acnProperties.mappingFunction i.acnEncodingClass
        t, us |> recordMappingFunction i.Location (FieldSite id) i.acnProperties.mappingFunction i.acnEncodingClass |> checkMappingFunctionSign lms i.Location i.acnProperties.mappingFunction i.acnEncodingClass
    | AcnReferenceToEnumerated e    ->
        match e.enumerated.acnProperties.mappingFunction with
        | None      -> t, us
        | Some _    -> raise (SemanticError (errLoc, "Acn property 'mapping-function' cannot be applied to ENUMERATED types"))
    | AcnReferenceToIA5String _     -> rejectMappingFunction errLoc "IA5String / NumericString" own; t, us
    | AcnBoolean _                  -> rejectMappingFunction errLoc "BOOLEAN" own; t, us
    | AcnNullType _                 -> rejectMappingFunction errLoc "NULL" own; t, us

let rec private mapAcnParamTypeToAcnAcnInsertedType (asn1:Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (acn:AcnAst) (p:AcnParamType) (props:GenericAcnProperty list) (curPath : ScopeNode list) (us:Asn1AcnMergeState) =
    let  acnAlignment     = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    match p with
    | AcnPrmInteger acnErrLoc ->
        let acnProperties = {IntegerAcnProperties.encodingProp = getIntEncodingProperty acnErrLoc props; sizeProp = getIntSizeProperty acnErrLoc props; endiannessProp = getEndiannessProperty props; mappingFunction = getMappingFunctionProperty acnErrLoc props}
        let encProp =
            match acnProperties.encodingProp with
            | Some e -> e
            | None   -> raise(SemanticError(acnErrLoc, "Mandatory ACN property 'encoding' is missing"))
        let isUnsigned, uperRange =
            match encProp with
            | PosInt            -> true, PosInf(0I)
            | TwosComplement    -> false, Full
            | IntAscii          -> false, Full
            | BCD               -> true, PosInf(0I)
        let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetIntEncodingClass asn1.args.integerSizeInBytes acnAlignment acnErrLoc acnProperties 0I 0I isUnsigned

        let checkIntHasEnoughSpace asn1Min asn1Max =
            checkIntHasEnoughSpace acnEncodingClass acnProperties.mappingFunction.IsSome acnErrLoc asn1Min asn1Max
        let  intClass = getIntEncodingClassByUperRange asn1.args uperRange
        AcnInteger ({AcnInteger.acnProperties=acnProperties; acnAlignment=acnAlignment; acnEncodingClass = acnEncodingClass;
            Location = acnErrLoc; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; cons=[]; withcons=[];isUnsigned=isUnsigned;
            uperRange= uperRange; intClass=intClass; checkIntHasEnoughSpace=checkIntHasEnoughSpace; inheritInfo=None; defaultValue="0"}), us

    | AcnPrmBoolean  acnErrLoc ->
        let acnProperties = createAcnBooleanProperties props (Some acnErrLoc)

        let acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetBooleanEncodingClass acnAlignment acnErrLoc acnProperties
        AcnBoolean ({AcnBoolean.acnProperties=acnProperties; acnAlignment=acnAlignment; Location = acnErrLoc; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; defaultValue="false"}), us
    | AcnPrmNullType acnErrLoc ->
        let acnProperties = { NullTypeAcnProperties.encodingPattern  = tryGetProp props (fun x -> match x with PATTERN e -> Some e | _ -> None); savePosition = props |> Seq.exists(fun z -> match z with SAVE_POSITION -> true | _ -> false )}
        let acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetNullEncodingClass acnAlignment acnErrLoc acnProperties
        AcnNullType ({AcnNullType.acnProperties=acnProperties; acnAlignment=acnAlignment; Location = acnErrLoc; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits; defaultValue="0"}), us
    | AcnPrmRefType (md,ts)->
        // An ACN-inserted field of a type assignment is encoded as a component of that type is: the type at the end of the
        // reference chain with the constraints of every link (q/issues.md Issue 190, cycle ch1; before, the range / SIZE of
        // the last type alone), and the field's own properties over the ACN specification of the whole chain, as a
        // component's site (effectiveTasEncodingSpec: the outer link first, the first that sets a property wins; the item
        // numbers `{ e1 [5] }` of an ENUMERATED type included: Issues 449 / 457; its alignment too: Issue 310). A field whose
        // encoding is not the one of 4.9.248.0 (constraints of the links, NumericString characters, Issue 471: a field with
        // properties of its own ignored most of its type's) gets a located warning, below. Errors are located at the
        // field's type in the ACN file.
        // The constraint of a link does not apply to an ENUMERATED / BOOLEAN field (`EB ::= E (e1)`; a component of type EB
        // has it): the numbers on the wire do not depend on it.
        // md: the module that defines the type (up to 4.9.248.0 the module of the field, fieldMd: the ACN of a type that is
        // imported directly was not found, and an imported ENUMERATED was not accepted; warning below)
        let fieldMd, md = md, definingModule asn1 md ts
        let ofParameterised = takesParameterisedSpec asn1 acn false md ts
        let us = match ofParameterised with true -> warnParameterisedSpec ts.Location ts us | false -> us
        let endMd, endTs, endType, linkCons = chainEndOf asn1 md ts
        let siteSpec own = {AcnTypeEncodingSpec.acnProperties = own; children = []; loc=ts.Location; comments = []; position=(ts.Location, ts.Location); antlrSubTree=None}
        let chainSpec = effectiveTasEncodingSpec asn1 acn md ts
        // warn: where the warnings of the specification go; links: the constraints added to those of the end of the chain;
        // numericIndex: the 11 characters of NumericString
        let encodedWith (warn:SrcLoc -> string -> unit) (spec:AcnTypeEncodingSpec) (links:Asn1Ast.Asn1Constraint list) (numericIndex:bool) : AcnInsertedType*Asn1AcnMergeState =
          let props = spec.acnProperties
          let acnAlignment = tryGetProp props (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
          match endType.Kind with
          | Asn1Ast.Enumerated nmItems    ->
            let cons =  endType.Constraints |> List.collect (fixConstraint asn1) |> List.map (ConstraintsMapping.getEnumConstraint asn1 endType)
            let enumerated, ns = mergeEnumerated warn asn1 lms nmItems (None, ts.Location) (Some ts.Location) (Some spec) props cons [] (AcnPrmGetTypeDefinition (curPath,endMd.Value,endTs.Value)) us
            AcnReferenceToEnumerated({AcnReferenceToEnumerated.modName = endMd; tasName = endTs; enumerated = enumerated; acnAlignment= acnAlignment}), ns
          | Asn1Ast.IA5String
          | Asn1Ast.NumericString  ->
            let isNumeric = (endType.Kind = Asn1Ast.NumericString)
            let strCons (cs:Asn1Ast.Asn1Constraint list) = cs |> List.collect (fixConstraint asn1) |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 endType)
            let cons =  strSerialRoots (strCons endType.Constraints) (strCons links) |> checkExtensibleSize strHasExtensibleSize ts.Location
            // the characters of mergeType: a NumericString is encoded with the 4-bit index of its 11 characters (Issue 356,
            // cycle ch1; before, a field used the 7-bit index of the 128 IA5String characters)
            let defaultCharSet =
                match isNumeric && numericIndex with
                | true  -> [| ' ';'0';'1';'2';'3';'4';'5';'6';'7';'8';'9'|]
                | false -> [|for i in 0..127 -> System.Convert.ToChar(i) |]
            let str, ns = mergeStringType asn1 lms None ts.Location (Some ts.Location) props cons [] defaultCharSet isNumeric (AcnPrmGetTypeDefinition (curPath,endMd.Value,endTs.Value)) (checkSizeOfValues asn1 uPER.getStringSizeUperRange (endType.Constraints @ links) false ts.Location cons us)
            AcnReferenceToIA5String({AcnReferenceToIA5String.modName = endMd; tasName = endTs; str = str; acnAlignment= acnAlignment}), ns
          | Asn1Ast.Integer       ->
            // Issue 184: serial constraints as in mergeType (only the last keeps its extension marker), with the sizes of
            // mergeInteger
            let intCons (cs:Asn1Ast.Asn1Constraint list) = cs |> List.collect (fixConstraint asn1) |> List.map (ConstraintsMapping.getIntegerTypeConstraint asn1 endType) |> serialRoots rangeRootOf
            let cons         = intCons (endType.Constraints @ links)
            let uperRange    = uPER.getIntTypeConstraintUperRange cons  ts.Location
            let uperMinSizeInBits, uperMaxSizeInBits = uPER.getIntUperSizeInBits asn1.args.integerSizeInBytes cons uperRange ts.Location
            let acnProperties = {IntegerAcnProperties.encodingProp = getIntEncodingProperty ts.Location props; sizeProp = getIntSizeProperty ts.Location props; endiannessProp = getEndiannessProperty props; mappingFunction = getMappingFunctionProperty ts.Location props}
            // The local of the field has the C / Ada type of the INTEGER at the end of the chain: its range (not the one the
            // links narrow, `M1 ::= M0 (0..3)`, `M0 ::= INTEGER (-5..10)`) gives the integer class and the signedness, as
            // mergeInteger's thisTypeCons for a component. The encoding class follows that signedness (Issue 98): an ASCII
            // encoding of an unsigned range is ASCII_UINT_* (no sign character), pos-int / BCD of a signed range and
            // twos-complement of an unsigned range are rejected by GetIntEncodingClass. Before Issue 98, the signedness came
            // from the encoding (ASCII and twos-complement signed, pos-int and BCD unsigned) and every mismatch generated
            // code that did not compile.
            let intClass = getIntEncodingClassByUperRange asn1.args (uPER.getIntTypeConstraintUperRange (intCons endType.Constraints) ts.Location)
            let isUnsigned =
                match acnProperties.encodingProp with
                | Some _ -> intClass.IsPositive
                | None   ->
                    match acnProperties.sizeProp.IsNone && acnProperties.endiannessProp.IsNone with
                    | true  -> intClass.IsPositive
                    | false -> raise(SemanticError(ts.Location, "Mandatory ACN property 'encoding' is missing"))

            let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits  =
                AcnEncodingClasses.GetIntEncodingClassWith warn asn1.args.integerSizeInBytes acnAlignment ts.Location acnProperties uperMinSizeInBits uperMaxSizeInBits isUnsigned

            let checkIntHasEnoughSpace asn1Min asn1Max =
                checkIntHasEnoughSpace acnEncodingClass acnProperties.mappingFunction.IsSome ts.Location asn1Min asn1Max

            AcnInteger ({AcnInteger.acnProperties=acnProperties; acnAlignment=acnAlignment; acnEncodingClass = acnEncodingClass;  Location = ts.Location; acnMinSizeInBits=acnMinSizeInBits; acnMaxSizeInBits = acnMaxSizeInBits;cons=cons;withcons=[];isUnsigned=isUnsigned; uperRange= uperRange; intClass=intClass; defaultValue="0"; checkIntHasEnoughSpace=checkIntHasEnoughSpace; inheritInfo=Some {InheritanceInfo.modName=endMd.Value; tasName=endTs.Value;hasAdditionalConstraints=not links.IsEmpty;}}), us
          | Asn1Ast.NullType      -> mapAcnParamTypeToAcnAcnInsertedType asn1 lms acn (AcnPrmNullType ts.Location) props curPath us
          | Asn1Ast.Boolean       -> mapAcnParamTypeToAcnAcnInsertedType asn1 lms acn (AcnPrmBoolean ts.Location) props curPath us
          | Asn1Ast.Real | Asn1Ast.OctetString | Asn1Ast.TimeType _ | Asn1Ast.BitString _ | Asn1Ast.ObjectIdentifier
          | Asn1Ast.RelativeObjectIdentifier | Asn1Ast.SequenceOf _ | Asn1Ast.Sequence _ | Asn1Ast.Choice _
          | Asn1Ast.ReferenceType _ -> raise(SemanticError(ts.Location, "Invalid type for ACN inserted type"))
        let own = props
        let merged own chain = mergeAcnEncodingSpecs (Some (siteSpec own)) chain |> Option.defaultValue (siteSpec own)
        let ofComponent = merged own chainSpec
        // up to 4.9.248.0: without properties of its own the field took those of its type (Issues 449 / 457), if the ACN of the
        // type was found (fieldMd)
        let before =
            match own with
            | []    -> merged [] (effectiveTasEncodingSpec asn1 acn fieldMd ts)
            | _     -> siteSpec (own @ propertiesOfLinksOnly asn1 acn fieldMd ts)
        // the properties of which the field had another value, or none, before
        let ignoredProperties =
            let first (spec:AcnTypeEncodingSpec) name = spec.acnProperties |> List.tryFind (fun p -> acnPropertyName p = name)
            let numbers (spec:AcnTypeEncodingSpec) =
                spec.children |> List.map (fun c -> c.name.Value, tryGetProp c.childEncodingSpec.acnProperties (fun x -> match x with ENUM_SET_VALUE n -> Some n.Value | _ -> None))
            let itemNumbers =
                // read with encode-values only
                match endType.Kind, ofComponent.acnProperties |> List.contains ENCODE_VALUES with
                | Asn1Ast.Enumerated _, true when numbers before <> numbers ofComponent -> ["the item numbers"]
                | _, _                                                                  -> []
            (ofComponent.acnProperties |> List.map acnPropertyName |> List.distinct |> List.filter (fun n -> first before n <> first ofComponent n)) @ itemNumbers
        let ignoredConstraints, ignoredCharacters =
            match endType.Kind with
            | Asn1Ast.Integer | Asn1Ast.IA5String   -> not linkCons.IsEmpty, false
            | Asn1Ast.NumericString                 -> not linkCons.IsEmpty, true
            | _                                     -> false, false
        let quiet = fun (_:SrcLoc) (_:string) -> ()
        /// what a form of the field writes; None: the form is rejected
        let bitsOf spec links numericIndex = try Some (encodedWith quiet spec links numericIndex |> fst |> insertedFieldBits) with SemanticError _ -> None
        let bitsBefore =
            match endType.Kind with
            | _ when ofParameterised -> None      // warned above
            // an ENUMERATED imported directly (not through an alias) was not accepted
            | Asn1Ast.Enumerated _ when md.Value <> fieldMd.Value && (endMd.Value, endTs.Value) = (md.Value, ts.Value) -> None
            | _ ->
                match ignoredProperties, ignoredConstraints, ignoredCharacters with
                | [], false, false  -> None
                | _, _, _           -> bitsOf before [] false
        match bitsBefore with
        | None              ->
            // nothing was ignored, or 4.9.248.0 rejected the field
            encodedWith AcnEncodingClasses.printWarning ofComponent linkCons true
        | Some bitsBefore   ->
            let toKeepIt =
                let endianness =
                    match own |> List.exists (fun p -> acnPropertyName p = "endianness") with
                    | true  -> None
                    | false -> bitsOf (merged (own @ [ENDIANNESS BigEndianness]) chainSpec) linkCons true
                match endianness = Some bitsBefore, endTs.Value = ts.Value with
                | true, _       -> "write 'endianness big' at the field"
                | false, false when bitsOf (merged own (effectiveTasEncodingSpec asn1 acn endMd endTs)) [] true = Some bitsBefore ->
                    sprintf "use the type '%s' for the field" endTs.Value
                | false, _      ->
                    match ignoredCharacters && bitsOf ofComponent linkCons false = Some bitsBefore with
                    | true  -> "use an IA5String type"
                    | false -> "use a type without them"
            let characters = "the 4-bit characters of NumericString"
            let constraints = sprintf "the constraints of '%s' (it used those of '%s')" ts.Value endTs.Value
            let newType, ns =
                try encodedWith AcnEncodingClasses.printWarning ofComponent linkCons true
                with SemanticError (loc, msg) ->
                    let ignored = ignoredProperties @ (match ignoredConstraints with true -> [constraints] | false -> [])
                    raise(SemanticError(loc, sprintf "%s (the ACN field is now encoded like a component of its type '%s'; asn1scc up to 4.9.248.0 ignored: %s; to keep the earlier encoding, %s)" msg ts.Value (String.concat ", " ignored) toKeepIt))
            let bits = insertedFieldBits newType
            match bits = bitsBefore with
            | true  -> newType, ns
            | false ->
                // what was ignored and matters: the encoding changes when it alone is ignored again
                let ignored matters spec links numericIndex texts =
                    match matters && bitsOf spec links numericIndex <> Some bits with
                    | true  -> texts
                    | false -> []
                let causes =
                    (ignored (not ignoredProperties.IsEmpty) before linkCons true ignoredProperties)
                    @ (ignored ignoredConstraints ofComponent [] true [constraints])
                    @ (ignored ignoredCharacters ofComponent linkCons false [characters])
                let fieldName = (ReferenceToType curPath).AsString.Split('.') |> Array.last
                let msg = sprintf "the encoding of ACN field '%s' changes: the field is now encoded like a component of its type '%s'; asn1scc up to 4.9.248.0 ignored: %s. To keep the earlier encoding, %s." fieldName ts.Value (String.concat ", " causes) toKeepIt
                newType, {ns with insertedFieldWarnings = ns.insertedFieldWarnings.Add (ts.Location, msg)}



/// The constraints of a reference site (ReferenceType.refCons); Issue 184: serial constraints as in mergeType (every one
/// but the last replaced by its root).
let rec mapAnyConstraint (asn1:Asn1Ast.AstRoot) (t:Asn1Ast.Asn1Type) (cons:Asn1Ast.Asn1Constraint list) =
    let fixConstraint  = (fixConstraint asn1)
    match t.Kind with
    | Asn1Ast.Integer                  ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIntegerTypeConstraint asn1 t) |> serialRoots rangeRootOf |> List.map IntegerTypeConstraint
    | Asn1Ast.Real                     ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getRealTypeConstraint asn1 t) |> serialRoots rangeRootOf |> List.map RealTypeConstraint
    | Asn1Ast.ObjectIdentifier
    | Asn1Ast.RelativeObjectIdentifier         ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getObjectIdConstraint asn1 t) |> List.map ObjectIdConstraint
    | Asn1Ast.TimeType   tc      ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getTimeConstraint asn1 t) |> List.map TimeConstraint
    | Asn1Ast.IA5String                ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t) |> serialRoots strRootOf |> List.map IA5StringConstraint
    | Asn1Ast.NumericString            ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t) |> serialRoots strRootOf |> List.map IA5StringConstraint
    | Asn1Ast.OctetString              ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getOctetStringConstraint asn1 t) |> serialRoots sizeRootOf |> List.map OctetStringConstraint
    | Asn1Ast.BitString    namedBitList            ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBitStringConstraint asn1 t) |> serialRoots sizeRootOf |> List.map BitStringConstraint
    | Asn1Ast.NullType                 ->  [NullConstraint]
    | Asn1Ast.Boolean                  ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBoolConstraint asn1 t) |> List.map BoolConstraint
    | Asn1Ast.Enumerated  items        ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getEnumConstraint asn1 t) |> List.map EnumConstraint
    | Asn1Ast.SequenceOf  chType       ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getSequenceOfConstraint asn1 t chType) |> serialRoots seqOfRootOf |> List.map SequenceOfConstraint
    | Asn1Ast.Sequence    children     ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getSeqConstraint asn1 t children) |> List.map SeqConstraint
    | Asn1Ast.Choice      children     ->
        cons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getChoiceConstraint asn1 t children) |> List.map ChoiceConstraint
    | Asn1Ast.ReferenceType rf    ->
        let oldBaseType  = Asn1Ast.GetBaseTypeByName rf.modName rf.tasName asn1
        mapAnyConstraint asn1 oldBaseType cons

/// q/issues.md Issue 135: whether an ACN property in the specification of a CONTAINING (at a site or on the CONTAINING
/// type assignment) changes the encoding of the contents, i.e. whether the contents' merged encoding can differ from
/// the encoding of the referenced type assignment. The properties of the container are not: its alignment (removed from
/// the contents' spec, Issue 134), its presence (`present-when` of an OPTIONAL CONTAINING child), its saved position,
/// and its length (`size`, `termination-pattern`: the region, see containerOwnsProperty). Exhaustive on purpose: a
/// new property must be classified here.
let private acnPropertyOfContents (p:GenericAcnProperty) : bool =
    match p with
    | ALIGNTONEXT _ | PRESENT_WHEN _ | PRESENT_WHEN_EXP _ | SAVE_POSITION | SIZE _ | TERMINATION_PATTERN _ -> false
    | ENCODING _ | ENCODE_VALUES | TRUE_VALUE _ | FALSE_VALUE _ | PATTERN _ | CHOICE_DETERMINANT _ | ENDIANNESS _
    | ENUM_SET_VALUE _ | MAPPING_FUNCTION _ | POST_ENCODING_FUNCTION _ | PRE_DECODING_FUNCTION _ -> true

/// The properties of a CONTAINING that describe the octet / bit string itself and never its contents (Issues 134, 209, 264).
let private containerOwnsProperty (p:GenericAcnProperty) : bool =
    match p with
    | ALIGNTONEXT _ | SIZE _ | TERMINATION_PATTERN _ -> true
    | PRESENT_WHEN _ | PRESENT_WHEN_EXP _ | SAVE_POSITION
    | ENCODING _ | ENCODE_VALUES | TRUE_VALUE _ | FALSE_VALUE _ | PATTERN _ | CHOICE_DETERMINANT _ | ENDIANNESS _
    | ENUM_SET_VALUE _ | MAPPING_FUNCTION _ | POST_ENCODING_FUNCTION _ | PRE_DECODING_FUNCTION _ -> false

/// Up to 4.9.264.0 a size field of a CONTAINING was also the number of elements of a list or string in it. What that number means for these
/// contents, which are encoded without it now:
type private FormerElementCount =
    | SameEncoding          // no length of their own (one size, 'size deduced'), or no list or string
    | OtherEncoding         // they write a length, terminator or parameter of their own, which the field replaced
    | WorkedForAllValues    // the same, and every element takes one octet (bit): the field was right by coincidence

let rec private formerElementCount octOrBitStr (contents:Asn1Type) : FormerElementCount =
    let unitsOf (bits:BigInteger) =
        match octOrBitStr with
        | ContainedInOctString  -> (bits + 7I) / 8I
        | ContainedInBitString  -> bits
    let ownLength (maxCount:BigInteger) elementSizes =
        match elementSizes |> List.forall (fun bits -> unitsOf (maxCount * bits) = maxCount) with
        | true  -> WorkedForAllValues
        | false -> OtherEncoding
    let ofSizeable (encodingClass:SizeableAcnEncodingClass) maxCount elementSizes =
        match encodingClass with
        | SZ_EC_FIXED_SIZE | SZ_EC_Deduced                  -> SameEncoding
        | SZ_EC_LENGTH_EMBEDDED _                           -> ownLength maxCount elementSizes
        | SZ_EC_ExternalField _ | SZ_EC_TerminationPattern _ -> OtherEncoding
    match contents.Kind with
    | ReferenceType link when link.encodingOptions.IsNone -> formerElementCount octOrBitStr link.resolvedType
    | SequenceOf o  -> ofSizeable o.acnEncodingClass o.maxSize.acn [o.child.acnMinSizeInBits; o.child.acnMaxSizeInBits]
    | OctetString o -> ofSizeable o.acnEncodingClass o.maxSize.acn [8I]
    | BitString o   -> ofSizeable o.acnEncodingClass o.maxSize.acn [1I]
    | IA5String o | NumericString o ->
        match o.acnEncodingClass with
        | Acn_Enc_String_Ascii_Deduced _                                    -> SameEncoding
        | Acn_Enc_String_uPER _ | Acn_Enc_String_uPER_Ascii _ when o.minSize.acn = o.maxSize.acn    -> SameEncoding
        | Acn_Enc_String_uPER bits | Acn_Enc_String_uPER_Ascii bits         -> ownLength o.maxSize.acn [bits]
        | Acn_Enc_String_Ascii_Null_Terminated _ | Acn_Enc_String_Ascii_External_Field_Determinant _ | Acn_Enc_String_CharIndex_External_Field_Determinant _ -> OtherEncoding
    | ReferenceType _ | Integer _ | Real _ | NullType _ | TimeType _ | Boolean _ | Enumerated _ | ObjectIdentifier _ | Sequence _ | Choice _ -> SameEncoding

/// The error (every value worked: the author has to choose) or warning (some values, or none) for contents that lose the size field of their CONTAINING
let private checkFormerElementCount octOrBitStr (field:RelativePath) (contentsName:StringLoc) (contents:Asn1Type) (us:Asn1AcnMergeState) =
    let name, (container, units) = contentsName.Value, containerText octOrBitStr
    let former = sprintf "'%s' is the number of %s of the %s; asn1scc up to 4.9.264.0 took it as the number of elements of '%s' too" field.AsString units container name
    match formerElementCount octOrBitStr contents with
    | SameEncoding          -> us
    | OtherEncoding         -> {us with insertedFieldWarnings = us.insertedFieldWarnings.Add (field.location, sprintf "%s. '%s' writes a length (or terminator) of its own now: the encoding is different from those versions. Nothing to do when this is wanted; without that length: 'size deduced' in the ACN specification of '%s', where it is supported" former name name)}
    | WorkedForAllValues    ->
        let rec sameBytes (t:Asn1Type) =
            match t.Kind with
            | ReferenceType link    -> sameBytes link.resolvedType
            | OctetString _         -> true
            | SequenceOf o          -> o.child.acnMinSizeInBits >= 8I
            | IA5String o | NumericString o -> o.acnEncodingClass.IsAcn_Enc_String_uPER_Ascii
            | _                     -> false
        let keep =
            match sameBytes contents with
            | true  -> sprintf "to keep the encoding, add 'size deduced' to the ACN specification of '%s' (of an alias, '%s-Deduced ::= %s', if '%s' is used elsewhere)" name name name name
            | false -> sprintf "to keep the encoding, declare the %s without CONTAINING (plain %s that the application fills)" container units
        raise (SemanticError (field.location, sprintf "%s. Choose: %s; for contents with a length of their own, put '%s' into a SEQUENCE" former keep name))

/// The contents of a CONTAINING with a size field are written at its site, also when they are an alias: the update of a size field needs their local
/// variables.
let rec private writtenInPlace (contents:Asn1Type) =
    match contents.Kind with
    | ReferenceType link when link.encodingOptions.IsNone ->
        {contents with Kind = ReferenceType {link with hasExtraConstrainsOrChildrenOrAcnArgs = true; resolvedType = writtenInPlace link.resolvedType}}
    | _ -> contents

// q/issues.md Issue 241 (mergeType, CHOICE branch)
let private choiceAllAbsentMsg = "every alternative of this CHOICE is ABSENT: the type has no valid value"

let rec private mergeType  (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (typeIdsSet : Map<String,int>) (lms:(ProgrammingLanguage*LanguageMacros) list) 
                           (m:Asn1Ast.Asn1Module) 
                           (t:Asn1Ast.Asn1Type) 
                           (curPath : ScopeNode list)
                           (typeDefPath : ScopeNode list)
                           (enmItemTypeDefPath : ScopeNode list)
                           (acnType:AcnTypeEncodingSpec option)
                           (originalLocation : SrcLoc option)
                           (refTypeCons:Asn1Ast.Asn1Constraint list)      // constraints applied to this type originating from reference types --> uPER visible
                           (withCons:Asn1Ast.Asn1Constraint list)         // constraints applied to this type originating from with component and  with components --> non uPER visible
                           (acnArgs : AcnGenericTypes.RelativePath list)
                           (acnParamSubst: Map<string, AcnGenericTypes.RelativePath>)
                           (acnParameters   : AcnParameter list)
                           (inheritInfo : InheritanceInfo option)
                           (typeAssignmentInfo : AssignmentInfo option)
                           (referencedBy : TypeAssignmentInfo list)
                           (caller : TypeAssignmentInfo option)
                           (us:Asn1AcnMergeState) : (Asn1Type*Asn1AcnMergeState)=

    let maxAlignmentOf (aligns: AcnAlignment option list): AcnAlignment option =
      aligns |> List.maxBy (fun a -> a |> Option.map (fun a -> a.nbBits) |> Option.defaultValue 0I)

    let acnProps =
        match acnType with
        | None      -> []
        | Some x    -> x.acnProperties
    let acnErrLoc = acnType |> Option.map(fun x -> x.loc)
    let combinedProperties = acnProps
    let alignment = tryGetProp combinedProperties (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
    let allCons = t.Constraints@refTypeCons@withCons
    let debug = ReferenceToType curPath
    //if debug.AsString.EndsWith "ALPHA-DELETE-DIAGNOSTIC-PARAMETER-REPORT-STRUCTURES-GENERIC" then
    //    printfn "%s" debug.AsString
    //if debug.AsString = "RW90-DATAVIEW.UART-Config.timeout" then
    //    printfn "%s" debug.AsString

    let tfdArg = {GetTypeDefinition_arg.asn1TypeKind = t.Kind; loc = t.Location; curPath = curPath; typeDefPath = typeDefPath; enmItemTypeDefPath = enmItemTypeDefPath; inheritInfo = inheritInfo; typeAssignmentInfo = typeAssignmentInfo; rtlFnc = None; blm=asn1.args.blm}
    let fixConstraint = fixConstraint asn1
    // Issue 184 (S1): an extensible SIZE is reported at the reference site that applies it, else at the type
    let sizeErrLoc = originalLocation |> Option.defaultValue t.Location
    let checkSizes rangeOf cons us =
        let hasNamedBits =
            match t.Kind with
            | Asn1Ast.BitString namedBits   -> not namedBits.IsEmpty
            | _                             -> false
        checkSizeOfValues asn1 rangeOf (t.Constraints @ refTypeCons) hasNamedBits sizeErrLoc cons us

    let asn1Kind, kindState =
        match t.Kind with
        | Asn1Ast.Integer                  ->
            rejectChildSpecOfLeaf "an INTEGER" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIntegerTypeConstraint asn1 t) |> serialRoots rangeRootOf
            let thisTypeCons = t.Constraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIntegerTypeConstraint asn1 t) |> serialRoots rangeRootOf
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIntegerTypeConstraint asn1 t)
            let o, us1  = mergeInteger asn1 lms t.Location typeAssignmentInfo  acnErrLoc combinedProperties cons wcons thisTypeCons tfdArg us
            checkBoundsOfSignedInteger asn1.args sizeErrLoc o
            Integer o, us1
        | Asn1Ast.Real                     ->
            rejectChildSpecOfLeaf "a REAL" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getRealTypeConstraint asn1 t) |> serialRoots rangeRootOf
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getRealTypeConstraint asn1 t)
            let o, us1 = mergeReal asn1 acn lms t.Location acnErrLoc combinedProperties cons wcons tfdArg us
            Real o, us1
        | Asn1Ast.ObjectIdentifier
        | Asn1Ast.RelativeObjectIdentifier         ->
            rejectChildSpecOfLeaf "an OBJECT IDENTIFIER" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getObjectIdConstraint asn1 t)
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getObjectIdConstraint asn1 t)
            let o, us1 = mergeObjectIdentifier asn1 lms (t.Kind=Asn1Ast.RelativeObjectIdentifier) t.Location acnErrLoc combinedProperties cons wcons tfdArg us
            ObjectIdentifier o, us1
        | Asn1Ast.TimeType   tc      ->
            rejectChildSpecOfLeaf "a TIME" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getTimeConstraint asn1 t)
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getTimeConstraint asn1 t)
            let o, us1 = mergeTimeType asn1 lms tc t.Location acnErrLoc combinedProperties cons wcons tfdArg us
            TimeType o, us1
        | Asn1Ast.IA5String                ->
            rejectChildSpecOfLeaf "an IA5String" acnType
            let defaultCharSet = [|for i in 0..127 -> System.Convert.ToChar(i) |]
            let strCons (cs:Asn1Ast.Asn1Constraint list) = cs |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t)
            let cons =  strSerialRoots (strCons t.Constraints) (strCons refTypeCons) |> checkExtensibleSize strHasExtensibleSize sizeErrLoc
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t)
            let o, us1 = mergeStringType asn1 lms (Some t) t.Location acnErrLoc combinedProperties cons wcons defaultCharSet false (EnmStrGetTypeDefinition_arg tfdArg) (checkSizes uPER.getStringSizeUperRange cons us)
            IA5String o , us1
        | Asn1Ast.NumericString            ->
            rejectChildSpecOfLeaf "a NumericString" acnType
            let defaultCharSet = [| ' ';'0';'1';'2';'3';'4';'5';'6';'7';'8';'9'|]

            let strCons (cs:Asn1Ast.Asn1Constraint list) = cs |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t)
            let cons =  strSerialRoots (strCons t.Constraints) (strCons refTypeCons) |> checkExtensibleSize strHasExtensibleSize sizeErrLoc
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getIA5StringConstraint asn1 t)
            let o, us1 = mergeStringType asn1 lms (Some t) t.Location acnErrLoc combinedProperties cons wcons defaultCharSet true (EnmStrGetTypeDefinition_arg tfdArg) (checkSizes uPER.getStringSizeUperRange cons us)
            NumericString o, us1
        | Asn1Ast.OctetString              ->
            rejectChildSpecOfLeaf "an OCTET STRING" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getOctetStringConstraint asn1 t) |> serialRoots sizeRootOf |> checkExtensibleSize sizeHasExtensibleSize sizeErrLoc
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getOctetStringConstraint asn1 t)
            let o, us1 = mergeOctetStringType asn1 lms t.Location acnErrLoc combinedProperties cons wcons tfdArg acnParamSubst (checkSizes uPER.getOctetStringUperRange cons us)
            OctetString o, us1
        | Asn1Ast.BitString    namedBitList            ->
            rejectChildSpecOfLeaf "a BIT STRING" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBitStringConstraint asn1 t) |> serialRoots sizeRootOf |> checkExtensibleSize sizeHasExtensibleSize sizeErrLoc
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBitStringConstraint asn1 t)
            let o, us1 = mergeBitStringType asn1 lms namedBitList t.Location acnErrLoc combinedProperties cons wcons tfdArg acnParamSubst (checkSizes uPER.getBitStringUperRange cons us)
            BitString o, us1
        | Asn1Ast.NullType                 ->
            rejectChildSpecOfLeaf "a NULL" acnType
            let constraints = []
            let o, us1 = mergeNullType asn1.args lms acnErrLoc combinedProperties tfdArg us
            NullType o, us1
        | Asn1Ast.Boolean                  ->
            rejectChildSpecOfLeaf "a BOOLEAN" acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBoolConstraint asn1 t)
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getBoolConstraint asn1 t)
            let o, us1 = mergeBooleanType asn1.args lms acnErrLoc combinedProperties cons wcons tfdArg us
            Boolean o, us1
        | Asn1Ast.Enumerated  items        ->
            rejectIgnoredEnumeratedChildSpecs items acnType
            let cons =  t.Constraints@refTypeCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getEnumConstraint asn1 t)
            let wcons = withCons |> List.collect fixConstraint |> List.map (ConstraintsMapping.getEnumConstraint asn1 t)
            let o, us1 = mergeEnumerated AcnEncodingClasses.printWarning asn1 lms items (originalLocation, t.Location) acnErrLoc acnType combinedProperties cons wcons (EnmStrGetTypeDefinition_arg tfdArg) us
            Enumerated o, us1
        | Asn1Ast.SequenceOf  chType       ->
            let childWithCons = allCons |> List.choose(fun c -> match c with Asn1Ast.WithComponentConstraint (_,w,_) -> Some w| _ -> None)
            let myVisibleConstraints = t.Constraints@refTypeCons
            let myNonVisibleConstraints = withCons

            let cons =  myVisibleConstraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getSequenceOfConstraint asn1 t chType) |> serialRoots seqOfRootOf |> checkExtensibleSize seqOfHasExtensibleSize sizeErrLoc
            let wcons = myNonVisibleConstraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getSequenceOfConstraint asn1 t chType)

            let childEncSpec, acnArgs, sizeDetArg =
                match acnType with
                | None          -> None, [], None
                | Some acnType  ->
                    let sizeDetArg = acnType.acnProperties |> List.tryFindMap (fun prop ->
                        match prop with
                        | SIZE (GP_SizeDeterminant det) -> Some det
                        | _ -> None)
                    match acnType.children with
                    | []    -> None, [], sizeDetArg
                    | c1::[] ->
                        // cycle i399 (N2): the element's own spec is not a component's: its present-when was ignored
                        rejectIgnoredPresentWhen c1.childEncodingSpec
                        Some c1.childEncodingSpec, c1.argumentList, sizeDetArg
                    | c1::c2::_      ->
                        // review r1 finding 5: an unnamed second child ("#") has no name location: locate it at its `[`
                        match c2.name.Value with
                        | "#"   -> raise(SemanticError(childSpecLocation c2, "Unexpected second child specification: a SEQUENCE OF takes one, the specification of its element"))
                        | _     -> raise(SemanticError(c1.name.Location, (sprintf "%s Unexpected field name" c2.name.Value)))

            let acnArgsSubsted = substAcnArgs acnParamSubst (acnArgs @ Option.toList sizeDetArg)

            let typeDef, us1 = getSizeableTypeDefinition tfdArg us
            //The elements of a subtype have the type of the elements of its base type (enmItemTypeDefPath follows the reference also when it has constraints)
            let newChType, us2  = mergeType asn1 acn typeIdsSet lms m chType (curPath@[SQF]) (enmItemTypeDefPath@[SQF]) (enmItemTypeDefPath@[SQF]) (acnSpecOfComponent chType childEncSpec) None [] childWithCons acnArgs acnParamSubst [] None None  referencedBy caller us1

            let sizeUperRange = uPER.getSequenceOfUperRange cons t.Location
            let sizeUperAcnRange = uPER.getSequenceOfUperRange (cons@wcons) t.Location

            let uminSize, umaxSize = uPER.getSizeMinAndMaxValue t.Location sizeUperRange
            let aminSize, amaxSize = uPER.getSizeMinAndMaxValue t.Location sizeUperAcnRange
            let minSize = {SIZE.uper = uminSize; acn = aminSize }
            let maxSize = {SIZE.uper = umaxSize; acn = amaxSize }
            let hasNCount = minSize.uper <> maxSize.uper

            let acnProperties =
                match acnErrLoc with
                | Some acnErrLoc    -> { SizeableAcnProperties.sizeProp  = getSizeableSizeProperty minSize.acn maxSize.acn acnErrLoc combinedProperties}
                | None              -> {SizeableAcnProperties.sizeProp = None }

            let uperMinSizeInBits, _ = uPER.getSizeableTypeSize minSize.uper maxSize.uper newChType.uperMinSizeInBits
            let _, uperMaxSizeInBits = uPER.getSizeableTypeSize minSize.uper maxSize.uper newChType.uperMaxSizeInBits

            let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetSequenceOfEncodingClass alignment t.Location acnProperties uperMinSizeInBits uperMaxSizeInBits minSize.acn maxSize.acn newChType.acnMinSizeInBits newChType.acnMaxSizeInBits hasNCount
            //   (acnAlignment : AcnGenericTypes.AcnAlignment option) (child : Asn1AcnAst.Asn1Type) (childType: DAst.Asn1Type)
            let maxAlignment = maxAlignmentOf [alignment; newChType.maxAlignment]

            let definitionOrRef = 
                lms |> List.map(fun (l,lm) ->
                   (l, DAstTypeDefinition.createSequenceOf_u lm (ReferenceToType curPath) typeDef acnMinSizeInBits acnMaxSizeInBits minSize maxSize acnEncodingClass alignment maxAlignment newChType)) |> Map.ofList

            let newKind = {SequenceOf.child=newChType; acnProperties   = acnProperties; cons = cons; withcons = wcons;minSize=minSize; maxSize =maxSize; uperMaxSizeInBits = uperMaxSizeInBits; uperMinSizeInBits=uperMinSizeInBits; acnEncodingClass = acnEncodingClass;  acnMinSizeInBits = acnMinSizeInBits; acnMaxSizeInBits=acnMaxSizeInBits; acnArgs=acnArgsSubsted; typeDef=typeDef; definitionOrRef=definitionOrRef; maxAlignment=maxAlignment}
            SequenceOf newKind, us2
        | Asn1Ast.Sequence children ->
            let childrenNameConstraints = allCons |> List.choose(fun c -> match c with Asn1Ast.WithComponentsConstraint (_,w) -> Some w| _ -> None) |> List.collect id
            let myVisibleConstraints = refTypeCons@t.Constraints
            let myNonVisibleConstraints = withCons

            let cons =  myVisibleConstraints|> List.collect fixConstraint |> List.map (ConstraintsMapping.getSeqConstraint asn1 t children)
            let wcons = myNonVisibleConstraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getSeqConstraint asn1 t children)

            let typeDef, us1 = getSequenceTypeDefinition tfdArg us

            let mergeChild (cc:ChildSpec option) (c:Asn1Ast.ChildInfo) (us:Asn1AcnMergeState)  =
                let childNamedConstraints = childrenNameConstraints |> List.filter(fun x -> x.Name = c.Name)
                let childWithCons = childNamedConstraints |> List.choose(fun nc -> nc.Constraint)
                let asn1OptionalityFromWithComponents =
                    childNamedConstraints |>
                    List.choose(fun nc ->
                        match nc.Mark with
                        | Asn1Ast.NoMark            -> None
                        | Asn1Ast.MarkPresent       -> Some AlwaysPresent
                        | Asn1Ast.MarkAbsent        -> Some AlwaysAbsent
                        | Asn1Ast.MarkOptional      -> Some (Optional ({Optional.defaultValue = None; acnPresentWhen= None})) ) |>
                    Seq.distinct |> Seq.toList

                let newOptionality =
                    match c.Optionality with
                    | None  ->
                        match asn1OptionalityFromWithComponents with
                        | []  -> ()
                        | _   -> raise(SemanticError(c.Name.Location, (sprintf "component %s is not optional to apply ALWAYS PRESENT or ALWAYS ABSENT constraints" c.Name.Value)))
                        None
                    | Some Asn1Ast.AlwaysAbsent  ->
                        match asn1OptionalityFromWithComponents with
                        | []          -> Some AlwaysAbsent
                        | newOpt::_   -> Some newOpt
                    | Some Asn1Ast.AlwaysPresent  ->
                        match asn1OptionalityFromWithComponents with
                        | []  -> Some AlwaysPresent
                        | newOpt::_   -> Some newOpt
                    | Some (Asn1Ast.Optional opt) ->
                        match asn1OptionalityFromWithComponents with
                        | []
                        | (Optional _)::_   ->
                            Some (Optional {Optional.defaultValue = opt.defaultValue |> Option.map (ValuesMapping.mapValue asn1 c.Type) ; acnPresentWhen = None})
                        | x::_              -> Some x

                let newOptionality =
                    let acnPresentWhenConditions =
                        match cc with
                        | None      -> []
                        | Some cc   ->
                            // Cycle pw3 (review r1 finding 2): a reference site's spec is merged with its type
                            // assignment's (mergeAcnEncodingSpecs), so a component can get a present-when field from one
                            // and a present-when expression from the other; the field was used and the expression
                            // ignored, never judged (Issue 445 `(3)` passed). One spec alone takes one present-when.
                            match cc.childEncodingSpec.acnProperties |> List.exists (fun p -> match p with PRESENT_WHEN _ -> true | _ -> false),
                                  cc.childEncodingSpec.acnProperties |> List.tryPick (fun p -> match p with PRESENT_WHEN_EXP e -> Some e | _ -> None) with
                            | true, Some e  ->
                                raise(SemanticError(acnExpressionLocation e, sprintf "component '%s' gets a present-when field from one specification and a present-when expression from another (a reference site and its type assignment); only the field would be used: keep one form" cc.name.Value))
                            | true, None | false, Some _ | false, None -> ()
                            match tryGetProp cc.childEncodingSpec.acnProperties (fun x -> match x with PRESENT_WHEN e -> Some e | _ -> None) with
                            | None      ->
                                match tryGetProp cc.childEncodingSpec.acnProperties (fun x -> match x with PRESENT_WHEN_EXP e -> Some e | _ -> None) with
                                | None  -> []
                                | Some acnExp -> [PresenceWhenBoolExpression acnExp]
                            | Some lst  ->
                                lst |>
                                List.iter( fun gp ->
                                    match gp with
                                    | GP_PresenceBool l -> ()
                                    | GP_PresenceInt (l,v,_) ->
                                        let errMsg = sprintf "expecting a single boolean ACN field, or single ACN boolean parameter or a boolean expression composed by ASN.1 fields. The present-when attribute in the form %s==%A can be used only in choice alternatives" l.AsString v.Value
                                        raise(SemanticError(l.location, errMsg))
                                    | GP_PresenceStr (l,s) ->
                                        let errMsg = sprintf "expecting a single boolean ACN field, or single ACN boolean parameter or a boolean expression composed by ASN.1 fields. The present-when attribute in the form %s==%s can be used only in choice alternatives" l.AsString s.Value
                                        raise(SemanticError(l.location, errMsg))         )
                                // cycle i399 (N5): the list form takes one boolean field; before, `present-when f g`
                                // used f only and ignored the rest. ACN fields cannot be operands of an expression, so
                                // the message does not offer `(f and g)` (review F5)
                                match lst with
                                | _::GP_PresenceBool l2::_ ->
                                    raise(SemanticError(l2.location, sprintf "OPTIONAL component '%s' takes one boolean field (present-when f), not a list of fields; to combine conditions write one expression in parentheses over non-optional ASN.1 components of this SEQUENCE (ACN fields cannot be used in an expression)" cc.name.Value))
                                // not reachable: the List.iter above rejects every 'f == v' condition of the list
                                | _::(GP_PresenceInt _ | GP_PresenceStr _)::_ ->
                                    raise(BugErrorException "present-when list of an OPTIONAL component: 'f == v' conditions are rejected above")
                                | [] | [_] -> ()
                                lst |> List.choose(fun gp -> match gp with GP_PresenceBool l -> Some (PresenceWhenBool l) | _ -> None)
                    let checkForPresentWhenConditions () =
                        match acnPresentWhenConditions with
                        | []    -> ()
                        | _     -> raise(SemanticError(cc.Value.name.Location, (sprintf "present-when attribute cannot be applied here since component %s is not optional" cc.Value.name.Value)))

                    match newOptionality with
                    | None
                    | Some AlwaysAbsent
                    | Some AlwaysPresent  ->
                        checkForPresentWhenConditions ()
                        newOptionality
                    | Some (Optional opt)   ->
                        let acnPresentWhen =
                            match acnPresentWhenConditions with
                            | []        -> None
                            | x::_      -> Some x
                        Some (Optional {Optional.defaultValue = opt.defaultValue ; acnPresentWhen = acnPresentWhen})

                let isOptional =
                    match newOptionality with
                    | None  -> false
                    | Some AlwaysAbsent
                    | Some (Optional _)
                    | Some AlwaysPresent -> true

                match cc with
                | None      ->
                    let newChild, us1 = mergeType asn1 acn typeIdsSet lms m c.Type (curPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (typeDefPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (enmItemTypeDefPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (acnSpecOfComponent c.Type None) None [] childWithCons [] acnParamSubst [] None None referencedBy caller us
                    Asn1Child ({Asn1Child.Name = c.Name; _c_name = c.c_name; _scala_name = c.scala_name; _python_name = c.python_name; _ada_name = c.ada_name; _rust_name = c.rust_name; Type = newChild; Optionality = newOptionality; asn1Comments = c.Comments |> Seq.toList; acnComments=[]}), us1
                | Some cc   ->
                    match cc.asn1Type with
                    | None  ->
                        let newChild, us1 = mergeType asn1 acn typeIdsSet lms m c.Type (curPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (typeDefPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (enmItemTypeDefPath@[SEQ_CHILD (c.Name.Value, isOptional)]) (acnSpecOfComponent c.Type (Some cc.childEncodingSpec)) None [] childWithCons cc.argumentList acnParamSubst [] None None referencedBy caller us
                        Asn1Child ({Asn1Child.Name = c.Name; _c_name = c.c_name; _scala_name = c.scala_name; _python_name = c.python_name; _ada_name = c.ada_name; _rust_name = c.rust_name; Type = newChild; Optionality = newOptionality; asn1Comments = c.Comments |> Seq.toList; acnComments = cc.comments}), us1
                    | Some xx  ->
                        let newType, us1 = mapAcnParamTypeToAcnAcnInsertedType asn1 lms acn xx cc.childEncodingSpec.acnProperties  (curPath@[SEQ_CHILD (c.Name.Value, isOptional)]) us |> checkMappingFunctionOfInsertedField lms xx cc.childEncodingSpec.acnProperties (ReferenceToType(curPath@[SEQ_CHILD (c.Name.Value, isOptional)]))
                        rejectChildSpecOfInsertedField cc
                        let id = ReferenceToType(curPath@[SEQ_CHILD (c.Name.Value, isOptional)])
                        let c_name = getAcnDeterminantName id
                        AcnChild({AcnChild.Name = c.Name; c_name = c_name; rust_name = c_name; id = id; Type = newType; Comments = cc.comments |> Seq.toArray}), us1

            let mergedChildren, chus =
                match acnType with
                | None            -> children |> foldMap (fun st ch -> mergeChild None ch st ) us1
                | Some acnEncSpec ->
                    match acnEncSpec.children with
                    | []            -> children |> foldMap (fun st ch -> mergeChild None ch st) us1
                    | acnChildren   ->
                        // MAKE SURE ACN CHILDREN ARE SUPERSET OF ASN1 CHILDREN !!!!!
                        children |> List.filter(fun c -> not (acnChildren |> List.exists(fun c2 -> c2.name = c.Name))) |> List.iter(fun c -> raise(SemanticError(acnEncSpec.loc, (sprintf "No ACN encoding specification was provided for component %s" c.Name.Value)))  )
                        //detect acn inserted children which already defined in ASN.1
                        acnChildren |>
                        List.choose(fun c -> match c.asn1Type with None -> None | Some pt -> (Some (c,pt))) |>
                        List.choose(fun (acnC,pt) ->
                            match children |> List.tryFind(fun asn1C -> asn1C.Name = acnC.name) with
                            | None -> None
                            | Some asn1C -> Some (asn1C, acnC, pt)) |>
                        List.iter(fun (asn1C, acnC, pt) ->
                            raise(SemanticError(acnC.name.Location, (sprintf "Component '%s' cannot be defined as an ACN inserted field. Remove the type '%s' from the ACN file or remove th component from the ANS.1 file" acnC.name.Value (pt.ToString()))))
                        )

                        acnChildren |>
                        foldMap(fun st acnChild ->
                            match children |> Seq.tryFind (fun a -> a.Name = acnChild.name) with
                            | Some x -> mergeChild (Some acnChild) x st
                            | None   ->
                                match acnChild.asn1Type with
                                | Some xx ->
                                    let newType, nest = mapAcnParamTypeToAcnAcnInsertedType asn1 lms acn xx acnChild.childEncodingSpec.acnProperties (curPath@[SEQ_CHILD (acnChild.name.Value, false)]) st |> checkMappingFunctionOfInsertedField lms xx acnChild.childEncodingSpec.acnProperties (ReferenceToType(curPath@[SEQ_CHILD (acnChild.name.Value, false)]))
                                    rejectChildSpecOfInsertedField acnChild
                                    let id = ReferenceToType(curPath@[SEQ_CHILD (acnChild.name.Value, false)])
                                    let c_name = getAcnDeterminantName id
                                    AcnChild({AcnChild.Name = acnChild.name; id = id; c_name = c_name; rust_name = c_name; Type = newType; Comments = acnChild.comments |> Seq.toArray}), nest
                                | None ->
                                    raise(SemanticError(acnChild.name.Location, (sprintf "invalid name %s" acnChild.name.Value)))) us1

            let uperBitMaskSize      = children |> Seq.filter(fun c -> c.Optionality.IsSome) |> Seq.length |> BigInteger
            let asn1Children     = mergedChildren |> List.choose(fun c -> match c with Asn1Child c -> Some c | AcnChild _ -> None)
            let uperMaxChildrenSize  = asn1Children |> List.map(fun x -> x.Type.uperMaxSizeInBits) |> Seq.sum
            let uperMinChildrenSize  = asn1Children |> List.filter(fun x -> x.Optionality.IsNone) |> List.map(fun x -> x.Type.uperMinSizeInBits) |> Seq.sum

            let alignment = tryGetProp combinedProperties (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
            let acnBitMaskSize =
                mergedChildren |>
                List.filter(fun c ->
                    match c.Optionality with
                    | Some AlwaysAbsent                                 -> false
                    | Some (Optional p) when p.acnPresentWhen.IsNone    -> true
                    | _                                                 -> false) |> Seq.length |> BigInteger
            let minChildrenSize =
                mergedChildren |>
                List.map(fun c ->
                    match c.Optionality with
                    | Some (Optional _) -> 0I
                    | _                 -> c.acnMinSizeInBits) |> Seq.sum
            let maxChildrenSize = mergedChildren |> List.map(fun c -> c.acnMaxSizeInBits) |> Seq.sum
            let acnMaxSizeInBits = acnBitMaskSize + maxChildrenSize + AcnEncodingClasses.getAlignmentSize alignment
            let acnMinSizeInBits = acnBitMaskSize + minChildrenSize
            let acnProperties =
                {
                    SequenceAcnProperties.postEncodingFunction = tryGetProp combinedProperties (fun x -> match x with POST_ENCODING_FUNCTION (md,fn) -> Some (PostEncodingFunction (md,fn)) | _ -> None);
                    preDecodingFunction = tryGetProp combinedProperties (fun x -> match x with PRE_DECODING_FUNCTION (md,fn) -> Some (PreDecodingFunction (md,fn)) | _ -> None)
                }
            (match lms |> List.exists (fun (l,_) -> l = Python), acnProperties.postEncodingFunction, acnProperties.preDecodingFunction with
             | true, Some (PostEncodingFunction (_, fn)), _
             | true, None, Some (PreDecodingFunction (_, fn))   -> raise(SemanticError(fn.Location, "Acn properties 'post-encoding-function' and 'post-decoding-validator' are not supported for Python"))
             | true, None, None | false, _, _                   -> ())

            let acnArgsSubsted = substAcnArgs acnParamSubst acnArgs

            let childrenAlignemts = mergedChildren |> List.map(fun c -> match c with Asn1Child c -> c.Type.maxAlignment | AcnChild c -> c.Type.acnAlignment)
            let maxAlignment = maxAlignmentOf (alignment::childrenAlignemts)

            let definitionOrRef = 
                lms |> List.map(fun (l,lm) ->
                   let acnAlignment     = tryGetProp combinedProperties (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
                   (l, DAstTypeDefinition.createSequence_u asn1.args lm typeDef (ReferenceToType curPath) acnAlignment maxAlignment acnProperties acnMinSizeInBits acnMaxSizeInBits mergedChildren)) |> Map.ofList

            Sequence ({Sequence.children = mergedChildren;  acnProperties=acnProperties;  cons=cons; withcons = wcons;uperMaxSizeInBits=uperBitMaskSize+uperMaxChildrenSize; uperMinSizeInBits=uperBitMaskSize+uperMinChildrenSize;acnMaxSizeInBits=acnMaxSizeInBits;acnMinSizeInBits=acnMinSizeInBits; acnArgs=acnArgsSubsted; typeDef=typeDef; definitionOrRef=definitionOrRef; maxAlignment=maxAlignment}), chus
        | Asn1Ast.Choice children ->
            // q/issues.md Issue 246: the named constraints (alternative marks, constraints on an alternative) and the
            // permitted alternatives come from every constraint that applies to the CHOICE (allCons), incl. those an outer
            // WITH COMPONENT(S) pushes down (withCons), as in the SEQUENCE and SEQUENCE OF branches. Before, only
            // t.Constraints@refTypeCons were read, so `In (WITH COMPONENTS {..., c (WITH COMPONENTS {x ABSENT})})` kept
            // the ACN index over all alternatives of c, and init / the automatic test values ignored the nested
            // constraint. The pushed form is now merged exactly as the alias form `c ChAbs` with
            // `ChAbs ::= Ch (WITH COMPONENTS {x ABSENT})` (ACN wire change, approved); ACN properties that conflict with
            // the narrowed sizes are user errors, as for the alias form (no fallback: the encoding of a type depends
            // only on the type and its ACN, not on the types compiled with it).
            let childrenNameConstraints = allCons |> List.choose(fun c -> match c with Asn1Ast.WithComponentsConstraint (_,w) -> Some w| _ -> None) |> List.collect id
            let myVisibleConstraints = t.Constraints@refTypeCons
            let myNonVisibleConstraints = withCons

            let cons =  myVisibleConstraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getChoiceConstraint asn1 t children)
            let wcons = myNonVisibleConstraints |> List.collect fixConstraint |> List.map (ConstraintsMapping.getChoiceConstraint asn1 t children)
            let typeDef, us1a = getChoiceTypeDefinition tfdArg us
            // -renamePolicy 3: the present-when names carry the name of the type whose typedef
            // defines the selection enum, i.e. the CHOICE at the end of the chain of referenced
            // subtypes (NumericValue ::= DataValue (...) uses DataValue_..._PRESENT), also when the
            // CHOICE is used through a reference (typedef kind Reference2OtherType, whose typeName
            // is the subtype's). An inline CHOICE (path below a type assignment) has its own enum.
            let presentWhenTypeName, us1 =
                match asn1.args.renamePolicy with
                | AlwaysPrefixTypeName ->
                    let activeLang =
                        match asn1.args.targetLanguages  with
                        | x1::_ -> x1
                        | []    -> C
                    let rec definingTas (md:StringLoc) (ts:StringLoc) =
                        let tas = asn1.GetModuleByName(md).GetTypeAssignmentByName ts asn1
                        match tas.Type.Kind with
                        | Asn1Ast.ReferenceType rf  -> definingTas rf.modName rf.tasName
                        | _                         -> md, ts
                    let typeName0, ns =
                        match enmItemTypeDefPath with   // follows a reference also when it has constraints (Issue 547)
                        | [MD md; TA ts] ->
                            let dm, dt = definingTas (StringLoc.ByValue md) (StringLoc.ByValue ts)
                            let ib = asn1.args.blm |> List.find (fun (l1,_) -> l1 = activeLang) |> snd
                            let def, ns = registerChoiceTypeDefinition us1a (activeLang, ib) (ReferenceToType [MD dm.Value; TA dt.Value]) FEI_NewTypeDefinition
                            def.typeName, ns
                        | _ -> typeDef.[activeLang].typeName, us1a
                    Some (removeTypePrefix asn1.args.TypePrefix typeName0), ns
                | _ -> None, us1a

            // Determine, from the subtype's WITH COMPONENTS constraints, which choice alternatives are
            // allowed to be present. Returns None when the constraints place no restriction on the
            // selected alternative, or Some <set of permitted alternative names> otherwise.
            // Unions/intersections are handled so that e.g.
            //   DataValue (WITH COMPONENTS {a PRESENT} | WITH COMPONENTS {b PRESENT})
            // yields {a; b}, marking every other alternative as ALWAYS ABSENT. This keeps the
            // optionality marking consistent with the generated constraint validation, so the
            // automatic test-case generator never instantiates a forbidden alternative.
            let allAlternativeNames = children |> List.map(fun c -> c.Name.Value) |> Set.ofList
            let rec allowedAlternatives (con:Asn1Ast.Asn1Constraint) : Set<string> option =
                match con with
                | Asn1Ast.WithComponentsConstraint (_, ncs) ->
                    let present = ncs |> List.choose(fun n -> match n.Mark with Asn1Ast.MarkPresent -> Some n.Name.Value | _ -> None) |> Set.ofList
                    let absent  = ncs |> List.choose(fun n -> match n.Mark with Asn1Ast.MarkAbsent  -> Some n.Name.Value | _ -> None) |> Set.ofList
                    if not (Set.isEmpty present) then Some present
                    elif not (Set.isEmpty absent) then Some (Set.difference allAlternativeNames absent)
                    else None
                | Asn1Ast.UnionConstraint (_, c1, c2, _) ->
                    match allowedAlternatives c1, allowedAlternatives c2 with
                    | Some s1, Some s2  -> Some (Set.union s1 s2)
                    | _                 -> None
                | Asn1Ast.IntersectionConstraint (_, c1, c2) ->
                    match allowedAlternatives c1, allowedAlternatives c2 with
                    | Some s1, Some s2  -> Some (Set.intersect s1 s2)
                    | Some s, None
                    | None, Some s      -> Some s
                    | None, None        -> None
                | Asn1Ast.RootConstraint (_, c1)        -> allowedAlternatives c1
                | Asn1Ast.RootConstraint2 (_, c1, c2)   ->
                    match allowedAlternatives c1, allowedAlternatives c2 with
                    | Some s1, Some s2  -> Some (Set.union s1 s2)
                    | _                 -> None
                | _                                     -> None
            let permittedAlternatives =
                match allCons |> List.choose allowedAlternatives with
                | []    -> None
                | sets  -> Some (sets |> List.reduce Set.intersect)

            // Optionality derived purely from the (possibly unioned) WITH COMPONENTS constraints:
            // an alternative outside the permitted set is ALWAYS ABSENT; if exactly one alternative
            // is permitted it is ALWAYS PRESENT; otherwise it carries no constraint-driven marking.
            let optionalityWith (permitted:Set<string> option) (c:Asn1Ast.ChildInfo) =
                let constraintOptionality =
                    match permitted with
                    | None         -> None
                    | Some allowed ->
                        if not (Set.contains c.Name.Value allowed) then Some ChoiceAlwaysAbsent
                        elif Set.count allowed = 1            then Some ChoiceAlwaysPresent
                        else None
                match c.Optionality with
                | None
                | Some (Asn1Ast.Optional _)     -> constraintOptionality
                | Some Asn1Ast.AlwaysAbsent     -> Some ChoiceAlwaysAbsent
                | Some Asn1Ast.AlwaysPresent    ->
                    match constraintOptionality with
                    | Some ChoiceAlwaysAbsent   -> Some ChoiceAlwaysAbsent
                    | _                         -> Some ChoiceAlwaysPresent

            let mergeChild (cc:ChildSpec option) (c:Asn1Ast.ChildInfo) (us:Asn1AcnMergeState) =
                let childNamedConstraints = childrenNameConstraints |> List.filter(fun x -> x.Name = c.Name)
                let childWithCons = childNamedConstraints |> List.choose(fun nc -> nc.Constraint)
                let newOptionality = optionalityWith permittedAlternatives c

                // cycle i399 (Issue 406, George 2026-12-14: option A): a CHOICE alternative takes only conditions
                // 'f == v' (the list form read below); an expression or a boolean field there was parsed and ignored
                // (the ordinary CHOICE index was encoded), so it is an error (h1 rejected only a HEX / BIT literal in
                // an expression). Every property is checked, so a valid list cannot hide one.
                match cc with
                | None      -> ()
                | Some cc   ->
                    cc.childEncodingSpec.acnProperties |> List.iter (fun p ->
                        match p with
                        | PRESENT_WHEN_EXP e ->
                            // review F4: `present-when d == -1` is read as an expression (the 'f == v' form takes an
                            // unsigned number), so the user wrote the form the general message asks for
                            match negatedLiteral e with
                            | Some v ->
                                raise (SemanticError (v.Location, sprintf "a negative value cannot be written in a present-when condition of CHOICE alternative '%s': the form field == value takes an unsigned number (with a minus sign the condition is read as an expression, which an alternative does not take); declare an ACN constant, e.g. CONSTANT NEG ::= -%A, and write present-when d == NEG" c.Name.Value v.Value))
                            | None ->
                                raise (SemanticError (acnExpressionLocation e, sprintf "a present-when expression cannot be used on CHOICE alternative '%s': an alternative takes conditions of the form field == value, written without parentheses (e.g. present-when d == 1; several conditions separated by spaces must all hold). Expressions are supported only on OPTIONAL SEQUENCE components" c.Name.Value))
                        | PRESENT_WHEN conds ->
                            conds |> List.iter (fun gp ->
                                match gp with
                                | GP_PresenceBool rp -> raise (SemanticError (rp.location, sprintf "'present-when %s' (a boolean field) cannot be used on CHOICE alternative '%s': an alternative takes conditions of the form field == value (e.g. present-when d == 1). A boolean present-when is supported only on OPTIONAL SEQUENCE components" rp.AsString c.Name.Value))
                                | GP_PresenceInt _ | GP_PresenceStr _ -> ())
                        | ENCODING _ | SIZE _ | ALIGNTONEXT _ | ENCODE_VALUES | SAVE_POSITION | TRUE_VALUE _ | FALSE_VALUE _ | PATTERN _
                        | CHOICE_DETERMINANT _ | ENDIANNESS _ | ENUM_SET_VALUE _ | TERMINATION_PATTERN _ | MAPPING_FUNCTION _
                        | POST_ENCODING_FUNCTION _ | PRE_DECODING_FUNCTION _ -> ())
                let acnPresentWhenConditions =
                    match cc with
                    | None      -> []
                    | Some cc   ->
                        match tryGetProp cc.childEncodingSpec.acnProperties (fun x -> match x with PRESENT_WHEN e -> Some e | _ -> None) with
                        | None      -> []
                        | Some lst  ->
                            lst |>
                            List.choose(fun gp ->
                                match gp with
                                | GP_PresenceInt (p,v,n) -> Some (PresenceInt (p,v,n))
                                | GP_PresenceStr (p,v) -> Some (PresenceStr (p,v))
                                | GP_PresenceBool _    -> None)    // rejected above (Issue 406)

                let present_when_name =
                    match presentWhenTypeName with
                    | Some tpName   -> tpName + "_" + c.present_when_name
                    | None          -> c.present_when_name

                match cc with
                | None      ->
                    let newChild, us1 = mergeType asn1 acn typeIdsSet lms m c.Type (curPath@[CH_CHILD (c.Name.Value, present_when_name, "")]) (enmItemTypeDefPath@[CH_CHILD (c.Name.Value, present_when_name, "")]) (typeDefPath@[CH_CHILD (c.Name.Value, present_when_name, "")]) (acnSpecOfComponent c.Type None) None [] childWithCons [] acnParamSubst [] None  None  referencedBy caller us
                    {ChChildInfo.Name = c.Name; _c_name = c.c_name; _scala_name = c.scala_name; _python_name = c.python_name; _ada_name = c.ada_name; _rust_name = c.rust_name; Type = newChild; acnPresentWhenConditions = acnPresentWhenConditions; asn1Comments = c.Comments|> Seq.toList; acnComments = []; present_when_name = present_when_name; Optionality = newOptionality}, us1
                | Some cc   ->
                    let enumClassName =
                        match us.args.targetLanguages with
                        | Scala::x -> typeDef[Scala].typeName
                        | _ -> ""
                    let newChild, us1 = mergeType asn1 acn typeIdsSet lms m c.Type (curPath@[CH_CHILD (c.Name.Value, present_when_name, enumClassName)]) (typeDefPath@[CH_CHILD (c.Name.Value, present_when_name, enumClassName)]) (enmItemTypeDefPath@[CH_CHILD (c.Name.Value, present_when_name, enumClassName)]) (acnSpecOfComponent c.Type (Some cc.childEncodingSpec)) None [] childWithCons cc.argumentList acnParamSubst [] None  None referencedBy caller us
                    {ChChildInfo.Name = c.Name; _c_name = c.c_name; _scala_name = c.scala_name; _python_name = c.python_name; _ada_name = c.ada_name; _rust_name = c.rust_name; Type  = newChild; acnPresentWhenConditions = acnPresentWhenConditions; asn1Comments = c.Comments |> Seq.toList; acnComments = cc.comments ; present_when_name = present_when_name; Optionality = newOptionality}, us1
            let mergedChildren, chus =
                match acnType with
                | None            -> children |> foldMap (fun st ch -> mergeChild None ch st) us1
                | Some acnEncSpec ->
                    match acnEncSpec.children with
                    | []            -> children |> foldMap (fun st ch -> mergeChild None ch st) us1
                    | acnChildren   ->
                        // MAKE SURE ACN CHILDREN ARE THE SAME OF ASN1 CHILDREN !!!!!
                        let invalidAcnChildren =
                            acnChildren |> List.filter(fun acnChild -> not (children |> List.exists (fun asn1Child -> acnChild.name.Value = asn1Child.Name.Value)) )
                        match invalidAcnChildren with
                        | []    -> ()
                        | acnChild::_     -> raise(SemanticError(acnChild.name.Location, (sprintf "unexpected child name '%s'" acnChild.name.Value)))

                        children |>
                        foldMap(fun st asn1Child ->
                            match acnChildren |> Seq.tryFind(fun a -> a.name.Value = asn1Child.Name.Value) with
                            | Some acnChild -> mergeChild (Some acnChild) asn1Child st
                            | None          -> mergeChild None asn1Child st) us1

            // q/issues.md Issue 241: a CHOICE whose constraints make every alternative ALWAYS ABSENT has no valid
            // value; the ACN backend crashed on it (empty list of encoded alternatives). Reported at the first named
            // constraint that marks an alternative ABSENT, else PRESENT (two PRESENT marks that intersect to nothing),
            // else at the type. The same for constraints an outer WITH COMPONENT(S) pushes down (Issue 246): the alias
            // form of the pushed constraint is this error too.
            match mergedChildren |> List.forall(fun x -> x.Optionality = Some ChoiceAlwaysAbsent) with
            | false -> ()
            | true  ->
                let rec marks (mark:Asn1Ast.NamedConstraintMark) (con:Asn1Ast.Asn1Constraint) : StringLoc list =
                    match con with
                    | Asn1Ast.WithComponentsConstraint (_, ncs) -> ncs |> List.filter(fun n -> n.Mark = mark) |> List.map(fun n -> n.Name)
                    | Asn1Ast.UnionConstraint (_, c1, c2, _)
                    | Asn1Ast.IntersectionConstraint (_, c1, c2)
                    | Asn1Ast.RootConstraint2 (_, c1, c2)   -> marks mark c1 @ marks mark c2
                    | Asn1Ast.RootConstraint (_, c1)        -> marks mark c1
                    | _                                     -> []
                let errLoc =
                    match allCons |> List.collect (marks Asn1Ast.MarkAbsent), allCons |> List.collect (marks Asn1Ast.MarkPresent) with
                    | n::_, _
                    | [], n::_  -> n.Location
                    | [], []    -> t.Location
                raise(SemanticError(errLoc, choiceAllAbsentMsg))

            let alwaysPresentChildren = mergedChildren |> List.filter(fun x -> x.Optionality = Some (ChoiceAlwaysPresent))
            match alwaysPresentChildren with
            | []        -> ()
            | x1::[]    -> ()
            | _         -> raise(SemanticError(t.Location,"Only one alternative can be marked as ALWAYS PRESENT"))

            let acnProperties =
                {ChoiceAcnProperties.enumDeterminant = tryGetProp combinedProperties (fun x -> match x with CHOICE_DETERMINANT e -> Some e | _ -> None)}
            let acnLoc = acnType |> Option.map (fun z -> z.loc)
            let indexSize = GetChoiceUperDeterminantLengthInBits(BigInteger(Seq.length children))
            let minChildSize = mergedChildren  |> List.map(fun x -> x.Type.uperMinSizeInBits) |> Seq.min
            let maxChildSize = mergedChildren  |> List.map(fun x -> x.Type.uperMaxSizeInBits) |> Seq.max

            let acnMinSizeInBits, acnMaxSizeInBits = AcnEncodingClasses.GetChoiceEncodingClass  mergedChildren alignment t.Location acnProperties
            // q/issues.md Issue 141: --acn-v2 encodes a CHOICE whose own parameter sizes OCTET STRING CONTAINING
            // alternatives as one region padded to whole octets from its start (choiceContainingRegion); the CHOICE's
            // sizes (and so every enclosing REQUIRED_BITS, the Ada contracts and stream sizes, the ICD) count the padding.
            // Before, they counted the CHOICE's bits: the C encoder of a maximal value wrote one octet past a buffer of
            // REQUIRED_BYTES, Ada encoder postconditions failed. The alignment of the CHOICE is inside the region.
            // Legacy has no such region (it rejects the shape).
            let containingRegion =
                match asn1.args.acnDeferred with
                | true  -> choiceContainingRegion acnParameters mergedChildren |> Option.map (fun (prm, kind) -> prm.name, kind)
                | false -> None
            let acnMinSizeInBits, acnMaxSizeInBits =
                match containingRegion with
                | Some (_, ContainedInOctString) -> ((acnMinSizeInBits + 7I) / 8I) * 8I, ((acnMaxSizeInBits + 7I) / 8I) * 8I
                | Some (_, ContainedInBitString)
                | None -> acnMinSizeInBits, acnMaxSizeInBits
            // q/issues.md Issue 246 (i246a R2): this CHOICE has 0 ACN bits only because of the constraints an outer WITH
            // COMPONENT(S) pushes into it (the alternatives' optionality from its own constraints gives it more bits).
            // Legacy CONTAINING rejects such contents (AcnReference); a CHOICE that is 0 bits by itself keeps master's code.
            let pushMadeZeroBits =
                match acnMaxSizeInBits = 0I with
                | false -> false
                | true  ->
                    let ownPermitted =
                        match t.Constraints@refTypeCons |> List.choose allowedAlternatives with
                        | []    -> None
                        | sets  -> Some (sets |> List.reduce Set.intersect)
                    let ownOptionalityChildren =
                        mergedChildren |> List.map (fun mc ->
                            match children |> List.tryFind (fun c -> c.Name.Value = mc.Name.Value) with
                            | Some c -> {mc with Optionality = optionalityWith ownPermitted c}
                            | None   -> mc)
                    match ownOptionalityChildren |> List.forall (fun x -> x.Optionality = Some ChoiceAlwaysAbsent) with
                    | true  -> false
                    | false ->
                        let _, ownMax = AcnEncodingClasses.GetChoiceEncodingClass ownOptionalityChildren alignment t.Location acnProperties
                        ownMax > 0I
            // TODO: Voir si cela ne prove pas de dup? + SequenceOf
            // let detArg = acnType |> Option.bind (fun acnType -> acnType.acnProperties |> List.tryFindMap (fun prop ->
            //     match prop with
            //     | CHOICE_DETERMINANT det -> Some det
            //     | _ -> None))
            // let detArgSubsted = detArg |> Option.map (fun detArg -> substAcnArg acnParamSubst detArg)
            let allAcnArgsSubsted = substAcnArgs acnParamSubst acnArgs

            let childrenAlignemts = mergedChildren |> List.map(fun c -> c.Type.maxAlignment)
            let maxAlignment = maxAlignmentOf (alignment::childrenAlignemts)

            let definitionOrRef = 
                lms |> List.map(fun (l,lm) ->
                   let acnAlignment     = tryGetProp combinedProperties (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
                   (l, DAstTypeDefinition.createChoice_u asn1.args typeIdsSet lm typeDef (ReferenceToType curPath)  acnProperties acnAlignment maxAlignment acnMinSizeInBits acnMaxSizeInBits mergedChildren)) |> Map.ofList

            Choice ({Choice.children = mergedChildren; acnProperties = acnProperties; cons=cons; withcons = wcons;
                uperMaxSizeInBits=indexSize+maxChildSize; uperMinSizeInBits=indexSize+minChildSize; acnMinSizeInBits =acnMinSizeInBits;
                acnMaxSizeInBits=acnMaxSizeInBits; (*acnParameters = acnParameters;*) acnArgs = allAcnArgsSubsted; acnLoc = acnLoc; typeDef=typeDef; definitionOrRef=definitionOrRef; maxAlignment=maxAlignment; containingRegion=containingRegion; pushMadeZeroBits=pushMadeZeroBits}), chus

        | Asn1Ast.ReferenceType rf    ->
            let acnArguments = acnArgs
            let oldBaseType  = Asn1Ast.GetBaseTypeByName rf.modName rf.tasName asn1
            let withCompCons = withCons
            let restCons = t.Constraints@refTypeCons
            let acnTypeAssign = tryFindAcnTypeByName rf.modName rf.tasName acn
            let baseTypeAcnParams =
                match acnTypeAssign with
                | None      -> []
                | Some x    -> x.acnParameters

            if not (baseTypeAcnParams.Length = acnArgs.Length) then
                let errMsg = sprintf "ACN parameters and arguments do not match. Expected %d parameters but got %d arguments. Reftype is %s" baseTypeAcnParams.Length acnArgs.Length rf.tasName.Value
                raise(SemanticError(rf.tasName.Location, errMsg))

            let baseTypeAcnEncSpec = acnSpecOfTas asn1 rf.modName rf.tasName
            let acnTypeForMerge =
                //The properties of the octet / bit string of a CONTAINING stay with it (containerOwnsProperty); the rest describe the contents.
                match rf.refEnc, acnType with
                | Some _, Some ts   -> Some {ts with acnProperties = ts.acnProperties |> List.filter (containerOwnsProperty >> not)}
                | Some _, None | None, _    -> acnType
            let hasWithComponents = t.Constraints@refTypeCons |> Seq.exists(fun c -> match c with Asn1Ast.WithComponentConstraint _ -> true | Asn1Ast.WithComponentsConstraint _ -> true | _ -> false)
            let mergedAcnEncSpec =
                //if a reference type has a component constraint (i.e. it is actually a SEQUENCE, CHOICE or SEQUENCE OF) then we should not merge the ACN spec
                //We must take the the ACN specification only from this type and not the base type. The reason is that with the WITH COMPONENTS constraints you can
                //change the definition of the type (i.e. make child as always absent).
                match hasWithComponents with
                | true  -> acnTypeForMerge
                | false -> mergeAcnEncodingSpecs acnTypeForMerge baseTypeAcnEncSpec
            let hasAdditionalConstraints = restCons.Length > 0 || withCompCons.Length > 0
            let inheritanceInfo = (Some {InheritanceInfo.modName = rf.modName.Value; tasName = rf.tasName.Value; hasAdditionalConstraints=hasAdditionalConstraints})

            //The current type definition path changes to this referenced type path, if this referenced type has no constraints (with component constraints are ignored),
            //neither here nor at the links of the chain before it (restCons): in `a Al (SIZE(1..3))`, `Al ::= Str`, the second link has none, but the type
            //of the component stays a subtype (Issues 297, 538).
            //A value assignment has no type of its own: `v Os (SIZE(1)) ::= '00'H` is a value of Os (Issue 546)
            let newTypeDefPath =
                match (match curPath with [MD _; VA _] -> [] | _ -> restCons) |> List.choose(fun c -> match c with Asn1Ast.WithComponentConstraint _ -> None | Asn1Ast.WithComponentsConstraint _ -> None | _ -> Some c) with
                | []     -> [MD rf.modName.Value; TA rf.tasName.Value]
                | _      -> typeDefPath
            let newEnmItemTypeDefPath = [MD rf.modName.Value; TA rf.tasName.Value]

            //The referenced type is registered first, also when it comes later in the file: the names of its components start with its name (Issue 536)
            let us = getReferenceTypeDefinition asn1 t {tfdArg with curPath = newEnmItemTypeDefPath; typeDefPath = newEnmItemTypeDefPath; inheritInfo = None; typeAssignmentInfo = None} us |> snd
            let typeDef, us1 = getReferenceTypeDefinition asn1 t {tfdArg with typeDefPath = newTypeDefPath} us
            let hasChildren, hasAcnProps =
                match acnType with
                | None            -> false, false
                | Some acnEncSpec ->
                    let b1 = acnEncSpec.children.Length > 0
                    let b2 =acnEncSpec.acnProperties.Length>0
                    b1,b2

            let newSubst = 
                match baseTypeAcnParams.Length = acnArgs.Length with
                | true -> addAcnSubst acnParamSubst baseTypeAcnParams acnArgs
                | false -> acnParamSubst
            let refTypeAssignInfo = {TypeAssignmentInfo.modName = rf.modName.Value; tasName = rf.tasName.Value}
            let newReferencedBy = referencedBy @ [refTypeAssignInfo]
            let us1a = 
                match caller with
                | None  -> us1
                | Some caller ->
                    {us1 with allDependencies = (caller,refTypeAssignInfo)::us1.allDependencies }
            // the 'size' of a number, when only the OCTET / BIT STRING has one
            let endOfChain (_, _, t:Asn1Ast.Asn1Type, _) = t
            match rf.refEnc, acnTypeForMerge, (endOfChain (chainEndOf asn1 rf.modName rf.tasName)).Kind with
            | Some octOrBitStr, Some site, (Asn1Ast.Integer | Asn1Ast.Enumerated _) when combinedProperties |> List.exists (function SIZE _ -> true | _ -> false) ->
                let ofContents = mergeAcnEncodingSpecs (Some site) (effectiveTasEncodingSpec asn1 acn rf.modName rf.tasName) |> Option.map (fun s -> s.acnProperties) |> Option.defaultValue []
                match ofContents |> List.exists (function ENCODING _ -> true | _ -> false), ofContents |> List.exists (function SIZE _ -> true | _ -> false) with
                | true, false   -> raise (SemanticError (site.loc, sprintf "'size' is the size of the %s here, not of the number in it, whose own 'size' is missing: write it in the ACN specification of '%s', e.g. %s [encoding pos-int, size 16]" (fst (containerText octOrBitStr)) rf.tasName.Value rf.tasName.Value))
                | _             -> ()
            | _ -> ()
            let contents, us2 = mergeType asn1 acn typeIdsSet lms m oldBaseType curPath newTypeDefPath newEnmItemTypeDefPath mergedAcnEncSpec (Some t.Location) restCons withCompCons acnArgs newSubst baseTypeAcnParams inheritanceInfo typeAssignmentInfo newReferencedBy (Some refTypeAssignInfo) us1a
            let resolvedType, us2 =
                match rf.refEnc, tryGetProp combinedProperties (function SIZE s -> Some s | _ -> None) with
                | Some octOrBitStr, Some (GP_SizeDeterminant field)                         -> writtenInPlace contents, checkFormerElementCount octOrBitStr field rf.tasName contents us2
                | Some _, (Some (GP_Fixed _ | GP_NullTerminated | GP_Deduced) | None) | None, _   -> contents, us2
            let hasExtraConstrainsOrChildrenOrAcnArgs =
                let b1 = hasAdditionalConstraints || hasChildren || acnArguments.Length > 0 || hasAcnProps
                match resolvedType.Kind with
                | ReferenceType baseRef   -> b1 || baseRef.hasExtraConstrainsOrChildrenOrAcnArgs
                | _                       -> b1
            let us2 =
                // What changed is a reference that is encoded in place (also when only a later link of its chain is) and the length of a
                // CONTAINING (the size of everything inside). A link of a chain was checked at its start.
                match originalLocation.IsNone && (rf.refEnc.IsSome || (hasExtraConstrainsOrChildrenOrAcnArgs && not hasWithComponents)) && takesParameterisedSpec asn1 acn rf.refEnc.IsSome rf.modName rf.tasName with
                | true  -> warnParameterisedSpec rf.tasName.Location rf.tasName us2
                | false -> us2

            // q/issues.md Issue 135: the ACN specification of this CONTAINING changes the encoding of its contents
            // (DAstUtilFunctions.containingSiteSpecialised): children, or a property of the contents. acnTypeForMerge
            // has the container's ALIGNTONEXT already removed.
            let contentsSpecOverride =
                match rf.refEnc, acnTypeForMerge with
                | Some _, Some ts -> ts.children.Length > 0 || ts.acnProperties |> List.exists acnPropertyOfContents
                | Some _, None | None, _ -> false
            let refCons = mapAnyConstraint asn1 t t.Constraints

            let toByte sizeInBits =
                sizeInBits/8I + (if sizeInBits % 8I = 0I then 0I else 1I)


            let uperMinSizeInBits, uperMaxSizeInBits, acnMinSizeInBits, acnMaxSizeInBits, encodingOptions =
                match rf.refEnc with
                | None          ->
                    resolvedType.uperMinSizeInBits, resolvedType.uperMaxSizeInBits, resolvedType.acnMinSizeInBits, resolvedType.acnMaxSizeInBits, None
                | Some  ContainedInBitString ->
                    let minSize = {SIZE.uper = resolvedType.uperMinSizeInBits; acn = resolvedType.acnMinSizeInBits}
                    let maxSize = {SIZE.uper = resolvedType.uperMaxSizeInBits; acn = resolvedType.acnMaxSizeInBits}
                    // The ACN length of the contents follows their ACN sizes (Issue 96): before, it followed the uPER
                    // sizes, so contents of a fixed uPER but a variable ACN size got no length.
                    let hasNCount = minSize.acn <> maxSize.acn
                    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getContainingSize resolvedType.uperMinSizeInBits resolvedType.uperMaxSizeInBits 1I
                    let acnProperties =
                        match acnErrLoc with
                        | Some acnErrLoc    -> { SizeableAcnProperties.sizeProp  = getContainingSizeProperty ContainedInBitString rf.tasName minSize.acn maxSize.acn acnErrLoc combinedProperties}
                        | None              -> {SizeableAcnProperties.sizeProp = None }

                    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetBitStringEncodingClass alignment t.Location acnProperties uperMinSizeInBits uperMaxSizeInBits minSize.acn maxSize.acn hasNCount

                    uperMinSizeInBits, uperMaxSizeInBits, acnMinSizeInBits, acnMaxSizeInBits, (Some  {EncodeWithinOctetOrBitStringProperties.acnEncodingClass = acnEncodingClass; octOrBitStr = ContainedInBitString; minSize = minSize; maxSize=maxSize})
                | Some  ContainedInOctString  ->
                    let minSize = {SIZE.uper = toByte resolvedType.uperMinSizeInBits; acn = toByte resolvedType.acnMinSizeInBits}
                    let maxSize = {SIZE.uper = toByte resolvedType.uperMaxSizeInBits; acn = toByte resolvedType.acnMaxSizeInBits}
                    // ACN sizes only (Issue 96), as for BIT STRING.
                    let hasNCount = minSize.acn <> maxSize.acn
                    let uperMinSizeInBits, uperMaxSizeInBits = uPER.getContainingSize resolvedType.uperMinSizeInBits resolvedType.uperMaxSizeInBits 8I

                    let acnProperties =
                        match acnErrLoc with
                        | Some acnErrLoc    -> {SizeableAcnProperties.sizeProp = getContainingSizeProperty ContainedInOctString rf.tasName minSize.acn maxSize.acn acnErrLoc combinedProperties}
                        | None              -> {SizeableAcnProperties.sizeProp = None}

                    let acnEncodingClass,  acnMinSizeInBits, acnMaxSizeInBits= AcnEncodingClasses.GetOctetStringEncodingClass alignment t.Location acnProperties uperMinSizeInBits uperMaxSizeInBits minSize.acn maxSize.acn hasNCount

                    uperMinSizeInBits, uperMaxSizeInBits, acnMinSizeInBits, acnMaxSizeInBits, (Some  {EncodeWithinOctetOrBitStringProperties.acnEncodingClass = acnEncodingClass; octOrBitStr = ContainedInOctString; minSize = minSize; maxSize=maxSize})

            let maxAlignment = maxAlignmentOf [alignment; resolvedType.maxAlignment]

            let definitionOrRef = resolvedType.typeDefinitionOrReference
            let newRef       = {ReferenceType.modName = rf.modName; tasName = rf.tasName; tabularized = rf.tabularized; acnArguments = acnArguments; resolvedType=resolvedType; hasConstraints = hasAdditionalConstraints; typeDef=typeDef; uperMaxSizeInBits = uperMaxSizeInBits; uperMinSizeInBits = uperMinSizeInBits; acnMaxSizeInBits  = acnMaxSizeInBits; acnMinSizeInBits  = acnMinSizeInBits; encodingOptions=encodingOptions; hasExtraConstrainsOrChildrenOrAcnArgs=hasExtraConstrainsOrChildrenOrAcnArgs; hasAcnSpecAtSite = hasChildren || hasAcnProps; contentsSpecOverride=contentsSpecOverride; refCons = refCons;definitionOrRef=definitionOrRef; maxAlignment=maxAlignment}
            ReferenceType newRef, us2

    // a reference has been judged on the type it resolves to, with the properties of its site
    let kindState =
        let errLoc = acnErrLoc |> Option.defaultValue t.Location
        match asn1Kind with
        | Integer o ->
            let site = match curPath with [MD _; TA _] | [MD _; VA _] -> AssignmentSite | _ -> FieldSite (ReferenceToType curPath)
            checkMappedEncodingHoldsValues errLoc o.acnProperties.mappingFunction o.acnEncodingClass
            kindState |> recordMappingFunction errLoc site o.acnProperties.mappingFunction o.acnEncodingClass |> checkMappingFunctionSign lms errLoc o.acnProperties.mappingFunction o.acnEncodingClass
        | ReferenceType _   -> kindState
        | Real _ | IA5String _ | NumericString _ | OctetString _ | TimeType _ | NullType _ | BitString _ | Boolean _ | Enumerated _
        | ObjectIdentifier _ | SequenceOf _ | Sequence _ | Choice _ ->
            rejectMappingFunction errLoc (Asn1Ast.getASN1Name asn1 t) combinedProperties
            kindState
    {
        Asn1Type.Kind   = asn1Kind
        id              = ReferenceToType curPath
        acnAlignment     = tryGetProp combinedProperties (fun x -> match x with ALIGNTONEXT e -> Some e | _ -> None)
        Location        = t.Location
        acnLocation     = acnErrLoc
        acnParameters   =
            acnParameters |> List.map(fun prm ->
                // the module that defines the type (the ACN file names an imported type without it: q/issues.md Issue 519)
                let prmType =
                    match prm.asn1Type with
                    | AcnPrmRefType (md, ts)                                    -> AcnPrmRefType (definingModule asn1 md ts, ts)
                    | AcnPrmInteger _ | AcnPrmBoolean _ | AcnPrmNullType _      -> prm.asn1Type
                {prm with id = (ReferenceToType (curPath@[(PRM prm.name)])); asn1Type = prmType})
        inheritInfo   = inheritInfo
        typeAssignmentInfo = typeAssignmentInfo
        parameterizedTypeInstance = t.parameterizedTypeInstance
        moduleName      = t.moduleName
        acnEncSpecPosition = acnType |> Option.map (fun x -> x.position)
        acnEncSpecAntlrSubTree  =
            match acnType with
            | None -> None
            | Some st -> st.antlrSubTree
        unitsOfMeasure = t.unitsOfMeasure
        referencedBy    = referencedBy    

    }, kindState

(*
This function calculates the type ids map. 
The maps key is the type id BUT WITHOUT THE MODULE NAME.
The value is the number of times this type id (which is without module name) is used in the ASN.1 files.
It is used by C backend (which doesn't have modules) to generate valid C choice ids for the none case.
*)
let calculateTypeIdsMap (r:Asn1Ast.AstRoot) =
    let rec mapTypeId  (curPath : ScopeNode list)  (t:Asn1Ast.Asn1Type) =
        seq {
            match t.Kind with                           
            | Asn1Ast.SequenceOf        chType          -> 
                yield (ReferenceToType curPath)
                yield! mapTypeId (curPath@[SQF]) chType
            | Asn1Ast.Sequence          children        -> 
                yield (ReferenceToType curPath)
                for c in children do
                    yield! mapTypeId (curPath@[SEQ_CHILD (c.Name.Value, false)]) c.Type
            | Asn1Ast.Choice            children        -> 
                yield (ReferenceToType curPath)
                for c in children do
                    yield! mapTypeId (curPath@[CH_CHILD (c.Name.Value, "", "")]) c.Type
            | Asn1Ast.ReferenceType     referenceType   -> 
                let refType = r.typeAssignmentsMap.[referenceType.modName.Value, referenceType.tasName.Value]
                yield! mapTypeId (curPath) refType.Type
            | _               -> 
                yield (ReferenceToType curPath)
        } |> 
        Seq.toList 

    r.Files |>
    List.collect(fun f -> f.Modules) |>
    List.collect(fun m -> m.TypeAssignments) |>
    List.collect(fun ta -> mapTypeId [TA ta.Name.Value] ta.Type) |>
    List.map(fun tid -> ToC ((tid.AcnAbsPath |> Seq.StrJoin("_")).Replace("#","elm"))) |>
    List.groupBy id |>
    List.map(fun (id, lst) -> (id, Seq.length lst)) |>
    Map.ofList


let private mergeTAS (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (typeIdsSet : Map<String,int>) (lms:(ProgrammingLanguage*LanguageMacros) list) (m:Asn1Ast.Asn1Module) (am:AcnModule option)  (tas:Asn1Ast.TypeAssignment) (us:Asn1AcnMergeState) : (TypeAssignment*Asn1AcnMergeState) =
//    let acnTas =
//        match am with
//        | None  -> None
//        | Some x -> x.typeAssignments |> Seq.tryFind(fun z -> z.name = tas.Name)
    let acnParameters, acnComments  =
            match tas.acnInfo with
            | None -> [], []
            | Some acnTas -> acnTas.acnParameters, acnTas.comments
    let typeEncodingSpec = tas.Type.acnInfo
    let tsInfo = {TypeAssignmentInfo.modName = m.Name.Value; tasName = tas.Name.Value}
    let newType, us1 = mergeType asn1 acn typeIdsSet lms m tas.Type [MD m.Name.Value; TA tas.Name.Value] [MD m.Name.Value; TA tas.Name.Value] [MD m.Name.Value; TA tas.Name.Value] typeEncodingSpec None [] [] [] Map.empty acnParameters None (Some (TypeAssignmentInfo {TypeAssignmentInfo.modName = m.Name.Value; tasName = tas.Name.Value})) [] (Some tsInfo) us
    let newTas =
            {
            TypeAssignment.Name = tas.Name
            c_name = tas.c_name
            scala_name = tas.scala_name
            python_name = tas.python_name
            ada_name = tas.ada_name
            rust_name = tas.rust_name
            Type = newType
            asn1Comments = tas.Comments |> Seq.toList
            acnComments = acnComments
        }
    newTas, us1
            
let private mergeValueAssignment (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (typeIdsSet : Map<String,int>) (lms:(ProgrammingLanguage*LanguageMacros) list) (m:Asn1Ast.Asn1Module) (am:AcnModule option)  (vas:Asn1Ast.ValueAssignment) (us:Asn1AcnMergeState) : (ValueAssignment * Asn1AcnMergeState)=
    let inheritInfo =
        match vas.Type.Kind with
        | Asn1Ast.ReferenceType rf    -> (Some ({InheritanceInfo.modName = rf.modName.Value; tasName = rf.tasName.Value; hasAdditionalConstraints=false}))//(Some {InheritanceInfo.id = ReferenceToType [MD rf.modName.Value; TA rf.tasName.Value]; hasAdditionalConstraints=false})
        | _                           -> None
    let newType, us1 = mergeType asn1 acn typeIdsSet lms m vas.Type [MD m.Name.Value; VA vas.Name.Value] [MD m.Name.Value; VA vas.Name.Value] [MD m.Name.Value; VA vas.Name.Value] None None [] [] [] Map.empty [] inheritInfo (Some (ValueAssignmentInfo {ValueAssignmentInfo.modName = m.Name.Value; vasName = vas.Name.Value})) [] None us
    let newVas =
        {
            ValueAssignment.Name = vas.Name
            c_name = vas.c_name
            scala_name = vas.scala_name
            python_name = vas.python_name
            ada_name = vas.ada_name
            rust_name = vas.rust_name
            Type = newType
            Value = ValuesMapping.mapValue asn1 vas.Type vas.Value
        }
    newVas, us1

let private mergeModule (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (typeIdsSet : Map<String,int>) (lms:(ProgrammingLanguage*LanguageMacros) list) (m:Asn1Ast.Asn1Module) (us:Asn1AcnMergeState) : (Asn1Module*Asn1AcnMergeState) =
    let acnModule = acn.files |> Seq.collect(fun f -> f.modules)  |> Seq.tryFind (fun x -> x.name = m.Name)
    let newTases, us1 = m.TypeAssignments |> foldMap (fun st tas -> mergeTAS asn1 acn typeIdsSet lms m acnModule tas st) us
    let newVaes, us2 = m.ValueAssignments |> foldMap (fun st vas -> mergeValueAssignment asn1 acn typeIdsSet lms m acnModule vas st) us1
    let typeAssignmentsMap = newTases |> Seq.map(fun tas -> (tas.Name.Value), tas) |> Map.ofSeq
    let valueAssignmentsMap = newVaes |> Seq.map(fun vas -> (vas.Name.Value), vas) |> Map.ofSeq
    let typeImportMap = 
        seq {
            for imp in m.Imports do
                for typeName in imp.Types do
                    yield typeName.Value, imp
        } |> Map.ofSeq
    let newModule =
        {
            Asn1Module.Name = m.Name
            TypeAssignments = newTases
            ValueAssignments = newVaes
            typeAssignmentsMap = typeAssignmentsMap
            valueAssignmentsMap = valueAssignmentsMap
            typeImportMap = typeImportMap
            Imports  =  m.Imports
            Exports = m.Exports
            Comments = m.Comments
            position = m.position

        }
    newModule, us2

let private mergeFile (asn1:Asn1Ast.AstRoot) (acn:AcnAst) (typeIdsSet : Map<String,int>) (lms:(ProgrammingLanguage*LanguageMacros) list) (f:Asn1Ast.Asn1File) (us:Asn1AcnMergeState): (Asn1File*Asn1AcnMergeState) =
    let newModules, us1 = f.Modules |> foldMap (fun st m -> mergeModule asn1 acn typeIdsSet lms m st) us
    let newFile =
        {
            Asn1File.FileName = f.FileName
            Tokens = f.Tokens
            Modules = newModules
        }
    newFile, us1



//let rec registerPrimitiveTypeDefinition (us:Asn1AcnMergeState) l (id : ReferenceToType) (kind : FE_TypeDefinitionKind) getRtlDefinitionFunc : (FE_PrimitiveTypeDefinition*Asn1AcnMergeState)=
/// Cycle h1 (review r3 N2) + i399: a present-when is used only on a component of a SEQUENCE / an alternative of a
/// CHOICE (the specs of ASN.1 children, read by the merges above). On a type assignment's own spec and on an
/// ACN-inserted field it is parsed and ignored: an error (rejectIgnoredPresentWhen; the SEQUENCE OF element's spec,
/// which looks like an ASN.1 child's here, is judged in the SEQUENCE OF merge). Every spec takes at most one
/// present-when property (N3: tryGetProp read the first and ignored the others).
let private checkIgnoredPresentWhen (acn:AcnAst) =
    let checkSinglePresentWhen (spec:AcnTypeEncodingSpec) =
        match spec.acnProperties |> List.choose (presentWhenPropertyLocation spec.loc) with
        | _::loc2::_    -> raise (SemanticError (loc2, "only one present-when property is allowed here"))
        | [] | [_]      -> ()
    // Cycle pw3 (review r1 finding 3): a spec takes each child name once; the merges use the first child of a name
    // and dropped the others with everything in them (`T [] { a [], a [] { z [] }, b [] }`). Unnamed children ("#",
    // the SEQUENCE OF element form) are judged by the SEQUENCE OF merge.
    let checkDistinctChildNames (spec:AcnTypeEncodingSpec) =
        spec.children |> List.filter (fun c -> c.name.Value <> "#") |> List.fold (fun (seen:Set<string>) c ->
            match seen.Contains c.name.Value with
            | true  -> raise (SemanticError (c.name.Location, sprintf "Duplicate child specification '%s': only the first one would be used; remove one" c.name.Value))
            | false -> seen.Add c.name.Value) Set.empty |> ignore
    // Cycle pw3 (review r1 finding 4): an ENUMERATED item specification takes one value (`e1 [5, 6]`: the 6 was
    // ignored); judged per spec, before the merge joins a site's item value with its type assignment's
    let checkSingleItemValue (c:ChildSpec) =
        match c.childEncodingSpec.acnProperties |> List.choose (fun p -> match p with ENUM_SET_VALUE v -> Some v | _ -> None) with
        | _::v2::_  -> raise (SemanticError (v2.Location, sprintf "ENUMERATED item '%s' takes one value; remove the others" c.name.Value))
        | [] | [_]  -> ()
    let rec walk (spec:AcnTypeEncodingSpec) =
        checkSinglePresentWhen spec
        checkDistinctChildNames spec
        spec.children |> List.iter checkSingleItemValue
        spec.children |> List.iter (fun c ->
            // the spec of an ASN.1 child is read by its parent's merge; an ACN-inserted field's is not
            match c.asn1Type with
            | Some _    -> rejectIgnoredPresentWhen c.childEncodingSpec
            | None      -> ()
            walk c.childEncodingSpec)
    acn.files |> List.iter (fun f -> f.modules |> List.iter (fun m -> m.typeAssignments |> List.iter (fun ta ->
        rejectIgnoredPresentWhen ta.typeEncodingSpec
        walk ta.typeEncodingSpec)))

/// q/issues.md Issue 487 (cycle fe1): the constants of the value assignments in languages without modules (C: one name space;
/// Scala: one package), where two modules can define the same value name (`lim`, or the named number `K.off`): each of them
/// gets its module's name as prefix (`MA_lim`, `MB_lim`; before, two definitions of `lim`: the generated code did not link).
/// With any language, a value name that is a keyword of it (Scala `match`). All other names stay as they are. Independent of
/// -renamePolicy, which is about enumerants. Runs after the merge: a prefixed name must not be the name of a type (`MB-lim`,
/// or component lim of a type MB), of an ENUMERATED item, of a CHOICE selector (`x-PRESENT`), of a function of a type
/// (`M-lim`, value `lim-Encode`) or of another constant; it gets the prefix again then.
let private uniqueValueNames (state:Asn1AcnMergeState) (files:Asn1File list) (l:ProgrammingLanguage, lm:LanguageMacros) : Asn1File list =
    let valueName (vas:ValueAssignment) =
        match l with C -> vas.c_name | Scala -> vas.scala_name | Ada -> vas.ada_name | Rust -> vas.rust_name | Python -> vas.python_name
    let itemName (itm:NamedItem) =
        match l with C -> itm.c_name | Scala -> itm.scala_name | Ada -> itm.ada_name | Rust -> itm.rust_name | Python -> itm.python_name
    // the names of the other languages without modules follow (they are in the XML export); those with modules keep theirs
    let rename (vas:ValueAssignment) (n:string) =
        match l with
        | C | Scala -> {vas with c_name = n; scala_name = n}
        | Ada       -> {vas with ada_name = n}
        | Rust      -> {vas with rust_name = n}
        | Python    -> {vas with python_name = n}
    let modules = files |> List.collect (fun f -> f.Modules)
    // two types of one module can have a named number of the same generated name: one entry
    let names = modules |> List.collect (fun m -> m.ValueAssignments |> List.map (fun vas -> m.Name.Value, valueName vas)) |> List.distinct
    let shared =
        match lm.lg.hasModules with
        | true  -> Set.empty
        | false -> names |> List.countBy snd |> List.filter (fun (_, n) -> n > 1) |> List.map fst |> Set.ofList
    match names |> List.filter (fun (_, n) -> shared.Contains n || lm.lg.Keywords.Contains n) with
    | []        -> files
    | clashes   ->
        let rec constantsOf (t:Asn1Type) =
            match t.Kind with
            | Enumerated e      -> e.items |> List.map itemName
            | SequenceOf so     -> constantsOf so.child
            | Sequence sq       -> sq.children |> List.collect (fun c -> match c with Asn1Child c -> constantsOf c.Type | AcnChild _ -> [])
            | Choice ch         -> ch.children |> List.collect (fun c -> lm.lg.getChoiceChildPresentWhenName ch c "" :: constantsOf c.Type)
            | ReferenceType _   -> []       // the items of the type assignment
            | Integer _ | Real _ | IA5String _ | NumericString _ | OctetString _ | TimeType _ | NullType _ | BitString _ | Boolean _ | ObjectIdentifier _ -> []
        let typeNames = state.allocatedTypeNames |> Map.toList |> List.choose (fun ((lang, n), _) -> match lang = l with true -> Some n | false -> None)
        // the functions and the constant (-ig) that are generated for a type
        let ofType = [""; "_Initialize"; "_IsConstraintValid"; "_Equal"; "_Encode"; "_Decode"; "_ACN_Encode"; "_ACN_Decode"; "_XER_Encode"; "_XER_Decode"
                      "_enc_dec"; "_ACN_enc_dec"; "_XER_enc_dec"; "_constant"]
        let taken =
            Set.unionMany [
                names |> List.map snd |> Set.ofList
                typeNames |> List.collect (fun t -> ofType |> List.map (fun suffix -> t + suffix)) |> Set.ofList
                modules |> List.collect (fun m -> m.TypeAssignments |> List.collect (fun tas -> constantsOf tas.Type)) |> Set.ofList ]
        let newNames =
            clashes |> List.sort |> List.fold (fun (newNames:Map<string*string, string>, taken:Set<string>) (md, n) ->
                let rec prefixed (n:string) =
                    let n = ToC md + "_" + n
                    match taken.Contains n || lm.lg.Keywords.Contains n with
                    | true  -> prefixed n
                    | false -> n
                let newName = prefixed n
                newNames.Add ((md, n), newName), taken.Add newName) (Map.empty, taken) |> fst
        let renameVas (m:Asn1Module) (vas:ValueAssignment) =
            match newNames.TryFind (m.Name.Value, valueName vas) with
            | Some n    -> rename vas n
            | None      -> vas
        files |> List.map (fun f ->
            {f with Modules = f.Modules |> List.map (fun m ->
                {m with
                    ValueAssignments = m.ValueAssignments |> List.map (renameVas m)
                    valueAssignmentsMap = m.valueAssignmentsMap |> Map.map (fun _ vas -> renameVas m vas)})})

let mergeAsn1WithAcnAst (asn1: Asn1Ast.AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list) (acn: AcnGenericTypes.AcnAst, acnParseResults: CommonTypes.AntlrParserResult list) =
    checkIgnoredPresentWhen acn
    let typeIdsSet : Map<String,int> = calculateTypeIdsMap asn1
    let initialState = {Asn1AcnMergeState.allocatedTypeNames = Map.empty; allocatedFE_TypeDefinition = Map.empty; args = asn1.args; temporaryTypesAllocation = Map.empty; allDependencies=[]; insertedFieldWarnings = Map.empty; mappingFunctionUses = Map.empty; mappingFunctionSigns = Map.empty}
    let state =
        seq {
            for l in ProgrammingLanguage.ActiveLanguages do
                for f in asn1.Files do
                    for m in f.Modules do
                        for tas in m.TypeAssignments do
                            let id = ReferenceToType [MD m.Name.Value; TA tas.Name.Value]
                            let programUnit = ToC m.Name.Value
                            let proposedTypedefName = ToC (asn1.args.TypePrefix + tas.Name.Value)
                            yield (l, id, tas.Type, programUnit, proposedTypedefName)
        } |> Seq.toList
        |> foldMap (fun st (l, id, t, programUnit, proposedTypedefName) ->
            let ib = asn1.args.getBasicLang l
            temporaryRegisterTypeDefinition st (l,ib) id programUnit proposedTypedefName
            //match t.Kind with
            //| Asn1Ast.ReferenceType rf  -> registerAnyTypeDefinition asn1 t st l id (FEI_NewSubTypeDefinition (ReferenceToType [MD rf.modName.Value; TA rf.tasName.Value]))
            //| _                         -> registerAnyTypeDefinition asn1 t st l id FEI_NewTypeDefinition
            ) initialState |> snd
    //let acn = CreateAcnAst acnParseResults
    let files, finalState = asn1.Files |> foldMap (fun st f -> mergeFile asn1 acn typeIdsSet lms f st) state
    let files = lms |> List.fold (uniqueValueNames finalState) files
    rejectUncalledMappingFunctions finalState
    // once per field, however many reference sites merge its SEQUENCE again
    finalState.insertedFieldWarnings |> Map.iter (fun loc msg -> System.Console.Error.WriteLine(AntlrParse.formatSemanticWarning loc msg))
    let modulesMap = files |> Seq.collect(fun f -> f.Modules) |> Seq.map(fun m -> m.Name.Value, m) |> Map.ofSeq
    let typeAssignmentsMap =  
        seq {
            for f in files do
                for m in f.Modules do
                    for tas in m.TypeAssignments do
                        yield (m.Name.Value, tas.Name.Value), tas
        } |> Map.ofSeq
    {AstRoot.Files = files; args = asn1.args; acnConstants = acn.acnConstants; acnParseResults=acnParseResults; modulesMap = modulesMap; typeAssignmentsMap = typeAssignmentsMap; allDependencies= finalState.allDependencies; tassesWithExportedDeterminants = Set.empty; closureParamDeterminants = Map.empty}, acn

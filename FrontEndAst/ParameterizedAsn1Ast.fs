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

module ParameterizedAsn1Ast

open System.Numerics
open Antlr.Runtime.Tree
open Antlr.Runtime
open CommonTypes
open AbstractMacros
open AcnGenericTypes
open FsUtils
open System



type RangeTypeConstraint<'v1,'v2>  =
    | RangeUnionConstraint               of RangeTypeConstraint<'v1,'v2>*RangeTypeConstraint<'v1,'v2>*bool //left,righ, virtual constraint
    | RangeIntersectionConstraint        of RangeTypeConstraint<'v1,'v2>*RangeTypeConstraint<'v1,'v2>
    | RangeAllExceptConstraint           of RangeTypeConstraint<'v1,'v2>
    | RangeExceptConstraint              of RangeTypeConstraint<'v1,'v2>*RangeTypeConstraint<'v1,'v2>
    | RangeRootConstraint                of RangeTypeConstraint<'v1,'v2>
    | RangeRootConstraint2               of RangeTypeConstraint<'v1,'v2>*RangeTypeConstraint<'v1,'v2>
    | RangeSingleValueConstraint         of 'v2
    | RangeConstraint                     of ('v1) *('v1)*bool*bool    //min, max, InclusiveMin(=true), InclusiveMax(=true)
    | RangeConstraint_val_MAX             of ('v1) *bool            //min, InclusiveMin(=true)
    | RangeConstraint_MIN_val             of ('v1) *bool            //max, InclusiveMax(=true)

type PosIntTypeConstraint   = RangeTypeConstraint<UInt32, UInt32>

type SizableTypeConstraint<'v>  =
    | SizeUnionConstraint               of SizableTypeConstraint<'v>*SizableTypeConstraint<'v>*bool //left,righ, virtual constraint
    | SizeIntersectionConstraint        of SizableTypeConstraint<'v>*SizableTypeConstraint<'v>
    | SizeAllExceptConstraint           of SizableTypeConstraint<'v>
    | SizeExceptConstraint              of SizableTypeConstraint<'v>*SizableTypeConstraint<'v>
    | SizeRootConstraint                of SizableTypeConstraint<'v>
    | SizeRootConstraint2               of SizableTypeConstraint<'v>*SizableTypeConstraint<'v>
    | SizeSingleValueConstraint         of 'v
    | SizeConstraint                     of PosIntTypeConstraint


type AstRoot = {
    Files: Asn1File list
    args:CommandLineSettings
}

and Asn1File = {
    FileName:string;
    Tokens: IToken array
    Modules : list<Asn1Module>
}

and Asn1Module = {
    Name:StringLoc
    TypeAssignments : list<TypeAssignment>
    ValueAssignments : list<ValueAssignment>
    NamedNumbers : list<StringLoc*ValueAssignment>  // (INTEGER type assignment, named number): no values of the module, X.680 18.11
    Imports : list<ImportedModule>
    Exports : Exports
    Comments : string array
    position : SrcLoc*SrcLoc   //start pos, end pos
}

and Exports =
    | All
    | OnlySome of list<string>

and  ImportedModule = {
    Name:StringLoc
    Types:list<StringLoc>
    Values:list<StringLoc>
}

and AcnTypeAssignmentExtraInfo = {
    loc : SrcLoc
    acnParameters   : AcnParameter list
    comments        : string list
}

and TypeAssignment = {
    Name:StringLoc
    Type:Asn1Type
    Parameters : TemplateParameter list
    Comments: string array
    acnInfo   : AcnTypeAssignmentExtraInfo option
}

and TemplateParameter =
    | TypeParameter of StringLoc
    | ValueParameter of Asn1Type*StringLoc

and ValueAssignment = {
    Name:StringLoc
    c_name:string
    scala_name:string
    ada_name:string
    rust_name:string
    Type:Asn1Type
    Value:Asn1Value
}


and Asn1Type = {
    Kind:Asn1TypeKind;
    Constraints:list<Asn1Constraint>;
    unitsOfMeasure : string option
    Location: SrcLoc   //Line no, Char pos
    parameterizedTypeInstance : bool
    acnInfo     : AcnTypeEncodingSpec option
    moduleName  : string
}

and Asn1TypeKind =
    | Integer
    | Real
    | IA5String
    | NumericString
    | OctetString
    | ObjectIdentifier
    | RelativeObjectIdentifier
    | TimeType         of TimeTypeClass
    | NullType
    | BitString         of list<NamedBit0>
    | Boolean
    | Enumerated        of list<NamedItem>
    | SequenceOf        of Asn1Type
    | Sequence          of list<SequenceChild>
    | Choice            of list<ChildInfo>
    | ReferenceType     of StringLoc*StringLoc*(ContainedInOctOrBitString option)*list<TemplateArgument>

and BitStringPosition = {
    Name:StringLoc
}

and TemplateArgument =
    | ArgType of Asn1Type
    | ArgValue of Asn1Value
    | TemplateParameter of StringLoc    //name of parameter

and NamedItem = {
    Name:StringLoc
    _value:Asn1Value option
    Comments: string array
}

and SequenceChild =
    | ChildInfo of ChildInfo
    | ComponentsOf of StringLoc*StringLoc

and ChildInfo = {
        Name:StringLoc;
        Type:Asn1Type;
        Optionality:Asn1Optionality option
        AcnInsertedField:bool
        Comments: string array
    }


and Asn1Optionality =
    | AlwaysAbsent
    | AlwaysPresent
    | Optional
    | Default   of Asn1Value


and Asn1Value = {
    Kind:Asn1ValueKind
    Location: SrcLoc
    moduleName  : string
}





and Asn1ValueKind =
    |   IntegerValue        of IntLoc
    |   RealValue           of DoubleLoc
    |   StringValue         of StringLoc
    |   BooleanValue        of BoolLoc
    |   BitStringValue      of StringLoc
    |   OctetStringValue    of list<ByteLoc>
    |   RefValue            of StringLoc*StringLoc              // module, name: a bare name as written; where no identifier of the expected type has this name, a value assignment
    |   NamedNumberValue    of StringLoc*StringLoc*StringLoc    // module, INTEGER type assignment, named number
    |   ArgumentValue       of ArgumentValue                    // the argument of a parameterised type, where its body uses the parameter: from the expansion to MapAsn1Value
    |   SeqOfValue          of list<Asn1Value>
    |   SeqValue            of list<StringLoc*Asn1Value>
    |   ChValue             of StringLoc*Asn1Value
    |   NullValue
    |   EmptyList
    |   ObjOrRelObjIdValue  of ObjectIdentifierValueComponent list


and ArgumentValue = {
    parameter   : StringLoc     // as written in the body
    governor    : Asn1Type option   // the type of the parameter in this instance: a name in the argument has its meaning there (X.683 8.4, 9.6), not where the parameter is used. None: no name in it
    argument    : Asn1Value     // as written by the user of the type; an ArgumentValue when it is a parameter there
}

and Asn1Constraint =
    | SingleValueConstraint              of string*Asn1Value
    | RangeConstraint                    of string*Asn1Value*Asn1Value*bool*bool    //min, max, InclusiveMin(=true), InclusiveMax(=true)
    | RangeConstraint_val_MAX            of string*Asn1Value*bool         //min, InclusiveMin(=true)
    | RangeConstraint_MIN_val            of string*Asn1Value*bool         //max, InclusiveMax(=true)
    | TypeInclusionConstraint           of string*StringLoc*StringLoc
    | SizeConstraint                     of string*Asn1Constraint
    | AlphabetConstraint                 of string*Asn1Constraint
    | UnionConstraint                   of string*Asn1Constraint*Asn1Constraint*bool //left,righ, virtual constraint
    | IntersectionConstraint            of string*Asn1Constraint*Asn1Constraint
    | AllExceptConstraint               of string*Asn1Constraint
    | ExceptConstraint                  of string*Asn1Constraint*Asn1Constraint
    | RootConstraint                    of string*Asn1Constraint
    | RootConstraint2                   of string*Asn1Constraint*Asn1Constraint
    | WithComponentConstraint           of string*Asn1Constraint*SrcLoc
    | WithComponentsConstraint          of string*list<NamedConstraint>

and NamedConstraint = {
    Name:StringLoc;
    Constraint:Asn1Constraint option
    Mark:NamedConstraintMark
}

and NamedConstraintMark =
    | NoMark
    | MarkPresent
    | MarkAbsent
    | MarkOptional



let getModuleByName (r:AstRoot) (mdName:StringLoc) =
    match r.Files|> Seq.collect(fun x -> x.Modules) |> Seq.tryFind(fun x -> x.Name = mdName) with
    | None  -> raise (SemanticError(mdName.Location, sprintf "Unknown module '%s'" mdName.Value))
    | Some (x) -> x


let getTasByName  (tsName:StringLoc) (m:Asn1Module) =
    match m.TypeAssignments |> Seq.tryFind(fun x -> x.Name = tsName) with
    | Some(x)   -> x
    | None      -> raise(SemanticError(tsName.Location, sprintf "No type assignment with name '%s' found in the module '%s'" tsName.Value m.Name.Value))


let getTypeAssignment r m t = m |> getModuleByName r |> getTasByName t

let rec TryGetActualType (t:Asn1Type) (r:AstRoot) =
    match t.Kind with
    | ReferenceType(mn,tasname, _, _) ->
        let mods = r.Files |> List.collect (fun x -> x.Modules)
        match  mods |> Seq.tryFind(fun m -> m.Name = mn) with
        | Some newmod ->
            match newmod.TypeAssignments |> Seq.tryFind(fun tas -> tas.Name.Value = tasname.Value) with
            | Some tas  -> TryGetActualType tas.Type r
            | None      -> None
        | None              -> None
    | _                         -> Some t


let rec GetActualType (t:Asn1Type) (r:AstRoot) =
    match t.Kind with
    | ReferenceType(mn,tasname, _, _) ->
        match TryGetActualType t r with
        | Some t    -> t
        | None      -> raise(SemanticError(tasname.Location, sprintf "Reference type: %s.%s can not be resolved" mn.Value tasname.Value ))

    | _                         -> t


/// The value that the user of a parameterised type wrote for a parameter, also when it is passed on
let rec asWritten (v:Asn1Value) : Asn1Value = match v.Kind with ArgumentValue a -> asWritten a.argument | _ -> v

/// Is there a name in the value whose meaning depends on the expected type?
let rec hasName (v:Asn1Value) : bool =
    match v.Kind with
    | RefValue _ | NamedNumberValue _ | ArgumentValue _     -> true
    | SeqOfValue values                                     -> values |> List.exists hasName
    | SeqValue values                                       -> values |> List.exists (snd >> hasName)
    | ChValue (_, value)                                    -> hasName value
    | IntegerValue _ | RealValue _ | StringValue _ | BooleanValue _ | BitStringValue _ | OctetStringValue _ | NullValue | EmptyList | ObjOrRelObjIdValue _ -> false

/// The type and the types it refers to. Not through a parameterised type: its body names parameters, not types of the module.
let rec referenceChain (r:AstRoot) (t:Asn1Type) : Asn1Type list =
    match t.Kind with
    | ReferenceType (md, ts, _, []) ->
        let next = r.Files |> List.collect (fun f -> f.Modules) |> List.filter (fun m -> m.Name = md) |> List.collect (fun m -> m.TypeAssignments)
                   |> List.tryFind (fun tas -> tas.Name = ts && tas.Parameters.IsEmpty)
        t :: (match next with Some tas -> referenceChain r tas.Type | None -> [])
    | _ -> [t]

let modulesNamed (r:AstRoot) (md:StringLoc) : Asn1Module list = r.Files |> List.collect (fun f -> f.Modules) |> List.filter (fun m -> m.Name = md)

/// X.680 18.11: "any occurrence of a name that is both an identifier from the NamedNumberList and a reference name shall be interpreted as
/// the identifier", also through an alias or an import (12.17: the identifiers are implicitly imported with the type).
/// Returns the module, the INTEGER type and the name. expected: an expanded type, without names of parameters
let tryNamedNumber (r:AstRoot) (name:StringLoc) (expected:Asn1Type) : (StringLoc*StringLoc*StringLoc) option =
    referenceChain r expected |> List.tryPick (fun t ->
        match t.Kind with
        | ReferenceType (md, ts, _, _) when modulesNamed r md |> List.exists (fun m -> m.NamedNumbers |> List.exists (fun (tas, number) -> tas = ts && number.Name = name))  -> Some (md, ts, name)
        | _                             -> None)

let getNamedNumber (r:AstRoot) (md:StringLoc, ts:StringLoc, name:StringLoc) : ValueAssignment =
    (getModuleByName r md).NamedNumbers |> List.find (fun (tas, number) -> tas = ts && number.Name = name) |> snd

/// X.680 18.11: a named number is known only where its type is expected. A name that stands for a value of module md (or, when md imports
/// it, of another one) is an error when it is a named number only. An unknown module or name is reported by the later checks
let rejectNamedNumber (r:AstRoot) (md:StringLoc, name:StringLoc) : unit =
    r.Files |> List.collect (fun f -> f.Modules) |> List.filter (fun m -> m.Name = md) |> List.iter (fun m ->
        let isValue = m.ValueAssignments |> List.exists (fun v -> v.Name = name) || m.Imports |> List.exists (fun i -> i.Values |> List.contains name)
        let written (number:ValueAssignment) = match number.Value.Kind with IntegerValue n -> n.Value.ToString() | _ -> "..."     // a name may lead back to the new value
        match isValue, m.NamedNumbers |> List.filter (fun (_, number) -> number.Name = name) with
        | false, [ts, number]   ->
            raise (SemanticError (name.Location, sprintf "'%s' is a named number of the type '%s' and has a meaning only where a value of '%s' is expected (X.680 18.11). To use the number here, define an integer value in module '%s': `%s INTEGER ::= %s`" name.Value ts.Value ts.Value md.Value name.Value (written number)))
        | false, _::_ & numbers ->
            let types = numbers |> List.map (fun (ts, number) -> sprintf "'%s' (%s)" ts.Value (written number)) |> Seq.StrJoin ", "
            raise (SemanticError (name.Location, sprintf "'%s' is a named number of the types %s and has a meaning only where a value of one of them is expected (X.680 18.11). To use a number here, define an integer value in module '%s': `%s INTEGER ::= ...`" name.Value types md.Value name.Value))
        | true, _ | false, []   -> ())

/// The values of a module up to 4.9.267.0, where the named numbers were values, too: for the warnings about earlier versions
let valuesWithNamedNumbers (m:Asn1Module) : ValueAssignment list = m.ValueAssignments @ List.map snd m.NamedNumbers

/// The value of module md, or of the module that md imports it from. Not further: that module must define it (CheckAsn1, which finds modules
/// that import each other, runs later)
let private tryValue (r:AstRoot) (md:StringLoc) (name:StringLoc) : ValueAssignment option =
    let modulesNamed (md:StringLoc) = r.Files |> List.collect (fun f -> f.Modules) |> List.filter (fun m -> m.Name = md)
    let ofModule (m:Asn1Module) = m.ValueAssignments |> List.tryFind (fun v -> v.Name = name)
    let ofImports (m:Asn1Module) = m.Imports |> List.filter (fun i -> i.Values |> List.contains name) |> List.collect (fun i -> modulesNamed i.Name) |> List.tryPick ofModule
    modulesNamed md |> List.tryPick (fun m -> ofModule m |> Option.orElseWith (fun () -> ofImports m))


/// The value a reference refers to. A value named after its ENUMERATED item (`red Color ::= red`; also `red Color ::= blue`,
/// `blue Color ::= red`) refers to no value: where another type is expected (`INTEGER (0..red)`) its name leads back to it, and the
/// callers that follow references did not terminate. Where a Color is expected they find the item and do not come here.
let GetBaseValue  (modName:StringLoc) (vasName:StringLoc)  (r:AstRoot) =
    let vas =
        match tryValue r (getModuleByName r modName).Name vasName with
        | Some v    -> v
        | None      ->
            rejectNamedNumber r (modName, vasName)
            raise (SemanticError(vasName.Location, sprintf "No value assignment with name '%s' exists" vasName.Value))
    let rec leadsBack (visited:(string*string) list) (v:Asn1Value) =
        match v.Kind with
        | RefValue (md, name) when md = modName && name = vasName                   -> true
        | RefValue (md, name) when visited |> List.contains (md.Value, name.Value)  -> false
        | RefValue (md, name)                                                       -> tryValue r md name |> Option.exists (fun v -> leadsBack ((md.Value, name.Value)::visited) v.Value)
        | NamedNumberValue (md, ts, name)                                           -> leadsBack visited (getNamedNumber r (md, ts, name)).Value
        | ArgumentValue a                                                           -> leadsBack visited a.argument
        | _                                                                         -> false
    match leadsBack [] vas.Value with
    | true  -> raise (SemanticError (vasName.Location, sprintf "The value '%s' is an item of an ENUMERATED type; a value of another type is expected here" vasName.Value))
    | false -> vas.Value

/// Follows the names. Ends: GetBaseValue raises for a name that leads back to itself
let rec GetActualValue (r:AstRoot) (v:Asn1Value) : Asn1Value =
    match v.Kind with
    | RefValue (md, name)               -> GetActualValue r (GetBaseValue md name r)
    | NamedNumberValue (md, ts, name)   -> GetActualValue r (getNamedNumber r (md, ts, name)).Value
    | ArgumentValue a                   ->
        match (match a.argument.Kind with RefValue (_, name) -> a.governor |> Option.bind (tryNamedNumber r name) | _ -> None) with
        | Some number   -> GetActualValue r (getNamedNumber r number).Value
        | None          -> GetActualValue r a.argument
    | _                                 -> v


let GetValueAsInt (v:Asn1Value) r=
    let v = GetActualValue r v
    match v.Kind with
    | IntegerValue(a)                       -> a.Value
    | _                                     -> raise(SemanticError (v.Location, sprintf "Expecting Integer value"))


let foldBConstraint
    (singleValueConstraintFunc: Asn1Value -> 'a)
    (rangeConstraintFunc: Asn1Value -> Asn1Value -> bool -> bool -> 'a)
    (rangeConstraint_val_MAXFunc: Asn1Value -> bool -> 'a)
    (rangeConstraint_MIN_valFunc: Asn1Value -> bool -> 'a)
    (sizeConstraintFunc: Asn1Constraint -> 'a)
    (alphabetConstraintFunc: Asn1Constraint -> 'a)
    (unionConstraintFunc: Asn1Constraint -> Asn1Constraint -> bool -> 'a)
    (intersectionConstraintFunc: Asn1Constraint -> Asn1Constraint -> 'a)
    (allExceptConstraintFunc: Asn1Constraint -> 'a)
    (exceptConstraintFunc: Asn1Constraint -> Asn1Constraint -> 'a)
    (rootConstraintFunc: Asn1Constraint -> 'a)
    (rootConstraint2Func: Asn1Constraint -> Asn1Constraint -> 'a)
    (typeInclusionFnc: StringLoc -> StringLoc -> 'a)
    (withComponentConstraintFunc: Asn1Constraint -> SrcLoc -> 'a)
    (withComponentsConstraintFunc: NamedConstraint list -> 'a)
    (c:Asn1Constraint) : 'a =
    match c with
    |Asn1Constraint.SingleValueConstraint       (s,rv)               -> singleValueConstraintFunc rv
    |Asn1Constraint.RangeConstraint             (s, rv1,rv2,b1,b2)   -> rangeConstraintFunc rv1 rv2 b1 b2
    |Asn1Constraint.RangeConstraint_val_MAX     (s, rv,b)            -> rangeConstraint_val_MAXFunc rv b
    |Asn1Constraint.RangeConstraint_MIN_val     (s, rv,b)            -> rangeConstraint_MIN_valFunc rv b
    |Asn1Constraint.SizeConstraint              (s, c)               -> sizeConstraintFunc c
    |Asn1Constraint.AlphabetConstraint          (s, c)               -> alphabetConstraintFunc c
    |Asn1Constraint.UnionConstraint            (s, c1,c2,b)         -> unionConstraintFunc c1 c2  b
    |Asn1Constraint.IntersectionConstraint     (s, c1,c2)           -> intersectionConstraintFunc c1 c2
    |Asn1Constraint.AllExceptConstraint        (s, c)               -> allExceptConstraintFunc c
    |Asn1Constraint.ExceptConstraint           (s, c1,c2)           -> exceptConstraintFunc c1 c2
    |Asn1Constraint.RootConstraint             (s, c1)              -> rootConstraintFunc c1
    |Asn1Constraint.RootConstraint2            (s, c1,c2)           -> rootConstraint2Func c1 c2
    |Asn1Constraint.TypeInclusionConstraint    (s, md,ts)           -> typeInclusionFnc md ts
    |Asn1Constraint.WithComponentConstraint    (s, c,l)             -> withComponentConstraintFunc  c l //raise(BugErrorException "Unexpected constraint type")
    |Asn1Constraint.WithComponentsConstraint   (s, ncs)             -> withComponentsConstraintFunc ncs   //raise(BugErrorException "Unexpected constraint type")

type BitStringConstraint    =    SizableTypeConstraint<StringLoc>

let rec private getRangeTypeConstraint valueGetter  valueGetter2 (c:Asn1Constraint)   =
    foldBConstraint
        (fun rv                 -> RangeTypeConstraint.RangeSingleValueConstraint (valueGetter2 rv ))
        (fun rv1 rv2 b1 b2      -> RangeTypeConstraint.RangeConstraint (valueGetter rv1 ,valueGetter rv2, b1,b2) )
        (fun rv b               -> RangeTypeConstraint.RangeConstraint_val_MAX (valueGetter rv, b))
        (fun rv b               -> RangeTypeConstraint.RangeConstraint_MIN_val (valueGetter rv, b))
        (fun c                  -> raise(BugErrorException "SizeConstraint is not expected here"))
        (fun c                  -> raise(BugErrorException "AlphabetConstraint is not expected here"))
        (fun c1 c2 b            ->
            let c1 = getRangeTypeConstraint valueGetter valueGetter2 c1
            let c2 = getRangeTypeConstraint valueGetter valueGetter2 c2
            RangeUnionConstraint (c1,c2,b))
        (fun c1 c2             ->
            let c1 = getRangeTypeConstraint valueGetter valueGetter2 c1
            let c2 = getRangeTypeConstraint valueGetter valueGetter2 c2
            RangeIntersectionConstraint (c1,c2))
        (fun c                 ->
            let c = getRangeTypeConstraint valueGetter valueGetter2 c
            RangeAllExceptConstraint c)
        (fun c1 c2             ->
            let c1 = getRangeTypeConstraint valueGetter valueGetter2 c1
            let c2 = getRangeTypeConstraint valueGetter valueGetter2 c2
            RangeExceptConstraint (c1,c2))
        (fun c                 ->
            let c = getRangeTypeConstraint valueGetter valueGetter2 c
            RangeRootConstraint c)
        (fun c1 c2             ->
            let c1 = getRangeTypeConstraint valueGetter valueGetter2 c1
            let c2 = getRangeTypeConstraint valueGetter valueGetter2 c2
            RangeRootConstraint2 (c1,c2))
        (fun _ ts  -> raise(SemanticError(ts.Location, sprintf "The SIZE of a BIT STRING with named bits is given by the type '%s', which is not supported. Write the numbers in the SIZE constraint" ts.Value)))
        (fun c  -> raise(BugErrorException "Unexpected constraint type"))
        (fun c  -> raise(BugErrorException "Unexpected constraint type"))
        c


let rec private getSizeTypeConstraint (r:AstRoot) valueGetter  (c:Asn1Constraint)   =
    let posIntValGetter (r:AstRoot) (v:Asn1Value) =
        match (GetActualValue r v).Kind with
        | IntegerValue x when x.Value >= 0I && x.Value <= BigInteger UInt32.MaxValue  -> uint32 x.Value
        | IntegerValue x when x.Value > BigInteger UInt32.MaxValue     -> raise(SemanticError(v.Location, (sprintf "Constant value '%A' is too large" x.Value)))
        | _                                 -> raise(SemanticError(v.Location, "Value is not of expected type"))

    // left out: a contained subtype of a type with other named bits, a range, FROM and WITH COMPONENT are errors on a BIT STRING (CheckAsn1)
    let anySize = SizableTypeConstraint.SizeConstraint (RangeTypeConstraint.RangeConstraint_val_MAX (0u, true))

    foldBConstraint
        (fun rv                 -> match valueGetter rv with Some v -> SizeSingleValueConstraint v | None -> anySize)
        (fun _ _ _ _            -> anySize)
        (fun _ _                -> anySize)
        (fun _ _                -> anySize)
        (fun c                  ->
            let posIntCon = getRangeTypeConstraint (posIntValGetter r) (posIntValGetter r)  c
            SizableTypeConstraint.SizeConstraint posIntCon)
        (fun _                  -> anySize)
        (fun c1 c2 b            ->
            let c1 = getSizeTypeConstraint r valueGetter c1
            let c2 = getSizeTypeConstraint r valueGetter c2
            SizeUnionConstraint (c1,c2,b))
        (fun c1 c2             ->
            let c1 = getSizeTypeConstraint r valueGetter c1
            let c2 = getSizeTypeConstraint r valueGetter c2
            SizeIntersectionConstraint (c1,c2))
        (fun c                 ->
            let c = getSizeTypeConstraint r valueGetter c
            SizeAllExceptConstraint c)
        (fun c1 c2             ->
            let c1 = getSizeTypeConstraint r valueGetter c1
            let c2 = getSizeTypeConstraint r valueGetter c2
            SizeExceptConstraint (c1,c2))
        (fun c                 ->
            let c = getSizeTypeConstraint r valueGetter c
            SizeRootConstraint c)
        (fun c1 c2             ->
            let c1 = getSizeTypeConstraint r valueGetter c1
            let c2 = getSizeTypeConstraint r valueGetter c2
            SizeRootConstraint2 (c1,c2))
        (fun _ _    -> anySize)
        (fun _ _    -> anySize)
        (fun _      -> anySize)
        c

let foldRangeTypeConstraint unionFunc intersectionFunc allExceptFunc exceptFunc rootFunc rootFunc2 singleValueFunc
    rangeFunc range_val_max_func range_min_val_func
    (c:RangeTypeConstraint<'v,'vr>)
    (s:'UserState) =
    let rec loopRecursiveConstraint (c:RangeTypeConstraint<'v,'vr>) (s0:'UserState) =
        match c with
        | RangeUnionConstraint(c1,c2,b)         ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            unionFunc nc1 nc2 b s2
        | RangeIntersectionConstraint(c1,c2)    ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            intersectionFunc nc1 nc2 s2
        | RangeAllExceptConstraint(c1)          ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            allExceptFunc nc1 s1
        | RangeExceptConstraint(c1,c2)          ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            exceptFunc nc1 nc2 s2
        | RangeRootConstraint(c1)               ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            rootFunc nc1 s1
        | RangeRootConstraint2(c1,c2)           ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            rootFunc2 nc1 nc2 s2
        | RangeSingleValueConstraint (v)            -> singleValueFunc v s0
        | RangeTypeConstraint.RangeConstraint((v1), (v2), b1,b2)     -> rangeFunc v1 v2 b1 b2 s
        | RangeTypeConstraint.RangeConstraint_val_MAX ((v), b)            -> range_val_max_func v b s
        | RangeTypeConstraint.RangeConstraint_MIN_val ((v), b)            -> range_min_val_func v b s
    loopRecursiveConstraint c s


let foldSizableTypeConstraint unionFunc intersectionFunc allExceptFunc exceptFunc rootFunc rootFunc2 singleValueFunc
    sunionFunc sintersectionFunc sallExceptFunc sexceptFunc srootFunc srootFunc2 ssingleValueFunc
    srangeFunc srange_val_max_func srange_min_val_func
    (c:SizableTypeConstraint<'v>)
    (s:'UserState) =
    let rec loopRecursiveConstraint (c:SizableTypeConstraint<'v>) (s0:'UserState) =
        match c with
        | SizeUnionConstraint(c1,c2,b)         ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            unionFunc nc1 nc2 b s2
        | SizeIntersectionConstraint(c1,c2)    ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            intersectionFunc nc1 nc2 s2
        | SizeAllExceptConstraint(c1)          ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            allExceptFunc nc1 s1
        | SizeExceptConstraint(c1,c2)          ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            exceptFunc nc1 nc2 s2
        | SizeRootConstraint(c1)               ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            rootFunc nc1 s1
        | SizeRootConstraint2(c1,c2)           ->
            let nc1, s1 = loopRecursiveConstraint c1 s0
            let nc2, s2 = loopRecursiveConstraint c2 s1
            rootFunc2 nc1 nc2 s2
        | SizeSingleValueConstraint (v)    -> singleValueFunc v s0
        | SizableTypeConstraint.SizeConstraint    intCon   -> foldRangeTypeConstraint sunionFunc sintersectionFunc sallExceptFunc sexceptFunc srootFunc srootFunc2 ssingleValueFunc srangeFunc srange_val_max_func srange_min_val_func intCon s
    loopRecursiveConstraint c s

let getSizeableTypeConstraintUperRange (c:SizableTypeConstraint<'v>) funcGetLength (l:SrcLoc) =
    foldSizableTypeConstraint
        (fun r1 r2 b s      -> uperUnion r1 r2, s)
        (fun r1 r2 s        -> uperIntersection r1 r2 l, s)
        (fun r s            -> Full, s)
        (fun r1 r2 s        -> r1, s)
        (fun r s            -> Full, s)
        (fun r1 r2 s        -> Full, s)
        (fun v  s           -> Concrete (funcGetLength v,funcGetLength v),s)

        (fun r1 r2 b s      -> uperUnion r1 r2, s)
        (fun r1 r2 s        -> uperIntersection r1 r2 l, s)
        (fun r s            -> Full, s)
        (fun r1 r2 s        -> r1, s)
        (fun r s            -> Full, s)
        (fun r1 r2 s        -> Full, s)
        (fun v  s           -> Concrete (v,v),s)
        (fun v1 v2  minIsIn maxIsIn s  ->
            let val1 = if minIsIn then v1 else (v1+1u)
            let val2 = if maxIsIn then v2 else (v2-1u)
            Concrete(val1 , val2), s)
        (fun v1 minIsIn  s      ->
            let val1 = if minIsIn then v1 else (v1+1u)
            PosInf(val1) ,s )
        (fun v2 maxIsIn s      ->
            let val2 = if maxIsIn then v2 else (v2-1u)
            NegInf(val2), s)
        c
        0 |> fst

let getSizeableUperRange (cons:SizableTypeConstraint<'v> list) funcGetLength (l:SrcLoc) =
    let getConUperRange (c:SizableTypeConstraint<'v>) (l:SrcLoc) =
        getSizeableTypeConstraintUperRange c  funcGetLength l
    cons |> List.fold(fun s c -> uperIntersection s (getConUperRange c l) l) Full


let getBitStringUperRange (cons:BitStringConstraint list) (l:SrcLoc) =
    getSizeableUperRange cons (fun (x) -> uint32 x.Value.Length) l

/// For the length of a list of named bits, before the mapping: SIZE, bstrings and hstrings decide it (X.680 22.7). A list in a constraint
/// (`({flag})`, Issue 582) has no length of its own
let getBitStringConstraint   (r:AstRoot) =
    let bitGetter (v:Asn1Value) =
        match (GetActualValue r v).Kind with
        | BitStringValue vl            -> Some vl
        | OctetStringValue bytes       -> Some {StringLoc.Value = byteArrayToBitStringValue (bytes |> List.map (fun b -> b.Value)); Location = v.Location}   // an hstring
        | SeqOfValue _ | EmptyList     -> None
        | _                             -> raise(SemanticError(v.Location, "Expecting a BIT STRING value"))

    getSizeTypeConstraint r bitGetter

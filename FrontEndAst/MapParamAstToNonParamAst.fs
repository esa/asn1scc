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

module MapParamAstToNonParamAst

open System
open System.Globalization
open System.Numerics
open Antlr.Runtime.Tree
open Antlr.Runtime
open CommonTypes
open FsUtils



let getModuleByName = ParameterizedAsn1Ast.getModuleByName

let getTasByName  = ParameterizedAsn1Ast.getTasByName

type UserDefinedTypeScope = ScopeNode list

type UserDefinedVarScope = VarScopNode list


let visitModule (md:ParameterizedAsn1Ast.Asn1Module) : UserDefinedTypeScope=
    [MD md.Name.Value]

let visitTas (s:UserDefinedTypeScope) (ts:ParameterizedAsn1Ast.TypeAssignment) : UserDefinedTypeScope=
    s@[TA ts.Name.Value]

let visitTypeVas (s:UserDefinedTypeScope) (vas:ParameterizedAsn1Ast.ValueAssignment) : UserDefinedTypeScope=
    s@[VA vas.Name.Value]

let visitRefType (md:string) (ts:string) : UserDefinedTypeScope=
    [MD md; TA ts]

//let visitRevValue (md:string) (vs:string) =
//    {UserDefinedTypeScope.typeID=[MD md; VA vs]; asn1TypeName=None; asn1VarName=Some vs;varID=[]}

let visitSeqChild (s:UserDefinedTypeScope) (ch:ParameterizedAsn1Ast.ChildInfo) : UserDefinedTypeScope=
    let isOptional =
        match ch.Optionality with
        | None -> false
        | Some(ParameterizedAsn1Ast.AlwaysAbsent) -> true
        | Some(ParameterizedAsn1Ast.AlwaysPresent) -> false
        | Some(ParameterizedAsn1Ast.Optional) -> true
        | Some(ParameterizedAsn1Ast.Default(_)) -> true
    s@[SEQ_CHILD (ch.Name.Value, isOptional)]

let visitChoiceChild (s:UserDefinedTypeScope) (ch:ParameterizedAsn1Ast.ChildInfo) : UserDefinedTypeScope=
    s@[CH_CHILD (ch.Name.Value, ToC2 ch.Name.Value, "")]

let visitSeqOfChild (s:UserDefinedTypeScope) : UserDefinedTypeScope =
    s@[SQF]


let visitValueVas  (vs:ParameterizedAsn1Ast.ValueAssignment) : UserDefinedVarScope=
    [VA2 vs.Name.Value]


let visitDefaultValue () : UserDefinedVarScope =
    [DV]

let visitNamedItemValue  (nm:ParameterizedAsn1Ast.NamedItem) : UserDefinedVarScope=
    [NI nm.Name.Value]

let visitConstraint (s:UserDefinedVarScope) : UserDefinedVarScope=
    s@[CON 0]

let visitSiblingConstraint (s:UserDefinedVarScope) : UserDefinedVarScope =
    let idx, xs =
        match s |> List.rev with
        | (CON idx)::xs  -> idx, xs
        | _              -> raise(BugErrorException "invalid call to visitSiblingConstraint")
    xs@[CON (idx+1)]


let visitValue (s:UserDefinedVarScope) :UserDefinedVarScope =
    s @[VL 0]

let visitSiblingValue (s:UserDefinedVarScope) :UserDefinedVarScope =
    let idx, xs =
        match s |> List.rev with
        | (VL idx)::xs  -> idx, xs
        | _              -> raise(BugErrorException "invalid call to visitSiblingConstraint")
    xs@[VL (idx+1)]

let visitSeqOfValue (s:UserDefinedVarScope) idx :UserDefinedVarScope =
    s @[SQOV idx]

let visitSeqChildValue (s:UserDefinedVarScope) childName :UserDefinedVarScope =
    s @[SQCHILD childName ]



let rec getActualKind r kind =
    match kind with
    | ParameterizedAsn1Ast.ReferenceType(md, ts,_, _) ->
        let newTas = ParameterizedAsn1Ast.getTypeAssignment r md ts
        getActualKind r newTas.Type.Kind
    | _                                            -> kind

let rec getSequenceChildren (r:ParameterizedAsn1Ast.AstRoot) (input:list<ParameterizedAsn1Ast.SequenceChild>) : list<ParameterizedAsn1Ast.ChildInfo> =
    seq {
        for ch in input do
        match ch with
        | ParameterizedAsn1Ast.ChildInfo ch  -> yield ch
        | ParameterizedAsn1Ast.ComponentsOf (md,ts) ->
            let tas = ParameterizedAsn1Ast.getTypeAssignment r md ts
            match getActualKind r tas.Type.Kind with
            | ParameterizedAsn1Ast.Sequence(children)    ->
                 yield! getSequenceChildren r children
            | _                                          -> raise(SemanticError(ts.Location, "Expecting SEQUENCE type"))
            }|> Seq.toList

let private typeName (t:ParameterizedAsn1Ast.Asn1Type) = match t.Kind with ParameterizedAsn1Ast.ReferenceType (_, ts, _, _) -> sprintf "the type '%s'" ts.Value | _ -> "the type"

let private raiseParameterIsIdentifier (parameter:StringLoc) (expected:ParameterizedAsn1Ast.Asn1Type) =
    raise (SemanticError (parameter.Location, sprintf "The parameter '%s' has the name of an identifier (named number, ENUMERATED item or named bit) of %s that is expected here, and there the name means the identifier (X.680 18.11). Rename the parameter" parameter.Value (typeName expected)))

let private raiseArgumentOfOtherType (name:StringLoc) (t:ParameterizedAsn1Ast.Asn1Type) (site:ParameterizedAsn1Ast.Asn1Type) =
    raise (SemanticError (name.Location, sprintf "'%s' is an identifier (named number or ENUMERATED item) of %s of the parameter here (X.683), but the parameter is used where a value of %s in line %d is expected. Use an argument and a parameter of that type" name.Value (typeName t) (typeName site) site.Location.srcLine))

/// After the mapping the named numbers are value assignments again (they get a constant): `off`, or `Ix-off` when the module has another `off`
let private namedNumberKey (r:ParameterizedAsn1Ast.AstRoot) (md:StringLoc, ts:StringLoc, name:StringLoc) : StringLoc =
    let m = getModuleByName r md
    let others = (m.ValueAssignments |> List.map (fun v -> v.Name)) @ (m.Imports |> List.collect (fun i -> i.Values)) @ (m.NamedNumbers |> List.filter (fun (tas, _) -> tas <> ts) |> List.map (fun (_, number) -> number.Name))
    match others |> List.contains name with
    | true  -> {name with Value = ts.Value + "-" + name.Value}
    | false -> name

/// The one place where a value meets the type that is expected there: a name gets its meaning here.
/// t: the type that gives the names their meaning; site: the type where the value stands, which gives the rest (the length of a BIT STRING, the
/// kind of a TIME). They differ only in an argument of a parameterised type, where t is the type of the parameter; components are found in both
let rec private mapValue (place:RemoveParameterizedTypes.PlaceOfName) (r:ParameterizedAsn1Ast.AstRoot) (t: ParameterizedAsn1Ast.Asn1Type) (site: ParameterizedAsn1Ast.Asn1Type) (typeScope : ScopeNode list) (variableScope : VarScopNode list)  (v:ParameterizedAsn1Ast.Asn1Value) :Asn1Ast.Asn1Value =
    let rec getActualKindAndModule r kind =
        let rec getActualaux r kind modName=
            match kind with
            | ParameterizedAsn1Ast.ReferenceType(md, ts,_, _) ->
                let mdl = ParameterizedAsn1Ast.getModuleByName  r md
                let newTas = ParameterizedAsn1Ast.getTypeAssignment r md ts
                getActualaux r newTas.Type.Kind (Some mdl.Name)
            | _                                            -> kind, modName
        getActualaux r kind None

    let moduleValue (md, name) =
        ParameterizedAsn1Ast.rejectNamedNumber r (md, name)
        Asn1Ast.RefValue (md, name)
    let namedNumber (md, ts, name) = Asn1Ast.RefValue (md, namedNumberKey r (md, ts, name))

    let typeOf (name:StringLoc) (children:ParameterizedAsn1Ast.ChildInfo list) = children |> List.tryFind (fun ch -> ch.Name = name) |> Option.map (fun ch -> ch.Type)

    let rec MapAsn1ValueKind (r:ParameterizedAsn1Ast.AstRoot) (t: ParameterizedAsn1Ast.Asn1Type) (vk:ParameterizedAsn1Ast.Asn1ValueKind) :Asn1Ast.Asn1ValueKind =
        let actKind = getActualKind r t.Kind
        let siteKind = getActualKind r site.Kind
        match vk with
        |ParameterizedAsn1Ast.IntegerValue(v)       -> Asn1Ast.IntegerValue v
        |ParameterizedAsn1Ast.RealValue(v)          -> Asn1Ast.RealValue v
        |ParameterizedAsn1Ast.StringValue(v)        ->
            match getActualKind r site.Kind with
            | ParameterizedAsn1Ast.TimeType tmClss  -> Asn1Ast.TimeValue (CommonTypes.createTimeValueFromString tmClss v)
            | _                                     -> Asn1Ast.StringValue ([CStringValue v.Value], v.Location)
        |ParameterizedAsn1Ast.BooleanValue(v)       -> Asn1Ast.BooleanValue v
        |ParameterizedAsn1Ast.BitStringValue(v)     -> Asn1Ast.BitStringValue v
        |ParameterizedAsn1Ast.OctetStringValue v    -> Asn1Ast.OctetStringValue v
        |ParameterizedAsn1Ast.RefValue(v1,v2)       ->
            let actKind, mdName = getActualKindAndModule r t.Kind
            match actKind with
            | ParameterizedAsn1Ast.Enumerated(items)    ->
                // an item is named with the module of its type, any other name is a value of the module that writes it (Issue 496)
                match mdName with
                | _ when items |> List.exists (fun i -> i.Name = v2)  ->
                    match siteKind with
                    | ParameterizedAsn1Ast.Enumerated siteItems when siteItems |> List.exists (fun i -> i.Name = v2)    -> Asn1Ast.RefValue(mdName |> Option.defaultValue v1, v2)
                    | _                                                                                                 -> raiseArgumentOfOtherType v2 t site
                | Some s when s <> v1 && r.Files |> List.exists (fun f -> f.Modules |> List.exists (fun m -> m.Name = s && ParameterizedAsn1Ast.valuesWithNamedNumbers m |> List.exists (fun v -> v.Name = v2)))   ->
                    let value = moduleValue (v1,v2)
                    Console.Error.WriteLine (AntlrParse.formatSemanticWarning v2.Location (sprintf "'%s' is the value of module '%s' here; asn1scc up to 4.9.250.0 took the value '%s' of module '%s', which defines the ENUMERATED type: the encoding can differ from messages of earlier versions" v2.Value v1.Value v2.Value s.Value))
                    value
                | Some _ | None -> moduleValue (v1,v2)
            | ParameterizedAsn1Ast.Integer              ->
                match RemoveParameterizedTypes.resolveNamedNumber r place t (v1,v2), siteKind with
                | Some number, (ParameterizedAsn1Ast.Integer | ParameterizedAsn1Ast.Real)   -> namedNumber number
                | Some _, _                                                                 -> raiseArgumentOfOtherType v2 t site
                | None, _                                                                   -> moduleValue (v1,v2)
            | _                                         ->  moduleValue (v1,v2)
        |ParameterizedAsn1Ast.NamedNumberValue(md,ts,name)  -> namedNumber (md,ts,name)
        |ParameterizedAsn1Ast.ArgumentValue a       ->
            // X.683 8.4: a parameter does not hide an identifier of the expected type
            let isIdentifier =
                (ParameterizedAsn1Ast.tryNamedNumber r a.parameter t).IsSome || (match actKind with ParameterizedAsn1Ast.Enumerated items -> items |> List.exists (fun i -> i.Name = a.parameter) | _ -> false)
            if isIdentifier then raiseParameterIsIdentifier a.parameter t
            (mapValue (RemoveParameterizedTypes.InArgument (StringLoc.ByValue a.argument.moduleName)) r (a.governor |> Option.defaultValue site) site typeScope variableScope a.argument).Kind
        |ParameterizedAsn1Ast.SeqOfValue(vals)      ->
            match actKind with
            | ParameterizedAsn1Ast.SequenceOf(ch)    ->
                let siteChild = match siteKind with ParameterizedAsn1Ast.SequenceOf siteChild -> siteChild | _ -> raise(SemanticError(v.Location, "Expecting a SEQUENCE OF value"))
                Asn1Ast.SeqOfValue(vals |> List.mapi (fun idx v -> mapValue place r ch siteChild typeScope (visitSeqOfValue variableScope idx) v))
            | ParameterizedAsn1Ast.BitString namedBits      ->
                let siteBits, siteConstraints =
                    match ParameterizedAsn1Ast.GetActualType site r with
                    | {Kind = ParameterizedAsn1Ast.BitString bits} as t -> bits, t.Constraints
                    | _                                                 -> raise(SemanticError(v.Location, "A BIT STRING value is given here, but the type where the parameter is used is not a BIT STRING"))
                let names =
                    vals |> List.map (fun chV ->
                        match chV.Kind with
                        | ParameterizedAsn1Ast.RefValue (_,name)    -> name
                        | ParameterizedAsn1Ast.ArgumentValue a when namedBits |> List.exists (fun bit -> bit.Name = a.parameter)  -> raiseParameterIsIdentifier a.parameter t
                        | _                                         -> raise (SemanticError(v.Location, (sprintf "Expecting a BIT STRING value but found a SEQUENCE OF value" ))))
                let positionIn (bits:CommonTypes.NamedBit0 list) (name:StringLoc) =
                    bits |> List.tryFind (fun bit -> bit.Name = name) |> Option.map (fun bit ->
                        match bit._value with
                        | CommonTypes.IDV_IntegerValue       intVal     -> intVal.Value
                        | CommonTypes.IDV_DefinedValue   (mdVal, refVal) -> ParameterizedAsn1Ast.GetValueAsInt (ParameterizedAsn1Ast.GetBaseValue mdVal refVal r) r)
                let uperRange = ParameterizedAsn1Ast.getBitStringUperRange (siteConstraints |> List.map (ParameterizedAsn1Ast.getBitStringConstraint r)) v.Location
                let toBits (positions:BigInteger list) =
                    // a position beyond the SIZE makes the list longer: the check of the constraints (CheckAsn1) reports the value
                    let maxValue = positions |> List.fold max (match uperRange with Concrete(_, b) -> BigInteger b - 1I | _ -> -1I)
                    String.init (int maxValue + 1) (fun i -> if positions |> List.contains (BigInteger i) then "1" else "0")
                let bitStrVal =
                    names |> List.map (fun name ->
                        match positionIn namedBits name with
                        | Some position -> position
                        | None          -> raise (SemanticError(v.Location, (sprintf "Expecting a BIT STRING value. '%s' is not defined as a named bit" name.Value)))) |> toBits
                match names |> List.map (positionIn siteBits) with
                | old when old |> List.forall Option.isSome && toBits (List.choose id old) <> bitStrVal ->
                    Console.Error.WriteLine (AntlrParse.formatSemanticWarning v.Location (sprintf "The names in this list are the named bits of the type of the parameter (X.683), the value is '%s'B; asn1scc up to 4.9.268.0 took those of the type where the parameter is used, '%s'B: the encoding can differ from messages of earlier versions" bitStrVal (toBits (List.choose id old))))
                | _ -> ()
                Asn1Ast.BitStringValue ({StringLoc.Value = bitStrVal; Location = v.Location})
            | ParameterizedAsn1Ast.IA5String  ->
                let partVals =
                    vals |>
                    List.map(fun v ->
                        match (ParameterizedAsn1Ast.asWritten v).Kind with
                        | ParameterizedAsn1Ast.StringValue vl -> CStringValue vl.Value
                        | ParameterizedAsn1Ast.RefValue (_, vs) ->
                            match vs.Value with
                            | "cr" -> SpecialCharacter CarriageReturn
                            | "lf" -> SpecialCharacter LineFeed
                            | "ht" -> SpecialCharacter HorizontalTab
                            | "nul" -> SpecialCharacter NullCharacter
                            | _     -> raise(SemanticError(v.Location, "Expecting a IA5String value"))
                        | _  -> raise(SemanticError(v.Location, "Expecting a IA5String value")))

                Asn1Ast.StringValue (partVals, v.Location)
            | _                                      -> raise(SemanticError(v.Location, "Expecting a SEQUENCE OF value"))
        |ParameterizedAsn1Ast.SeqValue(vals)        ->
            match actKind, siteKind with
            |ParameterizedAsn1Ast.Sequence children, ParameterizedAsn1Ast.Sequence siteChildren ->
                let children, siteChildren = getSequenceChildren r children, getSequenceChildren r siteChildren
                let mapChildVal (nm:StringLoc, chv:ParameterizedAsn1Ast.Asn1Value) =
                    match typeOf nm children, typeOf nm siteChildren with
                    | Some child, Some siteChild    -> (nm, mapValue place r child siteChild typeScope (visitSeqChildValue variableScope nm.Value) chv)
                    | _                             -> raise(SemanticError(nm.Location, sprintf "Unknown component name '%s'" nm.Value))
                Asn1Ast.SeqValue(vals |> List.map mapChildVal)
            | _                 -> raise(SemanticError(v.Location, "Expecting a SEQUENCE value"))
        |ParameterizedAsn1Ast.ChValue(n,v)          ->
            match actKind, siteKind with
            |ParameterizedAsn1Ast.Choice children, ParameterizedAsn1Ast.Choice siteChildren ->
                match typeOf n children, typeOf n siteChildren with
                | Some child, Some siteChild    -> Asn1Ast.ChValue(n, mapValue place r child siteChild typeScope (visitSeqChildValue variableScope n.Value) v)
                | _                             -> raise(SemanticError(n.Location, sprintf "Unknown alternative name '%s'" n.Value))
            | _                 -> raise(SemanticError(v.Location, "Expecting a CHOICE value"))

        |ParameterizedAsn1Ast.NullValue             -> Asn1Ast.NullValue
        |ParameterizedAsn1Ast.ObjOrRelObjIdValue  items  ->
            items |> List.iter (fun c ->
                match c with
                | CommonTypes.ObjNamedDefValue (_, (md, name)) | CommonTypes.ObjDefinedValue (md, name)             -> ParameterizedAsn1Ast.rejectNamedNumber r (md, name)
                | CommonTypes.ObjInteger _ | CommonTypes.ObjNamedIntValue _ | CommonTypes.ObjRegisteredKeyword _    -> ())
            Asn1Ast.ObjOrRelObjIdValue items

        |ParameterizedAsn1Ast.EmptyList             ->
            match siteKind with
            |ParameterizedAsn1Ast.Sequence(_)       -> Asn1Ast.SeqValue []
            |ParameterizedAsn1Ast.SequenceOf(_)     -> Asn1Ast.SeqOfValue []
            |ParameterizedAsn1Ast.BitString (_::_)  -> MapAsn1ValueKind r t (ParameterizedAsn1Ast.SeqOfValue [])    // no named bit is set
            | _                                     -> raise(SemanticError(v.Location, "Unexpected value"))
    {
        Asn1Ast.Asn1Value.Kind = MapAsn1ValueKind r t v.Kind
        Location = v.Location
        id = ReferenceToValue(typeScope,variableScope)
        moduleName  = v.moduleName

    }

let MapAsn1Value r t = mapValue RemoveParameterizedTypes.Elsewhere r t t

let rec MapAsn1Optionality (r:ParameterizedAsn1Ast.AstRoot) (kind: ParameterizedAsn1Ast.Asn1Type) typeScope (o:ParameterizedAsn1Ast.Asn1Optionality) :Asn1Ast.Asn1Optionality =
    match o with
    | ParameterizedAsn1Ast.AlwaysAbsent     -> Asn1Ast.AlwaysAbsent
    | ParameterizedAsn1Ast.AlwaysPresent    -> Asn1Ast.AlwaysPresent
    | ParameterizedAsn1Ast.Optional         -> Asn1Ast.Optional ({Asn1Ast.Optional.defaultValue = None})
    | ParameterizedAsn1Ast.Default(v)       -> Asn1Ast.Optional ({Asn1Ast.Optional.defaultValue = Some (MapAsn1Value r kind typeScope (visitDefaultValue ()) v)})

and MapChildInfo (r:ParameterizedAsn1Ast.AstRoot)  typeScope (isSequence) (c:ParameterizedAsn1Ast.ChildInfo) :Asn1Ast.ChildInfo =
    {
        Asn1Ast.ChildInfo.Name = c.Name
        ada_name = ToC2 c.Name.Value
        c_name = ToC2 c.Name.Value
        scala_name = ToC2 c.Name.Value
        rust_name = ToRust c.Name.Value
        python_name = ToC2 c.Name.Value
        present_when_name = ToC2 c.Name.Value
        Type = MapAsn1Type r  (if isSequence then (visitSeqChild typeScope c) else (visitChoiceChild typeScope c)) c.Type
        Optionality = match c.Optionality with
                      |None -> None
                      |Some(x) -> Some (MapAsn1Optionality r c.Type typeScope x)
        Comments = c.Comments
    }

and MapNamedItem (r:ParameterizedAsn1Ast.AstRoot) moduleName typeScope (n:ParameterizedAsn1Ast.NamedItem) :Asn1Ast.NamedItem =
    {
        Asn1Ast.NamedItem.Name = n.Name
        c_name = ToC n.Name.Value
        scala_name = ToC n.Name.Value
        python_name = ToC n.Name.Value
        ada_name = ToC n.Name.Value
        rust_name = ToRust n.Name.Value
        _value = match n._value with
                 | None -> None
                 | Some(x)  -> Some (MapAsn1Value r {ParameterizedAsn1Ast.Asn1Type.Kind = ParameterizedAsn1Ast.Integer; Constraints = []; Location=n.Name.Location;parameterizedTypeInstance=false;acnInfo=None;unitsOfMeasure = None; moduleName=moduleName} typeScope (visitNamedItemValue n) x)
        Comments = n.Comments
    }



and MapNamedConstraint (r:ParameterizedAsn1Ast.AstRoot) (t: ParameterizedAsn1Ast.Asn1Type) typeScope cs (x:ParameterizedAsn1Ast.NamedConstraint) :Asn1Ast.NamedConstraint =
    let childType = match getActualKind r t.Kind with
                    | ParameterizedAsn1Ast.Choice(children)     ->
                        match children |> Seq.tryFind(fun ch -> ch.Name = x.Name) with
                        | None      -> raise(SemanticError(x.Name.Location, sprintf "Unknown component name '%s'" x.Name.Value))
                        | Some(child)   -> child.Type

                    | ParameterizedAsn1Ast.Sequence(children)   ->
                        let children = getSequenceChildren r children
                        match children |> Seq.tryFind(fun ch -> ch.Name = x.Name) with
                        | None      -> raise(SemanticError(x.Name.Location, sprintf "Unknown component name '%s'" x.Name.Value))
                        | Some(child)   -> child.Type
                    | _                                         -> raise(SemanticError(x.Name.Location, sprintf "Unexpected constraint type" ))
    {
        Asn1Ast.NamedConstraint.Name = x.Name;
        Mark = match x.Mark with
                | ParameterizedAsn1Ast.NoMark        -> Asn1Ast.NoMark
                | ParameterizedAsn1Ast.MarkPresent   -> Asn1Ast.MarkPresent
                | ParameterizedAsn1Ast.MarkAbsent    -> Asn1Ast.MarkAbsent
                | ParameterizedAsn1Ast.MarkOptional  -> Asn1Ast.MarkOptional
        Constraint =
            match x.Constraint with
            | None  -> None
            | Some(cc)  -> Some (MapAsn1Constraint r childType typeScope cs cc)
    }

and MapAsn1Constraint (r:ParameterizedAsn1Ast.AstRoot) (t: ParameterizedAsn1Ast.Asn1Type) typeScope cs (c:ParameterizedAsn1Ast.Asn1Constraint) :Asn1Ast.Asn1Constraint =
    match c with
    | ParameterizedAsn1Ast.Asn1Constraint.SingleValueConstraint(s, v)          -> Asn1Ast.SingleValueConstraint (s, MapAsn1Value r t typeScope (visitValue cs) v)
    | ParameterizedAsn1Ast.Asn1Constraint.RangeConstraint(s, v1,v2,b1,b2)      ->
        let vs1 = visitValue cs
        let vs2 = visitSiblingValue vs1

        Asn1Ast.RangeConstraint(s, MapAsn1Value r t typeScope vs1 v1, MapAsn1Value r t typeScope vs2 v2,b1,b2)
    | ParameterizedAsn1Ast.Asn1Constraint.RangeConstraint_val_MAX(s, v,b)        -> Asn1Ast.RangeConstraint_val_MAX (s, MapAsn1Value r t typeScope (visitValue cs) v, b)
    | ParameterizedAsn1Ast.Asn1Constraint.RangeConstraint_MIN_val(s, v,b)        -> Asn1Ast.RangeConstraint_MIN_val (s, MapAsn1Value r t typeScope (visitValue cs) v, b)
    | ParameterizedAsn1Ast.TypeInclusionConstraint(s, s1,s2)   -> Asn1Ast.TypeInclusionConstraint(s, s1,s2)
    | ParameterizedAsn1Ast.Asn1Constraint.SizeConstraint(s, c)                 -> Asn1Ast.SizeConstraint(s, MapAsn1Constraint r {ParameterizedAsn1Ast.Asn1Type.Kind = ParameterizedAsn1Ast.Integer; Constraints = []; Location=emptyLocation;parameterizedTypeInstance=false;acnInfo=None;unitsOfMeasure = None; moduleName=t.moduleName} typeScope (visitConstraint cs) c)
    | ParameterizedAsn1Ast.AlphabetConstraint(s,c)             -> Asn1Ast.AlphabetConstraint(s, MapAsn1Constraint r {ParameterizedAsn1Ast.Asn1Type.Kind = ParameterizedAsn1Ast.IA5String; Constraints = []; Location=emptyLocation;parameterizedTypeInstance=false;acnInfo=None;unitsOfMeasure = None; moduleName=t.moduleName} typeScope (visitConstraint cs) c)
    | ParameterizedAsn1Ast.UnionConstraint(s, c1,c2, b)           ->
        let cs1 = visitConstraint cs
        let cs2 = visitSiblingConstraint cs1
        Asn1Ast.UnionConstraint(s, MapAsn1Constraint r t typeScope cs1 c1, MapAsn1Constraint r t typeScope cs2 c2, b)
    | ParameterizedAsn1Ast.IntersectionConstraint(s, c1,c2)    ->
        let cs1 = visitConstraint cs
        let cs2 = visitSiblingConstraint cs1
        Asn1Ast.IntersectionConstraint(s, MapAsn1Constraint r t typeScope cs1 c1, MapAsn1Constraint r t typeScope cs2 c2)
    | ParameterizedAsn1Ast.AllExceptConstraint(s, c)           -> Asn1Ast.AllExceptConstraint(s, MapAsn1Constraint r t typeScope (visitConstraint cs) c)
    | ParameterizedAsn1Ast.ExceptConstraint(s, c1,c2)          ->
        let cs1 = visitConstraint cs
        let cs2 = visitSiblingConstraint cs1
        Asn1Ast.ExceptConstraint(s, MapAsn1Constraint r t typeScope cs1 c1, MapAsn1Constraint r t typeScope cs2 c2)
    | ParameterizedAsn1Ast.RootConstraint(s, c1)               -> Asn1Ast.RootConstraint(s, MapAsn1Constraint r t typeScope (visitConstraint cs) c1)
    | ParameterizedAsn1Ast.RootConstraint2(s, c1,c2)           ->
        let cs1 = visitConstraint cs
        let cs2 = visitSiblingConstraint cs1
        Asn1Ast.RootConstraint2(s, MapAsn1Constraint r t typeScope cs2 c1, MapAsn1Constraint r t typeScope cs2 c2)
    | ParameterizedAsn1Ast.WithComponentConstraint(s, c, loc)       ->
        let akind = getActualKind r t.Kind
        match akind with
        | ParameterizedAsn1Ast.SequenceOf(child)    ->
            Asn1Ast.WithComponentConstraint(s, (MapAsn1Constraint r child typeScope (visitConstraint cs) c), loc)
        | _                                         ->        raise(SemanticError(emptyLocation,"Unexpected constraint type"))
    | ParameterizedAsn1Ast.WithComponentsConstraint(s, ncs)    ->
        Asn1Ast.WithComponentsConstraint(s, ncs|> foldMap (fun cs c ->
                                                                let newC = MapNamedConstraint r t typeScope (visitConstraint cs) c
                                                                let newSs = visitSiblingConstraint cs
                                                                newC, newSs) cs |> fst  )

and MapAsn1Type (r:ParameterizedAsn1Ast.AstRoot) typeScope (t:ParameterizedAsn1Ast.Asn1Type) :Asn1Ast.Asn1Type =
    let aux kind : Asn1Ast.Asn1Type=
        let newCons =
            t.Constraints |>
            foldMap (fun ss c ->
                let newC = MapAsn1Constraint r t typeScope ss c
                let newSs = visitSiblingConstraint ss
                newC, newSs) (visitConstraint []) |> fst

        {
            Asn1Ast.Asn1Type.Kind = kind
            Constraints = newCons
            Location = t.Location
            parameterizedTypeInstance = t.parameterizedTypeInstance
            unitsOfMeasure = t.unitsOfMeasure
            moduleName  = t.moduleName
            acnInfo = t.acnInfo
        }
    match t.Kind with
    | ParameterizedAsn1Ast.Integer          -> aux Asn1Ast.Integer
    | ParameterizedAsn1Ast.Real             -> aux Asn1Ast.Real
    | ParameterizedAsn1Ast.IA5String        -> aux Asn1Ast.IA5String
    | ParameterizedAsn1Ast.NumericString    -> aux Asn1Ast.NumericString
    | ParameterizedAsn1Ast.OctetString      -> aux Asn1Ast.OctetString
    | ParameterizedAsn1Ast.TimeType cl        -> aux (Asn1Ast.TimeType cl)
    | ParameterizedAsn1Ast.NullType         -> aux Asn1Ast.NullType
    | ParameterizedAsn1Ast.BitString nBits       ->
        nBits |> List.iter (fun bit ->
            match bit._value with
            | CommonTypes.IDV_DefinedValue value    -> ParameterizedAsn1Ast.rejectNamedNumber r value
            | CommonTypes.IDV_IntegerValue _        -> ())
        aux (Asn1Ast.BitString nBits)
    | ParameterizedAsn1Ast.Boolean          -> aux Asn1Ast.Boolean
    | ParameterizedAsn1Ast.ObjectIdentifier         -> aux Asn1Ast.ObjectIdentifier
    | ParameterizedAsn1Ast.RelativeObjectIdentifier -> aux Asn1Ast.RelativeObjectIdentifier
    | ParameterizedAsn1Ast.Enumerated(items)-> aux (Asn1Ast.Enumerated(items |> List.map (MapNamedItem r t.moduleName typeScope)))
    | ParameterizedAsn1Ast.SequenceOf(child)-> aux (Asn1Ast.SequenceOf(MapAsn1Type r (visitSeqOfChild typeScope) child))
    | ParameterizedAsn1Ast.Sequence(children)   ->
        let children = getSequenceChildren r children
        aux (Asn1Ast.Sequence(children |> List.map (MapChildInfo r typeScope true) ))
    | ParameterizedAsn1Ast.Choice(children)     -> aux (Asn1Ast.Choice(children |> List.map (MapChildInfo r typeScope false) ))
    | ParameterizedAsn1Ast.ReferenceType(mdName,ts,refEnc,  args)   ->
        match args with
        | []    ->  aux (Asn1Ast.ReferenceType({Asn1Ast.ReferenceType.modName = mdName; tasName = ts; tabularized = false; refEnc= refEnc}))
        | _     ->  raise(BugErrorException "")

let MapTypeAssignment (r:ParameterizedAsn1Ast.AstRoot) (m:ParameterizedAsn1Ast.Asn1Module) (tas:ParameterizedAsn1Ast.TypeAssignment) :Asn1Ast.TypeAssignment =
    {
        Asn1Ast.TypeAssignment.Name = tas.Name
        Type = MapAsn1Type r ([MD m.Name.Value; TA tas.Name.Value]) tas.Type
        c_name = ToC2 tas.Name.Value
        scala_name = ToC2 tas.Name.Value
        python_name = ToC2 tas.Name.Value
        ada_name = ToC2 tas.Name.Value
        rust_name = ToRust tas.Name.Value
        Comments = tas.Comments
        acnInfo = tas.acnInfo
    }

/// expected: the type that a name in the value is looked up in
let MapValueAssignment (r:ParameterizedAsn1Ast.AstRoot) (m:ParameterizedAsn1Ast.Asn1Module) (expected:ParameterizedAsn1Ast.Asn1Type) (vas:ParameterizedAsn1Ast.ValueAssignment) :Asn1Ast.ValueAssignment =
    let typeScope =
        match vas.Type.Kind with
        | ParameterizedAsn1Ast.ReferenceType(md,ts,_,_)  -> [MD md.Value; TA ts.Value]
        | _                                            -> []//raise (SemanticError (vas.Name.Location, "Unnamed types are not currently supported."))
    let varScope = [VA2 vas.Name.Value]
    {
        Asn1Ast.ValueAssignment.Name = vas.Name
        Type = MapAsn1Type r typeScope vas.Type
        Value = MapAsn1Value r expected typeScope varScope vas.Value
        c_name = vas.c_name
        scala_name = vas.scala_name
        python_name = vas.c_name     // the declaration's name: a named number is K_off, not off
        ada_name = vas.ada_name
        rust_name = vas.rust_name
    }

/// `INTEGER { a(b) }`: b is a value of the module, never a named number of the list
let private typeOfNumber (number:ParameterizedAsn1Ast.ValueAssignment) = {number.Type with Kind = ParameterizedAsn1Ast.Integer}

let MapModule (r:ParameterizedAsn1Ast.AstRoot) (m:ParameterizedAsn1Ast.Asn1Module) :Asn1Ast.Asn1Module =
    let DoImportedModule (x:ParameterizedAsn1Ast.ImportedModule) : Asn1Ast.ImportedModule =
        { Asn1Ast.ImportedModule.Name = x.Name; Types = x.Types; Values = x.Values}
    {
        Asn1Ast.Asn1Module.Name = m.Name
        TypeAssignments = m.TypeAssignments |> List.filter(fun x -> x.Parameters.Length = 0) |> List.map (MapTypeAssignment r m)
        ValueAssignments =
            (m.ValueAssignments |> List.map (fun v -> MapValueAssignment r m v.Type v)) @
            (m.NamedNumbers |> List.map (fun (ts, number) -> MapValueAssignment r m (typeOfNumber number) {number with Name = namedNumberKey r (m.Name, ts, number.Name)}))
        Imports = m.Imports |> List.map DoImportedModule
        Exports  = match m.Exports with
                   | ParameterizedAsn1Ast.All               -> Asn1Ast.All
                   | ParameterizedAsn1Ast.OnlySome(lst)     -> Asn1Ast.OnlySome(lst)
        Comments = m.Comments
        position = m.position

    }

let MapFile (r:ParameterizedAsn1Ast.AstRoot) (f:ParameterizedAsn1Ast.Asn1File) :Asn1Ast.Asn1File =
    {
        Asn1Ast.Asn1File.FileName = f.FileName
        Tokens = f.Tokens
        Modules = f.Modules |> List.map (MapModule r)
    }



/// q/issues.md Issue 487 (cycle fe1): a value defined through itself (`a INTEGER ::= b`, `b INTEGER ::= a`) has no value; every
/// function that follows value references (GetActualValue, ValuesMapping.mapValue, CheckAsn1) never returned. Runs before
/// the first of them. A reference that is an item of its ENUMERATED type (`red Color ::= red`), a named bit or a control
/// character of an IA5String is no value reference; an undefined value or type is reported by the later checks.
let checkCyclicValues (r:ParameterizedAsn1Ast.AstRoot) : unit =
    let modules = r.Files |> List.collect (fun f -> f.Modules)
    // a name defined twice is left out: `Duplicate definition` (CheckAsn1) is the message for it
    let definitions =       // key: module, type of a named number or "", name
        modules |> List.collect (fun m ->
            (m.ValueAssignments |> List.map (fun v -> (m.Name.Value, "", v.Name.Value), (v.Type, v))) @ (m.NamedNumbers |> List.map (fun (ts, number) -> (m.Name.Value, ts.Value, number.Name.Value), (typeOfNumber number, number))))
    let values = definitions |> List.groupBy fst |> List.choose (fun (key, defs) -> match defs with [_, def] -> Some (key, def) | _ -> None) |> Map.ofList
    let rec valueReferences (t:ParameterizedAsn1Ast.Asn1Type) (v:ParameterizedAsn1Ast.Asn1Value) : (string*string*string) list =
        let kind = ParameterizedAsn1Ast.TryGetActualType t r |> Option.map (fun t -> t.Kind)
        let ofComponent (name:StringLoc) (cv:ParameterizedAsn1Ast.Asn1Value) (children:ParameterizedAsn1Ast.ChildInfo list) =
            children |> List.tryFind (fun c -> c.Name.Value = name.Value) |> Option.map (fun c -> valueReferences c.Type cv) |> Option.defaultValue []
        match v.Kind, kind with
        | ParameterizedAsn1Ast.RefValue (_, vs), Some (ParameterizedAsn1Ast.Enumerated items) when items |> List.exists (fun i -> i.Name.Value = vs.Value) -> []
        | ParameterizedAsn1Ast.RefValue (_, vs), Some ParameterizedAsn1Ast.Integer when (ParameterizedAsn1Ast.tryNamedNumber r vs t).IsSome -> []
        | ParameterizedAsn1Ast.RefValue (md, vs), _                                         -> [md.Value, "", vs.Value]
        | ParameterizedAsn1Ast.NamedNumberValue (md, ts, vs), _                             -> [md.Value, ts.Value, vs.Value]
        | ParameterizedAsn1Ast.ArgumentValue a, _                                           -> valueReferences (a.governor |> Option.defaultValue t) a.argument
        | ParameterizedAsn1Ast.SeqOfValue vals, Some (ParameterizedAsn1Ast.SequenceOf ch)   -> vals |> List.collect (valueReferences ch)
        | ParameterizedAsn1Ast.SeqValue vals, Some (ParameterizedAsn1Ast.Sequence children) ->
            let children = getSequenceChildren r children
            vals |> List.collect (fun (name, cv) -> ofComponent name cv children)
        | ParameterizedAsn1Ast.ChValue (name, cv), Some (ParameterizedAsn1Ast.Choice children)  -> ofComponent name cv children
        | ParameterizedAsn1Ast.ObjOrRelObjIdValue comps, _                                  ->
            comps |> List.collect (fun c ->
                match c with
                | CommonTypes.ObjNamedDefValue (_, (md, vs)) | CommonTypes.ObjDefinedValue (md, vs) -> [md.Value, "", vs.Value]
                | CommonTypes.ObjInteger _ | CommonTypes.ObjNamedIntValue _ | CommonTypes.ObjRegisteredKeyword _ -> [])
        | _                                                                                 -> []
    // path: the values from the start to the current one, the last first; done: values known to end
    let rec visit (path:(string*string*string) list) (doneSet:Set<string*string*string>) (k:string*string*string, (expected:ParameterizedAsn1Ast.Asn1Type, v:ParameterizedAsn1Ast.ValueAssignment)) : Set<string*string*string> =
        match doneSet.Contains k, path |> List.contains k with
        | true, _       -> doneSet
        | false, true   ->
            let cycle = (path |> List.takeWhile ((<>) k) |> List.rev) @ [k]
            raise (SemanticError (v.Name.Location, sprintf "Value '%s' is defined through itself: %s" v.Name.Value (k :: cycle |> List.map (fun (md, ts, name) -> match ts with "" -> sprintf "'%s.%s'" md name | _ -> sprintf "'%s.%s.%s'" md ts name) |> Seq.StrJoin " -> ")))
        | false, false  ->
            valueReferences expected v.Value |> List.choose (fun key -> values.TryFind key |> Option.map (fun def -> key, def)) |> List.fold (visit (k::path)) doneSet |> Set.add k
    definitions |> List.fold (visit []) Set.empty |> ignore

let DoWork (r:ParameterizedAsn1Ast.AstRoot) : Asn1Ast.AstRoot =
    let r = RemoveParameterizedTypes.DoWork r |> RemoveParameterizedTypes.resolveValueAssignments
    checkCyclicValues r
    r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.Imports) |> List.iter (fun i -> i.Values |> List.iter (fun name -> ParameterizedAsn1Ast.rejectNamedNumber r (i.Name, name)))
    let files = r.Files |> List.map (MapFile r)
    {
        Asn1Ast.AstRoot.Files = files
        args = r.args
        typeAssignmentsMap = 
            seq {
                for f in files do
                    for m in f.Modules do
                        for tas in m.TypeAssignments do
                            yield ((m.Name.Value, tas.Name.Value), tas)
            } |> Map.ofSeq
    }

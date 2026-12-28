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

module RemoveParameterizedTypes

open System.Numerics
open Antlr.Runtime.Tree
open Antlr.Runtime

open FsUtils
open CommonTypes
open ParameterizedAsn1Ast


//let rec foldMap func state lst =
//    match lst with
//    | []        -> [],state
//    | h::tail   ->
//        let procItem, newState = func state h
//        let restList, finalState = tail |> foldMap func newState
//        procItem::restList, finalState
let foldMap func state lst =
    let rec loop acc func state lst =
        match lst with
        | []        -> acc |> List.rev , state
        | h::tail   ->
            let procItem, newState = func state h
            //let restList, finalState = tail |> loop func newState
            //procItem::restList, finalState
            loop (procItem::acc) func newState tail
    loop [] func state lst


let private printWarning (loc:SrcLoc) (msg:string) = System.Console.Error.WriteLine (AntlrParse.formatSemanticWarning loc msg)

/// The type itself and every type written inside it, also in the arguments of parameterised types
let rec private typesIn (t:Asn1Type) : Asn1Type list =
    t :: (match t.Kind with
          | SequenceOf child                -> typesIn child
          | Sequence children               -> children |> List.collect (fun ch -> match ch with ChildInfo c -> typesIn c.Type | ComponentsOf _ -> [])
          | Choice children                 -> children |> List.collect (fun c -> typesIn c.Type)
          | ReferenceType (_, _, _, args)   -> inlineArguments args
          | Integer | Real | IA5String | NumericString | OctetString | ObjectIdentifier | RelativeObjectIdentifier | TimeType _
          | NullType | BitString _ | Boolean | Enumerated _     -> [])
and private inlineArguments (args:TemplateArgument list) = args |> List.collect (fun arg -> match arg with ArgType t -> typesIn t | ArgValue _ | TemplateParameter _ -> [])

/// Where a name is written: its meaning in an argument of a parameterised type changed later (Issue 556), for the warnings only
type PlaceOfName =
    | InArgument of StringLoc       // the module that writes the argument
    | Elsewhere

/// The named number that a name written in module md means where `expected` is expected; None: a value of module md.
/// Up to 4.9.261.0 the named numbers of an imported INTEGER were not known, a value of module md, or a named number of one
/// of its types, was taken, in an argument up to 4.9.268.0: warn when it is another number, or none is found
let resolveNamedNumber (r:AstRoot) (place:PlaceOfName) (expected:Asn1Type) (md:StringLoc, name:StringLoc) : (StringLoc*StringLoc*StringLoc) option =
    let valueOf (md:StringLoc) (name:StringLoc) = modulesNamed r md |> List.collect valuesWithNamedNumbers |> List.tryFind (fun v -> v.Name = name)
    // not GetValueAsInt, which does not end on `x INTEGER ::= y`, `y INTEGER ::= x` (checkCyclicValues runs later)
    let rec numberOf (visited:ValueAssignment list) (v:ValueAssignment) =
        match v.Value.Kind with
        | IntegerValue n                                            -> Some n.Value
        | RefValue (md, name) when not (List.contains v visited)    -> tryNamedNumber r name v.Type |> Option.map (getNamedNumber r) |> Option.orElse (valueOf md name) |> Option.bind (numberOf (v::visited))
        | NamedNumberValue (md, ts, name)                           -> numberOf (v::visited) (getNamedNumber r (md, ts, name))
        | ArgumentValue a                                           -> numberOf visited {v with Type = a.governor |> Option.defaultValue v.Type; Value = a.argument}
        | _                                                         -> None
    tryNamedNumber r name expected |> Option.iter (fun (numberMd, ts, _) ->
        let number = numberOf [] (getNamedNumber r (numberMd, ts, name))
        let show n = match n with Some (n:BigInteger) -> sprintf " (%s)" (n.ToString()) | None -> ""
        let version, moduleOfNumbers = match place with InArgument writer -> "4.9.268.0", writer | Elsewhere -> "4.9.261.0", md
        let candidates = (modulesNamed r md |> List.collect (fun m -> m.ValueAssignments)) @ (modulesNamed r moduleOfNumbers |> List.collect (fun m -> List.map snd m.NamedNumbers))
        match candidates |> List.filter (fun v -> v.Name = name) with
        | [old] when numberOf [] old <> number  ->
            printWarning name.Location (sprintf "'%s' is the named number%s of the INTEGER type of module '%s' here (X.680); asn1scc up to %s took the value '%s'%s of module '%s': the encoding can differ from messages of earlier versions" name.Value (show number) numberMd.Value version name.Value (show (numberOf [] old)) md.Value)
        | _                                     -> ())      // more than one: an error in these versions
    tryNamedNumber r name expected

/// `x Iv ::= ten`: functions that follow the names of values without their types (GetValueAsInt) need the resolved name.
/// The value of a value assignment is never an ArgumentValue: it has no parameters
let resolveValueAssignments (r:AstRoot) : AstRoot =
    let resolve (v:ValueAssignment) =
        match v.Value.Kind with
        | RefValue (md, name)   -> resolveNamedNumber r Elsewhere v.Type (md, name) |> Option.map (fun number -> {v with Value = {v.Value with Kind = NamedNumberValue number}}) |> Option.defaultValue v
        | _                     -> v
    {r with Files = r.Files |> List.map (fun f -> {f with Modules = f.Modules |> List.map (fun m -> {m with ValueAssignments = m.ValueAssignments |> List.map resolve})})}

/// The ACN specification of a reference merged over the one of the parameterised type it refers to (the reference wins)
let private mergeAcnInfo (refTypeSpec:AcnGenericTypes.AcnTypeEncodingSpec option) (genTypeSpec:AcnGenericTypes.AcnTypeEncodingSpec option) =
    let rec mergeAcnInfo_aux (refTypeSpec:AcnGenericTypes.AcnTypeEncodingSpec ) (genTypeSpec:AcnGenericTypes.AcnTypeEncodingSpec) =
        let allChildNames =
            //if ref refTypeSpec children is a subset of genTypeSpec return genTypeSpec children
            //if genTypeSpec children is a subset of  of refTypeSpec children  return refTypeSpec children
            //else emit user error. User must provide child spec in all children
            let refTypeChildrenNames = refTypeSpec.children |> List.map(fun z -> z.name.Value)
            let getTypeChildrenNames = genTypeSpec.children |> List.map(fun z -> z.name.Value)
            let refTypeSet = Set.ofList refTypeChildrenNames
            let genTypeSet = Set.ofList getTypeChildrenNames
            match refTypeSet.IsSubsetOf genTypeSet with
            | true  ->
                // the order of the components is the one on the wire, the order of the items of an ENUMERATED is not
                let areItems = refTypeSpec.children |> List.exists (fun c -> c.childEncodingSpec.acnProperties |> List.exists (fun p -> match p with AcnGenericTypes.ENUM_SET_VALUE _ -> true | _ -> false))
                Seq.zip (refTypeSpec.children |> List.distinctBy (fun c -> c.name.Value)) (getTypeChildrenNames |> List.filter refTypeSet.Contains) |> Seq.tryFind (fun (c, name) -> not areItems && c.name.Value <> name) |> Option.iter (fun (c, name) ->
                    raise (SemanticError (c.name.Location, sprintf "'%s' is listed in another order than in the ACN specification of the parameterised type, which has '%s' here: write the components in the order of the parameterised type" c.name.Value name)))
                getTypeChildrenNames
            | false -> refTypeChildrenNames

            //(refTypeChildrenNames@getTypeChildrenNames) |> List.distinct
        let combinedChildren =
            allChildNames |>
            List.map(fun name ->
                let refTypeChild = refTypeSpec.children |> Seq.tryFind (fun c -> c.name.Value = name)
                let genTypeChild = genTypeSpec.children |> Seq.tryFind (fun c -> c.name.Value = name)
                match refTypeChild, genTypeChild with
                | None, None        -> raise(BugErrorException(sprintf "SpecializeType no child with name :%s found" name))
                | None, Some a      -> a
                | Some a, None      -> a //reference type wins over generalized type
                | Some refChild, Some genChild         ->
                    let childEncodingSpec = mergeAcnInfo_aux refChild.childEncodingSpec genChild.childEncodingSpec
                    {refChild with childEncodingSpec = childEncodingSpec})
        //reference type properties wins over generalized type (put at before genType properties)
        {refTypeSpec with acnProperties = refTypeSpec.acnProperties@genTypeSpec.acnProperties; children = combinedChildren}

    match refTypeSpec, genTypeSpec with
    | None, None    -> None
    | Some a1, None -> Some a1
    | None, Some a2 -> Some a2
    | Some refTypeSpec, Some genTypeSpec  -> Some (mergeAcnInfo_aux refTypeSpec genTypeSpec)

/// A reference with WITH COMPONENT(S) takes the ACN specification from itself only, not from the type it refers to (Issue 83)
let private hasWithComponents (t:Asn1Type) =
    t.Constraints |> List.exists (fun c -> match c with WithComponentConstraint _ | WithComponentsConstraint _ -> true | _ -> false)

/// After the expansion the acnInfo of a component is the specification of its parameterised type only. The one of the site, which the
/// parser wrote there too, comes from the specification of the parent (AcnCreateFromAntlr.acnSpecOfComponent)
let private withoutSiteSpec (component:Asn1Type) = {component with acnInfo = None}

/// The contents of a CONTAINING are encoded by the functions of a type assignment, with its constraints. location: what is wrong there
let private raiseContainedNotNamed (location:SrcLoc) (containing:Asn1Type) =
    raise (SemanticError (location, sprintf "The contents of the CONTAINING in line %d must be the name of a type assignment: write `X ::= ...` for an instance, an inline type or a type with a constraint and use X" containing.Location.srcLine))

/// The constraint of the site of an instance that is a CONTAINING (`Box{O} (0..3)`) would apply to the contents
let private checkContainedConstraint (site:Asn1Type) (instance:Asn1Type) =
    match instance.Kind, site.Constraints with
    | ReferenceType (_, _, Some _, _), _::_ -> raiseContainedNotNamed site.Location instance
    | _                                     -> ()

/// Does this instance, or the one its parameterised type is an alias of (`W{INTEGER:k} ::= PA{k}`), have ACN parameters?
let rec private hasAcnParameters (r:AstRoot) (t:Asn1Type) : bool =
    match t.Kind with
    | ReferenceType (md, ts, _, _::_)   ->
        let template = getModuleByName r md |> getTasByName ts
        template.acnInfo |> Option.exists (fun info -> not info.acnParameters.IsEmpty) || hasAcnParameters r template.Type
    | _                                 -> false

/// Only a type assignment can declare the ACN parameters of its parameterised type again and use them (`Y <INTEGER:len> [size len]`)
let private rejectAcnParametersInside (r:AstRoot) (body:Asn1Type) : unit =
    typesIn body |> List.tail |> List.iter (fun t ->
        match t.Kind with
        | ReferenceType (_, ts, _, _) when hasAcnParameters r t ->
            raise (SemanticError (ts.Location, sprintf "The parameterised type '%s' has ACN parameters: it can be used in a type assignment only (`X ::= %s{...}`, with the ACN parameters declared and used on X too); use X here" ts.Value ts.Value))
        | _ -> ())

// Names in parameterised types (X.683): a piece of syntax is cloned exactly once, with the parameters of the type assignment
// it is written in. The arguments of a reference are cloned with the parameters of the referring type assignment before they
// are bound (SpecializeRefType); what is inserted, an argument or an instance, is not cloned again.
let rec CloneType  (r:AstRoot)  (curModule:Asn1Module) (oldModName:string) (namedArgs:list<StringLoc*TemplateArgument>) (old:Asn1Type) (implicitImports : List<string*string>) : (Asn1Type * List<string*string>) =
    let CloneChild (implicitImports : List<string*string>) (ch:ChildInfo)  =
        let newType, newImports = CloneType r curModule oldModName namedArgs (withoutSiteSpec ch.Type) implicitImports
        let newChildInfo =
            {ch with Type = newType; Optionality = match ch.Optionality with
                                                                     | Some(Default(v))   -> Some(Default (CloneValue r curModule oldModName namedArgs (Some newType) v))
                                                                     | _                  -> ch.Optionality}
        newChildInfo, newImports


    let cloneSeqChild  (implicitImports : List<string*string>) (seqChild:SequenceChild) =
        match seqChild with
        | ComponentsOf (md, ts) ->
            // the parser accepts a parameter here only in the type of another parameter
            match namedArgs |> List.tryPick (fun (prm, arg) -> match arg with ArgType t when prm = ts -> Some t.Kind | _ -> None) with
            | None                                      -> [ComponentsOf (md, ts)], []
            | Some (ReferenceType (argMd, argTs, _, _)) -> [ComponentsOf (argMd, argTs)], []
            | Some (Sequence children)                  -> children, []
            | Some _                                    -> raise (SemanticError (ts.Location, sprintf "The argument of the parameter '%s' must be a SEQUENCE here" ts.Value))
        | ChildInfo ch   ->
            let newChildInfo, newImports = CloneChild implicitImports ch
            [ChildInfo newChildInfo], newImports

    let newKind, insertedTypes, newImports =
        match old.Kind with
        | Sequence(children)  ->
            let newChildren, newImports = children |> foldMap (fun newState ch -> cloneSeqChild newState ch) implicitImports
            Sequence(List.concat newChildren), [], newImports
        | Choice(children)    ->
            let newChildren, newImports = children |> foldMap (fun newState ch -> CloneChild newState ch) implicitImports
            Choice(newChildren), [], newImports
        | SequenceOf(child)   ->
            let newType, newImports = CloneType r curModule oldModName  namedArgs (withoutSiteSpec child) implicitImports
            SequenceOf newType, [], newImports
        | ReferenceType(md,ts,refEnc, args)    ->
            match args with
            | []        ->
                match namedArgs |> Seq.tryFind (fun (nm, _) -> nm = ts) with
                | Some(_,arg)       ->
                    match arg with
                    | ArgType(x)     ->
                        match refEnc, x.Kind with
                        | None, _                                       -> x.Kind, [x], []
                        | Some _, ReferenceType (md, ts, None, []) when x.Constraints.IsEmpty && not x.parameterizedTypeInstance ->
                            printWarning x.Location (sprintf "This type is the contents of the OCTET STRING or BIT STRING in line %d (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions" old.Location.srcLine)
                            ReferenceType (md, ts, refEnc, []), [x], []
                        | Some _, _                                     -> raiseContainedNotNamed x.Location old
                    | _              -> raise(BugErrorException "")
                | None              ->
                    checkNoMissingArguments r old md ts
                    let newImports =
                        match md.Value <> curModule.Name.Value with
                        | true  -> [(md.Value, ts.Value)]
                        | false -> []
                    old.Kind, [], newImports

            | _ when refEnc.IsSome  -> raiseContainedNotNamed ts.Location old
            | _         ->
                let specRefType, newImports2  = SpecializeRefType r curModule md ts args namedArgs implicitImports
                warnIfCaptured r curModule namedArgs old.Location specRefType.Constraints
                specRefType.Kind, [specRefType], newImports2
        | Enumerated items  ->
            let cloneItem (item:NamedItem) = {item with _value = item._value |> Option.map (CloneValue r curModule oldModName namedArgs None)}
            Enumerated (items |> List.map cloneItem), [], []
        | BitString bits    ->
            let cloneBit (bit:NamedBit0) =
                match bit._value with
                | IDV_IntegerValue _        -> bit
                | IDV_DefinedValue number   -> {bit with _value = CloneNumber r curModule namedArgs number}
            BitString (bits |> List.map cloneBit), [], []
        | Integer | Real | IA5String | NumericString | OctetString | ObjectIdentifier | RelativeObjectIdentifier | TimeType _ | NullType | Boolean ->
            old.Kind, [], []
    let newCons =
        let namesInConstraints =
            match old.Kind with
            | Enumerated items  -> namedArgs |> List.filter (fun (prm, _) -> items |> List.forall (fun item -> item.Name <> prm))    // the parser adds a constraint that lists the items
            | _                 -> namedArgs
        (insertedTypes |> List.collect (fun t -> t.Constraints)) @ (old.Constraints |> List.map (CloneConstraint r curModule oldModName namesInConstraints (Some {old with Kind = newKind})))

    insertedTypes |> List.iter (checkContainedConstraint old)
    let retType =
        {
            Asn1Type.Kind = newKind
            Constraints = newCons
            Location = old.Location
            parameterizedTypeInstance = insertedTypes |> List.exists (fun t -> t.parameterizedTypeInstance)
            acnInfo =
                match insertedTypes with
                | t::_ when not (hasWithComponents old) -> mergeAcnInfo old.acnInfo t.acnInfo
                | _                                     -> old.acnInfo
            unitsOfMeasure = old.unitsOfMeasure
            moduleName = curModule.Name.Value
        }
    retType, (implicitImports@newImports |> Seq.distinct |> Seq.toList)

and CloneConstraint (r:AstRoot) (curModule:Asn1Module) (oldModName:string) (namedArgs:list<StringLoc*TemplateArgument>) (t:Asn1Type option) (c:Asn1Constraint) :Asn1Constraint =
    match c with
    | SingleValueConstraint(s, v)          -> SingleValueConstraint(s, (CloneValue  r curModule oldModName namedArgs t v))
    | RangeConstraint(s, v1,v2,b1,b2)            -> RangeConstraint(s, CloneValue  r curModule oldModName namedArgs t v1,CloneValue r curModule oldModName namedArgs t v2,b1,b2)
    | RangeConstraint_val_MAX(s,v,b)        -> RangeConstraint_val_MAX (s, CloneValue r curModule oldModName namedArgs t v,b)
    | RangeConstraint_MIN_val(s, v,b)        -> RangeConstraint_MIN_val (s, CloneValue r curModule oldModName namedArgs t v,b)
    | TypeInclusionConstraint(s, s1,s2)   -> TypeInclusionConstraint(s, s1,s2)
    | SizeConstraint(s, c)                 -> SizeConstraint(s, CloneConstraint r curModule oldModName namedArgs None c)
    | AlphabetConstraint(s, c)             -> AlphabetConstraint(s, CloneConstraint r curModule oldModName namedArgs None c)
    | UnionConstraint(s, c1,c2,b)           -> UnionConstraint(s, CloneConstraint r curModule oldModName namedArgs t c1, CloneConstraint r curModule oldModName namedArgs t c2, b)
    | IntersectionConstraint(s, c1,c2)    -> IntersectionConstraint(s, CloneConstraint r curModule oldModName namedArgs t c1, CloneConstraint r curModule oldModName namedArgs t c2)
    | AllExceptConstraint(s, c)           -> AllExceptConstraint(s, CloneConstraint r curModule oldModName namedArgs t c)
    | ExceptConstraint(s, c1,c2)          -> ExceptConstraint(s, CloneConstraint r curModule oldModName namedArgs t c1, CloneConstraint r curModule oldModName namedArgs t c2)
    | RootConstraint(s, c1)               -> RootConstraint(s, CloneConstraint r curModule oldModName namedArgs t c1)
    | RootConstraint2(s, c1,c2)           -> RootConstraint2(s, CloneConstraint r curModule oldModName namedArgs t c1, CloneConstraint r curModule oldModName namedArgs t c2)
    | WithComponentConstraint(s, c,l)     -> WithComponentConstraint(s, (CloneConstraint r curModule oldModName namedArgs None c),l)
    | WithComponentsConstraint(s, ncs)    -> WithComponentsConstraint(s, ncs|> List.map (CloneNamedConstraint r curModule oldModName namedArgs))

and CloneNamedConstraint (r:AstRoot) (curModule:Asn1Module) (oldModName:string) (namedArgs:list<StringLoc*TemplateArgument>) (x:NamedConstraint) :NamedConstraint =
    {
        NamedConstraint.Name = x.Name;
        Mark = x.Mark
        Constraint =
            match x.Constraint with
            | None  -> None
            | Some(cc)  -> Some (CloneConstraint r curModule oldModName namedArgs None cc)
    }

and CloneValue  (r:AstRoot) (curModule:Asn1Module) (oldModName:string) (namedArgs:list<StringLoc*TemplateArgument>) (t:Asn1Type option) (v:Asn1Value) :Asn1Value =
    match v.Kind with
    |RefValue(v1,v2)       ->
        match namedArgs |> Seq.tryFind (fun (nm, _) -> nm = v2) with
        | Some (_, ArgValue ({Kind = ArgumentValue a} as arg))  -> {arg with Kind = ArgumentValue {a with parameter = v2}}
        | Some (_, ArgValue arg)                                -> if arg.Kind = v.Kind then v else arg     // warnIfCaptured: the same value is no change
        | Some (_, (ArgType _ | TemplateParameter _))           -> raise(BugErrorException "")
        | None              ->
            // the items of an ENUMERATED used by reference get the module of the type later (MapAsn1Value)
            match t |> Option.map (fun t -> t.Kind) with
            | Some (Enumerated items) when oldModName = v1.Value && items |> List.exists (fun item -> item.Name = v2)   -> {v with Kind = RefValue(StringLoc.ByValue curModule.Name.Value,v2)}
            | _         -> v
    |ArgumentValue a       -> {v with Kind = ArgumentValue {a with argument = CloneValue r curModule oldModName namedArgs None a.argument}}   // an inserted value: warnIfCaptured only
    |SeqOfValue(vals)      -> {v with Kind = SeqOfValue(vals |> List.map (CloneValue r curModule oldModName namedArgs None))}
    |SeqValue(vals)        -> {v with Kind = SeqValue(vals |> List.map (fun (n,v) -> (n, CloneValue r curModule oldModName namedArgs None v )))}
    |ChValue(n,v)          -> {v with Kind = ChValue(n, CloneValue r curModule oldModName namedArgs None v )}
    |ObjOrRelObjIdValue(components) ->
        let cloneComponent (c:ObjectIdentifierValueComponent) =
            match c with
            | ObjNamedDefValue (label, number)  -> match CloneNumber r curModule namedArgs number with IDV_IntegerValue n -> ObjNamedIntValue (label, n) | IDV_DefinedValue value -> ObjNamedDefValue (label, value)
            | ObjDefinedValue (md, value)       -> match CloneNumber r curModule namedArgs (md, value) with IDV_IntegerValue n -> ObjInteger n | IDV_DefinedValue value -> ObjDefinedValue value
            | ObjInteger _ | ObjNamedIntValue _ | ObjRegisteredKeyword _    -> c
        {v with Kind = ObjOrRelObjIdValue (components |> List.map cloneComponent)}
    | IntegerValue _ | RealValue _ | StringValue _ | BooleanValue _ | BitStringValue _ | OctetStringValue _ | NullValue | EmptyList | NamedNumberValue _ -> v

/// A number given by a name (named bit, OBJECT IDENTIFIER component): the argument when the name is a parameter. The number is needed here,
/// where the instances that the governor refers to are not expanded yet
and CloneNumber (r:AstRoot) (curModule:Asn1Module) (namedArgs:list<StringLoc*TemplateArgument>) (md:StringLoc, name:StringLoc) : IntegerOrDefinedValue =
    let rec withoutInstance (t:Asn1Type) =
        match referenceChain r t |> List.last with
        | {Kind = ReferenceType (_, _, _, _::_)} as instance    -> SpecializeType r curModule [] instance |> fst |> withoutInstance
        | _                                                     -> t
    let rec ofValue (governor:Asn1Type option) (v:Asn1Value) =
        match v.Kind, governor with
        | IntegerValue n, _                     -> IDV_IntegerValue n
        | ArgumentValue a, _                    -> ofValue a.governor a.argument
        | RefValue (md, value), None            -> IDV_DefinedValue (md, value)     // warnIfCaptured only
        | RefValue (md, value), Some governor   ->
            match resolveNamedNumber r (InArgument (StringLoc.ByValue v.moduleName)) (withoutInstance governor) (md, value) |> Option.map (getNamedNumber r) with
            | Some {Value = {Kind = IntegerValue n}}            -> IDV_IntegerValue n
            | Some {Value = {Kind = RefValue (md, value)}}      -> IDV_DefinedValue (md, value)
            | Some _ | None                                     -> IDV_DefinedValue (md, value)
        | _                                     -> raise (SemanticError (name.Location, sprintf "The argument of the parameter '%s' must be an integer value here" name.Value))
    match namedArgs |> List.tryFind (fun (prm, _) -> prm = name) with
    | Some (_, ArgValue v)                          -> ofValue None v
    | None                                          -> IDV_DefinedValue (md, name)
    | Some (_, (ArgType _ | TemplateParameter _))   -> raise(BugErrorException "")

/// Up to 4.9.250.0 the constraints of an inserted type were cloned a second time, with the parameters of the type assignment it
/// was inserted in: warn when that changed them (an argument that does not fit there did not). May be removed after a few releases.
and warnIfCaptured (r:AstRoot) (curModule:Asn1Module) (namedArgs:list<StringLoc*TemplateArgument>) (location:SrcLoc) (cons:Asn1Constraint list) : unit =
    let isChangedBy (prm, arg) =
        let arg = match arg with ArgValue v -> ArgValue (asWritten v) | ArgType _ | TemplateParameter _ -> arg
        try cons |> List.map (CloneConstraint r curModule curModule.Name.Value [prm, arg] None) <> cons with SemanticError _ -> false
    match namedArgs |> List.tryFind isChangedBy with
    | None          -> ()
    | Some (prm, _) ->
        printWarning location (sprintf "The constraint of this type uses the name '%s' of the place where it is written (X.683), not the parameter '%s' (line %d) that asn1scc up to 4.9.250.0 took: the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning" prm.Value prm.Value prm.Location.srcLine)

and checkNoMissingArguments (r:AstRoot) (t:Asn1Type) (md:StringLoc) (ts:StringLoc) : unit =
    match (getModuleByName r md |> getTasByName ts).Parameters with
    | []    -> ()
    | _     -> raise(SemanticError(t.Location, "Missing template arguments"))

and SpecializeType (r:AstRoot) (curModule:Asn1Module) (implicitImports : List<string*string>) (t:Asn1Type) : (Asn1Type * List<string*string>) =
    match t.Kind with
    | ReferenceType(_, ts, Some _, _::_) -> raiseContainedNotNamed ts.Location t
    | ReferenceType(md,ts, refEnc, args)   when args.Length>0 ->
        let (newType, implImps) = SpecializeRefType r curModule md ts args [] implicitImports
        checkContainedConstraint t newType
        ({newType with Constraints = newType.Constraints@t.Constraints; acnInfo=mergeAcnInfo t.acnInfo newType.acnInfo}, implImps)
    | ReferenceType(md,ts, refEnc, args)    ->
        checkNoMissingArguments r t md ts
        t, implicitImports
    | _         -> t, implicitImports

/// resolvedTeplateParams: the parameters of the type assignment that holds the reference
and SpecializeRefType (r:AstRoot) (curModule:Asn1Module) (mdName:StringLoc) (tsName:StringLoc) (args:list<TemplateArgument>) (resolvedTeplateParams:list<StringLoc*TemplateArgument>) (implicitImports : List<string*string>) : (Asn1Type * List<string*string>) =
    let parmTas = getModuleByName r mdName |> getTasByName tsName
    let SpecializeTemplatizedArgument (implicitImports : List<string*string>) (arg:TemplateArgument) =
        match arg with
        | ArgValue(_)      -> arg, implicitImports      // below, when the type arguments are known
        | ArgType(tp)      ->
            let newType, newImports = CloneType r curModule curModule.Name.Value resolvedTeplateParams tp implicitImports
            ArgType newType, newImports
        | TemplateParameter prmName   ->
            match resolvedTeplateParams |> Seq.tryFind (fun (prm,templArg) -> prm.Value = prmName.Value) with
            | Some (prm, templArg)  -> templArg, implicitImports
            | None                  ->
                raise (SemanticError(tsName.Location, sprintf "Template argument %s cannot be resolved" (prmName.Value) ))

    match parmTas.Parameters.Length = args.Length with
    | true  -> ()
    | false -> raise (SemanticError(tsName.Location, sprintf "The number of template arguments do not match the number of parameter in the type assignment"))

    let writtenArgs = args
    let args, newImports = args |> foldMap SpecializeTemplatizedArgument implicitImports
    let args = args |> List.map (fun arg -> match arg with ArgValue v -> ArgValue (CloneValue r curModule curModule.Name.Value resolvedTeplateParams None v) | ArgType _ | TemplateParameter _ -> arg)
    let getNameArg (arg:TemplateArgument, prm:TemplateParameter) =
        match prm, arg with
        | TypeParameter(s), ArgType(_)      -> (s, arg)
        | TypeParameter(_), ArgValue(_)     -> raise (SemanticError(tsName.Location, sprintf "Expecting type, not value"))
        | ValueParameter(_,_), ArgType(_)   -> raise (SemanticError(tsName.Location, sprintf "Expecting value, not type"))
        | ValueParameter(t,s), ArgValue(v)  -> (s,arg)
        | _, TemplateParameter(_)   -> raise (SemanticError(tsName.Location, sprintf "Unexpected combination"))
    // The type of a parameter may use every other parameter (`P{T, BIT STRING { f(k) } (SIZE(n)):v, T:k, INTEGER:n}`): first the types with the type
    // arguments only, they give the names in the values their meaning; then with these values. An argument without a name needs no type
    let withGovernors (known:list<StringLoc*TemplateArgument>) =
        List.zip args parmTas.Parameters |> List.map (fun (arg, prm) ->
            match arg, prm with
            | ArgValue v, ValueParameter (t, name)  ->
                let governor = if hasName v then CloneType r curModule mdName.Value known t [] |> fst |> Some else None
                name, ArgValue {v with Kind = ArgumentValue {parameter = name; governor = governor; argument = v}}
            | _                                     -> getNameArg (arg, prm))
    let typeArgs = List.zip args parmTas.Parameters |> List.map getNameArg |> List.filter (fun (_, arg) -> match arg with ArgType _ -> true | ArgValue _ | TemplateParameter _ -> false)
    let namedArgs = typeArgs |> withGovernors |> withGovernors
    List.zip writtenArgs args |> List.iter (fun (written, arg) ->
        match written, arg with
        | ArgType tp, ArgType newType           -> warnIfCaptured r curModule namedArgs tp.Location (tp.Constraints @ newType.Constraints)
        | TemplateParameter _, ArgType newType  -> warnIfCaptured r curModule namedArgs tsName.Location newType.Constraints
        | _                                     -> ())

    rejectAcnParametersInside r parmTas.Type
    let newType, implImps = CloneType  r curModule mdName.Value namedArgs parmTas.Type (implicitImports@newImports |> Seq.distinct |> Seq.toList)

    {newType with parameterizedTypeInstance=true}, implImps



and DoAsn1Type (r:AstRoot) (curModule:Asn1Module) (implicitImports : List<string*string>) (t:Asn1Type)  : (Asn1Type * List<string*string>) =
    let doComponentType (implicitImports : List<string*string>) (site:Asn1Type) =
        let newType, newImports = DoAsn1Type r curModule implicitImports (withoutSiteSpec site)
        (if hasWithComponents site then withoutSiteSpec newType else newType), newImports
    let DoChildInfo (r:AstRoot) (implicitImports : List<string*string>) (c:ChildInfo) :ChildInfo * List<string*string> =
        let newType, newImports = doComponentType implicitImports c.Type
        {
            ChildInfo.Name = c.Name
            Type = newType
            Optionality = c.Optionality
            AcnInsertedField = c.AcnInsertedField
            Comments = c.Comments
        }, newImports

    let DoSeqChildInof r (implicitImports : List<string*string>) ch : (SequenceChild*List<string*string>)=
        match ch with
        | ChildInfo ch  ->
            let newType, newImports = DoChildInfo r  implicitImports ch
            ChildInfo newType, newImports
        | ComponentsOf (m,t) -> ComponentsOf (m,t), implicitImports

    let aux kind acnInfo : Asn1Type=
        {
            Asn1Type.Kind = kind
            Constraints = t.Constraints
            Location = t.Location
            parameterizedTypeInstance = false
            acnInfo = acnInfo
            unitsOfMeasure = t.unitsOfMeasure
            moduleName = t.moduleName
        }
    match t.Kind with
    | SequenceOf(child) ->
        let newType, newImports = doComponentType implicitImports child
        aux (SequenceOf(newType)) t.acnInfo , newImports
    | Sequence(children)->
        let newChildren, newImports = children |>  foldMap (DoSeqChildInof r) implicitImports
        aux (Sequence(newChildren)) t.acnInfo , newImports
    | Choice(children)  ->
        let newChildren, newImports = children |>  foldMap (DoChildInfo r) implicitImports
        aux (Choice(newChildren)) t.acnInfo , newImports
    | ReferenceType(_)  -> SpecializeType r curModule implicitImports t
    | _                 -> aux t.Kind t.acnInfo , implicitImports



let DoTypeAssignment (r:AstRoot) (curModule:Asn1Module) (implicitImports : List<string*string>) (tas:TypeAssignment) : (TypeAssignment*List<string*string>) =
    rejectAcnParametersInside r tas.Type
    let newType, newImports = DoAsn1Type r curModule implicitImports tas.Type
    {
        TypeAssignment.Name = tas.Name
        Type = newType
        Comments = tas.Comments
        Parameters = []
        acnInfo = tas.acnInfo
    }, newImports

let DoValueAssignment (r:AstRoot) (curModule:Asn1Module) (implicitImports : List<string*string>) (vas:ValueAssignment) :(ValueAssignment*List<string*string>) =
    let newType, newImports = DoAsn1Type r curModule implicitImports vas.Type
    {
        ValueAssignment.Name = vas.Name
        Type = newType
        Value = vas.Value
        c_name = vas.c_name
        scala_name = vas.scala_name
        ada_name = vas.ada_name
        rust_name = vas.rust_name
    }, newImports


let DoModule (r:AstRoot) (m:Asn1Module) :Asn1Module =
    let DoImportedModule (x:ImportedModule) : ImportedModule option =
        let types = x.Types |> List.choose(fun ts ->
                                            let tas = getModuleByName r x.Name |> getTasByName ts
                                            match tas.Parameters with
                                            | []    -> Some ts
                                            | _     -> None     //Parameterized Import, so remove it
                                       )
        match types, x.Values with
        | [],[]  -> None
        | _      -> Some  { ImportedModule.Name = x.Name; Types = types; Values = x.Values}

    let newTypeAssignments, newImports = m.TypeAssignments |> List.filter(fun x -> x.Parameters.Length = 0) |> foldMap (DoTypeAssignment r m) []
    let newValueAssignments, newImports = m.ValueAssignments |> foldMap (DoValueAssignment r m) newImports
    let newNamedNumbers, newImports = m.NamedNumbers |> foldMap (fun imports (ts, number) -> let number, imports = DoValueAssignment r m imports number in (ts, number), imports) newImports
    let additionalImports = newImports |> Seq.distinct |> Seq.toList
    let existingImports = m.Imports |> List.choose DoImportedModule
    let newImports =
        additionalImports |>
        List.fold (fun (newCurImports:list<ImportedModule>) (impMod, impTas) ->
            match newCurImports |> Seq.tryFind (fun imp -> imp.Name.Value = impMod) with
            | None      -> ({ImportedModule.Name = StringLoc.ByValue impMod; Types = [StringLoc.ByValue impTas];    Values = []})::newCurImports
            | Some imp  ->
                match imp.Types |> Seq.tryFind(fun x -> x.Value = impTas) with
                | None  ->
                    let newImp = {imp with Types = (StringLoc.ByValue impTas)::imp.Types}
                    newImp::(newCurImports|>List.filter(fun imp -> imp.Name.Value <> impMod))
                | Some _    -> newCurImports
        )  existingImports

    {
        m with
            TypeAssignments = newTypeAssignments
            ValueAssignments = newValueAssignments
            NamedNumbers = newNamedNumbers
            Imports = newImports
    }

let DoFile (r:AstRoot) (f:Asn1File) :Asn1File =
    { f with Modules = f.Modules |> List.map (DoModule r) }




/// Up to 4.9.250.0 the value or the type of the module was taken for a parameter with the same name in some places: warn once for
/// each such parameter, whether it is used there or not. May be removed after a few releases.
let private warnParameterNames (m:Asn1Module) (tas:TypeAssignment) : unit =
    let typesInArguments = typesIn tas.Type |> List.collect (fun t -> match t.Kind with ReferenceType (_, _, _, args) -> inlineArguments args | _ -> [])
    let isUsedInArgument (prm:StringLoc) = typesInArguments |> List.exists (fun t -> match t.Kind with ReferenceType (_, ts, _, _) -> ts = prm | _ -> false)
    let isValue (name:StringLoc) = (valuesWithNamedNumbers m |> List.exists (fun v -> v.Name = name)) || (m.Imports |> List.exists (fun i -> i.Values |> List.contains name))
    let isType (name:StringLoc) = (m.TypeAssignments |> List.exists (fun t -> t.Name = name)) || (m.Imports |> List.exists (fun i -> i.Types |> List.contains name))
    let warn (prm:StringLoc) what =
        printWarning prm.Location (sprintf "'%s' means the parameter inside '%s' (X.683), also where asn1scc up to 4.9.250.0 took the %s '%s' of module '%s': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning" prm.Value tas.Name.Value what prm.Value m.Name.Value)
    tas.Parameters |> List.iter (fun prm ->
        match prm with
        | ValueParameter (_, s) when isValue s                      -> warn s "value"
        | TypeParameter s when isType s && isUsedInArgument s       -> warn s "type"
        | ValueParameter _ | TypeParameter _                        -> ())

/// Issue 506: an instance anywhere but at a type assignment takes the ACN specification of its parameterised type since 4.9.253.0
/// (not at a site with WITH COMPONENT(S)). For a reference to `Y ::= P{7}`: warnParameterisedSpec. May be removed after a few releases.
let private warnInstancesInsideTypes (r:AstRoot) (tas:TypeAssignment) : unit =
    let hasSpec md ts = (getModuleByName r md |> getTasByName ts).Type.acnInfo |> Option.exists (fun spec -> not (spec.acnProperties.IsEmpty && spec.children.IsEmpty))
    (match tas.Parameters with [] -> List.tail (typesIn tas.Type) | _ -> typesIn tas.Type) |> List.iter (fun t ->
        match t.Kind with
        | ReferenceType (md, ts, _, _::_) when not (hasWithComponents t) && hasSpec md ts ->
            printWarning ts.Location (sprintf "The ACN specification of the parameterised type '%s' applies here (asn1scc up to 4.9.252.0 ignored it): the encoding can differ from messages of earlier versions. A type assignment `X ::= %s{...}` used here avoids this warning" ts.Value ts.Value)
        | _ -> ())

let DoWork (r:AstRoot) : AstRoot =
    r.Files |> List.collect (fun f -> f.Modules) |> List.iter (fun m -> m.TypeAssignments |> List.iter (warnParameterNames m))
    let files = r.Files |> List.map (DoFile r)
    r.Files |> List.collect (fun f -> f.Modules) |> List.iter (fun m -> m.TypeAssignments |> List.iter (warnInstancesInsideTypes r))    // after the errors of the expansion
    { r with Files = files }
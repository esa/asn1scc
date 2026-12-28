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

module EnsureUniqueEnumNames

open FsUtils
open Asn1Ast
open System
open CloneTree
open CommonTypes
open Language


type private State =  string list


/// previousDoubleNames: the double names before the last pass. A pass that leaves the same ones would do so for ever.
let rec private handleEnumChoices (r:AstRoot) (renamePolicy:EnumRenamePolicy) (previousDoubleNames:string list) =
    let alternatives = [
        for m in r.Modules do
            for tas in m.TypeAssignments do
                for t in GetMySelfAndChildren tas.Type  do
                    match t.Kind with
                    | Choice(children)  -> yield! children
                    | _                 -> () ]
    let doubleEnumNames = alternatives |> List.map(fun x -> x.present_when_name) |> List.keepDuplicatesCaseInsensitive

    match doubleEnumNames with
    | []    -> r
    | _ when doubleEnumNames = previousDoubleNames ->
        let ch = alternatives |> List.find (fun ch -> doubleEnumNames |> Seq.exists ch.present_when_name.icompare)
        let policy = match renamePolicy with NoRenamePolicy -> 0 | SelectiveEnumerants -> 1 | AllEnumerants -> 2 | AlwaysPrefixTypeName -> 3
        raise (SemanticError (ch.Name.Location, sprintf "The name '%s' of this CHOICE alternative is not unique and -renamePolicy %d cannot change it. Use -renamePolicy 0 or 3, or rename the alternative" ch.Name.Value policy))
    | _     ->
        let CloneType (old:Asn1Type) m (key:list<string>) (cons:Constructors<State>) (state:State) =
            let CloneChild s (ch:ChildInfo) =
                let t,ns = cons.cloneType ch.Type m (key@[ch.Name.Value]) cons s
                let newUniqueName =
                    match state |> Seq.exists (ch.present_when_name.icompare) with
                    | false     -> ch.present_when_name
                    | true      ->
                        let aaaa = key |> List.rev |> List.map ToC |> Seq.skipWhile(fun x -> ch.present_when_name.Contains x) |> Seq.toList
                        match aaaa with
                        | z1::_     -> z1 + "_" + ch.present_when_name
                        // every part of the path is in the name already: the whole path tells the alternative u of `u CHOICE { u ... }` from the outer one (Issue 540)
                        | []        -> (key@[ch.Name.Value]) |> List.map ToC |> String.concat "_"

                {ch with Type = t; present_when_name = ToC2 newUniqueName},ns

            match old.Kind with
            | Choice(children)    ->
                //let newChildren, finalState = children |> foldMap CloneChild state
                let newChildren, finalState =
                    match renamePolicy with
                    | AlwaysPrefixTypeName
                    | NoRenamePolicy           -> children, state
                    | SelectiveEnumerants      -> children |> foldMap CloneChild state
                    | AllEnumerants            ->
                        let newChildren, finalState = children |> foldMap CloneChild state
                        let newPrefix = newChildren |> List.map(fun itm -> itm.present_when_name.Replace(ToC2 itm.Name.Value,"")) |> List.maxBy(fun prf -> prf.Length)
                        let newChildren =
                                children |> List.map(fun ch -> {ch with present_when_name = newPrefix + ch.present_when_name})

                        newChildren, finalState
                {old with Kind =  Choice(newChildren)}, finalState
            | _             -> defaultConstructors.cloneType old m key cons state

        let newTree = CloneTree r {defaultConstructors with cloneType =  CloneType; } doubleEnumNames |> fst
        handleEnumChoices newTree  renamePolicy doubleEnumNames


type FieldPrefixReasonToChange =
    | FieldIsKeyword
    | FieldIsAlsoType of string
    | FieldIsAlsoModule of string
    override this.ToString() =
        match this with
        | FieldIsKeyword            -> "FieldIsKeyword"
        | FieldIsAlsoType tasName   -> "FieldIsAlsoType " + tasName
        | FieldIsAlsoModule modName -> "FieldIsAlsoModule " + modName

type FieldPrefState = {
    curChildName : string
    reasonToChange : FieldPrefixReasonToChange
}
let rec private handleSequencesAndChoices (r:AstRoot) ((lang, lm): ProgrammingLanguage*LanguageMacros) (renamePolicy:FieldPrefix)=
    let cmp (s1:string) (s2:string) =
        match lm.lg.isCaseSensitive with
        | true -> s1 = s2
        | false -> s1.icompare s2
    match renamePolicy with
    | FieldPrefixAuto           ->
        let invalidComponentNames = seq {
            for m in r.Modules do
                for tas in m.TypeAssignments do
                    for t in GetMySelfAndChildren tas.Type  do
                        match t.Kind with
                        | Sequence(children)
                        | Choice(children)  ->
                            let names =
                                children |>
                                List.choose(fun x ->
                                    let isKeyword = lm.lg.Keywords |> Seq.exists(cmp (lm.lg.getChildInfoName x) )
                                    //In ASN.1 a type assignment name starts with a Capital letter while a field name starts with a small letter.
                                    //So, in case sensitive languages, the type assignment name will never conflict with a field name.
                                    //In case insensitive languages, however, the type assignment name may conflict with a field name.
                                    let conflictingTas =
                                        match lm.lg.isCaseSensitive with
                                        | true     -> None
                                        | false   ->
                                            m.TypeAssignments |> Seq.tryFind(fun tas -> cmp (ToC (lm.lg.getChildInfoName x)) (ToC r.args.TypePrefix + tas.Name.Value) )
                                    //if the target language supports modules, then a field name may conflict with a module name
                                    //(e.g. Ada, which is case insensitive: "timeWindow : TimeWindow.T" hides package TimeWindow).
                                    //cmp is case sensitive in case sensitive languages, so there a field name (small letter) never matches a module name (capital letter).
                                    let confilectingModuleName =
                                        match lm.lg.hasModules with
                                        | false     -> None
                                        | true   ->
                                            r.Modules |> Seq.tryFind(fun m -> cmp (ToC (lm.lg.getChildInfoName x)) (ToC m.Name.Value) )

                                    match isKeyword , conflictingTas, confilectingModuleName with
                                    | true, _, _       -> Some {curChildName = (lm.lg.getChildInfoName x); reasonToChange = FieldIsKeyword}
                                    | false, (Some tas), _   -> Some {curChildName = (lm.lg.getChildInfoName x); reasonToChange = (FieldIsAlsoType tas.Name.Value)}
                                    | false, None, Some m    -> Some {curChildName = (lm.lg.getChildInfoName x); reasonToChange = (FieldIsAlsoModule m.Name.Value)}
                                    | false, None, None    -> None  )
                                //List.map(fun x -> x.CName lang)
                            yield! names
                        | _                 -> () } |> Seq.toList


        match invalidComponentNames with
        | []    -> r
        | _     ->
            let CloneType (old:Asn1Type) m (key:list<string>) (cons:Constructors<List<FieldPrefState>>) (state:List<FieldPrefState>) =
                let CloneChild s (ch:ChildInfo) =
                    let parentTypeName = key |> Seq.StrJoin "."
                    let t,ns = cons.cloneType ch.Type m (key@[ch.Name.Value]) cons s
                    let newUniqueName =
                        match state |> Seq.tryFind(fun z -> (cmp (lm.lg.getChildInfoName ch) z.curChildName) )with
                        | None     -> lm.lg.getChildInfoName ch
                        | Some fps      ->
                            let newPrefix = key |> List.rev |> List.map ToC |> Seq.skipWhile(fun x -> (lm.lg.getChildInfoName ch).Contains x) |> Seq.head
                            let fieldName = newPrefix + "_" + (lm.lg.getChildInfoName ch)
                            if r.args.targetLanguages |> Seq.exists ((=) lang) then
                                match fps.reasonToChange with
                                | FieldIsKeyword            -> printfn "[INFO] Renamed field \"%s\" in type \"%s\" to \"%s\" (\"%s\" is a %A keyword)" (lm.lg.getChildInfoName ch) parentTypeName fieldName (lm.lg.getChildInfoName ch) lang
                                | FieldIsAlsoType tasName   -> printfn "[INFO] Renamed field \"%s\" in type \"%s\" to \"%s\" (Ada naming conflict with the field type \"%s\")" (lm.lg.getChildInfoName ch) parentTypeName fieldName tasName
                                | FieldIsAlsoModule modName   -> printfn "[INFO] Renamed field \"%s\" in type \"%s\" to \"%s\" (Ada naming conflict with the Module \"%s\")" (lm.lg.getChildInfoName ch) parentTypeName fieldName modName

                            fieldName
                    let newCh0 = {ch with Type = t}
                    let newCh = lm.lg.setChildInfoName newCh0 newUniqueName
                    newCh, ns
                    //match lang with
                    //| ProgrammingLanguage.C     -> {ch with Type = t; c_name = ToC2 newUniqueName},ns
                    //| ProgrammingLanguage.Scala -> {ch with Type = t; scala_name = ToC2 newUniqueName},ns
                    //| ProgrammingLanguage.Ada   -> {ch with Type = t; ada_name = ToC2 newUniqueName},ns

                match old.Kind with
                | Choice(children)
                | Sequence(children)    ->
                    let newChildren, finalState = children |> foldMap CloneChild state
                    match old.Kind with
                    | Choice(children)    -> {old with Kind =  Choice(newChildren)}, finalState
                    | Sequence(children)  -> {old with Kind =  Sequence(newChildren)}, finalState
                    | _                   -> raise (BugErrorException "impossible case in handleSequencesAndChoices")
                | _             -> defaultConstructors.cloneType old m key cons state

            let newTree = CloneTree r {defaultConstructors with cloneType =  CloneType; } invalidComponentNames |> fst
            handleSequencesAndChoices newTree (lang,lm) renamePolicy
    | FieldPrefixUserValue userValue    ->
        let CloneType (old:Asn1Type) m (key:list<string>) (cons:Constructors<State>) (state:State) =
            match old.Kind with
            | Choice(children)
            | Sequence(children)    ->
                let newChildren, finalState =
                    let newChildren =
                        children |> List.map(fun ch -> lm.lg.setChildInfoName ch (userValue + lm.lg.getChildInfoName ch))
                        (*
                        match lang with
                        | ProgrammingLanguage.C->
                            children |> List.map(fun ch -> {ch with c_name = ToC (userValue + ch.c_name)})
                        | ProgrammingLanguage.Scala->
                            children |> List.map(fun ch -> {ch with scala_name = ToC (userValue + ch.scala_name)})
                        | ProgrammingLanguage.Ada   ->
                            children |> List.map(fun ch -> {ch with ada_name = ToC(userValue + ch.ada_name)})
                        *)
                    newChildren, state
                match old.Kind with
                | Choice(children)    -> {old with Kind =  Choice(newChildren)}, finalState
                | Sequence(children)  -> {old with Kind =  Sequence(newChildren)}, finalState
                | _                   -> raise (BugErrorException "impossible case in handleSequencesAndChoices")
            | _             -> defaultConstructors.cloneType old m key cons state

        let newTree = CloneTree r {defaultConstructors with cloneType =  CloneType; } [] |> fst
        newTree  //no recursion is allowed in user defined value since the prefix value is constant.



let rec private handleEnums (r:AstRoot) (renamePolicy:EnumRenamePolicy) ((lang, lm): ProgrammingLanguage*LanguageMacros) =

    let enumNames =
        seq {
            for m in r.Modules do
                for tas in m.TypeAssignments do
                    for t in GetMySelfAndChildren tas.Type  do
                        match t.Kind with
                        | Enumerated(items) ->
                            let names = items |> List.map(fun x -> lm.lg.getNamedItemBackendName0 x)
                            yield! names
                        | _                 -> ()
        } |> Seq.toList
    let valueNames = r.Modules |> List.collect (fun m -> m.ValueAssignments |> List.map (fun vas -> ToC vas.Name.Value))

    // Only the enumerants are renamed here. q/issues.md Issue 487 (cycle fe1): a name that only values share (the same value
    // name in two modules, a value name that is a keyword of the language) stayed in this list for ever and the function
    // did not terminate; the value names are made unique by AcnCreateFromAntlr.uniqueValueNames.
    let doubleEnumNames =
        let enumNameSet = enumNames |> List.map (fun n -> match lm.lg.isCaseSensitive with true -> n | false -> n.ToLowerInvariant()) |> Set.ofList
        enumNames@valueNames@(lm.lg.Keywords |> Set.toList ) |> (List.keepDuplicates lm.lg.isCaseSensitive) |>
        List.filter (fun n -> enumNameSet.Contains (match lm.lg.isCaseSensitive with true -> n | false -> n.ToLowerInvariant()))

    match doubleEnumNames with
    | []    -> r
    | _     ->
        let CloneType (old:Asn1Type) m (key:list<string>) (cons:Constructors<State>) (state:State) =
            match old.Kind with
            | Enumerated(items)    ->
                let copyItem (old:NamedItem) =
                    let newUniqueName =
                        match state |> Seq.exists ((r.args.getBasicLang lang).cmp (lm.lg.getNamedItemBackendName0 old)) with
                        | false     -> lm.lg.getNamedItemBackendName0 old
                        | true      ->
                            // None: every part of the path is in the name already (the guard below ends the loop)
                            match key |> List.rev |> List.map ToC |> Seq.skipWhile(fun x -> (lm.lg.getNamedItemBackendName0 old).Contains x) |> Seq.tryHead with
                            | Some newPrefix    -> newPrefix + "_" + (lm.lg.getNamedItemBackendName0 old)
                            | None              -> lm.lg.getNamedItemBackendName0 old
                    lm.lg.setNamedItemBackendName0 old newUniqueName
                let newItems =
                    match renamePolicy with
                    | AlwaysPrefixTypeName     (* to be handled later when typedefname is known*)
                    | NoRenamePolicy           -> items
                    | SelectiveEnumerants      -> items |> List.map copyItem
                    | AllEnumerants            ->
                        let newPrefix = items |> List.map copyItem |> List.map(fun itm -> (lm.lg.getNamedItemBackendName0 itm).Replace(ToC2 itm.Name.Value,"")) |> List.maxBy(fun prf -> prf.Length)
                        items|>
                            List.map(fun itm ->
                                let oldName = lm.lg.getNamedItemBackendName0 itm
                                let newName = newPrefix + oldName
                                lm.lg.setNamedItemBackendName0 itm newName)

                {old with Kind =  Enumerated(newItems)}, state
            | _             -> defaultConstructors.cloneType old m key cons state

        let newTree = CloneTree r {defaultConstructors with cloneType =  CloneType; } doubleEnumNames |> fst
        // Cycle fe1: a pass that renames nothing leaves the same list for the next one: the function never returned (Python: an item
        // is a member of its class and keeps its name)
        let items (r:AstRoot) =
            r.Modules |> List.collect (fun m -> m.TypeAssignments) |> List.collect (fun tas -> GetMySelfAndChildren tas.Type |> Seq.toList) |>
            List.collect (fun t -> match t.Kind with Enumerated items -> items | _ -> [])
        let names (r:AstRoot) = items r |> List.map lm.lg.getNamedItemBackendName0
        match names newTree = names r with
        | false -> handleEnums newTree renamePolicy (lang,lm)
        | true  ->
            let isDouble itm = doubleEnumNames |> List.exists ((r.args.getBasicLang lang).cmp (lm.lg.getNamedItemBackendName0 itm))
            let itm = items r |> List.find isDouble
            let policy = match renamePolicy with NoRenamePolicy -> 0 | SelectiveEnumerants -> 1 | AllEnumerants -> 2 | AlwaysPrefixTypeName -> 3
            raise (SemanticError (itm.Name.Location, sprintf "The name '%s' of this ENUMERATED item is not unique and -renamePolicy %d cannot change it in the generated %A code. Use -renamePolicy 0 or 3, or rename the item" itm.Name.Value policy lang))


let DoWork (ast:AstRoot) (lms:(ProgrammingLanguage*LanguageMacros) list)  =
    let enumRenamePolicy = ast.args.renamePolicy
    let r2 =
        match enumRenamePolicy with
        | AlwaysPrefixTypeName     (* to be handled later when typedefname is known*)
        | NoRenamePolicy           -> ast
        | _                                             ->
            let r1 = handleEnumChoices ast  enumRenamePolicy []

            lms |> List.fold ( fun r z -> handleEnums r enumRenamePolicy z ) r1
    match ast.args.fieldPrefix with
    | None  -> r2
    | Some fldPrefixPolicy    ->
        //let r3_c = handleSequencesAndChoices r2 ProgrammingLanguage.C fldPrefixPolicy
        //let r3_ada = handleSequencesAndChoices r3_c ProgrammingLanguage.Ada fldPrefixPolicy
        //let r3_scala = handleSequencesAndChoices r3_ada ProgrammingLanguage.Scala fldPrefixPolicy
        //r3_scala
        lms |> List.fold ( fun r z -> handleSequencesAndChoices r z fldPrefixPolicy ) r2

module DAstProgramUnit
open System
open System.Numerics
open System.IO

open FsUtils
open CommonTypes
open AbstractMacros
open DAst
open DAstUtilFunctions
open Language


let private getTypeDependencies (t:Asn1Type) : (TypeAssignmentInfo list )
    =
    let prms = t.acnParameters |> List.choose(fun z -> match z.asn1Type with AcnGenericTypes.AcnPrmRefType (mdName,tsName) -> Some ({TypeAssignmentInfo.modName = mdName.Value; tasName = tsName.Value}) | _ -> None )
    DastFold.foldAsn1Type
        t
        ()
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o newBase us -> prms)
        (fun o sqo child ->  child@prms)
        (fun _ _ ch newChild -> newChild@prms, ())
        (fun _ _ _ _ -> prms, ())
        (fun o sq (children,_) -> (children |> List.collect id)@prms)
        (fun _ _ ch newChild -> newChild@prms, ())
        (fun o ch (children, _) -> (children|> List.collect id)@prms)
        (fun o ref baseType -> ref.AsTypeAssignmentInfo::prms@baseType)
        (fun o newKind  -> newKind@prms)


let private getImportedModules (files: Asn1File list) (t:Asn1Type) =
    let rec getImportedModules_aux (t:Asn1Type) =
        seq {
            yield t.moduleName
            match t.Kind with
            | SequenceOf      seqOf    -> yield! getImportedModules_aux seqOf.childType
            | Sequence        seq ->
                for c in seq.children do
                    match c with
                    | Asn1Child c -> yield! getImportedModules_aux c.Type
                    | AcnChild  _ -> ()
            | Choice          ch ->
                for c in ch.children do
                    yield! getImportedModules_aux c.chType
            | ReferenceType   o ->
                let md = files |> Seq.collect(fun f -> f.Modules) |> Seq.find(fun m -> m.Name.Value = o.baseInfo.modName.Value)
                let ts = md.TypeAssignments |> Seq.find(fun  ts -> ts.Name.Value = o.baseInfo.tasName.Value)
                yield! getImportedModules_aux ts.Type
            | _ -> ()
        } |> Seq.distinct |> Seq.toList
    getImportedModules_aux t

/// The modules of the ENUMERATED and string types of the ACN-inserted fields that the functions of t encode: the ASN.1 need not import them
let rec private getAcnFieldModules (t:Asn1Type) : string list =
    match t.Kind with
    | SequenceOf    sqof    -> getAcnFieldModules sqof.childType
    | Sequence      sq      -> sq.children |> List.collect (fun ch ->
            match ch with
            | Asn1Child c   -> getAcnFieldModules c.Type
            | AcnChild c    -> match c.Type with Asn1AcnAst.AcnReferenceToEnumerated {modName = md} | Asn1AcnAst.AcnReferenceToIA5String {modName = md} -> [md.Value] | _ -> [])
    | Choice        ch      -> ch.children |> List.collect (fun c -> getAcnFieldModules c.chType)
    | ReferenceType ref when ref.baseInfo.hasExtraConstrainsOrChildrenOrAcnArgs -> getAcnFieldModules ref.resolvedType
    | _                     -> []

let rec private  getTypeDependencies2 (t:Asn1Type) : (TypeAssignmentInfo list )    =
    let prms = t.acnParameters |> List.choose(fun z -> match z.asn1Type with AcnGenericTypes.AcnPrmRefType (mdName,tsName) -> Some ({TypeAssignmentInfo.modName = mdName.Value; tasName = tsName.Value}) | _ -> None )
    match t.Kind with
    | Integer      _             -> prms
    | Real         _             -> prms
    | IA5String    _             -> prms
    | OctetString  _             -> prms
    | NullType     _             -> prms
    | BitString    _             -> prms
    | Boolean      _             -> prms
    | Enumerated   _             -> prms
    | ObjectIdentifier _         -> prms
    | SequenceOf    sqof         -> prms@(getTypeDependencies2 sqof.childType)
    | Sequence      children     -> prms@(children.Asn1Children |> List.collect (fun ch -> getTypeDependencies2 ch.Type))
    | Choice        children     -> prms@(children.children |> List.collect (fun ch -> getTypeDependencies2 ch.chType))
    | ReferenceType ref          -> ref.AsTypeAssignmentInfo::prms
    | TimeType  _                -> prms

let internal sortTypes (typesToSort: Asn1Type list) (imports :TypeAssignmentInfo list) =
    let allNodes =
        typesToSort |>
        List.choose( fun tas ->
            match tas.typeAssignmentInfo with
            | Some (TypeAssignmentInfo tasInfo)  -> Some ( (tasInfo, getTypeDependencies2 tas ))
            | Some (ValueAssignmentInfo _)
            | None          -> raise (BugErrorException "All TypeAssignments must have tasInfo") )
    // the type of an ACN parameter may be of a module that the ASN.1 does not import
    let ofOtherUnits = allNodes |> List.collect snd |> List.distinct |> List.except (imports @ (allNodes |> List.map fst))
    let independentNodes = allNodes |> List.filter(fun (_,list) -> List.isEmpty list) |> List.map(fun (n,l) -> n)
    let dependentNodes = allNodes |> List.filter(fun (_,list) -> not (List.isEmpty list) )
    let sortedTypeAss =
        DoTopologicalSort (imports @ ofOtherUnits @ independentNodes) dependentNodes
            (fun cyclicTasses ->
                match cyclicTasses with
                | []    -> BugErrorException "Impossible"
                | (m1,deps) ::_ ->
                    let printTas (md:TypeAssignmentInfo, deps: TypeAssignmentInfo list) =
                        sprintf "Type assignment '%s.%s' depends on : %s" md.modName md.tasName (deps |> List.map(fun z -> "'" + z.modName + "." + z.tasName + "'") |> Seq.StrJoin ", ")
                    let cycTasses = cyclicTasses |> List.map printTas |> Seq.StrJoin "\n\tand\n"
                    SemanticError(emptyLocation, sprintf "Cyclic Types detected:\n%s\n"  cycTasses)                    )
    sortedTypeAss

//let internal createProgramUnits0 (args:CommandLineSettings) (files: Asn1File list)  (lm:LanguageMacros) =
//    {ProgramUnit.name = ToC m.Name.Value; specFileName = specFileName; bodyFileName=bodyFileName; sortedTypeAssignments = sortedTypes; valueAssignments = valueAssignments; importedProgramUnits = importedProgramUnits; tetscase_specFileName=tetscase_specFileName; tetscase_bodyFileName=tetscase_bodyFileName; tetscase_name=tetscase_name; importedTypes= importedTypes; importedUserModules=importedUserModules}

let internal createProgramUnits (args:CommandLineSettings) (files: Asn1File list)  (lm:LanguageMacros)  =
    match lm.lg.hasModules with
    | false     ->
        files |>
        List.map(fun f ->
            let modulesSet = f.Modules |> List.map(fun x -> x.Name.Value) |> Set.ofList
            let fileTases =
                seq {
                    for m in f.Modules do
                        for tas in m.TypeAssignments do
                            yield (tas.AsTypeAssignmentInfo m.Name.Value, tas)
                } |> Seq.toList
            let fileValueAssignments = f.Modules |> List.collect(fun m -> m.ValueAssignments)
            let tasSet = Map.ofList fileTases
            let fileTypes = fileTases |> List.map snd |> List.map(fun t -> t.Type)
            let valueAssignments = f.Modules |> Seq.collect(fun v -> v.ValueAssignments)
            let thisFileModules = f.Modules |> List.map(fun x -> x.Name.Value)
            let importedModules =
                f.Modules |>
                Seq.collect(fun m -> m.Imports) |>
                Seq.filter(fun m -> not (thisFileModules |> Seq.exists ((=) m.Name.Value) )) |>
                Seq.toList

            let importedProgramUnits =
                (importedModules |> List.map (fun imp -> imp.Name.Value))@(fileTypes |> List.collect getAcnFieldModules |> List.except thisFileModules) |>
                List.map(fun imp ->
                    let impFile = files |> Seq.find(fun f -> f.Modules |> Seq.exists (fun md -> md.Name.Value = imp) )
                    impFile.FileNameWithoutExtension) |>
                Seq.distinct |> Seq.toList

            let importedTypes =
                importedModules |>
                Seq.collect(fun imp -> imp.Types |> List.map (fun impType ->{TypeAssignmentInfo.modName = imp.Name.Value; tasName = impType.Value}  )) |>
                Seq.distinct |> Seq.toList

            let sortedTypes =
                sortTypes fileTypes importedTypes |>
                List.choose(fun ref ->
                    match tasSet.TryFind ref with
                    | Some vl -> Some vl
                    | None    -> None (*raise(SemanticError(emptyLocation, sprintf "Type assignment %s.%s cannot be resolved within program unit %s" ref.modName ref.tasName f.FileNameWithoutExtension))*)
                )

            let mappingFunctionsModules = sortedTypes |> List.map(fun t -> GetMySelfAndChildren t.Type |> List.map(fun q -> q.MappingFunctionsModules) |> List.collect id) |> List.collect id
            let importedUserModules = mappingFunctionsModules@(args.mappingFunctionsModule |> Option.toList) |> List.distinct
            let specFileName = f.FileNameWithoutExtension + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension
            let bodyFileName = f.FileNameWithoutExtension+"."+lm.lg.BodyExtension
            let testcase_specFileName = f.FileNameWithoutExtension+"_auto_tcs"+ lm.lg.SpecNameSuffix+"."+lm.lg.SpecExtension
            let testcase_bodyFileName = f.FileNameWithoutExtension+"_auto_tcs."+lm.lg.BodyExtension
            let testcase_name = f.FileNameWithoutExtension+"_auto_tcs"
            {ProgramUnit.name = f.FileNameWithoutExtension; specFileName = specFileName; bodyFileName=bodyFileName; sortedTypeAssignments = sortedTypes; valueAssignments = fileValueAssignments; importedProgramUnits = importedProgramUnits; testcase_specFileName=testcase_specFileName; testcase_bodyFileName=testcase_bodyFileName; testcase_name=testcase_name; importedTypes= []; importedUserModules=importedUserModules})
    | true   ->
        let typesMap =
            files |>
            List.collect(fun f -> f.Modules) |>
            List.collect(fun m ->
                m.TypeAssignments |> List.map(fun tas -> tas.AsTypeAssignmentInfo m.Name.Value, tas)
            ) |> Map.ofList

        files |>
        List.collect(fun f -> f.Modules |> List.map (fun m -> f,m)) |>
        List.map(fun (f,m) ->
            let moduleTypes = m.TypeAssignments |> List.map(fun x -> x.Type)
            let valueAssignments = m.ValueAssignments



            let importedTypes =
                m.Imports |>
                Seq.collect(fun imp -> imp.Types |> List.map (fun impType ->{TypeAssignmentInfo.modName = imp.Name.Value; tasName = impType.Value})) |>
                Seq.distinct |> Seq.toList
            let sortedTypes = sortTypes moduleTypes importedTypes |> List.filter(fun z -> z.modName = m.Name.Value) |> List.map(fun ref -> typesMap.[ref])

            //debug start
            //sortedTypes |> Seq.iter(fun tas -> printfn "%s\t%d\n" tas.Name.Value tas.Name.Location.srcLine)
            //debug end
            let depTypesFromOtherModules =
                sortedTypes |>
                List.collect (fun t -> getTypeDependencies t.Type) |>
                List.filter (fun t -> t.modName <> m.Name.Value)
            let importedProgramUnitsFromVases =
                valueAssignments |>
                List.collect(fun z -> getImportedModules files z.Type) |>
                List.filter(fun z -> ToC z <> ToC m.Name.Value) |>
                List.map (fun z -> ToC z)

            let importedProgramUnitsFromTasses =
                depTypesFromOtherModules |> Seq.map(fun ti -> ToC ti.modName) |> Seq.distinct |> Seq.toList
            let acnFieldUnits = moduleTypes |> List.collect getAcnFieldModules |> List.except [m.Name.Value] |> List.map ToC
            let importedProgramUnitsFromDirectImports =
                m.Imports |> List.map (fun im -> ToC im.Name.Value) |> List.filter(fun z -> ToC z <> ToC m.Name.Value)
            let importedProgramUnits = importedProgramUnitsFromTasses@importedProgramUnitsFromVases@importedProgramUnitsFromDirectImports@acnFieldUnits |> Seq.distinct |> Seq.toList


            let importedTypes =
                depTypesFromOtherModules |>
                List.collect(fun ts ->
                    let t = typesMap.[ts]
                    let allTypes = GetMySelfAndChildren t.Type


                    let aaa =
                        allTypes |>
                        List.choose (fun t ->
                            let rtlPrimitive =
                                match t.Kind with
                                | Integer _
                                | Real _
                                | Boolean _
                                | NullType _ -> true
                                | _     -> false
                            lm.lg.getFuncNameGeneric2 t.typeDefinitionOrReference) |>
                            //getFuncNameGeneric2 args t.tasInfo t.inheritInfo rtlPrimitive t.typeDefinitionOrReference) |>
                        List.map(fun td -> (ToC ts.modName) + "." + td) |> List.distinct

                    aaa) |> List.distinct
                //Seq.map(fun ti -> (ToC ti.modName) + "." + (ToC (args.TypePrefix + ti.tasName)) ) |> Seq.distinct |> Seq.toList

            let mappingFunctionsModules = sortedTypes |> List.map(fun t -> GetMySelfAndChildren t.Type |> List.map(fun q -> q.MappingFunctionsModules) |> List.collect id) |> List.collect id |> List.distinct
            let importedUserModules = mappingFunctionsModules@(args.mappingFunctionsModule |> Option.toList) |> List.distinct
            let specFileName, bodyFileName, testcase_specFileName, testcase_bodyFileName, testcase_name =
                match lm.lg.isFilenameCaseSensitive with
                    | true ->
                        // Python imports reference the file name, which in that case is case sensitive
                        let specFileName = ToC m.Name.Value + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension
                        let bodyFileName = ToC m.Name.Value + "." + lm.lg.BodyExtension
                        let testcase_specFileName = ToC m.Name.Value + "_auto_tcs" + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension
                        let testcase_bodyFileName = ToC m.Name.Value + "_auto_tcs." + lm.lg.BodyExtension
                        let testcase_name = ToC (m.Name.Value+"_auto_tcs")
                        specFileName, bodyFileName, testcase_specFileName, testcase_bodyFileName, testcase_name
                    | false ->
                        let specFileName = ToC (m.Name.Value.ToLower()) + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension
                        let bodyFileName = ToC (m.Name.Value.ToLower()) + "." + lm.lg.BodyExtension
                        let testcase_specFileName = ToC (m.Name.Value.ToLower()) + "_auto_tcs" + lm.lg.SpecNameSuffix + "." + lm.lg.SpecExtension
                        let testcase_bodyFileName = ToC (m.Name.Value.ToLower()) + "_auto_tcs." + lm.lg.BodyExtension
                        //let importedProgramUnits = m.Imports |> List.map (fun im -> ToC im.Name.Value)
                        let testcase_name = ToC (m.Name.Value.ToLower()+"_auto_tcs")
                        specFileName, bodyFileName, testcase_specFileName, testcase_bodyFileName, testcase_name
            {ProgramUnit.name = ToC m.Name.Value; specFileName = specFileName; bodyFileName=bodyFileName; sortedTypeAssignments = sortedTypes; valueAssignments = valueAssignments; importedProgramUnits = importedProgramUnits; testcase_specFileName=testcase_specFileName; testcase_bodyFileName=testcase_bodyFileName; testcase_name=testcase_name; importedTypes= importedTypes; importedUserModules=importedUserModules})



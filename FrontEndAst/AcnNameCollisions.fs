/// Names of ACN fields and parameters in the generated code, and the front-end check that no two of them get the same
/// name (q/issues.md Issue 114).
///
/// The generated code names an ACN field after its path (AcnCreateFromAntlr.getAcnDeterminantLongName: the type
/// assignment and the path joined with `_`, `-` mapped to `_`), which is not one-to-one: `a.b-h.n` and `a-b.h.n` are
/// both `Top_a_b_h_n`, a component `x-elm` next to a SEQUENCE OF `x` gives `x.#.n` and `x-elm.n` the same name, and Ada
/// does not distinguish `b-H` from `b-h`. The C and Ada declarations of such locals are merged by their text, so one
/// variable would hold both fields. The compiler rejects such a grammar with a located error that names both fields;
/// renaming an ACN field changes neither the encoding nor the ASN.1 types.
module AcnNameCollisions

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open Language


/// --acn-v2: name of the AcnInsertedFieldRef local variable called `name` in the caller:
/// ToC name, with the suffix "_ref" when that would clash with a keyword of the
/// target language or, in a case-insensitive language (Ada), with a module
/// (package) or type name, which the local would hide (e.g. "type", or
/// "parameterReportStructureType" hiding package ParameterReportStructureType).
let deferredDetLocalName (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (name: string) : string =
    let cName = ToC name
    let same (a: string) (b: string) =
        if lm.lg.isCaseSensitive then a = b else a.ToUpperInvariant() = b.ToUpperInvariant()
    let isKeyword = lm.lg.Keywords |> Seq.exists (same cName)
    let hidesModuleOrType =
        not lm.lg.isCaseSensitive
        && (r.modulesMap |> Map.exists (fun modName _ -> same cName (ToC modName))
            || r.typeAssignmentsMap |> Map.exists (fun _ tas -> same cName (lm.lg.getTypeDefinition tas.Type.FT_TypeDefinition).typeName))
    if isKeyword || hidesModuleOrType then cName + "_ref" else cName

let private deferredDetRefNameWith (nameOf: ReferenceToType -> string) (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (identity: ReferenceToType) : string =
    match identity.ToScopeNodeList |> List.tryLast with
    | Some (PRM _) -> nameOf identity
    | _ -> deferredDetLocalName r lm ((identity.AcnAbsPath |> List.skip 2 |> String.concat "_").Replace("#", "elm"))

/// --acn-v2: name of the AcnInsertedFieldRef local that holds the ACN field `identity`
/// (determinantIdentity) in the function that declares it: the field's path from its
/// type assignment (`detail`, `header_detail`), unique in every function because the
/// front end rejects two fields whose names coincide (checkAst; q/issues.md Issues 52,
/// 114). A parameter of the outermost function keeps its parameter name.
let deferredDetRefName (r: Asn1AcnAst.AstRoot) (lm: LanguageMacros) (identity: ReferenceToType) : string =
    deferredDetRefNameWith AcnCreateFromAntlr.getAcnDeterminantName r lm identity


/// The RefTypeArgument link of each ACN parameter (parameter id -> the determinant passed to it), built once per
/// dependency list (moved from BackendAst/AbsentHolder.fs: the name check below needs the identity of a parameter).
let private paramLinksCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<AcnInsertedFieldDependencies, Map<ReferenceToType, Determinant>>()

let paramLinks (deps: AcnInsertedFieldDependencies) : Map<ReferenceToType, Determinant> =
    paramLinksCache.GetValue(deps, fun deps ->
        deps.acnDependencies
        |> List.choose (fun d ->
            match d.dependencyKind with
            | AcnDepRefTypeArgument prm -> Some (prm.id, d.determinant)
            | _ -> None)
        |> List.rev
        |> Map.ofList)

/// --acn-v2: the ACN field an AcnInsertedFieldRef stands for (q/issues.md Issue 52).
/// Every AcnInsertedFieldRef, a formal parameter or a local, holds one ACN field;
/// the backend matches them by this id, never by name (two fields with the same
/// name shared one local). A parameter added by closure conversion stands for the
/// field it was created for (AstRoot.closureParamDeterminants); any other parameter
/// for what its RefTypeArgument link passes, followed up to the field. A parameter
/// without either (a parameter of the outermost function) stands for itself.
let rec paramIdIdentity (r: AstRoot) (deps: AcnInsertedFieldDependencies) (prmId: ReferenceToType) : ReferenceToType =
    match r.closureParamDeterminants.TryFind prmId with
    | Some fieldId -> fieldId
    | None ->
        match (paramLinks deps).TryFind prmId with
        | Some (AcnChildDeterminant ac)      -> ac.id
        | Some (AcnParameterDeterminant prm) -> paramIdIdentity r deps prm.id
        | None                               -> prmId

let determinantIdentity (r: AstRoot) (deps: AcnInsertedFieldDependencies) (det: Determinant) : ReferenceToType =
    match det with
    | AcnChildDeterminant ac      -> ac.id
    | AcnParameterDeterminant prm -> paramIdIdentity r deps prm.id


/// The scope a generated name lives in. A field's value locals (`asn1SccUint` / `flag` ...) and its --acn-v2
/// AcnInsertedFieldRef local are of different types: a value local and a ref local of two fields with one name do not
/// compile (C: conflicting types; Ada: conflicting declarations), they never share a variable, and they need not meet
/// in one function at all (`Tm [] { len, tm-len, ... }`: value local `Tm_len`, ref local `tm_len`). So names are
/// compared within each kind; parameters (`AcnInsertedFieldRef*` with --acn-v2, values in a legacy function) are
/// compared with both.
type private NameSpace =
    | ValueLocal
    | RefLocal

/// One generated name of an ACN field or parameter: the field it stands for (determinantIdentity), how the error
/// message names it, and where.
type private NameOwner = {
    space    : NameSpace
    identity : ReferenceToType
    text     : string
    loc      : SrcLoc
    name     : string
    /// 0 for the local / parameter itself, 1 for a derived name (the error message prefers the former)
    rank     : int
}

/// The ACN fields and the ACN parameters of a type, with the types it references (expanded tree).
let rec private fieldsAndParams (t: Asn1Type) : AcnChild list * AcnParameter list =
    let below =
        match t.Kind with
        | Sequence sq ->
            sq.children |> List.map (fun c ->
                match c with
                | Asn1Child c -> fieldsAndParams c.Type
                | AcnChild ac -> [ac], [])
        | Choice ch           -> ch.children |> List.map (fun c -> fieldsAndParams c.Type)
        | SequenceOf sqf      -> [fieldsAndParams sqf.child]
        | ReferenceType rt    -> [fieldsAndParams rt.resolvedType]
        | Integer _ | Real _ | IA5String _ | NumericString _ | OctetString _ | NullType _ | TimeType _ | BitString _
        | Boolean _ | Enumerated _ | ObjectIdentifier _ -> []
    (below |> List.collect fst), t.acnParameters @ (below |> List.collect snd)

/// Every ACN field / parameter of one type assignment must get generated names of its own (compared without regard to
/// case, as Ada does), else a located error names the two fields. The names, as the backends build them:
/// - the local / parameter: getAcnDeterminantLongName (C, Ada, Scala, Rust = AcnChild.c_name; Python has names of its own,
///   unique by construction, pythonLocalName: its grammars are checked with the names of the other languages);
/// - the derived locals: `<name>_is_initialized` (AcnSequence), `<name>NN` and `<name>NN_is_initialized` of a
///   determinant with several dependencies (AcnDependencies, MultiAcnUpdate);
/// - --acn-v2: `<name>_tmp` (DAstACNDeferred), the AcnInsertedFieldRef local (deferredDetRefName, also with "_ref",
///   compared with the other ref locals and the parameters only: NameSpace).
/// The parameters: those of the type assignment, and with --acn-v2 also those of its reference sites, explicit or added
/// by closure conversion (a parameter stands for the field passed to it, determinantIdentity: a parameter and its own
/// field may share a name); legacy names a reference site's parameter only in its MultiAcnUpdate locals (`NN`). The fields of one type assignment include those of the types it references (their ids
/// start with the type assignment). Names of different type assignments never meet in one function.
let checkAst (r: AstRoot) (deps: AcnInsertedFieldDependencies) (lms: (ProgrammingLanguage * LanguageMacros) list) (acnDeferred: bool) : unit =
    let longName = AcnCreateFromAntlr.getAcnDeterminantLongName
    let depCount =
        deps.acnDependencies |> List.countBy (fun d -> d.determinant.id) |> Map.ofList
    let multiUpdateNames (id: ReferenceToType) (name: string) =
        match depCount.TryFind id with
        | Some k when k > 1 ->
            [0 .. k - 1] |> List.collect (fun i ->
                let nn = sprintf "%s%02d" name i
                [nn; nn + "_is_initialized"])
        | Some _ | None -> []
    let fieldOwners (ac: AcnChild) =
        let n = longName ac.id
        let deferredValueNames, refNames =
            match acnDeferred with
            | true  -> [n + "_tmp"], (lms |> List.map (fun (_, lm) -> deferredDetRefNameWith longName r lm ac.id) |> List.distinct)
            | false -> [], []
        let values =
            (n, 0) :: (([n + "_is_initialized"] @ multiUpdateNames ac.id n @ deferredValueNames) |> List.map (fun x -> x, 1))
            |> List.map (fun (name, rank) -> ValueLocal, name, rank)
        let refs = refNames |> List.map (fun name -> RefLocal, name, 1)
        values @ refs
        |> List.map (fun (space, name, rank) -> {space = space; identity = ac.id; text = sprintf "ACN field '%s'" (AcnClosureConversion.acnPathText ac.id); loc = ac.Name.Location; name = name; rank = rank})
    let paramOwners (prm: AcnParameter) =
        let n = longName prm.id
        let identity = paramIdIdentity r deps prm.id
        let text =
            match r.closureParamDeterminants.ContainsKey prm.id, prm.id.ToScopeNodeList |> List.rev with
            | true, _ :: boundary ->
                sprintf "ACN field '%s' (passed to '%s' as parameter '%s')" (AcnClosureConversion.acnPathText identity) (AcnClosureConversion.acnPathText (ReferenceToType (List.rev boundary))) prm.name
            | true, [] | false, _ -> AcnClosureConversion.describeDeterminant (AcnParameterDeterminant prm)
        // legacy ACN inlines a parameterised type at its reference site and names such a parameter only in the
        // MultiAcnUpdate locals of the enclosing function (`Top_r1_len00`, the arguments are used in its place);
        // --acn-v2 makes every parameter a parameter of a specialised function
        let own =
            match acnDeferred, prm.id.ToScopeNodeList with
            | true, _                    -> [ValueLocal, n, 0; RefLocal, n, 0]
            | false, [MD _; TA _; PRM _] -> [ValueLocal, n, 0]
            | false, _                   -> []
        own @ (multiUpdateNames prm.id n |> List.map (fun x -> ValueLocal, x, 1))
        |> List.map (fun (space, name, rank) -> {space = space; identity = identity; text = text; loc = prm.loc; name = name; rank = rank})
    let locKey (l: SrcLoc) = l.srcFilename, l.srcLine, l.charPos
    r.Files |> List.collect (fun f -> f.Modules) |> List.collect (fun m -> m.TypeAssignments) |> List.iter (fun ta ->
        let fields, prms = fieldsAndParams ta.Type
        let owners =
            (fields |> List.distinctBy (fun ac -> ac.id) |> List.collect fieldOwners)
            @ (prms |> List.distinctBy (fun p -> p.id) |> List.collect paramOwners)
        let collisions =
            owners
            |> List.groupBy (fun o -> o.space, AcnClosureConversion.generatedNameKey o.name)
            |> List.choose (fun (_, os) ->
                // one owner per identity (the first in the source), in source order
                match os |> List.groupBy (fun o -> o.identity) |> List.map (fun (_, xs) -> xs |> List.minBy (fun o -> locKey o.loc, o.rank)) |> List.sortBy (fun o -> locKey o.loc) with
                | first :: (_ :: _ as rest) -> Some (first, List.last rest)
                | [_] | []                  -> None)
        match collisions |> List.sortBy (fun (first, later) -> locKey later.loc, first.rank + later.rank, first.name.Length) with
        | [] -> ()
        | (first, later) :: _ ->
            let names =
                match first.name = later.name with
                | true  -> sprintf "the same name '%s' in the generated code" first.name
                | false -> sprintf "the names '%s' and '%s' in the generated code, which differ only in case (Ada does not distinguish them)" first.name later.name
            let msg = sprintf "Name collision of ACN fields: %s and %s get %s. Rename one of them." first.text later.text names
            raise (SemanticError (later.loc, msg)))

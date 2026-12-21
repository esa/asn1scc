module AcnChoice

open System.Numerics

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language

open AcnHelpers
open AcnExternalField


let createChoiceFunction (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Choice) (typeDefinition:TypeDefinitionOrReference) (defOrRef:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (children:ChChildInfo list) (acnPrms:DastAcnParameter list)  (us:State)  =
    let choice_uper                         =  lm.acn.Choice
    let choiceChildAlwaysAbsent             =  lm.acn.ChoiceChildAlwaysAbsent
    let choiceChild                         =  lm.acn.ChoiceChild
    let choice_Enum                         =  lm.acn.Choice_Enum
    let choiceChild_Enum                    =  lm.acn.ChoiceChild_Enum
    let choice_preWhen                      =  lm.acn.Choice_preWhen
    let choiceChild_preWhen                 =  lm.acn.ChoiceChild_preWhen
    let choiceChild_preWhen_int_condition   =  lm.acn.ChoiceChild_preWhen_int_condition
    let choiceChild_preWhen_str_condition   =  lm.acn.ChoiceChild_preWhen_str_condition

    let isAcnChild (ch:ChChildInfo) = match ch.Optionality with  Some (ChoiceAlwaysAbsent) -> false | _ -> true
    let acnChildren = children |> List.filter isAcnChild
    let alwaysAbsentChildren = children |> List.filter (isAcnChild >> not)
    let children =
        match lm.lg.acn.choice_handle_always_absent_child with
        | false     -> acnChildren
        | true   -> acnChildren@alwaysAbsentChildren     //in Spark, we have to cover all cases even the ones that are always absent due to SPARK strictness


    let nMax = BigInteger(Seq.length acnChildren) - 1I
    //let nBits = (GetNumberOfBitsForNonNegativeInteger (nMax-nMin))
    let nIndexSizeInBits = (GetNumberOfBitsForNonNegativeInteger (BigInteger (acnChildren.Length - 1)))
    let sChoiceIndexName = (ToC t.id.AsString) + "_index_tmp"
    let ec =
        match o.acnProperties.enumDeterminant with
        | Some _            ->
            let dependency = deps.acnDependencies |> List.find(fun d -> d.asn1Type = t.id)
            match dependency.dependencyKind with
            | Asn1AcnAst.AcnDepChoiceDeterminant (enm, _, _)  -> CEC_enum (enm, dependency.determinant)
            | _                                         -> raise(BugErrorException("unexpected dependency type"))
        | None              ->
            match children |> Seq.exists(fun c -> not (Seq.isEmpty c.acnPresentWhenConditions)) with
            | true           -> CEC_presWhen
            | false          -> CEC_uper

    // cycle pw4: what the decoder switches on (DecodeOutcome.EnumSelector: an item local, the number in the local of an
    // INTEGER field, an --acn-v2 deferred ref); once per CHOICE (originalDeterminantField scans every dependency),
    // forced only in the CEC_enum arms
    let enumSelector =
        lazy (
            match ec with
            | CEC_enum (_, determinant) -> DecodeOutcome.enumSelector r deps determinant
            | CEC_uper
            | CEC_presWhen              -> raise (BugErrorException "enumSelector of a CHOICE without an ENUMERATED determinant"))

    // cycle 15q S7: decode, present-when values that cover every value of the condition's field (no error arm)
    let bPresentWhenCovered =
        match ec, codec with
        | CEC_presWhen, CommonTypes.Decode  -> DecodeOutcome.acnPresentWhenCovers deps t o
        | CEC_presWhen, CommonTypes.Encode
        | CEC_uper, (CommonTypes.Decode | CommonTypes.Encode)
        | CEC_enum _, (CommonTypes.Decode | CommonTypes.Encode) -> false
    // coverage step 14c3: one alternative with a coded index: the index is not read (DecodeOutcome.choiceOneAlternative)
    let bOneAlternative =
        match ec, codec with
        | CEC_uper, CommonTypes.Decode      -> DecodeOutcome.choiceOneAlternative lm o
        | CEC_uper, CommonTypes.Encode
        | CEC_enum _, _
        | CEC_presWhen, _                   -> false
    let localVariables =
        match ec, codec, bOneAlternative with
        | _, CommonTypes.Encode, _          -> []
        | CEC_enum _, CommonTypes.Decode, _ -> []
        | CEC_presWhen, CommonTypes.Decode, _ -> []
        | CEC_uper, CommonTypes.Decode, true  -> []
        | CEC_uper, CommonTypes.Decode, false -> [(Asn1SIntLocalVariable (sChoiceIndexName, None))]

    let typeDefinitionName = defOrRef.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName//getTypeDefinitionName t.id.tasInfo typeDefinition
    let uperPresenceMask, extraComment =
        match acnChildren.Length with
        | 1 -> [], []
        | _ ->
            match ec with
            | CEC_uper          ->
                let indexSize = GetChoiceUperDeterminantLengthInBits acnChildren.Length.AsBigInt
                [{IcdRow.fieldName = "ChoiceIndex"; comments = [$"Special field used by ACN to indicate which choice alternative is present."]; sPresent="always" ;sType=IcdPlainType "unsigned int"; sConstraint=None; minLengthInBits = indexSize; maxLengthInBits=indexSize;sUnits=None; rowType = IcdRowType.LengthDeterminantRow; idxOffset = None}], []
            | CEC_enum (enm,d)  -> [],[]
            | CEC_presWhen      ->
                let extFields = acnChildren |> List.collect(fun c -> c.acnPresentWhenConditions) |> List.map(fun x -> "'" + x.relativePath.AsString + "'") |> Seq.distinct |> Seq.StrJoin ","
                let plural = if extFields.Contains "," then "s" else ""
                [],[$"Active alternative is determined by ACN using the field{plural}: %s{extFields}"]

    let icdFnc fieldName sPresent comments  =
        let chRows0, compositeChildren0 =
            acnChildren |>
            List.mapi(fun idx c ->
                    let childComments = c.Comments |> Seq.toList
                    let optionality =
                        match c.Optionality with
                        | Some(ChoiceAlwaysAbsent ) -> "never"
                        | Some(ChoiceAlwaysPresent)
                        | None ->
                            match ec with
                            | CEC_uper          ->
                                match acnChildren.Length <= 1 with
                                | true  -> "always"
                                | false -> sprintf "ChoiceIndex = %d" idx
                            | CEC_enum (enm,d)  ->
                                let refToStr id =
                                    match id with
                                    | ReferenceToType sn -> sn |> List.rev |> List.head |> (fun x -> x.AsString)
                                sprintf "%s = %s" (refToStr d.id) c.Name.Value
                            | CEC_presWhen      ->
                                let getPresenceSingle (pc:AcnGenericTypes.AcnPresentWhenConditionChoiceChild) =
                                    match pc with
                                    | AcnGenericTypes.PresenceInt   (rp, intLoc, _) -> sprintf "%s=%A" rp.AsString intLoc.Value
                                    | AcnGenericTypes.PresenceStr   (rp, strLoc) -> sprintf "%s=%A" rp.AsString strLoc.Value
                                c.acnPresentWhenConditions |> Seq.map getPresenceSingle |> Seq.StrJoin " AND "
                    match c.chType.icdTas with
                    | Some childIcdTas ->
                        match childIcdTas.canBeEmbedded with
                        | true -> childIcdTas.createRowsFunc c.Name.Value optionality childComments
                        | false ->
                            let sType = TypeHash childIcdTas.hash
                            let sConstraint = constraintsToIcdStr c.chType.ConstraintsAsn1Str
                            let icdRow = [{IcdRow.fieldName = c.Name.Value; comments = childComments; sPresent=optionality;sType=sType; sConstraint=sConstraint; minLengthInBits = c.chType.acnMinSizeInBits; maxLengthInBits=c.chType.acnMaxSizeInBits;sUnits=c.chType.unitsOfMeasure; rowType = IcdRowType.LengthDeterminantRow; idxOffset = None}]
                            let compChild = [childIcdTas]
                            icdRow, compChild
                    |None -> [],[]) |> List.unzip
        let chRows = chRows0 |> List.collect id
        let compositeChildren = compositeChildren0 |> List.collect id
        let icdRows = renumberIcdRows (uperPresenceMask@chRows)
        icdRows, compositeChildren

    let icd = {IcdArgAux.canBeEmbedded = false; baseAsn1Kind = (getASN1Name t); rowsFunc = icdFnc; commentsForTas=extraComment; scope="type"; name= None}


    let funcBody (us:State) (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) =
        let td = (lm.lg.getChoiceTypeDefinition o.typeDef).longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let acnSiblingMaxSize = children |> List.map (fun c -> c.chType.acnMaxSizeInBits) |> List.max
        let uperSiblingMaxSize = children |> List.map (fun c -> c.chType.uperMaxSizeInBits) |> List.max
        let handleChild (us:State) (idx:int) (child:ChChildInfo) =
            let chFunc = child.chType.getAcnFunction codec
            let sChildInitExpr = child.chType.initFunction.initExpressionFnc ()
            let sChildName = lm.lg.getAsn1ChChildBackendName child
            let sChildTypeDef = child.chType.typeDefinitionOrReference.longTypedefName2 (Some lm.lg) lm.lg.hasModules p.modName
            let childNestingScope =
                {nestingScope with
                    nestingLevel = nestingScope.nestingLevel + 1I
                    uperSiblingMaxSize = Some uperSiblingMaxSize
                    acnSiblingMaxSize = Some acnSiblingMaxSize
                    parents = (p, t) :: nestingScope.parents}
            let childContentResult, ns1 =
                match chFunc with
                | Some chFunc ->
                    let childP =
                        match codec, lm.lg.choiceChildDecodePath sChildTypeDef sChildName with
                        | Decode, Some customPath -> {CodegenScope.modName = p.modName; accessPath = customPath}
                        | _ ->
                            if lm.lg.acn.choice_requires_tmp_decoding && codec = Decode then
                                {CodegenScope.modName = p.modName; accessPath = AccessPath.valueEmptyPath ((lm.lg.getAsn1ChChildBackendName child) + "_tmp")}
                            else {p with accessPath = lm.lg.getChChildForKind p.accessPath (lm.lg.getAsn1ChChildBackendName child) child.chType.isIA5String child.chType.Kind codec}
                    chFunc.funcBody us acnArgs childNestingScope childP
                | None -> None, us

            let childContent_funcBody, childContent_localVariables, childContent_userDefFuncs, childContent_errCodes, auxiliaries =
                match childContentResult with
                | None              ->
                    match codec with
                    | Encode -> lm.lg.emptyStatement, [], [], [],[]
                    | Decode ->
                        let childp =
                            match lm.lg.acn.choice_requires_tmp_decoding with
                            | true ->   ({CodegenScope.modName = p.modName; accessPath = AccessPath.valueEmptyPath ((lm.lg.getAsn1ChChildBackendName child) + "_tmp")})
                            | false ->  ({p with accessPath = lm.lg.getChChild p.accessPath (lm.lg.getAsn1ChChildBackendName child) child.chType.isIA5String})
                        let decStatement =
                            match child.chType.ActualType.Kind with
                            | NullType _    -> lm.lg.decode_nullType (childp.accessPath.joined lm.lg)
                            | Sequence _    -> lm.lg.decodeEmptySeq (childp.accessPath.joined lm.lg)
                            | _             -> None
                        match decStatement with
                        | None -> lm.lg.emptyStatement,[], [], [], []
                        | Some ret ->
                            ret ,[],[],[], []

                | Some childContent -> childContent.funcBody,  childContent.localVariables, childContent.userDefinedFunctions, childContent.errCodes, childContent.auxiliaries

            let childBody =
                let sChoiceTypeName = typeDefinitionName
                match child.Optionality with
                | Some (ChoiceAlwaysAbsent) ->
                    // Only backends that keep the ALWAYS ABSENT alternatives (Ada, choice_handle_always_absent_child) get
                    // here. Encode: an arm of the case on the kind. Decode: an arm of the case on what selects the
                    // alternative (q/issues.md Issue 82): the decoded index (its value is idx), the ENUMERATED
                    // determinant local (the item's name); none for a determinant received as an Asn1UInt ref (the case
                    // has a `when others`) or present-when conditions (the if / elsif chain has an `else`).
                    let absentArm sCaseLabel soCovExempt =
                        Some (choiceChildAlwaysAbsent (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some defOrRef) child) (BigInteger idx) errCode.errCodeName sChoiceTypeName sCaseLabel soCovExempt codec)
                    match codec, ec with
                    // cycle g101-a: the validation at the entry of the encoder rejects the alternative (ASN1SCC-COV-012);
                    // not inside an --acn-v2 specialised function (no entry validation there)
                    | Encode, _         -> absentArm (idx.ToString()) (DastValidate2.entryValidationArmExemption lm t p.accessPath us.inSpecialisedBody)
                    | Decode, CEC_uper  ->
                        // coverage step 14g (K2): the index is decoded within 0 .. nMax and the case runs only when it is
                        // in that range (Choice_decode); the ALWAYS ABSENT alternatives come after the nMax + 1 others,
                        // so their arms cannot run. Not for the shapes without that check (one alternative, full index).
                        let soCovExempt =
                            match bOneAlternative, DecodeOutcome.acnChoiceFullIndex r deps lm o with
                            | false, None       -> Some (covExemptJustification "ASN1SCC-COV-001")
                            | false, Some _
                            | true, _           -> None
                        absentArm (idx.ToString()) soCovExempt
                    | Decode, CEC_enum (enm, _) ->
                        match enumSelector.Value with
                        | DecodeOutcome.EnumLocal ->
                            let enmItem = enm.enm.items |> List.find(fun itm -> itm.Name.Value = child.Name.Value)
                            let enumDefOrRef =
                                match p.modName = ToC enm.modName with
                                | true  -> ReferenceToExistingDefinition {ReferenceToExistingDefinition.programUnit = None; typedefName = ToC (r.args.TypePrefix + enm.tasName); definedInRtl = false}
                                | false -> ReferenceToExistingDefinition {ReferenceToExistingDefinition.programUnit = Some (ToC enm.modName); typedefName = ToC (r.args.TypePrefix + enm.tasName); definedInRtl = false}
                            absentArm (lm.lg.getNamedItemBackendName (Some enumDefOrRef) enmItem) None
                        // a case on a number: its `when others` covers the alternative
                        | DecodeOutcome.IntegerLocal
                        | DecodeOutcome.DeferredRef -> None
                    | Decode, CEC_presWhen -> None
                | Some (ChoiceAlwaysPresent)
                | None  ->
                    match ec with
                    | CEC_uper when bOneAlternative ->
                        Some (lm.uper.choice_one_alternative (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some defOrRef) child) childContent_funcBody)
                    | CEC_uper  ->
                        Some (choiceChild (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some defOrRef) child) (BigInteger idx) nIndexSizeInBits nMax childContent_funcBody sChildName sChildTypeDef sChoiceTypeName sChildInitExpr codec)
                    | CEC_enum (enm, determinant) ->
                        let getDefOrRef (a:Asn1AcnAst.ReferenceToEnumerated) =
                            match p.modName = ToC a.modName with
                            | true  -> ReferenceToExistingDefinition {ReferenceToExistingDefinition.programUnit = None; typedefName = ToC (r.args.TypePrefix + a.tasName); definedInRtl = false}
                            | false -> ReferenceToExistingDefinition {ReferenceToExistingDefinition.programUnit = Some (ToC a.modName); typedefName = ToC (r.args.TypePrefix + a.tasName); definedInRtl = false}


                        let enmItem = enm.enm.items |> List.find(fun itm -> itm.Name.Value = child.Name.Value)
                        // In deferred mode, the case discriminant is the deferred ref's
                        // .Value field (Asn1UInt) rather than the enum-typed determinant,
                        // so case branches must use the ACN-encoded integer literal.
                        // In legacy mode keep the enum literal name (preserves byte-identity).
                        // The value is the one the determinant field writes (its own acnEncodeValue),
                        // which can differ from the CHOICE parameter type's (encode-values on the field).
                        let enmCaseName =
                            let fieldItem () = determinantEnumItems deps determinant enm.enm |> List.find (fun itm -> itm.Name.Value = child.Name.Value)
                            match codec, enumSelector.Value with
                            | Decode, DecodeOutcome.IntegerLocal ->
                                (fieldItem ()).acnEncodeValue.ToString()
                            // q/issues.md Issue 460 (cycle ad1): the ref's unsigned value of a negative number
                            | Decode, DecodeOutcome.DeferredRef ->
                                lm.lg.acnDetValueLiteral DetAssigned (fieldItem ()).acnEncodeValue
                            | Decode, DecodeOutcome.EnumLocal
                            | Encode, (DecodeOutcome.EnumLocal | DecodeOutcome.IntegerLocal | DecodeOutcome.DeferredRef) ->
                                lm.lg.getNamedItemBackendName (Some (getDefOrRef enm)) enmItem
                        Some (choiceChild_Enum (p.accessPath.joined lm.lg) (lm.lg.getAccess p.accessPath) enmCaseName (lm.lg.presentWhenName (Some defOrRef) child) childContent_funcBody sChildName sChildTypeDef sChoiceTypeName sChildInitExpr codec)
                    | CEC_presWhen  ->
                        let handPresenceCond (cond:AcnGenericTypes.AcnPresentWhenConditionChoiceChild) =
                            match cond with
                            | PresenceInt  (relPath, intLoc, _)   ->
                                let extField = getExternalFieldChoicePresentWhen lm r deps t.id relPath
                                // Note: we always decode the external field as a asn1SccSint or asn1SccUint, therefore
                                // we do not need the exact integer class (i.e. bit width). However, some backends
                                // such as Scala requires the signedness to be passed.
                                let tp = getExternalFieldTypeChoicePresentWhen r deps t.id relPath
                                let unsigned =
                                    match tp with
                                    | Some (AcnInsertedType.AcnInteger int) -> int.isUnsigned
                                    | Some (AcnInsertedType.AcnNullType _) -> true
                                    | _ -> false
                                // q/issues.md Issue 460 (cycle ad1): an --acn-v2 parameter is a ref whose value is unsigned
                                let sLiteral =
                                    match r.args.acnDeferred, choicePresentWhenDeterminant deps t.id relPath with
                                    | true, Some (AcnParameterDeterminant _) -> lm.lg.acnDetValueLiteral DetCompared intLoc.Value
                                    | true, (Some (AcnChildDeterminant _) | None)
                                    | false, _                               -> lm.lg.asn1SccIntValueToString intLoc.Value unsigned
                                choiceChild_preWhen_int_condition extField sLiteral
                            | PresenceStr  (relPath, strVal)   ->
                                let strType =
                                    deps.acnDependencies |>
                                    List.filter(fun d -> d.asn1Type = t.id) |>
                                    List.choose(fun d ->
                                        match d.dependencyKind with
                                        | AcnDepPresenceStr(relPathCond, ch, str)  when relPathCond = relPath-> Some str
                                        | _     -> None) |> Seq.head
                                let extField0 = getExternalFieldChoicePresentWhen lm r deps t.id relPath
                                // Decoding: when the determinant is an ACN field of a SEQUENCE decoded in this same
                                // function (the CHOICE is decoded inline by it), name the local that holds the decoded
                                // string (Python: <parent identifier>_<name>; C / Ada: unchanged, the hook returns the name).
                                let extField =
                                    match codec with
                                    | Encode -> extField0
                                    | Decode ->
                                        let determinantParentId =
                                            deps.acnDependencies |>
                                            List.tryPick(fun d ->
                                                match d.dependencyKind with
                                                | AcnDepPresenceStr(relPathCond, _, _) when d.asn1Type = t.id && relPathCond = relPath ->
                                                    match d.determinant with
                                                    | AcnChildDeterminant acnCh -> acnCh.id.parentTypeId
                                                    | AcnParameterDeterminant _ -> None
                                                | AcnDepPresenceStr _
                                                | AcnDepIA5StringSizeDeterminant _
                                                | AcnDepSizeDeterminant _
                                                | AcnDepSizeDeterminant_bit_oct_str_contain _
                                                | AcnDepRefTypeArgument _
                                                | AcnDepPresenceBool
                                                | AcnDepPresence _
                                                | AcnDepChoiceDeterminant _ -> None)
                                        let parentScope =
                                            determinantParentId |>
                                            Option.bind (fun parentId -> nestingScope.parents |> List.tryFind (fun (_, pt) -> pt.id = parentId))
                                        match parentScope with
                                        | Some (ps, _) -> lm.lg.acnStringDeterminantDecodedLocal (ps.accessPath.asIdentifier lm.lg) extField0
                                        | None -> extField0
                                let arrNulls = [0 .. ((int strType.maxSize.acn) - strVal.Value.Length)]|>Seq.map(fun x -> lm.vars.PrintStringValueNull())
                                let bytesStr =
                                    let baseBytes = System.Text.Encoding.ASCII.GetBytes strVal.Value
                                    match lm.lg.nullTerminatorByte with
                                    | Some nullByte -> Array.append baseBytes [| nullByte |]
                                    | None -> baseBytes
                                choiceChild_preWhen_str_condition extField strVal.Value arrNulls bytesStr
                        let conds = child.acnPresentWhenConditions |>List.map handPresenceCond
                        let pp, _ = joinedOrAsIdentifier lm codec p
                        // bIsPrimitive = true when:
                        // - no ACN function (NULL/empty-SEQUENCE with childContentResult=None)
                        // - NullType child even with ACN function (Python Copy-decoding returns Some
                        //   from createNullTypeFunction but NullType has no decode_acn method)
                        let bIsPrimitive =
                            childContentResult.IsNone ||
                            (match child.chType.ActualType.Kind with NullType _ -> true | _ -> false)
                        // cycle 15q S7: the last alternative of a chain that covers its field is a plain else
                        let bCoveringLast = bPresentWhenCovered && idx = children.Length - 1
                        Some (choiceChild_preWhen pp (lm.lg.getAccess p.accessPath) (lm.lg.presentWhenName (Some defOrRef) child) childContent_funcBody conds (idx=0) sChildName sChildTypeDef sChoiceTypeName sChildInitExpr bIsPrimitive [] bCoveringLast codec)
            // An ALWAYS ABSENT alternative only rejects its selection: the locals of its
            // (not emitted) codec are unused (Ada -gnatwe; e.g. an IA5String alternative
            // excluded by WITH COMPONENTS, PUS-C advanced subtyping-with-components).
            let childContent_localVariables =
                match child.Optionality with
                | Some ChoiceAlwaysAbsent           -> []
                | Some ChoiceAlwaysPresent | None   -> childContent_localVariables
            // coverage step 12b: the arm (the index of the uPER-like encoding, then the child)
            let armOutcome =
                let childOutcome = childContentResult |> Option.map (fun c -> c.encOutcome) |> Option.defaultValue EncodeOutcome.noWrite
                match child.Optionality, ec with
                | Some ChoiceAlwaysAbsent, _                    -> lm.lg.encodeTemplateOutcome EncChoiceAbsentArm
                | (Some ChoiceAlwaysPresent | None), CEC_uper   -> EncodeOutcome.sequence [lm.lg.encodeTemplateOutcome EncRtlWritesOnly; childOutcome]
                | (Some ChoiceAlwaysPresent | None), CEC_enum _
                | (Some ChoiceAlwaysPresent | None), CEC_presWhen -> childOutcome
            [{|childBody=childBody; lvs=childContent_localVariables; userDefFuncs=childContent_userDefFuncs; errCodes=childContent_errCodes; auxiliaries=auxiliaries; hasContent=childContentResult.IsSome; encOutcome=armOutcome|}], ns1

        let childrenStatements00, ns = children |> List.mapi (fun i x -> i,x)  |> foldMap (fun us (i,x) ->  handleChild us i x) us
        let childrenStatements0 = childrenStatements00 |> List.collect id
        let childrenStatements = childrenStatements0 |> List.choose(fun (s) -> s.childBody)
        let childrenLocalvars = childrenStatements0 |> List.collect(fun (s) -> s.lvs)
        let childrenUserDefFuncs = childrenStatements0 |> List.collect(fun s -> s.userDefFuncs)
        let childrenErrCodes = childrenStatements0 |> List.collect(fun (s) -> s.errCodes)
        let childrenAuxiliaries = childrenStatements0 |> List.collect(fun (a) -> a.auxiliaries)
        // A decoder that selects the alternative from a determinant (not from a decoded index)
        // and whose alternatives have no ACN content (NULL) never reads the bitstream
        // (acn-v2: CHOICE with a determinant parameter, PUS-C S2 AuxiliaryData).
        let bBsIsUnReferenced =
            let noChildContent = childrenStatements0 |> List.forall (fun s -> not s.hasContent)
            match ec, codec with
            | CEC_uper, Decode when bOneAlternative -> noChildContent      // coverage step 14c3: no index read
            | CEC_uper, _               -> false
            | _, Encode                 -> false
            | CEC_enum _, Decode
            | CEC_presWhen, Decode      -> noChildContent

        let choiceContent, resultExpr =
            let pp, resultExpr = joinedOrAsIdentifier lm codec p
            let access = lm.lg.getAccess p.accessPath
            // coverage step 12e: the update of the determinant, earlier in this function, switched on the same selector
            // with a failing default arm, and every alternative it accepts has an arm here (none is always absent)
            let soCovExempt =
                match codec, ec, alwaysAbsentChildren with
                | Encode, (CEC_enum _ | CEC_presWhen), [] ->
                    nestingScope.selectorExemption (choiceSelectorKey pp access) "ASN1SCC-COV-004" |> Option.map covExemptJustification
                | Decode, CEC_enum (enm, determinant), [] ->
                    match enumSelector.Value with
                    // coverage step 14c3: the determinant was decoded earlier in this function (AcnSequence: its local
                    // holds an item on every path that keeps ret TRUE), and every item of the field has an alternative here
                    | DecodeOutcome.EnumLocal ->
                        let itemNames = determinantEnumItems deps determinant enm.enm |> List.map (fun itm -> itm.Name.Value) |> Set.ofList
                        let childNames = children |> List.map (fun c -> c.Name.Value) |> Set.ofList
                        match itemNames = childNames with
                        | true  -> nestingScope.selectorExemption (getExternalField lm r deps t.id) "ASN1SCC-COV-008" |> Option.map covExemptJustification
                        | false -> None
                    // coverage step 14e (E4): an --acn-v2 specialised CHOICE decoder receives its determinant as an
                    // AcnInsertedFieldRef. When the field is an ACN ENUMERATED field (decoded by a switch with a failing
                    // default arm, or assigned its only item; not -eee) of a SEQUENCE that holds this CHOICE, every caller
                    // decoded it before the call (the front end requires the field before its dependent; an ACN field is
                    // never optional) and stored the value of an item; every item has an alternative here
                    | DecodeOutcome.DeferredRef ->
                        let itemNames = determinantEnumItems deps determinant enm.enm |> List.map (fun itm -> itm.Name.Value) |> Set.ofList
                        let childNames = children |> List.map (fun c -> c.Name.Value) |> Set.ofList
                        let fieldDecodedBefore =
                            match originalDeterminantField deps determinant with
                            | Some ({Type = AcnReferenceToEnumerated fe} as field) when not (acnEnumEfficient r.args fe.enumerated) ->
                                let fieldPath = field.id.ToScopeNodeList
                                let holder = List.take (fieldPath.Length - 1) fieldPath
                                let choicePath = t.id.ToScopeNodeList
                                holder.Length < choicePath.Length && List.take holder.Length choicePath = holder
                            | Some _
                            | None -> false
                        // q/issues.md Issue 460 (cycle ad1 review F4): no marker for a negative item number (its case
                        // label is the ref's unsigned value, Ada `Asn1UInt'Last - k`, C a negative literal), which the
                        // classifiers (cov009 / cov009_ada) do not prove, as the decode contract has no RefValueIn for it
                        // (DecodeOutcome: labels >= 0)
                        let labelsNonNegative =
                            determinantEnumItems deps determinant enm.enm |> List.forall (fun itm -> itm.acnEncodeValue >= 0I)
                        match itemNames = childNames && fieldDecodedBefore && labelsNonNegative with
                        | true  -> Some (covExemptJustification "ASN1SCC-COV-009")
                        | false -> None
                    // cycle pw4: legacy, the local of an INTEGER field passed to the ENUMERATED parameter (any value)
                    | DecodeOutcome.IntegerLocal -> None
                | Encode, (CEC_enum _ | CEC_presWhen), _ :: _
                | Encode, CEC_uper, _
                | Decode, _, _                            -> None
            match ec with
            | CEC_uper        ->
                // coverage step 14c2a: 2^nIndexSizeInBits alternatives that cannot fail (DecodeOutcome.acnChoiceFullIndex)
                match codec, bOneAlternative, DecodeOutcome.acnChoiceFullIndex r deps lm o with
                | Decode, true, _                    -> String.concat "\n" childrenStatements, resultExpr
                | Decode, false, Some (nFullBits, _) -> lm.acn.Choice_fullIndex pp access childrenStatements sChoiceIndexName td nFullBits, resultExpr
                | Decode, false, None ->
                    let body =
                        match DecodeOutcome.acnChoiceFullIndexMayFail r deps lm o with
                        | Some (nFullBits, init) ->
                            // cycle 15t-a (R3, Ada only: ReadsCannotFail): 2^k present alternatives, some of which may
                            // fail or write no result: the unguarded full index, preceded by the init its arms need
                            let fullIndex = lm.acn.Choice_fullIndex pp access childrenStatements sChoiceIndexName td nFullBits
                            match init with
                            | DecodeOutcome.InitNone   -> fullIndex
                            | DecodeOutcome.InitResult -> lm.acn.Choice_fullIndex_init errCode.errCodeName + "\n" + fullIndex
                        | None -> choice_uper pp access childrenStatements nMax sChoiceIndexName td nIndexSizeInBits errCode.errCodeName codec
                    body, resultExpr
                | Encode, _, _                       -> choice_uper pp access childrenStatements nMax sChoiceIndexName td nIndexSizeInBits errCode.errCodeName codec, resultExpr
            | CEC_enum   enm  ->
                let extField = getExternalField lm r deps t.id
                // In deferred mode the case discriminant is Asn1UInt (det.Value),
                // so Ada needs an explicit when-others to cover the full integer
                // range. In legacy mode the discriminant is the enum type and
                // when-others would be redundant — Ada flags it as a warning,
                // which becomes an error under -gnatwe.
                // cycle pw4: decode, also the local of an INTEGER field (encode: unchanged)
                let bIsDeferred =
                    match codec, enumSelector.Value with
                    | Decode, (DecodeOutcome.IntegerLocal | DecodeOutcome.DeferredRef)
                    | Encode, DecodeOutcome.DeferredRef                                 -> true
                    | Decode, DecodeOutcome.EnumLocal
                    | Encode, (DecodeOutcome.EnumLocal | DecodeOutcome.IntegerLocal)    -> false
                choice_Enum pp access childrenStatements extField td errCode.errCodeName bIsDeferred soCovExempt codec, resultExpr
            | CEC_presWhen    -> choice_preWhen pp  access childrenStatements td errCode.errCodeName soCovExempt bPresentWhenCovered codec, resultExpr
        let choiceContent = lm.lg.generateChoiceProof r ACN t o choiceContent p.accessPath codec
        let aux = lm.lg.generateChoiceAuxiliaries r ACN t o nestingScope p.accessPath codec
        // coverage step 12b: one arm runs, then (C) the default arm of an invalid selector
        let encOutcome =
            // coverage step 14q: an exempted default arm (ASN1SCC-COV-004, the encode case of soCovExempt above)
            // returns FALSE itself (writes no ret)
            let defaultArm =
                let pp, _ = joinedOrAsIdentifier lm codec p
                match codec, ec, alwaysAbsentChildren with
                | Encode, (CEC_enum _ | CEC_presWhen), [] when (nestingScope.selectorExemption (choiceSelectorKey pp (lm.lg.getAccess p.accessPath)) "ASN1SCC-COV-004").IsSome ->
                    EncodeOutcome.noWrite
                | _ -> lm.lg.encodeTemplateOutcome EncChoiceDefaultArm
            encodeOutcomeOf codec (EncodeOutcome.sequence [EncodeOutcome.alternatives true (childrenStatements0 |> List.map (fun s -> s.encOutcome)); defaultArm])
        Some ({AcnFuncBodyResult.funcBody = choiceContent; errCodes = errCode::childrenErrCodes; localVariables = localVariables@childrenLocalvars; userDefinedFunctions=childrenUserDefFuncs; bValIsUnReferenced=false; bBsIsUnReferenced=bBsIsUnReferenced; resultExpr=resultExpr; auxiliaries=childrenAuxiliaries@aux; icdResult = Some icd; encOutcome = encOutcome}), ns


    let soSparkAnnotations = Some(sparkAnnotations lm (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) codec)


    AcnFunctionWrapper.createAcnFunction r deps lm codec t typeDefinition  isValidFunc  funcBody (fun atc -> true) soSparkAnnotations [] us, ec

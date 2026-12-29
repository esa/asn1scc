module AcnStrings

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


let createStringFunction (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) (typeDefinition:TypeDefinitionOrReference)  (defOrRef:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (uperFunc: UPerFunction) (us:State)  =
    let Acn_String_Ascii_FixSize                            = lm.acn.Acn_String_Ascii_FixSize
    let Acn_String_Ascii_Internal_Field_Determinant         = lm.acn.Acn_String_Ascii_Internal_Field_Determinant
    let Acn_String_Ascii_Null_Terminated                    = lm.acn.Acn_String_Ascii_Null_Terminated
    let Acn_String_Ascii_External_Field_Determinant         = lm.acn.Acn_String_Ascii_External_Field_Determinant
    let Acn_String_CharIndex_External_Field_Determinant     = lm.acn.Acn_String_CharIndex_External_Field_Determinant
    let Acn_IA5String_CharIndex_External_Field_Determinant  = lm.acn.Acn_IA5String_CharIndex_External_Field_Determinant

    let funcBody (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) (us:State) =
        let pp, resultExpr = adaptArgument lm codec p
        let td = (lm.lg.getStrTypeDefinition o.typeDef).longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let tk = lm.lg.getTypeDefinition t.FT_TypeDefinition
        let sType = lm.lg.getLongTypedefNameBasedOnModule tk p.modName
        // A string subtype whose typedef is the longer array of its base type (Str (SIZE(3)) of Str = IA5String
        // (SIZE(1..10)): an Ada String(1..11)) passes only its own characters + 1 to the ASCII RTL calls, which encode /
        // decode up to strVal'Length - 1 characters; before, the fixed-size encoder wrote the typedef's 10 characters
        // into a stream sized for 3 (Ada index check, out of bounds with -gnatp)
        let ppSub (nMax:BigInteger) =
            match typedefMaxSize r t > nMax with
            | true  -> lm.acn.Acn_String_Ascii_FixSize_prefix pp nMax
            | false -> pp
        let funcBodyContent, ns =
            match o.acnEncodingClass with
            | Acn_Enc_String_uPER  _ ->
                uperFunc.funcBody_e errCode nestingScope p true |> Option.map(fun x -> x.funcBody, x.errCodes, x.localVariables, x.auxiliaries, x.encOutcome), us
            | Acn_Enc_String_uPER_Ascii _ ->
                match o.maxSize.uper = o.minSize.uper with
                | true      ->
                    // coverage step 14j (G5): the fixed-size ASCII decode cannot fail (every byte is a character) and
                    // writes all of result: no error code
                    let body =
                        match codec, DecodeOutcome.acnStringAsciiFixSizeCannotFail lm o with
                        | Decode, true          -> lm.acn.Acn_String_Ascii_FixSize_cannotFail (ppSub o.maxSize.uper)
                        | Decode, false
                        | Encode, _             -> Acn_String_Ascii_FixSize (ppSub o.maxSize.uper) errCode.errCodeName ( o.maxSize.uper) sType codec
                    Some (body, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncStringFixedSize)), us
                | false     ->
                    let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (o.maxSize.acn - o.minSize.acn))
                    // (Ada checks the length first, as the uPER variable-size string)
                    Some (Acn_String_Ascii_Internal_Field_Determinant (ppSub o.maxSize.acn) errCode.errCodeName ( o.maxSize.acn) ( o.minSize.acn) nSizeInBits sType codec, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncStringVarSize)), us
            | Acn_Enc_String_Ascii_Null_Terminated (_,nullChars) ->
                Some (Acn_String_Ascii_Null_Terminated (ppSub o.maxSize.acn) errCode.errCodeName ( o.maxSize.acn) nullChars sType codec, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)), us
            | Acn_Enc_String_Ascii_External_Field_Determinant _ ->
                let extField = getExternalField lm r deps t.id
                Some(Acn_String_Ascii_External_Field_Determinant (ppSub o.maxSize.acn) errCode.errCodeName ( o.maxSize.acn) extField sType codec, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)), us
            | Acn_Enc_String_CharIndex_External_Field_Determinant _ ->
                let extField = getExternalField lm r deps t.id
                let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length-1))
                let encDecStatement =
                    match codec, DecodeOutcome.acnStringExtFieldCannotFail r deps lm t o, o.uperCharSet.Length = 128 with
                    // cycle 15t-a (R2, Ada only: ReadsCannotFail): an unsigned size field that cannot exceed the SIZE
                    // range and a full character index: no range check, the _FullRange RTL twin, no result
                    | Decode, true, _ -> lm.acn.Acn_String_CharIndex_External_Field_Determinant_fullRange pp extField td nBits
                    | _, _, false ->
                        let arrAsciiCodes = o.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
                        Acn_String_CharIndex_External_Field_Determinant pp errCode.errCodeName ( o.maxSize.acn) arrAsciiCodes (BigInteger o.uperCharSet.Length) extField td nBits sType codec
                    | _, _, true -> Acn_IA5String_CharIndex_External_Field_Determinant pp errCode.errCodeName o.maxSize.acn extField td nBits (nestingScope.acnOuterMaxSize - nestingScope.acnOffset) sType codec
                Some(encDecStatement, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)), us
            | Acn_Enc_String_Ascii_Deduced _ ->
                Some (lm.acn.str_ascii_deduced pp errCode.errCodeName o.maxSize.acn nestingScope.deducedTrailingBits sType codec, [errCode], [], [], (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)), us
        match funcBodyContent with
        | None -> None, ns
        | Some (funcBodyContent,errCodes, localVars, auxiliaries, encOutcome) ->
            let icd = AcnPrimitiveFactory.buildStringIcdAux t.acnAlignment o (getASN1Name t) (getASN1Name t) (constraintsToIcdStr (DAstAsn1.createStringFunction r t o)) t.unitsOfMeasure
            let funcBodyContent = DAstUPer.withStringTypedefPadding r lm codec t o p funcBodyContent
            Some ({AcnFuncBodyResult.funcBody = funcBodyContent; errCodes = errCodes; localVariables = localVars; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=auxiliaries; icdResult = Some icd; encOutcome = encodeOutcomeOf codec encOutcome} ), ns
    AcnPrimitiveFactory.createAsn1PrimitiveStateful r deps lm codec t typeDefinition isValidFunc [] us
        (fun us e acnArgs nestingScope p -> funcBody e acnArgs nestingScope p us)


let createAcnStringFunction (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (typeId : ReferenceToType) (t:Asn1AcnAst.AcnReferenceToIA5String)  (us:State)  =
    let Acn_String_Ascii_FixSize                            = lm.acn.Acn_String_Ascii_FixSize
    let Acn_String_Ascii_Internal_Field_Determinant         = lm.acn.Acn_String_Ascii_Internal_Field_Determinant
    let Acn_String_Ascii_Null_Terminated                     = lm.acn.Acn_String_Ascii_Null_Terminated
    let Acn_String_Ascii_External_Field_Determinant         = lm.acn.Acn_String_Ascii_External_Field_Determinant
    let Acn_String_CharIndex_External_Field_Determinant     = lm.acn.Acn_String_CharIndex_External_Field_Determinant
    let Acn_IA5String_CharIndex_External_Field_Determinant  = lm.acn.Acn_IA5String_CharIndex_External_Field_Determinant
    let typeDefinitionName = (lm.lg.getStrTypeDefinition t.str.typeDef).typeName

    let o = t.str
    let uper_funcBody (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) =
        let td =
            let md = r.GetModuleByName t.modName
            let tas = md.GetTypeAssignmentByName t.tasName r
            match tas.Type.ActualType.Kind with
            | Asn1AcnAst.IA5String     z -> (lm.lg.getStrTypeDefinition z.typeDef).longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
            | Asn1AcnAst.NumericString z -> (lm.lg.getStrTypeDefinition z.typeDef).longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
            | _                           -> raise(SemanticError(t.tasName.Location, (sprintf "Type assignment %s.%s does not point to a string type" t.modName.Value t.modName.Value)))
        let ii = p.accessPath.SequenceOfLevel + 1
        let i = sprintf "i%d" ii
        let lv = SequenceOfIndex (ii, None)
        let charIndex =
            match lm.lg.uper.requires_charIndex with
            | false     -> []
            | true   -> [IntegerLocalVariable ("charIndex", None)]
        let nStringLength =
            match o.minSize.uper = o.maxSize.uper with
            | true  -> []
            | false ->[lm.lg.uper.createLv "nStringLength"]
        let InternalItem_string_no_alpha = lm.uper.InternalItem_string_no_alpha
        let InternalItem_string_with_alpha = lm.uper.InternalItem_string_with_alpha
        let str_FixedSize       = lm.uper.str_FixedSize
        let str_VarSize         = lm.uper.str_VarSize
        let initExpr =
            match codec, lm.lg.decodingKind with
            | Decode, Copy -> Some (lm.lg.initializeString None (int o.maxSize.uper))
            | _ -> None
        let pp, resultExpr = joinedOrAsIdentifier lm codec p
        let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length-1))
        let internalItem =
            match o.uperCharSet.Length = 128 with
            | true  -> InternalItem_string_no_alpha pp errCode.errCodeName i codec
            | false ->
                let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length-1))
                let arrAsciiCodes = o.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
                InternalItem_string_with_alpha pp errCode.errCodeName td i (BigInteger (o.uperCharSet.Length-1)) arrAsciiCodes (BigInteger (o.uperCharSet.Length)) nBits  codec
        let nSizeInBits = GetNumberOfBitsForNonNegativeInteger (o.maxSize.uper - o.minSize.uper)
        let sqfProofGen = {
            SequenceOfLikeProofGen.t = Asn1TypeOrAcnRefIA5.AcnRefIA5 (typeId, t)
            acnOuterMaxSize = nestingScope.acnOuterMaxSize
            uperOuterMaxSize = nestingScope.uperOuterMaxSize
            nestingLevel = nestingScope.nestingLevel
            nestingIx = nestingScope.nestingIx
            acnMaxOffset = nestingScope.acnOffset
            uperMaxOffset = nestingScope.uperOffset
            nestingScope = nestingScope
            cs = p
            encDec = Some internalItem
            elemDecodeFn = None
            ixVariable = i
        }
        let introSnap = nestingScope.nestingLevel = 0I
        let auxiliaries, callAux = lm.lg.generateSequenceOfLikeAuxiliaries r ACN (StrType o) sqfProofGen codec

        // cycle 15t-a (R1): the _fullRange forms when the decode cannot fail (DecodeOutcome.acnInsertedStringCannotFail)
        let cannotFail = codec = Decode && DecodeOutcome.acnInsertedStringCannotFail lm o
        // as DAstUPer.createIA5StringFunction: no longer string is read than REQUIRED_BITS counts
        let noNarrowedMax =
            match codec with
            | Decode    -> DecodeOutcome.acnStringNarrowedMax o
            | Encode    -> None
        let internalItemFullRange () =
            match o.uperCharSet.Length = 128 with
            | true  -> lm.uper.InternalItem_string_no_alpha_fullRange pp i
            | false -> lm.uper.InternalItem_string_with_alpha_fullRange (p.accessPath.joined lm.lg) td i nBits
        // cycle 15w (S7): the fixed-size loop of an ACN-inserted string writes no result and cannot fail (as the ASN.1
        // string, DAstUPer: EncStringFixedSize). The other forms stay unknown: the variable-size templates rest on a
        // `pragma Assume` of the length (14q3), which must not become a basis for new cannot-fail facts; fragmented /
        // full-range forms are not needed by any shape yet.
        let funcBodyContent, localVariables, encOutcome =
            match o.minSize with
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper && cannotFail ->
                lm.uper.str_FixedSize_fullRange pp i (internalItemFullRange ()) o.minSize.uper nBits, charIndex@nStringLength, EncodeOutcome.unknown
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper && cannotFail ->
                lm.uper.str_VarSize_fullRange pp i (internalItemFullRange ()) o.minSize.uper o.maxSize.uper nSizeInBits nBits, charIndex@nStringLength, EncodeOutcome.unknown
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper=o.minSize.uper  ->
                str_FixedSize pp typeDefinitionName i internalItem o.minSize.uper nBits nBits 0I initExpr introSnap callAux codec, charIndex@nStringLength, encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncStringFixedSize)
            | _ when o.maxSize.uper < 65536I && o.maxSize.uper<>o.minSize.uper  ->
                str_VarSize pp (p.accessPath.joined lm.lg) typeDefinitionName i internalItem o.minSize.uper o.maxSize.uper nSizeInBits nBits nBits 0I initExpr callAux typeDefinitionName errCode.errCodeName noNarrowedMax codec, charIndex@nStringLength, EncodeOutcome.unknown
            | _                                                ->
                let funcBodyContent,localVariables = DAstUPer.handleFragmentationNarrowed noNarrowedMax lm typeDefinitionName p codec errCode ii o.uperMaxSizeInBits o.minSize.uper o.maxSize.uper internalItem nBits false true (lm.lg.encodeTemplateOutcome EncRtlWritesOnly) DecodeOutcome.Character
                DAstUPer.padNarrowedString lm pp noNarrowedMax o.maxSize.uper funcBodyContent,charIndex@localVariables, EncodeOutcome.unknown

        {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = lv::localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=auxiliaries; encOutcome = encOutcome}


    AcnPrimitiveFactory.createAcnOnlyPrimitive lm codec typeId us (fun errCode ->
        fun (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) ->
            let td = (lm.lg.getStrTypeDefinition o.typeDef).longTypedefName2 lm.lg.hasModules (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
            let pp, resultExpr = adaptArgument lm codec p
            let sType = (ToC typeId.dropModule.AsString)
            // as createStringFunction (ppSub): a field narrower than its local's typedef passes its own characters + 1
            let ppSub (nMax:BigInteger) =
                match acnStringTypedefMaxSize r t > nMax with
                | true  -> lm.acn.Acn_String_Ascii_FixSize_prefix pp nMax
                | false -> pp
            let funcBodyContent =
                match t.str.acnEncodingClass with
                | Acn_Enc_String_uPER_Ascii    _                                    ->
                    match t.str.maxSize.uper = t.str.minSize.uper with
                    | true      ->  Some (Acn_String_Ascii_FixSize (ppSub t.str.maxSize.uper) errCode.errCodeName ( t.str.maxSize.uper) sType codec, [], [], [], encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncStringFixedSize))
                    | false     ->
                        let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (o.maxSize.acn - o.minSize.acn))
                        Some (Acn_String_Ascii_Internal_Field_Determinant (ppSub t.str.maxSize.acn) errCode.errCodeName ( t.str.maxSize.acn) ( t.str.minSize.acn) nSizeInBits sType codec , [], [], [], EncodeOutcome.unknown)
                | Acn_Enc_String_Ascii_Null_Terminated (_, nullChars)   -> Some (Acn_String_Ascii_Null_Terminated (ppSub t.str.maxSize.acn) errCode.errCodeName ( t.str.maxSize.acn) nullChars (ToC typeId.dropModule.AsString) codec, [], [], [], encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly))
                | Acn_Enc_String_Ascii_External_Field_Determinant       _    ->
                    let extField = getExternalField lm r deps typeId
                    Some(Acn_String_Ascii_External_Field_Determinant (ppSub t.str.maxSize.acn) errCode.errCodeName ( t.str.maxSize.acn) extField sType codec, [], [], [], EncodeOutcome.unknown)
                | Acn_Enc_String_CharIndex_External_Field_Determinant   _    ->
                    let extField = getExternalField lm r deps typeId
                    let nBits = GetNumberOfBitsForNonNegativeInteger (BigInteger (t.str.uperCharSet.Length-1))
                    let encDecStatement =
                        match t.str.uperCharSet.Length = 128 with
                        | false ->
                            let arrAsciiCodes = t.str.uperCharSet |> Array.map(fun x -> BigInteger (System.Convert.ToInt32 x))
                            Acn_String_CharIndex_External_Field_Determinant pp errCode.errCodeName ( t.str.maxSize.acn) arrAsciiCodes (BigInteger t.str.uperCharSet.Length) extField td nBits sType codec
                        | true  -> Acn_IA5String_CharIndex_External_Field_Determinant pp errCode.errCodeName t.str.maxSize.acn extField td nBits (nestingScope.acnOuterMaxSize - nestingScope.acnOffset) sType codec
                    Some(encDecStatement, [], [], [], EncodeOutcome.unknown)
                | Acn_Enc_String_uPER    _                                         ->
                    let x = uper_funcBody errCode nestingScope p
                    Some(x.funcBody, x.errCodes, x.localVariables, x.auxiliaries, x.encOutcome)
                | Acn_Enc_String_Ascii_Deduced _ ->
                    Some (lm.acn.str_ascii_deduced pp errCode.errCodeName t.str.maxSize.acn nestingScope.deducedTrailingBits sType codec, [], [], [], EncodeOutcome.unknown)
            match funcBodyContent with
            | None -> None
            | Some (funcBodyContent,errCodes, lvs, auxiliaries, encOutcome) ->
                // ACN-inserted children referencing an IA5String TAS keep that
                // name on the ICD row ("IA5String (DeviceName)", roadmap A4).
                let icd =
                    AcnPrimitiveFactory.buildStringIcdAux t.acnAlignment o "IA5String" "IA5String" (constraintsToIcdStr (o.AllCons |> List.map DAstAsn1.foldStringCon)) None
                    |> icdAuxAddNamedTypeSuffix (Some t.tasName.Value)
                Some ({AcnFuncBodyResult.funcBody = funcBodyContent; errCodes = errCode::errCodes |> List.distinct ; localVariables = lvs; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=auxiliaries; icdResult = Some icd; encOutcome = encOutcome}))

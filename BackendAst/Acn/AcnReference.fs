module AcnReference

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


let emptyIcdFnc fieldName sPresent comments  = [],[]

// Construct the IcdArgAux that a reference type contributes to its parent's
// ICD.  Delegates the row generation to baseType.icdTas, optionally prefixed
// with a Length determinant row when the reference is a CONTAINING with
// LENGTH_EMBEDDED encoding.  Shared between the legacy inline path
// (createReferenceFunction_inline below) and the --acn-v2 deferred path
// (DAstACNDeferred.fs).  Without this delegation the deferred path used to
// emit None, which silently dropped every deferred reference (and all its
// transitive dependents) from the generated _new.html ICD.
let buildReferenceIcdArgAux
        (r: Asn1AcnAst.AstRoot)
        (t: Asn1AcnAst.Asn1Type)
        (o: Asn1AcnAst.ReferenceType)
        (baseType: Asn1Type) : IcdArgAux option =
    // Named-type identity of the referenced TAS ("INTEGER (I32)", roadmap A4)
    // is added centrally by AcnFunctionWrapper.createAcnFunction from the
    // resolved instance's inheritInfo - the delegation below must therefore
    // NOT suffix the rows again.
    let icdFnc, extraComment, name, refCanBeEmbedded =
        match r.args.generateAcnIcd with
        | true  ->
            match o.encodingOptions with
            | None ->
                let name =
                    match o.hasExtraConstrainsOrChildrenOrAcnArgs with
                    | false -> None
                    | true  ->
                        // In --acn-v2, closure conversion sets
                        // hasExtraConstrainsOrChildrenOrAcnArgs=true and appends
                        // acnArguments to EVERY cross-scope determinant reference,
                        // even a plain TAS reference the user wrote without extras
                        // (e.g. pdu10's `hdr Header`).  Using the usage-path RDD
                        // name (MyModule-PDU-hdr) then leaks the internal transform
                        // into the ICD; legacy mode names the table after the
                        // referenced TAS (Header).  Present the deferred reference
                        // as the referenced TAS so v2 matches legacy (roadmap B8).
                        match r.args.acnDeferred with
                        | true  -> None
                        | false -> Some t.id.AsString.RDD
                match baseType.icdTas with
                | Some baseTypeIcdTas ->
                    let icdFnc fieldName sPresent comments  =
                        let rows, compChildren = baseTypeIcdTas.createRowsFunc fieldName sPresent comments
                        // The reference's own unit (GitHub #433). Only for embedded rows: a
                        // composite type keeps its own table, whose rows are the referenced
                        // type's fields; its unit goes on the parent's row of the component.
                        match baseTypeIcdTas.canBeEmbedded with
                        | true  -> withUnitsOfMeasure t.unitsOfMeasure rows, compChildren
                        | false -> rows, compChildren
                    // A plain reference inherits the referenced type's embeddability,
                    // so a reference to a collapsible SEQUENCE OF (roadmap D2) inlines
                    // it into the parent just as an inline SEQUENCE OF child does
                    // (e.g. deduced MyPDU.items -> TLVList).
                    icdFnc, baseTypeIcdTas.comments, name, baseTypeIcdTas.canBeEmbedded
                | None -> emptyIcdFnc, [], name, false
            | Some encOptions ->
                let sContainerKind, sSizeUnit =
                    match encOptions.octOrBitStr with
                    | ContainedInOctString -> "OCTET STRING", "bytes"
                    | ContainedInBitString -> "BIT STRING", "bits"
                let lengthDetRow =
                    match encOptions.acnEncodingClass with
                    | SZ_EC_LENGTH_EMBEDDED nSizeInBits ->
                        [ {IcdRow.fieldName = "Length"; comments = [$"The number of {sSizeUnit} used in the encoding"]; sPresent="always";sType=IcdPlainType "INTEGER"; sConstraint=None; minLengthInBits = nSizeInBits ;maxLengthInBits=nSizeInBits;sUnits=None; rowType = IcdRowType.LengthDeterminantRow; idxOffset = None}]
                    | _ -> []
                let containingComments =
                    let sCaption = $"%s{sContainerKind} containing the encoding of %s{o.tasName.Value}"
                    match encOptions.acnEncodingClass with
                    | SZ_EC_ExternalField relPath  -> [sCaption; $"Size in %s{sSizeUnit} is given by the external field %s{relPath.AsString}"]
                    | SZ_EC_LENGTH_EMBEDDED _      -> [sCaption]    // the size source is documented by the Length row
                    | SZ_EC_FIXED_SIZE             -> [sCaption]
                    | SZ_EC_TerminationPattern _   -> [sCaption]
                    | SZ_EC_Deduced                -> [sCaption]
                match baseType.icdTas with
                | Some baseTypeIcdTas ->
                    let icdFnc fieldName sPresent comments  =
                        let rows, compChildren = baseTypeIcdTas.createRowsFunc fieldName sPresent comments
                        lengthDetRow@rows |> List.mapi(fun i rw -> {rw with idxOffset = Some (i+1)}), compChildren
                    // A CONTAINING carrier keeps its own table and is never inlined
                    // into its parent, even when the contained type is an embeddable
                    // SEQUENCE OF / primitive: the octet/bit-string framing boundary
                    // must stay visible (roadmap D2 "not the direct target of a
                    // CONTAINING clause").
                    icdFnc, (containingComments@baseTypeIcdTas.comments), Some (t.id.AsString.RDD + "_OCT_STR"), false
                | None -> emptyIcdFnc, [], None, false
        | false -> emptyIcdFnc, [], None, false
    match baseType.icdTas with
    | Some baseTypeIcdTas ->
        Some {IcdArgAux.canBeEmbedded = refCanBeEmbedded; baseAsn1Kind = (getASN1Name t); rowsFunc = icdFnc; commentsForTas=extraComment; scope="REFTYPE"; name=name}
    | None -> None


/// Issue 134 (S3) / Issue 135: an embedded-length or fixed-size CONTAINING region writes the length of the encoding of
/// the function it calls (calleeType) under the length range of the contents at the site (encOptions, from
/// o.resolvedType; octets for an OCTET STRING, bits for a BIT STRING). It fits only when the maxima are equal (a larger
/// site maximum: the legacy decoder writes past its buffer of the callee's maximum; a smaller one: the encoder writes a
/// length above its range) and, with an embedded length, the site's minimum is not above the callee's (else a length
/// below the range). Compared in the region's unit, so a change of bits inside the same octets of an OCTET STRING region
/// fits. A BIT STRING region with an external size, without --acn-v2: the encoder writes the contents at the site, the
/// decoder calls the callee's function, so the maxima must be equal and the site may not specify the contents (an
/// endianness changes no size).
/// The message when it does not fit; None when it fits or the region has another class.
let containingCalleeMismatch (r:Asn1AcnAst.AstRoot) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) (encOptions:EncodeWithinOctetOrBitStringProperties) (calleeType:Asn1AcnAst.Asn1Type) : string option =
    let regionUnits (bits:bigint) =
        match encOptions.octOrBitStr with
        | ContainedInOctString -> (bits + 7I) / 8I
        | ContainedInBitString -> bits
    let unitName =
        match encOptions.octOrBitStr with
        | ContainedInOctString -> "octets"
        | ContainedInBitString -> "bits"
    let calleeMin, calleeMax = regionUnits calleeType.acnMinSizeInBits, regionUnits calleeType.acnMaxSizeInBits
    let siteMin, siteMax = encOptions.minSize.acn, encOptions.maxSize.acn
    let calleeDoesNotFit =
        match encOptions.acnEncodingClass with
        | SZ_EC_LENGTH_EMBEDDED _ -> siteMax <> calleeMax || siteMin > calleeMin
        | SZ_EC_FIXED_SIZE        -> siteMax <> calleeMax
        | SZ_EC_ExternalField _ ->
            match r.args.acnDeferred, encOptions.octOrBitStr with
            | false, ContainedInBitString           -> siteMax <> calleeMax
            | false, ContainedInOctString | true, _ -> false
        | SZ_EC_TerminationPattern _ | SZ_EC_Deduced -> false
    let calleeName =
        match calleeType.id.topLevelTas with
        | Some tas -> tas.tasName
        | None     -> o.tasName.Value
    let otherContents =
        match encOptions.acnEncodingClass, encOptions.octOrBitStr with
        | SZ_EC_ExternalField _, ContainedInBitString   -> not r.args.acnDeferred && o.contentsSpecOverride
        | _                                             -> false
    match calleeDoesNotFit, otherContents with
    | false, false -> None
    | false, true  -> Some (sprintf "an ACN specification of the contents of this BIT STRING (CONTAINING %s), whose size is an ACN field" calleeName)
    | true, _      ->
        Some (sprintf "the length of this CONTAINING region (%s .. %s %s) does not match the encoding of %s (%s .. %s %s), whose functions the region calls" (siteMin.ToString()) (siteMax.ToString()) unitName calleeName (calleeMin.ToString()) (calleeMax.ToString()) unitName)

/// The function of the contents of a CONTAINING site whose ACN specification changes their encoding (DAstACNDeferred.containingSiteFunction)
type ContainingSiteFunction = {
    funcName                : string
    encOutcome              : EncodeOutcome
    /// its definition and body
    auxiliaries             : string list
    userDefinedFunctions    : UserDefinedFunction list
}

/// siteFunction: that function, for a site that has one (without --acn-v2; Issue 513)
let createReferenceFunction_inline (siteFunction: (State -> ContainingSiteFunction * State) option) (r:Asn1AcnAst.AstRoot) (deps:Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) (typeDefinition:TypeDefinitionOrReference) (isValidFunc: IsValidFunction option) (baseType:Asn1Type) (us:State)  =
  let baseTypeDefinitionName, baseFncName = getReferenceCallFuncName r lm typeDefinition o t "_ACN" codec

  let icd = buildReferenceIcdArgAux r t o baseType

  match o.encodingOptions with
  | None          ->
      // cycle 15g-b1: the same predicate tells the decode classifier that this site is a call (DecodeOutcome.acnHasDecodeContent)
      match not (DecodeOutcome.acnReferenceIsCall o) with
      | true  ->
          // TODO: this is where stuff gets inlined
          TL "ACN_REF_01" (fun () ->
          match codec with
            | Codec.Encode  -> baseType.getAcnFunction codec, us
            | Codec.Decode  ->
                let paramsArgsPairs = List.zip o.acnArguments o.resolvedType.acnParameters
                let baseTypeAcnFunction = baseType.getAcnFunction codec
                let ret =
                    match baseTypeAcnFunction with
                    | None  -> None
                    | Some baseTypeAcnFunction   ->
                        let funcBody us (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) =
                            baseTypeAcnFunction.funcBody us (acnArgs@paramsArgsPairs) nestingScope p
                        Some  {baseTypeAcnFunction with funcBody = funcBody}

                ret, us)
      | false ->
            let funcBody (us:State) (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) =
                TL "ACN_REF_02" (fun () ->
                //'size deduced': when fixed-size components follow this reference in its
                //decoding region, the standalone function cannot be used on decode (its
                //body assumes a zero trailing constant).  Emit the base type's body
                //inline instead, so the usage-specific trailing constant flows in
                //through the NestingScope (Docs/deduced-size-spec.md par.6.3).
                match codec = Decode && nestingScope.deducedTrailingBits <> 0I && isLiveDeduced o.resolvedType with
                | true ->
                    match baseType.getAcnFunction codec with
                    | Some baseFnc ->
                        let res, ns = baseFnc.funcBody us acnArgs nestingScope p
                        //The inlined body references the base TAS's own error-code constants
                        //(they carry the base type's names, not usage-path names).  When the
                        //base TAS lives in the same module those constants are already declared
                        //next to the base TAS's own function: re-declaring them here would be a
                        //benign duplicate #define in C but an illegal duplicate declaration in
                        //Ada.  Cross-module usages keep the re-declaration (the generated Ada
                        //bodies only 'with' sibling modules, so the local copy is what makes
                        //the unqualified name visible -- same as the C duplicate #define).
                        let res =
                            match o.modName.Value = t.id.ModName with
                            | true  -> res |> Option.map (fun rr -> {rr with errCodes = []})
                            | false -> res
                        res, ns
                    | None         -> None, us
                | false ->
                let pp, resultExpr = paramValueOrIdentifier lm codec t p
                // coverage step 12b: what the call of the referenced type's encoder does; 14q (Q3 b): its body when this
                // site's validation is the one the encoder would repeat
                let callTarget, encOutcome = encodeCallTarget lm t.id.ModName us codec t.id baseFncName
                let funcBodyContent =
                    match p.accessPath.steps with
                    | [] ->
                        let baseContent = callSuperclassFunc lm pp callTarget codec
                        match codec with
                        | Decode when nestingScope.nestingLevel = 0I ->
                            let rec isPrimitive (kind: Asn1AcnAst.Asn1TypeKind) =
                                match kind with
                                | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.Boolean _ -> true
                                | Asn1AcnAst.ReferenceType refType -> isPrimitive refType.resolvedType.Kind
                                | _ -> false
                            match lm.lg.subtypeDecodeWrap pp (lm.lg.getLongTypedefName typeDefinition) (isPrimitive o.resolvedType.Kind) with
                            | Some wrapLine -> baseContent + "\n" + wrapLine
                            | None -> baseContent
                        | _ -> baseContent
                    | _ -> callBaseTypeFunc lm pp callTarget codec
                // cycle b4b: a call proved by the validator contracts states it right after the call (encodeCallStatement)
                let funcBodyContent, encOutcome = encodeCallStatement lm codec funcBodyContent encOutcome
                Some ({AcnFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = []; userDefinedFunctions=[]; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=[]; icdResult = icd; encOutcome = encOutcome}), us)

            let ns =
                match t.id.topLevelTas with
                | None -> us
                | Some tasInfo ->
                    let caller = {Caller.typeId = tasInfo; funcType=AcnEncDecFunctionType}
                        //match List.rev t.referencedBy with
                        //| [] -> {Caller.typeId = tasInfo; funcType=AcnEncDecFunctionType}
                        //| hd::_ -> {Caller.typeId = {TypeAssignmentInfo.modName = hd.modName; tasName=hd.tasName}; funcType=AcnEncDecFunctionType}

                    let callee = {Callee.typeId = {TypeAssignmentInfo.modName = o.modName.Value; tasName=o.tasName.Value} ; funcType=AcnEncDecFunctionType}
                    addFunctionCallToState us caller callee

            let soSparkAnnotations = Some(sparkAnnotations lm (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) codec)
            let a, ns = AcnFunctionWrapper.createAcnFunction r deps lm codec t typeDefinition  isValidFunc funcBody (fun atc -> true) soSparkAnnotations [] ns
            Some a, ns

    | Some encOptions ->
        //contained type i.e. MyOct ::= OCTET STRING (CONTAINING Other-Type)
        TL "ACN_REF_03" (fun () ->
        let loc = o.tasName.Location
        let calleeType = match siteFunction with Some _ -> o.resolvedType | None -> containedCalleeType r o
        let sReqBytesForUperEncoding, sReqBitForUperEncoding = AcnDependencies.containedStreamSize r lm t.id.ModName o
        //'size deduced' contents must be decoded from a stream that ends with their region;
        //other contents are decoded from a stream as large as their largest encoding
        let bDeducedContent = isLiveDeduced o.resolvedType
        //the bound of the length a decoder reads from the stream, as a literal, checked in the determinant's own type
        //before any conversion (q/issues.md Issue 64). i115 (F5): the maximum of the contents at this site (what the
        //parent's REQUIRED_BITS counts). The
        //site's ACN spec may drop part of the type assignment's encoding (CFDP `payload [size ...] {file-directive
        //[present-when ...], ...}` has no CHOICE index: 259 octets, PayloadData 260); a length between the two passed
        //the check and the Ada reads of the region and after it ran past the stream the decoder precondition provides.
        //A site's maximum can also be larger (a site ACN specification that overrides the contents' children): the
        //temporary stream has that size then (above, Issue 137).
        //Issues 134 / 138: the callee is the referenced type assignment (Box of `OCTET STRING (CONTAINING Box)`, Box ::=
        //OCTET STRING (CONTAINING T); Sub of `CONTAINING Sub`, Sub ::= T (WITH COMPONENTS ...)), not the end of its chain:
        //its functions are called and its constants size the temporary buffer (containedCalleeTas) unless the site has a function of its own.
        let nReqBitsForAcnEncoding = o.resolvedType.acnMaxSizeInBits
        let nReqBytesForAcnEncoding = System.Numerics.BigInteger (ceil ((double nReqBitsForAcnEncoding)/8.0))

        //Issue 134 (S3): legacy decodes an embedded-length / fixed-size region into a temporary buffer of the callee's
        //maximum and encodes the contents with the callee's function, whose length (octets for an OCTET STRING, bits for
        //a BIT STRING) it writes under the length range of the contents at this site (encOptions, from o.resolvedType).
        //The callee's encoding fits that range only when the maxima are equal (a larger site maximum: the decoder writes
        //past the buffer; a smaller one: the encoder writes a length above its range) and, with an embedded length, the
        //site's minimum is not above the callee's (else a length below the range). A site ACN specification with child
        //overrides (`f [] { a [size 12] }`) breaks this in either direction: C and Ada give it a function of its own
        //(siteFunction, Issue 513), the other backends reject it. Compared in the region's unit, so there a change of bits
        //inside the same octets of an OCTET STRING region is accepted. --acn-v2 decodes in place (no buffer) and gives a
        //site with such overrides a function of its own too (Issue 135, DAstACNDeferred, which applies the same check to
        //the other sites); the external-size class (CFDP) checks its length against the buffer.
        match r.args.acnDeferred || siteFunction.IsSome, containingCalleeMismatch r t o encOptions calleeType with
        | false, Some msg ->
            let errLoc = match t.acnLocation with Some l -> l | None -> loc
            raise (SemanticError (errLoc, msg + "; not supported without --acn-v2 (use a type assignment for the contents)"))
        | true, _
        | false, None -> ()
        //q/issues.md Issue 246: contents of 0 ACN bits (a CHOICE whose only permitted alternative is empty because a WITH
        //COMPONENTS an outer type pushes into it removed the others): legacy sizes its temporary buffer by the callee's
        //REQUIRED_BYTES = 0, which does not build (C: a zero-size array, rejected with -pedantic; Ada: BitStream_init (0)
        //needs a Positive). --acn-v2 decodes in place and builds. Only when ACN code is generated (the ACN functions are
        //also built for -uPER alone, uper-wire/001 NulOct).
        //Only contents that are 0 bits because of an Issue 246 push (a CHOICE inside them with pushMadeZeroBits): a NULL, a
        //CHOICE { b NULL } or an alias form that is 0 bits by itself keeps master's code (George / orchestrator scope rule).
        let rec pushMadeZero (tp:Asn1AcnAst.Asn1Type) =
            match tp.Kind with
            | Asn1AcnAst.Choice ch          -> ch.pushMadeZeroBits || (ch.children |> List.exists (fun c -> pushMadeZero c.Type))
            | Asn1AcnAst.Sequence sq        ->
                sq.children |> List.exists (fun c ->
                    match c with
                    | Asn1AcnAst.Asn1Child a -> pushMadeZero a.Type
                    | Asn1AcnAst.AcnChild _  -> false)
            | Asn1AcnAst.SequenceOf so      -> pushMadeZero so.child
            | Asn1AcnAst.ReferenceType rf   -> pushMadeZero rf.resolvedType
            | Asn1AcnAst.Integer _ | Asn1AcnAst.Real _ | Asn1AcnAst.IA5String _ | Asn1AcnAst.NumericString _
            | Asn1AcnAst.OctetString _ | Asn1AcnAst.NullType _ | Asn1AcnAst.TimeType _ | Asn1AcnAst.BitString _
            | Asn1AcnAst.Boolean _ | Asn1AcnAst.Enumerated _ | Asn1AcnAst.ObjectIdentifier _ -> false
        match r.args.acnDeferred, r.args.hasAcn, calleeType.acnMaxSizeInBits = 0I && pushMadeZero calleeType with
        | false, true, true ->
            let errLoc = match t.acnLocation with Some l -> l | None -> loc
            let calleeName =
                match calleeType.id.topLevelTas with
                | Some tas -> tas.tasName
                | None     -> o.tasName.Value
            raise (SemanticError (errLoc, sprintf "the contents of this CONTAINING region (%s) have an ACN encoding of 0 bits; not supported without --acn-v2" calleeName))
        | true, _, _
        | false, false, _
        | false, true, false -> ()
        let octet_string_containing_func            = lm.acn.octet_string_containing_func
        let bit_string_containing_func              = lm.acn.bit_string_containing_func
        let octet_string_containing_ext_field_func  = lm.acn.octet_string_containing_ext_field_func
        let bit_string_containing_ext_field_func    = lm.acn.bit_string_containing_ext_field_func

        let baseTypeAcnFunction = baseType.getAcnFunction codec
        //(AcnFuncBodyResult option) * State
        let funcBody (us:State) (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) : (AcnFuncBodyResult option)* State =
            TL "ACN_REF_04" (fun () ->
            let pp, resultExpr = paramValueOrIdentifier lm codec t p
            // coverage step 14q: the call of the contents' encoder (C: with bCheckConstraints = FALSE); when it cannot fail
            // the template does not check its result before the length and the contents
            let (callTarget, callOutcome), siteAuxiliaries, siteUserFunctions, us =
                match siteFunction, codec, encOptions.acnEncodingClass with
                | Some _, Encode, SZ_EC_ExternalField _     // the contents are encoded in place, where the size field is set
                | None, _, _        -> encodeCallTarget lm t.id.ModName us codec t.id baseFncName, [], [], us
                | Some build, _, _  ->
                    let f, us1 = build us
                    (f.funcName, f.encOutcome), f.auxiliaries, f.userDefinedFunctions, us1
            let soNoCheckNote = encodeNoCheckNote lm codec callOutcome
            // cycle 15e: the residues of the sizes the called encoder (callTarget: the referenced type assignment's)
            // writes into the temporary stream decide the rounding of its length to octets (RegionPadding)
            let padResidues = RegionPadding.padResidues (RegionPadding.legacyCalledRegionPadding r calleeType)
            let funcBodyContent, errCodes, localVariables, userDefinedFunctions, innerAuxiliaries, ns2, partOutcome =
                match encOptions.acnEncodingClass, encOptions.octOrBitStr with
                | SZ_EC_ExternalField    relPath    , ContainedInOctString  ->
                    let filterDependency (d:AcnDependency) =
                        match d.dependencyKind with
                        | AcnDepSizeDeterminant_bit_oct_str_contain _   -> true
                        | _                              -> false
                    let extField        = getExternalField0 lm r deps t.id filterDependency
                    let soInner, errCodes0, localVariables0, userDefinedFunctions, innerAuxiliaries, ns1 =
                        match baseTypeAcnFunction with
                        | None  -> None, [], [], [], [], us
                        | Some baseTypeAcnFunction   ->
                            //CONTAINING boundary: the contained encoding is decoded against its own
                            //region (the container's octets), so the trailing constant resets to 0
                            let acnRes, ns = baseTypeAcnFunction.funcBody us acnArgs {nestingScope with deducedTrailingBits = 0I} p
                            match acnRes with
                            | None  -> None, [], [], [], [], ns
                            | Some r -> Some r.funcBody, r.errCodes, r.localVariables, r.userDefinedFunctions, r.auxiliaries, ns

                    let fncBody = octet_string_containing_ext_field_func pp baseFncName sReqBytesForUperEncoding nReqBytesForAcnEncoding extField errCode.errCodeName soInner bDeducedContent codec

                    let lvs =
                        // the same temporary stream as the size determinant's update (AcnDependencies)
                        let localVars2 = lm.lg.acn.getAcnContainingByLocVars sReqBytesForUperEncoding
                        localVariables0@localVars2

                    // the bytes the size determinant's update encoded (C: ret = BitStream_EncodeOctetString_no_length(...))
                    fncBody, errCode::errCodes0,lvs, userDefinedFunctions, innerAuxiliaries, ns1, lm.lg.encodeTemplateOutcome EncOctetStringNoLength
                | SZ_EC_ExternalField    relPath    , ContainedInBitString  ->
                    let extField        = getExternalField lm r deps t.id
                    let fncBody = bit_string_containing_ext_field_func pp (match codec with Encode -> baseFncName | Decode -> callTarget) sReqBytesForUperEncoding sReqBitForUperEncoding nReqBitsForAcnEncoding extField errCode.errCodeName codec
                    // the bits the size determinant's update encoded (BitStream_AppendBits). That update holds the encoding of the
                    // contents: its local variables are declared here, as for an OCTET STRING
                    let localVariables0, innerAuxiliaries =
                        match codec, baseTypeAcnFunction with
                        | Encode, Some baseTypeAcnFunction  -> baseTypeAcnFunction.funcBody us acnArgs nestingScope p |> fst |> Option.map(fun r -> r.localVariables, r.auxiliaries) |> Option.defaultValue ([], [])
                        | Encode, None | Decode, _          -> [], []
                    fncBody, [errCode], localVariables0, [], innerAuxiliaries, us, lm.lg.encodeTemplateOutcome EncRtlWritesOnly
                | SZ_EC_FIXED_SIZE        , ContainedInOctString  ->
                    let fncBody = octet_string_containing_func pp callTarget baseTypeDefinitionName sReqBytesForUperEncoding 0I encOptions.minSize.acn encOptions.maxSize.acn true errCode.errCodeName bDeducedContent soNoCheckNote padResidues codec
                    fncBody, [errCode],[], [], [], us, EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncOctetStringNoLength]
                | SZ_EC_LENGTH_EMBEDDED nBits , ContainedInOctString  ->
                    let fncBody = octet_string_containing_func pp callTarget baseTypeDefinitionName sReqBytesForUperEncoding nBits encOptions.minSize.acn encOptions.maxSize.acn false errCode.errCodeName bDeducedContent soNoCheckNote padResidues codec
                    fncBody, [errCode],[], [], [], us, EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncOctetStringNoLength]
                | SZ_EC_FIXED_SIZE                        , ContainedInBitString  ->
                    let fncBody = bit_string_containing_func pp callTarget baseTypeDefinitionName sReqBytesForUperEncoding sReqBitForUperEncoding 0I encOptions.minSize.acn encOptions.maxSize.acn true errCode.errCodeName soNoCheckNote codec
                    fncBody, [errCode],[], [], [], us, EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncRtlWritesOnly]
                | SZ_EC_LENGTH_EMBEDDED nBits                 , ContainedInBitString  ->
                    let fncBody = bit_string_containing_func pp callTarget baseTypeDefinitionName sReqBytesForUperEncoding sReqBitForUperEncoding nBits encOptions.minSize.acn encOptions.maxSize.acn false errCode.errCodeName soNoCheckNote codec
                    fncBody, [errCode],[], [], [], us, EncodeOutcome.sequence [callOutcome; lm.lg.encodeTemplateOutcome EncRtlWritesOnly]
                | SZ_EC_TerminationPattern nullVal  ,  _                    ->  raise(SemanticError (loc, "Invalid type for parameter4"))
                | SZ_EC_Deduced                     ,  _                    ->  raise(SemanticError (loc, "'size deduced': backend code generation is not implemented yet"))
            let funcBodyResult = Some ({AcnFuncBodyResult.funcBody = funcBodyContent; userDefinedFunctions=userDefinedFunctions @ siteUserFunctions; errCodes = errCodes; localVariables = localVariables; bValIsUnReferenced= false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=innerAuxiliaries @ siteAuxiliaries; icdResult = icd; encOutcome = encodeOutcomeOf codec partOutcome})
            funcBodyResult, ns2)

        let soSparkAnnotations = Some(sparkAnnotations lm (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) codec)
        let a,b = AcnFunctionWrapper.createAcnFunction r deps lm codec t typeDefinition  isValidFunc  (fun us e acnArgs nestingScope p -> funcBody us e acnArgs nestingScope p) (fun atc -> true) soSparkAnnotations [] (addContainedCallEdge r us t o AcnEncDecFunctionType)
        Some a, b)

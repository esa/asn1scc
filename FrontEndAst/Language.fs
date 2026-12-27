module Language

open AcnGenericTypes
open Asn1AcnAst
open CommonTypes
open System.Numerics
open DAst
open FsUtils
open AbstractMacros
open Asn1AcnAstUtilFunctions

type Uper_parts = {
    createLv : string -> LocalVariable
    requires_sBlockIndex : bool
    requires_sBLJ        : bool
    requires_charIndex   : bool
    requires_IA5String_i : bool
    count_var            : LocalVariable
    requires_presenceBit : bool
    catd                 : bool //if true then Choice Alternatives are Temporarily Decoded (i.e. in _tmp variables in current scope)
    //createBitStringFunction  : (CallerScope -> CommonTypes.Codec -> ErrorCode -> int -> BigInteger -> BigInteger -> BigInteger -> string -> BigInteger -> bool -> bool -> (string * LocalVariable list)) -> CommonTypes.Codec -> ReferenceToType -> TypeDefinitionOrReference -> bool -> BigInteger -> BigInteger -> BigInteger -> ErrorCode ->  CallerScope -> UPERFuncBodyResult
    seqof_lv             : ReferenceToType -> BigInteger -> BigInteger -> LocalVariable list
    exprMethodCall       : Asn1TypeKind -> string -> string

}

type Acn_parts = {
    null_valIsUnReferenced              : bool
    checkBitPatternPresentResult        : bool
    getAcnDepSizeDeterminantLocVars     : string -> LocalVariable list
    getAcnContainingByLocVars           : string -> LocalVariable list
    createLocalVariableEnum             : string -> LocalVariable       //create a local integer variable that is used to store the value of an enumerated type. The input is the RTL integer type
    choice_handle_always_absent_child   : bool
    choice_requires_tmp_decoding        : bool
}
type Initialize_parts = {
    zeroIA5String_localVars             : int -> LocalVariable list
    zeroOctetString_localVars           : int -> LocalVariable list
    zeroBitString_localVars             : int -> LocalVariable list
    choiceComponentTempInit             : bool
    initMethSuffix                      : Asn1TypeKind -> string // TODO REMOVE?
}

type Atc_parts = {
    uperPrefix : string
    acnPrefix : string
    xerPrefix : string
    berPrefix : string
}


type InitMethod =
    | Procedure
    | Function

/// Decode fault sweep that an automatic test (uPER, ACN) runs after a successful round trip,
/// over the stream it encoded (coverage step 10, q/details-docs/coverage/step10-plan.md).
type AtcDecodeSweep =
    /// no sweep
    | NoDecodeSweep
    /// byte i of the encoding set to 0x00, then to 0xFF (restored after each decode): the decoder must not
    /// crash, must fail with a nonzero error code or succeed with a valid value
    | CorruptionSweep
    /// first the byte prefixes of the encoding, each from a buffer of exactly that size (the decoder must
    /// fail with a nonzero error code; a live 'size deduced' PDU may succeed with a valid value), then
    /// the corruption sweep
    | TruncationAndCorruptionSweep

type DecodingKind =
    | InPlace
    | Copy

type UncheckedAccessKind =
    | FullAccess // unwrap all selection, including the last one
    | PartialAccess // unwrap all but the last selection

type SequenceChildProps = {
    info: Asn1AcnAst.SeqChildInfo
    sel: AccessPath
    uperMaxOffset: bigint
    acnMaxOffset: bigint
} with
    member this.maxOffset (enc: Asn1Encoding): bigint =
        match enc with
        | ACN -> this.acnMaxOffset
        | UPER -> this.uperMaxOffset
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

type SequenceProofGen = {
    t: Asn1AcnAst.Asn1Type
    sq: Asn1AcnAst.Sequence
    sel: AccessPath
    acnOuterMaxSize: bigint
    uperOuterMaxSize: bigint
    nestingLevel: bigint
    nestingIx: bigint
    uperMaxOffset: bigint
    acnMaxOffset: bigint
    acnSiblingMaxSize: bigint option
    uperSiblingMaxSize: bigint option
    children: SequenceChildProps list
} with

    member this.siblingMaxSize (enc: Asn1Encoding): bigint option =
        match enc with
        | ACN -> this.acnSiblingMaxSize
        | UPER -> this.uperSiblingMaxSize
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.outerMaxSize (enc: Asn1Encoding): bigint =
        match enc with
        | ACN -> this.acnOuterMaxSize
        | UPER -> this.uperOuterMaxSize
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")
    member this.maxOffset (enc: Asn1Encoding): bigint =
        match enc with
        | ACN -> this.acnMaxOffset
        | UPER -> this.uperMaxOffset
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

type SequenceOfLike =
    | SqOf of Asn1AcnAst.SequenceOf
    | StrType of Asn1AcnAst.StringType
with
    member this.nbElems (enc: Asn1Encoding): bigint * bigint =
        let nbElemsMin, nbElemsMax =
            match this with
            | SqOf sqf -> sqf.minSize, sqf.maxSize
            | StrType st -> st.minSize, st.maxSize
        match enc with
        | ACN -> nbElemsMin.acn, nbElemsMax.acn
        | UPER -> nbElemsMin.uper, nbElemsMax.uper
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.minNbElems (enc: Asn1Encoding): bigint =
        fst (this.nbElems enc)

    member this.maxNbElems (enc: Asn1Encoding): bigint =
        snd (this.nbElems enc)

    member this.sizeInBits (enc: Asn1Encoding): bigint * bigint =
        match enc, this with
        | ACN, SqOf sqf -> sqf.acnMinSizeInBits, sqf.acnMaxSizeInBits
        | UPER, SqOf sqf -> sqf.uperMinSizeInBits, sqf.uperMaxSizeInBits
        | ACN, StrType st -> st.acnMinSizeInBits, st.acnMaxSizeInBits
        | UPER, StrType st -> st.uperMinSizeInBits, st.uperMaxSizeInBits
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.minSizeInBits (enc: Asn1Encoding): bigint =
        fst (this.sizeInBits enc)

    member this.maxSizeInBits (enc: Asn1Encoding): bigint =
        snd (this.sizeInBits enc)


    member this.elemSizeInBits (enc: Asn1Encoding): bigint * bigint =
        match enc, this with
        | ACN, SqOf sqf -> sqf.child.acnMinSizeInBits, sqf.child.acnMaxSizeInBits
        | UPER, SqOf sqf -> sqf.child.uperMinSizeInBits, sqf.child.uperMaxSizeInBits
        | ACN, StrType st -> st.acnEncodingClass.charSizeInBits, st.acnEncodingClass.charSizeInBits
        | UPER, StrType st ->
            let sz = GetNumberOfBitsForNonNegativeInteger (bigint (st.uperCharSet.Length - 1))
            sz, sz
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.minElemSizeInBits (enc: Asn1Encoding): bigint =
        fst (this.elemSizeInBits enc)

    member this.maxElemSizeInBits (enc: Asn1Encoding): bigint =
        snd (this.elemSizeInBits enc)

    member this.isFixedSize: bool =
        match this with
        | SqOf sqf -> sqf.isFixedSize
        | StrType st -> st.isFixedSize

type Asn1TypeOrAcnRefIA5 =
| Asn1 of Asn1AcnAst.Asn1Type
| AcnRefIA5 of ReferenceToType * Asn1AcnAst.AcnReferenceToIA5String

// TODO: rename
type SequenceOfLikeProofGen = {
    t: Asn1TypeOrAcnRefIA5
    acnOuterMaxSize: bigint
    uperOuterMaxSize: bigint
    nestingLevel: bigint
    nestingIx: bigint
    acnMaxOffset: bigint
    uperMaxOffset: bigint
    nestingScope: NestingScope
    cs: CodegenScope
    encDec: string option
    elemDecodeFn: string option
    ixVariable: string
} with
    member this.outerMaxSize (enc: Asn1Encoding): bigint =
        match enc with
        | ACN -> this.acnOuterMaxSize
        | UPER -> this.uperOuterMaxSize
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

    member this.maxOffset (enc: Asn1Encoding): bigint =
        match enc with
        | ACN -> this.acnMaxOffset
        | UPER -> this.uperMaxOffset
        | _ -> raise (BugErrorException $"Unexpected encoding: {enc}")

type SequenceOfLikeProofGenResult = {
    preSerde: string
    postSerde: string
    postInc: string
    invariant: string
}

type SequenceOptionalChild = {
    t: Asn1AcnAst.Asn1Type
    sq: Asn1AcnAst.Sequence
    child: Asn1Child
    existVar: string option
    p: CodegenScope
    nestingScope: NestingScope
    childBody: CodegenScope -> string option -> string
}

type AcnFuncBody = State -> ErrorCode -> (AcnGenericTypes.RelativePath * AcnGenericTypes.AcnParameter) list -> NestingScope -> CodegenScope -> (AcnFuncBodyResult option) * State

/// Quadruple για deferred patching:
///   (initFuncName, patchFuncName, nBitsOpt, uperMinOffset)
/// nBitsOpt = Some n για ConstSize encoders που δέχονται bit-width· None για fixed-size (U8, U16, ...).
/// uperMinOffset = UPER minimum offset (≠0 μόνο σε Integer_uPER fixed-size). Όταν ≠0, ο PatchDet γράφει (value-offset).
type DetFunctionNames = string * string * BigInteger option * BigInteger

[<AbstractClass>]
type ILangGeneric () =
    abstract member ArrayStartIndex : int
    abstract member getPointer      : AccessPath -> string;
    abstract member getPointerUnchecked: AccessPath -> UncheckedAccessKind -> string;
    abstract member getValue        : AccessPath -> string;
    abstract member getValueUnchecked: AccessPath -> UncheckedAccessKind -> string
    abstract member joinSelection: AccessPath -> string;
    abstract member joinSelectionEnum: AccessPath -> string;
    abstract member joinSelectionUnchecked: AccessPath -> UncheckedAccessKind -> string;
    abstract member asSelectionIdentifier: AccessPath -> string;
    abstract member getAccess       : AccessPath -> string;
    abstract member getAccess2      : AccessStep  -> string;
    abstract member getAccess3      : AccessStep  -> string;
    abstract member getStar         : AccessPath -> string;
    abstract member getPtrPrefix    : AccessPath -> string;
    abstract member getPtrSuffix    : AccessPath -> string;

    abstract member getArrayItem    : sel: AccessPath -> idx: string -> childTypeIsString: bool -> AccessPath;
    abstract member asn1SccIntValueToString : BigInteger -> unsigned: bool -> string;
    abstract member intValueToString : BigInteger -> Asn1AcnAst.IntegerClass -> string;
    /// prints every REAL value of the target language; PLUS-INFINITY and MINUS-INFINITY are no literals of the target languages
    abstract member doubleValueToString : double -> string
    abstract member initializeString :BigInteger option -> int -> string    //the ascii code to use for initialization, and the length of the string
    /// Escapes the content of a string value so that it can be placed between the double quotes of a string literal of the target language
    abstract member escapeStringLiteral : string -> string
    /// Wraps an escaped string in the target language's string literal quotes (e.g. "..." or b"...")
    abstract member quoteStringLiteral : string -> string
    /// Renders a single character as a character literal of the target language
    abstract member charLiteral : char -> string
    abstract member supportsInitExpressions : bool
    abstract member setNamedItemBackendName0 : Asn1Ast.NamedItem -> string -> Asn1Ast.NamedItem
    abstract member getNamedItemBackendName0 : Asn1Ast.NamedItem -> string
    abstract member getNamedItemBackendName  : TypeDefinitionOrReference option -> string option -> Asn1AcnAst.NamedItem -> string
    abstract member getNamedItemBackendName2  : string -> string -> Asn1AcnAst.NamedItem -> string
    abstract member decodeEmptySeq  : string -> string option
    abstract member decode_nullType : string -> string option
    abstract member castExpression  : string -> string -> string
    abstract member castRealForEquality : floatingPointSizeInBytes:BigInteger -> realClass:RealClass -> pp:string -> realTypeName:string -> real32TypeName:string -> string
    default this.castRealForEquality _ realClass pp realTypeName _ =
        match realClass with
        | ASN1SCC_FP32 -> this.castExpression pp realTypeName
        | _            -> pp

    // Program-unit code-generation hooks used by the generic GenerateFiles driver.
    // selectProgramUnitRenderTypes picks and orders the (tasForFlags, fullType, encDecType)
    // triples to render for a program unit. The default is one triple per type assignment;
    // object-oriented backends (Python) override it to perform deep-field-access resolution
    // and deduplication (see ACN User Manual 4.2). The resolver argument yields a type and its
    // resolved children (post-order); it is injected because it lives in the backend layer.
    abstract member selectProgramUnitRenderTypes : DAst.ProgramUnit -> DAst.TypeAssignment list -> (DAst.Asn1Type -> DAst.Asn1Type list) -> (DAst.TypeAssignment * DAst.Asn1Type * DAst.Asn1Type) list
    default this.selectProgramUnitRenderTypes _ (tases: DAst.TypeAssignment list) _ = tases |> List.map (fun t -> (t, t.Type, t.Type))

    // Statement to append to the package aggregator file (Python's __init__.py) when a program
    // unit is emitted. None for languages that have no such file.
    abstract member programUnitImportStatement : puName:string -> string option
    default this.programUnitImportStatement _ = None

    abstract member createSingleLineComment : string -> string
    abstract member SpecNameSuffix: string
    abstract member SpecExtension : string
    abstract member BodyExtension : string
    abstract member Keywords : string Set
    abstract member isCaseSensitive : bool
    abstract member isFilenameCaseSensitive : bool

    abstract member constructFuncName           : string -> string -> string -> string
    abstract member constructReferenceFuncName  : string -> string -> string -> string
    abstract member getFuncNameGeneric          : TypeDefinitionOrReference -> string -> string option
    abstract member getFuncNameGeneric2         : TypeDefinitionOrReference -> string option
    abstract member getUPerFuncName             : Asn1AcnAst.AstRoot -> CommonTypes.Codec -> Asn1AcnAst.Asn1Type -> FE_TypeDefinition -> string option
    abstract member getXerFuncName              : CommonTypes.Codec -> TypeDefinitionOrReference -> string option
    abstract member getACNFuncName              : Asn1AcnAst.AstRoot -> CommonTypes.Codec -> Asn1AcnAst.Asn1Type -> FE_TypeDefinition -> string option
    /// The encode/decode suffix used when building generated function and error-code names.
    /// C/Ada/Scala use "_Encode"/"_Decode"; Python uses "encode"/"decode". Replaces the old
    /// Codec.suffix, which decided this by reading the global ActiveLanguages.Head.
    abstract member codecSuffix                 : CommonTypes.Codec -> string
    /// Whether the backend tolerates an ACN dependency whose parent scope is not reachable from
    /// the current nesting (e.g. a type generated standalone). Python needs this; the others must
    /// fail loudly rather than silently drop a determinant update. See handle* in AcnDependencies.
    abstract member allowUnresolvedAcnDependency : bool
    /// The octets of the temporary stream for the contents of a CONTAINING: the constant of the contained type; Python: the number
    abstract member requiredBytesForAcnEncoding : typeName:string -> nMaxBits:BigInteger -> string
    default _.requiredBytesForAcnEncoding typeName _ = sprintf "%s_REQUIRED_BYTES_FOR_ACN_ENCODING" typeName
    
    abstract member RtlFuncNames : string list
    abstract member getAlwaysPresentRtlFuncNames : CommandLineSettings -> string list

    abstract member detectFunctionCalls : string -> string -> string list
    abstract member removeFunctionFromHeader : string -> string -> string
    abstract member removeFunctionFromBody : string -> string -> string

    /// ACN deferred-patching runtime names per language.
    /// Returns (InitDet, PatchDet, nBitsOpt, uperMinOffset) for the given inserted-field type.
    /// Returns None when the language/type combo doesn't support deferred patching.
    /// Default: None (Ada/Scala don't yet implement --acn-v2).
    abstract member getDeferredDetFunctions : Asn1AcnAst.AcnInsertedType -> DetFunctionNames option
    /// Compute a target-language source-code expression for the wire fallback value
    /// of a deferred determinant that was never patched at runtime.
    /// Default: "0" (Ada/Scala don't yet implement --acn-v2).
    abstract member computeDeferredFallbackValue : Asn1AcnAst.AcnInsertedType -> BigInteger -> string
    /// q/issues.md Issue 460 (cycle ad1): a number as a literal of the --acn-v2 determinant value (AcnInsertedFieldRef
    /// value, an unsigned integer that holds a negative number as its two's complement bits, as the signed INTEGER copy
    /// and the RTL PatchDet pairs do). Every site that prints a known number into a ref or compares a ref with one uses
    /// it: CHOICE determinant / present-when patch values, fallbacks, the specialised decoder's case labels and decode
    /// copy (DetAssigned), the present-when condition on a parameter and the one value of the Ada encoder contract
    /// (DAstACNDeferred sameValueWire) (DetCompared). The decode contract has no negative label (DecodeOutcome RefValueIn).
    /// Default: the number as is (Scala / Python / Rust: raw, no acn-v2 leg).
    abstract member acnDetValueLiteral : DetLiteralUse -> BigInteger -> string
    /// q/issues.md Issue 460 (cycle ad1 code review R3): what acnDetValueLiteral prints for a negative number (the decode
    /// copy of an ENUMERATED field stores Asn1UInt (T'Enum_Rep (tmp)) only when that is the ref's value). Default: the number.
    abstract member acnDetNegativeLiteral : DetNegativeLiteral
    /// The largest unsigned integer of the board the code is generated for, when it can be smaller than that of the word
    /// size (Ada -t msp430 without -wordSize 4): the bound a null-terminated BCD read prints is a literal of that type.
    abstract member boardMaxUnsigned : args:CommandLineSettings -> BigInteger option

    /// The generated code calls a mapping-function through its module (Ada: <Package>.<f>_encode), so a mapping-function
    /// needs one, from the ACN or from -mfm (q/issues.md Issue 58). Default false: the module is not used (C, Python, ...).
    abstract member mappingFunctionsNeedModule : bool
    /// Where an ACN integer with a mapping-function is decoded (DAst.MappedIntDecode, q/issues.md Issues 58 / 436).
    /// Default MappedInPlace (Scala, Python, Rust); Ada MappedViaTemporary, C MappedViaTemporaryUnderSlim.
    abstract member acnMappedIntDecode : MappedIntDecode
    /// How an ACN integer with a mapping-function is encoded (DAst.MappedIntEncode, q/issues.md Issue 475). Default
    /// MappedEncodeUnchecked (Scala, Python, Rust); C and Ada MappedEncodeChecked.
    abstract member acnMappedIntEncode : MappedIntEncode

    /// Wrap the body of a closure-converted (--acn-v2) specialized function
    /// with language-specific suppression of "dead code / unused symbol"
    /// diagnostics.  The public TAS-style wrapper that some backends emit
    /// alongside the working `_aux` body is never called by the deferred
    /// path (callers invoke `_aux` directly), so warnings about it being
    /// unreferenced must be silenced under -Werror-equivalent flags.
    /// Default: identity (C and Scala don't need this).
    abstract member wrapDeferredSpecBody : body:string -> string

    /// Mangle a synthetic local-variable name used by the --acn-v2 deferred
    /// patching backend (e.g., "patchDetVal", "patchDetStrVal") to a form
    /// the target language accepts.  C prepends `_` for compiler-generated
    /// locals (preserves byte-identity with master output); Ada cannot use
    /// leading underscore identifiers.  Default: identity.
    abstract member acnDeferredTempVarName : baseName:string -> string

    abstract member getRtlFiles : Asn1Encoding list -> string list -> string list

    abstract member getChildInfoName : Asn1Ast.ChildInfo -> string
    abstract member setChildInfoName : Asn1Ast.ChildInfo -> string -> Asn1Ast.ChildInfo

    abstract member getAsn1ChildBackendName0  : Asn1AcnAst.Asn1Child -> string
    abstract member getAsn1ChChildBackendName0: Asn1AcnAst.ChChildInfo -> string
    abstract member getChoiceChildPresentWhenName : Asn1AcnAst.Choice -> Asn1AcnAst.ChChildInfo -> string -> string

    abstract member getAsn1ChildBackendName  : Asn1Child -> string
    abstract member getAsn1ChChildBackendName: ChChildInfo -> string


    abstract member choiceIDForNone : Map<string,int> -> ReferenceToType -> string

    abstract member Length          : string -> string -> string
    abstract member FixedSizeSizableHasCount : bool
    default _.FixedSizeSizableHasCount = false
    abstract member typeDef         : Map<ProgrammingLanguage, FE_PrimitiveTypeDefinition> -> FE_PrimitiveTypeDefinition
    abstract member definitionOrRef : Map<ProgrammingLanguage, TypeDefinitionOrReference> -> TypeDefinitionOrReference
    abstract member getTypeDefinition : Map<ProgrammingLanguage, FE_TypeDefinition> -> FE_TypeDefinition
    abstract member getEnumTypeDefinition : Map<ProgrammingLanguage, FE_EnumeratedTypeDefinition>  -> FE_EnumeratedTypeDefinition
    abstract member getStrTypeDefinition : Map<ProgrammingLanguage, FE_StringTypeDefinition> -> FE_StringTypeDefinition
    abstract member getChoiceTypeDefinition : Map<ProgrammingLanguage, FE_ChoiceTypeDefinition> -> FE_ChoiceTypeDefinition
    abstract member getSequenceTypeDefinition :Map<ProgrammingLanguage, FE_SequenceTypeDefinition> -> FE_SequenceTypeDefinition
    abstract member getSizeableTypeDefinition : Map<ProgrammingLanguage, FE_SizeableTypeDefinition> -> FE_SizeableTypeDefinition

    abstract member getSeqChild: sel: AccessPath -> childName: string -> childTypeIsString: bool -> childIsOptional: bool -> AccessPath
    abstract member getSeqChildDependingOnChoiceParent: parents: (CodegenScope * Asn1AcnAst.Asn1Type) list -> sel: AccessPath -> childName: string -> childTypeIsString: bool -> childIsOptional: bool -> AccessPath
    //return a string that contains code with a boolean expression that is true if the child is present
    abstract member getSeqChildIsPresent   : AccessPath -> string -> string
    abstract member getChChildIsPresent   : AccessPath -> string -> string-> string
    abstract member getChChild      : AccessPath -> string -> bool -> AccessPath;
    /// The path that the codec body of a component reads / writes. Python decodes a component into a local: the value around it
    /// is built after its components, so no path into it is of use to any decode template.
    abstract member componentPath : Codec -> AccessPath -> AccessPath
    default this.componentPath _ path = path
    /// getSeqChildIsPresent in a codec body: Python's decoder asks the local of the component (componentPath)
    abstract member codecComponentIsPresent : Codec -> AccessPath -> string -> string
    default this.codecComponentIsPresent _ path name = this.getSeqChildIsPresent path name
    abstract member getLocalVariableDeclaration : LocalVariable -> string;
    abstract member getLongTypedefName : TypeDefinitionOrReference -> string
    abstract member getQualifiedTypeName : TypeDefinitionOrReference -> string -> string
    abstract member getLongTypedefNameBasedOnModule : FE_TypeDefinition -> string -> string
    abstract member getLongTypedefNameFromReferenceToTypeAndCodegenScope : ReferenceToType -> TypeDefinitionOrReference -> CodegenScope -> string option
    abstract member longTypedefName2 : TypeDefinitionOrReference -> bool -> string -> string
    abstract member adjustTypedefWithFullPath : string -> string -> string;
    abstract member getEmptySequenceInitExpression : string -> string
    abstract member callFuncWithNoArgs : unit -> string
    abstract member extractEnumClassName : string -> string -> string -> string
    abstract member presentWhenName : TypeDefinitionOrReference option -> ChChildInfo -> string;
    abstract member presentWhenName0 : TypeDefinitionOrReference option -> Asn1AcnAst.ChChildInfo -> string;
    abstract member getParamTypeSuffix : Asn1AcnAst.Asn1Type -> string -> Codec -> CodegenScope;
    abstract member getParamTypeSuffixForEquals : Asn1AcnAst.Asn1Type -> string -> Codec -> CodegenScope;
    abstract member getParamValue   : Asn1AcnAst.Asn1Type -> AccessPath -> Codec -> string

    abstract member getParamType    : Asn1AcnAst.Asn1Type -> Codec -> CodegenScope
    abstract member getParamTypeAtc : Asn1AcnAst.Asn1Type -> Codec -> CodegenScope
    
    // Additional Methods for ACN Deep Field Access for Object Oriented Languages
    // parent SEQUENCE, the child's type id (its ASN.1 path, independent of -fp / backend names), dependencies
    abstract member isAcnInlineRequired : Asn1AcnAst.Asn1Type -> ReferenceToType -> AcnInsertedFieldDependencies -> bool
    default this.isAcnInlineRequired _ _ _ = false
    // uPER: the component's own encoding differs from the one its class method writes (Python, whose templates call the class)
    abstract member isUperInlineRequired : Asn1AcnAst.Asn1Type -> bool
    default this.isUperInlineRequired _ = false
    /// The module whose type names a codec body uses without a prefix.
    abstract member moduleOfCodecBody : Asn1AcnAst.Asn1Type -> string
    default this.moduleOfCodecBody t = t.moduleName
    // Cycle ch1: the decode body of an ACN-inserted string field, printed by the string templates into the local (first
    // argument) with the class of the enclosing decoder; second argument: the class of the field's typedef. Python only;
    // C / Ada / Scala / Rust decode in place.
    abstract member acnStringFieldDecodeBody : string -> string -> string -> string
    default this.acnStringFieldDecodeBody _ _ body = body
    abstract member getExternalField : ((AcnDependency -> bool) -> string) -> RelativePath -> Asn1AcnAst.Sequence -> CodegenScope -> string
    default this.getExternalField (getExternalField0: ((AcnDependency -> bool) -> string)) _ _ _ =
        let filterDependency (d:AcnDependency) =
            match d.dependencyKind with
            | AcnDepPresenceBool   -> true
            | _                    -> false
        getExternalField0 filterDependency
        
    abstract member getObjectIdentifierIsValidExpr : CodegenScope -> bool -> string
    default this.getObjectIdentifierIsValidExpr (p: CodegenScope) (isRelative: bool) : string =
        let namespacePrefix = this.rtlModuleName
        let ptr = this.getPointer p.accessPath
        if isRelative then sprintf "%sRelativeOID_isValid(%s)" namespacePrefix ptr
        else sprintf "%sObjectIdentifier_isValid(%s)" namespacePrefix ptr

    // End of additional methods

    abstract member rtlModuleName   : string
    abstract member hasModules      : bool
    abstract member allowsSrcFilesWithNoFunctions : bool
    abstract member requiresValueAssignmentsInSrcFile      : bool
    abstract member requiresHandlingOfEmptySequences : bool
    abstract member requiresHandlingOfZeroArrays : bool

    /// Sanitize a program-unit / module name so it is a valid identifier in the
    /// target language.  Default returns the name unchanged; Rust overrides to
    /// replace hyphens with underscores and prefix a leading underscore when the
    /// name starts with a digit.
    abstract member sanitizeModuleName : string -> string

    abstract member supportsStaticVerification      : bool
    abstract member AssignOperator   :string
    abstract member TrueLiteral      :string
    abstract member FalseLiteral     :string
    abstract member emptyStatement   :string
    default _.emptyStatement = ""
    abstract member bitStreamName    :string
    abstract member unaryNotOperator :string
    abstract member modOp            :string
    /// Issue 426: a present-when quotient or remainder (op: "/" or modOp) of two INTEGERs in a language whose operator does not
    /// truncate toward zero (as C and Ada do): Python calls the runtime
    abstract member acnExpressionIntDivision : op:string -> string -> string -> string option
    default _.acnExpressionIntDivision _ _ _ = None
    abstract member eqOp             :string
    abstract member neqOp            :string
    /// Issue 402: an INTEGER field read as an operand of a present-when expression, converted so that the expression is
    /// evaluated in the signed integer type (mathematically, as Python does) instead of in the field's own type
    /// (unsigned / modular, or a -slim type). Called for the operands of a comparison that PresentWhenArithmetic typed
    /// signed (AcnExpression); identity by default (Scala / Python / Rust output unchanged).
    abstract member acnExpressionIntOperand : intClass:Asn1AcnAst.IntegerClass -> sOperand:string -> string
    default _.acnExpressionIntOperand _ sOperand = sOperand
    /// q/issues.md Issue 473 (cycle fe1): the INTEGER side of a comparison with a REAL one (`a > 1.5`, `r > 0`), converted to
    /// the REAL type of the runtime. Identity by default: C and Python convert by themselves.
    abstract member acnExpressionIntToReal : sExpression:string -> string
    default _.acnExpressionIntToReal sExpression = sExpression
    /// A REAL field read as an operand of a present-when expression, in the REAL type of the runtime (C and Ada
    /// -slim: a 32-bit field has a type of its own). Identity by default.
    abstract member acnExpressionRealOperand : realClass:Asn1AcnAst.RealClass -> sOperand:string -> string
    default _.acnExpressionRealOperand _ sOperand = sOperand
    /// Cycle pw2 (Issue 424): the same for a comparison evaluated in the unsigned integer type (no sub-expression can be
    /// negative, and one exceeds the signed maximum in the type ranges or in what a received message can carry). The
    /// class follows the base type, not the range: a signed-class field with a non-negative range (`q ZZ (1..5)`,
    /// `ZZ ::= INTEGER`) reaches it too (acn-wire/048 ZU)
    abstract member acnExpressionUIntOperand : intClass:Asn1AcnAst.IntegerClass -> sOperand:string -> string
    default _.acnExpressionUIntOperand _ sOperand = sOperand
    abstract member andOp            :string
    abstract member orOp             :string
    abstract member initMethod       :InitMethod
    abstract member decodingKind     :DecodingKind
    abstract member ArrayInitByAppend : bool
    default _.ArrayInitByAppend = false
    abstract member TempArrayItemSuffix: string
    default _.TempArrayItemSuffix = "_Temp"
    abstract member usesWrappedOptional: bool
    abstract member needsExistSequence: bool
    default _.needsExistSequence = true
    abstract member integerIsAlwaysSigned: bool
    default _.integerIsAlwaysSigned = false
    abstract member usesBooleanPresenceBits: bool
    default _.usesBooleanPresenceBits = false
    abstract member usesChoiceTempVarPath: bool
    default _.usesChoiceTempVarPath = false
    abstract member supportsAcnIcdForUndeclaredType: bool
    default _.supportsAcnIcdForUndeclaredType = true
    abstract member resolveAcnPrmRefTypeEmission: prmTypeName:string -> resolvedKind:Asn1AcnAst.Asn1TypeKind option -> intZero:string -> string * string
    default _.resolveAcnPrmRefTypeEmission prmTypeName _resolvedKind _intZero = prmTypeName, ""
    abstract member needsAcnChoiceDeterminantParam: bool
    default _.needsAcnChoiceDeterminantParam = false
    abstract member nullValueForAbsentOptional: string option
    default _.nullValueForAbsentOptional = None
    abstract member getEnumIntLocalVarName: baseName:string -> string
    default _.getEnumIntLocalVarName baseName = $"intVal_{baseName}"
    abstract member adjustChildDecodeResultExpr: codec:Codec -> isPrimitive:bool -> parentId:string -> childName:string -> defaultResult:string option -> string option
    default _.adjustChildDecodeResultExpr _codec _isPrimitive _parentId _childName defaultResult = defaultResult
    abstract member getInitAssignmentLhs: p:CodegenScope -> string
    default this.getInitAssignmentLhs p = this.getValue p.accessPath
    abstract member adjustEnumAccessForValidation: AccessPath -> AccessPath
    default _.adjustEnumAccessForValidation path = path
    /// The decoder's local for the presence of an OPTIONAL child (Copy decoding), from the path of its SEQUENCE.
    abstract member existLocalName: AccessPath -> Asn1Child -> string
    default _.existLocalName _ child = ToC (child._c_name + "_exist")
    /// The access path that the ENUMERATED codec body reads / writes when it differs from the value's own path (Python).
    abstract member enumInPlacePath: Codec -> AccessPath -> AccessPath option
    default _.enumInPlacePath _ _ = None
    abstract member maybeWrapValueInConstructor: typeRef:TypeDefinitionOrReference -> typeKind:Asn1TypeKind -> modName:string -> value:string -> string
    default _.maybeWrapValueInConstructor _typeRef _typeKind _modName value = value
    abstract member prefixWithModule: modName:string -> name:string -> string
    default _.prefixWithModule _modName name = name
    abstract member getObjectIdentifierAccessPair: p:CodegenScope -> string * string
    default this.getObjectIdentifierAccessPair p = (this.joinSelection p.accessPath, this.getAccess p.accessPath)
    abstract member qualifyNameWithModule: targetMod:string -> curMod:string -> name:string -> string
    /// Name of a function of the generated code (e.g. an init function) as an automatic-test
    /// file calls it. Ada test files USE every package, so a name that two packages define
    /// (a type in two modules) is ambiguous unless qualified with its package.
    abstract member atcQualifiedFuncName: programUnit:string -> funcName:string -> string
    /// Constructs the prefix for a cross-module function call (e.g. "pu." for Ada,
    /// "pu::" for Rust). The moduleName is the raw (ToC'd) program unit name.
    abstract member constructCrossModuleFuncPrefix: moduleName:string -> string
    abstract member constructCrossModuleTypeDefPrefix: moduleName:string -> string
    default _.atcQualifiedFuncName _programUnit funcName = funcName
    default _.constructCrossModuleFuncPrefix (moduleName: string) = moduleName + "."
    default _.constructCrossModuleTypeDefPrefix (moduleName: string) = moduleName + "."
    default _.qualifyNameWithModule _targetMod _curMod name = name
    abstract member wrapIA5StringValue: typeRef:TypeDefinitionOrReference -> modName:string -> literal:string -> string
    default _.wrapIA5StringValue _typeRef _modName literal = literal
    abstract member formatEnumValueInit: enumTd:FE_EnumeratedTypeDefinition -> itemCName:string -> defaultValue:string -> string
    default _.formatEnumValueInit _enumTd _itemCName defaultValue = defaultValue
    abstract member formatValueAssignmentTestCase: typeKind:Asn1TypeKind -> valueType:string -> initStmt:string -> string
    default _.formatValueAssignmentTestCase _typeKind _valueType initStmt = initStmt
    abstract member adjustTestCaseObjectIdentifierInit: modName:string -> tasName:string -> initStmt:string -> string
    default _.adjustTestCaseObjectIdentifierInit _modName _tasName initStmt = initStmt
    abstract member isObjectOriented: bool
    abstract member nullTerminatorByte: byte option
    abstract member charToNumericValueExpression : string -> string
    default this.charToNumericValueExpression charValue = charValue

    /// Converts an ASCII code (given as a decimal string) to a character literal
    abstract member validationStringPrefix : string
    default this.validationStringPrefix = "str"
    abstract member shouldRemoveModulePrefixFromTypedef : bool
    default this.shouldRemoveModulePrefixFromTypedef = false
    abstract member scopeErrorCodeNamesPerTypeAssignment : bool
    default this.scopeErrorCodeNamesPerTypeAssignment = false
    abstract member subtypeDecodeWrap : pp:string -> currentTypeName:string -> isPrimitive:bool -> string option
    default _.subtypeDecodeWrap _pp _currentTypeName _isPrimitive = None
    abstract member getEnumSelectionJoin : AccessPath -> string
    // XER enum encode switches on the enum VALUE, so the default must dereference to the value
    // (e.g. C "(*pVal)"), not the bare selection path (which for a ByPointer param is "pVal" and
    // yields invalid `switch(pVal)`). Python overrides this to append ".val" for child paths.
    default this.getEnumSelectionJoin path = this.getValue path
    abstract member getAlignmentByteTypeName : string
    default this.getAlignmentByteTypeName = "NextByte"
    abstract member getAlignmentWordTypeName : string
    default this.getAlignmentWordTypeName = "NextWord"
    abstract member getAlignmentDWordTypeName : string
    default this.getAlignmentDWordTypeName = "NextDWord"
    abstract member shouldApplyToCToPackageName : bool
    default this.shouldApplyToCToPackageName = false
    abstract member shouldAppendToBodyFile : bool
    default this.shouldAppendToBodyFile = false
    abstract member shouldGenerateInitFiles : bool
    default this.shouldGenerateInitFiles = false
    abstract member shouldAppendTestCaseFile : bool
    default this.shouldAppendTestCaseFile = false
    abstract member shouldWriteThenAppendTestSuite : bool
    default this.shouldWriteThenAppendTestSuite = false
    abstract member bitStringValueToByteArray:  BitStringValue -> byte[]

    abstract member amberDecodePrefix : string

    abstract member toHex : int -> string
    abstract member uper  : Uper_parts;
    abstract member acn   : Acn_parts
    abstract member init  : Initialize_parts
    abstract member atc   : Atc_parts
    abstract member getValueAssignmentName : ValueAssignment -> string

    abstract member CreateMakeFile : AstRoot -> DirInfo -> unit
    abstract member CreateAuxFiles : AstRoot -> DirInfo -> string list*string list -> string -> unit

    abstract member getDirInfo : Targets option -> string -> DirInfo
    abstract member getTopLevelDirs : Targets option -> string list
    abstract member getBoardNames : Targets option -> string list
    abstract member getBoardDirs : Targets option -> string list

    abstract member adaptAcnFuncBody: Asn1AcnAst.AstRoot -> Asn1AcnAst.AcnInsertedFieldDependencies -> AcnFuncBody -> isValidFuncName: string option -> Asn1AcnAst.Asn1Type -> Codec -> AcnFuncBody
    abstract member adaptFuncBodyChoice: Asn1TypeKind -> Codec -> IUper -> Asn1Encoding -> string -> string -> string -> string
    abstract member choiceChildDecodePath: choicePath:AccessPath -> sChildName:string -> AccessPath option
    // Merges encode/decode constant bodies into single classes (Python) or returns legacy procs (others)
    abstract member assembleAllProcs: arrsEncConstBodies:string list -> arrsDecConstBodies:string list -> arrsFuncsAndOtherProcs:string list -> arrsLegacyAllProcs:string list -> string list
    abstract member generateSequenceAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Sequence -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateIntegerAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Integer -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateBooleanAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Boolean -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateOctetStringAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.OctetString -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateBitStringAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.BitString -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateSequenceOfLikeAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> SequenceOfLike -> SequenceOfLikeProofGen -> Codec -> string list * string option
    abstract member generateOptionalAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> SequenceOptionalChild -> Codec -> string list * string
    abstract member generateChoiceAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Choice -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateNullTypeAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.NullType -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateEnumAuxiliaries: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Enumerated -> NestingScope -> AccessPath -> Codec -> string list

    abstract member generatePrecond: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Codec -> string list
    abstract member generatePostcond: Asn1AcnAst.AstRoot -> Asn1Encoding -> p: CodegenScope -> t: Asn1AcnAst.Asn1Type -> Codec -> string list
    abstract member generateSequenceChildProof: Asn1AcnAst.AstRoot -> Asn1Encoding -> stmts: string option list -> SequenceProofGen -> Codec -> string list
    abstract member generateSequenceProof: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Sequence -> NestingScope -> AccessPath -> Codec -> string list
    abstract member generateChoiceProof: Asn1AcnAst.AstRoot -> Asn1Encoding -> Asn1AcnAst.Asn1Type -> Asn1AcnAst.Choice -> stmt: string -> AccessPath -> Codec -> string
    abstract member generateSequenceOfLikeProof: Asn1AcnAst.AstRoot -> Asn1Encoding -> SequenceOfLike -> SequenceOfLikeProofGen -> Codec -> SequenceOfLikeProofGenResult option
    abstract member generateIntFullyConstraintRangeAssert: topLevelTd: string -> CodegenScope -> Codec -> string option

    abstract member generateOctetStringInvariants: SIZE -> SIZE -> string list
    abstract member generateBitStringInvariants:  SIZE -> SIZE -> string list
    abstract member generateSequenceInvariants: Asn1AcnAst.Asn1Child list-> string list
    abstract member generateSequenceOfInvariants: SIZE -> SIZE -> string list

    abstract member generateSequenceSizeDefinitions: (AcnGenericTypes.AcnAlignment option)-> (AcnGenericTypes.AcnAlignment option)-> (BigInteger)->(BigInteger)-> (Asn1AcnAst.SeqChildInfo list) -> string list
    abstract member generateChoiceSizeDefinitions: AcnGenericTypes.AcnAlignment option ->AcnGenericTypes.AcnAlignment option-> BigInteger->BigInteger->Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>->Asn1AcnAst.ChChildInfo list-> string list
    //(typeDef : Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) (acnMinSizeInBits : BigInteger) (acnMaxSizeInBits : BigInteger) (maxSize : SIZE) (acnEncodingClass : SizeableAcnEncodingClass) (acnAlignment : AcnAlignment option) (child : Asn1AcnAst.Asn1Type)
    abstract member generateSequenceOfSizeDefinitions: Map<ProgrammingLanguage, FE_SizeableTypeDefinition> -> BigInteger -> BigInteger-> SIZE -> Asn1AcnAst.SizeableAcnEncodingClass -> AcnGenericTypes.AcnAlignment option -> AcnGenericTypes.AcnAlignment option -> Asn1AcnAst.Asn1Type -> string list * string list
    abstract member generateSequenceSubtypeDefinitions: dealiased: string -> Map<ProgrammingLanguage, FE_SequenceTypeDefinition> -> Asn1AcnAst.Asn1Child list -> string list
    abstract member real_annotations : string list
    abstract member getTypeBasedSuffix: FunctionType -> Asn1AcnAst.Asn1TypeKind -> string

    // ─────────────────────────────────────────────────────────────────────
    // Language-specific behaviour members added to eliminate hard-coded
    // `match ProgrammingLanguage.ActiveLanguages.Head with | Rust -> ... | _ -> ...`
    // in the F# backend.  Each has a sensible default (the C/Ada behaviour)
    // and is overridden only by the backend that needs different output.
    // ─────────────────────────────────────────────────────────────────────

    /// Init expression for a NullType constant.
    /// Default "0" (C/Ada/Scala/Python); Rust overrides to "()".
    /// Replaces DAstConstruction.fs:97, DAstInitialize.fs:497.
    abstract member nullTypeInitExpression : string
    default _.nullTypeInitExpression = "0"

    /// Default init value for complex types (the fall-through arm of
    /// extractDefaultInitValue).
    /// Default "null" (C/Ada/Scala/Python); Rust overrides to "Default::default()".
    /// Replaces DAstUtilFunctions.fs:57.
    abstract member complexTypeDefaultInit : string
    default _.complexTypeDefaultInit = "null"

    /// Annotations (e.g. `"extern"`, `"pure"`) attached to a generated
    /// function definition.  The `FunctionType` argument lets backends
    /// choose different annotations per function kind.
    /// Default: `[]` for all function types.
    /// Scala overrides: `["extern"]` for UPER/ACN/XER, `["extern"; "pure"]` for init.
    /// Replaces DAstInitialize.fs:315, FE_TypeDefinition.fs:622,
    /// DAstUPer.fs:267, AcnPrimitives.fs:343.
    abstract member funcDefAnnotations : FunctionType -> string list
    default _.funcDefAnnotations _ = []

    /// Wrap an IA5String constant-initialisation expression in a language-
    /// specific struct literal when needed.
    /// Default: returns `initStr` unchanged (identity).
    /// Rust overrides: `if tdName = "" then initStr else sprintf "%s { arr: %s }" tdName initStr`.
    /// Replaces DAstInitialize.fs:391-393.
    abstract member wrapIA5StringConstantInit : tdName:string -> initStr:string -> string
    default _.wrapIA5StringConstantInit _tdName initStr = initStr

    /// Whether to use the inline init expression (`initExpressionFnc()`)
    /// instead of a function-call (`funcName + initMethSuffix`) for complex
    /// child types.
    /// Default: `false` (use function-call form — C/Ada/Scala/Python).
    /// Rust overrides: `true`.
    /// Replaces DAstInitialize.fs:761-764, 1374-1378.
    abstract member useInlineInitExpression : bool
    default _.useInlineInitExpression = false

    /// Whether byte arrays and similar fixed-size collections must be padded
    /// to their maximum size in generated value literals.
    /// Default: `false` (C/Ada/Scala/Python).
    /// Rust overrides: `true`.
    /// Replaces the `match Rust -> padBytes ... | _ -> ...` blocks in DAstVariables.fs.
    abstract member padByteArraysToMaxSize : bool
    default _.padByteArraysToMaxSize = false

    /// Wrap an optional child value in the language's `Some(...)` constructor.
    /// Default: identity (the value is used as-is).
    /// Rust overrides: `sprintf "Some(%s)" childValue`.
    /// Replaces DAstVariables.fs:417-435.
    abstract member wrapOptionalValueInSome : childValue:string -> string
    default _.wrapOptionalValueInSome childValue = childValue

    /// The expression used for an *absent* optional child in a value literal.
    /// Empty string means "fall back to supportsInitExpressions logic".
    /// Default: `""` (C/Ada/Scala — use initExpressionFnc or None).
    /// Rust overrides: `"None"`.
    /// Replaces DAstVariables.fs:433-438.
    abstract member absentOptionalExpression : string
    default _.absentOptionalExpression = ""

    /// Amber (pointer-prefix) pair for test-case generation, per type kind.
    /// Returns (encAmber, initAmber).
    /// Default: `("", "")` for IA5String (all others use the caller's default).
    /// Rust overrides: `("&", "&")` for IA5String.
    /// Replaces DastTestCaseCreation.fs:31.
    abstract member getAmberForType : Asn1AcnAst.Asn1TypeKind -> string * string
    default _.getAmberForType _ = ("", "")

    /// Format the init statement for a value-assignment or automatic test
    /// case.  The type-kind, module name, and TAS name are provided so
    /// backends can prepend/append language-specific boilerplate.
    /// Default: identity (return initStatement unchanged).
    /// Scala overrides: prepend `"val tc_data = "` for Integer.
    /// Python overrides: append `"tc_data.__class__ = %s" qualifiedAlias` for structured ReferenceType.
    /// Replaces DastTestCaseCreation.fs:85-111, 145-155.
    abstract member formatInitStatementForTestCase : Asn1AcnAst.Asn1TypeKind -> modName:string -> tasName:string -> initStatement:string -> string
    default _.formatInitStatementForTestCase _typeKind _modName _tasName initStatement = initStatement

    /// Convert a character-set string to the target language's validation
    /// literal (e.g. Rust `b"..."` byte-slice vs C `"..."` double-quoted).
    /// Produce the (v1_name, v2_name) pair used for choice-child equality
    /// comparison temp variables.
    /// Default: `(childName, childName)` (same name for both sides — C/Ada/Python).
    /// Scala overrides: `(sprintf "%s_%s_tmp" path1 childName, sprintf "%s_%s_tmp" path2 childName)`.
    /// Rust overrides: `(childName + "1", childName + "2")`.
    /// Replaces DAstEqual.fs:92-101.
    abstract member getChoiceChildComparisonNames : Asn1AcnAst.ChChildInfo -> path1:string -> path2:string -> childName:string -> string * string
    default _.getChoiceChildComparisonNames _ _ _ childName = (childName, childName)

    /// Format the default-init expression for a choice child temp variable
    /// in a test-case init function.
    /// Default: `""` — the F# call site uses `extractDefaultInitValue` when
    /// this returns empty (C/Ada/Rust/Python).
    /// Scala overrides: returns `sChildTypeDef + suffix + "()"`.
    /// Replaces DAstInitialize.fs:1253-1257.
    abstract member formatChoiceTestCaseInit : sChildTypeDef:string -> string
    default _.formatChoiceTestCaseInit _ = ""

    /// Format an ACN determinant update statement.
    /// Default: returns `updateStatement` unchanged.
    /// Scala overrides: wraps with `sprintf "val %s = %s.%s\n%s" choicePath checkPath[0] choicePath updateStatement`.
    /// Replaces AcnDependencies.fs:358-364.
    abstract member formatAcnDeterminantUpdate : choicePath:string -> checkPath:string list -> updateStatement:string -> string
    default _.formatAcnDeterminantUpdate _choicePath _checkPath updateStatement = updateStatement

    /// Generate a `Default` impl for an enumerated type.
    /// Default: `""` (no impl — C/Ada/Scala/Python).
    /// Rust overrides: `sprintf "impl Default for %s { fn default() -> Self { %s::%s } }" typeName typeName firstEnumName`.
    /// Replaces DAstTypeDefinition.fs:411-416.
    abstract member generateEnumDefaultImpl : typeName:string -> firstEnumName:string -> string
    default _.generateEnumDefaultImpl _typeName _firstEnumName = ""

    /// Returns the language-specific suffix for ACN integer decode function names.
    /// E.g. C uses "Int8", Rust uses "_i8". Empty string means no suffix (full-width type).
    abstract member getIntDecFuncSuffix : Asn1AcnAst.IntegerClass -> string
    default _.getIntDecFuncSuffix intClass =
        match intClass with
        | Asn1AcnAst.ASN1SCC_Int8      _ -> "Int8"
        | Asn1AcnAst.ASN1SCC_Int16     _ -> "Int16"
        | Asn1AcnAst.ASN1SCC_Int32     _ -> "Int32"
        | Asn1AcnAst.ASN1SCC_Int64     _ -> ""
        | Asn1AcnAst.ASN1SCC_Int       _ -> ""
        | Asn1AcnAst.ASN1SCC_UInt8     _ -> "UInt8"
        | Asn1AcnAst.ASN1SCC_UInt16    _ -> "UInt16"
        | Asn1AcnAst.ASN1SCC_UInt32    _ -> "UInt32"
        | Asn1AcnAst.ASN1SCC_UInt64    _ -> ""
        | Asn1AcnAst.ASN1SCC_UInt      _ -> ""

    abstract member getRealEncodingSuffix: floatingPointSizeInBytes:BigInteger -> RealClass -> string
    default _.getRealEncodingSuffix _ cls =
        match cls with
        | ASN1SCC_REAL | ASN1SCC_FP64 -> ""
        | ASN1SCC_FP32                -> "_fp32"

    /// True when a string value must be rendered as a sequence of single-character
    /// literals (Rust: `[b'a', b'b', 0]`). False keeps one literal for the whole string.
    abstract member stringValueAsCharList : bool
    default _.stringValueAsCharList = false

    /// True when the generated test-suite runner must import the <pu>_auto_tcs units
    /// (Rust `use crate::<pu>_auto_tcs::*;`). C/Ada/Scala/Python: false.
    abstract member atcRunnerImportsAutoTcsUnits : bool
    default _.atcRunnerImportsAutoTcsUnits = false

    /// True when the automatic tests also cover invalid in-memory values: a valid
    /// test value with one CHOICE selector set to <X>_NONE or one ENUMERATED field set
    /// outside its items, which validation and encoding must reject (C). Ada, Scala
    /// and Rust cannot represent such values; Python is not covered yet.
    abstract member atcEmitsInvalidValueTests : bool
    default _.atcEmitsInvalidValueTests = false

    /// Automatic tests with a value just outside one constraint (coverage step 11c, DastTestCaseCreation
    /// constraintViolationTestCases): C and Ada.
    abstract member atcEmitsConstraintViolationTests : bool
    default _.atcEmitsConstraintViolationTests = false

    /// Coverage cycle 15n: a constraint-violation test per IA5String / NumericString node whose characters 1 .. max + 1
    /// are all set, without the terminating NUL (a value only a char array without a length can hold): the validator and
    /// every checked encoder must reject it, reading nothing past the array. Placed after all other tests. C only.
    abstract member atcEmitsUnterminatedStringTests : bool
    default _.atcEmitsUnterminatedStringTests = false

    /// Coverage cycle 15n: the SIZE checks of an IA5String / NumericString validator read the string's length once,
    /// into a local, instead of once per bound (the C length is a bounded scan the compiler cannot merge). C only.
    abstract member validatorStringLengthOnce : bool
    default _.validatorStringLengthOnce = false

    /// Coverage cycle g100-2: a reference site's validator calls the referenced type's validator first and checks its
    /// own constraints only when that call succeeds, so a site SIZE bound that the called validator already checks (its
    /// own SIZE range is inside the bound) is TRUE on every value that reaches it and is not compared again
    /// (DastValidate2.referencedSizeRange). C only: Ada's validator Post facts restate the site checks (cycle b4a) and
    /// the other backends have no coverage goal. Sound only where the referenced validator really compares the SIZE: a
    /// backend whose typedef enforces a size range instead of a check (Ada TypedefsEnforceRanges) must not enable it.
    abstract member validatorDropsImpliedSiteSizeBounds : bool
    default _.validatorDropsImpliedSiteSizeBounds = false

    /// Automatic tests that call T_Equal with two different values (coverage step 14a, DastTestCaseCreation
    /// equalityVariantTestCases, AutomaticTestCase.variants): C and Ada.
    abstract member atcEmitsEqualityVariantTests : bool
    default _.atcEmitsEqualityVariantTests = false

    /// Coverage cycle 15h: the guarded Equal checks can compare the bits of a BIT STRING node (macro atcDiffBits); Ada
    /// not with -adaBitStringAlignment (the elements are then octets that hold the bits).
    abstract member atcBitStringDiffSupported : bool
    default _.atcBitStringDiffSupported = true

    /// Coverage cycle 15i: the comparison of a node with nothing to compare in the guarded Equal checks (C: the general
    /// form, as before; Ada: "True").
    abstract member atcEmptyComparison : AtcEmptyComparison
    default _.atcEmptyComparison = EmptyComparisonAsWritten

    /// Coverage cycle 15h (VR): the Equal tests take the lifted "another value" variants as guarded checks (a
    /// comparison of the changed node, macro equalityVariantCheckGuarded). C since 15h, Ada since cycle 15i (the CHOICE
    /// selector literals are named through the package of the dealiased definition, DastTestCaseCreation.activeDiff).
    abstract member atcEmitsGuardedValueReplacements : bool
    default _.atcEmitsGuardedValueReplacements = false

    /// Automatic tests for a type assignment that has no test of its own (coverage step 14j task 0,
    /// DastTestCaseCreation validityTestCases): IsConstraintValid must accept every automatic test value. C and Ada.
    abstract member atcEmitsValidityTests : bool
    default _.atcEmitsValidityTests = false

    /// Coverage cycle 15l: one automatic test per type assignment with an init function and a validator: the init
    /// value must be accepted by the validator (DastTestCaseCreation initValidityTestCases). C and Ada.
    abstract member atcEmitsInitValidityTests : bool
    default _.atcEmitsInitValidityTests = false

    /// Coverage cycle 15o: one more uPER / ACN round trip per tested type assignment whose automatic test values hold
    /// a SEQUENCE OF of minimum size 0: the first such value with every such list empty (AutomaticTestCase.emptied),
    /// guarded at run time by the generated validator (DastTestCaseCreation emptiedListTestCases). C and Ada.
    abstract member atcEmitsEmptiedListTests : bool
    default _.atcEmitsEmptiedListTests = false

    /// Coverage cycle 15o round 2: the name of a test kind new since 15o (`emptied_UPER_000012`, ...): a name no ASN.1
    /// name can produce where the language allows it (C: prefix `tc__`, the 15h rule: `--` cannot occur in an ASN.1
    /// name); Ada: `test_case_` (every Ada identifier can be derived from an ASN.1 name: q/issues.md Issue 200)
    abstract member atcOwnTestName : string -> string
    default _.atcOwnTestName s = "test_case_" + s

    /// Coverage cycle 15y round 2: the two objects of an Equal "same value written twice" test, as the value statements
    /// name them, given the test file's package (sFilePkg): names no ASN.1 name can hide or be hidden by. C: `tc__data` /
    /// `tc__data2` (the 15h `tc__` rule); Ada: components of a package nested in the test named like the file's package
    /// (the 15h rule: no new directly visible name), reached by expanded name only.
    abstract member atcSameValueObjects : string -> string * string
    default _.atcSameValueObjects _ = "tc_data", "tc_data2"

    /// Coverage cycle g100-3a (F): a second constraint-violation test per alphabet violation of an IA5String node, with
    /// the highest printable character outside the alphabet (master's test takes the lowest one, which fails only the
    /// lower bounds of the alphabet's ranges), in the g100 group after the 15y tests. C only.
    abstract member atcEmitsTopCharAlphabetTests : bool
    default _.atcEmitsTopCharAlphabetTests = false

    /// Coverage cycle g100-3a (E): one Equal test per variable-size BIT STRING type assignment with a size k, k % 8 <> 0:
    /// the same k bits are equal, the last bit toggled is not, a bit beyond k toggled is still equal (the C Equal compares
    /// the last octet shifted by nCount % 8), in the g100 group after the 15y tests. C only (Ada compares slices).
    abstract member atcEmitsTrailingBitsEqualTests : bool
    default _.atcEmitsTrailingBitsEqualTests = false

    /// Coverage cycle g100-3b (C1 / D): an invalid value of a referenced type assignment (the violation of its own
    /// constraint-violation test) copied into a type assignment's value where it calls that validator (an ALWAYS ABSENT
    /// child made present, element 0 of a list), guarded, in the g100 group after the trailing-bits tests. C only.
    abstract member atcEmitsCopiedViolationTests : bool
    default _.atcEmitsCopiedViolationTests = false

    /// Coverage cycle g101-b: the copied-violation test (g100-3b) at a reference node with constraints of its own (the
    /// root of an alias type assignment, a SEQUENCE child on the walk) whose CHOICE excludes an alternative: the violation
    /// of the referenced type assignment's own constraint-violation test inside an excluded alternative, copied into the
    /// node, must be rejected with that type assignment's code (the node's validation calls its validator first). No
    /// start value of the type assignment selects such an alternative, so no other test sends a value the referenced
    /// validator rejects through that call. C and Ada.
    abstract member atcEmitsExcludedAlternativeCopiedTests : bool
    default _.atcEmitsExcludedAlternativeCopiedTests = false

    /// Coverage cycle g101-b: the copied value of a copied-violation test, as the value statements name it, given the
    /// test file's package (sFilePkg): C `tc__elem` (the 15h `tc__` rule); Ada: a component of a package nested in the
    /// test named like the file's package (the 15h rule, as atcSameValueObjects).
    abstract member atcCopiedElemObject : string -> string
    default _.atcCopiedElemObject _ = "tc__elem"

    /// Coverage cycle g101-b (Codex r1): the name a copied-violation test writes for a type definition (program unit,
    /// type name) in a qualified expression of its value statements (`T'(...)`), when it must not be the bare name.
    /// Ada: `Standard.<unit>.<type>` (a test file's package `test_case_NNN`, and the test's own package named like it,
    /// hide a type of that name made visible by the use clause: "subtype mark required"); None: the statements as
    /// generated (C has no qualified expressions).
    abstract member atcQualifiedTypeName : string -> string -> string option
    default _.atcQualifiedTypeName _ _ = None

    /// Coverage cycle 15l: the init-validity test of a type assignment without a tested encoding also calls the init
    /// functions of its children (no other test calls them: the encode / decode tests' dummy init calls are missing).
    /// Ada: a parent's _Init inlines its children's expressions, so their _Init functions are reached only by a call.
    /// C: false (with -ig no child init function is emitted, without -ig the parent's _Initialize calls them).
    abstract member atcInitTestCallsChildInits : bool
    default _.atcInitTestCallsChildInits = false

    /// The statement that changes the value at the path for the Equal tests (coverage step 14a), when the language
    /// can hold the changed value: C (its typedefs are base types); None elsewhere.
    abstract member atcEqualityToggle : EqualityToggle -> AccessPath -> string option
    default _.atcEqualityToggle _ _ = None

    /// True when the automatic tests also decode an ACN stream that holds an
    /// ENUMERATED code no item uses (a gap between the item values); the decoder must
    /// fail (C, Ada). See AcnEnum.createInvalidCodeStream.
    abstract member atcEmitsInvalidStreamTests : bool
    default _.atcEmitsInvalidStreamTests = false

    /// True when such a test may use a code outside the items' min..max, because the
    /// ACN integer decoders do not check it (C). The Ada decoders reject it before
    /// the switch (postcondition Result.Success and IntVal in minVal .. maxVal).
    abstract member atcInvalidStreamCodeOutsideItemRange : bool
    default _.atcInvalidStreamCodeOutsideItemRange = false

    /// the packages of the runtime that the text of an infinity (doubleValueToString) needs
    abstract member realInfinityPackages : string list
    default _.realInfinityPackages = []

    /// Units that the automatic test files must import when they contain such tests,
    /// because the stream is written with the ACN runtime (C header, Ada child units).
    abstract member atcInvalidStreamPackages : string list
    default _.atcInvalidStreamPackages = []

    /// Decode fault sweep of the uPER / ACN automatic tests (see AtcDecodeSweep); isLiveDeduced: the PDU is
    /// decoded from a stream of exactly the encoded length (Codec_Decode_exact_length). Scala, Python, Rust:
    /// none yet.
    abstract member atcDecodeSweep : isLiveDeduced:bool -> AtcDecodeSweep
    default _.atcDecodeSweep _ = NoDecodeSweep

    /// Whether every read of a decoder can fail (see ReadFailureModel). With ReadsCanFail every decode part
    /// is MayFail and the decoders keep a check after each part; Ada (ReadsCannotFail) drops the checks
    /// after parts that cannot fail (coverage step 10b, DecodeOutcome.fs).
    abstract member decodeReadFailureModel : ReadFailureModel
    default _.decodeReadFailureModel = ReadsCanFail

    /// Issue 513: without --acn-v2, a CONTAINING whose ACN specification changes the encoding of its contents calls a function
    /// of its own (<Path>_Containing_ACN_Encode / _Decode). C and Ada; the other backends call the function of the contained type.
    abstract member legacyContainingSiteFunctions : bool
    default _.legacyContainingSiteFunctions = false

    /// Coverage step 14c3: a decoder reads nothing for a type with one possible value (ENUMERATED with one item, CHOICE
    /// with one alternative, uPER and ACN uPER-like encodings): it assigns the value, as IntNoneRequired does for
    /// INTEGER (5..5); the RTL read of 0 bits and its check could never fail. C only; the others keep the read.
    abstract member decodeOneValueWithoutRead : bool
    default _.decodeOneValueWithoutRead = false

    /// q/issues.md Issue 106: the decoder of a dependent fails (error code of the dependent) when the component holding
    /// its determinant field is absent in the stream (BackendAst/AbsentHolder.fs, macros acn_dec_absent_holder_guard /
    /// _fail), and the decode local of such a field starts with its initial value. C, Ada and Python; the other backends keep
    /// their output (Scala / Rust: the macros are stubs).
    abstract member decodeFailsWhenHolderAbsent : bool
    default _.decodeFailsWhenHolderAbsent = false

    /// q/issues.md Issue 108 (rule R4): the encoder of a dependent fails (error code of the dependent) when the value
    /// holds the dependent while the component holding its determinant field is absent (BackendAst/AbsentHolder.fs
    /// encodeGuard / presenceEncodeGuard, macros acn_enc_absent_holder_guard / _fail), and such a value is not valid for
    /// the automatic tests (AbsentHolder.holderAbsentChecks). C, Ada and Python; the other backends keep their output (stubs).
    abstract member encodeFailsWhenHolderAbsent : bool
    default _.encodeFailsWhenHolderAbsent = false

    /// q/issues.md Issue 107 (--acn-v2): the RTL AcnInsertedFieldRef carries `in_stream` (set by InitDet; a PatchDet of a
    /// ref whose field is not in the stream writes nothing), the decoder sets it where it reads a field that a consumer
    /// reads through a ref while the component holding the field may be absent, and the refs of such fields are reset
    /// at the start of every SEQUENCE OF element (BackendAst/AbsentHolder.fs, macros acn_deferred_det_in_stream_* /
    /// _mark_in_stream / _reset). C and Ada; the other backends keep their output (stubs).
    abstract member deferredRefTracksStream : bool
    default _.deferredRefTracksStream = false
    /// q/issues.md Issue 306 (--acn-v2): a deferred IA5String determinant of any class but uPER fixed size with the full
    /// alphabet is reserved / written from encodings computed at compile time (Acn_InitDet / PatchDet_Bits), and its
    /// present-when values must have one encoded width (else a located error). C and Ada; the other backends keep
    /// master's path (Rust does not defer string fields, Scala / Python reject --acn-v2).
    abstract member deferredStringByClass : bool
    default _.deferredStringByClass = false

    /// Cycle i231a: how the init functions choose a primitive type's value (DAst.InitValueModel). C and Ada.
    abstract member initValueModel : InitValueModel
    default _.initValueModel = InitValuesAsMaster

    /// Cycle i256 (q/issues.md Issues 256, 244): the comparisons a REAL init value must pass, one per board / storage
    /// the generated code serves (DAst.InitRealCheck; all of them: Ada -t allboards), for the storage class the typedef
    /// declares (Real.storageClass: with -slim an IEEE 754 ACN encoding declares a 32 / 64-bit typedef, round 3)
    abstract member initRealChecks : args:CommandLineSettings -> Asn1AcnAst.RealClass -> InitRealCheck list
    default _.initRealChecks _ _ = [RealCheckDouble]

    /// Cycle i231a: how the validator reads a constraint's string literal that holds a NUL (DAst.StringLiteralNul)
    abstract member validatorStringLiteralNul : StringLiteralNul
    default _.validatorStringLiteralNul = UpToFirstNul

    /// Cycle i231a: the largest arc of an OBJECT IDENTIFIER / RELATIVE-OID value, and the largest second arc under the
    /// first arc 2, that the generated code holds and its RTL validator (ObjectIdentifier_isValid) accepts on the
    /// target. Default (C): the word size's asn1SccUint; the encoder adds 80 to that second arc (asn1crt.c).
    abstract member validatorOidArcLimits : args:CommandLineSettings -> BigInteger * BigInteger
    default _.validatorOidArcLimits args =
        let nMax = BigInteger.Pow(2I, int (8I * args.integerSizeInBytes)) - 1I
        (nMax, nMax - 80I)

    /// Cycle i231a: the constant expression of a string of `length` characters `asciiCode` in an array that holds
    /// `capacity` characters (+ the terminating NUL); used when the init value is not the typedef-size fill of
    /// initializeString (a string subtype with a narrower SIZE). Length 0: initializeString None.
    abstract member initializeStringOfLength : asciiCode:BigInteger -> length:int -> capacity:int -> string
    default this.initializeStringOfLength asciiCode length capacity =
        match length with
        | 0 -> this.initializeString None length
        | _ -> this.initializeString (Some asciiCode) length

    /// Cycle i231a: a string constant `literal` (the value's characters and one NUL) for an array of `capacity`
    /// characters + NUL. Default: the literal (C pads with zeros). Ada: the rest of the array as one aggregate.
    abstract member padStringConstant : literal:string -> length:int -> capacity:int -> string
    default _.padStringConstant literal _ _ = literal

    /// The initialisers of the nElements elements of an array of a constant expression (initFixSizeSequenceOfExpr,
    /// initVarSizeSequenceOfExpr) from the one of an element. Default: that one, the template of the language repeats it.
    abstract member arrayInitElements : sElement:string -> nElements:BigInteger -> string
    default _.arrayInitElements sElement _ = sElement

    /// Whether the constant expressions of the init values are printed. C: with -ig only, so they are not built without it
    /// (one initialiser per element of an array).
    abstract member printsInitConstants : CommandLineSettings -> bool
    default _.printsInitConstants _ = true

    /// Coverage step 14c3: a decoder SEQUENCE joins its parts by what they write, as the encoders do
    /// (DAstUtilFunctions.nestEncodeParts): after a part that writes no ret (an ALWAYS ABSENT child, a one-value part)
    /// the rest follows without `if (ret)`. C only (Ada joins its decode parts by DecodeOutcome).
    abstract member decodeJoinsByWrites : bool
    default _.decodeJoinsByWrites = false

    /// Cycle 15q S8: whether a SEQUENCE's Equal joins the call of a mandatory component's Equal whose type holds no data
    /// (DAstEqual.typeHoldsNoData: NULL, a SEQUENCE of such mandatory components) without `if (ret)` after it: the
    /// callee returns TRUE for any two values. The call stays (its body still runs). C only: in Ada the unguarded
    /// `ret := ...` after `ret := X_Equal (...)` is a useless assignment (-gnatwm).
    abstract member equalSkipsCheckAfterDataLessCall : bool
    default _.equalSkipsCheckAfterDataLessCall = false

    /// Cycle 15w (S8 / G2): Ada. The Equal of a type whose language values hold no data (DAstEqual.typeHoldsNoDataLm:
    /// also a CHOICE with one alternative that holds none, its selector being an enumeration of the alternatives) is
    /// `return True` for a type assignment and is not emitted for an inline type; a SEQUENCE does not compare such a
    /// mandatory component (a comment says why).
    abstract member equalOmitsDataLessComponent : bool
    default _.equalOmitsDataLessComponent = false

    /// Whether the IsConstraintValid of an inline child type is still emitted when its parent no longer calls it
    /// (coverage step 11b: the child cannot be invalid). Scala: the ACN encoders of OPTIONAL children call it too.
    /// Elsewhere only the parent called it, and an uncalled function would be dead code (C line-coverage gate).
    abstract member keepsUncalledChildValidators : bool
    default _.keepsUncalledChildValidators = false

    /// Cycle i174 round 2: whether the second operand of a union of validation statements is preceded by a reset of the
    /// result to "valid". A statement starts from a valid result (a loop runs while it holds, an OPTIONAL / CHOICE child
    /// check that does not apply leaves it), but the union runs its second operand only after the first one failed, so
    /// without the reset `(WITH COMPONENT A) | (WITH COMPONENT B)` or a union of WITH COMPONENTS with an OPTIONAL child
    /// rejected values valid by the second operand. C and Ada (the other backends keep their output).
    abstract member unionRestartsStatementOperand : bool
    default _.unionRestartsStatementOperand = false

    /// Whether an encoder calls its type's IsConstraintValid when that function is AlwaysValid (see
    /// EncoderValidationModel; coverage step 12a).
    abstract member encoderValidationModel : EncoderValidationModel
    default _.encoderValidationModel = EncodersCallEveryValidation

    /// Whether a public decoder calls its type's IsConstraintValid when that function is AlwaysValid (see
    /// DecoderValidationModel; cycle 15j). Separate from encoderValidationModel: Ada's encoder model must not reach
    /// its decoders.
    abstract member decoderValidationModel : DecoderValidationModel
    default _.decoderValidationModel = DecodersCallEveryValidation

    /// What an encode template writes to ret / result and whether it can fail (coverage step 12b, EncodeTemplate).
    /// Unknown everywhere by default: the parts keep their checks (Scala, Python, Rust output unchanged).
    abstract member encodeTemplateOutcome : EncodeTemplate -> EncodeOutcome
    default _.encodeTemplateOutcome _ = EncodeOutcome.unknown

    /// Whether the call of a child's encoder validates the child again (Ada: T_Encode_aux calls IsConstraintValid
    /// unless 12a skipped it; C passes bCheckConstraints = FALSE), so that the call can fail on its validity check.
    /// Coverage step 14q (Q3 b): a type assignment's encoder that validates its value is split into the validation (the
    /// _aux, unchanged for its callers outside the package) and a body without it, which the encoders of the same
    /// package call after their own validation has checked the value (Ada).
    /// Coverage step 14q (Q6 b): MultiAcnUpdate takes the determinant's value from a source whose update sets it on every
    /// path (no chain over the sources' flags with a failing else); C and Ada (Scala / Python: usesWrappedOptional).
    abstract member multiAcnUpdateFromAlwaysSetSource : bool
    default _.multiAcnUpdateFromAlwaysSetSource = false
    /// Issue 105 (legacy ACN): when no source of a MultiAcnUpdate is set (every consumer of the determinant is absent
    /// from the value) the determinant takes its default value instead of failing the encoding; the automatic test
    /// values agree (AcnDependencies.agreedTestCaseValue). C, Ada and Python; ACN fields of type INTEGER, BOOLEAN or ENUMERATED.
    /// Issue 123: the same for a single update whose consumer is absent (the else of checkAccessPath) and for an ACN
    /// parameter's MultiAcnUpdate that is the field's only update; one that is a source of the caller's MultiAcnUpdate
    /// leaves its value unset (its flag FALSE: the caller ignores it).
    abstract member multiAcnUpdateDefaultWhenNoSource : bool
    default _.multiAcnUpdateDefaultWhenNoSource = false
    /// Issue 404: the source locals of a MultiAcnUpdate (one per dependency, AcnDependencies.getUpdateFunctionUsedInEncoding)
    /// of an INTEGER / BOOLEAN / ENUMERATED / NULL field are declared with an initial value. The value is never read (a
    /// source is read only when its update set it: under its _is_initialized flag, or set on every path), but gcc -O1 and
    /// up cannot see that and warns -Wmaybe-uninitialized (an error under -Werror). C only (Ada flow is clean; Scala /
    /// Python / Rust output unchanged).
    abstract member multiAcnUpdateInitSourceLocals : bool
    default _.multiAcnUpdateInitSourceLocals = false
    abstract member encoderBodySplit : bool
    default _.encoderBodySplit = false
    /// Cycle g101-a (ASN1SCC-COV-012): every encoder of a type assignment validates its value at its entry and the
    /// generated packages export no encoder without that validation (Ada), so an encoder arm for a value the entry
    /// validation rejects (the arm of an ALWAYS ABSENT CHOICE alternative, of an ENUMERATED item the node's constraints
    /// exclude) cannot run and is emitted inside an exemption region. C encodes such values through unchecked encodes.
    abstract member encoderArmsRejectedByEntryValidation : bool
    default _.encoderArmsRejectedByEntryValidation = false
    /// Cycle g101-c (ASN1SCC-COV-013): the result check that EncodeOutcome.normalise keeps between the body of an --acn-v2
    /// specialised encoder and its PatchDet calls, where the body's last write of the result is a proved success on every
    /// path (EncodeOutcome.provedEnd), carries an exemption of its FALSE outcome (Ada: proved Posts and RTL contracts;
    /// the check itself stays).
    abstract member exemptsJoinsAfterProvedEnd : bool
    default _.exemptsJoinsAfterProvedEnd = false
    /// Cycle b4a (kappa-P): validators state what their success implies about the value (`Post`, a quantified loop
    /// invariant in SEQUENCE OF validators), split encoders that cannot fail on a valid value say so, and their bodies
    /// require a valid value (Ada; the call sites are unchanged).
    abstract member validatorPostconditions : bool
    default _.validatorPostconditions = false
    /// Cycle 15t-b2: --acn-v2 specialised encoders whose body cannot fail get a contract (stream room, the patched refs
    /// unset, success), proved PatchDets, encoder bodies cannot fail only without assumption (EncodeOutcome.assumed), the
    /// fallback PatchDet of an unset ref cannot fail, and an epilogue that writes nothing is no part (Ada; the other
    /// languages keep master's code: their joins after a call follow the callee's outcome, C included).
    abstract member specialisedEncoderContracts : bool
    default _.specialisedEncoderContracts = false
    abstract member encodeCallValidates : bool
    default _.encodeCallValidates = true

    /// Where the encoders keep the _is_initialized flag of an ACN determinant (coverage step 12c, DeterminantFlagModel).
    abstract member acnDeterminantFlagModel : DeterminantFlagModel
    default _.acnDeterminantFlagModel = FlagEveryDeterminant

    /// Whether the typedefs enforce the range constraints of their type (see TypedefConstraintModel). With
    /// TypedefsEnforceRanges IsConstraintValid replaces such a check by a pragma Assert (coverage step 11b).
    abstract member typedefConstraintModel : TypedefConstraintModel
    default _.typedefConstraintModel = TypedefsAreBaseTypes

    /// True when the selector of a CHOICE value can only name one of its alternatives (Ada: the discriminant is an
    /// enumeration of the alternatives, no `when others`), so a CHOICE without constraints of its own whose every
    /// alternative cannot be invalid has a validator that cannot fail (coverage step 14i). C keeps the check: its
    /// `kind` can hold NONE or any other integer.
    abstract member choiceSelectorHoldsOnlyAlternatives : bool
    default _.choiceSelectorHoldsOnlyAlternatives = false

    /// True when an OPTIONAL child whose encoder produces no statements must still be
    /// emitted through sequence_optional_child (Rust: the presence flag is assigned there).
    abstract member emitOptionalChildWithEmptyBody : bool
    default _.emitOptionalChildWithEmptyBody = false

    /// True when a fixed-size subtype of a variable-size BIT STRING has a constructor of its own
    /// without the length (Python: class TByteFlags(TBitFlags) with __init__(self, arr) for
    /// ByteFlags ::= BitFlags (SIZE(8))), so its values use the subtype's own size layout.
    /// Otherwise they follow the typedef shared with the base type (typedefIsFixedSize).
    abstract member bitStringSubtypeHasOwnConstructor : bool
    default _.bitStringSubtypeHasOwnConstructor = false

    default this.getParamType (t:Asn1AcnAst.Asn1Type) (c:Codec) : CodegenScope =
        this.getParamTypeSuffix t "" c
    
    default this.getParamTypeSuffixForEquals (t:Asn1AcnAst.Asn1Type) (s: string) (c:Codec) =
        this.getParamTypeSuffix t s c
    
    default this.getParamTypeAtc (t:Asn1AcnAst.Asn1Type) (c:Codec) : CodegenScope =
        this.getParamType t c
    default this.requiresHandlingOfEmptySequences = false
    default this.requiresHandlingOfZeroArrays = false
    default this.sanitizeModuleName (name: string) = name
    default this.RtlFuncNames = []
    default this.getQualifiedTypeName (tdr: TypeDefinitionOrReference) (_modName: string) : string =
        this.getLongTypedefName tdr
    default this.getLongTypedefNameBasedOnModule (fe:FE_TypeDefinition) (currentModule: string) = fe.typeName
    default this.getLongTypedefNameFromReferenceToTypeAndCodegenScope (rf: ReferenceToType) (typeDefinition: TypeDefinitionOrReference) (p: CodegenScope) = Some rf.AsString
    default this.longTypedefName2 (td: TypeDefinitionOrReference) (hasModules: bool) (moduleName: string) : string =
        match td with
        | TypeDefinition  td ->
            td.typedefName
        | ReferenceToExistingDefinition ref ->
            match ref.programUnit with
            | Some pu ->
                match hasModules with
                | true   ->
                    match pu with
                    | "" -> ref.typedefName
                    | _ -> pu + "." + ref.typedefName
                | false     -> ref.typedefName
            | None    -> ref.typedefName
    default this.getAlwaysPresentRtlFuncNames args = []
    default this.detectFunctionCalls (sourceCode: string) (functionName: string) = []
    default this.removeFunctionFromHeader (sourceCode: string) (functionName: string) : string =
        sourceCode
    default this.removeFunctionFromBody (sourceCode: string) (functionName: string) : string =
        sourceCode
    default _.getDeferredDetFunctions _ = None
    default _.computeDeferredFallbackValue _ _ = "0"
    default _.acnDetValueLiteral _ n = n.ToString()
    default _.acnDetNegativeLiteral = DetNegativeAsNumber
    default _.boardMaxUnsigned _ = None
    default _.mappingFunctionsNeedModule = false
    default _.acnMappedIntDecode = MappedInPlace
    default _.acnMappedIntEncode = MappedEncodeUnchecked
    default _.wrapDeferredSpecBody body = body
    default _.acnDeferredTempVarName baseName = baseName
    default this.real_annotations = []

    default this.extractEnumClassName (prefix: string) (varName: string) (internalName: string): string = ""
        
    default this.constructFuncName (baseTypeDefinitionName: string) (codecName: string) (methodSuffix: string): string =
        baseTypeDefinitionName + codecName + methodSuffix

    default this.constructReferenceFuncName (baseTypeDefinitionName: string) (codecName: string) (methodSuffix: string): string =
        this.constructFuncName baseTypeDefinitionName codecName methodSuffix

    default this.getFuncNameGeneric (typeDefinition: TypeDefinitionOrReference) (nameSuffix: string): string option  =
        match typeDefinition with
        | ReferenceToExistingDefinition  refEx  -> None
        | TypeDefinition   td                   -> Some (td.typedefName + nameSuffix)

    default this.getFuncNameGeneric2 (typeDefinition: TypeDefinitionOrReference): string option=
        match typeDefinition with
        | ReferenceToExistingDefinition  refEx  -> None
        | TypeDefinition   td                   -> Some td.typedefName

    default this.codecSuffix (codec: CommonTypes.Codec): string =
        match codec with
        | CommonTypes.Encode -> "_Encode"
        | CommonTypes.Decode -> "_Decode"

    default this.allowUnresolvedAcnDependency = false

    default this.getUPerFuncName (r: Asn1AcnAst.AstRoot) (codec: CommonTypes.Codec) (t: Asn1AcnAst.Asn1Type) (td: FE_TypeDefinition): string option =
        match t.id.tasInfo with
        | None -> None
        | Some _ -> Some (td.typeName + this.codecSuffix codec)

    default this.getXerFuncName (codec: CommonTypes.Codec) (typeDefinition: TypeDefinitionOrReference): string option =
        this.getFuncNameGeneric typeDefinition ("_XER" + this.codecSuffix codec)

    default this.getACNFuncName (r: Asn1AcnAst.AstRoot) (codec: CommonTypes.Codec) (t: Asn1AcnAst.Asn1Type) (td: FE_TypeDefinition): string option =
        match t.acnParameters with
        | []    ->
            match t.id.tasInfo with
            | None -> None
            | Some _ -> Some (td.typeName + "_ACN"  + this.codecSuffix codec)
        | _     -> None
     
    default this.adjustTypedefWithFullPath (typeName: string) (moduleName: string) = typeName

    default this.getSeqChildDependingOnChoiceParent (parents: (CodegenScope * Asn1AcnAst.Asn1Type) list) (p: AccessPath) (childName: string) (childTypeIsString: bool) (childIsOptional: bool) =
        this.getSeqChild p childName childTypeIsString childIsOptional
    default this.adaptAcnFuncBody _ _ f _ _ _ = f
    default this.adaptFuncBodyChoice _ _ _ _ f _ _ = f
    default this.assembleAllProcs _ _ _ arrsLegacyAllProcs = arrsLegacyAllProcs
    default this.choiceChildDecodePath _ _ = None
    default this.generateSequenceAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateIntegerAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateBooleanAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateOctetStringAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateBitStringAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateSequenceOfLikeAuxiliaries _ _ _ _ _ = [], None
    default this.generateOptionalAuxiliaries _ _ soc _ =
        // By default, languages do not have wrapped optional and have an `exist` field: they "attach" the child field themselves
        [], soc.childBody {soc.p with accessPath = soc.p.accessPath.dropLast} soc.existVar
    default this.generateChoiceAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateNullTypeAuxiliaries _ _ _ _ _ _ _ = []
    default this.generateEnumAuxiliaries _ _ _ _ _ _ _ = []

    default this.generatePrecond _ _ _ _ = []
    default this.generatePostcond _ _ _ _ _ = []
    default this.generateSequenceChildProof _ _ stmts _ _ = stmts |> List.choose id
    default this.generateSequenceProof _ _ _ _ _ _ _ = []
    default this.generateChoiceProof _ _ _ _ stmt _ _ = stmt
    default this.generateSequenceOfLikeProof _ _ _ _ _ = None
    default this.generateIntFullyConstraintRangeAssert _ _ _ = None

    default this.generateOctetStringInvariants _ _ = []
    default this.generateBitStringInvariants _ _ = []
    default this.generateSequenceInvariants  _ = []
    default this.generateSequenceOfInvariants _ _ = []

    default this.generateSequenceSizeDefinitions _ _ _ _ _ = []
    default this.generateChoiceSizeDefinitions _ _ _ _ _ _ = []
    default this.generateSequenceOfSizeDefinitions _ _ _ _ _ _ _ _ = [], []
    default this.generateSequenceSubtypeDefinitions _ _ _ = []
    default this.joinSelection sel = List.fold (fun str accessor -> $"{str}{this.getAccess2 accessor}") sel.rootId sel.steps
    
    default this.joinSelectionEnum sel = List.fold (fun str accessor -> $"{str}{this.getAccess3 accessor}") sel.rootId sel.steps

    default this.getAccess3(acc: AccessStep) = ""
    
    //most programming languages are case sensitive
    default _.isCaseSensitive = true
    default _.isFilenameCaseSensitive = false
    default _.getBoardNames _ = []
    default _.getBoardDirs  _ = []
    default _.getTypeBasedSuffix _ _ = ""
       
    default _.asSelectionIdentifier sel: string = 
        List.fold (fun str accessor ->
            let acc =
                match accessor with
                | ValueAccess (id, _, _) -> ToC id
                | PointerAccess (id, _, _) -> ToC id
                | ArrayAccess (id, _) -> "arr"
            $"{str}_{acc}") sel.rootId sel.steps
    

type LanguageMacros = {
    lg      : ILangGeneric;
    init    : IInit;
    equal   : IEqual;
    typeDef : ITypeDefinition;
    isvalid : IIsValid
    vars    : IVariables
    uper    : IUper
    acn     : IAcn
    atc     : ITestCases
    xer     : IXer
    src     : ISrcBody
    encodings: Asn1Encoding list
}

type AccessPath with
    member this.joined (lg: ILangGeneric): string =
        lg.joinSelection this
        
    member this.joinedEnum (lg: ILangGeneric): string =
        lg.getEnumSelectionJoin this
        
    member this.joinedUnchecked (lg: ILangGeneric) (kind: UncheckedAccessKind): string =
        lg.joinSelectionUnchecked this kind
    member this.asIdentifier (lg: ILangGeneric): string =
        lg.asSelectionIdentifier this


/// Issue 369: whether the encoding RTL unit `unitName` (C asn1crt_encoding, Ada adaasn1rtl.encoding) is part of the
/// generated output. With any encoding flag it always is; without one only when the generated module bodies
/// (`generatedContent`) call it, decided by the same getRtlFiles that puts the include / with into the calling bodies.
/// One predicate for the written RTL files (GenerateRTL.exportRTL) and the C Visual Studio project.
let encodingRtlUnitNeeded (lg:ILangGeneric) (encodings:Asn1Encoding list) (generatedContent:string) (unitName:string) =
    match encodings with
    | []    -> lg.getRtlFiles encodings [generatedContent] |> List.contains unitName
    | _     -> true

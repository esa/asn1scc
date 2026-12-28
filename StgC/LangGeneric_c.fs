module LangGeneric_c
open CommonTypes
open System.Numerics
open DAst
open FsUtils
open Language
open System.IO
open System
open System.Text.RegularExpressions

let getAccess_c (sel: AccessPath) =
    match sel.selectionType with
    | ByPointer -> "->"
    | _ -> "."

let getAccess2_c (acc: AccessStep) =
    match acc with
    | ValueAccess (sel, _, _) -> $".{sel}"
    | PointerAccess (sel, _, _) -> $"->{sel}"
    | ArrayAccess (ix, _) -> $"[{ix}]"

#if false
let createBitStringFunction_funcBody_c handleFragmentation (codec:CommonTypes.Codec) (id : ReferenceToType) (typeDefinition:TypeDefinitionOrReference) isFixedSize  uperMaxSizeInBits minSize maxSize (errCode:ErrorCode) (p:CallerScope) =
    let ii = id.SequenceOfLevel + 1;
    let i = sprintf "i%d" (id.SequenceOfLevel + 1)
    let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (maxSize - minSize))

    let funcBodyContent, localVariables =
        let nStringLength =
            match isFixedSize,  codec with
            | true , _    -> []
            | false, Encode -> []
            | false, Decode -> [Asn1SIntLocalVariable ("nCount", None)]

        match minSize with
        | _ when maxSize < 65536I && isFixedSize   -> uper_c.bitString_FixSize p.arg.p (getAccess_c p.arg) (minSize) errCode.errCodeName codec , nStringLength
        | _ when maxSize < 65536I && (not isFixedSize)  -> uper_c.bitString_VarSize p.arg.p (getAccess_c p.arg) (minSize) (maxSize) errCode.errCodeName nSizeInBits codec, nStringLength
        | _                                                ->
            handleFragmentation p codec errCode ii (uperMaxSizeInBits) minSize maxSize "" 1I true false
    {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false}
#endif

type LangBasic_c() =
    inherit ILangBasic()
        override this.cmp (s1:string) (s2:string) = s1 = s2
        override this.isCaseSensitive = true
        override this.keywords = c_keywords
        override this.isKeyword (token) = c_keywords.Contains token
        override this.OnTypeNameConflictTryAppendModName = true
        override this.declare_IntegerNoRTL = "", "asn1SccSint", "INTEGER"
        override this.declare_PosIntegerNoRTL = "", "asn1SccUint" , "INTEGER"
        override this.getRealRtlTypeName   = "", "asn1Real", "REAL"
        override this.getObjectIdentifierRtlTypeName  relativeId =
            let asn1Name = if relativeId then "RELATIVE-OID" else "OBJECT IDENTIFIER"
            "", "Asn1ObjectIdentifier", asn1Name
        override this.getTimeRtlTypeName  timeClass =
            let asn1Name = "TIME"
            match timeClass with
            | Asn1LocalTime                    _ -> "", "Asn1LocalTime", asn1Name
            | Asn1UtcTime                      _ -> "", "Asn1UtcTime", asn1Name
            | Asn1LocalTimeWithTimeZone        _ -> "", "Asn1TimeWithTimeZone", asn1Name
            | Asn1Date                           -> "", "Asn1Date", asn1Name
            | Asn1Date_LocalTime               _ -> "", "Asn1DateLocalTime", asn1Name
            | Asn1Date_UtcTime                 _ -> "", "Asn1DateUtcTime", asn1Name
            | Asn1Date_LocalTimeWithTimeZone   _ -> "", "Asn1DateTimeWithTimeZone", asn1Name
        override this.getNullRtlTypeName  = "", "NullType", "NULL"
        override this.getBoolRtlTypeName = "","flag","BOOLEAN"

/// The C encoding RTL unit (asn1crt_encoding.c / .h).
let encodingRtlUnit_c = "asn1crt_encoding"

/// Functions of the C encoding RTL (asn1crt_encoding.h) that generated module code calls also without any encoding
/// flag: the validators of a value-set OCTET / BIT STRING (StgC/isvalid_c.stg octet_/bit_var/fix_string_equal).
/// Without a flag the module header does not include asn1crt_encoding.h and the unit is not written, so getRtlFiles
/// (include in the calling body) and GenerateRTL.exportRTL (write the unit) look for these calls (Issue 369).
/// A name list: a new non-codec template calling another asn1crt_encoding function must add it here. The Ada side
/// (LangGeneric_a.getRtlFiles) matches the prefix "adaasn1rtl.encoding." instead and needs no list.
let encodingRtlFuncsCalledWithoutEncoding_c = ["OctetString_equal"; "BitString_equal"]

/// GitHub 447: what the C runtime (asn1crt/) has only for REAL stands between two marker lines, which no generated
/// file has. -noReal takes the regions out, and <math.h> / <float.h> out of every generated file.
let private realRegion  = Regex(@"^/\*ASN1SCC_REAL_BEGIN\*/\r?\n.*?^/\*ASN1SCC_REAL_END\*/\r?\n", RegexOptions.Multiline ||| RegexOptions.Singleline)
let private realMarker  = Regex(@"^/\*ASN1SCC_REAL_(BEGIN|END)\*/\r?\n", RegexOptions.Multiline)
let private realInclude = Regex(@"^#include <(math|float)\.h>\r?\n", RegexOptions.Multiline)

let applyNoReal_c (args:CommandLineSettings) (sourceCode:string) =
    match args.noReal with
    | true  -> realInclude.Replace(sourceCode, "")
    | false -> sourceCode

/// The text of a file of asn1crt/ as it is generated, before the unused functions are removed
let runtimeSource_c (args:CommandLineSettings) (sourceCode:string) =
    match args.noReal with
    | true  -> realRegion.Replace(sourceCode, "") |> applyNoReal_c args
    | false -> realMarker.Replace(sourceCode, "")


type LangGeneric_c() =
    inherit ILangGeneric()
        override _.ArrayStartIndex = 0

        override _.intValueToString (i:BigInteger) (intClass:Asn1AcnAst.IntegerClass) =
            match intClass with
            | Asn1AcnAst.ASN1SCC_Int8     _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int16    _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int32    _ ->
                // Note: In C, there is no such thing as "negative literal",
                // but instead, it's a positive number that is negated, as such
                // we need to be careful and use INT_MIN instead to avoid overflow.
                if i = BigInteger Int32.MinValue then "INT_MIN" else sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int64    _ ->
                if i = BigInteger Int64.MinValue then "LLONG_MIN" else sprintf "%sLL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int      _ ->
                if i = BigInteger Int64.MinValue then "LLONG_MIN" else sprintf "%sLL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt8    _ ->  sprintf "%sUL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt16   _ ->  sprintf "%sUL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt32   _ ->  sprintf "%sUL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt64   _ ->  sprintf "%sUL" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt     _ ->  sprintf "%sUL" (i.ToString())

        override _.asn1SccIntValueToString (i: BigInteger) _ = i.ToString()
        override _.doubleValueToString (v:double) =
            match v with
            | System.Double.PositiveInfinity  -> "INFINITY"
            | System.Double.NegativeInfinity  -> "-INFINITY"
            | _                               -> v.ToString(FsUtils.doubleParseString, System.Globalization.NumberFormatInfo.InvariantInfo)

        override _.initializeString (asciiCode:BigInteger option) stringSize = 
            match asciiCode with
            | Some ac -> sprintf "{%s}" (String.replicate stringSize (sprintf "0x%X, " (int ac)) + "0x0")
            | None ->   "\"\""

        // Standard C has no range designator (`[0 ... n-1] = x` is a GNU extension, GitHub issue 449): every element is
        // written, of the number 0 only the first one (the rest of the array is zero, C11 6.7.9 21)
        override _.arrayInitElements (sElement:string) (nElements:BigInteger) =
            match sElement.TrimEnd('U', 'L') with
            | "0"   -> sElement
            | _     -> Seq.replicate (int nElements) sElement |> String.concat ", "
        override _.printsInitConstants args = args.generateConstInitGlobals

        override _.escapeStringLiteral (s:string) =
            s |> Seq.map(fun c ->
                match c with
                | '\\' -> "\\\\"
                | '"'  -> "\\\""
                | c when Char.IsControl c -> sprintf "\\%03o" (int c)
                | c    -> string c) |> String.concat ""
        override _.charLiteral (c:char) =
            match c with
            | '\\' -> "'\\\\'"
            | '\'' -> "'\\''"
            | c when Char.IsControl c -> sprintf "'\\%03o'" (int c)
            | c    -> sprintf "'%c'" c

        override _.quoteStringLiteral (s:string) = s.IDQ

        override _.supportsInitExpressions = false
        override _.requiresHandlingOfEmptySequences = true
        override _.requiresHandlingOfZeroArrays = true


        override this.getPointer (sel: AccessPath) =
            let str = sel.joined this
            match sel.selectionType with
            | ByValue -> $"(&({str}))"
            | _ -> str

        override this.getValue (sel: AccessPath) =
            let str = sel.joined this
            match sel.selectionType with
            | ByPointer -> $"(*({str}))"
            | _ -> str

        override this.getValueUnchecked (sel: AccessPath) _ = this.getValue sel
        override this.getPointerUnchecked (sel: AccessPath) _ = this.getPointer sel
        override this.joinSelectionUnchecked (sel: AccessPath) _ = sel.joined this
        override this.getAccess  (sel: AccessPath) = getAccess_c sel

        override this.getAccess2 (acc: AccessStep) = getAccess2_c acc
        override this.getPtrPrefix _ = ""

        override this.getPtrSuffix (sel: AccessPath) =
            match sel.selectionType with
            | ByPointer -> "*"
            | _ -> ""

        override this.getStar (sel: AccessPath) =
            match sel.selectionType with
            | ByPointer -> "*"
            | _ -> ""

        override this.setNamedItemBackendName0 (nm:Asn1Ast.NamedItem) (newValue:string) : Asn1Ast.NamedItem =
            {nm with c_name = newValue}
        override this.getNamedItemBackendName0 (nm:Asn1Ast.NamedItem)  = nm.c_name

        override this.getArrayItem (sel: AccessPath) (idx:string) (childTypeIsString: bool) =
            (sel.appendSelection "arr" ArrayElem false).append (ArrayAccess (idx, if childTypeIsString then ArrayElem else ByValue))

        override this.getNamedItemBackendName (defOrRef:TypeDefinitionOrReference option) (_:string option) (nm:Asn1AcnAst.NamedItem) =
            ToC nm.c_name
        override this.getNamedItemBackendName2 (_:string) (_:string) (nm:Asn1AcnAst.NamedItem) =
            ToC nm.c_name
        override this.decodeEmptySeq _ = None
        override this.decode_nullType _ = None

        override this.Length exp sAcc =
            isvalid_c.ArrayLen exp sAcc

        override this.typeDef (ptd:Map<ProgrammingLanguage, FE_PrimitiveTypeDefinition>) = ptd.[C]
        override this.definitionOrRef (d:Map<ProgrammingLanguage, TypeDefinitionOrReference>) = d.[C]
        override this.getTypeDefinition (td:Map<ProgrammingLanguage, FE_TypeDefinition>) = td.[C]
        override this.getEnumTypeDefinition (td:Map<ProgrammingLanguage, FE_EnumeratedTypeDefinition>) = td.[C]
        override this.getStrTypeDefinition (td:Map<ProgrammingLanguage, FE_StringTypeDefinition>) = td.[C]
        override this.getChoiceTypeDefinition (td:Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>) = td.[C]
        override this.getSequenceTypeDefinition (td:Map<ProgrammingLanguage, FE_SequenceTypeDefinition>) = td.[C]
        override this.getSizeableTypeDefinition (td:Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) = td.[C]

        override _.getChildInfoName (ch:Asn1Ast.ChildInfo)  = ch.c_name
        override _.setChildInfoName (ch:Asn1Ast.ChildInfo) (newValue:string) = {ch with c_name = newValue}
        override this.getAsn1ChildBackendName (ch:Asn1Child) = ch._c_name
        override this.getAsn1ChChildBackendName (ch:ChChildInfo) = ch._c_name
        override this.getAsn1ChildBackendName0 (ch:Asn1AcnAst.Asn1Child) = ch._c_name
        override this.getAsn1ChChildBackendName0 (ch:Asn1AcnAst.ChChildInfo) = ch._c_name
        override _.getChoiceChildPresentWhenName (ch:Asn1AcnAst.Choice ) (c:Asn1AcnAst.ChChildInfo) (_currentModule:string) : string =
            (ToC c.present_when_name) + "_PRESENT"

        override this.getRtlFiles  (encodings:Asn1Encoding list) (arrsTypeAssignments :string list) =
            let encRtl = match encodings |> Seq.exists(fun e -> e = UPER || e = ACN ) with true -> [encodingRtlUnit_c] | false -> []
            let uperRtl = match encodings |> Seq.exists(fun e -> e = UPER || e = ACN) with true -> ["asn1crt_encoding_uper"] | false -> []
            let acnRtl = match encodings |> Seq.exists(fun e -> e = ACN) with true -> ["asn1crt_encoding_acn"] | false -> []
            let xerRtl = match encodings |> Seq.exists(fun e -> e = XER) with true -> ["asn1crt_encoding_xer"] | false -> []
            // Issue 369: without an encoding flag the module header does not include asn1crt_encoding.h, yet a value-set
            // OCTET / BIT STRING validator calls it: the include follows what the body calls. With any flag the list
            // above is kept as it was (the header includes asn1crt_encoding.h then).
            let validatorRtl =
                match encodings with
                | [] ->
                    let callsEncodingRtl (body:string) =
                        encodingRtlFuncsCalledWithoutEncoding_c |> List.exists (fun fn -> body.Contains (fn + "("))
                    match arrsTypeAssignments |> List.exists callsEncodingRtl with
                    | true  -> [encodingRtlUnit_c]
                    | false -> []
                | _ -> []
            encRtl@uperRtl@acnRtl@xerRtl@validatorRtl



        override this.getEmptySequenceInitExpression _ = "{}"
        override this.callFuncWithNoArgs () = "()"
        override this.rtlModuleName  = ""
        override this.AssignOperator = "="
        override this.TrueLiteral = "TRUE"
        override this.FalseLiteral = "FALSE"
        override this.emptyStatement = ""
        override this.bitStreamName = "BitStream"
        override this.unaryNotOperator    = "!"
        override this.modOp               = "%"
        override this.eqOp                = "=="
        override this.neqOp               = "!="
        // Issue 402: every field whose type is not asn1SccSint is cast to it: the unsigned ones, and the -slim signed
        // ones (int8_t .. int32_t would be added in int, 32 bits; Fable i402 code review F2)
        override _.acnExpressionIntOperand intClass sOperand =
            match intClass with
            | Asn1AcnAst.ASN1SCC_Int _                                                              -> sOperand
            | Asn1AcnAst.ASN1SCC_Int8 _ | Asn1AcnAst.ASN1SCC_Int16 _ | Asn1AcnAst.ASN1SCC_Int32 _
            | Asn1AcnAst.ASN1SCC_Int64 _ | Asn1AcnAst.ASN1SCC_UInt8 _ | Asn1AcnAst.ASN1SCC_UInt16 _
            | Asn1AcnAst.ASN1SCC_UInt32 _ | Asn1AcnAst.ASN1SCC_UInt64 _ | Asn1AcnAst.ASN1SCC_UInt _ -> sprintf "((asn1SccSint)%s)" sOperand
        // cycle pw2 (Issue 424): every field whose type is not asn1SccUint is cast to it
        override _.acnExpressionUIntOperand intClass sOperand =
            match intClass with
            | Asn1AcnAst.ASN1SCC_UInt _                                                             -> sOperand
            | Asn1AcnAst.ASN1SCC_Int8 _ | Asn1AcnAst.ASN1SCC_Int16 _ | Asn1AcnAst.ASN1SCC_Int32 _
            | Asn1AcnAst.ASN1SCC_Int64 _ | Asn1AcnAst.ASN1SCC_UInt8 _ | Asn1AcnAst.ASN1SCC_UInt16 _
            | Asn1AcnAst.ASN1SCC_UInt32 _ | Asn1AcnAst.ASN1SCC_UInt64 _ | Asn1AcnAst.ASN1SCC_Int _  -> sprintf "((asn1SccUint)%s)" sOperand
        // Issue 473 (cycle fe1): with -slim a 32-bit REAL field is a C float: `q < s` with an INTEGER s would convert s to float (24
        // bits), and `q + q2` would be a float sum; without -slim (and in Ada) both are asn1Real. -slim must not change the wire
        override _.acnExpressionRealOperand realClass sOperand =
            match realClass with
            | Asn1AcnAst.ASN1SCC_REAL | Asn1AcnAst.ASN1SCC_FP64     -> sOperand
            | Asn1AcnAst.ASN1SCC_FP32                               -> sprintf "((asn1Real)%s)" sOperand
        override this.andOp               = "&&"
        override this.orOp                = "||"
        override this.initMethod           = InitMethod.Procedure
        override _.decodingKind = InPlace
        override _.usesWrappedOptional = false
        override _.amberDecodePrefix = "&"
        override this.castExpression (sExp:string) (sCastType:string) = sprintf "(%s)(%s)" sCastType sExp
        override this.createSingleLineComment (sText:string) = sprintf "/*%s*/" sText

        override _.SpecNameSuffix = ""
        override _.SpecExtension = "h"
        override _.BodyExtension = "c"
        override _.Keywords  = CommonTypes.c_keywords


        override _.getValueAssignmentName (vas: ValueAssignment) = vas.c_name

        override this.hasModules = false
        // mapping functions take the RTL integer type (q/issues.md Issue 436): under -slim a field narrower than it is
        // decoded through a temporary of that type
        override _.acnMappedIntDecode = MappedViaTemporaryUnderSlim
        override _.acnMappedIntEncode = MappedEncodeChecked
        override this.allowsSrcFilesWithNoFunctions = true
        override this.requiresValueAssignmentsInSrcFile = true
        override this.supportsStaticVerification = false
        override this.isObjectOriented = false
        override this.nullTerminatorByte = Some 0uy

        override this.getSeqChildIsPresent (sel: AccessPath) (childName:string) =
            sprintf "%s%sexist.%s" (sel.joined this) (this.getAccess sel) childName

        override this.getSeqChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) (childIsOptional: bool) =
            sel.appendSelection childName (if childTypeIsString then ArrayElem else ByValue) childIsOptional

        override this.getChChild (sel: AccessPath) (childName:string) (childTypeIsString: bool): AccessPath =
            (sel.appendSelection "u" ByValue false).appendSelection childName (if childTypeIsString then ArrayElem else ByValue) false

        override this.choiceIDForNone (typeIdsSet:Map<string,int>) (id:ReferenceToType) =
            let prefix = ToC ((id.AcnAbsPath.Tail |> Seq.StrJoin("_")).Replace("#","elm"))
            match typeIdsSet.TryFind prefix with
            | None  -> prefix + "_NONE"
            | Some a when a = 1 -> prefix + "_NONE"
            | Some a            -> ToC ((id.AcnAbsPath |> Seq.StrJoin("_")).Replace("#","elm")) + "_NONE"

        override this.presentWhenName (defOrRef:TypeDefinitionOrReference option) (ch:ChChildInfo) : string =
            (ToC ch._present_when_name_private) + "_PRESENT"
        override this.presentWhenName0 (defOrRef:TypeDefinitionOrReference option) (ch:Asn1AcnAst.ChChildInfo) : string =
            (ToC ch.present_when_name) + "_PRESENT"
        override this.getParamTypeSuffix (t:Asn1AcnAst.Asn1Type) (suf:string) (c:Codec) : CodegenScope =
            let rec getRecvType (kind: Asn1AcnAst.Asn1TypeKind) =
                match kind with
                | Asn1AcnAst.NumericString _ | Asn1AcnAst.IA5String _ -> ArrayElem
                | Asn1AcnAst.ReferenceType r -> getRecvType r.resolvedType.Kind
                | _ -> ByPointer
            let recvId = "pVal" + suf
            {CodegenScope.modName = t.id.ModName; accessPath = AccessPath.emptyPath recvId (getRecvType t.Kind) }

        override this.getParamValue  (t:Asn1AcnAst.Asn1Type) (sel: AccessPath)  (c:Codec) =
            match t.Kind with
            | Asn1AcnAst.IA5String    _  -> this.getValue sel //FIXARRAY "val"
            | Asn1AcnAst.NumericString _ -> this.getValue sel// FIXARRAY "val"
            | Asn1AcnAst.ReferenceType r -> this.getParamValue r.resolvedType sel  c
            | _                          -> this.getPointer sel

        override this.getLocalVariableDeclaration (lv:LocalVariable) : string  =
            match lv with
            | SequenceOfIndex (i,None)                  -> sprintf "int i%d;" i
            | SequenceOfIndex (i,Some iv)               -> sprintf "int i%d=%s;" i iv
            | IntegerLocalVariable (name,None)          -> sprintf "int %s;" name
            | IntegerLocalVariable (name,Some iv)       -> sprintf "int %s=%s;" name iv
            | Asn1SIntLocalVariable (name,None)         -> sprintf "asn1SccSint %s;" name
            | Asn1SIntLocalVariable (name,Some iv)      -> sprintf "asn1SccSint %s=%s;" name iv
            | Asn1UIntLocalVariable (name,None)         -> sprintf "asn1SccUint %s;" name
            | Asn1UIntLocalVariable (name,Some iv)      -> sprintf "asn1SccUint %s=%s;" name iv
            | FlagLocalVariable (name,None)             -> sprintf "flag %s;" name
            | FlagLocalVariable (name,Some iv)          -> sprintf "flag %s=%s;" name iv
            | BooleanLocalVariable (name,None)          -> sprintf "flag %s;" name
            | BooleanLocalVariable (name,Some iv)       -> sprintf "flag %s=%s;" name iv
            | AcnInsertedChild(name, vartype, initVal)  -> sprintf "%s %s;" vartype name
            | GenericLocalVariable lv                   ->
                sprintf "%s%s %s%s%s;"
                    (if lv.isStatic then "static " else "")
                    lv.varType
                    lv.name
                    (lv.arrSize |> Option.map (fun size -> "[" + size + "]") |> Option.defaultValue "")
                    (lv.initExp |> Option.map (fun value -> " = " + value) |> Option.defaultValue "")


        override this.getLongTypedefName (tdr:TypeDefinitionOrReference) : string =
            match tdr with
            | TypeDefinition  td -> td.typedefName
            | ReferenceToExistingDefinition ref -> ref.typedefName

        //override this.getEnmLongTypedefName (td:FE_EnumeratedTypeDefinition) _ = td;

        override this.toHex n = sprintf "0x%x" n

        override this.bitStringValueToByteArray (v : BitStringValue) = FsUtils.bitStringValueToByteArray (StringLoc.ByValue v)

        override this.uper =
            {
                Uper_parts.createLv = (fun name -> Asn1SIntLocalVariable(name,None))
                requires_sBlockIndex  = true
                requires_sBLJ = false
                requires_charIndex = false
                requires_IA5String_i = true
                count_var            = Asn1SIntLocalVariable ("nCount", None)
                requires_presenceBit = true
                catd                 = false
                //createBitStringFunction = createBitStringFunction_funcBody_c
                seqof_lv = (fun id minSize maxSize -> [SequenceOfIndex (id.SequenceOfLevel + 1, None)])
                exprMethodCall        = fun _ _ -> ""
            }
        override this.acn =
            {
                Acn_parts.null_valIsUnReferenced = true
                checkBitPatternPresentResult = true
                getAcnContainingByLocVars = fun _ -> []
                getAcnDepSizeDeterminantLocVars =
                    fun  sReqBytesForUperEncoding ->
                        [
                            GenericLocalVariable {GenericLocalVariable.name = "arr"; varType = "byte"; arrSize = Some sReqBytesForUperEncoding; isStatic = true; initExp = None}
                            GenericLocalVariable {GenericLocalVariable.name = "bitStrm"; varType = "BitStream"; arrSize = None; isStatic = false; initExp = None}
                        ]
                choice_handle_always_absent_child = false
                createLocalVariableEnum =
                    (fun rtlIntType -> GenericLocalVariable {GenericLocalVariable.name = "intVal"; varType= rtlIntType; arrSize= None; isStatic = false; initExp=None })
                choice_requires_tmp_decoding = false
            }
        override this.init =
            {
                Initialize_parts.zeroIA5String_localVars    = fun _ -> []
                zeroOctetString_localVars                   = fun _ -> []
                zeroBitString_localVars                     = fun _ -> []
                choiceComponentTempInit                     = false
                initMethSuffix                              = fun _ -> ""
            }
        override this.atc =
            {
                Atc_parts.uperPrefix = ""
                acnPrefix            = "ACN_"
                xerPrefix            = "XER_"
                berPrefix            = "BER_"
            }

        override this.CreateMakeFile (r:AstRoot)  (di:DirInfo) =
            let files = r.Files |> Seq.map(fun x -> (Path.GetFileNameWithoutExtension x.FileName).ToLower() )
            let content = aux_c.PrintMakeFile files (r.args.integerSizeInBytes = 4I) (r.args.floatingPointSizeInBytes = 4I) r.args.streamingModeSupport
            let outFileName = Path.Combine(di.srcDir, "Makefile")
            File.WriteAllText(outFileName, content.Replace("\r",""))

        override this.CreateAuxFiles (r:AstRoot)  (di:DirInfo) (arrsSrcTstFiles : string list, arrsHdrTstFiles:string list) (generatedContent:string) =
            let CreateCMainFile (r:AstRoot)  outDir  =
                //Main file for test cass
                let printMain =    test_cases_c.PrintMain //match l with C -> test_cases_c.PrintMain | Ada -> test_cases_c.PrintMain
                let content = printMain "testsuite" (r.programUnits |> List.map (fun pu -> pu.name))
                let outFileName = Path.Combine(outDir, "mainprogram.c")
                File.WriteAllText(outFileName, content.Replace("\r",""))


            let generateVisualStudioProject (r:DAst.AstRoot) outDir (arrsSrcTstFilesX, arrsHdrTstFilesX) =
                let extrSrcFiles, extrHdrFiles =
                    r.args.encodings |>
                    List.collect(fun e ->
                        match e with
                        | Asn1Encoding.UPER -> ["asn1crt_encoding";"asn1crt_encoding_uper"]
                        | Asn1Encoding.ACN  -> ["asn1crt_encoding";"asn1crt_encoding_uper"; "asn1crt_encoding_acn"]
                        | Asn1Encoding.BER  -> ["asn1crt_encoding";"asn1crt_encoding_ber"]
                        | Asn1Encoding.XER  -> ["asn1crt_encoding";"asn1crt_encoding_xer"]
                    ) |>
                    // Issue 369: without an encoding flag the encoding unit is part of the project when a module body
                    // calls it (the same predicate that writes it); with a flag it is already in the list above
                    (fun flagUnits ->
                        match Language.encodingRtlUnitNeeded (this :> ILangGeneric) r.args.encodings generatedContent encodingRtlUnit_c with
                        | true  -> flagUnits@[encodingRtlUnit_c]
                        | false -> flagUnits) |>
                    List.distinct |>
                    List.map(fun a -> a + ".c", a + ".h") |>
                    List.unzip

                let arrsSrcTstFiles = (r.programUnits |> List.map (fun z -> z.testcase_bodyFileName))
                let arrsHdrTstFiles = (r.programUnits |> List.map (fun z -> z.testcase_specFileName))
                let vcprjContent = xml_outputs.emitVisualStudioProject
                                    ((r.programUnits |> List.map (fun z -> z.bodyFileName))@extrSrcFiles)
                                    ((r.programUnits |> List.map (fun z -> z.specFileName))@extrHdrFiles)
                                    (arrsSrcTstFiles@arrsSrcTstFilesX)
                                    (arrsHdrTstFiles@arrsHdrTstFilesX)
                let vcprjFileName = Path.Combine(outDir, "VsProject.vcxproj")
                File.WriteAllText(vcprjFileName, vcprjContent)

                //generate Visual Studio Solution file
                File.WriteAllText((Path.Combine(outDir, "VsProject.sln")), (aux_c.emitVisualStudioSolution()))


            CreateCMainFile r  di.srcDir
            generateVisualStudioProject r di.srcDir (arrsSrcTstFiles, arrsHdrTstFiles)
        //AlwaysPresentRtlFuncNames
        override this.getAlwaysPresentRtlFuncNames (args:CommandLineSettings) :  string list =
            let xerFuncs = 
                match args.encodings |> Seq.exists(fun e -> e = XER) with
                | false -> []
                // Xer_EncodeString (the XER runtime is not pruned) bounds the length of its value with Asn1Scc_StrLen
                | true  -> ["ByteStream_AttachBuffer";"ByteStream_Init";"Asn1Scc_StrLen"]
            [
                "ByteStream_GetLength"
                "BitStream_AttachBuffer2"
                "BitStream_AttachBuffer"
                "BitStream_Init"
                "BitStream_GetLength"
            ]@xerFuncs

        override this.RtlFuncNames : string list =
            [
                "BitStream_EncodeNonNegativeInteger32Neg"
                "BitStream_ReadByteArray"
                "GetLengthSIntHelper"
                "DecodeRealAsBinaryEncoding"
                "GetCharIndex"
                "Asn1Real_Equal"
                "Asn1Scc_StrLen"
                "Asn1Scc_StringLengthUpTo"
                "ObjectIdentifier_Init"
                "ObjectIdentifier_equal"
                "ObjectIdentifier_isValid"
                "RelativeOID_isValid"
                "ByteStream_Init"
                "BitStream_Init2"
                "ByteStream_AttachBuffer"
                "BitStream_AttachBuffer2"
                "ByteStream_GetLength"
                "fetchData"
                "pushData"
                "bitstream_fetch_data_if_required"
                "bitstream_push_data_if_required"
                "Acn_Region_SuspendFetch"
                "Acn_Region_ResumeFetch"
                "Acn_Dec_DeducedSizeAllowed"
                "BitString_equal"
                "BitStream_AppendNBitZero"
                "BitStream_EncodeNonNegativeInteger"
                "BitStream_AppendNBitOne"
                "BitStream_EncodeNonNegativeIntegerNeg"
                "BitStream_DecodeNonNegativeInteger"
                "BitStream_ReadPartialByte"
                "BitStream_AppendPartialByte"
                "BitStream_Init"
                "BitStream_AttachBuffer"
                "BitStream_AppendBit"
                "BitStream_AppendBits"
                "BitStream_AppendByte"
                "BitStream_AppendByte0"
                "BitStream_GetLength"
                "BitStream_AppendBitOne"
                "BitStream_AppendBitZero"
                "BitStream_PeekBit"
                "BitStream_ReadBit"
                "BitStream_ReadBits"
                "BitStream_ReadByte"
                "BitStream_EncodeUnConstraintWholeNumber"
                "BitStream_EncodeSemiConstraintWholeNumber"
                "BitStream_EncodeSemiConstraintPosWholeNumber"
                "BitStream_EncodeConstraintWholeNumber"
                "BitStream_EncodeConstraintPosWholeNumber"
                "BitStream_DecodeUnConstraintWholeNumber"
                "BitStream_DecodeSemiConstraintWholeNumber"
                "BitStream_DecodeSemiConstraintPosWholeNumber"
                "BitStream_DecodeConstraintWholeNumber"
                "BitStream_DecodeConstraintPosWholeNumber"
                "BitStream_DecodeConstraintWholeNumberInt8"
                "BitStream_DecodeConstraintWholeNumberInt16"
                "BitStream_DecodeConstraintWholeNumberInt32"
                "BitStream_DecodeConstraintPosWholeNumberUInt8"
                "BitStream_DecodeConstraintPosWholeNumberUInt16"
                "BitStream_DecodeConstraintPosWholeNumberUInt32"
                "GetNumberOfBitsForNonNegativeInteger"
                "CalculateMantissaAndExponent"
                "GetDoubleByMantissaAndExp"
                "GetLengthInBytesOfSInt"
                "GetLengthInBytesOfUInt"
                "BitStream_EncodeReal"
                "BitStream_DecodeReal"
                "BitStream_DecodeReal_fp32"
                "BitStream_AppendByteArray"
                "BitStream_EncodeOctetString_no_length"
                "BitStream_DecodeOctetString_no_length"
                "BitStream_EncodeOctetString_fragmentation"
                "BitStream_DecodeOctetString_fragmentation"
                "BitStream_EncodeOctetString"
                "BitStream_DecodeOctetString"
                "BitStream_EncodeBitString"
                "BitStream_DecodeBitString"
                "BitStream_EncodeGeneralLength"
                "BitStream_DecodeGeneralLength"
                "BitStream_EncodeContainingOctets"
                "BitStream_DecodeContainingOctets"
                "BitStream_EncodeContainingBits"
                "BitStream_DecodeContainingBits"
                "BitStream_checkBitPatternPresent"
                // termination pattern look-ahead through a fetch callback (streaming), called only by
                // BitStream_checkBitPatternPresent: kept and pruned with it
                "Acn_Pattern_Check"
                "Acn_Pattern_Stage"
                "BitStream_ReadBits_nullterminated"
                "Acn_AlignToNextByte"
                "Acn_Dec_AlignToNextByte"
                "Acn_AlignToNextWord"
                "Acn_AlignToNextDWord"
                // Issue 307: called only by the three alignment functions (kept with them, pruned with them)
                "Acn_AlignToNextFromOrigin"
                "Acn_Enc_Int_PositiveInteger_ConstSize"
                "Acn_Enc_Int_PositiveInteger_ConstSize_8"
                "Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16"
                "Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32"
                "Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64"
                "Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16"
                "Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32"
                "Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64"
                "Acn_Enc_Int_PositiveInteger_VarSize_LengthEmbedded"
                "Acn_Enc_Int_TwosComplement_ConstSize"
                "Acn_Enc_Int_TwosComplement_ConstSize_8"
                "Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16"
                "Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32"
                "Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64"
                "Acn_Enc_Int_TwosComplement_ConstSize_little_endian_16"
                "Acn_Enc_Int_TwosComplement_ConstSize_little_endian_32"
                "Acn_Enc_Int_TwosComplement_ConstSize_little_endian_64"
                "Acn_Enc_Int_TwosComplement_VarSize_LengthEmbedded"
                "Acn_Enc_Int_BCD_ConstSize"
                "Acn_Enc_Int_BCD_VarSize_LengthEmbedded"
                "Acn_Enc_Int_BCD_VarSize_NullTerminated"
                "Acn_Enc_SInt_ASCII_ConstSize"
                "Acn_Enc_SInt_ASCII_VarSize_LengthEmbedded"
                "Acn_Enc_SInt_ASCII_VarSize_NullTerminated"
                "Acn_Enc_UInt_ASCII_ConstSize"
                "Acn_Enc_UInt_ASCII_VarSize_LengthEmbedded"
                "Acn_Enc_UInt_ASCII_VarSize_NullTerminated"
                "Acn_Dec_Int_PositiveInteger_ConstSize"
                "Acn_Dec_Int_PositiveInteger_ConstSize_8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64"
                "Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbedded"
                "Acn_Dec_Int_TwosComplement_ConstSize"
                "Acn_Dec_Int_TwosComplement_ConstSize_8"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64"
                "Acn_Dec_Int_TwosComplement_VarSize_LengthEmbedded"
                "Acn_Dec_Int_BCD_ConstSize"
                "Acn_Dec_Int_BCD_VarSize_LengthEmbedded"
                "Acn_Dec_Int_BCD_VarSize_NullTerminated"
                "Acn_Dec_SInt_ASCII_ConstSize"
                "Acn_Dec_SInt_ASCII_VarSize_LengthEmbedded"
                "Acn_Dec_SInt_ASCII_VarSize_NullTerminated"
                "Acn_Dec_UInt_ASCII_ConstSize"
                "Acn_Dec_UInt_ASCII_VarSize_LengthEmbedded"
                "Acn_Dec_UInt_ASCII_VarSize_NullTerminated"
                "Acn_Dec_Int_PositiveInteger_ConstSizeUInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSizeUInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSizeUInt32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_8UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_16UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_32UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_64UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_16UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_32UInt8"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt32"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt16"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_64UInt8"
                "Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt8"
                "Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt16"
                "Acn_Dec_Int_PositiveInteger_VarSize_LengthEmbeddedUInt32"
                "Acn_Dec_Int_TwosComplement_ConstSizeInt8"
                "Acn_Dec_Int_TwosComplement_ConstSizeInt16"
                "Acn_Dec_Int_TwosComplement_ConstSizeInt32"
                "Acn_Dec_Int_TwosComplement_ConstSize_8Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_16Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int32"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_32Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int32"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_big_endian_64Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_16Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int32"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_32Int8"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int32"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int16"
                "Acn_Dec_Int_TwosComplement_ConstSize_little_endian_64Int8"
                "Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt8"
                "Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt16"
                "Acn_Dec_Int_TwosComplement_VarSize_LengthEmbeddedInt32"
                "Acn_Dec_Int_BCD_ConstSizeUInt8"
                "Acn_Dec_Int_BCD_ConstSizeUInt16"
                "Acn_Dec_Int_BCD_ConstSizeUInt32"
                "Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt8"
                "Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt16"
                "Acn_Dec_Int_BCD_VarSize_LengthEmbeddedUInt32"
                "Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt8"
                "Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt16"
                "Acn_Dec_Int_BCD_VarSize_NullTerminatedUInt32"
                "Acn_Dec_SInt_ASCII_ConstSizeInt8"
                "Acn_Dec_SInt_ASCII_ConstSizeInt16"
                "Acn_Dec_SInt_ASCII_ConstSizeInt32"
                "Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt8"
                "Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt16"
                "Acn_Dec_SInt_ASCII_VarSize_LengthEmbeddedInt32"
                "Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt8"
                "Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt16"
                "Acn_Dec_SInt_ASCII_VarSize_NullTerminatedInt32"
                "Acn_Dec_UInt_ASCII_ConstSizeUInt8"
                "Acn_Dec_UInt_ASCII_ConstSizeUInt16"
                "Acn_Dec_UInt_ASCII_ConstSizeUInt32"
                "Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt8"
                "Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt16"
                "Acn_Dec_UInt_ASCII_VarSize_LengthEmbeddedUInt32"
                "Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt8"
                "Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt16"
                "Acn_Dec_UInt_ASCII_VarSize_NullTerminatedUInt32"
                "BitStream_ReadBitPattern"
                "BitStream_ReadBitPattern_ignore_value"
                "BitStream_DecodeTrueFalseBoolean"
                "Acn_Enc_Real_IEEE754_32_big_endian"
                "Acn_Enc_Real_IEEE754_64_big_endian"
                "Acn_Enc_Real_IEEE754_32_little_endian"
                "Acn_Enc_Real_IEEE754_64_little_endian"
                "Acn_Dec_Real_IEEE754_32_big_endian"
                "Acn_Dec_Real_IEEE754_64_big_endian"
                "Acn_Dec_Real_IEEE754_32_little_endian"
                "Acn_Dec_Real_IEEE754_64_little_endian"
                "Acn_Dec_Real_IEEE754_32_big_endian_fp32"
                "Acn_Dec_Real_IEEE754_32_little_endian_fp32"
                "Acn_Real2ScaledUInt"
                "Acn_Real2ScaledSInt"
                "Acn_ScaledUInt2Real"
                "Acn_ScaledSInt2Real"
                "Acn_Enc_String_Ascii_FixSize"
                "Acn_Enc_String_Ascii_Null_Terminated"
                "Acn_Enc_String_Ascii_Null_Terminated_mult"
                "Acn_Enc_String_Ascii_External_Field_Determinant"
                "Acn_Enc_String_Ascii_Internal_Field_Determinant"
                "Acn_Enc_String_CharIndex_FixSize"
                "Acn_Enc_String_CharIndex_External_Field_Determinant"
                "Acn_Enc_String_CharIndex_Internal_Field_Determinant"
                "Acn_Enc_IA5String_CharIndex_External_Field_Determinant"
                "Acn_Enc_IA5String_CharIndex_Internal_Field_Determinant"
                "Acn_Dec_String_Ascii_FixSize"
                "Acn_Dec_String_Ascii_Null_Terminated"
                "Acn_Dec_String_Ascii_Null_Terminated_mult"
                "Acn_Dec_String_Ascii_External_Field_Determinant"
                "Acn_Dec_String_Ascii_Internal_Field_Determinant"
                "Acn_Dec_String_CharIndex_FixSize"
                "Acn_Dec_String_CharIndex_External_Field_Determinant"
                "Acn_Dec_String_CharIndex_Internal_Field_Determinant"
                "Acn_Dec_IA5String_CharIndex_External_Field_Determinant"
                "Acn_Dec_IA5String_CharIndex_Internal_Field_Determinant"
                "Acn_Enc_String_CharIndex_private"
                "Acn_Enc_Length"
                "Acn_Dec_Length"
                "milbus_encode"
                "milbus_decode"
                "ObjectIdentifier_uper_encode"
                "ObjectIdentifier_uper_decode"
                "RelativeOID_uper_encode"
                "RelativeOID_uper_decode"
                "Acn_Dec_String_CharIndex_private"
                "Acn_Dec_String_Ascii_private"
                "Acn_Enc_String_Ascii_private"
                "Acn_Get_Int_Size_BCD"
                "To_UInt"
                "Encode_UnsignedInteger"
                "Acn_Dec_Int_PositiveInteger_ConstSize_little_endian_N"
                "Acn_Dec_Int_PositiveInteger_ConstSize_big_endian_N"
                "Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_N"
                "Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_B"
                "RequiresReverse"
                "ObjectIdentifier_uper_decode_length"
                "ObjectIdentifier_subidentifiers_uper_decode"
                "ObjectIdentifier_subidentifiers_uper_encode"
                "BitStream_DecodeNonNegativeInteger32Neg"
                // ACN deferred patching functions (generated by DEFINE_ACN_DET_ENCODERS macros).
                // These are static inline in the header; including them in RtlFuncNames
                // ensures the RTL stripping keeps the base encoder functions they depend on.
                "Acn_InitDet_U8"
                "Acn_PatchDet_U8"
                "Acn_InitDet_U16_BE"
                "Acn_PatchDet_U16_BE"
                "Acn_InitDet_U32_BE"
                "Acn_PatchDet_U32_BE"
                "Acn_InitDet_U64_BE"
                "Acn_PatchDet_U64_BE"
                "Acn_InitDet_U16_LE"
                "Acn_PatchDet_U16_LE"
                "Acn_InitDet_U32_LE"
                "Acn_PatchDet_U32_LE"
                "Acn_InitDet_U64_LE"
                "Acn_PatchDet_U64_LE"
                "Acn_InitDet_I8"
                "Acn_PatchDet_I8"
                "Acn_InitDet_I16_BE"
                "Acn_PatchDet_I16_BE"
                "Acn_InitDet_I32_BE"
                "Acn_PatchDet_I32_BE"
                "Acn_InitDet_I64_BE"
                "Acn_PatchDet_I64_BE"
                "Acn_InitDet_BOOL1"
                "Acn_PatchDet_BOOL1"
                "Acn_InitDet_ConstSize"
                "Acn_PatchDet_ConstSize"
                "Acn_InitDet_TwosComplement_ConstSize"
                "Acn_PatchDet_TwosComplement_ConstSize"
                "Acn_InitDet_IA5String_FixSize"
                "Acn_PatchDet_IA5String_FixSize"
                "Acn_InitDet_Bits"
                "Acn_PatchDet_Bits"
                "Acn_PatchDet_BCD_ConstSize"
                "Acn_PatchDet_UInt_ASCII_ConstSize"
                "Acn_PatchDet_SInt_ASCII_ConstSize"
                "Acn_PatchDet_TwosComplement_LE"
             ]
        override this.applyNoReal (args:CommandLineSettings) (sourceCode: string) = applyNoReal_c args sourceCode

        override this.detectFunctionCalls (sourceCode: string) (functionName: string) : string list =
            let knownCases =
                [
                    ("Acn_Enc_Real_IEEE754_32_little_endian", ["RequiresReverse";"BitStream_AppendByte0"])
                    ("Acn_Enc_Real_IEEE754_32_big_endian", ["RequiresReverse";"BitStream_AppendByte0"])
                    ("Acn_Enc_Real_IEEE754_64_big_endian", ["RequiresReverse";"BitStream_AppendByte0"])
                    ("Acn_Enc_Real_IEEE754_32_little_endian", ["RequiresReverse";"BitStream_AppendByte0"])
                    ("Acn_Enc_Real_IEEE754_64_little_endian", ["RequiresReverse";"BitStream_AppendByte0"])
                    ("Acn_Dec_Real_IEEE754_32_big_endian", ["RequiresReverse";"BitStream_ReadByte"])
                    ("Acn_Dec_Real_IEEE754_32_big_endian_fp32", ["RequiresReverse";"BitStream_ReadByte"])
                    ("Acn_Dec_Real_IEEE754_64_big_endian", ["RequiresReverse";"BitStream_ReadByte"])
                    ("Acn_Dec_Real_IEEE754_32_little_endian", ["RequiresReverse";"BitStream_ReadByte"])
                    ("Acn_Dec_Real_IEEE754_32_little_endian_fp32", ["RequiresReverse";"BitStream_ReadByte"])
                    ("Acn_Dec_Real_IEEE754_64_little_endian", ["RequiresReverse";"BitStream_ReadByte"])
                    // ACN deferred patching: InitDet/PatchDet are defined via DEFINE_ACN_DET_ENCODERS
                    // macros (not parseable by regex).  Declare the base encoder function as a
                    // known dependency so RTL stripping keeps it (and the macro instantiation).
                    ("Acn_InitDet_U8",     ["Acn_Enc_Int_PositiveInteger_ConstSize_8"])
                    ("Acn_PatchDet_U8",    ["Acn_Enc_Int_PositiveInteger_ConstSize_8"])
                    ("Acn_InitDet_U16_BE", ["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16"])
                    ("Acn_PatchDet_U16_BE",["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16"])
                    ("Acn_InitDet_U32_BE", ["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32"])
                    ("Acn_PatchDet_U32_BE",["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32"])
                    ("Acn_InitDet_U64_BE", ["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64"])
                    ("Acn_PatchDet_U64_BE",["Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_64"])
                    ("Acn_InitDet_U16_LE", ["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16"])
                    ("Acn_PatchDet_U16_LE",["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_16"])
                    ("Acn_InitDet_U32_LE", ["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32"])
                    ("Acn_PatchDet_U32_LE",["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_32"])
                    ("Acn_InitDet_U64_LE", ["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64"])
                    ("Acn_PatchDet_U64_LE",["Acn_Enc_Int_PositiveInteger_ConstSize_little_endian_64"])
                    ("Acn_InitDet_I8",     ["Acn_Enc_Int_TwosComplement_ConstSize_8"])
                    ("Acn_PatchDet_I8",    ["Acn_Enc_Int_TwosComplement_ConstSize_8"])
                    ("Acn_InitDet_I16_BE", ["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16"])
                    ("Acn_PatchDet_I16_BE",["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_16"])
                    ("Acn_InitDet_I32_BE", ["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32"])
                    ("Acn_PatchDet_I32_BE",["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_32"])
                    ("Acn_InitDet_I64_BE", ["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64"])
                    ("Acn_PatchDet_I64_BE",["Acn_Enc_Int_TwosComplement_ConstSize_big_endian_64"])
                    ("Acn_InitDet_BOOL1",  ["BitStream_AppendBit"])
                    ("Acn_PatchDet_BOOL1", ["BitStream_AppendBit"])
                    // Generic ConstSize: hand-written functions calling 3-arg encoders
                    ("Acn_InitDet_ConstSize",                    ["Acn_Enc_Int_PositiveInteger_ConstSize"])
                    ("Acn_PatchDet_ConstSize",                   ["BitStream_AppendBit"])
                    ("Acn_InitDet_TwosComplement_ConstSize",     ["Acn_Enc_Int_TwosComplement_ConstSize"])
                    ("Acn_PatchDet_TwosComplement_ConstSize",    ["BitStream_AppendBit"])
                    // IA5String deferred patching: bit-by-bit 7-bit char encoding
                    ("Acn_InitDet_IA5String_FixSize",            ["BitStream_AppendBit"])
                    ("Acn_PatchDet_IA5String_FixSize",           ["BitStream_AppendBit"])
                    // Issue 306: a determinant written from an encoding computed by the generated code
                    ("Acn_InitDet_Bits",                         ["BitStream_AppendBit"])
                    ("Acn_PatchDet_Bits",                        ["BitStream_AppendBit"])
                ] |> Map.ofList
            match knownCases |> Map.tryFind functionName  with
            | None ->
                let allFunctionNames = this.RtlFuncNames
                let pattern = @"[^\s]+\s+" + functionName + @"\s*\([^\)]*\)\s*\{"
                let regex = System.Text.RegularExpressions.Regex(pattern)
                let matches = regex.Matches(sourceCode)
                match matches.Count with
                | 0 -> []
                | _ ->
                    //get the function body
                    let matchValue = matches.[0]
                    let endIndex =
                        let mutable depth = 1
                        let mutable i = matchValue.Index + matchValue.Length
                        while depth > 0 && i < sourceCode.Length do
                            match sourceCode.[i] with
                            | '{' -> depth <- depth + 1
                            | '}' -> depth <- depth - 1
                            | _ -> ()
                            i <- i + 1
                        i
                    let startIndex =
                        let lineStartIndex = sourceCode.LastIndexOf('\n', matchValue.Index) + 1
                        if lineStartIndex > 0 then
                            lineStartIndex
                        else
                            0
                    let functionBody = sourceCode.Substring(startIndex, endIndex - startIndex)
                    //get all function calls
                    allFunctionNames |> List.filter (fun x -> functionName <> x &&  functionBody.Contains(x))
            | Some x -> x


        override this.removeFunctionFromHeader (sourceCode: string) (functionName: string) : string =
            let lines = sourceCode.Split([|'\n'|])
            let newLines = lines |> Seq.filter (fun x -> not (x.Contains(functionName)))
            newLines |> String.concat "\n"

        override this.removeFunctionFromBody (sourceCode: string) (functionName: string) : string =
            let pattern = @"[^\s]+\s+" + functionName + @"\s*\([^\)]*\)\s*\{"
            let regex = System.Text.RegularExpressions.Regex(pattern)
            let matches = regex.Matches(sourceCode)

            if matches.Count = 0 then
                sourceCode
            else
                let matchValue = matches.[0]
                let endIndex =
                    let mutable depth = 1
                    let mutable i = matchValue.Index + matchValue.Length
                    while depth > 0 && i < sourceCode.Length do
                        match sourceCode.[i] with
                        | '{' -> depth <- depth + 1
                        | '}' -> depth <- depth - 1
                        | _ -> ()
                        i <- i + 1
                    i
                let startIndex =
                    let lineStartIndex = sourceCode.LastIndexOf('\n', matchValue.Index) + 1
                    if lineStartIndex > 0 then
                        lineStartIndex
                    else
                        0
                sourceCode.Remove(startIndex, endIndex - startIndex)

        override _.legacyContainingSiteFunctions = true

        override this.getDeferredDetFunctions (acnType: Asn1AcnAst.AcnInsertedType) : DetFunctionNames option =
            let mapIntEncoding (enc: Asn1AcnAst.IntEncodingClass) : DetFunctionNames option =
                match enc with
                | Asn1AcnAst.PositiveInteger_ConstSize_8                -> Some ("Acn_InitDet_U8",     "Acn_PatchDet_U8", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_16    -> Some ("Acn_InitDet_U16_BE", "Acn_PatchDet_U16_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_32    -> Some ("Acn_InitDet_U32_BE", "Acn_PatchDet_U32_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_64    -> Some ("Acn_InitDet_U64_BE", "Acn_PatchDet_U64_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_16 -> Some ("Acn_InitDet_U16_LE", "Acn_PatchDet_U16_LE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_32 -> Some ("Acn_InitDet_U32_LE", "Acn_PatchDet_U32_LE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_64 -> Some ("Acn_InitDet_U64_LE", "Acn_PatchDet_U64_LE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_8                 -> Some ("Acn_InitDet_I8",     "Acn_PatchDet_I8", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_16     -> Some ("Acn_InitDet_I16_BE", "Acn_PatchDet_I16_BE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_32     -> Some ("Acn_InitDet_I32_BE", "Acn_PatchDet_I32_BE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_64     -> Some ("Acn_InitDet_I64_BE", "Acn_PatchDet_I64_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize nBits            -> Some ("Acn_InitDet_ConstSize", "Acn_PatchDet_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize nBits             -> Some ("Acn_InitDet_TwosComplement_ConstSize", "Acn_PatchDet_TwosComplement_ConstSize", Some nBits, 0I)
                // q/issues.md Issue 470 (cycle dp1): the field's own encoder writes the bits reserved
                | Asn1AcnAst.BCD_ConstSize nBits                        -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_BCD_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.ASCII_UINT_ConstSize nBits                 -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_UInt_ASCII_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.ASCII_ConstSize nBits                      -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_SInt_ASCII_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_16  -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_TwosComplement_LE", Some 16I, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_32  -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_TwosComplement_LE", Some 32I, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_64  -> Some ("Acn_InitDet_Bits", "Acn_PatchDet_TwosComplement_LE", Some 64I, 0I)
                // a width not known before the value: InitDet cannot reserve it
                | Asn1AcnAst.Integer_uPER | Asn1AcnAst.ASCII_VarSize_NullTerminated _
                | Asn1AcnAst.ASCII_UINT_VarSize_NullTerminated _ | Asn1AcnAst.BCD_VarSize_NullTerminated _ -> None
            match acnType with
            | Asn1AcnAst.AcnInsertedType.AcnInteger ai ->
                match ai.acnEncodingClass with
                // Issue 302 (i302 r2): acnMaxSizeInBits counts the maximum align-to-next padding
                // (AcnEncodingClasses.GetIntEncodingClass), acnMinSizeInBits does not: a fixed-width field is
                // min = max - padding, and its width is the min (the padding is written before InitDet)
                | Asn1AcnAst.Integer_uPER when ai.acnMinSizeInBits = ai.acnMaxSizeInBits - AcnEncodingClasses.getAlignmentSize ai.acnAlignment ->
                    let uperMinOffset =
                        match ai.uperRange with
                        | Concrete (minVal, _) -> minVal
                        | _ -> 0I
                    Some ("Acn_InitDet_ConstSize", "Acn_PatchDet_ConstSize", Some ai.acnMinSizeInBits, uperMinOffset)
                | _ -> mapIntEncoding ai.acnEncodingClass
            | Asn1AcnAst.AcnInsertedType.AcnBoolean bln ->
                match bln.acnProperties.encodingPattern with
                | None -> Some ("Acn_InitDet_BOOL1", "Acn_PatchDet_BOOL1", None, 0I)
                | Some pattern when pattern.isUperLike -> Some ("Acn_InitDet_BOOL1", "Acn_PatchDet_BOOL1", None, 0I)
                // q/issues.md Issue 65: the pattern's bits, written as an integer of their length (the PatchDet value is
                // the true- or false-pattern, DAstACNDeferred.patchDetWireValue); up to 32 bits (Asn1UInt on every board)
                | Some pattern when pattern.bitValLength <= 32 -> Some ("Acn_InitDet_ConstSize", "Acn_PatchDet_ConstSize", Some (BigInteger pattern.bitValLength), 0I)
                | Some _ -> None
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm ->
                match enm.enumerated.acnEncodingClass with
                | Asn1AcnAst.Integer_uPER ->
                    // uPER constrained whole number over the encoded values: the item
                    // indexes, or the item values with encode-values (offset = min).
                    let values = enm.enumerated.items |> List.map (fun itm -> itm.acnEncodeValue)
                    let minVal, maxVal = (if values.IsEmpty then 0I else List.min values), (if values.IsEmpty then 0I else List.max values)
                    let nBits = GetNumberOfBitsForNonNegativeInteger (maxVal - minVal)
                    Some ("Acn_InitDet_ConstSize", "Acn_PatchDet_ConstSize", Some nBits, minVal)
                | enc -> mapIntEncoding enc
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String ref ->
                let nChars = ref.str.maxSize.acn
                match Asn1AcnAstUtilFunctions.deferredStringEncoding ref.str with
                // q/issues.md Issue 306: written from the encodings of the field's values (the width is the field's, from
                // AcnExternalField.deferredStringBitsField: no width here, so a site that does not handle the class
                // fails to build instead of writing the 7-bit form)
                | Asn1AcnAstUtilFunctions.DeferredStringBits _ ->
                    Some ("Acn_InitDet_Bits", "Acn_PatchDet_Bits", None, 0I)
                | Asn1AcnAstUtilFunctions.DeferredStringFixSize7
                | Asn1AcnAstUtilFunctions.DeferredStringUnsupported ->
                    Some ("Acn_InitDet_IA5String_FixSize", "Acn_PatchDet_IA5String_FixSize", Some nChars, 0I)
            | _ -> None

        // q/issues.md Issue 460 (cycle ad1): the value field is asn1SccUint; C converts a negative number implicitly where
        // it is assigned or a case label (unchanged), a comparison converts it explicitly (gcc -Wsign-compare rejected
        // `det->value == -3` under -Werror -Wextra)
        override _.acnDetValueLiteral (usage: DetLiteralUse) (n: BigInteger) =
            match usage, n.Sign with
            | DetCompared, -1 -> sprintf "(asn1SccUint)(%s)" (n.ToString())
            | DetCompared, _
            | DetAssigned, _  -> n.ToString()
        override this.computeDeferredFallbackValue (acnType: Asn1AcnAst.AcnInsertedType) (uperMinOffset: BigInteger) : string =
            match acnType with
            | Asn1AcnAst.AcnInsertedType.AcnInteger ai ->
                // the wire value of the field's default (Issues 123 / 142, rule R2: 0 if in range, else the bound nearest
                // 0): the default less the offset of a uPER-encoded field (PatchDet writes its argument as is, >= 0). A
                // range holding no value >= 0 (a two's complement field read by a CHOICE present-when with negative ACN
                // constants) writes its negative default, as legacy (q/issues.md Issue 460, cycle ad1 review F2; before:
                // 0, a wire value legacy does not write)
                let wire = Asn1AcnAstUtilFunctions.acnIntegerDefaultValue ai - uperMinOffset
                this.acnDetValueLiteral DetAssigned wire
            | Asn1AcnAst.AcnInsertedType.AcnBoolean _ -> "0"
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm ->
                // The wire value of the first item (PatchDet writes its argument as is), as a number: the literal's
                // name can be hidden by the AcnInsertedFieldRef local of a field named like it (C has one namespace:
                // `(asn1SccUint)head_k` cast the struct, Issue 309 review)
                match enm.enumerated.items with
                | firstItem :: _ -> this.acnDetValueLiteral DetAssigned (firstItem.acnEncodeValue - uperMinOffset)
                | [] -> "0"
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String _ -> "\"\""
            | _ -> "0"

        override _.acnDeferredTempVarName baseName = "_" + baseName
        override _.atcEmitsInvalidValueTests = true
        // An encoder does not call an IsConstraintValid that cannot fail (coverage step 12a).
        override _.encoderValidationModel = EncodersSkipAlwaysValid
        // A public decoder does not call an IsConstraintValid that cannot fail and calls any other one as a statement
        // after a successful decode (cycle 15j).
        override _.decoderValidationModel = DecodersSkipAlwaysValidGuardOthers
        // coverage step 14q (Q6 b): the determinant of several sources from one that is always set
        override _.multiAcnUpdateFromAlwaysSetSource = true
        // Issue 105: the determinant of several sources takes its default value when no source is set
        override _.multiAcnUpdateDefaultWhenNoSource = true
        // Issue 404: MultiAcnUpdate source locals get an initial value (gcc -O1+ -Wmaybe-uninitialized false positive)
        override _.multiAcnUpdateInitSourceLocals = true
        // What the C encode templates write to ret (coverage step 12b; checked by step12/tools/gate12b.py).
        override _.encodeTemplateOutcome t =
            match t with
            // C: the length check stays for both VarSizeLengthCheck cases (the C typedef does not bound nCount)
            | EncRtlWritesOnly | EncPresenceBits | EncBitStringFixedSize | EncBitStringVarSize _ | EncStringFixedSize
            | EncStringVarSize | EncStringVarSizeUper | EncSequenceOfFixedSize | EncSequenceOfVarSize _ | EncFragmentation
            | EncSequenceOfOtherLoop | EncLoopWithoutInvariant  -> EncodeOutcome.noWrite
            // the defensive default arm (ret = FALSE) of an unchecked encode of an invalid value (coverage step 12d)
            | EncEnumerated                                     -> {canFail = true; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // Issue 184: ret = FALSE for a valid extension addition above the signed maximum
            | EncIntExtensionAboveSignedMax                     -> {canFail = true; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // BitStream_EncodeOctetString_no_length returns FALSE only for a stream shorter than the encoder's
            // REQUIRED_BYTES, which every other C write assumes too (they only assert; BitStream_AppendBits ignores
            // this result): the fixed-size call is not checked (coverage step 14i, C1)
            | EncOctetStringFixedSize                           -> EncodeOutcome.noWrite
            // the variable-size ones keep the check (the length is checked first; left open, step 12 Q6)
            | EncOctetStringVarSize _
            | EncOctetStringNoLength                            -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // ret = BitStream_EncodeContainingOctets / Bits(...) (coverage step 14p)
            | EncContainingUper                                 -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // Issue 475: ret = <range of f_encode(v)>; *pErrCode = ret ? 0 : <code>; if (ret) { <RTL write> }
            | EncMappedIntWrite | EncPresentWhenCheck | EncDeferredPatch PatchChecked
            | EncChoiceAbsentArm                                -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // (void)<PatchDet>(...): the only / first patch of each field (13b / 14d), ret not written
            | EncDeferredPatch (PatchUnchecked | PatchProved)   -> EncodeOutcome.noWrite
            // if (ret) { ... ret = <PatchDet>(...); ... } after the body of the region (q/issues.md Issue 63)
            | EncContainingDeferredWrapper PatchChecked         -> {canFail = true; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // ... the same with the only / first patch of the size field, which cannot fail (step 14e, E3)
            | EncContainingDeferredWrapper (PatchUnchecked | PatchProved) -> {canFail = false; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = false; provedEnd = None}
            // ret = <PatchDet>(...) after a body that cannot fail, checked or not (coverage step 14q)
            | EncContainingRegionEnd PatchChecked               -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            | EncContainingRegionEnd (PatchUnchecked | PatchProved) -> {canFail = false; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = false; provedEnd = None}
            // the defensive default arm (ret = FALSE) of an unchecked encode of an invalid selector (coverage step 12d)
            | EncChoiceDefaultArm                               -> {canFail = true; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // determinant updates (coverage step 12c): assignments (the C size update has no range check)
            | EncDeterminantAssign | EncDeterminantRangeCheck   -> EncodeOutcome.noWrite
            // the switch over the CHOICE selector: the defensive default arm (ret = FALSE, coverage step 12d)
            | EncDeterminantSwitch                              -> {canFail = true; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // if (ret) { ... ret = (<sources agree>); }
            | EncDeterminantMulti                               -> {canFail = true; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
        // a parent calls its children's encoders with bCheckConstraints = FALSE
        override _.encodeCallValidates = false
        override _.acnDeterminantFlagModel = FlagMaybeUninitialized
        override _.atcEmitsConstraintViolationTests = true
        override _.atcEmitsUnterminatedStringTests = true
        override _.validatorStringLengthOnce = true
        override _.validatorDropsImpliedSiteSizeBounds = true
        override _.initValueModel = InitValuesTheValidatorAccepts
        // cycle i256: -fpWordSize 4 stores asn1Real as float; the validator compares it with the double literal (this
        // assumes an IEEE binary64 `double` on the target: where `double` is 32 bits, e.g. avr-gcc's default, the
        // comparison is float against float, as on an Ada Float board, and the model is not exact there)
        // (round 3) -slim declares float / double by the ACN IEEE 754 encoding (Real.storageClass)
        override _.initRealChecks (args:CommandLineSettings) (cls:Asn1AcnAst.RealClass) =
            match cls with
            | Asn1AcnAst.ASN1SCC_FP32   -> [RealCheckFloatValue]
            | Asn1AcnAst.ASN1SCC_FP64   -> [RealCheckDouble]
            | Asn1AcnAst.ASN1SCC_REAL   ->
                match args.floatingPointSizeInBytes = 4I with
                | true  -> [RealCheckFloatValue]
                | false -> [RealCheckDouble]
        override _.atcEmitsEqualityVariantTests = true
        override _.atcEmitsGuardedValueReplacements = true
        override _.atcEmitsValidityTests = true
        override _.atcEmitsInitValidityTests = true
        override _.atcEmitsEmptiedListTests = true
        override _.atcOwnTestName s = "tc__" + s
        override _.atcSameValueObjects _ = "tc__data", "tc__data2"
        override _.atcEmitsTopCharAlphabetTests = true
        override _.atcEmitsTrailingBitsEqualTests = true
        override _.atcEmitsCopiedViolationTests = true
        override _.atcEmitsExcludedAlternativeCopiedTests = true
        override _.atcCopiedElemObject _ = "tc__elem"
        override this.atcEqualityToggle (toggle:EqualityToggle) (path:AccessPath) =
            let v = this.getValue path
            let arr = sprintf "%s%sarr" (path.joined this) (this.getAccess path)
            match toggle with
            | ToggleInteger     -> Some (sprintf "%s ^= 1;" v)
            | ToggleReal        -> Some (sprintf "%s = (%s == 0.0) ? 1.0 : 0.0;" v v)
            | ToggleEnumerated  -> Some (sprintf "%s = (%s == 0) ? 1 : 0;" v v)
            | ToggleFirstChar   -> Some (sprintf "%s[0] = (%s[0] == 'A') ? 'B' : 'A';" v v)
            | ToggleByte i      -> Some (sprintf "%s[%A] ^= 0x80;" arr i)
            | ToggleBit k       -> Some (sprintf "%s[%A] ^= 0x%02X;" arr (k / 8I) (0x80 >>> int (k % 8I)))
        override _.atcEmitsInvalidStreamTests = true
        override _.atcInvalidStreamCodeOutsideItemRange = true
        override _.atcInvalidStreamPackages = ["asn1crt_encoding_acn"]
        // every read primitive of the C RTL checks the view, so a prefix of a valid encoding must be rejected
        override _.atcDecodeSweep _ = TruncationAndCorruptionSweep
        // coverage step 14c3: no read of a one-value type, no `if (ret)` after a decode part that writes no ret
        override _.decodeOneValueWithoutRead = true
        override _.decodeJoinsByWrites = true
        override _.equalSkipsCheckAfterDataLessCall = true
        // cycle i174 round 2: the second operand of a union of validation statements starts from ret = TRUE
        override _.unionRestartsStatementOperand = true
        // Issue 106: fail at the dependent when the holder of its determinant field is absent
        override _.decodeFailsWhenHolderAbsent = true
        override _.encodeFailsWhenHolderAbsent = true
        // Issue 107: the AcnInsertedFieldRef of the RTL tracks whether its field is in the stream
        override _.deferredRefTracksStream = true
        // q/issues.md Issue 306: deferred IA5String determinants by class (Acn_InitDet / PatchDet_Bits)
        override _.deferredStringByClass = true

        override this.getDirInfo (target:Targets option) rootDir =
            {rootDir = rootDir; srcDir=rootDir;asn1rtlDir=rootDir;boardsDir=rootDir}

        override this.getTopLevelDirs (target:Targets option) = []

        override this.getChChildIsPresent   (arg:AccessPath) (chParent:string) (pre_name:string) =
            sprintf "%s%skind %s %s_PRESENT" (arg.joined this) (this.getAccess arg) this.eqOp pre_name

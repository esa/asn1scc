module LangGeneric_a
open CommonTypes
open System.Numerics
open DAst
open FsUtils
open Language
open System.IO
open System

(****** Ada Implementation ******)


let getAccess2_a  (acc: AccessStep) =
    match acc with
    | ValueAccess (sel, _, _) -> $".{sel}"
    | PointerAccess (sel, _, _) -> $".{sel}"
    | ArrayAccess (ix, _) -> $"({ix})"

#if false
let createBitStringFunction_funcBody_Ada handleFragmentation (codec:CommonTypes.Codec) (id : ReferenceToType) (typeDefinition:TypeDefinitionOrReference) isFixedSize  uperMaxSizeInBits minSize maxSize (errCode:ErrorCode) (p:CallerScope) =
    let ii = id.SequenceOfLevel + 1;
    let i = sprintf "i%d" (id.SequenceOfLevel + 1)

    let typeDefinitionName =
        match typeDefinition with
        | TypeDefinition  td ->
            td.typedefName
        | ReferenceToExistingDefinition ref ->
            match ref.programUnit with
            | Some pu -> pu + "." + ref.typedefName
            | None    -> ref.typedefName

    let funcBodyContent, localVariables =
        let nStringLength =
            match isFixedSize with
            | true  -> []
            | false ->
                match codec with
                | Encode    -> []
                | Decode    -> [IntegerLocalVariable ("nStringLength", None)]
        let iVar = SequenceOfIndex (id.SequenceOfLevel + 1, None)

        let nBits = 1I
        let internalItem = uper_a.InternalItem_bit_str p.arg.p i  errCode.errCodeName codec
        let nSizeInBits = GetNumberOfBitsForNonNegativeInteger ( (maxSize - minSize))
        match minSize with
        | _ when maxSize < 65536I && isFixedSize  -> uper_a.octet_FixedSize p.arg.p typeDefinitionName i internalItem (minSize) nBits nBits 0I codec, iVar::nStringLength
        | _ when maxSize < 65536I && (not isFixedSize) -> uper_a.octet_VarSize p.arg.p "."  typeDefinitionName i internalItem ( minSize) (maxSize) nSizeInBits nBits nBits 0I errCode.errCodeName codec , iVar::nStringLength
        | _                                                ->
            let funcBodyContent, fragmentationLvars = handleFragmentation p codec errCode ii (uperMaxSizeInBits) minSize maxSize internalItem nBits true false
            let fragmentationLvars = fragmentationLvars |> List.addIf (not isFixedSize) (iVar)
            (funcBodyContent,fragmentationLvars)

    {UPERFuncBodyResult.funcBody = funcBodyContent; errCodes = [errCode]; localVariables = localVariables; bValIsUnReferenced=false; bBsIsUnReferenced=false}
#endif




//let getBoardDirs (l:ProgrammingLanguage) target =
//    getBoardNames l target |> List.map(fun s -> Path.Combine(boardsDirName l target , s))
let ada_keywords_upper = ada_keywords |> Set.map(fun s -> s.ToUpper())

/// The Ada encoding RTL unit (adaasn1rtl-encoding.ads / .adb); see LangGeneric_a.getRtlFiles (Issue 369).
let encodingRtlUnit_a = "adaasn1rtl.encoding"

type LangBasic_ada() =
    inherit ILangBasic()
        override this.cmp (s1:string) (s2:string) = s1.icompare s2
        override this.isCaseSensitive = false
        override this.keywords = ada_keywords 
        override this.isKeyword (token:string) = ada_keywords_upper.Contains (token.ToUpper())
        override this.OnTypeNameConflictTryAppendModName = false
        override this.declare_IntegerNoRTL = "adaasn1rtl", "Asn1Int", "INTEGER"
        override this.declare_PosIntegerNoRTL = "adaasn1rtl", "Asn1UInt" , "INTEGER"
        override this.getRealRtlTypeName   = "adaasn1rtl", "Asn1Real", "REAL"
        override this.getObjectIdentifierRtlTypeName  relativeId =
            let asn1Name = if relativeId then "RELATIVE-OID" else "OBJECT IDENTIFIER"
            "adaasn1rtl", "Asn1ObjectIdentifier", asn1Name

        override this.getTimeRtlTypeName  timeClass =
            let asn1Name = "TIME"
            match timeClass with
            | Asn1LocalTime                    _ -> "adaasn1rtl", "Asn1LocalTime", asn1Name
            | Asn1UtcTime                      _ -> "adaasn1rtl", "Asn1UtcTime", asn1Name
            | Asn1LocalTimeWithTimeZone        _ -> "adaasn1rtl", "Asn1TimeWithTimeZone", asn1Name
            | Asn1Date                           -> "adaasn1rtl", "Asn1Date", asn1Name
            | Asn1Date_LocalTime               _ -> "adaasn1rtl", "Asn1DateLocalTime", asn1Name
            | Asn1Date_UtcTime                 _ -> "adaasn1rtl", "Asn1DateUtcTime", asn1Name
            | Asn1Date_LocalTimeWithTimeZone   _ -> "adaasn1rtl", "Asn1DateTimeWithTimeZone", asn1Name
        override this.getNullRtlTypeName  = "adaasn1rtl", "Asn1NullType", "NULL"
        override this.getBoolRtlTypeName = "adaasn1rtl", "Asn1Boolean", "BOOLEAN"




type LangGeneric_a() =
    inherit ILangGeneric()
        override _.ArrayStartIndex = 1
        override this.getEmptySequenceInitExpression _ = "(null record)"
        override this.callFuncWithNoArgs () = ""

        override this.rtlModuleName  = "adaasn1rtl."
        override this.AssignOperator = ":="
        override this.TrueLiteral = "True"
        override this.FalseLiteral = "False"
        override this.hasModules = true
        // mapping functions: <Package>.<f>_encode / _decode, decoded through a temporary (q/issues.md Issue 58)
        override _.mappingFunctionsNeedModule = true
        override _.acnMappedIntDecode = MappedViaTemporary
        override _.acnMappedIntEncode = MappedEncodeChecked
        // Standard.: the test object "dummy" hides a package named Dummy (22-modules/005)
        override this.atcQualifiedFuncName programUnit funcName = "Standard." + programUnit + "." + funcName
        override this.allowsSrcFilesWithNoFunctions = false
        override this.requiresValueAssignmentsInSrcFile = false
        override this.supportsStaticVerification = true
        override this.isObjectOriented = false
        override this.nullTerminatorByte = Some 0uy
        override this.emptyStatement = "null;"
        override this.bitStreamName = "adaasn1rtl.encoding.BitStreamPtr"
        override this.unaryNotOperator    = "not"
        // cycle pw2 (Issue 423, George Q2 = A): '%' is the C remainder (sign of the dividend) everywhere: Ada 'rem'
        // ('mod' takes the divisor's sign: s % 3 == 2 was true for s = -1 in Ada, false in C)
        override this.modOp               = "rem"
        override this.eqOp                = "="
        override this.neqOp               = "/="   // Ada inequality (was "<>", which does not compile: cycle h1)
        // Issue 473 (cycle fe1): Ada compares no Asn1Int with a REAL
        override _.acnExpressionIntToReal sExpression = "adaasn1rtl.Asn1Real (" + sExpression + ")"
        // Asn1Real is Long_Float (x86) or Float (msp430, stm32): 'Base, because GNAT reports a conversion to the same type
        override _.acnExpressionRealOperand realClass sOperand =
            match realClass with
            | Asn1AcnAst.ASN1SCC_REAL | Asn1AcnAst.ASN1SCC_FP64     -> sOperand
            | Asn1AcnAst.ASN1SCC_FP32                               -> "adaasn1rtl.Asn1Real'Base (" + sOperand + ")"
        // Issue 402: every field whose type is not Asn1Int (Asn1UInt, and the -slim Integer_8 .. Unsigned_64 types) is
        // converted to Asn1Int; an Asn1Int field is not (a redundant conversion is a -gnatwr warning)
        override _.acnExpressionIntOperand intClass sOperand =
            match intClass with
            | Asn1AcnAst.ASN1SCC_Int _                                                              -> sOperand
            | Asn1AcnAst.ASN1SCC_Int8 _ | Asn1AcnAst.ASN1SCC_Int16 _ | Asn1AcnAst.ASN1SCC_Int32 _
            | Asn1AcnAst.ASN1SCC_Int64 _ | Asn1AcnAst.ASN1SCC_UInt8 _ | Asn1AcnAst.ASN1SCC_UInt16 _
            | Asn1AcnAst.ASN1SCC_UInt32 _ | Asn1AcnAst.ASN1SCC_UInt64 _ | Asn1AcnAst.ASN1SCC_UInt _ -> sprintf "adaasn1rtl.Asn1Int (%s)" sOperand
        // cycle pw2 (Issue 424): every field whose type is not Asn1UInt is converted to it
        override _.acnExpressionUIntOperand intClass sOperand =
            match intClass with
            | Asn1AcnAst.ASN1SCC_UInt _                                                             -> sOperand
            | Asn1AcnAst.ASN1SCC_Int8 _ | Asn1AcnAst.ASN1SCC_Int16 _ | Asn1AcnAst.ASN1SCC_Int32 _
            | Asn1AcnAst.ASN1SCC_Int64 _ | Asn1AcnAst.ASN1SCC_UInt8 _ | Asn1AcnAst.ASN1SCC_UInt16 _
            | Asn1AcnAst.ASN1SCC_UInt32 _ | Asn1AcnAst.ASN1SCC_UInt64 _ | Asn1AcnAst.ASN1SCC_Int _  -> sprintf "adaasn1rtl.Asn1UInt (%s)" sOperand
        // cycle pw2 (Issue 444): short-circuit like C / Python / Rust / Scala (d /= 0 and 10 / d > 1 raised
        // Constraint_Error for d = 0)
        override this.andOp               = "and then"
        override this.orOp                = "or else"
        override this.initMethod           = InitMethod.Function
        override _.decodingKind = InPlace
        override _.usesWrappedOptional = false
        override _.amberDecodePrefix = "&"
        override this.castExpression (sExp:string) (sCastType:string) = sprintf "%s(%s)" sCastType sExp
        override this.createSingleLineComment (sText:string) = sprintf "--%s" sText

        override _.SpecNameSuffix = ""
        override _.SpecExtension = "ads"
        override _.BodyExtension = "adb"
        override _.Keywords  = CommonTypes.ada_keywords
        override _.isCaseSensitive = false


        override _.doubleValueToString (v:double) =
            match v with
            | System.Double.PositiveInfinity  -> "adaasn1rtl.encoding.PLUS_INFINITY"
            | System.Double.NegativeInfinity  -> "adaasn1rtl.encoding.MINUS_INFINITY"
            | _                               -> v.ToString(FsUtils.doubleParseString, System.Globalization.NumberFormatInfo.InvariantInfo)
        override _.intValueToString (i:BigInteger) _ = i.ToString()
        override _.asn1SccIntValueToString (i: BigInteger) _ = i.ToString()
        override _.initializeString (asciiCode:BigInteger option) stringSize = 
            match asciiCode with
            | Some ac -> sprintf "(1 .. %d => '%c', %d => adaasn1rtl.NUL)" (stringSize) (char (int ac)) (stringSize+1)
            | None ->   sprintf "(others => adaasn1rtl.NUL)"
        // cycle i231a: a string subtype that shares a longer typedef (String (1 .. capacity + 1)) fills only its own
        // characters; the rest of the array is NUL
        override this.initializeStringOfLength (asciiCode:BigInteger) (length:int) (capacity:int) =
            match length with
            | 0                         -> this.initializeString None length
            | _ when length < capacity  -> sprintf "(1 .. %d => '%c', others => adaasn1rtl.NUL)" length (char (int asciiCode))
            | _                         -> this.initializeString (Some asciiCode) length
        override _.initValueModel = InitValuesTheValidatorAccepts
        override _.validatorStringLiteralNul = WholeLiteral
        // cycle i256: Asn1Real is the board's (ADA_RTL2/boards: x86 Long_Float, stm32 / msp430 Float), whatever
        // -fpWordSize; a literal is converted to it, so on a Float board value and bounds are both rounded
        // (round 3) -slim declares Standard.Float / Standard.Long_Float by the ACN IEEE 754 encoding, whatever the board
        override _.initRealChecks args cls =
            match cls with
            | Asn1AcnAst.ASN1SCC_FP32   -> [RealCheckFloatValueAndBounds]
            | Asn1AcnAst.ASN1SCC_FP64   -> [RealCheckDouble]
            | Asn1AcnAst.ASN1SCC_REAL   ->
                match args.target with
                | None | Some X86               -> [RealCheckDouble]
                | Some Stm32 | Some Msp430      -> [RealCheckFloatValueAndBounds]
                | Some AllBoards                -> [RealCheckDouble; RealCheckFloatValueAndBounds]
        // Asn1UInt of the board (ADA_RTL2/boards: x86 / stm32 64 bits, msp430 32 bits; all boards: the narrowest), not
        // the word size; adaasn1rtl.ObjectIdentifier_isValid: the second arc under arc 2 at most Asn1UInt'Last - 80
        override _.validatorOidArcLimits args =
            let nBits =
                match args.target with
                | None | Some X86 | Some Stm32      -> 64
                | Some Msp430 | Some AllBoards      -> 32
            let nMax = BigInteger.Pow(2I, nBits) - 1I
            (nMax, nMax - 80I)
        override _.padStringConstant literal length capacity =
            match length < capacity with
            | true  -> sprintf "%s & (%d .. %d => adaasn1rtl.NUL)" literal (length + 2) (capacity + 1)
            | false -> literal
        override _.escapeStringLiteral (s:string) =
            s |> Seq.map(fun c ->
                match c with
                | '"' -> "\"\""
                | c when Char.IsControl c -> sprintf "\" & Character'Val(%d) & \"" (int c)
                | c   -> string c) |> String.concat ""
        override _.charLiteral (c:char) =
            match c with
            | c when Char.IsControl c -> sprintf "Character'Val(%d)" (int c)
            | c -> sprintf "'%c'" c

        override _.quoteStringLiteral (s:string) = s.IDQ

        override _.supportsInitExpressions = true

        override this.getPointer (sel: AccessPath) = sel.joined this

        override this.getValue (sel: AccessPath) = sel.joined this
        override this.getValueUnchecked (sel: AccessPath) _ = this.getValue sel
        override this.getPointerUnchecked (sel: AccessPath) _ = this.getPointer sel
        override this.joinSelectionUnchecked (sel: AccessPath) _ = sel.joined this
        override this.getAccess (sel: AccessPath) = "."

        override this.getAccess2 (acc: AccessStep) = getAccess2_a acc

        override this.getPtrPrefix _ = ""

        override this.getPtrSuffix _ = ""

        override this.getStar _ = ""

        override this.getArrayItem (sel: AccessPath) (idx:string) (childTypeIsString: bool) =
            (sel.appendSelection "Data" ArrayElem false).append (ArrayAccess (idx, if childTypeIsString then ArrayElem else ByValue))

        override this.choiceIDForNone (typeIdsSet:Map<string,int>) (id:ReferenceToType) =
            let prefix = ToC ((id.AcnAbsPath.Tail |> Seq.StrJoin("_")).Replace("#","elm"))
            prefix + "_NONE"


        override this.getNamedItemBackendName (_:TypeDefinitionOrReference option) (itemsUnit:string option) (nm:Asn1AcnAst.NamedItem) =
            // the literals belong to the package of the type that lists them, not to the package of a subtype between the two
            match itemsUnit with
            | Some unit -> unit + "." + nm.ada_name
            | None      -> ToC nm.ada_name

        override this.setNamedItemBackendName0 (nm:Asn1Ast.NamedItem) (newValue:string) : Asn1Ast.NamedItem =
            {nm with ada_name = newValue}
        override this.getNamedItemBackendName0 (nm:Asn1Ast.NamedItem)  = nm.ada_name

        override this.getNamedItemBackendName2 (defModule:string) (curProgramUnitName:string) (itm:Asn1AcnAst.NamedItem) =

            match (ToC defModule) = ToC curProgramUnitName with
            | true  -> ToC itm.ada_name
            | false -> ((ToC defModule) + "." + (ToC itm.ada_name))


        override this.Length exp sAcc =
            isvalid_a.ArrayLen exp sAcc

        override this.typeDef (ptd:Map<ProgrammingLanguage, FE_PrimitiveTypeDefinition>) = ptd.[Ada]
        override this.definitionOrRef (d:Map<ProgrammingLanguage, TypeDefinitionOrReference>) = d.[Ada]
        override this.getTypeDefinition (td:Map<ProgrammingLanguage, FE_TypeDefinition>) = td.[Ada]
        override this.getEnumTypeDefinition (td:Map<ProgrammingLanguage, FE_EnumeratedTypeDefinition>) = td.[Ada]
        override this.getStrTypeDefinition (td:Map<ProgrammingLanguage, FE_StringTypeDefinition>) = td.[Ada]
        override this.getChoiceTypeDefinition (td:Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>) = td.[Ada]
        override this.getSequenceTypeDefinition (td:Map<ProgrammingLanguage, FE_SequenceTypeDefinition>) = td.[Ada]
        override this.getSizeableTypeDefinition (td:Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) = td.[Ada]

        override _.getValueAssignmentName (vas: ValueAssignment) = vas.ada_name

        override _.getChildInfoName (ch:Asn1Ast.ChildInfo)  = ch.ada_name
        override _.setChildInfoName (ch:Asn1Ast.ChildInfo) (newValue:string) = {ch with ada_name = newValue}

        override this.getAsn1ChildBackendName (ch:Asn1Child) = ch._ada_name
        override this.getAsn1ChChildBackendName (ch:ChChildInfo) = ch._ada_name
        override this.getAsn1ChildBackendName0 (ch:Asn1AcnAst.Asn1Child) = ch._ada_name
        override this.getAsn1ChChildBackendName0 (ch:Asn1AcnAst.ChChildInfo) = ch._ada_name
        override _.getChoiceChildPresentWhenName (ch:Asn1AcnAst.Choice ) (c:Asn1AcnAst.ChChildInfo) (_currentModule:string) : string =
            (ToC c.present_when_name) + "_PRESENT"

        override this.getRtlFiles  (encodings:Asn1Encoding list) (arrsTypeAssignments :string list) =
            let uperRtl = match encodings |> Seq.exists(fun e -> e = UPER || e = ACN) with true -> ["adaasn1rtl.encoding.uper"] | false -> []
            let acnRtl =
                match arrsTypeAssignments |> Seq.exists(fun s -> s.Contains "adaasn1rtl.encoding.acn") with true -> ["adaasn1rtl.encoding.acn"] | false -> []
            let xerRtl = match encodings |> Seq.exists(fun e -> e = XER) with true -> ["adaasn1rtl.encoding.xer"] | false -> []

            // adaasn1rtl.encoding is made visible by .uper / .xer (a child unit's with names its parent; every encoding
            // flag selects one of them), so it is not with-ed with a flag. Without any flag a body may still call it:
            // the alphabet check of a FROM constraint calls adaasn1rtl.encoding.stringContainsChar (Issue 369), so the
            // with follows what the body calls. Decided by the flags, not by the .acn text detection above (a string
            // value naming that unit must not suppress the parent). Prefix match: every adaasn1rtl.encoding call is
            // covered (the C side, LangGeneric_c.encodingRtlFuncsCalledWithoutEncoding_c, is a name list).
            let encRtl =
                match encodings with
                | [] ->
                    match arrsTypeAssignments |> List.exists (fun s -> s.Contains (encodingRtlUnit_a + ".")) with
                    | true  -> [encodingRtlUnit_a]
                    | false -> []
                | _ -> []
            encRtl@uperRtl@acnRtl@xerRtl |> List.distinct

        override this.getSeqChildIsPresent (sel: AccessPath) (childName:string) =
            sprintf "%s%sexist.%s = 1" (sel.joined this) (this.getAccess sel) childName

        override this.getSeqChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) (childIsOptional: bool) =
            sel.appendSelection childName (if childTypeIsString then ArrayElem else ByValue) childIsOptional

        override this.getChChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) : AccessPath =
            sel.appendSelection childName (if childTypeIsString then ArrayElem else ByValue) false

        override this.presentWhenName (defOrRef:TypeDefinitionOrReference option) (ch:ChChildInfo) : string =
            match defOrRef with
            | Some (ReferenceToExistingDefinition r) when r.programUnit.IsSome -> r.programUnit.Value + "." + ((ToC ch._present_when_name_private) + "_PRESENT")
            | _       -> (ToC ch._present_when_name_private) + "_PRESENT"
        override this.presentWhenName0 (defOrRef:TypeDefinitionOrReference option) (ch:Asn1AcnAst.ChChildInfo) : string =
            match defOrRef with
            | Some (ReferenceToExistingDefinition r) when r.programUnit.IsSome -> r.programUnit.Value + "." + ((ToC ch.present_when_name) + "_PRESENT")
            | _       -> (ToC ch.present_when_name) + "_PRESENT"
        override this.getParamTypeSuffix (t:Asn1AcnAst.Asn1Type) (suf:string) (c:Codec) : CodegenScope =
            {CodegenScope.modName = t.id.ModName; accessPath = AccessPath.emptyPath ("val" + suf) ByValue}

        override this.getLocalVariableDeclaration (lv:LocalVariable) : string  =
            match lv with
            | SequenceOfIndex (i,None)                  -> sprintf "i%d:Integer;" i
            | SequenceOfIndex (i,Some iv)               -> sprintf "i%d:Integer:=%s;" i iv
            | IntegerLocalVariable (name,None)          -> sprintf "%s:Integer;" name
            | IntegerLocalVariable (name,Some iv)       -> sprintf "%s:Integer:=%s;" name iv
            | Asn1SIntLocalVariable (name,None)         -> sprintf "%s:adaasn1rtl.Asn1Int;" name
            | Asn1SIntLocalVariable (name,Some iv)      -> sprintf "%s:adaasn1rtl.Asn1Int:=%s;" name iv
            | Asn1UIntLocalVariable (name,None)         -> sprintf "%s:adaasn1rtl.Asn1UInt;" name
            | Asn1UIntLocalVariable (name,Some iv)      -> sprintf "%s:adaasn1rtl.Asn1UInt:=%s;" name iv
            | FlagLocalVariable (name,None)             -> sprintf "%s:adaasn1rtl.BIT;" name
            | FlagLocalVariable (name,Some iv)          -> sprintf "%s:adaasn1rtl.BIT:=%s;" name iv
            | BooleanLocalVariable (name,None)          -> sprintf "%s:Boolean;" name
            // the <name>_is_initialized flags of ACN determinants (AcnSequence, AcnDependencies): where every path sets
            // the flag before it is read, gnatprove reports the initial value as having no effect (coverage step 10c,
            // the SPARK check treats warnings as errors); same local pragma as `ret` in the Equal functions
            | BooleanLocalVariable (name,Some iv)       ->
                sprintf "pragma Warnings (Off, \"initialization of \"\"%s\"\" has no effect\");\n%s:Boolean:=%s;\npragma Warnings (On, \"initialization of \"\"%s\"\" has no effect\");" name name iv name
            | AcnInsertedChild(name, vartype, initVal)  -> sprintf "%s:%s;" name vartype
            | GenericLocalVariable lv                   ->
                match lv.initExp with
                | Some initExp  -> sprintf "%s : %s := %s;" lv.name lv.varType  initExp
                | None          -> sprintf "%s : %s;" lv.name lv.varType

        override this.getLongTypedefName (tdr:TypeDefinitionOrReference) : string =
            match tdr with
            | TypeDefinition  td -> td.typedefName
            | ReferenceToExistingDefinition ref ->
                match ref.programUnit with
                | Some pu -> pu + "." + ref.typedefName
                | None    -> ref.typedefName

        override this.decodeEmptySeq p = Some (uper_a.decode_empty_sequence_emptySeq p)
        override this.decode_nullType p = Some (uper_a.decode_nullType p)



        override this.getParamValue  (t:Asn1AcnAst.Asn1Type) (sel: AccessPath)  (c:Codec) =
            sel.joined this

        override this.toHex n = sprintf "16#%x#" n

        override this.bitStringValueToByteArray (v : BitStringValue) =
            match CommonTypes.bitStringAlignment with
            | true  -> FsUtils.bitStringValueToByteArray (StringLoc.ByValue v)   // whole bytes, MSB-first, as C
            | false -> v.ToCharArray() |> Array.map(fun c -> if c = '0' then 0uy else 1uy)

        override this.uper =
            {
                Uper_parts.createLv = (fun name -> IntegerLocalVariable(name,None))
                requires_sBlockIndex  = false
                requires_sBLJ = true
                requires_charIndex = true
                requires_IA5String_i = false
                count_var            = IntegerLocalVariable ("nStringLength", None)
                requires_presenceBit = false
                catd                 = false
                //createBitStringFunction = createBitStringFunction_funcBody_Ada
                seqof_lv              =
                  (fun id minSize maxSize ->
                    if maxSize >= 65536I && maxSize = minSize then
                        []
                    else
                        [SequenceOfIndex (id.SequenceOfLevel + 1, None)])
                exprMethodCall        = fun _ _ -> ""
            }
        override this.acn =
            {
                Acn_parts.null_valIsUnReferenced = false
                checkBitPatternPresentResult = false
                getAcnContainingByLocVars =
                    fun  sReqBytesForUperEncoding ->
                        [
                            GenericLocalVariable {GenericLocalVariable.name = "tmpBs"; varType = "adaasn1rtl.encoding.BitStream"; arrSize = None; isStatic = false;initExp = Some (sprintf "adaasn1rtl.encoding.BitStream_init(%s)" sReqBytesForUperEncoding)}
                        ]
                getAcnDepSizeDeterminantLocVars =
                    fun  sReqBytesForUperEncoding ->
                        [
                            GenericLocalVariable {GenericLocalVariable.name = "tmpBs"; varType = "adaasn1rtl.encoding.BitStream"; arrSize = None; isStatic = false;initExp = Some (sprintf "adaasn1rtl.encoding.BitStream_init(%s)" sReqBytesForUperEncoding)}
                        ]
                createLocalVariableEnum =
                    (fun rtlIntType -> GenericLocalVariable {GenericLocalVariable.name = "intVal"; varType= rtlIntType; arrSize= None; isStatic = false; initExp=None })
                choice_handle_always_absent_child = true
                choice_requires_tmp_decoding = false
          }
        override this.init =
            {
                Initialize_parts.zeroIA5String_localVars    = fun ii -> [SequenceOfIndex (ii, None)]
                zeroOctetString_localVars                   = fun ii -> [SequenceOfIndex (ii, None)]
                zeroBitString_localVars                     = fun ii -> [SequenceOfIndex (ii, None)]
                choiceComponentTempInit                     = false
                initMethSuffix                              = fun _ -> ""
            }

        override this.atc =
            {
                Atc_parts.uperPrefix = "UPER_"
                acnPrefix            = "ACN_"
                xerPrefix            = "XER_"
                berPrefix            = "BER_"
            }

        override _.getBoardNames (target:Targets option) =
            match target with
            | None              -> ["x86"]  //default board
            | Some X86          -> ["x86"]
            | Some Stm32        -> ["stm32"]
            | Some Msp430       -> ["msp430"]
            | Some AllBoards    -> ["x86";"stm32";"msp430"]

        override this.getBoardDirs (target:Targets option) =
            let boardsDirName = match target with None -> "" | Some _ -> "boards"
            this.getBoardNames target |> List.map(fun s -> Path.Combine(boardsDirName , s))


        override this.CreateMakeFile (r:AstRoot)  (di:DirInfo) =
            let boardNames = this.getBoardNames r.args.target
            let writeBoard boardName =
                let mods = aux_a.rtlModuleName()::(r.programUnits |> List.map(fun pu -> pu.name.ToLower() ))
                let content = aux_a.PrintMakeFile boardName (sprintf "asn1_%s.gpr" boardName) mods
                let fileName = if boardNames.Length = 1 || boardName = "x86" then "Makefile" else ("Makefile." + boardName)
                let outFileName = Path.Combine(di.rootDir, fileName)
                File.WriteAllText(outFileName, content.Replace("\r",""))
            this.getBoardNames r.args.target |> List.iter writeBoard

        override this.getDirInfo (target:Targets option) rootDir =
            match target with
            | None -> {rootDir = rootDir; srcDir=rootDir;asn1rtlDir=rootDir;boardsDir=rootDir}
            | Some _   ->
                {
                    rootDir = rootDir;
                    srcDir=Path.Combine(rootDir, "src");
                    asn1rtlDir=Path.Combine(rootDir, "asn1rtl");
                    boardsDir=Path.Combine(rootDir, "boards")
                }

        override this.getTopLevelDirs (target:Targets option) =
            match target with
            | None -> []
            | Some _   -> ["src"; "asn1rtl"; "boards"]

        override _.CreateAuxFiles (r:AstRoot)  (di:DirInfo) (arrsSrcTstFiles : string list, arrsHdrTstFiles:string list) (_generatedContent:string) =
            ()

        override _.legacyContainingSiteFunctions = true

        override this.getDeferredDetFunctions (acnType: Asn1AcnAst.AcnInsertedType) : DetFunctionNames option =
            let q n = "adaasn1rtl.encoding.acn." + n
            let mapIntEncoding (enc: Asn1AcnAst.IntEncodingClass) : DetFunctionNames option =
                match enc with
                | Asn1AcnAst.PositiveInteger_ConstSize_8                -> Some (q "Acn_InitDet_U8",     q "Acn_PatchDet_U8", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_16    -> Some (q "Acn_InitDet_U16_BE", q "Acn_PatchDet_U16_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_32    -> Some (q "Acn_InitDet_U32_BE", q "Acn_PatchDet_U32_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_big_endian_64    -> Some (q "Acn_InitDet_U64_BE", q "Acn_PatchDet_U64_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_16 -> Some (q "Acn_InitDet_U16_LE", q "Acn_PatchDet_U16_LE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_32 -> Some (q "Acn_InitDet_U32_LE", q "Acn_PatchDet_U32_LE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize_little_endian_64 -> Some (q "Acn_InitDet_U64_LE", q "Acn_PatchDet_U64_LE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_8                 -> Some (q "Acn_InitDet_I8",     q "Acn_PatchDet_I8", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_16     -> Some (q "Acn_InitDet_I16_BE", q "Acn_PatchDet_I16_BE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_32     -> Some (q "Acn_InitDet_I32_BE", q "Acn_PatchDet_I32_BE", None, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_big_endian_64     -> Some (q "Acn_InitDet_I64_BE", q "Acn_PatchDet_I64_BE", None, 0I)
                | Asn1AcnAst.PositiveInteger_ConstSize nBits            -> Some (q "Acn_InitDet_ConstSize", q "Acn_PatchDet_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize nBits             -> Some (q "Acn_InitDet_TwosComplement_ConstSize", q "Acn_PatchDet_TwosComplement_ConstSize", Some nBits, 0I)
                // q/issues.md Issue 470 (cycle dp1): the field's own encoder writes the bits reserved
                | Asn1AcnAst.BCD_ConstSize nBits                        -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_BCD_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.ASCII_UINT_ConstSize nBits                 -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_UInt_ASCII_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.ASCII_ConstSize nBits                      -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_Int_ASCII_ConstSize", Some nBits, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_16  -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_TwosComplement_LE", Some 16I, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_32  -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_TwosComplement_LE", Some 32I, 0I)
                | Asn1AcnAst.TwosComplement_ConstSize_little_endian_64  -> Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_TwosComplement_LE", Some 64I, 0I)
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
                    Some (q "Acn_InitDet_ConstSize", q "Acn_PatchDet_ConstSize", Some ai.acnMinSizeInBits, uperMinOffset)
                | _ -> mapIntEncoding ai.acnEncodingClass
            | Asn1AcnAst.AcnInsertedType.AcnBoolean bln ->
                match bln.acnProperties.encodingPattern with
                | None -> Some (q "Acn_InitDet_BOOL1", q "Acn_PatchDet_BOOL1", None, 0I)
                | Some pattern when pattern.isUperLike -> Some (q "Acn_InitDet_BOOL1", q "Acn_PatchDet_BOOL1", None, 0I)
                // q/issues.md Issue 65: the pattern's bits, written as an integer of their length (the PatchDet value is
                // the true- or false-pattern, DAstACNDeferred.patchDetWireValue); up to 32 bits (Asn1UInt on every board)
                | Some pattern when pattern.bitValLength <= 32 -> Some (q "Acn_InitDet_ConstSize", q "Acn_PatchDet_ConstSize", Some (BigInteger pattern.bitValLength), 0I)
                | Some _ -> None
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm ->
                match enm.enumerated.acnEncodingClass with
                | Asn1AcnAst.Integer_uPER ->
                    // uPER constrained whole number over the encoded values: the item
                    // indexes, or the item values with encode-values (offset = min).
                    let values = enm.enumerated.items |> List.map (fun itm -> itm.acnEncodeValue)
                    let minVal, maxVal = (if values.IsEmpty then 0I else List.min values), (if values.IsEmpty then 0I else List.max values)
                    let nBits = GetNumberOfBitsForNonNegativeInteger (maxVal - minVal)
                    Some (q "Acn_InitDet_ConstSize", q "Acn_PatchDet_ConstSize", Some nBits, minVal)
                | enc -> mapIntEncoding enc
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String ref ->
                let nChars = ref.str.maxSize.acn
                match Asn1AcnAstUtilFunctions.deferredStringEncoding ref.str with
                // q/issues.md Issue 306: written from the encodings of the field's values (the width is the field's, from
                // AcnExternalField.deferredStringBitsField: no width here, so a site that does not handle the class
                // fails to build instead of writing the 7-bit form)
                | Asn1AcnAstUtilFunctions.DeferredStringBits _ ->
                    Some (q "Acn_InitDet_Bits", q "Acn_PatchDet_Bits", None, 0I)
                | Asn1AcnAstUtilFunctions.DeferredStringFixSize7
                | Asn1AcnAstUtilFunctions.DeferredStringUnsupported ->
                    Some (q "Acn_InitDet_IA5String_FixSize", q "Acn_PatchDet_IA5String_FixSize", Some nChars, 0I)
            | _ -> None

        // q/issues.md Issue 460 (cycle ad1): Asn1UInt is modular (2^64 on x86, 2^32 on msp430): a negative number n is
        // Asn1UInt'Last - (-n - 1), a static expression of every board (case labels need one; Asn1UInt (-1) does not
        // compile, adaasn1rtl.encoding.To_UInt is not static). To_Int of it gives n back (the RTL PatchDet Pre).
        override _.acnDetValueLiteral (_: DetLiteralUse) (n: BigInteger) =
            match n.Sign with
            | -1 when n = -1I -> "adaasn1rtl.Asn1UInt'Last"
            | -1              -> sprintf "adaasn1rtl.Asn1UInt'Last - %s" ((-n - 1I).ToString())
            | _               -> n.ToString()
        override _.acnDetNegativeLiteral = DetNegativeAsUnsignedValue
        // ADA_RTL2/boards: Asn1UInt has 64 bits on x86 / stm32, 32 on msp430. All boards: not the narrowest board, a decode
        // bound below what a board reads rejects valid streams there
        override _.boardMaxUnsigned args =
            match args.target with
            | None | Some X86 | Some Stm32 | Some AllBoards -> None
            | Some Msp430                                   -> Some (BigInteger.Pow (2I, 32) - 1I)
        override this.computeDeferredFallbackValue (acnType: Asn1AcnAst.AcnInsertedType) (uperMinOffset: BigInteger) : string =
            match acnType with
            | Asn1AcnAst.AcnInsertedType.AcnInteger ai ->
                // the wire value of the field's default (Issues 123 / 142, rule R2: 0 if in range, else the bound nearest
                // 0): the default less the offset of a uPER-encoded field (PatchDet writes its argument as is, >= 0). A
                // range holding no value >= 0 (a two's complement field read by a CHOICE present-when with negative ACN
                // constants) writes its negative default as the ref's unsigned value, as legacy (q/issues.md Issue 460,
                // cycle ad1 review F2; before: 0, which the decoder of such a range rejects)
                let wire = Asn1AcnAstUtilFunctions.acnIntegerDefaultValue ai - uperMinOffset
                this.acnDetValueLiteral DetAssigned wire
            | Asn1AcnAst.AcnInsertedType.AcnBoolean _ -> "0"
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToEnumerated enm ->
                // Ada is strictly typed: Asn1UInt(<enum_literal>) is illegal.
                // Use the enum's ACN-encoded integer value so the cast in the
                // fallback PatchDet macro becomes Asn1UInt(<n>) — valid Ada.
                // The wire value: PatchDet writes its argument as is.
                match enm.enumerated.items with
                | firstItem :: _ -> this.acnDetValueLiteral DetAssigned (firstItem.acnEncodeValue - uperMinOffset)
                | [] -> "0"
            // q/issues.md Issue 306 (Q2): the fixed-size 7-bit class writes nChars spaces, as C (its RTL pads "" with
            // spaces); Acn_PatchDet_IA5String_FixSize requires strVal'Length >= nChars (Ada raised CONSTRAINT_ERROR on "").
            // The other classes write their first value (DAstACNDeferred), not this text.
            | Asn1AcnAst.AcnInsertedType.AcnReferenceToIA5String ref -> sprintf "String'(1 .. %O => ' ')" ref.str.maxSize.acn
            | _ -> "0"

        override _.wrapDeferredSpecBody body =
            // Suppress benign diagnostics around closure-converted spec
            // functions that surface only on this branch:
            //   * "is not referenced": a spec function nobody calls (its
            //     public wrapper, e.g. PDU_hdr_ACN_Encode, is no longer
            //     emitted since coverage step 13a: callers invoke `_aux`).
            //   * "not assigned a value": `val` is `out` for Headers whose
            //     only Asn1 child is a NULL-pattern, never written.
            //   * "redundant" / "previous choices cover all values": the
            //     deferred backend emits a `when others => 0` fallback in
            //     case-expressions over CHOICE discriminators that are
            //     exhaustively covered by the kind enum.
            // Without these, -gnatwae fails the build.  The patterns target
            // exactly these warning families; legitimate warnings inside the
            // body are not suppressed.
            "pragma Warnings (Off, \"*is not referenced*\");\n"
            + "pragma Warnings (Off, \"*not assigned a value*\");\n"
            + "pragma Warnings (Off, \"*redundant*\");\n"
            + "pragma Warnings (Off, \"*previous choices cover all values*\");\n"
            + body
            + "\npragma Warnings (On, \"*previous choices cover all values*\");"
            + "\npragma Warnings (On, \"*redundant*\");"
            + "\npragma Warnings (On, \"*not assigned a value*\");"
            + "\npragma Warnings (On, \"*is not referenced*\");"

        override _.atcEmitsInvalidStreamTests = true
        override _.realInfinityPackages = ["adaasn1rtl.encoding"]
        override _.atcInvalidStreamPackages = ["adaasn1rtl.encoding.uper"; "adaasn1rtl.encoding.acn"]
        // No truncation: a short stream violates the precondition of every Ada decoder
        // (Current_Bit_Pos + <T>_REQUIRED_BITS_FOR_..._ENCODING <= Size_In_Bytes * 8), it is not a test.
        // A live 'size deduced' PDU is decoded with the view ending at the encoded length (End_Bit_Pos, buffer of
        // the size the precondition requires); its sweep also shortens the view by 1 .. 8 bits (coverage step 14i).
        override _.atcDecodeSweep _ = CorruptionSweep
        // The precondition of every Ada decoder guarantees a full-size stream: reads cannot fail.
        override _.decodeReadFailureModel = ReadsCannotFail
        // Issue 106: fail at the dependent when the holder of its determinant field is absent
        override _.decodeFailsWhenHolderAbsent = true
        override _.encodeFailsWhenHolderAbsent = true
        // Issue 107: the AcnInsertedFieldRef of the RTL tracks whether its field is in the stream
        override _.deferredRefTracksStream = true
        // q/issues.md Issue 306: deferred IA5String determinants by class (Acn_InitDet / PatchDet_Bits)
        override _.deferredStringByClass = true
        // Ranged subtypes (INTEGER, SIZE lengths) and enumerations: a value cannot violate those constraints.
        override _.typedefConstraintModel = TypedefsEnforceRanges
        // The discriminant of a CHOICE is an enumeration of its alternatives (coverage step 14i).
        override _.choiceSelectorHoldsOnlyAlternatives = true
        override _.equalOmitsDataLessComponent = true
        // cycle i174 round 2: the second operand of a union of validation statements starts from ret.Success = True
        override _.unionRestartsStatementOperand = true
        override _.acnDeterminantFlagModel = FlagMaybeUninitialized
        // An encoder does not call an IsConstraintValid that cannot fail (coverage step 12a).
        override _.encoderValidationModel = EncodersSkipAlwaysValidPrimitives
        // coverage step 14q (Q6 b): the determinant of several sources from one that is always set
        override _.multiAcnUpdateFromAlwaysSetSource = true
        // Issue 105: the determinant of several sources takes its default value when no source is set
        override _.multiAcnUpdateDefaultWhenNoSource = true
        // coverage step 14q (Q3 b): <X>_Encode_Body_aux, called by the encoders of the same package after their validation
        override _.encoderBodySplit = true
        // cycle g101-a: encoder arms of values the entry validation rejects carry ASN1SCC-COV-012 (Language.fs)
        override _.encoderArmsRejectedByEntryValidation = true
        // cycle g101-c: result checks after a body whose last write is a proved success carry ASN1SCC-COV-013 (Language.fs)
        override _.exemptsJoinsAfterProvedEnd = true
        // cycle b4a (kappa-P): validator Posts, _aux "valid => success" conjuncts, body validity Pres
        override _.validatorPostconditions = true
        // cycle 15t-b2: contracts on --acn-v2 specialised encoders (Language.fs)
        override _.specialisedEncoderContracts = true
        // What the Ada encode templates write to result (coverage step 12b; gnatprove checks the assertions).
        override _.encodeTemplateOutcome t =
            match t with
            | EncRtlWritesOnly | EncPresenceBits | EncEnumerated | EncOctetStringFixedSize | EncOctetStringNoLength | EncBitStringFixedSize
            | EncStringFixedSize | EncSequenceOfFixedSize                           -> EncodeOutcome.noWrite
            // Issue 184: result := (False, <code>) for a valid extension addition above the signed maximum
            | EncIntExtensionAboveSignedMax                                         -> {canFail = true; writes = SometimesWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // BitStream_EncodeContainingOctets / Bits: procedures without result (coverage step 14p)
            | EncContainingUper                                                     -> EncodeOutcome.noWrite
            // the fragmentation writes no result; since coverage step 14p its fixed-size blocks are joined by what an element
            // does (DAstUPer.handleFixedSizeFragmentation), so no check reads result before anything writes it
            | EncFragmentation                                                      -> EncodeOutcome.noWrite
            // since coverage step 14i the ACN external-field / null-terminated / deduced loops state
            // pragma Loop_Invariant (result.Success) after an element that cannot fail, as the uPER loops do
            | EncSequenceOfOtherLoop | EncLoopWithoutInvariant                      -> EncodeOutcome.noWrite
            // coverage step 14q (Q3 a): pragma Assume (Integer'(Length) in min .. max), the string's size likewise: the
            // validation at the entry of the encoder checked it (every Ada _aux validates its value unless that cannot fail)
            // (cycle 15t-b2, review F4: a part under that Assume is "assumed": no new Post => result.Success rests on it,
            // EncodeOutcome.normalise keeps master's outcome where it is newly cannot-fail)
            | EncOctetStringVarSize LengthChecked | EncBitStringVarSize LengthChecked | EncStringVarSize
            | EncSequenceOfVarSize LengthChecked                                    -> {EncodeOutcome.noWrite with assumed = true}
            // the Length subtype of the typedef holds that range: a pragma Assert instead of the check (coverage step 14b2)
            | EncOctetStringVarSize LengthEnforcedByTypedef | EncBitStringVarSize LengthEnforcedByTypedef
            | EncSequenceOfVarSize LengthEnforcedByTypedef                          -> EncodeOutcome.noWrite
            // Issue 475: result := (Success => <range of f_encode(v)>, ...) on both arms, the RTL write when within it
            | EncMappedIntWrite
            | EncPresentWhenCheck | EncDeferredPatch PatchChecked | EncChoiceAbsentArm -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // <PatchDet>(..., result); pragma Assume (result.Success): the only / first patch of each field (13b / 14d)
            // (cycle 15t-b2: assumed, a part that rests on that Assume)
            | EncDeferredPatch PatchUnchecked                                       -> {canFail = false; writes = AlwaysWrites; callee = None; assumed = true; canFailMaster = false; provedEnd = None}
            // cycle 15t-b2: pragma Assert (result.Success): the encoder's Pre states each patched ref is not set
            | EncDeferredPatch PatchProved                                          -> {canFail = false; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = false; provedEnd = None}
            // if result.Success then ... <PatchDet>(..., result) after the body of the region (q/issues.md Issue 63)
            | EncContainingDeferredWrapper PatchChecked                             -> {canFail = true; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            // ... the same with the only / first patch of the size field and pragma Assume (step 14e, E3)
            | EncContainingDeferredWrapper PatchUnchecked                           -> {canFail = false; writes = ReadsFirst; callee = None; assumed = true; canFailMaster = false; provedEnd = None}
            | EncContainingDeferredWrapper PatchProved                              -> {canFail = false; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = false; provedEnd = None}
            // <PatchDet>(..., result) after a body that cannot fail, checked or with pragma Assume (coverage step 14q)
            | EncContainingRegionEnd PatchChecked                                   -> {canFail = true; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
            | EncContainingRegionEnd PatchUnchecked                                 -> {canFail = false; writes = AlwaysWrites; callee = None; assumed = true; canFailMaster = false; provedEnd = None}
            | EncContainingRegionEnd PatchProved                                    -> {canFail = false; writes = AlwaysWrites; callee = None; assumed = false; canFailMaster = false; provedEnd = None}
            // pragma Assume (nStringLength in min .. max): checked at the entry of the encoder (coverage step 14q, Q3 a)
            | EncStringVarSizeUper                                                  -> {EncodeOutcome.noWrite with assumed = true}
            // an exhaustive case over the selector: no default arm
            | EncChoiceDefaultArm                                                   -> EncodeOutcome.noWrite
            // determinant updates (coverage step 12c): assignments; an exhaustive case over the CHOICE selector
            | EncDeterminantAssign | EncDeterminantSwitch                           -> EncodeOutcome.noWrite
            // pragma Assume (<v> <= max): the string's SIZE, checked at the entry of the encoder (coverage step 14q, Q3 a)
            | EncDeterminantRangeCheck                                              -> {EncodeOutcome.noWrite with assumed = true}
            // result := (Success => result.Success and <sources agree>, ...)
            | EncDeterminantMulti                                                   -> {canFail = true; writes = ReadsFirst; callee = None; assumed = false; canFailMaster = true; provedEnd = None}
        override _.atcEmitsConstraintViolationTests = true
        override _.atcEmitsEqualityVariantTests = true
        override _.atcBitStringDiffSupported = not CommonTypes.bitStringAlignment
        override _.atcEmptyComparison = EmptyComparisonExpression "True"
        override _.atcSameValueObjects sFilePkg = sFilePkg + ".Tc_Data", sFilePkg + ".Tc_Data2"
        // coverage cycle g101-b: the copied-violation test at a reference node whose CHOICE excludes an alternative
        override _.atcEmitsExcludedAlternativeCopiedTests = true
        override _.atcCopiedElemObject sFilePkg = sFilePkg + ".Elem"
        override _.atcQualifiedTypeName sProgramUnit sTypeName = Some ("Standard." + sProgramUnit + "." + sTypeName)
        // coverage cycle 15i: VR for Ada (selector literals through the declaring package, see activeDiff)
        override _.atcEmitsGuardedValueReplacements = true
        override _.atcEmitsValidityTests = true
        override _.atcEmitsInitValidityTests = true
        override _.atcEmitsEmptiedListTests = true
        override _.atcInitTestCallsChildInits = true
        // Coverage step 14i: the toggles of 14a where the Ada type holds the changed value. The content of a fixed-size
        // OCTET / BIT STRING (Asn1Byte, BIT: modular, `not` gives another element) and of an IA5String (Character) can
        // change; a scalar with one automatic test value is a one-value subtype / enumeration here (its Equal cannot
        // return False). A BIT STRING has a byte toggle when it has at least 8 bits, else its last-bit toggle flips the
        // first element too.
        override this.atcEqualityToggle (toggle:EqualityToggle) (path:AccessPath) =
            let v = path.joined this
            let firstElement = sprintf "%s.Data(%s.Data'First) := not %s.Data(%s.Data'First);" v v v v
            match toggle with
            | ToggleInteger | ToggleReal | ToggleEnumerated -> None
            | ToggleFirstChar   -> Some (sprintf "%s(%s'First) := (if %s(%s'First) = 'A' then 'B' else 'A');" v v v v)
            | ToggleByte _      -> Some firstElement
            | ToggleBit k when k < 8I -> Some firstElement
            | ToggleBit _       -> None

        override this.getChChildIsPresent   (arg:AccessPath) (chParent:string)  (pre_name:string) =
            sprintf "%s%skind %s %s_PRESENT" (arg.joined this) (this.getAccess arg) this.eqOp pre_name

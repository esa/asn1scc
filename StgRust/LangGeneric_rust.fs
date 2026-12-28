module LangGeneric_rust
open CommonTypes
open System.Numerics
open DAst
open FsUtils
open Language
open System.IO
open System

let getAccess_rust (sel: AccessPath) =
    "."  // Rust uses . for all member access, no -> like C

let getAccess2_rust (acc: AccessStep) =
    match acc with
    | ValueAccess (sel, _, _) -> $".{sel}"
    | PointerAccess (sel, _, _) -> $".{sel}"
    | ArrayAccess (ix, _) -> $"[{ix}]"

type LangBasic_rust() =
    inherit ILangBasic()
        override this.cmp (s1:string) (s2:string) = s1 = s2
        override this.isCaseSensitive = true
        override this.keywords = rust_keywords
        override this.isKeyword (token) = rust_keywords.Contains token
        override this.OnTypeNameConflictTryAppendModName = true
        override this.declare_IntegerNoRTL = "", "i64", "INTEGER"
        override this.declare_PosIntegerNoRTL = "", "u64", "INTEGER"
        override this.getRealRtlTypeName   = "", "f64", "REAL"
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
        override this.getNullRtlTypeName  = "", "()", "NULL"
        override this.getBoolRtlTypeName = "","bool","BOOLEAN"


type LangGeneric_rust() =
    inherit ILangGeneric()
        member val TypePrefix = "" with get, set
        override this.isObjectOriented = false
        override this.nullTerminatorByte = Some 0uy

        override _.ArrayStartIndex = 0

        override _.intValueToString (i:BigInteger) (intClass:Asn1AcnAst.IntegerClass) =
            match intClass with
            | Asn1AcnAst.ASN1SCC_Int8     _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int16    _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int32    _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int64    _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_Int      _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt8    _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt16   _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt32   _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt64   _ ->  sprintf "%s" (i.ToString())
            | Asn1AcnAst.ASN1SCC_UInt     _ ->  sprintf "%s" (i.ToString())

        override _.asn1SccIntValueToString (i: BigInteger) _ = i.ToString()
        override _.doubleValueToString (v:double) =
            match v with
            | System.Double.PositiveInfinity  -> "f64::INFINITY"
            | System.Double.NegativeInfinity  -> "f64::NEG_INFINITY"
            | _                               -> v.ToString(FsUtils.doubleParseString, System.Globalization.NumberFormatInfo.InvariantInfo)

        override _.initializeString (asciiCode:BigInteger option) stringSize =
            match asciiCode with
            | Some ac -> sprintf "{ let mut _v: [u8; %d] = [0; %d]; _v[%d] = 0x%X; _v }" (stringSize+1) (stringSize+1) stringSize (int ac)
            | None ->   sprintf "[0; %d]" (stringSize+1)

        override _.supportsInitExpressions = true
        override _.requiresHandlingOfEmptySequences = true
        override _.requiresHandlingOfZeroArrays = true

        /// Rust module names must be valid identifiers: alphanumeric + underscore,
        /// cannot start with a digit.  Hyphens in ASN.1 module names are replaced
        /// with underscores and a leading underscore is added if the name starts
        /// with a digit.
        override _.sanitizeModuleName (name: string) =
            // Rust module names must be valid identifiers: alphanumeric + underscore,
            // cannot start with a digit.  Hyphens in ASN.1 module names are replaced
            // with underscores.  Since isFilenameCaseSensitive=false for Rust,
            // file names are lowercase, so we also lowercase the module name to
            // match the file name and avoid #[path] workarounds.
            let sb = new System.Text.StringBuilder()
            for c in name do
                if System.Char.IsLetterOrDigit(c) || c = '_' then
                    sb.Append(c) |> ignore
                else
                    sb.Append('_') |> ignore
            let result = sb.ToString().ToLower()
            if System.String.IsNullOrEmpty(result) then "_"
            elif System.Char.IsDigit(result.[0]) then "_" + result
            else result


        override this.getPointer (sel: AccessPath) =
            // For Rust, getPointer returns the dereferenced path for ByPointer (top-level
            // &mut parameters) and the raw path for all other selection types.
            // - ByPointer: `*pVal` — correct for decode assignment targets (e.g. `*pVal = val`)
            // - ByValue/ArrayElem: `pVal.child` — correct for decode assignment (e.g. `pVal.child = val`)
            // Call sites that need a reference (`&`, `&mut`) must add the prefix in STG templates.
            let str = sel.joined this
            match sel.selectionType with
            | ByPointer -> $"*{str}"
            | _ -> str

        override this.getValue (sel: AccessPath) =
            let str = sel.joined this
            match sel.selectionType with
            | ByPointer -> $"*{str}"
            | _ -> str

        override this.getValueUnchecked (sel: AccessPath) _ = this.getValue sel
        override this.getPointerUnchecked (sel: AccessPath) _ = this.getPointer sel
        override this.joinSelectionUnchecked (sel: AccessPath) _ = sel.joined this
        override this.getAccess  (sel: AccessPath) = getAccess_rust sel

        override this.getAccess2 (acc: AccessStep) = getAccess2_rust acc
        override this.getPtrPrefix _ = ""

        override this.getPtrSuffix (sel: AccessPath) =
            match sel.selectionType with
            | ByPointer -> ""
            | _ -> ""

        override this.getStar (sel: AccessPath) =
            match sel.selectionType with
            | ByPointer -> ""
            | _ -> ""

        override this.setNamedItemBackendName0 (nm:Asn1Ast.NamedItem) (newValue:string) : Asn1Ast.NamedItem =
            {nm with rust_name = newValue}
        override this.getNamedItemBackendName0 (nm:Asn1Ast.NamedItem)  = nm.rust_name

        override this.getArrayItem (sel: AccessPath) (idx:string) (childTypeIsString: bool) =
            (sel.appendSelection "arr" ArrayElem false).append (ArrayAccess (idx, if childTypeIsString then ArrayElem else ByValue))

        override this.getNamedItemBackendName (defOrRef:TypeDefinitionOrReference option) (_:string option) (nm:Asn1AcnAst.NamedItem) =
            match defOrRef with
            | Some dr -> sprintf "%s::%s" (this.getLongTypedefName dr) (ToC nm.rust_name)
            | None -> ToC nm.rust_name
        override this.getNamedItemBackendName2 (modName:string) (curProgramUnitName:string) (nm:Asn1AcnAst.NamedItem) =
            ToC nm.rust_name
        override this.decodeEmptySeq _ = None
        override this.decode_nullType _ = None

        override this.Length exp sAcc =
            isvalid_rust.ArrayLen exp sAcc

        override this.typeDef (ptd:Map<ProgrammingLanguage, FE_PrimitiveTypeDefinition>) = ptd.[Rust]
        override this.definitionOrRef (d:Map<ProgrammingLanguage, TypeDefinitionOrReference>) = d.[Rust]
        override this.getTypeDefinition (td:Map<ProgrammingLanguage, FE_TypeDefinition>) = td.[Rust]
        override this.getEnumTypeDefinition (td:Map<ProgrammingLanguage, FE_EnumeratedTypeDefinition>) = td.[Rust]
        override this.getStrTypeDefinition (td:Map<ProgrammingLanguage, FE_StringTypeDefinition>) = td.[Rust]
        override this.getChoiceTypeDefinition (td:Map<ProgrammingLanguage, FE_ChoiceTypeDefinition>) = td.[Rust]
        override this.getSequenceTypeDefinition (td:Map<ProgrammingLanguage, FE_SequenceTypeDefinition>) = td.[Rust]
        override this.getSizeableTypeDefinition (td:Map<ProgrammingLanguage, FE_SizeableTypeDefinition>) = td.[Rust]

        override _.getChildInfoName (ch:Asn1Ast.ChildInfo)  = ch.rust_name
        override _.setChildInfoName (ch:Asn1Ast.ChildInfo) (newValue:string) = {ch with rust_name = newValue}
        override this.getAsn1ChildBackendName (ch:Asn1Child) = ch._rust_name
        override this.getAsn1ChChildBackendName (ch:ChChildInfo) = ch._rust_name
        override this.getAsn1ChildBackendName0 (ch:Asn1AcnAst.Asn1Child) = ch._rust_name
        override this.getAsn1ChChildBackendName0 (ch:Asn1AcnAst.ChChildInfo) = ch._rust_name
        override _.getChoiceChildPresentWhenName (ch:Asn1AcnAst.Choice ) (c:Asn1AcnAst.ChChildInfo) (_currentModule:string) : string =
            let name = ToC c.present_when_name
            if name.EndsWith("_PRESENT") then name.Substring(0, name.Length - 8) else name

        override this.getRtlFiles  (encodings:Asn1Encoding list) (_ :string list) =
            // Rust RTL is a single crate (asn1rust); no separate files per encoding.
            // Return empty list — the Rust build uses Cargo, not individual file includes.
            []


        override this.getEmptySequenceInitExpression sTypeDefName = $"{sTypeDefName} {{}}"
        override this.callFuncWithNoArgs () = "()"
        override this.rtlModuleName  = ""
        override this.AssignOperator = "="
        override this.TrueLiteral = "true"
        override this.FalseLiteral = "false"
        override this.emptyStatement = ""
        override this.bitStreamName = "BitStream"
        override this.unaryNotOperator    = "!"
        override this.modOp               = "%"
        override this.eqOp                = "=="
        override this.neqOp               = "!="
        override this.andOp               = "&&"
        override this.orOp                = "||"
        override this.initMethod           = InitMethod.Procedure
        override _.decodingKind = InPlace
        override _.usesWrappedOptional = false
        override _.amberDecodePrefix = "&mut "
        override this.castExpression (sExp:string) (sCastType:string) = sprintf "%s as %s" sExp sCastType
        override this.createSingleLineComment (sText:string) = sprintf "// %s" sText

        override _.SpecNameSuffix = "Def"
        override _.SpecExtension = "rs"
        override _.BodyExtension = "rs"
        override _.Keywords  = CommonTypes.rust_keywords


        override _.getValueAssignmentName (vas: ValueAssignment) = vas.rust_name

        override this.hasModules = true
        override _.usesBooleanPresenceBits = true
        override this.allowsSrcFilesWithNoFunctions = true
        override this.requiresValueAssignmentsInSrcFile = true
        override this.supportsStaticVerification = false

        override this.getSeqChildIsPresent (sel: AccessPath) (childName:string) =
            sprintf "%s%s%s" (sel.joined this) (this.getAccess sel) ("exist." + childName)

        override this.getSeqChild (sel: AccessPath) (childName:string) (childTypeIsString: bool) (childIsOptional: bool) =
            sel.appendSelection childName (if childTypeIsString then ArrayElem else ByValue) childIsOptional

        override this.getChChild (sel: AccessPath) (childName:string) (childTypeIsString: bool): AccessPath =
            AccessPath.emptyPath childName (if childTypeIsString then ArrayElem else ByPointer)

        override this.choiceIDForNone (typeIdsSet:Map<string,int>) (id:ReferenceToType) =
            let prefix = ToC ((id.AcnAbsPath.Tail |> Seq.StrJoin("_")).Replace("#","elem"))
            match typeIdsSet.TryFind prefix with
            | None  -> prefix + "_NONE"
            | Some a when a = 1 -> prefix + "_NONE"
            | Some a            -> ToC ((id.AcnAbsPath |> Seq.StrJoin("_")).Replace("#","elem")) + "_NONE"

        override this.presentWhenName (defOrRef:TypeDefinitionOrReference option) (ch:ChChildInfo) : string =
            ToC ch._present_when_name_private
        override this.presentWhenName0 (defOrRef:TypeDefinitionOrReference option) (ch:Asn1AcnAst.ChChildInfo) : string =
            let name = ToC ch.present_when_name
            if name.EndsWith("_PRESENT") then name.Substring(0, name.Length - 8) else name
        override this.getParamTypeSuffix (t:Asn1AcnAst.Asn1Type) (suf:string) (c:Codec) : CodegenScope =
            let rec getRecvType (kind: Asn1AcnAst.Asn1TypeKind) =
                match kind with
                | Asn1AcnAst.ReferenceType r -> getRecvType r.resolvedType.Kind
                | _ -> ByPointer
            let recvId = "pVal" + suf
            {CodegenScope.modName = t.id.ModName; accessPath = AccessPath.emptyPath recvId (getRecvType t.Kind) }

        override this.getParamValue  (t:Asn1AcnAst.Asn1Type) (sel: AccessPath)  (c:Codec) =
            match t.Kind with
            | Asn1AcnAst.IA5String    _  -> this.getValue sel
            | Asn1AcnAst.NumericString _ -> this.getValue sel
            | Asn1AcnAst.ReferenceType r -> this.getParamValue r.resolvedType sel  c
            | _                          ->
                match c with
                | Decode -> this.getPointer sel
                | Encode -> this.getPointer sel

        override this.getLocalVariableDeclaration (lv:LocalVariable) : string  =
            match lv with
            | SequenceOfIndex (i,None)                  -> sprintf "let mut i%d: usize = 0;" i
            | SequenceOfIndex (i,Some iv)               -> sprintf "let mut i%d: usize = %s;" i iv
            | IntegerLocalVariable (name,None)          -> sprintf "let mut %s: i32 = 0;" name
            | IntegerLocalVariable (name,Some iv)      -> sprintf "let mut %s: i32 = %s;" name iv
            | Asn1SIntLocalVariable (name,None)         -> sprintf "let mut %s: i64 = 0;" name
            | Asn1SIntLocalVariable (name,Some iv)      -> sprintf "let mut %s: i64 = %s;" name iv
            | Asn1UIntLocalVariable (name,None)         -> sprintf "let mut %s: u64 = 0;" name
            | Asn1UIntLocalVariable (name,Some iv)      -> sprintf "let mut %s: u64 = %s;" name iv
            | FlagLocalVariable (name,None)             -> sprintf "let mut %s: bool = false;" name
            | FlagLocalVariable (name,Some iv)          -> sprintf "let mut %s: bool = %s;" name iv
            | BooleanLocalVariable (name,None)          -> sprintf "let mut %s: bool = false;" name
            | BooleanLocalVariable (name,Some iv)       -> sprintf "let mut %s: bool = %s;" name iv
            | AcnInsertedChild(name, vartype, initVal)  ->
                let initExpr =
                    if initVal.StartsWith("[") && not (vartype.StartsWith("[")) then "Default::default()"
                    elif initVal = "" then "Default::default()"
                    else initVal
                sprintf "let mut %s: %s = %s;" name vartype initExpr
            | GenericLocalVariable lv                   ->
                let prefix = if lv.isStatic then "static mut " else "let mut "
                let varType = if lv.arrSize.IsNone then lv.varType else sprintf "[%s; %s]" lv.varType lv.arrSize.Value
                match lv.initExp with
                | Some initVal when initVal.StartsWith("[") && not (varType.StartsWith("[")) ->
                    // the characters of a string whose type is a struct, as for AcnInsertedChild
                    sprintf "%s%s: %s = Default::default();" prefix lv.name varType
                | Some initVal -> sprintf "%s%s: %s = %s;" prefix lv.name varType initVal
                | None ->
                    let initVal =
                        match lv.varType with
                        | "u64" | "i64" | "u32" | "i32" | "u16" | "i16" | "u8" | "i8" | "usize" | "isize" -> " = 0"
                        | "bool" -> " = false"
                        | _ -> ""
                    if lv.isStatic then
                        sprintf "%s%s: %s = Default::default();" prefix lv.name varType
                    else
                        sprintf "%s%s: %s%s;" prefix lv.name varType initVal


        override this.getLongTypedefName (tdr:TypeDefinitionOrReference) : string =
            match tdr with
            | TypeDefinition  td -> td.typedefName
            | ReferenceToExistingDefinition ref -> ref.typedefName

        /// With hasModules=true, types from other modules are qualified.
        /// The default implementation uses '.' as separator (for Ada packages);
        /// Rust needs '::' for module path separation.
        override this.longTypedefName2 (td: TypeDefinitionOrReference) (hasModules: bool) (moduleName: string) : string =
            match td with
            | TypeDefinition  td -> td.typedefName
            | ReferenceToExistingDefinition ref ->
                match ref.programUnit with
                | Some pu ->
                    match hasModules with
                    | true   ->
                        let safePu = this.sanitizeModuleName pu
                        let safeMod = this.sanitizeModuleName moduleName
                        match pu with
                        | "" -> ref.typedefName
                        | k when safePu = safeMod -> ref.typedefName
                        // Types and constants live in the Def file, so a cross-module
                        // type reference must go through the Def module.
                        | _ -> "crate::" + safePu + "Def::" + ref.typedefName
                    | false     -> ref.typedefName
                | None    -> ref.typedefName

        /// With hasModules=true, functions from other modules must be qualified.
        /// Functions live in the body file, so cross-module function calls use
        /// pu::func (the body module), not puDef::func. The programUnit name must
        /// be sanitized to match the Rust module name on disk.
        override this.atcQualifiedFuncName (programUnit:string) (funcName:string) : string =
            "crate::" + this.sanitizeModuleName programUnit + "::" + funcName

        /// Cross-module function calls use the sanitized (lowercase) module name
        /// with '::' separator, since functions live in the body module file.
        override this.constructCrossModuleFuncPrefix (moduleName: string) : string =
            "crate::" + this.sanitizeModuleName moduleName + "::"

        /// Types and constants live in the Def file, so cross-module type/constant
        /// references must use the Def module (crate::puDef::), not the body module.
        override this.constructCrossModuleTypeDefPrefix (moduleName: string) : string =
            "crate::" + this.sanitizeModuleName moduleName + "Def::" 

        override this.toHex n = sprintf "0x%x" n

        override this.formatValueAssignmentTestCase (typeKind:Asn1TypeKind) (valueType:string) (initStmt:string) : string =
            // The test case file already imports types via 'use crate::xxxDef::*;'
            // so the init statement should use unqualified type names.
            // Strip module-qualified prefixes (e.g. "test_caseDef::" or "crate::test_caseDef::")
            // from type references in the init statement.
            // Use regex to replace patterns like (crate::)?wordDef::TypeName with just TypeName
            let regex = System.Text.RegularExpressions.Regex(@"(?:(?:crate::)?[a-zA-Z_][a-zA-Z0-9_]*Def)::")
            regex.Replace(initStmt, "")

        override this.bitStringValueToByteArray (v : BitStringValue) = FsUtils.bitStringValueToByteArray (StringLoc.ByValue v)

        override this.uper =
            {
                Uper_parts.createLv = (fun name -> Asn1SIntLocalVariable(name,None))
                requires_sBlockIndex  = true
                requires_sBLJ = false
                requires_charIndex = false
                requires_IA5String_i = true
                count_var            = Asn1SIntLocalVariable ("n_count", None)
                requires_presenceBit = true
                catd                 = true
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
                            GenericLocalVariable {GenericLocalVariable.name = "arr"; varType = "u8"; arrSize = Some sReqBytesForUperEncoding; isStatic = false; initExp = Some (sprintf "[0u8; %s]" sReqBytesForUperEncoding)}
                            GenericLocalVariable {GenericLocalVariable.name = "bit_strm"; varType = "BitStream"; arrSize = None; isStatic = false; initExp = None}
                        ]
                choice_handle_always_absent_child = false
                createLocalVariableEnum =
                    (fun rtlIntType -> GenericLocalVariable {GenericLocalVariable.name = "int_val"; varType= rtlIntType; arrSize= None; isStatic = false; initExp=None })
                choice_requires_tmp_decoding = true
            }
        override this.init =
            {
                Initialize_parts.zeroIA5String_localVars    = fun _ -> []
                zeroOctetString_localVars                   = fun _ -> []
                zeroBitString_localVars                     = fun _ -> []
                choiceComponentTempInit                     = true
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
            let content = aux_rust.PrintMakeFile files (r.args.integerSizeInBytes = 4I) (r.args.floatingPointSizeInBytes = 4I) r.args.streamingModeSupport
            let outFileName = Path.Combine(di.srcDir, "Makefile")
            File.WriteAllText(outFileName, content.Replace("\r",""))

        override this.CreateAuxFiles (r:AstRoot)  (di:DirInfo) (arrsSrcTstFiles : string list, arrsHdrTstFiles:string list) (_generatedContent:string) =
            let CreateRustMainFile (r:AstRoot)  outDir  =
                //Main file for test cases
                let printMain = test_cases_rust.PrintMain
                let formatMod (modName: string) =
                    let safeName = this.sanitizeModuleName modName
                    let safeNameDef = safeName + "Def"
                    let fileBase =
                        if this.isFilenameCaseSensitive then safeName
                        else safeName.ToLower()
                    if String.IsNullOrEmpty(modName) then ""
                    elif fileBase <> safeName then
                        sprintf "#[path = \"%s.rs\"] mod %s;\n#[path = \"%sDef.rs\"] mod %s;" fileBase safeName fileBase safeNameDef
                    else
                        sprintf "pub mod %s;\npub mod %s;" safeName safeNameDef
                let pduMods = r.programUnits |> List.collect (fun pu -> [formatMod pu.name; formatMod pu.testcase_name])
                let tcMods = arrsSrcTstFiles |> List.map (fun f -> formatMod (Path.GetFileNameWithoutExtension(f)))
                let content = printMain "testsuite" (pduMods @ tcMods)
                let outFileName = Path.Combine(outDir, "mainprogram.rs")
                File.WriteAllText(outFileName, content.Replace("\r",""))

            CreateRustMainFile r  di.srcDir

        //AlwaysPresentRtlFuncNames
        override this.getAlwaysPresentRtlFuncNames (args:CommandLineSettings) :  string list =
            []

        override this.RtlFuncNames : string list =
            []

        override this.detectFunctionCalls (sourceCode: string) (functionName: string) : string list =
            []
        override this.removeFunctionFromHeader (sourceCode: string) (functionName: string) : string =
            sourceCode
        override this.removeFunctionFromBody (sourceCode: string) (functionName: string) : string =
            sourceCode

        override this.getDirInfo (target:Targets option) rootDir =
            // Runtime .rs files go to rootDir/asn1rust/src/ so the runtime is a
            // separate crate (asn1rust) that the user's binary project depends on.
            {rootDir = rootDir; srcDir=rootDir;asn1rtlDir=Path.Combine(rootDir, "asn1rust", "src");boardsDir=rootDir}

        override this.getTopLevelDirs (target:Targets option) =
            [Path.Combine("asn1rust", "src")]

        override this.getChChildIsPresent   (arg:AccessPath) (chParent:string) (pre_name:string) =
            let idx =
                let mutable found = -1
                let mutable i = 0
                while i < pre_name.Length - 1 && found < 0 do
                    if pre_name.[i] = '_' && System.Char.IsLower(pre_name.[i+1]) then
                        found <- i
                    i <- i + 1
                if found >= 0 then found
                else pre_name.LastIndexOf('_')
            let vPat =
                if System.String.IsNullOrEmpty(chParent) then
                    if idx > 0 then sprintf "%s%s::%s" this.TypePrefix (pre_name.Substring(0, idx)) pre_name
                    else pre_name
                else sprintf "%s::%s" chParent pre_name
            let varName =
                if idx > 0 then pre_name.Substring(idx + 1) else pre_name
            sprintf "let %s(ref %s) = %s" vPat varName (arg.joined this)

        override this.wrapIA5StringValue typeRef modName literal =
            this.getQualifiedTypeName typeRef modName + " { arr: " + literal + " }"

        override this.formatEnumValueInit (enumTd: FE_EnumeratedTypeDefinition) itemCName _defaultValue =
            let typeNameNoPrefix =
                if this.TypePrefix.Length > 0 && enumTd.typeName.StartsWith(this.TypePrefix) then
                    enumTd.typeName.Substring(this.TypePrefix.Length)
                else
                    enumTd.typeName
            enumTd.typeName + "::" + typeNameNoPrefix + "_" + itemCName

        override _.charToNumericValueExpression charValue = charValue

        override _.escapeStringLiteral (s:string) =
            s |> Seq.map(fun c ->
                match c with
                | '\\' -> "\\\\"
                | '"'  -> "\\\""
                | '\'' -> "\\'"
                | c when System.Char.IsControl c -> sprintf "\\x%02X" (int c)
                | c   -> string c) |> String.concat ""

        override _.charLiteral (c:char) =
            match c with
            | '\\' -> "b'\\\\'"
            | '\'' -> "b'\\''"
            | c when System.Char.IsControl c -> sprintf "b'\\x%02X'" (int c)
            | c    -> sprintf "b'%c'" c

        override _.quoteStringLiteral (s:string) = sprintf "b\"%s\"" s

        // ─────────────────────────────────────────────────────────────────────
        // Overrides for the language-specific ILangGeneric members added to
        // eliminate hard-coded `match ProgrammingLanguage.ActiveLanguages.Head
        // with | Rust -> ...` blocks in the F# backend.
        // Each override mirrors the Rust-specific behaviour that was previously
        // inlined in DAstVariables.fs, DastValidate2.fs, DastTestCaseCreation.fs,
        // DAstInitialize.fs, DAstEqual.fs, DAstTypeDefinition.fs, etc.
        // ─────────────────────────────────────────────────────────────────────

        /// Rust null-type init literal is the unit value `()`.
        override _.nullTypeInitExpression = "()"

        /// Rust complex-type default init is `Default::default()`.
        override _.complexTypeDefaultInit = "Default::default()"

        /// Rust uses no function-definition annotations.
        override _.funcDefAnnotations _ = []

        /// Wrap an IA5String constant-init in a struct literal when a typedef
        /// name is available, otherwise return the init string as-is.
        override _.wrapIA5StringConstantInit tdName initStr =
            if tdName = "" then initStr
            else sprintf "%s { arr: %s }" tdName initStr

        /// Rust uses inline init expressions (`initExpressionFnc()`) rather
        /// than function-call form for complex child types.
        override _.useInlineInitExpression = true

        /// Rust pads byte arrays to their maximum size in value literals.
        override _.padByteArraysToMaxSize = true

        /// Rust wraps optional values in `Some(...)`.
        override _.wrapOptionalValueInSome childValue =
            sprintf "Some(%s)" childValue

        /// Rust absent optional literal is `None`.
        override _.absentOptionalExpression = "None"

        /// Rust uses `&` (borrow) for IA5String test-case ambers; all other
        /// types use the caller's default (handled by the call site, not here).
        override _.getAmberForType kind =
            match kind with
            | Asn1AcnAst.IA5String _ -> ("&", "&")
            | _ -> ("", "")

        /// Rust choice-child comparison temp vars use suffixes "1" and "2".
        /// `childName` is already the backend child name (passed by the call
        /// site via `getAsn1ChChildBackendName0 o`).
        override _.getChoiceChildComparisonNames _ _ _ childName =
            (childName + "1", childName + "2")

        /// Rust uses the default `extractDefaultInitValue` for choice test-case
        /// init — no override needed (default returns "" which triggers that path).

        /// Rust generates a `Default` impl for each enumerated type.
        override _.generateEnumDefaultImpl typeName firstEnumName =
            sprintf "impl Default for %s { fn default() -> Self { %s::%s } }" typeName typeName firstEnumName

        /// Rust ACN decode functions use snake_case suffixes (_i8, _i16, etc.)
        /// instead of the C-style PascalCase suffixes (Int8, Int16, etc.).
        override _.getRealEncodingSuffix (fpWordSize: System.Numerics.BigInteger) (cls: Asn1AcnAst.RealClass) =
            match cls with
            | Asn1AcnAst.ASN1SCC_FP32 -> "_fp32"
            | Asn1AcnAst.ASN1SCC_FP64 -> ""
            | Asn1AcnAst.ASN1SCC_REAL -> if fpWordSize = 4I then "_fp32" else ""
        override _.getIntDecFuncSuffix intClass =
            match intClass with
            | Asn1AcnAst.ASN1SCC_Int8      _ -> "_i8"
            | Asn1AcnAst.ASN1SCC_Int16     _ -> "_i16"
            | Asn1AcnAst.ASN1SCC_Int32     _ -> "_i32"
            | Asn1AcnAst.ASN1SCC_Int64     _ -> ""
            | Asn1AcnAst.ASN1SCC_Int       _ -> ""
            | Asn1AcnAst.ASN1SCC_UInt8     _ -> "_u8"
            | Asn1AcnAst.ASN1SCC_UInt16    _ -> "_u16"
            | Asn1AcnAst.ASN1SCC_UInt32    _ -> "_u32"
            | Asn1AcnAst.ASN1SCC_UInt64    _ -> ""
            | Asn1AcnAst.ASN1SCC_UInt      _ -> ""

        /// Rust string values are rendered as `[b'a', b'b', 0]` arrays of byte literals.
        override _.stringValueAsCharList = true

        /// The Rust test-suite runner imports each <pu>_auto_tcs module via `use crate::...`.
        override _.atcRunnerImportsAutoTcsUnits = true

        /// Rust's sequence_optional_child_decode assigns the presence flag inside the macro,
        /// so even an OPTIONAL child with no encoding statements must be emitted.
        override _.emitOptionalChildWithEmptyBody = true

        /// As C: a determinant without a consumer in the value takes its default value; encoder and decoder fail at a
        /// dependent when the component that holds its determinant field is absent.
        override _.multiAcnUpdateDefaultWhenNoSource = true
        override _.decodeFailsWhenHolderAbsent = true
        override _.encodeFailsWhenHolderAbsent = true

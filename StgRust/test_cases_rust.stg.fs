module test_cases_rust
open System
open System.Numerics
open CommonTypes

let rtlModuleName () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "rtlModuleName" []

let PrintAutomaticTestCasesSpecFile (sModNameUpperCase:string) (sModName:string) (arrsIncludedModules:seq<string>) (arrsTestFunctions:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintAutomaticTestCasesSpecFile" [("sModNameUpperCase",(if sModNameUpperCase = null then null else ST.StrHelper sModNameUpperCase:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("arrsIncludedModules",(arrsIncludedModules|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTestFunctions",(arrsTestFunctions|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let Codec_Encode_XER (sModName:string) (sFuncName:string) (sVal:string) (sTasName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_Encode_XER" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) )]

let PrintAutomaticTestCasesBodyFile (sModName:string) (sTetscaseSpecFileName:string) (arrsIncludedModules:seq<string>) (arrsTasNames:seq<string>) (arrsTypeAssignments:seq<string>) (bXer:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintAutomaticTestCasesBodyFile" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTetscaseSpecFileName",(if sTetscaseSpecFileName = null then null else ST.StrHelper sTetscaseSpecFileName:>Object) );("arrsIncludedModules",(arrsIncludedModules|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTasNames",(arrsTasNames|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTypeAssignments",(arrsTypeAssignments|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bXer",bXer :>Object)]

let Codec_Encode (sModName:string) (sFuncName:string) (sVal:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_Encode" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) )]

let Codec_Decode (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_Decode" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let Codec_Decode_exact_length (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_Decode_exact_length" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let Codec_Decode_XER (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_Decode_XER" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let Codec_validate_output (sModName:string) (sFuncName:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_validate_output" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let Codec_compare_input_with_output (sModName:string) (sFuncName:string) (sVal:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_compare_input_with_output" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let Codec_DecodeSweep_helper (nBudget:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_DecodeSweep_helper" [("nBudget",nBudget :>Object)]

let Codec_DecodeSweep_adapter (sModName:string) (sFuncName:string) (sDecFuncName:string) (soEncFuncName:string option) (sTasName:string) (sAmber:string) (soIsValidFunc:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_DecodeSweep_adapter" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDecFuncName",(if sDecFuncName = null then null else ST.StrHelper sDecFuncName:>Object) );("soEncFuncName",(if soEncFuncName.IsNone then null else ST.StrHelper soEncFuncName.Value:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("soIsValidFunc",(if soIsValidFunc.IsNone then null else ST.StrHelper soIsValidFunc.Value:>Object) )]

let Codec_DecodeSweep (sModName:string) (sFuncName:string) (sDecFuncName:string) (soEncFuncName:string option) (sTasName:string) (sEnc:string) (sAmber:string) (sVal:string) (soIsValidFunc:string option) (bTruncate:bool) (bDeduced:bool) (nBudget:BigInteger) (soEqualFunc:string option) (sInitFunc:string) (nLastOffset:BigInteger) (nExtraBytes:BigInteger) (arrnCorruptAt:seq<BigInteger>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_DecodeSweep" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDecFuncName",(if sDecFuncName = null then null else ST.StrHelper sDecFuncName:>Object) );("soEncFuncName",(if soEncFuncName.IsNone then null else ST.StrHelper soEncFuncName.Value:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("soIsValidFunc",(if soIsValidFunc.IsNone then null else ST.StrHelper soIsValidFunc.Value:>Object) );("bTruncate",bTruncate :>Object);("bDeduced",bDeduced :>Object);("nBudget",nBudget :>Object);("soEqualFunc",(if soEqualFunc.IsNone then null else ST.StrHelper soEqualFunc.Value:>Object) );("sInitFunc",(if sInitFunc = null then null else ST.StrHelper sInitFunc:>Object) );("nLastOffset",nLastOffset :>Object);("nExtraBytes",nExtraBytes :>Object);("arrnCorruptAt",arrnCorruptAt|>Seq.toArray :>Object)]

let Codec_write_CharstreamToFile () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_write_CharstreamToFile" []

let Codec_write_bitstreamToFile () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_write_bitstreamToFile" []

let JoinItems (sPart:string) (soNestedPart:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "JoinItems" [("sPart",(if sPart = null then null else ST.StrHelper sPart:>Object) );("soNestedPart",(if soNestedPart.IsNone then null else ST.StrHelper soNestedPart.Value:>Object) )]

let Codec_declare_EncInDecOut_variable (sPrmName:string) (sType:string) (sPrmValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_declare_EncInDecOut_variable" [("sPrmName",(if sPrmName = null then null else ST.StrHelper sPrmName:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("sPrmValue",(if sPrmValue = null then null else ST.StrHelper sPrmValue:>Object) )]

let Codec_declare_DecIn_variable (sPrmName:string) (sType:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "Codec_declare_DecIn_variable" [("sPrmName",(if sPrmName = null then null else ST.StrHelper sPrmName:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PrintCodec_spec (sFuncName:string) (sModName:string) (sTasName:string) (sStar:string) (sVal:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintCodec_spec" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) )]

let PrintCodec_body (sModName:string) (sFuncName:string) (sTasName:string) (sStar:string) (sVal:string) (sEnc:string) (sNestedStatements:string) (sCodecClass:string) (sEncodingEnumValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintCodec_body" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sNestedStatements",(if sNestedStatements = null then null else ST.StrHelper sNestedStatements:>Object) );("sCodecClass",(if sCodecClass = null then null else ST.StrHelper sCodecClass:>Object) );("sEncodingEnumValue",(if sEncodingEnumValue = null then null else ST.StrHelper sEncodingEnumValue:>Object) )]

let PrintCodec_body_XER (sModName:string) (sFuncName:string) (sTasName:string) (sStar:string) (sVal:string) (sEnc:string) (sNestedStatements:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintCodec_body_XER" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sNestedStatements",(if sNestedStatements = null then null else ST.StrHelper sNestedStatements:>Object) )]

let PrintMain (sTestSuiteFilename:string) (arrsProgramUnitNames:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintMain" [("sTestSuiteFilename",(if sTestSuiteFilename = null then null else ST.StrHelper sTestSuiteFilename:>Object) );("arrsProgramUnitNames",(arrsProgramUnitNames|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let PrintSuite_call_codec_generate_dat_file (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (sStreamName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintSuite_call_codec_generate_dat_file" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sStreamName",(if sStreamName = null then null else ST.StrHelper sStreamName:>Object) )]

let PrintATCRunnerDefinition () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintATCRunnerDefinition" []

let PrintATCRunner (sTestSuiteFilename:string) (arrsIncludedModules:seq<string>) (arrsVars:seq<string>) (arrsTestFunctions:seq<string>) (arrsUsedPackages:seq<string>) (arrsInitCalls:seq<string>) (bGenerateDatFile:bool) (bSkips:bool) (arrsSkipCounters:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "PrintATCRunner" [("sTestSuiteFilename",(if sTestSuiteFilename = null then null else ST.StrHelper sTestSuiteFilename:>Object) );("arrsIncludedModules",(arrsIncludedModules|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTestFunctions",(arrsTestFunctions|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsUsedPackages",(arrsUsedPackages|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsInitCalls",(arrsInitCalls|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bGenerateDatFile",bGenerateDatFile :>Object);("bSkips",bSkips :>Object);("arrsSkipCounters",(arrsSkipCounters|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let invokeTestCaseAsFunc (sFuncName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "invokeTestCaseAsFunc" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let invokeGuardedTestCaseAsFunc (sFuncName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "invokeGuardedTestCaseAsFunc" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let emitGuardedTestCaseAsFunc_h (sFuncName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitGuardedTestCaseAsFunc_h" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let emitTestCaseAsFunc_h (sFuncName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitTestCaseAsFunc_h" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let emitTestCaseAsFunc_dummy_init (sTypeName:string) (sFuncName:string) (sDummyVarname:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitTestCaseAsFunc_dummy_init" [("sTypeName",(if sTypeName = null then null else ST.StrHelper sTypeName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDummyVarname",(if sDummyVarname = null then null else ST.StrHelper sDummyVarname:>Object) )]

let emitTestCaseAsFunc_dummy_init_function (sTypeName:string) (sFuncName:string) (sDummyVarname:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitTestCaseAsFunc_dummy_init_function" [("sTypeName",(if sTypeName = null then null else ST.StrHelper sTypeName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDummyVarname",(if sDummyVarname = null then null else ST.StrHelper sDummyVarname:>Object) )]

let emitTestCaseAsFunc (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (bValueAssignment:bool) (sInitializeTcData:string) (bStatic:bool) (sGenerateDatFile:string) (arrsDummyInitStatementsNeededForStatementCoverage:seq<string>) (sInitAmber:string) (soEncDecPrefix:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitTestCaseAsFunc" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("bValueAssignment",bValueAssignment :>Object);("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sGenerateDatFile",(if sGenerateDatFile = null then null else ST.StrHelper sGenerateDatFile:>Object) );("arrsDummyInitStatementsNeededForStatementCoverage",(arrsDummyInitStatementsNeededForStatementCoverage|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sInitAmber",(if sInitAmber = null then null else ST.StrHelper sInitAmber:>Object) );("soEncDecPrefix",(if soEncDecPrefix.IsNone then null else ST.StrHelper soEncDecPrefix.Value:>Object) )]

let emitInvalidValueTestCase (sFuncName:string) (arrsVars:seq<string>) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sIsValidFunc:string) (sEncFunc:string) (soEqualFunc:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitInvalidValueTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sSetInvalidValue",(if sSetInvalidValue = null then null else ST.StrHelper sSetInvalidValue:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("soEqualFunc",(if soEqualFunc.IsNone then null else ST.StrHelper soEqualFunc.Value:>Object) )]

let emitExcludedValueTestCase (sFuncName:string) (arrsVars:seq<string>) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sSetExcludedValue:string) (sIsValidFunc:string) (sEncFunc:string) (sDecFunc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitExcludedValueTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sSetExcludedValue",(if sSetExcludedValue = null then null else ST.StrHelper sSetExcludedValue:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sDecFunc",(if sDecFunc = null then null else ST.StrHelper sDecFunc:>Object) )]

let emitInvalidStreamTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sEnc:string) (sCodeVar:string) (sCodeType:string) (nCode:BigInteger) (sEncodeStatement:string) (sDecFunc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitInvalidStreamTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sCodeVar",(if sCodeVar = null then null else ST.StrHelper sCodeVar:>Object) );("sCodeType",(if sCodeType = null then null else ST.StrHelper sCodeType:>Object) );("nCode",nCode :>Object);("sEncodeStatement",(if sEncodeStatement = null then null else ST.StrHelper sEncodeStatement:>Object) );("sDecFunc",(if sDecFunc = null then null else ST.StrHelper sDecFunc:>Object) )]

let printTestCaseFileDef (sThisFile:string) (arrsIncludedModules:seq<string>) (arrsTestFunctionDefs:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "printTestCaseFileDef" [("sThisFile",(if sThisFile = null then null else ST.StrHelper sThisFile:>Object) );("arrsIncludedModules",(arrsIncludedModules|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTestFunctionDefs",(arrsTestFunctionDefs|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let printTestCaseFileBody (sThisFile:string) (arrsIncludedModules:seq<string>) (arrsTestFunctionBodies:seq<string>) (arrsProgramUnitNames:seq<string>) (arrsRtlUnits:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "printTestCaseFileBody" [("sThisFile",(if sThisFile = null then null else ST.StrHelper sThisFile:>Object) );("arrsIncludedModules",(arrsIncludedModules|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsTestFunctionBodies",(arrsTestFunctionBodies|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsProgramUnitNames",(arrsProgramUnitNames|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsRtlUnits",(arrsRtlUnits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let decodingCaseKind (sBody:string) (sIdentifier:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "decodingCaseKind" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sIdentifier",(if sIdentifier = null then null else ST.StrHelper sIdentifier:>Object) )]

let emitConstraintViolationTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (sErrCodeModule:string) (sErrCode:string) (arrsEncodeChecks:seq<string>) (soEqualFunc:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitConstraintViolationTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sSetInvalidValue",(if sSetInvalidValue = null then null else ST.StrHelper sSetInvalidValue:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sErrCodeModule",(if sErrCodeModule = null then null else ST.StrHelper sErrCodeModule:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("arrsEncodeChecks",(arrsEncodeChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soEqualFunc",(if soEqualFunc.IsNone then null else ST.StrHelper soEqualFunc.Value:>Object) )]

let constraintViolationEncodeCheck (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (sErrCodeModule:string) (sErrCode:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationEncodeCheck" [("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sErrCodeModule",(if sErrCodeModule = null then null else ST.StrHelper sErrCodeModule:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let emitGuardedConstraintViolationTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (arrsEncodeChecks:seq<string>) (sEqualFunc:string) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitGuardedConstraintViolationTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sSetInvalidValue",(if sSetInvalidValue = null then null else ST.StrHelper sSetInvalidValue:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("arrsEncodeChecks",(arrsEncodeChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let guardedViolationEncodeCheck (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "guardedViolationEncodeCheck" [("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let constraintViolationUncheckedEncodeCheck (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationUncheckedEncodeCheck" [("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) )]

let constraintViolationStringChar (sStr:string) (nIndex:BigInteger) (nChar:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationStringChar" [("sStr",(if sStr = null then null else ST.StrHelper sStr:>Object) );("nIndex",nIndex :>Object);("nChar",nChar :>Object)]

let constraintViolationStringFill (sStr:string) (nCount:BigInteger) (nChar:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationStringFill" [("sStr",(if sStr = null then null else ST.StrHelper sStr:>Object) );("nCount",nCount :>Object);("nChar",nChar :>Object)]

let constraintViolationRealInfinity (sVal:string) (bNegative:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationRealInfinity" [("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("bNegative",bNegative :>Object)]

let constraintViolationEveryElement (sIdx:string) (sCount:string) (arrsGuards:seq<string>) (sSetInvalidValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "constraintViolationEveryElement" [("sIdx",(if sIdx = null then null else ST.StrHelper sIdx:>Object) );("sCount",(if sCount = null then null else ST.StrHelper sCount:>Object) );("arrsGuards",(arrsGuards|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sSetInvalidValue",(if sSetInvalidValue = null then null else ST.StrHelper sSetInvalidValue:>Object) )]

let emitValidityTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (bStatic:bool) (sIsValidFunc:string) (arrsValueChecks:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitValidityTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("bStatic",bStatic :>Object);("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("arrsValueChecks",(arrsValueChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let validityCheck (sModName:string) (sAmber:string) (sInitializeTcData:string) (sWhat:string) (sIsValidFunc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "validityCheck" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) )]

let emitInitValidityTestCase (sFuncName:string) (sModName:string) (sTasName:string) (sAmber:string) (sInitAmber:string) (bStatic:bool) (sInitFunc:string) (sIsValidFunc:string) (soEqualFunc:string option) (arrsChildInitCalls:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitInitValidityTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitAmber",(if sInitAmber = null then null else ST.StrHelper sInitAmber:>Object) );("bStatic",bStatic :>Object);("sInitFunc",(if sInitFunc = null then null else ST.StrHelper sInitFunc:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("soEqualFunc",(if soEqualFunc.IsNone then null else ST.StrHelper soEqualFunc.Value:>Object) );("arrsChildInitCalls",(arrsChildInitCalls|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let initValidityChildCall (sModName:string) (sTypeName:string) (sFuncName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "initValidityChildCall" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTypeName",(if sTypeName = null then null else ST.StrHelper sTypeName:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let emitSiteViolationTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (sErrCodeModule:string) (sErrCode:string) (arrsEncodeChecks:seq<string>) (soEqualFunc:string option) (soWrittenValueCheck:string option) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitSiteViolationTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sSetInvalidValue",(if sSetInvalidValue = null then null else ST.StrHelper sSetInvalidValue:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sErrCodeModule",(if sErrCodeModule = null then null else ST.StrHelper sErrCodeModule:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("arrsEncodeChecks",(arrsEncodeChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soEqualFunc",(if soEqualFunc.IsNone then null else ST.StrHelper soEqualFunc.Value:>Object) );("soWrittenValueCheck",(if soWrittenValueCheck.IsNone then null else ST.StrHelper soWrittenValueCheck.Value:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let siteWrittenValueCheck (sModName:string) (sIsValidFunc:string) (sPointer:string) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "siteWrittenValueCheck" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sPointer",(if sPointer = null then null else ST.StrHelper sPointer:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let emitEmptiedListTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sIsValidFunc:string) (sWhat:string) (sFilePkg:string) (soEncDecPrefix:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitEmptiedListTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) );("soEncDecPrefix",(if soEncDecPrefix.IsNone then null else ST.StrHelper soEncDecPrefix.Value:>Object) )]

let emitEqualityVariantTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sEqualFunc:string) (arrsVariantChecks:seq<string>) (bReflexiveChecks:bool) (bGuarded:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitEqualityVariantTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("arrsVariantChecks",(arrsVariantChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bReflexiveChecks",bReflexiveChecks :>Object);("bGuarded",bGuarded :>Object)]

let equalityVariantCheckGuarded (sFuncName:string) (sModName:string) (sAmber:string) (sApplyVariant:string) (sWhat:string) (sEqualFunc:string) (sDiff:string) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "equalityVariantCheckGuarded" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sApplyVariant",(if sApplyVariant = null then null else ST.StrHelper sApplyVariant:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("sDiff",(if sDiff = null then null else ST.StrHelper sDiff:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let atcSkipCounterDecl (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcSkipCounterDecl" [("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let atcDiffIndexName (sKind:string) (nLevel:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffIndexName" [("sKind",(if sKind = null then null else ST.StrHelper sKind:>Object) );("nLevel",nLevel :>Object)]

let atcDiffJoin (arrsParts:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffJoin" [("arrsParts",(arrsParts|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let atcDiffScalar (sV1:string) (sV2:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffScalar" [("sV1",(if sV1 = null then null else ST.StrHelper sV1:>Object) );("sV2",(if sV2 = null then null else ST.StrHelper sV2:>Object) )]

let atcDiffString (sV1:string) (sV2:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffString" [("sV1",(if sV1 = null then null else ST.StrHelper sV1:>Object) );("sV2",(if sV2 = null then null else ST.StrHelper sV2:>Object) )]

let atcDiffOctets (sP1:string) (sP2:string) (bFixed:bool) (nSize:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffOctets" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sP2",(if sP2 = null then null else ST.StrHelper sP2:>Object) );("bFixed",bFixed :>Object);("nSize",nSize :>Object)]

let atcDiffBits (sP1:string) (sP2:string) (bFixed:bool) (nSize:BigInteger) (sIdx:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffBits" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sP2",(if sP2 = null then null else ST.StrHelper sP2:>Object) );("bFixed",bFixed :>Object);("nSize",nSize :>Object);("sIdx",(if sIdx = null then null else ST.StrHelper sIdx:>Object) )]

let atcDiffOptional (sP1:string) (sP2:string) (sAcc:string) (sChName:string) (soInner:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffOptional" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sP2",(if sP2 = null then null else ST.StrHelper sP2:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soInner",(if soInner.IsNone then null else ST.StrHelper soInner.Value:>Object) )]

let atcDiffChoice (sP1:string) (sP2:string) (sAcc:string) (arrsAlternatives:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffChoice" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sP2",(if sP2 = null then null else ST.StrHelper sP2:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsAlternatives",(arrsAlternatives|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let atcDiffChoiceAlternative (sP1:string) (sAcc:string) (sPresentPkg:string) (sPresent:string) (sInner:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffChoiceAlternative" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sPresentPkg",(if sPresentPkg = null then null else ST.StrHelper sPresentPkg:>Object) );("sPresent",(if sPresent = null then null else ST.StrHelper sPresent:>Object) );("sInner",(if sInner = null then null else ST.StrHelper sInner:>Object) )]

let atcDiffSeqOf (sP1:string) (sP2:string) (sAcc:string) (bFixed:bool) (nSize:BigInteger) (sIdx:string) (soInner:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "atcDiffSeqOf" [("sP1",(if sP1 = null then null else ST.StrHelper sP1:>Object) );("sP2",(if sP2 = null then null else ST.StrHelper sP2:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("bFixed",bFixed :>Object);("nSize",nSize :>Object);("sIdx",(if sIdx = null then null else ST.StrHelper sIdx:>Object) );("soInner",(if soInner.IsNone then null else ST.StrHelper soInner.Value:>Object) )]

let equalityVariantCheck (sModName:string) (sAmber:string) (sApplyVariant:string) (sWhat:string) (sEqualFunc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "equalityVariantCheck" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sApplyVariant",(if sApplyVariant = null then null else ST.StrHelper sApplyVariant:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) )]

let equalityReflexiveCheck (sModName:string) (sAmber:string) (sWhat:string) (sEqualFunc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "equalityReflexiveCheck" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) )]

let emitEqualitySameValueTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (bStatic:bool) (sEqualFunc:string) (arrsSameValueChecks:seq<string>) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitEqualitySameValueTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("bStatic",bStatic :>Object);("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("arrsSameValueChecks",(arrsSameValueChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let equalitySameValueCheck (sModName:string) (sAmber:string) (sWrite1:string) (sWrite2:string) (sWhat:string) (sEqualFunc:string) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "equalitySameValueCheck" [("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sWrite1",(if sWrite1 = null then null else ST.StrHelper sWrite1:>Object) );("sWrite2",(if sWrite2 = null then null else ST.StrHelper sWrite2:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let emitInconsistentValueTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sChange:string) (sWhat:string) (sEncFunc:string) (sEnc:string) (soDecFunc:string option) (sEqualFunc:string) (bDeduced:bool) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitInconsistentValueTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("bStatic",bStatic :>Object);("sChange",(if sChange = null then null else ST.StrHelper sChange:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("soDecFunc",(if soDecFunc.IsNone then null else ST.StrHelper soDecFunc.Value:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("bDeduced",bDeduced :>Object);("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let emitEqualityTrailingBitsTestCase (sFuncName:string) (sModName:string) (sTasName:string) (sAmber:string) (sEqualFunc:string) (nBits:BigInteger) (nBytes:BigInteger) (sToggleLastBit:string) (sToggleBeyondBit:string) (sWhat:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitEqualityTrailingBitsTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sEqualFunc",(if sEqualFunc = null then null else ST.StrHelper sEqualFunc:>Object) );("nBits",nBits :>Object);("nBytes",nBytes :>Object);("sToggleLastBit",(if sToggleLastBit = null then null else ST.StrHelper sToggleLastBit:>Object) );("sToggleBeyondBit",(if sToggleBeyondBit = null then null else ST.StrHelper sToggleBeyondBit:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) )]

let emitCopiedViolationTestCase (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (sIsValidFunc:string) (sElemModName:string) (sElemTasName:string) (sElemAmber:string) (sInitializeElem:string) (sSetElemInvalid:string) (sElemIsValidFunc:string) (soSetPresent:string option) (sTarget:string) (sWhat:string) (arrsEncodeChecks:seq<string>) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "emitCopiedViolationTestCase" [("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("arrsVars",(arrsVars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("sInitializeTcData",(if sInitializeTcData = null then null else ST.StrHelper sInitializeTcData:>Object) );("sIsValidFunc",(if sIsValidFunc = null then null else ST.StrHelper sIsValidFunc:>Object) );("sElemModName",(if sElemModName = null then null else ST.StrHelper sElemModName:>Object) );("sElemTasName",(if sElemTasName = null then null else ST.StrHelper sElemTasName:>Object) );("sElemAmber",(if sElemAmber = null then null else ST.StrHelper sElemAmber:>Object) );("sInitializeElem",(if sInitializeElem = null then null else ST.StrHelper sInitializeElem:>Object) );("sSetElemInvalid",(if sSetElemInvalid = null then null else ST.StrHelper sSetElemInvalid:>Object) );("sElemIsValidFunc",(if sElemIsValidFunc = null then null else ST.StrHelper sElemIsValidFunc:>Object) );("soSetPresent",(if soSetPresent.IsNone then null else ST.StrHelper soSetPresent.Value:>Object) );("sTarget",(if sTarget = null then null else ST.StrHelper sTarget:>Object) );("sWhat",(if sWhat = null then null else ST.StrHelper sWhat:>Object) );("arrsEncodeChecks",(arrsEncodeChecks|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]

let copiedViolationEncodeCheck (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (bByteStream:bool) (sFilePkg:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "test_cases_rust" "copiedViolationEncodeCheck" [("sEncFunc",(if sEncFunc = null then null else ST.StrHelper sEncFunc:>Object) );("sModName",(if sModName = null then null else ST.StrHelper sModName:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("sEnc",(if sEnc = null then null else ST.StrHelper sEnc:>Object) );("sAmber",(if sAmber = null then null else ST.StrHelper sAmber:>Object) );("bByteStream",bByteStream :>Object);("sFilePkg",(if sFilePkg = null then null else ST.StrHelper sFilePkg:>Object) )]


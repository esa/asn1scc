module ITestCases_rust
open System
open System.Numerics
open CommonTypes

type ITestCases_rust() =
    inherit AbstractMacros.ITestCases()
        override this.rtlModuleName  () =
            test_cases_rust.rtlModuleName  () 
        override this.PrintAutomaticTestCasesSpecFile  (sModNameUpperCase:string) (sModName:string) (arrsIncludedModules:seq<string>) (arrsTestFunctions:seq<string>) =
            test_cases_rust.PrintAutomaticTestCasesSpecFile  sModNameUpperCase sModName arrsIncludedModules arrsTestFunctions 
        override this.Codec_Encode_XER  (sModName:string) (sFuncName:string) (sVal:string) (sTasName:string) =
            test_cases_rust.Codec_Encode_XER  sModName sFuncName sVal sTasName 
        override this.PrintAutomaticTestCasesBodyFile  (sModName:string) (sTetscaseSpecFileName:string) (arrsIncludedModules:seq<string>) (arrsTasNames:seq<string>) (arrsTypeAssignments:seq<string>) (bXer:bool) =
            test_cases_rust.PrintAutomaticTestCasesBodyFile  sModName sTetscaseSpecFileName arrsIncludedModules arrsTasNames arrsTypeAssignments bXer 
        override this.Codec_Encode  (sModName:string) (sFuncName:string) (sVal:string) =
            test_cases_rust.Codec_Encode  sModName sFuncName sVal 
        override this.Codec_Decode  (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
            test_cases_rust.Codec_Decode  sModName sFuncName sTasName sEnc sAmber 
        override this.Codec_Decode_exact_length  (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
            test_cases_rust.Codec_Decode_exact_length  sModName sFuncName sTasName sEnc sAmber 
        override this.Codec_Decode_XER  (sModName:string) (sFuncName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
            test_cases_rust.Codec_Decode_XER  sModName sFuncName sTasName sEnc sAmber 
        override this.Codec_validate_output  (sModName:string) (sFuncName:string) (sAmber:string) =
            test_cases_rust.Codec_validate_output  sModName sFuncName sAmber 
        override this.Codec_compare_input_with_output  (sModName:string) (sFuncName:string) (sVal:string) (sAmber:string) =
            test_cases_rust.Codec_compare_input_with_output  sModName sFuncName sVal sAmber 
        override this.Codec_DecodeSweep_helper  (nBudget:BigInteger) =
            test_cases_rust.Codec_DecodeSweep_helper  nBudget 
        override this.Codec_DecodeSweep_adapter  (sModName:string) (sFuncName:string) (sDecFuncName:string) (soEncFuncName:string option) (sTasName:string) (sAmber:string) (soIsValidFunc:string option) =
            test_cases_rust.Codec_DecodeSweep_adapter  sModName sFuncName sDecFuncName soEncFuncName sTasName sAmber soIsValidFunc 
        override this.Codec_DecodeSweep  (sModName:string) (sFuncName:string) (sDecFuncName:string) (soEncFuncName:string option) (sTasName:string) (sEnc:string) (sAmber:string) (sVal:string) (soIsValidFunc:string option) (bTruncate:bool) (bDeduced:bool) (nBudget:BigInteger) (soEqualFunc:string option) (sInitFunc:string) (nLastOffset:BigInteger) (nExtraBytes:BigInteger) (arrnCorruptAt:seq<BigInteger>) =
            test_cases_rust.Codec_DecodeSweep  sModName sFuncName sDecFuncName soEncFuncName sTasName sEnc sAmber sVal soIsValidFunc bTruncate bDeduced nBudget soEqualFunc sInitFunc nLastOffset nExtraBytes arrnCorruptAt 
        override this.Codec_write_CharstreamToFile  () =
            test_cases_rust.Codec_write_CharstreamToFile  () 
        override this.Codec_write_bitstreamToFile  () =
            test_cases_rust.Codec_write_bitstreamToFile  () 
        override this.JoinItems  (sPart:string) (soNestedPart:string option) =
            test_cases_rust.JoinItems  sPart soNestedPart 
        override this.Codec_declare_EncInDecOut_variable  (sPrmName:string) (sType:string) (sPrmValue:string) =
            test_cases_rust.Codec_declare_EncInDecOut_variable  sPrmName sType sPrmValue 
        override this.Codec_declare_DecIn_variable  (sPrmName:string) (sType:string) =
            test_cases_rust.Codec_declare_DecIn_variable  sPrmName sType 
        override this.PrintCodec_spec  (sFuncName:string) (sModName:string) (sTasName:string) (sStar:string) (sVal:string) =
            test_cases_rust.PrintCodec_spec  sFuncName sModName sTasName sStar sVal 
        override this.PrintCodec_body  (sModName:string) (sFuncName:string) (sTasName:string) (sStar:string) (sVal:string) (sEnc:string) (sNestedStatements:string) (sCodecClass:string) (sEncodingEnumValue:string) =
            test_cases_rust.PrintCodec_body  sModName sFuncName sTasName sStar sVal sEnc sNestedStatements sCodecClass sEncodingEnumValue 
        override this.PrintCodec_body_XER  (sModName:string) (sFuncName:string) (sTasName:string) (sStar:string) (sVal:string) (sEnc:string) (sNestedStatements:string) =
            test_cases_rust.PrintCodec_body_XER  sModName sFuncName sTasName sStar sVal sEnc sNestedStatements 
        override this.PrintMain  (sTestSuiteFilename:string) (arrsProgramUnitNames:seq<string>) =
            test_cases_rust.PrintMain  sTestSuiteFilename arrsProgramUnitNames 
        override this.PrintSuite_call_codec_generate_dat_file  (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (sStreamName:string) =
            test_cases_rust.PrintSuite_call_codec_generate_dat_file  sModName sTasName sAmber sEnc sStreamName 
        override this.PrintATCRunnerDefinition  () =
            test_cases_rust.PrintATCRunnerDefinition  () 
        override this.PrintATCRunner  (sTestSuiteFilename:string) (arrsIncludedModules:seq<string>) (arrsVars:seq<string>) (arrsTestFunctions:seq<string>) (arrsUsedPackages:seq<string>) (arrsInitCalls:seq<string>) (bGenerateDatFile:bool) (bSkips:bool) (arrsSkipCounters:seq<string>) =
            test_cases_rust.PrintATCRunner  sTestSuiteFilename arrsIncludedModules arrsVars arrsTestFunctions arrsUsedPackages arrsInitCalls bGenerateDatFile bSkips arrsSkipCounters 
        override this.invokeTestCaseAsFunc  (sFuncName:string) =
            test_cases_rust.invokeTestCaseAsFunc  sFuncName 
        override this.invokeGuardedTestCaseAsFunc  (sFuncName:string) =
            test_cases_rust.invokeGuardedTestCaseAsFunc  sFuncName 
        override this.emitGuardedTestCaseAsFunc_h  (sFuncName:string) =
            test_cases_rust.emitGuardedTestCaseAsFunc_h  sFuncName 
        override this.emitTestCaseAsFunc_h  (sFuncName:string) =
            test_cases_rust.emitTestCaseAsFunc_h  sFuncName 
        override this.emitTestCaseAsFunc_dummy_init  (sTypeName:string) (sFuncName:string) (sDummyVarname:string) =
            test_cases_rust.emitTestCaseAsFunc_dummy_init  sTypeName sFuncName sDummyVarname 
        override this.emitTestCaseAsFunc_dummy_init_function  (sTypeName:string) (sFuncName:string) (sDummyVarname:string) =
            test_cases_rust.emitTestCaseAsFunc_dummy_init_function  sTypeName sFuncName sDummyVarname 
        override this.emitTestCaseAsFunc  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (bValueAssignment:bool) (sInitializeTcData:string) (bStatic:bool) (sGenerateDatFile:string) (arrsDummyInitStatementsNeededForStatementCoverage:seq<string>) (sInitAmber:string) (soEncDecPrefix:string option) =
            test_cases_rust.emitTestCaseAsFunc  sFuncName arrsVars sModName sTasName sAmber sEnc bValueAssignment sInitializeTcData bStatic sGenerateDatFile arrsDummyInitStatementsNeededForStatementCoverage sInitAmber soEncDecPrefix 
        override this.emitInvalidValueTestCase  (sFuncName:string) (arrsVars:seq<string>) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sIsValidFunc:string) (sEncFunc:string) (soEqualFunc:string option) =
            test_cases_rust.emitInvalidValueTestCase  sFuncName arrsVars sTasName sAmber sEnc sInitializeTcData bStatic sSetInvalidValue sIsValidFunc sEncFunc soEqualFunc 
        override this.emitExcludedValueTestCase  (sFuncName:string) (arrsVars:seq<string>) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sSetExcludedValue:string) (sIsValidFunc:string) (sEncFunc:string) (sDecFunc:string) =
            test_cases_rust.emitExcludedValueTestCase  sFuncName arrsVars sTasName sAmber sEnc sInitializeTcData bStatic sSetExcludedValue sIsValidFunc sEncFunc sDecFunc 
        override this.emitInvalidStreamTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sEnc:string) (sCodeVar:string) (sCodeType:string) (nCode:BigInteger) (sEncodeStatement:string) (sDecFunc:string) =
            test_cases_rust.emitInvalidStreamTestCase  sFuncName arrsVars sModName sTasName sEnc sCodeVar sCodeType nCode sEncodeStatement sDecFunc 
        override this.printTestCaseFileDef  (sThisFile:string) (arrsIncludedModules:seq<string>) (arrsTestFunctionDefs:seq<string>) =
            test_cases_rust.printTestCaseFileDef  sThisFile arrsIncludedModules arrsTestFunctionDefs 
        override this.printTestCaseFileBody  (sThisFile:string) (arrsIncludedModules:seq<string>) (arrsTestFunctionBodies:seq<string>) (arrsProgramUnitNames:seq<string>) (arrsRtlUnits:seq<string>) =
            test_cases_rust.printTestCaseFileBody  sThisFile arrsIncludedModules arrsTestFunctionBodies arrsProgramUnitNames arrsRtlUnits 
        override this.decodingCaseKind  (sBody:string) (sIdentifier:string) =
            test_cases_rust.decodingCaseKind  sBody sIdentifier 
        override this.emitConstraintViolationTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (sErrCodeModule:string) (sErrCode:string) (arrsEncodeChecks:seq<string>) (soEqualFunc:string option) =
            test_cases_rust.emitConstraintViolationTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData bStatic sSetInvalidValue sWhat sIsValidFunc sErrCodeModule sErrCode arrsEncodeChecks soEqualFunc 
        override this.constraintViolationEncodeCheck  (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (sErrCodeModule:string) (sErrCode:string) =
            test_cases_rust.constraintViolationEncodeCheck  sEncFunc sModName sTasName sEnc sAmber sErrCodeModule sErrCode 
        override this.emitGuardedConstraintViolationTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (arrsEncodeChecks:seq<string>) (sEqualFunc:string) (sFilePkg:string) =
            test_cases_rust.emitGuardedConstraintViolationTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData bStatic sSetInvalidValue sWhat sIsValidFunc arrsEncodeChecks sEqualFunc sFilePkg 
        override this.guardedViolationEncodeCheck  (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (sFilePkg:string) =
            test_cases_rust.guardedViolationEncodeCheck  sEncFunc sModName sTasName sEnc sAmber sFilePkg 
        override this.constraintViolationUncheckedEncodeCheck  (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) =
            test_cases_rust.constraintViolationUncheckedEncodeCheck  sEncFunc sModName sTasName sEnc sAmber 
        override this.constraintViolationStringChar  (sStr:string) (nIndex:BigInteger) (nChar:BigInteger) =
            test_cases_rust.constraintViolationStringChar  sStr nIndex nChar 
        override this.constraintViolationStringFill  (sStr:string) (nCount:BigInteger) (nChar:BigInteger) =
            test_cases_rust.constraintViolationStringFill  sStr nCount nChar 
        override this.constraintViolationRealInfinity  (sVal:string) (bNegative:bool) =
            test_cases_rust.constraintViolationRealInfinity  sVal bNegative 
        override this.constraintViolationEveryElement  (sIdx:string) (sCount:string) (arrsGuards:seq<string>) (sSetInvalidValue:string) =
            test_cases_rust.constraintViolationEveryElement  sIdx sCount arrsGuards sSetInvalidValue 
        override this.emitValidityTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (bStatic:bool) (sIsValidFunc:string) (arrsValueChecks:seq<string>) =
            test_cases_rust.emitValidityTestCase  sFuncName arrsVars sModName sTasName sAmber bStatic sIsValidFunc arrsValueChecks 
        override this.validityCheck  (sModName:string) (sAmber:string) (sInitializeTcData:string) (sWhat:string) (sIsValidFunc:string) =
            test_cases_rust.validityCheck  sModName sAmber sInitializeTcData sWhat sIsValidFunc 
        override this.emitInitValidityTestCase  (sFuncName:string) (sModName:string) (sTasName:string) (sAmber:string) (sInitAmber:string) (bStatic:bool) (sInitFunc:string) (sIsValidFunc:string) (soEqualFunc:string option) (arrsChildInitCalls:seq<string>) =
            test_cases_rust.emitInitValidityTestCase  sFuncName sModName sTasName sAmber sInitAmber bStatic sInitFunc sIsValidFunc soEqualFunc arrsChildInitCalls 
        override this.initValidityChildCall  (sModName:string) (sTypeName:string) (sFuncName:string) =
            test_cases_rust.initValidityChildCall  sModName sTypeName sFuncName 
        override this.emitSiteViolationTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sSetInvalidValue:string) (sWhat:string) (sIsValidFunc:string) (sErrCodeModule:string) (sErrCode:string) (arrsEncodeChecks:seq<string>) (soEqualFunc:string option) (soWrittenValueCheck:string option) (sFilePkg:string) =
            test_cases_rust.emitSiteViolationTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData bStatic sSetInvalidValue sWhat sIsValidFunc sErrCodeModule sErrCode arrsEncodeChecks soEqualFunc soWrittenValueCheck sFilePkg 
        override this.siteWrittenValueCheck  (sModName:string) (sIsValidFunc:string) (sPointer:string) (sValue:string) =
            test_cases_rust.siteWrittenValueCheck  sModName sIsValidFunc sPointer sValue 
        override this.emitEmptiedListTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sEnc:string) (sInitializeTcData:string) (bStatic:bool) (sIsValidFunc:string) (sWhat:string) (sFilePkg:string) (soEncDecPrefix:string option) =
            test_cases_rust.emitEmptiedListTestCase  sFuncName arrsVars sModName sTasName sAmber sEnc sInitializeTcData bStatic sIsValidFunc sWhat sFilePkg soEncDecPrefix 
        override this.emitEqualityVariantTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sEqualFunc:string) (arrsVariantChecks:seq<string>) (bReflexiveChecks:bool) (bGuarded:bool) =
            test_cases_rust.emitEqualityVariantTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData bStatic sEqualFunc arrsVariantChecks bReflexiveChecks bGuarded 
        override this.equalityVariantCheckGuarded  (sFuncName:string) (sModName:string) (sAmber:string) (sApplyVariant:string) (sWhat:string) (sEqualFunc:string) (sDiff:string) (sFilePkg:string) =
            test_cases_rust.equalityVariantCheckGuarded  sFuncName sModName sAmber sApplyVariant sWhat sEqualFunc sDiff sFilePkg 
        override this.atcSkipCounterDecl  (sFilePkg:string) =
            test_cases_rust.atcSkipCounterDecl  sFilePkg 
        override this.atcDiffIndexName  (sKind:string) (nLevel:BigInteger) =
            test_cases_rust.atcDiffIndexName  sKind nLevel 
        override this.atcDiffJoin  (arrsParts:seq<string>) =
            test_cases_rust.atcDiffJoin  arrsParts 
        override this.atcDiffScalar  (sV1:string) (sV2:string) =
            test_cases_rust.atcDiffScalar  sV1 sV2 
        override this.atcDiffString  (sV1:string) (sV2:string) =
            test_cases_rust.atcDiffString  sV1 sV2 
        override this.atcDiffOctets  (sP1:string) (sP2:string) (bFixed:bool) (nSize:BigInteger) =
            test_cases_rust.atcDiffOctets  sP1 sP2 bFixed nSize 
        override this.atcDiffBits  (sP1:string) (sP2:string) (bFixed:bool) (nSize:BigInteger) (sIdx:string) =
            test_cases_rust.atcDiffBits  sP1 sP2 bFixed nSize sIdx 
        override this.atcDiffOptional  (sP1:string) (sP2:string) (sAcc:string) (sChName:string) (soInner:string option) =
            test_cases_rust.atcDiffOptional  sP1 sP2 sAcc sChName soInner 
        override this.atcDiffChoice  (sP1:string) (sP2:string) (sAcc:string) (arrsAlternatives:seq<string>) =
            test_cases_rust.atcDiffChoice  sP1 sP2 sAcc arrsAlternatives 
        override this.atcDiffChoiceAlternative  (sP1:string) (sAcc:string) (sPresentPkg:string) (sPresent:string) (sInner:string) =
            test_cases_rust.atcDiffChoiceAlternative  sP1 sAcc sPresentPkg sPresent sInner 
        override this.atcDiffSeqOf  (sP1:string) (sP2:string) (sAcc:string) (bFixed:bool) (nSize:BigInteger) (sIdx:string) (soInner:string option) =
            test_cases_rust.atcDiffSeqOf  sP1 sP2 sAcc bFixed nSize sIdx soInner 
        override this.equalityVariantCheck  (sModName:string) (sAmber:string) (sApplyVariant:string) (sWhat:string) (sEqualFunc:string) =
            test_cases_rust.equalityVariantCheck  sModName sAmber sApplyVariant sWhat sEqualFunc 
        override this.equalityReflexiveCheck  (sModName:string) (sAmber:string) (sWhat:string) (sEqualFunc:string) =
            test_cases_rust.equalityReflexiveCheck  sModName sAmber sWhat sEqualFunc 
        override this.emitEqualitySameValueTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (bStatic:bool) (sEqualFunc:string) (arrsSameValueChecks:seq<string>) (sFilePkg:string) =
            test_cases_rust.emitEqualitySameValueTestCase  sFuncName arrsVars sModName sTasName sAmber bStatic sEqualFunc arrsSameValueChecks sFilePkg 
        override this.equalitySameValueCheck  (sModName:string) (sAmber:string) (sWrite1:string) (sWrite2:string) (sWhat:string) (sEqualFunc:string) (sFilePkg:string) =
            test_cases_rust.equalitySameValueCheck  sModName sAmber sWrite1 sWrite2 sWhat sEqualFunc sFilePkg 
        override this.emitInconsistentValueTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (bStatic:bool) (sChange:string) (sWhat:string) (sEncFunc:string) (sEnc:string) (soDecFunc:string option) (sEqualFunc:string) (bDeduced:bool) (sFilePkg:string) =
            test_cases_rust.emitInconsistentValueTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData bStatic sChange sWhat sEncFunc sEnc soDecFunc sEqualFunc bDeduced sFilePkg 
        override this.emitEqualityTrailingBitsTestCase  (sFuncName:string) (sModName:string) (sTasName:string) (sAmber:string) (sEqualFunc:string) (nBits:BigInteger) (nBytes:BigInteger) (sToggleLastBit:string) (sToggleBeyondBit:string) (sWhat:string) =
            test_cases_rust.emitEqualityTrailingBitsTestCase  sFuncName sModName sTasName sAmber sEqualFunc nBits nBytes sToggleLastBit sToggleBeyondBit sWhat 
        override this.emitCopiedViolationTestCase  (sFuncName:string) (arrsVars:seq<string>) (sModName:string) (sTasName:string) (sAmber:string) (sInitializeTcData:string) (sIsValidFunc:string) (sElemModName:string) (sElemTasName:string) (sElemAmber:string) (sInitializeElem:string) (sSetElemInvalid:string) (sElemIsValidFunc:string) (soSetPresent:string option) (sTarget:string) (sWhat:string) (arrsEncodeChecks:seq<string>) (sFilePkg:string) =
            test_cases_rust.emitCopiedViolationTestCase  sFuncName arrsVars sModName sTasName sAmber sInitializeTcData sIsValidFunc sElemModName sElemTasName sElemAmber sInitializeElem sSetElemInvalid sElemIsValidFunc soSetPresent sTarget sWhat arrsEncodeChecks sFilePkg 
        override this.copiedViolationEncodeCheck  (sEncFunc:string) (sModName:string) (sTasName:string) (sEnc:string) (sAmber:string) (bByteStream:bool) (sFilePkg:string) =
            test_cases_rust.copiedViolationEncodeCheck  sEncFunc sModName sTasName sEnc sAmber bByteStream sFilePkg 

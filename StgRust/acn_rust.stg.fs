module acn_rust
open System
open System.Numerics
open CommonTypes

let getStringSize (p:string) (nMax:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "getStringSize" [("p",p :>Object);("nMax",nMax :>Object)]

let getSizeableSize (p:string) (sAcc:string) (bIsUnsigned:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "getSizeableSize" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("bIsUnsigned",bIsUnsigned :>Object)]

let EmitTypeAssignment_def_err_code (sErrCode:string) (nErrValue:BigInteger) (soErrorCodeComment:string option) (sFieldPath:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "EmitTypeAssignment_def_err_code" [("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nErrValue",nErrValue :>Object);("soErrorCodeComment",(if soErrorCodeComment.IsNone then null else ST.StrHelper soErrorCodeComment.Value:>Object) );("sFieldPath",(if sFieldPath = null then null else ST.StrHelper sFieldPath:>Object) )]

let EmitAcnParameter (sName:string) (sType:string) (sDefaultValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "EmitAcnParameter" [("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("sDefaultValue",(if sDefaultValue = null then null else ST.StrHelper sDefaultValue:>Object) )]

let EmitEncodingSizeConstants (sTypeDefName:string) (nMaxBytesInACN:BigInteger) (nMaxBitsInACN:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "EmitEncodingSizeConstants" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("nMaxBytesInACN",nMaxBytesInACN :>Object);("nMaxBitsInACN",nMaxBitsInACN :>Object)]

let EmitTypeAssignment_primitive_def (sVarName:string) (sStar:string) (sFuncName:string) (sTypeDefName:string) (arrsErrcodes:seq<string>) (bEmptyEncodingSpace:bool) (nMaxBytesInACN:BigInteger) (nMaxBitsInACN:BigInteger) (arrsAcnPrms:seq<string>) (soSparkAnnotations:string option) (bValInOut:bool) (bDeferredSpecialization:bool) (bValInitUnused:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "EmitTypeAssignment_primitive_def_encode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("arrsErrcodes",(arrsErrcodes|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bEmptyEncodingSpace",bEmptyEncodingSpace :>Object);("nMaxBytesInACN",nMaxBytesInACN :>Object);("nMaxBitsInACN",nMaxBitsInACN :>Object);("arrsAcnPrms",(arrsAcnPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soSparkAnnotations",(if soSparkAnnotations.IsNone then null else ST.StrHelper soSparkAnnotations.Value:>Object) );("bValInOut",bValInOut :>Object);("bDeferredSpecialization",bDeferredSpecialization :>Object);("bValInitUnused",bValInitUnused :>Object)]
    | Decode    ->
        ST.call "acn_rust" "EmitTypeAssignment_primitive_def_decode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("arrsErrcodes",(arrsErrcodes|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bEmptyEncodingSpace",bEmptyEncodingSpace :>Object);("nMaxBytesInACN",nMaxBytesInACN :>Object);("nMaxBitsInACN",nMaxBitsInACN :>Object);("arrsAcnPrms",(arrsAcnPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soSparkAnnotations",(if soSparkAnnotations.IsNone then null else ST.StrHelper soSparkAnnotations.Value:>Object) );("bValInOut",bValInOut :>Object);("bDeferredSpecialization",bDeferredSpecialization :>Object);("bValInitUnused",bValInitUnused :>Object)]

let EmitTypeAssignment_primitive (sVarName:string) (sStar:string) (sFuncName:string) (soIValidFuncName:string option) (sTypeDefName:string) (arrsLocalVariables:seq<string>) (sContent:string) (soSparkAnnotations:string option) (sInitialExp:string) (arrsAcnPrms:seq<string>) (arrsAcnParamNames:seq<string>) (bEmptyEncodingSpace:bool) (bBsIsUnreferenced:bool) (bVarNameIsUnreferenced:bool) (bHasAcnChildrenToReturn:bool) (soInitFuncName:string option) (arrsAnnots:seq<string>) (arrsPrecond:seq<string>) (arrsPostcond:seq<string>) (bDeferredSpecialization:bool) (bAlwaysSucceeds:bool) (bValInOut:bool) (bValidityCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "EmitTypeAssignment_primitive_encode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("soIValidFuncName",(if soIValidFuncName.IsNone then null else ST.StrHelper soIValidFuncName.Value:>Object) );("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("arrsLocalVariables",(arrsLocalVariables|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sContent",(if sContent = null then null else ST.StrHelper sContent:>Object) );("soSparkAnnotations",(if soSparkAnnotations.IsNone then null else ST.StrHelper soSparkAnnotations.Value:>Object) );("sInitialExp",(if sInitialExp = null then null else ST.StrHelper sInitialExp:>Object) );("arrsAcnPrms",(arrsAcnPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsAcnParamNames",(arrsAcnParamNames|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bEmptyEncodingSpace",bEmptyEncodingSpace :>Object);("bBsIsUnreferenced",bBsIsUnreferenced :>Object);("bVarNameIsUnreferenced",bVarNameIsUnreferenced :>Object);("bHasAcnChildrenToReturn",bHasAcnChildrenToReturn :>Object);("soInitFuncName",(if soInitFuncName.IsNone then null else ST.StrHelper soInitFuncName.Value:>Object) );("arrsAnnots",(arrsAnnots|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsPrecond",(arrsPrecond|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsPostcond",(arrsPostcond|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bDeferredSpecialization",bDeferredSpecialization :>Object);("bAlwaysSucceeds",bAlwaysSucceeds :>Object);("bValInOut",bValInOut :>Object);("bValidityCannotFail",bValidityCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "EmitTypeAssignment_primitive_decode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sStar",(if sStar = null then null else ST.StrHelper sStar:>Object) );("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("soIValidFuncName",(if soIValidFuncName.IsNone then null else ST.StrHelper soIValidFuncName.Value:>Object) );("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("arrsLocalVariables",(arrsLocalVariables|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sContent",(if sContent = null then null else ST.StrHelper sContent:>Object) );("soSparkAnnotations",(if soSparkAnnotations.IsNone then null else ST.StrHelper soSparkAnnotations.Value:>Object) );("sInitialExp",(if sInitialExp = null then null else ST.StrHelper sInitialExp:>Object) );("arrsAcnPrms",(arrsAcnPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsAcnParamNames",(arrsAcnParamNames|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bEmptyEncodingSpace",bEmptyEncodingSpace :>Object);("bBsIsUnreferenced",bBsIsUnreferenced :>Object);("bVarNameIsUnreferenced",bVarNameIsUnreferenced :>Object);("bHasAcnChildrenToReturn",bHasAcnChildrenToReturn :>Object);("soInitFuncName",(if soInitFuncName.IsNone then null else ST.StrHelper soInitFuncName.Value:>Object) );("arrsAnnots",(arrsAnnots|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsPrecond",(arrsPrecond|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsPostcond",(arrsPostcond|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bDeferredSpecialization",bDeferredSpecialization :>Object);("bAlwaysSucceeds",bAlwaysSucceeds :>Object);("bValInOut",bValInOut :>Object);("bValidityCannotFail",bValidityCannotFail :>Object)]

let acn_int_mapped_read (p:string) (sWireRead:string) (sMF:string) (soMFM:string option) (sTmpType:string) (soMin:string option) (soMax:string option) (nFieldMin:BigInteger) (sErrCode:string) (soFieldType:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_int_mapped_read" [("p",p :>Object);("sWireRead",(if sWireRead = null then null else ST.StrHelper sWireRead:>Object) );("sMF",(if sMF = null then null else ST.StrHelper sMF:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("soMin",(if soMin.IsNone then null else ST.StrHelper soMin.Value:>Object) );("soMax",(if soMax.IsNone then null else ST.StrHelper soMax.Value:>Object) );("nFieldMin",nFieldMin :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soFieldType",(if soFieldType.IsNone then null else ST.StrHelper soFieldType.Value:>Object) )]

let acn_int_mapped_write (p:string) (sWireWrite:string) (sMF:string) (soMFM:string option) (sTmpType:string) (soMin:string option) (soMax:string option) (sErrCode:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_int_mapped_write" [("p",p :>Object);("sWireWrite",(if sWireWrite = null then null else ST.StrHelper sWireWrite:>Object) );("sMF",(if sMF = null then null else ST.StrHelper sMF:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("soMin",(if soMin.IsNone then null else ST.StrHelper soMin.Value:>Object) );("soMax",(if soMax.IsNone then null else ST.StrHelper soMax.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let MappingFunctionDeclaration (sTypeName:string) (sMF:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "MappingFunctionDeclaration_encode" [("sTypeName",(if sTypeName = null then null else ST.StrHelper sTypeName:>Object) );("sMF",(if sMF = null then null else ST.StrHelper sMF:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "MappingFunctionDeclaration_decode" [("sTypeName",(if sTypeName = null then null else ST.StrHelper sTypeName:>Object) );("sMF",(if sMF = null then null else ST.StrHelper sMF:>Object) )]

let alignToNext (sMainBody:string) (sAlignmentValue:string) (nAlignmentValue:BigInteger) (nAbsOffset:BigInteger) (nRemainingMinBits:BigInteger) (nLevel:BigInteger) (nIx:BigInteger) (nOffset:BigInteger) (bByteAlignment:bool) (arrnResidues:seq<BigInteger>) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "alignToNext_encode" [("sMainBody",(if sMainBody = null then null else ST.StrHelper sMainBody:>Object) );("sAlignmentValue",(if sAlignmentValue = null then null else ST.StrHelper sAlignmentValue:>Object) );("nAlignmentValue",nAlignmentValue :>Object);("nAbsOffset",nAbsOffset :>Object);("nRemainingMinBits",nRemainingMinBits :>Object);("nLevel",nLevel :>Object);("nIx",nIx :>Object);("nOffset",nOffset :>Object);("bByteAlignment",bByteAlignment :>Object);("arrnResidues",arrnResidues|>Seq.toArray :>Object)]
    | Decode    ->
        ST.call "acn_rust" "alignToNext_decode" [("sMainBody",(if sMainBody = null then null else ST.StrHelper sMainBody:>Object) );("sAlignmentValue",(if sAlignmentValue = null then null else ST.StrHelper sAlignmentValue:>Object) );("nAlignmentValue",nAlignmentValue :>Object);("nAbsOffset",nAbsOffset :>Object);("nRemainingMinBits",nRemainingMinBits :>Object);("nLevel",nLevel :>Object);("nIx",nIx :>Object);("nOffset",nOffset :>Object);("bByteAlignment",bByteAlignment :>Object);("arrnResidues",arrnResidues|>Seq.toArray :>Object)]

let PositiveInteger_ConstSize (p:string) (sSsuffix:string) (sErrCode:string) (nFixedSize:BigInteger) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nFixedSize",nFixedSize :>Object);("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nFixedSize",nFixedSize :>Object);("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_8 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_8_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_8_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_big_endian_16 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_16_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_16_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_big_endian_32 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_32_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_32_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_big_endian_64 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_64_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_big_endian_64_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_little_endian_16 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_16_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_16_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_little_endian_32 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_32_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_32_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_ConstSize_little_endian_64 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_64_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_ConstSize_little_endian_64_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let PositiveInteger_VarSize_LengthEmbedded (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "PositiveInteger_VarSize_LengthEmbedded_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "PositiveInteger_VarSize_LengthEmbedded_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nFixedSize:BigInteger) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nFixedSize",nFixedSize :>Object);("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nFixedSize",nFixedSize :>Object);("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_8 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_8_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_8_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_big_endian_16 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_16_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_16_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_big_endian_32 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_32_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_32_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_big_endian_64 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_64_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_big_endian_64_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_little_endian_16 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_16_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_16_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_little_endian_32 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_32_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_32_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_ConstSize_little_endian_64 (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_64_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_ConstSize_little_endian_64_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let TwosComplement_VarSize_LengthEmbedded (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "TwosComplement_VarSize_LengthEmbedded_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "TwosComplement_VarSize_LengthEmbedded_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let BCD_ConstSize (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nNibbles:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "BCD_ConstSize_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nNibbles",nNibbles :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "BCD_ConstSize_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nNibbles",nNibbles :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let BCD_VarSize_LengthEmbedded (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "BCD_VarSize_LengthEmbedded_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "BCD_VarSize_LengthEmbedded_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let BCD_VarSize_NullTerminated (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "BCD_VarSize_NullTerminated_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "BCD_VarSize_NullTerminated_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let ASCII_ConstSize (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nSizeInBytes:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ASCII_ConstSize_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nSizeInBytes",nSizeInBytes :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ASCII_ConstSize_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nSizeInBytes",nSizeInBytes :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let ASCII_VarSize_LengthEmbedded (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ASCII_VarSize_LengthEmbedded_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ASCII_VarSize_LengthEmbedded_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let ASCII_VarSize_NullTerminated (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (arruNullBytes:seq<byte>) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ASCII_VarSize_NullTerminated_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ASCII_VarSize_NullTerminated_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let ASCII_UINT_ConstSize (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nSizeInBytes:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ASCII_UINT_ConstSize_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nSizeInBytes",nSizeInBytes :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ASCII_UINT_ConstSize_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("nSizeInBytes",nSizeInBytes :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let ASCII_UINT_VarSize_NullTerminated (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (arruNullBytes:seq<byte>) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ASCII_UINT_VarSize_NullTerminated_encode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ASCII_UINT_VarSize_NullTerminated_decode" [("p",p :>Object);("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soMF",(if soMF.IsNone then null else ST.StrHelper soMF.Value:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("nUperMin",nUperMin :>Object);("nUperMax",nUperMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Real_32_big_endian (p:string) (sSuffix:string) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_32_big_endian_encode" [("p",p :>Object);("sSuffix",(if sSuffix = null then null else ST.StrHelper sSuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_32_big_endian_decode" [("p",p :>Object);("sSuffix",(if sSuffix = null then null else ST.StrHelper sSuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Real_64_big_endian (p:string) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_64_big_endian_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_64_big_endian_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Real_32_little_endian (p:string) (sSuffix:string) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_32_little_endian_encode" [("p",p :>Object);("sSuffix",(if sSuffix = null then null else ST.StrHelper sSuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_32_little_endian_decode" [("p",p :>Object);("sSuffix",(if sSuffix = null then null else ST.StrHelper sSuffix:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Real_64_little_endian (p:string) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_64_little_endian_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_64_little_endian_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Real_ScaledInt_uint (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sUintMax:string) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_ScaledInt_uint_encode" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) );("sUintMax",(if sUintMax = null then null else ST.StrHelper sUintMax:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_ScaledInt_uint_decode" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) );("sUintMax",(if sUintMax = null then null else ST.StrHelper sUintMax:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let Real_ScaledInt_sint (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sIntMin:string) (sIntMax:string) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Real_ScaledInt_sint_encode" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) );("sIntMin",(if sIntMin = null then null else ST.StrHelper sIntMin:>Object) );("sIntMax",(if sIntMax = null then null else ST.StrHelper sIntMax:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Real_ScaledInt_sint_decode" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) );("sIntMin",(if sIntMin = null then null else ST.StrHelper sIntMin:>Object) );("sIntMax",(if sIntMax = null then null else ST.StrHelper sIntMax:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let Boolean (p:string) (ptr:string) (bEncValIsTrue:bool) (nSize:BigInteger) (arruTrueValueAsByteArray:seq<byte>) (arruFalseValueAsByteArray:seq<byte>) (arrsBits:seq<string>) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Boolean_encode" [("p",p :>Object);("ptr",ptr :>Object);("bEncValIsTrue",bEncValIsTrue :>Object);("nSize",nSize :>Object);("arruTrueValueAsByteArray",arruTrueValueAsByteArray|>Seq.toArray :>Object);("arruFalseValueAsByteArray",arruFalseValueAsByteArray|>Seq.toArray :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Boolean_decode" [("p",p :>Object);("ptr",ptr :>Object);("bEncValIsTrue",bEncValIsTrue :>Object);("nSize",nSize :>Object);("arruTrueValueAsByteArray",arruTrueValueAsByteArray|>Seq.toArray :>Object);("arruFalseValueAsByteArray",arruFalseValueAsByteArray|>Seq.toArray :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let BooleanTrueFalse (p:string) (ptr:string) (nSize:BigInteger) (arruTrueValueAsByteArray:seq<byte>) (arruFalseValueAsByteArray:seq<byte>) (arrsTrueBits:seq<string>) (arrsFalseBits:seq<string>) (sErrCode:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "BooleanTrueFalse_encode" [("p",p :>Object);("ptr",ptr :>Object);("nSize",nSize :>Object);("arruTrueValueAsByteArray",arruTrueValueAsByteArray|>Seq.toArray :>Object);("arruFalseValueAsByteArray",arruFalseValueAsByteArray|>Seq.toArray :>Object);("arrsTrueBits",(arrsTrueBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsFalseBits",(arrsFalseBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "BooleanTrueFalse_decode" [("p",p :>Object);("ptr",ptr :>Object);("nSize",nSize :>Object);("arruTrueValueAsByteArray",arruTrueValueAsByteArray|>Seq.toArray :>Object);("arruFalseValueAsByteArray",arruFalseValueAsByteArray|>Seq.toArray :>Object);("arrsTrueBits",(arrsTrueBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsFalseBits",(arrsFalseBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Null_declare (p:string) (sType:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Null_declare" [("p",p :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Null_pattern (p:string) (arruNullValueAsByteArray:seq<byte>) (nSize:BigInteger) (arrsBits:seq<string>) (sErrCode:string) (bSavePosition:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Null_pattern_encode" [("p",p :>Object);("arruNullValueAsByteArray",arruNullValueAsByteArray|>Seq.toArray :>Object);("nSize",nSize :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bSavePosition",bSavePosition :>Object)]
    | Decode    ->
        ST.call "acn_rust" "Null_pattern_decode" [("p",p :>Object);("arruNullValueAsByteArray",arruNullValueAsByteArray|>Seq.toArray :>Object);("nSize",nSize :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bSavePosition",bSavePosition :>Object)]

let Null_pattern2 (p:string) (arruNullValueAsByteArray:seq<byte>) (nSize:BigInteger) (arrsBits:seq<string>) (sErrCode:string) (bSavePosition:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Null_pattern2_encode" [("p",p :>Object);("arruNullValueAsByteArray",arruNullValueAsByteArray|>Seq.toArray :>Object);("nSize",nSize :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bSavePosition",bSavePosition :>Object)]
    | Decode    ->
        ST.call "acn_rust" "Null_pattern2_decode" [("p",p :>Object);("arruNullValueAsByteArray",arruNullValueAsByteArray|>Seq.toArray :>Object);("nSize",nSize :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bSavePosition",bSavePosition :>Object)]

let Enumerated_item (p:string) (sName:string) (sEnumHolder:string) (nItemIdx:BigInteger) (sItemVal:string) (sIntVal:string) (soCovExempt:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Enumerated_item_encode" [("p",p :>Object);("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("sEnumHolder",(if sEnumHolder = null then null else ST.StrHelper sEnumHolder:>Object) );("nItemIdx",nItemIdx :>Object);("sItemVal",(if sItemVal = null then null else ST.StrHelper sItemVal:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Enumerated_item_decode" [("p",p :>Object);("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("sEnumHolder",(if sEnumHolder = null then null else ST.StrHelper sEnumHolder:>Object) );("nItemIdx",nItemIdx :>Object);("sItemVal",(if sItemVal = null then null else ST.StrHelper sItemVal:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let EnumeratedEncIdx (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sIntVal:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "EnumeratedEncIdx_encode" [("p",p :>Object);("td",td :>Object);("arrsItem",(arrsItem|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "EnumeratedEncIdx_decode" [("p",p :>Object);("td",td :>Object);("arrsItem",(arrsItem|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) )]

let EnumeratedEncValues (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sErrCode:string) (sFirstItemName:string) (sIntVal:string) (soCovExempt:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "EnumeratedEncValues_encode" [("p",p :>Object);("td",td :>Object);("arrsItem",(arrsItem|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFirstItemName",(if sFirstItemName = null then null else ST.StrHelper sFirstItemName:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "EnumeratedEncValues_decode" [("p",p :>Object);("td",td :>Object);("arrsItem",(arrsItem|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFirstItemName",(if sFirstItemName = null then null else ST.StrHelper sFirstItemName:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let EnumeratedEncValues_no_switch (p:string) (td:FE_EnumeratedTypeDefinition) (sActualCodecFunc:string) (sErrCode:string) (sFirstItemName:string) (sIntVal:string) (sEnumIndex:string) (nLastItemIndex:BigInteger) (bEncodeValues:bool) (sNumbersTable:string) (sItemsTable:string) (nTableCount:BigInteger) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "EnumeratedEncValues_no_switch_encode" [("p",p :>Object);("td",td :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFirstItemName",(if sFirstItemName = null then null else ST.StrHelper sFirstItemName:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("sEnumIndex",(if sEnumIndex = null then null else ST.StrHelper sEnumIndex:>Object) );("nLastItemIndex",nLastItemIndex :>Object);("bEncodeValues",bEncodeValues :>Object);("sNumbersTable",(if sNumbersTable = null then null else ST.StrHelper sNumbersTable:>Object) );("sItemsTable",(if sItemsTable = null then null else ST.StrHelper sItemsTable:>Object) );("nTableCount",nTableCount :>Object)]
    | Decode    ->
        ST.call "acn_rust" "EnumeratedEncValues_no_switch_decode" [("p",p :>Object);("td",td :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFirstItemName",(if sFirstItemName = null then null else ST.StrHelper sFirstItemName:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("sEnumIndex",(if sEnumIndex = null then null else ST.StrHelper sEnumIndex:>Object) );("nLastItemIndex",nLastItemIndex :>Object);("bEncodeValues",bEncodeValues :>Object);("sNumbersTable",(if sNumbersTable = null then null else ST.StrHelper sNumbersTable:>Object) );("sItemsTable",(if sItemsTable = null then null else ST.StrHelper sItemsTable:>Object) );("nTableCount",nTableCount :>Object)]

let Acn_String_Ascii_FixSize_prefix (p:string) (nAsn1Max:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Acn_String_Ascii_FixSize_prefix" [("p",p :>Object);("nAsn1Max",nAsn1Max :>Object)]

let Acn_String_Ascii_FixSize (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_Ascii_FixSize_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_Ascii_FixSize_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_String_Ascii_Null_Terminated (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arruNullBytes:seq<byte>) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_Ascii_Null_Terminated_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_Ascii_Null_Terminated_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_String_Ascii_External_Field_Determinant (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sExtFld:string) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_Ascii_External_Field_Determinant_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_Ascii_External_Field_Determinant_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_String_Ascii_Internal_Field_Determinant (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (nAsn1Min:BigInteger) (nInternalLengthDeterminantSizeInBits:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_Ascii_Internal_Field_Determinant_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("nAsn1Min",nAsn1Min :>Object);("nInternalLengthDeterminantSizeInBits",nInternalLengthDeterminantSizeInBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_Ascii_Internal_Field_Determinant_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("nAsn1Min",nAsn1Min :>Object);("nInternalLengthDeterminantSizeInBits",nInternalLengthDeterminantSizeInBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_String_CharIndex_FixSize (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arrnAlphabetAsciiCodes:seq<BigInteger>) (nCharSetSize:BigInteger) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_CharIndex_FixSize_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arrnAlphabetAsciiCodes",arrnAlphabetAsciiCodes|>Seq.toArray :>Object);("nCharSetSize",nCharSetSize :>Object);("td",td :>Object);("nCharSize",nCharSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_CharIndex_FixSize_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arrnAlphabetAsciiCodes",arrnAlphabetAsciiCodes|>Seq.toArray :>Object);("nCharSetSize",nCharSetSize :>Object);("td",td :>Object);("nCharSize",nCharSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_String_CharIndex_External_Field_Determinant (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arrnAlphabetAsciiCodes:seq<BigInteger>) (nCharSetSize:BigInteger) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_String_CharIndex_External_Field_Determinant_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arrnAlphabetAsciiCodes",arrnAlphabetAsciiCodes|>Seq.toArray :>Object);("nCharSetSize",nCharSetSize :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("td",td :>Object);("nCharSize",nCharSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_String_CharIndex_External_Field_Determinant_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("arrnAlphabetAsciiCodes",arrnAlphabetAsciiCodes|>Seq.toArray :>Object);("nCharSetSize",nCharSetSize :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("td",td :>Object);("nCharSize",nCharSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let Acn_IA5String_CharIndex_External_Field_Determinant (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (nRemainingBits:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Acn_IA5String_CharIndex_External_Field_Determinant_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("td",td :>Object);("nCharSize",nCharSize :>Object);("nRemainingBits",nRemainingBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Acn_IA5String_CharIndex_External_Field_Determinant_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("td",td :>Object);("nCharSize",nCharSize :>Object);("nRemainingBits",nRemainingBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let oct_external_field (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (noSizeMax:BigInteger option) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "oct_external_field_encode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("noSizeMax",(if noSizeMax.IsNone then null else noSizeMax.Value:>Object) );("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "oct_external_field_decode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("noSizeMax",(if noSizeMax.IsNone then null else noSizeMax.Value:>Object) );("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let oct_external_field_fix_size (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "oct_external_field_fix_size_encode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "oct_external_field_fix_size_decode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let seqOf_VarSize (p:string) (sAcc:string) (sTasName:string) (i:string) (sInternalItem:string) (nSizeMin:BigInteger) (nSizeMax:BigInteger) (nSizeInBits:BigInteger) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (nAlignSize:BigInteger) (sChildInitExpr:string) (sErrCode:string) (nAbsOffset:BigInteger) (nRemainingMinBits:BigInteger) (nLevel:BigInteger) (nIx:BigInteger) (nOffset:BigInteger) (bIntroSnap:bool) (soCallAux:string option) (sType:string) (bItemCannotFail:bool) (bItemWritesResult:bool) (bLengthEnforced:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "seqOf_VarSize_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("nSizeMin",nSizeMin :>Object);("nSizeMax",nSizeMax :>Object);("nSizeInBits",nSizeInBits :>Object);("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("nAlignSize",nAlignSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAbsOffset",nAbsOffset :>Object);("nRemainingMinBits",nRemainingMinBits :>Object);("nLevel",nLevel :>Object);("nIx",nIx :>Object);("nOffset",nOffset :>Object);("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object);("bLengthEnforced",bLengthEnforced :>Object)]
    | Decode    ->
        ST.call "acn_rust" "seqOf_VarSize_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sTasName",(if sTasName = null then null else ST.StrHelper sTasName:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("nSizeMin",nSizeMin :>Object);("nSizeMax",nSizeMax :>Object);("nSizeInBits",nSizeInBits :>Object);("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("nAlignSize",nAlignSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAbsOffset",nAbsOffset :>Object);("nRemainingMinBits",nRemainingMinBits :>Object);("nLevel",nLevel :>Object);("nIx",nIx :>Object);("nOffset",nOffset :>Object);("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object);("bLengthEnforced",bLengthEnforced :>Object)]

let sqf_external_field (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sChildInitExpr:string) (bIntroSnap:bool) (soCallAux:string option) (bItemCannotFail:bool) (bItemWritesResult:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sqf_external_field_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sqf_external_field_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]

let sqf_external_field_fix_size (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sChildInitExpr:string) (bIntroSnap:bool) (soCallAux:string option) (bItemCannotFail:bool) (bItemWritesResult:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sqf_external_field_fix_size_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sqf_external_field_fix_size_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("bIsUnsigned",bIsUnsigned :>Object);("nAlignSize",nAlignSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIntroSnap",bIntroSnap :>Object);("soCallAux",(if soCallAux.IsNone then null else ST.StrHelper soCallAux.Value:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]

let oct_sqf_null_terminated (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (arruNullBytes:seq<byte>) (nBitPatternLength:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sType:string) (bFixedSize:bool) (bItemCannotFail:bool) (bItemWritesResult:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "oct_sqf_null_terminated_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("nBitPatternLength",nBitPatternLength :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("bFixedSize",bFixedSize :>Object);("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]
    | Decode    ->
        ST.call "acn_rust" "oct_sqf_null_terminated_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("nBitPatternLength",nBitPatternLength :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nIntItemMinSize",nIntItemMinSize :>Object);("nIntItemMaxSize",nIntItemMaxSize :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) );("bFixedSize",bFixedSize :>Object);("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]

let str_ascii_deduced (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (nTrailingBits:BigInteger) (sType:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "str_ascii_deduced_encode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("nTrailingBits",nTrailingBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "str_ascii_deduced_decode" [("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("nAsn1Max",nAsn1Max :>Object);("nTrailingBits",nTrailingBits :>Object);("sType",(if sType = null then null else ST.StrHelper sType:>Object) )]

let oct_deduced (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "oct_deduced_encode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "oct_deduced_decode" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let sqf_deduced_fix_elem (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (nIntItemSize:BigInteger) (sErrCode:string) (bItemCannotFail:bool) (bItemWritesResult:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sqf_deduced_fix_elem_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("nIntItemSize",nIntItemSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sqf_deduced_fix_elem_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("nIntItemSize",nIntItemSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]

let sqf_deduced_var_elem (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (nIntItemMinSize:BigInteger) (sErrCode:string) (bItemCannotFail:bool) (bItemWritesResult:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sqf_deduced_var_elem_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("nIntItemMinSize",nIntItemMinSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sqf_deduced_var_elem_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("sInternalItem",(if sInternalItem = null then null else ST.StrHelper sInternalItem:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("nTrailingBits",nTrailingBits :>Object);("nIntItemMinSize",nIntItemMinSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bItemCannotFail",bItemCannotFail :>Object);("bItemWritesResult",bItemWritesResult :>Object)]

let bit_string_external_field (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (noSizeMin:BigInteger option) (noSizeMax:BigInteger option) (sExtFld:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_external_field_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("noSizeMax",(if noSizeMax.IsNone then null else noSizeMax.Value:>Object) );("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_external_field_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("noSizeMax",(if noSizeMax.IsNone then null else noSizeMax.Value:>Object) );("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) )]

let bit_string_external_field_fixed_size (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_external_field_fixed_size_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_external_field_fixed_size_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) )]

let bit_string_null_terminated (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (i:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (arruNullBytes:seq<byte>) (nBitPatternLength:BigInteger) (bFixedSize:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_null_terminated_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("nBitPatternLength",nBitPatternLength :>Object);("bFixedSize",bFixedSize :>Object)]
    | Decode    ->
        ST.call "acn_rust" "bit_string_null_terminated_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("p",p :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("i",i :>Object);("noSizeMin",(if noSizeMin.IsNone then null else noSizeMin.Value:>Object) );("nSizeMax",nSizeMax :>Object);("arruNullBytes",arruNullBytes|>Seq.toArray :>Object);("nBitPatternLength",nBitPatternLength :>Object);("bFixedSize",bFixedSize :>Object)]

let RefTypeParam_tmpVar (sName:string) (sTypeDecl:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "RefTypeParam_tmpVar" [("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("sTypeDecl",(if sTypeDecl = null then null else ST.StrHelper sTypeDecl:>Object) )]

let ReferenceType1 (p:string) (sName:string) (bAcnEncodeFuncRequiresResult:bool) (arrsArgs:seq<string>) (arrsLocalPrms:seq<string>) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ReferenceType1_encode" [("p",p :>Object);("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("bAcnEncodeFuncRequiresResult",bAcnEncodeFuncRequiresResult :>Object);("arrsArgs",(arrsArgs|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsLocalPrms",(arrsLocalPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]
    | Decode    ->
        ST.call "acn_rust" "ReferenceType1_decode" [("p",p :>Object);("sName",(if sName = null then null else ST.StrHelper sName:>Object) );("bAcnEncodeFuncRequiresResult",bAcnEncodeFuncRequiresResult :>Object);("arrsArgs",(arrsArgs|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsLocalPrms",(arrsLocalPrms|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let sequence_presence_optChild (p:string) (sAcc:string) (sChName:string) (soExistVar:string option) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_presence_optChild_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_presence_optChild_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let sequence_presence_optChild_pres_acn_expression (p:string) (sAcc:string) (sChName:string) (sAcnExpression:string) (soExistVar:string option) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_acn_expression_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sAcnExpression",(if sAcnExpression = null then null else ST.StrHelper sAcnExpression:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_acn_expression_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sAcnExpression",(if sAcnExpression = null then null else ST.StrHelper sAcnExpression:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let sequence_presence_optChild_pres_bool (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_bool_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_bool_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) )]

let sequence_presence_optChild_pres_int (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) (nIntVal:BigInteger) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_int_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) );("nIntVal",nIntVal :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_int_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) );("nIntVal",nIntVal :>Object)]

let sequence_presence_optChild_pres_str (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) (sVal:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_str_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_presence_optChild_pres_str_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sExtFldName",(if sExtFldName = null then null else ST.StrHelper sExtFldName:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) )]

let acn_dec_absent_holder_guard (arrsGuards:seq<string>) (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_dec_absent_holder_guard" [("arrsGuards",(arrsGuards|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFields",(if sFields = null then null else ST.StrHelper sFields:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) )]

let acn_dec_absent_holder_fail (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_dec_absent_holder_fail" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFields",(if sFields = null then null else ST.StrHelper sFields:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) )]

let acn_dec_absent_holder_reset (sLocal:string) (sInitValue:string) (sField:string) (sHolders:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_dec_absent_holder_reset" [("sLocal",(if sLocal = null then null else ST.StrHelper sLocal:>Object) );("sInitValue",(if sInitValue = null then null else ST.StrHelper sInitValue:>Object) );("sField",(if sField = null then null else ST.StrHelper sField:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) )]

let acn_enc_absent_holder_guard (arrsGuards:seq<string>) (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) (bTestsCannotReach:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_enc_absent_holder_guard" [("arrsGuards",(arrsGuards|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFields",(if sFields = null then null else ST.StrHelper sFields:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) );("bTestsCannotReach",bTestsCannotReach :>Object)]

let acn_enc_absent_holder_no_bits () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_enc_absent_holder_no_bits" []

let acn_enc_absent_holder_fail (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) (bTestsCannotReach:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_enc_absent_holder_fail" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sFields",(if sFields = null then null else ST.StrHelper sFields:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) );("bTestsCannotReach",bTestsCannotReach :>Object)]

let sequence_save_bitStream_start (sBitStreamPositionsLocalVar:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_save_bitStream_start_encode" [("sBitStreamPositionsLocalVar",(if sBitStreamPositionsLocalVar = null then null else ST.StrHelper sBitStreamPositionsLocalVar:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_save_bitStream_start_decode" [("sBitStreamPositionsLocalVar",(if sBitStreamPositionsLocalVar = null then null else ST.StrHelper sBitStreamPositionsLocalVar:>Object) )]

let sequence_save_bitstream (sBitStreamPositionsLocalVar:string) (sChName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_save_bitstream_encode" [("sBitStreamPositionsLocalVar",(if sBitStreamPositionsLocalVar = null then null else ST.StrHelper sBitStreamPositionsLocalVar:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sequence_save_bitstream_decode" [("sBitStreamPositionsLocalVar",(if sBitStreamPositionsLocalVar = null then null else ST.StrHelper sBitStreamPositionsLocalVar:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) )]

let sequence_acn_child (sChName:string) (sChildContent:string) (sErrCode:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (bAlwaysInitialized:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_acn_child_encode" [("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("bAlwaysInitialized",bAlwaysInitialized :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_acn_child_decode" [("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("bAlwaysInitialized",bAlwaysInitialized :>Object)]

let sequence_mandatory_child (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (soSaveBitStrmPosStatement:string option) (sChildTypedef:string) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_mandatory_child_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_mandatory_child_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]

let sequence_always_present_child (p:string) (sAcc:string) (sChName:string) (soChildContent:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_always_present_child_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soChildContent",(if soChildContent.IsNone then null else ST.StrHelper soChildContent.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_always_present_child_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soChildContent",(if soChildContent.IsNone then null else ST.StrHelper soChildContent.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]

let sequence_always_absent_child (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_always_absent_child_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_always_absent_child_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object)]

let sequence_optional_child (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (soExistVar:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_optional_child_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_optional_child_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]

let sequence_default_child (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (sInitWithDefaultValue:string) (soExistVar:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sequence_default_child_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sInitWithDefaultValue",(if sInitWithDefaultValue = null then null else ST.StrHelper sInitWithDefaultValue:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]
    | Decode    ->
        ST.call "acn_rust" "sequence_default_child_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sInitWithDefaultValue",(if sInitWithDefaultValue = null then null else ST.StrHelper sInitWithDefaultValue:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) );("soChildExpr",(if soChildExpr.IsNone then null else ST.StrHelper soChildExpr.Value:>Object) );("sChildTypedef",(if sChildTypedef = null then null else ST.StrHelper sChildTypedef:>Object) );("soSaveBitStrmPosStatement",(if soSaveBitStrmPosStatement.IsNone then null else ST.StrHelper soSaveBitStrmPosStatement.Value:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("bChildHasAcnChildrenToReturn",bChildHasAcnChildrenToReturn :>Object);("soAlignmentCode",(if soAlignmentCode.IsNone then null else ST.StrHelper soAlignmentCode.Value:>Object) );("bInlineRequired",bInlineRequired :>Object)]

let sequence_call_post_encoding_function (p:string) (sFncName:string) (sBitStreamStartPos:string) (sBitStreamPositionsNullPos:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sequence_call_post_encoding_function" [("p",p :>Object);("sFncName",(if sFncName = null then null else ST.StrHelper sFncName:>Object) );("sBitStreamStartPos",(if sBitStreamStartPos = null then null else ST.StrHelper sBitStreamStartPos:>Object) );("sBitStreamPositionsNullPos",(if sBitStreamPositionsNullPos = null then null else ST.StrHelper sBitStreamPositionsNullPos:>Object) )]

let sequence_call_post_decoding_validator (p:string) (sFncName:string) (sBitStreamStartPos:string) (sBitStreamPositionsNullPos:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sequence_call_post_decoding_validator" [("p",p :>Object);("sFncName",(if sFncName = null then null else ST.StrHelper sFncName:>Object) );("sBitStreamStartPos",(if sBitStreamStartPos = null then null else ST.StrHelper sBitStreamStartPos:>Object) );("sBitStreamPositionsNullPos",(if sBitStreamPositionsNullPos = null then null else ST.StrHelper sBitStreamPositionsNullPos:>Object) )]

let sequence_call_post_encoding_function_prototype (sTypedefName:string) (sFncName:string) (sExtFuncsPositionsTypeName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sequence_call_post_encoding_function_prototype" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("sFncName",(if sFncName = null then null else ST.StrHelper sFncName:>Object) );("sExtFuncsPositionsTypeName",(if sExtFuncsPositionsTypeName = null then null else ST.StrHelper sExtFuncsPositionsTypeName:>Object) )]

let sequence_call_post_decoding_validator_prototype (sTypedefName:string) (sFncName:string) (sExtFuncsPositionsTypeName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sequence_call_post_decoding_validator_prototype" [("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("sFncName",(if sFncName = null then null else ST.StrHelper sFncName:>Object) );("sExtFuncsPositionsTypeName",(if sExtFuncsPositionsTypeName = null then null else ST.StrHelper sExtFuncsPositionsTypeName:>Object) )]

let ChoiceChildAlwaysAbsent (p:string) (sAcc:string) (sChildID:string) (nChildIndex:BigInteger) (sErrorCodeName:string) (sChoiceTypeName:string) (sCaseLabel:string) (soCovExempt:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ChoiceChildAlwaysAbsent_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("nChildIndex",nChildIndex :>Object);("sErrorCodeName",(if sErrorCodeName = null then null else ST.StrHelper sErrorCodeName:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sCaseLabel",(if sCaseLabel = null then null else ST.StrHelper sCaseLabel:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ChoiceChildAlwaysAbsent_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("nChildIndex",nChildIndex :>Object);("sErrorCodeName",(if sErrorCodeName = null then null else ST.StrHelper sErrorCodeName:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sCaseLabel",(if sCaseLabel = null then null else ST.StrHelper sCaseLabel:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let ChoiceChild (p:string) (sAcc:string) (sChildID:string) (nChildIndex:BigInteger) (nIndexSizeInBits:BigInteger) (nLastItemIndex:BigInteger) (sChildContent:string) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ChoiceChild_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("nChildIndex",nChildIndex :>Object);("nIndexSizeInBits",nIndexSizeInBits :>Object);("nLastItemIndex",nLastItemIndex :>Object);("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ChoiceChild_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("nChildIndex",nChildIndex :>Object);("nIndexSizeInBits",nIndexSizeInBits :>Object);("nLastItemIndex",nLastItemIndex :>Object);("sChildContent",(if sChildContent = null then null else ST.StrHelper sChildContent:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) )]

let Choice (p:string) (sAcc:string) (arrsChildren:seq<string>) (nLastItemIndex:BigInteger) (sChoiceIndexName:string) (td:FE_ChoiceTypeDefinition) (nIndexSizeInBits:BigInteger) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Choice_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("nLastItemIndex",nLastItemIndex :>Object);("sChoiceIndexName",(if sChoiceIndexName = null then null else ST.StrHelper sChoiceIndexName:>Object) );("td",td :>Object);("nIndexSizeInBits",nIndexSizeInBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Choice_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("nLastItemIndex",nLastItemIndex :>Object);("sChoiceIndexName",(if sChoiceIndexName = null then null else ST.StrHelper sChoiceIndexName:>Object) );("td",td :>Object);("nIndexSizeInBits",nIndexSizeInBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let ChoiceChild_preWhen (p:string) (sAcc:string) (sChildID:string) (sChildBody:string) (arrsConditions:seq<string>) (bFirst:bool) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bCoveringLast:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ChoiceChild_preWhen_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("sChildBody",(if sChildBody = null then null else ST.StrHelper sChildBody:>Object) );("arrsConditions",(arrsConditions|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bFirst",bFirst :>Object);("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bCoveringLast",bCoveringLast :>Object)]
    | Decode    ->
        ST.call "acn_rust" "ChoiceChild_preWhen_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("sChildBody",(if sChildBody = null then null else ST.StrHelper sChildBody:>Object) );("arrsConditions",(arrsConditions|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bFirst",bFirst :>Object);("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) );("bIsPrimitive",bIsPrimitive :>Object);("arrsAcnParams",(arrsAcnParams|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bCoveringLast",bCoveringLast :>Object)]

let ChoiceChild_preWhen_bool_condition (sExtFld:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceChild_preWhen_bool_condition" [("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) )]

let ChoiceChild_preWhen_int_condition (sExtFld:string) (sVal:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceChild_preWhen_int_condition" [("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) )]

let ChoiceChild_preWhen_str_condition (sExtFld:string) (sVal:string) (arrsNullChars:seq<string>) (arruVal:seq<byte>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceChild_preWhen_str_condition" [("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("sVal",(if sVal = null then null else ST.StrHelper sVal:>Object) );("arrsNullChars",(arrsNullChars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arruVal",arruVal|>Seq.toArray :>Object)]

let Choice_preWhen (p:string) (sAcc:string) (arrsChildren:seq<string>) (td:FE_ChoiceTypeDefinition) (sErrCode:string) (soCovExempt:string option) (bCovered:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Choice_preWhen_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("td",td :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("bCovered",bCovered :>Object)]
    | Decode    ->
        ST.call "acn_rust" "Choice_preWhen_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("td",td :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("bCovered",bCovered :>Object)]

let ChoiceChild_Enum (p:string) (sAcc:string) (sEnmName:string) (sChildID:string) (sChildBody:string) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "ChoiceChild_Enum_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sEnmName",(if sEnmName = null then null else ST.StrHelper sEnmName:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("sChildBody",(if sChildBody = null then null else ST.StrHelper sChildBody:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "ChoiceChild_Enum_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sEnmName",(if sEnmName = null then null else ST.StrHelper sEnmName:>Object) );("sChildID",(if sChildID = null then null else ST.StrHelper sChildID:>Object) );("sChildBody",(if sChildBody = null then null else ST.StrHelper sChildBody:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("sChildTypeDef",(if sChildTypeDef = null then null else ST.StrHelper sChildTypeDef:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sChildInitExpr",(if sChildInitExpr = null then null else ST.StrHelper sChildInitExpr:>Object) )]

let Choice_Enum (p:string) (sAcc:string) (arrsChildren:seq<string>) (sEnmExtFld:string) (td:FE_ChoiceTypeDefinition) (sErrCode:string) (bIsDeferred:bool) (soCovExempt:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "Choice_Enum_encode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sEnmExtFld",(if sEnmExtFld = null then null else ST.StrHelper sEnmExtFld:>Object) );("td",td :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bIsDeferred",bIsDeferred :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "Choice_Enum_decode" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sEnmExtFld",(if sEnmExtFld = null then null else ST.StrHelper sEnmExtFld:>Object) );("td",td :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bIsDeferred",bIsDeferred :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let SizeDependency (v:string) (sCount:string) (nMin:BigInteger) (nMax:BigInteger) (bCheckRange:bool) (bCheckMin:bool) (sTypedefName:string) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "SizeDependency" [("v",v :>Object);("sCount",(if sCount = null then null else ST.StrHelper sCount:>Object) );("nMin",nMin :>Object);("nMax",nMax :>Object);("bCheckRange",bCheckRange :>Object);("bCheckMin",bCheckMin :>Object);("sTypedefName",(if sTypedefName = null then null else ST.StrHelper sTypedefName:>Object) );("bSetInitFlag",bSetInitFlag :>Object)]

let SizeDependencyFixedSize (v:string) (nFixedSize:BigInteger) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "SizeDependencyFixedSize" [("v",v :>Object);("nFixedSize",nFixedSize :>Object);("bSetInitFlag",bSetInitFlag :>Object)]

let ChoiceDependencyEnum_Item (v:string) (sChildCID:string) (sChildCIDHolder:string) (sEnumCName:string) (nChoiceIdx:BigInteger) (bIsOptional:bool) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceDependencyEnum_Item" [("v",v :>Object);("sChildCID",(if sChildCID = null then null else ST.StrHelper sChildCID:>Object) );("sChildCIDHolder",(if sChildCIDHolder = null then null else ST.StrHelper sChildCIDHolder:>Object) );("sEnumCName",(if sEnumCName = null then null else ST.StrHelper sEnumCName:>Object) );("nChoiceIdx",nChoiceIdx :>Object);("bIsOptional",bIsOptional :>Object);("bSetInitFlag",bSetInitFlag :>Object)]

let ChoiceDependencyEnum (sV:string) (sChPath:string) (sAcc:string) (arrsChoiceEnumItems:seq<string>) (bIsOptional:bool) (sDefaultExpr:string) (soCovExempt:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceDependencyEnum" [("sV",(if sV = null then null else ST.StrHelper sV:>Object) );("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChoiceEnumItems",(arrsChoiceEnumItems|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bIsOptional",bIsOptional :>Object);("sDefaultExpr",(if sDefaultExpr = null then null else ST.StrHelper sDefaultExpr:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let PresenceDependency (v:string) (sSeqPath:string) (sAcc:string) (sChildName:string) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "PresenceDependency" [("v",v :>Object);("sSeqPath",(if sSeqPath = null then null else ST.StrHelper sSeqPath:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) );("bSetInitFlag",bSetInitFlag :>Object)]

let ChoiceDependencyIntPres_child (v:string) (sChildNamePresent:string) (sChildRetVal:string) (sChoiceTypeName:string) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceDependencyIntPres_child" [("v",v :>Object);("sChildNamePresent",(if sChildNamePresent = null then null else ST.StrHelper sChildNamePresent:>Object) );("sChildRetVal",(if sChildRetVal = null then null else ST.StrHelper sChildRetVal:>Object) );("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("bSetInitFlag",bSetInitFlag :>Object)]

let ChoiceDependencyStrPres_child (v:string) (sChildNamePresent:string) (sChildRetVal:string) (arruChildRetValBytes:seq<byte>) (arrsNullChars:seq<string>) (sChoiceTypeName:string) (sInsertedFieldTypeName:string) (bSetInitFlag:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceDependencyStrPres_child" [("v",v :>Object);("sChildNamePresent",(if sChildNamePresent = null then null else ST.StrHelper sChildNamePresent:>Object) );("sChildRetVal",(if sChildRetVal = null then null else ST.StrHelper sChildRetVal:>Object) );("arruChildRetValBytes",arruChildRetValBytes|>Seq.toArray :>Object);("arrsNullChars",(arrsNullChars|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("sInsertedFieldTypeName",(if sInsertedFieldTypeName = null then null else ST.StrHelper sInsertedFieldTypeName:>Object) );("bSetInitFlag",bSetInitFlag :>Object)]

let ChoiceDependencyPres (v:string) (sChPath:string) (sAcc:string) (arrsChoiceItems:seq<string>) (sChoiceTypeName:string) (soCovExempt:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "ChoiceDependencyPres" [("v",v :>Object);("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChoiceItems",(arrsChoiceItems|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sChoiceTypeName",(if sChoiceTypeName = null then null else ST.StrHelper sChoiceTypeName:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let MultiAcnUpdate_checkEqual_pri0 (p1:string) (p2:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_checkEqual_pri0" [("p1",p1 :>Object);("p2",p2 :>Object)]

let MultiAcnUpdate_checkEqual_str0 (p1:string) (p2:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_checkEqual_str0" [("p1",p1 :>Object);("p2",p2 :>Object)]

let MultiAcnUpdate_get_first_init_value_pri (sV0:string) (sVi:string) (sChPath:string) (bIsFirst:bool) (bIsSingleElement:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_get_first_init_value_pri" [("sV0",(if sV0 = null then null else ST.StrHelper sV0:>Object) );("sVi",(if sVi = null then null else ST.StrHelper sVi:>Object) );("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("bIsFirst",bIsFirst :>Object);("bIsSingleElement",bIsSingleElement :>Object)]

let MultiAcnUpdate_get_first_init_value_str (sV0:string) (sVi:string) (sChPath:string) (bIsFirst:bool) (bIsSingleElement:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_get_first_init_value_str" [("sV0",(if sV0 = null then null else ST.StrHelper sV0:>Object) );("sVi",(if sVi = null then null else ST.StrHelper sVi:>Object) );("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("bIsFirst",bIsFirst :>Object);("bIsSingleElement",bIsSingleElement :>Object)]

let MultiAcnUpdate_checkEqual_pri (sV0:string) (sVi:string) (sChPath:string) (bIsAlwaysInit:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_checkEqual_pri" [("sV0",(if sV0 = null then null else ST.StrHelper sV0:>Object) );("sVi",(if sVi = null then null else ST.StrHelper sVi:>Object) );("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("bIsAlwaysInit",bIsAlwaysInit :>Object)]

let MultiAcnUpdate_checkEqual_str (sV0:string) (sVi:string) (sChPath:string) (bIsAlwaysInit:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate_checkEqual_str" [("sV0",(if sV0 = null then null else ST.StrHelper sV0:>Object) );("sVi",(if sVi = null then null else ST.StrHelper sVi:>Object) );("sChPath",(if sChPath = null then null else ST.StrHelper sChPath:>Object) );("bIsAlwaysInit",bIsAlwaysInit :>Object)]

let MultiAcnUpdate (v:string) (sV0:string) (sErrCode:string) (arrsLocalDeclarations:seq<string>) (arrsLocalUpdateStatements:seq<string>) (arrsGetFirstIntValue:seq<string>) (bIsFirstIntValueSingle:bool) (arrsLocalCheckEquality:seq<string>) (sDefaultExpr:string) (bSetInitFlag:bool) (bNoSourceDefault:bool) (bNoSourceLeavesUnset:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "MultiAcnUpdate" [("v",v :>Object);("sV0",(if sV0 = null then null else ST.StrHelper sV0:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("arrsLocalDeclarations",(arrsLocalDeclarations|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsLocalUpdateStatements",(arrsLocalUpdateStatements|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsGetFirstIntValue",(arrsGetFirstIntValue|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bIsFirstIntValueSingle",bIsFirstIntValueSingle :>Object);("arrsLocalCheckEquality",(arrsLocalCheckEquality|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDefaultExpr",(if sDefaultExpr = null then null else ST.StrHelper sDefaultExpr:>Object) );("bSetInitFlag",bSetInitFlag :>Object);("bNoSourceDefault",bNoSourceDefault :>Object);("bNoSourceLeavesUnset",bNoSourceLeavesUnset :>Object)]

let checkAccessPath (arrsCheckPaths:seq<string>) (sUpdateStatement:string) (v:string) (sInitExpr:string) (bDefaultWhenAbsent:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "checkAccessPath" [("arrsCheckPaths",(arrsCheckPaths|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sUpdateStatement",(if sUpdateStatement = null then null else ST.StrHelper sUpdateStatement:>Object) );("v",v :>Object);("sInitExpr",(if sInitExpr = null then null else ST.StrHelper sInitExpr:>Object) );("bDefaultWhenAbsent",bDefaultWhenAbsent :>Object)]

let SizeDependency_oct_str_containing (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (v:string) (bIsOctet:bool) (sInner:string) (sLocalVarType:string) (bSetInitFlag:bool) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "SizeDependency_oct_str_containing" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sReqBytesForUperEncoding",(if sReqBytesForUperEncoding = null then null else ST.StrHelper sReqBytesForUperEncoding:>Object) );("v",v :>Object);("bIsOctet",bIsOctet :>Object);("sInner",(if sInner = null then null else ST.StrHelper sInner:>Object) );("sLocalVarType",(if sLocalVarType = null then null else ST.StrHelper sLocalVarType:>Object) );("bSetInitFlag",bSetInitFlag :>Object);("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object)]

let octet_string_containing_ext_field_func (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (nReqBytes:BigInteger) (sExtField:string) (sErrCode:string) (soInner:string option) (bDeducedContent:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_ext_field_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sReqBytesForUperEncoding",(if sReqBytesForUperEncoding = null then null else ST.StrHelper sReqBytesForUperEncoding:>Object) );("nReqBytes",nReqBytes :>Object);("sExtField",(if sExtField = null then null else ST.StrHelper sExtField:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soInner",(if soInner.IsNone then null else ST.StrHelper soInner.Value:>Object) );("bDeducedContent",bDeducedContent :>Object)]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_ext_field_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sReqBytesForUperEncoding",(if sReqBytesForUperEncoding = null then null else ST.StrHelper sReqBytesForUperEncoding:>Object) );("nReqBytes",nReqBytes :>Object);("sExtField",(if sExtField = null then null else ST.StrHelper sExtField:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soInner",(if soInner.IsNone then null else ST.StrHelper soInner.Value:>Object) );("bDeducedContent",bDeducedContent :>Object)]

let octet_string_containing_deferred_func (p:string) (sFuncName:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bDeducedContent:bool) (bCannotFail:bool) (soFixedOctets:string option) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (arrnPadResidues:seq<BigInteger>) (soGuardedPatch:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("bCannotFail",bCannotFail :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("bCannotFail",bCannotFail :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]

let octet_string_containing_deferred_fixed_func (p:string) (sFuncName:string) (nOctets:BigInteger) (sErrCode:string) (soFixedOctets:string option) (soNoCheckNote:string option) (noContentsMaxBits:BigInteger option) (soCallNote:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_fixed_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nOctets",nOctets :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("noContentsMaxBits",(if noContentsMaxBits.IsNone then null else noContentsMaxBits.Value:>Object) );("soCallNote",(if soCallNote.IsNone then null else ST.StrHelper soCallNote.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_fixed_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nOctets",nOctets :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("noContentsMaxBits",(if noContentsMaxBits.IsNone then null else noContentsMaxBits.Value:>Object) );("soCallNote",(if soCallNote.IsNone then null else ST.StrHelper soCallNote.Value:>Object) )]

let octet_string_containing_deferred_embedded_func (p:string) (sFuncName:string) (nMinSize:BigInteger) (nMaxSize:BigInteger) (nBits:BigInteger) (sErrCode:string) (bDeducedContent:bool) (soFixedOctets:string option) (soCovExempt:string option) (soCovExemptFits:string option) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_embedded_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("nBits",nBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soCovExemptFits",(if soCovExemptFits.IsNone then null else ST.StrHelper soCovExemptFits.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object)]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_embedded_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("nBits",nBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soCovExemptFits",(if soCovExemptFits.IsNone then null else ST.StrHelper soCovExemptFits.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object)]

let octet_string_containing_deferred_wrapper (sBody:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bDeducedContent:bool) (bCannotFail:bool) (soFixedOctets:string option) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (arrnPadResidues:seq<BigInteger>) (soGuardedPatch:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_wrapper_encode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("bCannotFail",bCannotFail :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_deferred_wrapper_decode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("bCannotFail",bCannotFail :>Object);("soFixedOctets",(if soFixedOctets.IsNone then null else ST.StrHelper soFixedOctets.Value:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]

let bit_string_containing_deferred_func (p:string) (sFuncName:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bCannotFail:bool) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (soGuardedPatch:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]

let bit_string_containing_deferred_fixed_func (p:string) (sFuncName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_fixed_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_fixed_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) )]

let bit_string_containing_deferred_embedded_func (p:string) (sFuncName:string) (nMinSize:BigInteger) (nMaxSize:BigInteger) (nBits:BigInteger) (sErrCode:string) (soNoCheckNote:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_embedded_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("nBits",nBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_embedded_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("nBits",nBits :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) )]

let bit_string_containing_deferred_wrapper (sBody:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bCannotFail:bool) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (soGuardedPatch:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_wrapper_encode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_deferred_wrapper_decode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) );("sDetParamName",(if sDetParamName = null then null else ST.StrHelper sDetParamName:>Object) );("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("nMaxRegion",nMaxRegion :>Object);("soGuardedPatch",(if soGuardedPatch.IsNone then null else ST.StrHelper soGuardedPatch.Value:>Object) )]

let bit_string_containing_ext_field_func (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (sReqBitsForUperEncoding:string) (nReqBits:BigInteger) (sExtField:string) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_ext_field_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sReqBytesForUperEncoding",(if sReqBytesForUperEncoding = null then null else ST.StrHelper sReqBytesForUperEncoding:>Object) );("sReqBitsForUperEncoding",(if sReqBitsForUperEncoding = null then null else ST.StrHelper sReqBitsForUperEncoding:>Object) );("nReqBits",nReqBits :>Object);("sExtField",(if sExtField = null then null else ST.StrHelper sExtField:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_ext_field_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sReqBytesForUperEncoding",(if sReqBytesForUperEncoding = null then null else ST.StrHelper sReqBytesForUperEncoding:>Object) );("sReqBitsForUperEncoding",(if sReqBitsForUperEncoding = null then null else ST.StrHelper sReqBitsForUperEncoding:>Object) );("nReqBits",nReqBits :>Object);("sExtField",(if sExtField = null then null else ST.StrHelper sExtField:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let rtlModuleName () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "rtlModuleName" []

let sparkAnnotations (sTypeDefName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "sparkAnnotations_encode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "sparkAnnotations_decode" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) )]

let sparkAnnotations_deducedFixed (sTypeDefName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotations_deducedFixed" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) )]

let octet_string_containing_func (p:string) (sFuncName:string) (sContainedType:string) (sReqBytesForAcnEncoding:string) (nBits:BigInteger) (nMinSize:BigInteger) (nMaxSize:BigInteger) (bFixedSize:bool) (sErrCode:string) (bDeducedContent:bool) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "octet_string_containing_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sContainedType",(if sContainedType = null then null else ST.StrHelper sContainedType:>Object) );("sReqBytesForAcnEncoding",(if sReqBytesForAcnEncoding = null then null else ST.StrHelper sReqBytesForAcnEncoding:>Object) );("nBits",nBits :>Object);("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("bFixedSize",bFixedSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object)]
    | Decode    ->
        ST.call "acn_rust" "octet_string_containing_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sContainedType",(if sContainedType = null then null else ST.StrHelper sContainedType:>Object) );("sReqBytesForAcnEncoding",(if sReqBytesForAcnEncoding = null then null else ST.StrHelper sReqBytesForAcnEncoding:>Object) );("nBits",nBits :>Object);("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("bFixedSize",bFixedSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bDeducedContent",bDeducedContent :>Object);("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) );("arrnPadResidues",arrnPadResidues|>Seq.toArray :>Object)]

let bit_string_containing_func (p:string) (sFuncName:string) (sContainedType:string) (sReqBytesForAcnEncoding:string) (sReqBitsForUperEncoding:string) (nBits:BigInteger) (nMinSize:BigInteger) (nMaxSize:BigInteger) (bFixedSize:bool) (sErrCode:string) (soNoCheckNote:string option) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "bit_string_containing_func_encode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sContainedType",(if sContainedType = null then null else ST.StrHelper sContainedType:>Object) );("sReqBytesForAcnEncoding",(if sReqBytesForAcnEncoding = null then null else ST.StrHelper sReqBytesForAcnEncoding:>Object) );("sReqBitsForUperEncoding",(if sReqBitsForUperEncoding = null then null else ST.StrHelper sReqBitsForUperEncoding:>Object) );("nBits",nBits :>Object);("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("bFixedSize",bFixedSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "bit_string_containing_func_decode" [("p",p :>Object);("sFuncName",(if sFuncName = null then null else ST.StrHelper sFuncName:>Object) );("sContainedType",(if sContainedType = null then null else ST.StrHelper sContainedType:>Object) );("sReqBytesForAcnEncoding",(if sReqBytesForAcnEncoding = null then null else ST.StrHelper sReqBytesForAcnEncoding:>Object) );("sReqBitsForUperEncoding",(if sReqBitsForUperEncoding = null then null else ST.StrHelper sReqBitsForUperEncoding:>Object) );("nBits",nBits :>Object);("nMinSize",nMinSize :>Object);("nMaxSize",nMaxSize :>Object);("bFixedSize",bFixedSize :>Object);("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("soNoCheckNote",(if soNoCheckNote.IsNone then null else ST.StrHelper soNoCheckNote.Value:>Object) )]

let acn_deferred_det_declare (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_declare_encode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_declare_decode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_init_value (sInitFuncName:string) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_init_value_encode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_init_value_decode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_init_ptr (sInitFuncName:string) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_init_ptr_encode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_init_ptr_decode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_patch_value (sPatchFuncName:string) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_patch_ptr (sPatchFuncName:string) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_init_value_with_size (sInitFuncName:string) (nBits:BigInteger) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_init_value_with_size_encode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_init_value_with_size_decode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_init_ptr_with_size (sInitFuncName:string) (nBits:BigInteger) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_init_ptr_with_size_encode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_init_ptr_with_size_decode" [("sInitFuncName",(if sInitFuncName = null then null else ST.StrHelper sInitFuncName:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_patch_value_with_size (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_with_size_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_with_size_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_patch_ptr_with_size (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_with_size_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_with_size_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_patch_value_str (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_str_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_value_str_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_patch_ptr_str (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_str_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_ptr_str_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_formal_param (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_formal_param_encode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_formal_param_decode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_actual_param (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_actual_param_encode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_actual_param_decode" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_save_pos (sVarName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_save_pos_encode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_save_pos_decode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) )]

let acn_deferred_det_distance_bytes (sStart:string) (sEnd:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_distance_bytes_encode" [("sStart",(if sStart = null then null else ST.StrHelper sStart:>Object) );("sEnd",(if sEnd = null then null else ST.StrHelper sEnd:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_distance_bytes_decode" [("sStart",(if sStart = null then null else ST.StrHelper sStart:>Object) );("sEnd",(if sEnd = null then null else ST.StrHelper sEnd:>Object) )]

let acn_deferred_det_kind_access (p:string) (sAcc:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_kind_access" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) )]

let acn_deferred_det_value_presence_bool (p:string) (sAcc:string) (sChildName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_value_presence_bool" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sChildName",(if sChildName = null then null else ST.StrHelper sChildName:>Object) )]

let acn_deferred_det_switch_case_int (sCaseName:string) (sVarName:string) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_switch_case_int" [("sCaseName",(if sCaseName = null then null else ST.StrHelper sCaseName:>Object) );("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let acn_deferred_det_switch_int (sVarName:string) (sKindAccess:string) (arrsCaseItems:seq<string>) (soCovExempt:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_switch_int" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sKindAccess",(if sKindAccess = null then null else ST.StrHelper sKindAccess:>Object) );("arrsCaseItems",(arrsCaseItems|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let acn_deferred_det_switch_case_str (sCaseName:string) (sVarName:string) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_switch_case_str" [("sCaseName",(if sCaseName = null then null else ST.StrHelper sCaseName:>Object) );("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let acn_deferred_det_switch_str (sVarName:string) (sKindAccess:string) (arrsCaseItems:seq<string>) (soCovExempt:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_switch_str" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("sKindAccess",(if sKindAccess = null then null else ST.StrHelper sKindAccess:>Object) );("arrsCaseItems",(arrsCaseItems|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let acn_deferred_det_fallback_omitted (sDetName:string) (sConsumer:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_fallback_omitted" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sConsumer",(if sConsumer = null then null else ST.StrHelper sConsumer:>Object) )]

let acn_deferred_det_fallback_value (sPatchFuncName:string) (sDefaultVal:string) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_fallback_value_with_size (sPatchFuncName:string) (sDefaultVal:string) (nBits:BigInteger) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_with_size_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_with_size_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_fallback_value_str (sPatchFuncName:string) (sDefaultVal:string) (nBits:BigInteger) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_str_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_value_str_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("sDefaultVal",(if sDefaultVal = null then null else ST.StrHelper sDefaultVal:>Object) );("nBits",nBits :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_patch_bits_value (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_bits_value_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_bits_value_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_patch_bits_ptr (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_bits_ptr_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_patch_bits_ptr_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("bCannotFail",bCannotFail :>Object);("bSameValue",bSameValue :>Object);("bProved",bProved :>Object)]

let acn_deferred_det_fallback_bits (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_bits_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_bits_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("nBits",nBits :>Object);("sTag",(if sTag = null then null else ST.StrHelper sTag:>Object) );("arrsEncTable",(arrsEncTable|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_copy_tmp (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_copy_signed_tmp (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_signed_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_signed_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_copy_bool_tmp (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_bool_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_bool_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_copy_enum_tmp (sDetAccess:string) (sTmpName:string) (sEnumTypeName:string) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("sEnumTypeName",(if sEnumTypeName = null then null else ST.StrHelper sEnumTypeName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("sEnumTypeName",(if sEnumTypeName = null then null else ST.StrHelper sEnumTypeName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_enum_wire_case (sItemName:string) (sDetAccess:string) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_enum_wire_case" [("sItemName",(if sItemName = null then null else ST.StrHelper sItemName:>Object) );("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let acn_deferred_det_copy_enum_number_tmp (sDetAccess:string) (sTmpName:string) (sNumberName:string) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_number_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("sNumberName",(if sNumberName = null then null else ST.StrHelper sNumberName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_number_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("sNumberName",(if sNumberName = null then null else ST.StrHelper sNumberName:>Object) );("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_copy_enum_wire_tmp (sDetAccess:string) (sTmpName:string) (arrsCases:seq<string>) (bReadCannotFail:bool) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_wire_tmp_encode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("arrsCases",(arrsCases|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bReadCannotFail",bReadCannotFail :>Object)]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_copy_enum_wire_tmp_decode" [("sDetAccess",(if sDetAccess = null then null else ST.StrHelper sDetAccess:>Object) );("sTmpName",(if sTmpName = null then null else ST.StrHelper sTmpName:>Object) );("arrsCases",(arrsCases|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bReadCannotFail",bReadCannotFail :>Object)]

let acn_deferred_det_access_value (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_access_value" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_access_ptr (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_access_ptr" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_access_bool_ptr (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_access_bool_ptr" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_access_str_value (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_access_str_value" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_access_str_ptr (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_access_str_ptr" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_relative_access (sRootId:string) (sFieldPath:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_relative_access" [("sRootId",(if sRootId = null then null else ST.StrHelper sRootId:>Object) );("sFieldPath",(if sFieldPath = null then null else ST.StrHelper sFieldPath:>Object) )]

let acn_deferred_det_uper_offset_sub (sValue:string) (sOffset:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_uper_offset_sub" [("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sOffset",(if sOffset = null then null else ST.StrHelper sOffset:>Object) )]

let acn_deferred_det_uper_offset_add (sValue:string) (sOffset:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_uper_offset_add" [("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sOffset",(if sOffset = null then null else ST.StrHelper sOffset:>Object) )]

let acn_deferred_det_mapped_value (sValue:string) (sMF:string) (soMFM:string option) (sRtlType:string) (bToUInt:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_mapped_value" [("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sMF",(if sMF = null then null else ST.StrHelper sMF:>Object) );("soMFM",(if soMFM.IsNone then null else ST.StrHelper soMFM.Value:>Object) );("sRtlType",(if sRtlType = null then null else ST.StrHelper sRtlType:>Object) );("bToUInt",bToUInt :>Object)]

let acn_deferred_det_ref_to_signed (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_ref_to_signed" [("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let acn_deferred_det_mapped_guard (sTmpType:string) (sMappedValue:string) (soMin:string option) (soMax:string option) (sErrCode:string) (sInStream:string) (sPatchCall:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_mapped_guard" [("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("sMappedValue",(if sMappedValue = null then null else ST.StrHelper sMappedValue:>Object) );("soMin",(if soMin.IsNone then null else ST.StrHelper soMin.Value:>Object) );("soMax",(if soMax.IsNone then null else ST.StrHelper soMax.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) );("sInStream",(if sInStream = null then null else ST.StrHelper sInStream:>Object) );("sPatchCall",(if sPatchCall = null then null else ST.StrHelper sPatchCall:>Object) )]

let acn_deferred_det_mapped_tmp (sTmpType:string) (bToUInt:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_mapped_tmp" [("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("bToUInt",bToUInt :>Object)]

let acn_deferred_det_fallback_mapped_value (sPatchFuncName:string) (soNBits:string option) (sDetName:string) (sTmpType:string) (sMappedValue:string) (sPatchValue:string) (soMin:string option) (soMax:string option) (sErrCode:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_mapped_value_encode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("sMappedValue",(if sMappedValue = null then null else ST.StrHelper sMappedValue:>Object) );("sPatchValue",(if sPatchValue = null then null else ST.StrHelper sPatchValue:>Object) );("soMin",(if soMin.IsNone then null else ST.StrHelper soMin.Value:>Object) );("soMax",(if soMax.IsNone then null else ST.StrHelper soMax.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "acn_deferred_det_fallback_mapped_value_decode" [("sPatchFuncName",(if sPatchFuncName = null then null else ST.StrHelper sPatchFuncName:>Object) );("soNBits",(if soNBits.IsNone then null else ST.StrHelper soNBits.Value:>Object) );("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sTmpType",(if sTmpType = null then null else ST.StrHelper sTmpType:>Object) );("sMappedValue",(if sMappedValue = null then null else ST.StrHelper sMappedValue:>Object) );("sPatchValue",(if sPatchValue = null then null else ST.StrHelper sPatchValue:>Object) );("soMin",(if soMin.IsNone then null else ST.StrHelper soMin.Value:>Object) );("soMax",(if soMax.IsNone then null else ST.StrHelper soMax.Value:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let acn_deferred_det_bool_pattern_value (sValue:string) (sTrueValue:string) (sFalseValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_bool_pattern_value" [("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) );("sTrueValue",(if sTrueValue = null then null else ST.StrHelper sTrueValue:>Object) );("sFalseValue",(if sFalseValue = null then null else ST.StrHelper sFalseValue:>Object) )]

let acn_deferred_det_patch_loop (sIdx:string) (sLength:string) (sBody:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_patch_loop" [("sIdx",(if sIdx = null then null else ST.StrHelper sIdx:>Object) );("sLength",(if sLength = null then null else ST.StrHelper sLength:>Object) );("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) )]

let acn_deferred_det_preblock_wrap (sPreBlock:string) (sPatchCall:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_preblock_wrap" [("sPreBlock",(if sPreBlock = null then null else ST.StrHelper sPreBlock:>Object) );("sPatchCall",(if sPatchCall = null then null else ST.StrHelper sPatchCall:>Object) )]

let acn_deferred_det_optional_producer_check (sParent:string) (sAcc:string) (sProducer:string) (sConsumer:string) (sErrCode:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_optional_producer_check" [("sParent",(if sParent = null then null else ST.StrHelper sParent:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sProducer",(if sProducer = null then null else ST.StrHelper sProducer:>Object) );("sConsumer",(if sConsumer = null then null else ST.StrHelper sConsumer:>Object) );("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let acn_deferred_det_optional_producer_wrap (sParent:string) (sAcc:string) (sProducer:string) (sBody:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_optional_producer_wrap" [("sParent",(if sParent = null then null else ST.StrHelper sParent:>Object) );("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("sProducer",(if sProducer = null then null else ST.StrHelper sProducer:>Object) );("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) )]

let acn_deferred_det_type_name () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_type_name" []

let acn_deferred_det_init_expr () =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_init_expr" []

let acn_deferred_det_in_stream_value (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_in_stream_value" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_in_stream_ptr (sDetName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_in_stream_ptr" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) )]

let acn_deferred_det_mark_in_stream (sInStream:string) (sField:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_mark_in_stream" [("sInStream",(if sInStream = null then null else ST.StrHelper sInStream:>Object) );("sField",(if sField = null then null else ST.StrHelper sField:>Object) )]

let acn_deferred_det_reset (sDetName:string) (sField:string) (sHolders:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "acn_deferred_det_reset" [("sDetName",(if sDetName = null then null else ST.StrHelper sDetName:>Object) );("sField",(if sField = null then null else ST.StrHelper sField:>Object) );("sHolders",(if sHolders = null then null else ST.StrHelper sHolders:>Object) )]

let AcnIntFullRange (p:string) (sKind:string) (sWidth:string) (sSsuffix:string) (noBits:BigInteger option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "AcnIntFullRange" [("p",p :>Object);("sKind",(if sKind = null then null else ST.StrHelper sKind:>Object) );("sWidth",(if sWidth = null then null else ST.StrHelper sWidth:>Object) );("sSsuffix",(if sSsuffix = null then null else ST.StrHelper sSsuffix:>Object) );("noBits",(if noBits.IsNone then null else noBits.Value:>Object) )]

let Real_64_cannotFail (p:string) (sEndianness:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Real_64_cannotFail" [("p",p :>Object);("sEndianness",(if sEndianness = null then null else ST.StrHelper sEndianness:>Object) )]

let Real_32_cannotFail (p:string) (sEndianness:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Real_32_cannotFail" [("p",p :>Object);("sEndianness",(if sEndianness = null then null else ST.StrHelper sEndianness:>Object) )]

let Real_ScaledInt_uint_cannotFail (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Real_ScaledInt_uint_cannotFail" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) )]

let Real_ScaledInt_sint_cannotFail (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sIntMin:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Real_ScaledInt_sint_cannotFail" [("p",p :>Object);("sTmpVar",(if sTmpVar = null then null else ST.StrHelper sTmpVar:>Object) );("sIntBody",(if sIntBody = null then null else ST.StrHelper sIntBody:>Object) );("sLow",(if sLow = null then null else ST.StrHelper sLow:>Object) );("sScale",(if sScale = null then null else ST.StrHelper sScale:>Object) );("sIntMin",(if sIntMin = null then null else ST.StrHelper sIntMin:>Object) )]

let Acn_String_Ascii_FixSize_cannotFail (p:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Acn_String_Ascii_FixSize_cannotFail" [("p",p :>Object)]

let EnumeratedEncValues_fullIndex (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sFirstItemName:string) (sIntVal:string) (soCovExempt:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "EnumeratedEncValues_fullIndex" [("p",p :>Object);("td",td :>Object);("arrsItem",(arrsItem|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sActualCodecFunc",(if sActualCodecFunc = null then null else ST.StrHelper sActualCodecFunc:>Object) );("sFirstItemName",(if sFirstItemName = null then null else ST.StrHelper sFirstItemName:>Object) );("sIntVal",(if sIntVal = null then null else ST.StrHelper sIntVal:>Object) );("soCovExempt",(if soCovExempt.IsNone then null else ST.StrHelper soCovExempt.Value:>Object) )]

let Choice_fullIndex (p:string) (sAcc:string) (arrsChildren:seq<string>) (sChoiceIndexName:string) (td:FE_ChoiceTypeDefinition) (nIndexSizeInBits:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Choice_fullIndex" [("p",p :>Object);("sAcc",(if sAcc = null then null else ST.StrHelper sAcc:>Object) );("arrsChildren",(arrsChildren|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("sChoiceIndexName",(if sChoiceIndexName = null then null else ST.StrHelper sChoiceIndexName:>Object) );("td",td :>Object);("nIndexSizeInBits",nIndexSizeInBits :>Object)]

let Choice_fullIndex_init (sErrCode:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Choice_fullIndex_init" [("sErrCode",(if sErrCode = null then null else ST.StrHelper sErrCode:>Object) )]

let Acn_String_CharIndex_External_Field_Determinant_fullRange (p:string) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "Acn_String_CharIndex_External_Field_Determinant_fullRange" [("p",p :>Object);("sExtFld",(if sExtFld = null then null else ST.StrHelper sExtFld:>Object) );("td",td :>Object);("nCharSize",nCharSize :>Object)]

let sequence_presence_optChild_noErrCode (p:string) (sChName:string) (soExistVar:string option) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sequence_presence_optChild_noErrCode" [("p",p :>Object);("sChName",(if sChName = null then null else ST.StrHelper sChName:>Object) );("soExistVar",(if soExistVar.IsNone then null else ST.StrHelper soExistVar.Value:>Object) )]

let sparkAnnotationsAlwaysSucceeds (sTypeDefName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotationsAlwaysSucceeds" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) )]

let BooleanPatternNoErrCode (p:string) (bTruePattern:bool) (arrsBits:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "BooleanPatternNoErrCode" [("p",p :>Object);("bTruePattern",bTruePattern :>Object);("arrsBits",(arrsBits|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let sparkAnnotationsEncValidSucceeds (sTypeDefName:string) (sValidator:string) (sVarName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotationsEncValidSucceeds" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("sValidator",(if sValidator = null then null else ST.StrHelper sValidator:>Object) );("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) )]

let sparkAnnotationsEncBody (sTypeDefName:string) (sValidator:string) (sVarName:string) (bAlwaysSucceeds:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotationsEncBody" [("sTypeDefName",(if sTypeDefName = null then null else ST.StrHelper sTypeDefName:>Object) );("sValidator",(if sValidator = null then null else ST.StrHelper sValidator:>Object) );("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("bAlwaysSucceeds",bAlwaysSucceeds :>Object)]

let containing_contents_origin (sBody:string) codec =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    match codec with
    | Encode    ->
        ST.call "acn_rust" "containing_contents_origin_encode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) )]
    | Decode    ->
        ST.call "acn_rust" "containing_contents_origin_decode" [("sBody",(if sBody = null then null else ST.StrHelper sBody:>Object) )]

let sparkAnnotationsSpecialisedDecode (sVarName:string) (nMaxBits:BigInteger) (arrsPreFacts:seq<string>) (arrsRefsKept:seq<string>) (bValMutable:bool) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotationsSpecialisedDecode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("nMaxBits",nMaxBits :>Object);("arrsPreFacts",(arrsPreFacts|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsRefsKept",(arrsRefsKept|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("bValMutable",bValMutable :>Object)]

let specialisedRefValueIn (sRef:string) (arrsChoices:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefValueIn" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) );("arrsChoices",(arrsChoices|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let specialisedRefValueAtMost (sRef:string) (nMax:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefValueAtMost" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) );("nMax",nMax :>Object)]

let specialisedRefRange (nLow:BigInteger) (nHigh:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefRange" [("nLow",nLow :>Object);("nHigh",nHigh :>Object)]

let sparkAnnotationsSpecialisedEncode (sVarName:string) (nMaxBits:BigInteger) (arrsPreFacts:seq<string>) (arrsPostFacts:seq<string>) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "sparkAnnotationsSpecialisedEncode" [("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) );("nMaxBits",nMaxBits :>Object);("arrsPreFacts",(arrsPreFacts|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object);("arrsPostFacts",(arrsPostFacts|>Seq.map (fun s ->  if s = null then null else (ST.StrHelper s):>Object) |> Seq.toArray) :>Object)]

let specialisedRefSlotUnset (sRef:string) (nWidth:BigInteger) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefSlotUnset" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) );("nWidth",nWidth :>Object)]

let specialisedRefSlotSameValue (sRef:string) (nWidth:BigInteger) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefSlotSameValue" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) );("nWidth",nWidth :>Object);("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let specialisedRefKept (sRef:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefKept" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) )]

let specialisedRefKeptSameValue (sRef:string) (sValue:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedRefKeptSameValue" [("sRef",(if sRef = null then null else ST.StrHelper sRef:>Object) );("sValue",(if sValue = null then null else ST.StrHelper sValue:>Object) )]

let specialisedValidated (sValidator:string) (sVarName:string) =
    ST.lang <- CommonTypes.ProgrammingLanguage.Ada; ST.double2StringPlain <- true
    ST.call "acn_rust" "specialisedValidated" [("sValidator",(if sValidator = null then null else ST.StrHelper sValidator:>Object) );("sVarName",(if sVarName = null then null else ST.StrHelper sVarName:>Object) )]


module IAcn_rust
open System
open System.Numerics
open CommonTypes

type IAcn_rust() =
    inherit AbstractMacros.IAcn()
        override this.getStringSize  (p:string) (nMax:BigInteger) =
            acn_rust.getStringSize  p nMax 
        override this.getSizeableSize  (p:string) (sAcc:string) (bIsUnsigned:bool) =
            acn_rust.getSizeableSize  p sAcc bIsUnsigned 
        override this.EmitTypeAssignment_def_err_code  (sErrCode:string) (nErrValue:BigInteger) (soErrorCodeComment:string option) (sFieldPath:string) =
            acn_rust.EmitTypeAssignment_def_err_code  sErrCode nErrValue soErrorCodeComment sFieldPath 
        override this.EmitAcnParameter  (sName:string) (sType:string) (sDefaultValue:string) =
            acn_rust.EmitAcnParameter  sName sType sDefaultValue 
        override this.EmitEncodingSizeConstants  (sTypeDefName:string) (nMaxBytesInACN:BigInteger) (nMaxBitsInACN:BigInteger) =
            acn_rust.EmitEncodingSizeConstants  sTypeDefName nMaxBytesInACN nMaxBitsInACN 
        override this.EmitTypeAssignment_primitive_def  (sVarName:string) (sStar:string) (sFuncName:string) (sTypeDefName:string) (arrsErrcodes:seq<string>) (bEmptyEncodingSpace:bool) (nMaxBytesInACN:BigInteger) (nMaxBitsInACN:BigInteger) (arrsAcnPrms:seq<string>) (soSparkAnnotations:string option) (bValInOut:bool) (bDeferredSpecialization:bool) (bValInitUnused:bool) (codec:Codec) =
            acn_rust.EmitTypeAssignment_primitive_def  sVarName sStar sFuncName sTypeDefName arrsErrcodes bEmptyEncodingSpace nMaxBytesInACN nMaxBitsInACN arrsAcnPrms soSparkAnnotations bValInOut bDeferredSpecialization bValInitUnused codec
        override this.EmitTypeAssignment_primitive  (sVarName:string) (sStar:string) (sFuncName:string) (soIValidFuncName:string option) (sTypeDefName:string) (arrsLocalVariables:seq<string>) (sContent:string) (soSparkAnnotations:string option) (sInitialExp:string) (arrsAcnPrms:seq<string>) (arrsAcnParamNames:seq<string>) (bEmptyEncodingSpace:bool) (bBsIsUnreferenced:bool) (bVarNameIsUnreferenced:bool) (bHasAcnChildrenToReturn:bool) (soInitFuncName:string option) (arrsAnnots:seq<string>) (arrsPrecond:seq<string>) (arrsPostcond:seq<string>) (bDeferredSpecialization:bool) (bAlwaysSucceeds:bool) (bValInOut:bool) (bValidityCannotFail:bool) (codec:Codec) =
            acn_rust.EmitTypeAssignment_primitive  sVarName sStar sFuncName soIValidFuncName sTypeDefName arrsLocalVariables sContent soSparkAnnotations sInitialExp arrsAcnPrms arrsAcnParamNames bEmptyEncodingSpace bBsIsUnreferenced bVarNameIsUnreferenced bHasAcnChildrenToReturn soInitFuncName arrsAnnots arrsPrecond arrsPostcond bDeferredSpecialization bAlwaysSucceeds bValInOut bValidityCannotFail codec
        override this.acn_int_mapped_read  (p:string) (sWireRead:string) (sMF:string) (soMFM:string option) (sTmpType:string) (soMin:string option) (soMax:string option) (nFieldMin:BigInteger) (sErrCode:string) (soFieldType:string option) =
            acn_rust.acn_int_mapped_read  p sWireRead sMF soMFM sTmpType soMin soMax nFieldMin sErrCode soFieldType 
        override this.acn_int_mapped_write  (p:string) (sWireWrite:string) (sMF:string) (soMFM:string option) (sTmpType:string) (soMin:string option) (soMax:string option) (sErrCode:string) =
            acn_rust.acn_int_mapped_write  p sWireWrite sMF soMFM sTmpType soMin soMax sErrCode 
        override this.MappingFunctionDeclaration  (sTypeName:string) (sMF:string) (codec:Codec) =
            acn_rust.MappingFunctionDeclaration  sTypeName sMF codec
        override this.alignToNext  (sMainBody:string) (sAlignmentValue:string) (nAlignmentValue:BigInteger) (nAbsOffset:BigInteger) (nRemainingMinBits:BigInteger) (nLevel:BigInteger) (nIx:BigInteger) (nOffset:BigInteger) (bByteAlignment:bool) (arrnResidues:seq<BigInteger>) (codec:Codec) =
            acn_rust.alignToNext  sMainBody sAlignmentValue nAlignmentValue nAbsOffset nRemainingMinBits nLevel nIx nOffset bByteAlignment arrnResidues codec
        override this.PositiveInteger_ConstSize  (p:string) (sSsuffix:string) (sErrCode:string) (nFixedSize:BigInteger) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize  p sSsuffix sErrCode nFixedSize soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_8  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_8  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_big_endian_16  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_big_endian_16  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_big_endian_32  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_big_endian_32  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_big_endian_64  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_big_endian_64  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_little_endian_16  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_little_endian_16  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_little_endian_32  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_little_endian_32  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_ConstSize_little_endian_64  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_ConstSize_little_endian_64  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.PositiveInteger_VarSize_LengthEmbedded  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.PositiveInteger_VarSize_LengthEmbedded  p sSsuffix sErrCode soMF soMFM nUperMin sType codec
        override this.TwosComplement_ConstSize  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nFixedSize:BigInteger) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize  p sSsuffix sErrCode soMF soMFM nFixedSize nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_8  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_8  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_big_endian_16  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_big_endian_16  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_big_endian_32  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_big_endian_32  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_big_endian_64  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_big_endian_64  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_little_endian_16  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_little_endian_16  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_little_endian_32  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_little_endian_32  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_ConstSize_little_endian_64  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_ConstSize_little_endian_64  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.TwosComplement_VarSize_LengthEmbedded  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) (codec:Codec) =
            acn_rust.TwosComplement_VarSize_LengthEmbedded  p sSsuffix sErrCode soMF soMFM sType codec
        override this.BCD_ConstSize  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nNibbles:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.BCD_ConstSize  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax nNibbles sType codec
        override this.BCD_VarSize_LengthEmbedded  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) (codec:Codec) =
            acn_rust.BCD_VarSize_LengthEmbedded  p sSsuffix sErrCode soMF soMFM sType codec
        override this.BCD_VarSize_NullTerminated  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.BCD_VarSize_NullTerminated  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax sType codec
        override this.ASCII_ConstSize  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nSizeInBytes:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.ASCII_ConstSize  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax nSizeInBytes sType codec
        override this.ASCII_VarSize_LengthEmbedded  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (sType:string) (codec:Codec) =
            acn_rust.ASCII_VarSize_LengthEmbedded  p sSsuffix sErrCode soMF soMFM sType codec
        override this.ASCII_VarSize_NullTerminated  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (arruNullBytes:seq<byte>) (sType:string) (codec:Codec) =
            acn_rust.ASCII_VarSize_NullTerminated  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax arruNullBytes sType codec
        override this.ASCII_UINT_ConstSize  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (nSizeInBytes:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.ASCII_UINT_ConstSize  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax nSizeInBytes sType codec
        override this.ASCII_UINT_VarSize_NullTerminated  (p:string) (sSsuffix:string) (sErrCode:string) (soMF:string option) (soMFM:string option) (nUperMin:BigInteger) (nUperMax:BigInteger) (arruNullBytes:seq<byte>) (sType:string) (codec:Codec) =
            acn_rust.ASCII_UINT_VarSize_NullTerminated  p sSsuffix sErrCode soMF soMFM nUperMin nUperMax arruNullBytes sType codec
        override this.Real_32_big_endian  (p:string) (sSuffix:string) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.Real_32_big_endian  p sSuffix sErrCode sType codec
        override this.Real_64_big_endian  (p:string) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.Real_64_big_endian  p sErrCode sType codec
        override this.Real_32_little_endian  (p:string) (sSuffix:string) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.Real_32_little_endian  p sSuffix sErrCode sType codec
        override this.Real_64_little_endian  (p:string) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.Real_64_little_endian  p sErrCode sType codec
        override this.Real_ScaledInt_uint  (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sUintMax:string) (sErrCode:string) (codec:Codec) =
            acn_rust.Real_ScaledInt_uint  p sTmpVar sIntBody sLow sScale sUintMax sErrCode codec
        override this.Real_ScaledInt_sint  (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sIntMin:string) (sIntMax:string) (sErrCode:string) (codec:Codec) =
            acn_rust.Real_ScaledInt_sint  p sTmpVar sIntBody sLow sScale sIntMin sIntMax sErrCode codec
        override this.Boolean  (p:string) (ptr:string) (bEncValIsTrue:bool) (nSize:BigInteger) (arruTrueValueAsByteArray:seq<byte>) (arruFalseValueAsByteArray:seq<byte>) (arrsBits:seq<string>) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.Boolean  p ptr bEncValIsTrue nSize arruTrueValueAsByteArray arruFalseValueAsByteArray arrsBits sErrCode sType codec
        override this.BooleanTrueFalse  (p:string) (ptr:string) (nSize:BigInteger) (arruTrueValueAsByteArray:seq<byte>) (arruFalseValueAsByteArray:seq<byte>) (arrsTrueBits:seq<string>) (arrsFalseBits:seq<string>) (sErrCode:string) (sType:string) (codec:Codec) =
            acn_rust.BooleanTrueFalse  p ptr nSize arruTrueValueAsByteArray arruFalseValueAsByteArray arrsTrueBits arrsFalseBits sErrCode sType codec
        override this.Null_declare  (p:string) (sType:string) =
            acn_rust.Null_declare  p sType 
        override this.Null_pattern  (p:string) (arruNullValueAsByteArray:seq<byte>) (nSize:BigInteger) (arrsBits:seq<string>) (sErrCode:string) (bSavePosition:bool) (codec:Codec) =
            acn_rust.Null_pattern  p arruNullValueAsByteArray nSize arrsBits sErrCode bSavePosition codec
        override this.Null_pattern2  (p:string) (arruNullValueAsByteArray:seq<byte>) (nSize:BigInteger) (arrsBits:seq<string>) (sErrCode:string) (bSavePosition:bool) (codec:Codec) =
            acn_rust.Null_pattern2  p arruNullValueAsByteArray nSize arrsBits sErrCode bSavePosition codec
        override this.Enumerated_item  (p:string) (sName:string) (sEnumHolder:string) (nItemIdx:BigInteger) (sItemVal:string) (sIntVal:string) (soCovExempt:string option) (codec:Codec) =
            acn_rust.Enumerated_item  p sName sEnumHolder nItemIdx sItemVal sIntVal soCovExempt codec
        override this.EnumeratedEncIdx  (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sIntVal:string) (codec:Codec) =
            acn_rust.EnumeratedEncIdx  p td arrsItem sActualCodecFunc sIntVal codec
        override this.EnumeratedEncValues  (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sErrCode:string) (sFirstItemName:string) (sIntVal:string) (soCovExempt:string option) (codec:Codec) =
            acn_rust.EnumeratedEncValues  p td arrsItem sActualCodecFunc sErrCode sFirstItemName sIntVal soCovExempt codec
        override this.EnumeratedEncValues_no_switch  (p:string) (td:FE_EnumeratedTypeDefinition) (sActualCodecFunc:string) (sErrCode:string) (sFirstItemName:string) (sIntVal:string) (sEnumIndex:string) (nLastItemIndex:BigInteger) (bEncodeValues:bool) (sNumbersTable:string) (sItemsTable:string) (nTableCount:BigInteger) (codec:Codec) =
            acn_rust.EnumeratedEncValues_no_switch  p td sActualCodecFunc sErrCode sFirstItemName sIntVal sEnumIndex nLastItemIndex bEncodeValues sNumbersTable sItemsTable nTableCount codec
        override this.Acn_String_Ascii_FixSize_prefix  (p:string) (nAsn1Max:BigInteger) =
            acn_rust.Acn_String_Ascii_FixSize_prefix  p nAsn1Max 
        override this.Acn_String_Ascii_FixSize  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_Ascii_FixSize  p sErrCode nAsn1Max sType codec
        override this.Acn_String_Ascii_Null_Terminated  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arruNullBytes:seq<byte>) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_Ascii_Null_Terminated  p sErrCode nAsn1Max arruNullBytes sType codec
        override this.Acn_String_Ascii_External_Field_Determinant  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sExtFld:string) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_Ascii_External_Field_Determinant  p sErrCode nAsn1Max sExtFld sType codec
        override this.Acn_String_Ascii_Internal_Field_Determinant  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (nAsn1Min:BigInteger) (nInternalLengthDeterminantSizeInBits:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_Ascii_Internal_Field_Determinant  p sErrCode nAsn1Max nAsn1Min nInternalLengthDeterminantSizeInBits sType codec
        override this.Acn_String_CharIndex_FixSize  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arrnAlphabetAsciiCodes:seq<BigInteger>) (nCharSetSize:BigInteger) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_CharIndex_FixSize  p sErrCode nAsn1Max arrnAlphabetAsciiCodes nCharSetSize td nCharSize sType codec
        override this.Acn_String_CharIndex_External_Field_Determinant  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (arrnAlphabetAsciiCodes:seq<BigInteger>) (nCharSetSize:BigInteger) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.Acn_String_CharIndex_External_Field_Determinant  p sErrCode nAsn1Max arrnAlphabetAsciiCodes nCharSetSize sExtFld td nCharSize sType codec
        override this.Acn_IA5String_CharIndex_External_Field_Determinant  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) (nRemainingBits:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.Acn_IA5String_CharIndex_External_Field_Determinant  p sErrCode nAsn1Max sExtFld td nCharSize nRemainingBits sType codec
        override this.oct_external_field  (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (noSizeMax:BigInteger option) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (codec:Codec) =
            acn_rust.oct_external_field  sTypedefName p sAcc noSizeMin noSizeMax sExtFld bIsUnsigned nAlignSize sErrCode codec
        override this.oct_external_field_fix_size  (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (codec:Codec) =
            acn_rust.oct_external_field_fix_size  sTypedefName p sAcc noSizeMin nSizeMax sExtFld bIsUnsigned nAlignSize sErrCode codec
        override this.seqOf_VarSize  (p:string) (sAcc:string) (sTasName:string) (i:string) (sInternalItem:string) (nSizeMin:BigInteger) (nSizeMax:BigInteger) (nSizeInBits:BigInteger) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (nAlignSize:BigInteger) (sChildInitExpr:string) (sErrCode:string) (nAbsOffset:BigInteger) (nRemainingMinBits:BigInteger) (nLevel:BigInteger) (nIx:BigInteger) (nOffset:BigInteger) (bIntroSnap:bool) (soCallAux:string option) (sType:string) (bItemCannotFail:bool) (bItemWritesResult:bool) (bLengthEnforced:bool) (codec:Codec) =
            acn_rust.seqOf_VarSize  p sAcc sTasName i sInternalItem nSizeMin nSizeMax nSizeInBits nIntItemMinSize nIntItemMaxSize nAlignSize sChildInitExpr sErrCode nAbsOffset nRemainingMinBits nLevel nIx nOffset bIntroSnap soCallAux sType bItemCannotFail bItemWritesResult bLengthEnforced codec
        override this.sqf_external_field  (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sChildInitExpr:string) (bIntroSnap:bool) (soCallAux:string option) (bItemCannotFail:bool) (bItemWritesResult:bool) (codec:Codec) =
            acn_rust.sqf_external_field  sTypeDefName p sAcc i sInternalItem noSizeMin nSizeMax sExtFld bIsUnsigned nAlignSize sErrCode nIntItemMinSize nIntItemMaxSize sChildInitExpr bIntroSnap soCallAux bItemCannotFail bItemWritesResult codec
        override this.sqf_external_field_fix_size  (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (bIsUnsigned:bool) (nAlignSize:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sChildInitExpr:string) (bIntroSnap:bool) (soCallAux:string option) (bItemCannotFail:bool) (bItemWritesResult:bool) (codec:Codec) =
            acn_rust.sqf_external_field_fix_size  sTypeDefName p sAcc i sInternalItem noSizeMin nSizeMax sExtFld bIsUnsigned nAlignSize sErrCode nIntItemMinSize nIntItemMaxSize sChildInitExpr bIntroSnap soCallAux bItemCannotFail bItemWritesResult codec
        override this.oct_sqf_null_terminated  (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (arruNullBytes:seq<byte>) (nBitPatternLength:BigInteger) (sErrCode:string) (nIntItemMinSize:BigInteger) (nIntItemMaxSize:BigInteger) (sType:string) (bFixedSize:bool) (bItemCannotFail:bool) (bItemWritesResult:bool) (codec:Codec) =
            acn_rust.oct_sqf_null_terminated  p sAcc i sInternalItem noSizeMin nSizeMax arruNullBytes nBitPatternLength sErrCode nIntItemMinSize nIntItemMaxSize sType bFixedSize bItemCannotFail bItemWritesResult codec
        override this.str_ascii_deduced  (p:string) (sErrCode:string) (nAsn1Max:BigInteger) (nTrailingBits:BigInteger) (sType:string) (codec:Codec) =
            acn_rust.str_ascii_deduced  p sErrCode nAsn1Max nTrailingBits sType codec
        override this.oct_deduced  (sTypedefName:string) (p:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (sErrCode:string) (codec:Codec) =
            acn_rust.oct_deduced  sTypedefName p sAcc noSizeMin nSizeMax nTrailingBits sErrCode codec
        override this.sqf_deduced_fix_elem  (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (nIntItemSize:BigInteger) (sErrCode:string) (bItemCannotFail:bool) (bItemWritesResult:bool) (codec:Codec) =
            acn_rust.sqf_deduced_fix_elem  sTypeDefName p sAcc i sInternalItem noSizeMin nSizeMax nTrailingBits nIntItemSize sErrCode bItemCannotFail bItemWritesResult codec
        override this.sqf_deduced_var_elem  (sTypeDefName:string) (p:string) (sAcc:string) (i:string) (sInternalItem:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (nTrailingBits:BigInteger) (nIntItemMinSize:BigInteger) (sErrCode:string) (bItemCannotFail:bool) (bItemWritesResult:bool) (codec:Codec) =
            acn_rust.sqf_deduced_var_elem  sTypeDefName p sAcc i sInternalItem noSizeMin nSizeMax nTrailingBits nIntItemMinSize sErrCode bItemCannotFail bItemWritesResult codec
        override this.bit_string_external_field  (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (noSizeMin:BigInteger option) (noSizeMax:BigInteger option) (sExtFld:string) (codec:Codec) =
            acn_rust.bit_string_external_field  sTypeDefName p sErrCode sAcc noSizeMin noSizeMax sExtFld codec
        override this.bit_string_external_field_fixed_size  (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (sExtFld:string) (codec:Codec) =
            acn_rust.bit_string_external_field_fixed_size  sTypeDefName p sErrCode sAcc noSizeMin nSizeMax sExtFld codec
        override this.bit_string_null_terminated  (sTypeDefName:string) (p:string) (sErrCode:string) (sAcc:string) (i:string) (noSizeMin:BigInteger option) (nSizeMax:BigInteger) (arruNullBytes:seq<byte>) (nBitPatternLength:BigInteger) (bFixedSize:bool) (codec:Codec) =
            acn_rust.bit_string_null_terminated  sTypeDefName p sErrCode sAcc i noSizeMin nSizeMax arruNullBytes nBitPatternLength bFixedSize codec
        override this.RefTypeParam_tmpVar  (sName:string) (sTypeDecl:string) =
            acn_rust.RefTypeParam_tmpVar  sName sTypeDecl 
        override this.ReferenceType1  (p:string) (sName:string) (bAcnEncodeFuncRequiresResult:bool) (arrsArgs:seq<string>) (arrsLocalPrms:seq<string>) (codec:Codec) =
            acn_rust.ReferenceType1  p sName bAcnEncodeFuncRequiresResult arrsArgs arrsLocalPrms codec
        override this.sequence_presence_optChild  (p:string) (sAcc:string) (sChName:string) (soExistVar:string option) (sErrCode:string) (codec:Codec) =
            acn_rust.sequence_presence_optChild  p sAcc sChName soExistVar sErrCode codec
        override this.sequence_presence_optChild_pres_acn_expression  (p:string) (sAcc:string) (sChName:string) (sAcnExpression:string) (soExistVar:string option) (sErrCode:string) (codec:Codec) =
            acn_rust.sequence_presence_optChild_pres_acn_expression  p sAcc sChName sAcnExpression soExistVar sErrCode codec
        override this.sequence_presence_optChild_pres_bool  (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) (codec:Codec) =
            acn_rust.sequence_presence_optChild_pres_bool  p sAcc sChName sExtFldName codec
        override this.sequence_presence_optChild_pres_int  (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) (nIntVal:BigInteger) (codec:Codec) =
            acn_rust.sequence_presence_optChild_pres_int  p sAcc sChName sExtFldName nIntVal codec
        override this.sequence_presence_optChild_pres_str  (p:string) (sAcc:string) (sChName:string) (sExtFldName:string) (sVal:string) (codec:Codec) =
            acn_rust.sequence_presence_optChild_pres_str  p sAcc sChName sExtFldName sVal codec
        override this.acn_dec_absent_holder_guard  (arrsGuards:seq<string>) (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) =
            acn_rust.acn_dec_absent_holder_guard  arrsGuards sBody sErrCode sFields sHolders 
        override this.acn_dec_absent_holder_fail  (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) =
            acn_rust.acn_dec_absent_holder_fail  sBody sErrCode sFields sHolders 
        override this.acn_dec_absent_holder_reset  (sLocal:string) (sInitValue:string) (sField:string) (sHolders:string) =
            acn_rust.acn_dec_absent_holder_reset  sLocal sInitValue sField sHolders 
        override this.acn_enc_absent_holder_guard  (arrsGuards:seq<string>) (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) (bTestsCannotReach:bool) =
            acn_rust.acn_enc_absent_holder_guard  arrsGuards sBody sErrCode sFields sHolders bTestsCannotReach 
        override this.acn_enc_absent_holder_no_bits  () =
            acn_rust.acn_enc_absent_holder_no_bits  () 
        override this.acn_enc_absent_holder_fail  (sBody:string) (sErrCode:string) (sFields:string) (sHolders:string) (bTestsCannotReach:bool) =
            acn_rust.acn_enc_absent_holder_fail  sBody sErrCode sFields sHolders bTestsCannotReach 
        override this.sequence_save_bitStream_start  (sBitStreamPositionsLocalVar:string) (codec:Codec) =
            acn_rust.sequence_save_bitStream_start  sBitStreamPositionsLocalVar codec
        override this.sequence_save_bitstream  (sBitStreamPositionsLocalVar:string) (sChName:string) (codec:Codec) =
            acn_rust.sequence_save_bitstream  sBitStreamPositionsLocalVar sChName codec
        override this.sequence_acn_child  (sChName:string) (sChildContent:string) (sErrCode:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (bAlwaysInitialized:bool) (codec:Codec) =
            acn_rust.sequence_acn_child  sChName sChildContent sErrCode soSaveBitStrmPosStatement bIsPrimitive bAlwaysInitialized codec
        override this.sequence_mandatory_child  (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (soSaveBitStrmPosStatement:string option) (sChildTypedef:string) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) (codec:Codec) =
            acn_rust.sequence_mandatory_child  p sAcc sChName sChildContent soSaveBitStrmPosStatement sChildTypedef bIsPrimitive arrsAcnParams bChildHasAcnChildrenToReturn soAlignmentCode bInlineRequired codec
        override this.sequence_always_present_child  (p:string) (sAcc:string) (sChName:string) (soChildContent:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) (codec:Codec) =
            acn_rust.sequence_always_present_child  p sAcc sChName soChildContent soChildExpr sChildTypedef soSaveBitStrmPosStatement bIsPrimitive arrsAcnParams bChildHasAcnChildrenToReturn soAlignmentCode bInlineRequired codec
        override this.sequence_always_absent_child  (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (codec:Codec) =
            acn_rust.sequence_always_absent_child  p sAcc sChName sChildContent sChildTypedef soSaveBitStrmPosStatement bIsPrimitive codec
        override this.sequence_optional_child  (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (soExistVar:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) (codec:Codec) =
            acn_rust.sequence_optional_child  p sAcc sChName sChildContent soExistVar soChildExpr sChildTypedef soSaveBitStrmPosStatement bIsPrimitive arrsAcnParams bChildHasAcnChildrenToReturn soAlignmentCode bInlineRequired codec
        override this.sequence_default_child  (p:string) (sAcc:string) (sChName:string) (sChildContent:string) (sInitWithDefaultValue:string) (soExistVar:string option) (soChildExpr:string option) (sChildTypedef:string) (soSaveBitStrmPosStatement:string option) (bIsPrimitive:bool) (bChildHasAcnChildrenToReturn:bool) (soAlignmentCode:string option) (bInlineRequired:bool) (codec:Codec) =
            acn_rust.sequence_default_child  p sAcc sChName sChildContent sInitWithDefaultValue soExistVar soChildExpr sChildTypedef soSaveBitStrmPosStatement bIsPrimitive bChildHasAcnChildrenToReturn soAlignmentCode bInlineRequired codec
        override this.sequence_call_post_encoding_function  (p:string) (sFncName:string) (sBitStreamStartPos:string) (sBitStreamPositionsNullPos:string) =
            acn_rust.sequence_call_post_encoding_function  p sFncName sBitStreamStartPos sBitStreamPositionsNullPos 
        override this.sequence_call_post_decoding_validator  (p:string) (sFncName:string) (sBitStreamStartPos:string) (sBitStreamPositionsNullPos:string) =
            acn_rust.sequence_call_post_decoding_validator  p sFncName sBitStreamStartPos sBitStreamPositionsNullPos 
        override this.sequence_call_post_encoding_function_prototype  (sTypedefName:string) (sFncName:string) (sExtFuncsPositionsTypeName:string) =
            acn_rust.sequence_call_post_encoding_function_prototype  sTypedefName sFncName sExtFuncsPositionsTypeName 
        override this.sequence_call_post_decoding_validator_prototype  (sTypedefName:string) (sFncName:string) (sExtFuncsPositionsTypeName:string) =
            acn_rust.sequence_call_post_decoding_validator_prototype  sTypedefName sFncName sExtFuncsPositionsTypeName 
        override this.ChoiceChildAlwaysAbsent  (p:string) (sAcc:string) (sChildID:string) (nChildIndex:BigInteger) (sErrorCodeName:string) (sChoiceTypeName:string) (sCaseLabel:string) (soCovExempt:string option) (codec:Codec) =
            acn_rust.ChoiceChildAlwaysAbsent  p sAcc sChildID nChildIndex sErrorCodeName sChoiceTypeName sCaseLabel soCovExempt codec
        override this.ChoiceChild  (p:string) (sAcc:string) (sChildID:string) (nChildIndex:BigInteger) (nIndexSizeInBits:BigInteger) (nLastItemIndex:BigInteger) (sChildContent:string) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) (codec:Codec) =
            acn_rust.ChoiceChild  p sAcc sChildID nChildIndex nIndexSizeInBits nLastItemIndex sChildContent sChildName sChildTypeDef sChoiceTypeName sChildInitExpr codec
        override this.Choice  (p:string) (sAcc:string) (arrsChildren:seq<string>) (nLastItemIndex:BigInteger) (sChoiceIndexName:string) (td:FE_ChoiceTypeDefinition) (nIndexSizeInBits:BigInteger) (sErrCode:string) (codec:Codec) =
            acn_rust.Choice  p sAcc arrsChildren nLastItemIndex sChoiceIndexName td nIndexSizeInBits sErrCode codec
        override this.ChoiceChild_preWhen  (p:string) (sAcc:string) (sChildID:string) (sChildBody:string) (arrsConditions:seq<string>) (bFirst:bool) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) (bIsPrimitive:bool) (arrsAcnParams:seq<string>) (bCoveringLast:bool) (codec:Codec) =
            acn_rust.ChoiceChild_preWhen  p sAcc sChildID sChildBody arrsConditions bFirst sChildName sChildTypeDef sChoiceTypeName sChildInitExpr bIsPrimitive arrsAcnParams bCoveringLast codec
        override this.ChoiceChild_preWhen_bool_condition  (sExtFld:string) =
            acn_rust.ChoiceChild_preWhen_bool_condition  sExtFld 
        override this.ChoiceChild_preWhen_int_condition  (sExtFld:string) (sVal:string) =
            acn_rust.ChoiceChild_preWhen_int_condition  sExtFld sVal 
        override this.ChoiceChild_preWhen_str_condition  (sExtFld:string) (sVal:string) (arrsNullChars:seq<string>) (arruVal:seq<byte>) =
            acn_rust.ChoiceChild_preWhen_str_condition  sExtFld sVal arrsNullChars arruVal 
        override this.Choice_preWhen  (p:string) (sAcc:string) (arrsChildren:seq<string>) (td:FE_ChoiceTypeDefinition) (sErrCode:string) (soCovExempt:string option) (bCovered:bool) (codec:Codec) =
            acn_rust.Choice_preWhen  p sAcc arrsChildren td sErrCode soCovExempt bCovered codec
        override this.ChoiceChild_Enum  (p:string) (sAcc:string) (sEnmName:string) (sChildID:string) (sChildBody:string) (sChildName:string) (sChildTypeDef:string) (sChoiceTypeName:string) (sChildInitExpr:string) (codec:Codec) =
            acn_rust.ChoiceChild_Enum  p sAcc sEnmName sChildID sChildBody sChildName sChildTypeDef sChoiceTypeName sChildInitExpr codec
        override this.Choice_Enum  (p:string) (sAcc:string) (arrsChildren:seq<string>) (sEnmExtFld:string) (td:FE_ChoiceTypeDefinition) (sErrCode:string) (bIsDeferred:bool) (soCovExempt:string option) (codec:Codec) =
            acn_rust.Choice_Enum  p sAcc arrsChildren sEnmExtFld td sErrCode bIsDeferred soCovExempt codec
        override this.SizeDependency  (v:string) (sCount:string) (nMin:BigInteger) (nMax:BigInteger) (bCheckRange:bool) (bCheckMin:bool) (sTypedefName:string) (bSetInitFlag:bool) =
            acn_rust.SizeDependency  v sCount nMin nMax bCheckRange bCheckMin sTypedefName bSetInitFlag 
        override this.SizeDependencyFixedSize  (v:string) (nFixedSize:BigInteger) (bSetInitFlag:bool) =
            acn_rust.SizeDependencyFixedSize  v nFixedSize bSetInitFlag 
        override this.ChoiceDependencyEnum_Item  (v:string) (sChildCID:string) (sChildCIDHolder:string) (sEnumCName:string) (nChoiceIdx:BigInteger) (bIsOptional:bool) (bSetInitFlag:bool) =
            acn_rust.ChoiceDependencyEnum_Item  v sChildCID sChildCIDHolder sEnumCName nChoiceIdx bIsOptional bSetInitFlag 
        override this.ChoiceDependencyEnum  (sV:string) (sChPath:string) (sAcc:string) (arrsChoiceEnumItems:seq<string>) (bIsOptional:bool) (sDefaultExpr:string) (soCovExempt:string option) =
            acn_rust.ChoiceDependencyEnum  sV sChPath sAcc arrsChoiceEnumItems bIsOptional sDefaultExpr soCovExempt 
        override this.PresenceDependency  (v:string) (sSeqPath:string) (sAcc:string) (sChildName:string) (bSetInitFlag:bool) =
            acn_rust.PresenceDependency  v sSeqPath sAcc sChildName bSetInitFlag 
        override this.ChoiceDependencyIntPres_child  (v:string) (sChildNamePresent:string) (sChildRetVal:string) (sChoiceTypeName:string) (bSetInitFlag:bool) =
            acn_rust.ChoiceDependencyIntPres_child  v sChildNamePresent sChildRetVal sChoiceTypeName bSetInitFlag 
        override this.ChoiceDependencyStrPres_child  (v:string) (sChildNamePresent:string) (sChildRetVal:string) (arruChildRetValBytes:seq<byte>) (arrsNullChars:seq<string>) (sChoiceTypeName:string) (sInsertedFieldTypeName:string) (bSetInitFlag:bool) =
            acn_rust.ChoiceDependencyStrPres_child  v sChildNamePresent sChildRetVal arruChildRetValBytes arrsNullChars sChoiceTypeName sInsertedFieldTypeName bSetInitFlag 
        override this.ChoiceDependencyPres  (v:string) (sChPath:string) (sAcc:string) (arrsChoiceItems:seq<string>) (sChoiceTypeName:string) (soCovExempt:string option) =
            acn_rust.ChoiceDependencyPres  v sChPath sAcc arrsChoiceItems sChoiceTypeName soCovExempt 
        override this.MultiAcnUpdate_checkEqual_pri0  (p1:string) (p2:string) =
            acn_rust.MultiAcnUpdate_checkEqual_pri0  p1 p2 
        override this.MultiAcnUpdate_checkEqual_str0  (p1:string) (p2:string) =
            acn_rust.MultiAcnUpdate_checkEqual_str0  p1 p2 
        override this.MultiAcnUpdate_get_first_init_value_pri  (sV0:string) (sVi:string) (sChPath:string) (bIsFirst:bool) (bIsSingleElement:bool) =
            acn_rust.MultiAcnUpdate_get_first_init_value_pri  sV0 sVi sChPath bIsFirst bIsSingleElement 
        override this.MultiAcnUpdate_get_first_init_value_str  (sV0:string) (sVi:string) (sChPath:string) (bIsFirst:bool) (bIsSingleElement:bool) =
            acn_rust.MultiAcnUpdate_get_first_init_value_str  sV0 sVi sChPath bIsFirst bIsSingleElement 
        override this.MultiAcnUpdate_checkEqual_pri  (sV0:string) (sVi:string) (sChPath:string) (bIsAlwaysInit:bool) =
            acn_rust.MultiAcnUpdate_checkEqual_pri  sV0 sVi sChPath bIsAlwaysInit 
        override this.MultiAcnUpdate_checkEqual_str  (sV0:string) (sVi:string) (sChPath:string) (bIsAlwaysInit:bool) =
            acn_rust.MultiAcnUpdate_checkEqual_str  sV0 sVi sChPath bIsAlwaysInit 
        override this.MultiAcnUpdate  (v:string) (sV0:string) (sErrCode:string) (arrsLocalDeclarations:seq<string>) (arrsLocalUpdateStatements:seq<string>) (arrsGetFirstIntValue:seq<string>) (bIsFirstIntValueSingle:bool) (arrsLocalCheckEquality:seq<string>) (sDefaultExpr:string) (bSetInitFlag:bool) (bNoSourceDefault:bool) (bNoSourceLeavesUnset:bool) =
            acn_rust.MultiAcnUpdate  v sV0 sErrCode arrsLocalDeclarations arrsLocalUpdateStatements arrsGetFirstIntValue bIsFirstIntValueSingle arrsLocalCheckEquality sDefaultExpr bSetInitFlag bNoSourceDefault bNoSourceLeavesUnset 
        override this.checkAccessPath  (arrsCheckPaths:seq<string>) (sUpdateStatement:string) (v:string) (sInitExpr:string) (bDefaultWhenAbsent:bool) =
            acn_rust.checkAccessPath  arrsCheckPaths sUpdateStatement v sInitExpr bDefaultWhenAbsent 
        override this.SizeDependency_oct_str_containing  (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (v:string) (bIsOctet:bool) (sInner:string) (sLocalVarType:string) (bSetInitFlag:bool) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) =
            acn_rust.SizeDependency_oct_str_containing  p sFuncName sReqBytesForUperEncoding v bIsOctet sInner sLocalVarType bSetInitFlag soNoCheckNote arrnPadResidues 
        override this.octet_string_containing_ext_field_func  (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (nReqBytes:BigInteger) (sExtField:string) (sErrCode:string) (soInner:string option) (bDeducedContent:bool) (codec:Codec) =
            acn_rust.octet_string_containing_ext_field_func  p sFuncName sReqBytesForUperEncoding nReqBytes sExtField sErrCode soInner bDeducedContent codec
        override this.octet_string_containing_deferred_func  (p:string) (sFuncName:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bDeducedContent:bool) (bCannotFail:bool) (soFixedOctets:string option) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (arrnPadResidues:seq<BigInteger>) (soGuardedPatch:string option) (codec:Codec) =
            acn_rust.octet_string_containing_deferred_func  p sFuncName sDetParamName sPatchFuncName sValue soNBits sErrCode bDeducedContent bCannotFail soFixedOctets soCovExempt soNoCheckNote nMaxRegion arrnPadResidues soGuardedPatch codec
        override this.octet_string_containing_deferred_fixed_func  (p:string) (sFuncName:string) (nOctets:BigInteger) (sErrCode:string) (soFixedOctets:string option) (soNoCheckNote:string option) (noContentsMaxBits:BigInteger option) (soCallNote:string option) (codec:Codec) =
            acn_rust.octet_string_containing_deferred_fixed_func  p sFuncName nOctets sErrCode soFixedOctets soNoCheckNote noContentsMaxBits soCallNote codec
        override this.octet_string_containing_deferred_embedded_func  (p:string) (sFuncName:string) (nMinSize:BigInteger) (nMaxSize:BigInteger) (nBits:BigInteger) (sErrCode:string) (bDeducedContent:bool) (soFixedOctets:string option) (soCovExempt:string option) (soCovExemptFits:string option) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) (codec:Codec) =
            acn_rust.octet_string_containing_deferred_embedded_func  p sFuncName nMinSize nMaxSize nBits sErrCode bDeducedContent soFixedOctets soCovExempt soCovExemptFits soNoCheckNote arrnPadResidues codec
        override this.octet_string_containing_deferred_wrapper  (sBody:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bDeducedContent:bool) (bCannotFail:bool) (soFixedOctets:string option) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (arrnPadResidues:seq<BigInteger>) (soGuardedPatch:string option) (codec:Codec) =
            acn_rust.octet_string_containing_deferred_wrapper  sBody sDetParamName sPatchFuncName sValue soNBits sErrCode bDeducedContent bCannotFail soFixedOctets soCovExempt soNoCheckNote nMaxRegion arrnPadResidues soGuardedPatch codec
        override this.bit_string_containing_deferred_func  (p:string) (sFuncName:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bCannotFail:bool) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (soGuardedPatch:string option) (codec:Codec) =
            acn_rust.bit_string_containing_deferred_func  p sFuncName sDetParamName sPatchFuncName sValue soNBits sErrCode bCannotFail soCovExempt soNoCheckNote nMaxRegion soGuardedPatch codec
        override this.bit_string_containing_deferred_fixed_func  (p:string) (sFuncName:string) (codec:Codec) =
            acn_rust.bit_string_containing_deferred_fixed_func  p sFuncName codec
        override this.bit_string_containing_deferred_embedded_func  (p:string) (sFuncName:string) (nMinSize:BigInteger) (nMaxSize:BigInteger) (nBits:BigInteger) (sErrCode:string) (soNoCheckNote:string option) (codec:Codec) =
            acn_rust.bit_string_containing_deferred_embedded_func  p sFuncName nMinSize nMaxSize nBits sErrCode soNoCheckNote codec
        override this.bit_string_containing_deferred_wrapper  (sBody:string) (sDetParamName:string) (sPatchFuncName:string) (sValue:string) (soNBits:string option) (sErrCode:string) (bCannotFail:bool) (soCovExempt:string option) (soNoCheckNote:string option) (nMaxRegion:BigInteger) (soGuardedPatch:string option) (codec:Codec) =
            acn_rust.bit_string_containing_deferred_wrapper  sBody sDetParamName sPatchFuncName sValue soNBits sErrCode bCannotFail soCovExempt soNoCheckNote nMaxRegion soGuardedPatch codec
        override this.bit_string_containing_ext_field_func  (p:string) (sFuncName:string) (sReqBytesForUperEncoding:string) (sReqBitsForUperEncoding:string) (nReqBits:BigInteger) (sExtField:string) (sErrCode:string) (codec:Codec) =
            acn_rust.bit_string_containing_ext_field_func  p sFuncName sReqBytesForUperEncoding sReqBitsForUperEncoding nReqBits sExtField sErrCode codec
        override this.rtlModuleName  () =
            acn_rust.rtlModuleName  () 
        override this.sparkAnnotations  (sTypeDefName:string) (codec:Codec) =
            acn_rust.sparkAnnotations  sTypeDefName codec
        override this.sparkAnnotations_deducedFixed  (sTypeDefName:string) =
            acn_rust.sparkAnnotations_deducedFixed  sTypeDefName 
        override this.octet_string_containing_func  (p:string) (sFuncName:string) (sContainedType:string) (sReqBytesForAcnEncoding:string) (nBits:BigInteger) (nMinSize:BigInteger) (nMaxSize:BigInteger) (bFixedSize:bool) (sErrCode:string) (bDeducedContent:bool) (soNoCheckNote:string option) (arrnPadResidues:seq<BigInteger>) (codec:Codec) =
            acn_rust.octet_string_containing_func  p sFuncName sContainedType sReqBytesForAcnEncoding nBits nMinSize nMaxSize bFixedSize sErrCode bDeducedContent soNoCheckNote arrnPadResidues codec
        override this.bit_string_containing_func  (p:string) (sFuncName:string) (sContainedType:string) (sReqBytesForAcnEncoding:string) (sReqBitsForUperEncoding:string) (nBits:BigInteger) (nMinSize:BigInteger) (nMaxSize:BigInteger) (bFixedSize:bool) (sErrCode:string) (soNoCheckNote:string option) (codec:Codec) =
            acn_rust.bit_string_containing_func  p sFuncName sContainedType sReqBytesForAcnEncoding sReqBitsForUperEncoding nBits nMinSize nMaxSize bFixedSize sErrCode soNoCheckNote codec
        override this.acn_deferred_det_declare  (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_declare  sDetName codec
        override this.acn_deferred_det_init_value  (sInitFuncName:string) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_init_value  sInitFuncName sDetName codec
        override this.acn_deferred_det_init_ptr  (sInitFuncName:string) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_init_ptr  sInitFuncName sDetName codec
        override this.acn_deferred_det_patch_value  (sPatchFuncName:string) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_value  sPatchFuncName sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_patch_ptr  (sPatchFuncName:string) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_ptr  sPatchFuncName sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_init_value_with_size  (sInitFuncName:string) (nBits:BigInteger) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_init_value_with_size  sInitFuncName nBits sDetName codec
        override this.acn_deferred_det_init_ptr_with_size  (sInitFuncName:string) (nBits:BigInteger) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_init_ptr_with_size  sInitFuncName nBits sDetName codec
        override this.acn_deferred_det_patch_value_with_size  (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_value_with_size  sPatchFuncName nBits sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_patch_ptr_with_size  (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_ptr_with_size  sPatchFuncName nBits sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_patch_value_str  (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_value_str  sPatchFuncName nBits sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_patch_ptr_str  (sPatchFuncName:string) (nBits:BigInteger) (sValue:string) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_ptr_str  sPatchFuncName nBits sValue sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_formal_param  (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_formal_param  sDetName codec
        override this.acn_deferred_det_actual_param  (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_actual_param  sDetName codec
        override this.acn_deferred_det_save_pos  (sVarName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_save_pos  sVarName codec
        override this.acn_deferred_det_distance_bytes  (sStart:string) (sEnd:string) (codec:Codec) =
            acn_rust.acn_deferred_det_distance_bytes  sStart sEnd codec
        override this.acn_deferred_det_kind_access  (p:string) (sAcc:string) =
            acn_rust.acn_deferred_det_kind_access  p sAcc 
        override this.acn_deferred_det_value_presence_bool  (p:string) (sAcc:string) (sChildName:string) =
            acn_rust.acn_deferred_det_value_presence_bool  p sAcc sChildName 
        override this.acn_deferred_det_switch_case_int  (sCaseName:string) (sVarName:string) (sValue:string) =
            acn_rust.acn_deferred_det_switch_case_int  sCaseName sVarName sValue 
        override this.acn_deferred_det_switch_int  (sVarName:string) (sKindAccess:string) (arrsCaseItems:seq<string>) (soCovExempt:string option) =
            acn_rust.acn_deferred_det_switch_int  sVarName sKindAccess arrsCaseItems soCovExempt 
        override this.acn_deferred_det_switch_case_str  (sCaseName:string) (sVarName:string) (sValue:string) =
            acn_rust.acn_deferred_det_switch_case_str  sCaseName sVarName sValue 
        override this.acn_deferred_det_switch_str  (sVarName:string) (sKindAccess:string) (arrsCaseItems:seq<string>) (soCovExempt:string option) =
            acn_rust.acn_deferred_det_switch_str  sVarName sKindAccess arrsCaseItems soCovExempt 
        override this.acn_deferred_det_fallback_omitted  (sDetName:string) (sConsumer:string) =
            acn_rust.acn_deferred_det_fallback_omitted  sDetName sConsumer 
        override this.acn_deferred_det_fallback_value  (sPatchFuncName:string) (sDefaultVal:string) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_fallback_value  sPatchFuncName sDefaultVal sDetName codec
        override this.acn_deferred_det_fallback_value_with_size  (sPatchFuncName:string) (sDefaultVal:string) (nBits:BigInteger) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_fallback_value_with_size  sPatchFuncName sDefaultVal nBits sDetName codec
        override this.acn_deferred_det_fallback_value_str  (sPatchFuncName:string) (sDefaultVal:string) (nBits:BigInteger) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_fallback_value_str  sPatchFuncName sDefaultVal nBits sDetName codec
        override this.acn_deferred_det_patch_bits_value  (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_bits_value  sPatchFuncName nBits sTag arrsEncTable sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_patch_bits_ptr  (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) (sErrCode:string) (bCannotFail:bool) (bSameValue:bool) (bProved:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_patch_bits_ptr  sPatchFuncName nBits sTag arrsEncTable sDetName sErrCode bCannotFail bSameValue bProved codec
        override this.acn_deferred_det_fallback_bits  (sPatchFuncName:string) (nBits:BigInteger) (sTag:string) (arrsEncTable:seq<string>) (sDetName:string) (codec:Codec) =
            acn_rust.acn_deferred_det_fallback_bits  sPatchFuncName nBits sTag arrsEncTable sDetName codec
        override this.acn_deferred_det_copy_tmp  (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_tmp  sDetAccess sTmpName bReadCannotFail codec
        override this.acn_deferred_det_copy_signed_tmp  (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_signed_tmp  sDetAccess sTmpName bReadCannotFail codec
        override this.acn_deferred_det_copy_bool_tmp  (sDetAccess:string) (sTmpName:string) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_bool_tmp  sDetAccess sTmpName bReadCannotFail codec
        override this.acn_deferred_det_copy_enum_tmp  (sDetAccess:string) (sTmpName:string) (sEnumTypeName:string) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_enum_tmp  sDetAccess sTmpName sEnumTypeName bReadCannotFail codec
        override this.acn_deferred_det_enum_wire_case  (sItemName:string) (sDetAccess:string) (sValue:string) =
            acn_rust.acn_deferred_det_enum_wire_case  sItemName sDetAccess sValue 
        override this.acn_deferred_det_copy_enum_number_tmp  (sDetAccess:string) (sTmpName:string) (sNumberName:string) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_enum_number_tmp  sDetAccess sTmpName sNumberName bReadCannotFail codec
        override this.acn_deferred_det_copy_enum_wire_tmp  (sDetAccess:string) (sTmpName:string) (arrsCases:seq<string>) (bReadCannotFail:bool) (codec:Codec) =
            acn_rust.acn_deferred_det_copy_enum_wire_tmp  sDetAccess sTmpName arrsCases bReadCannotFail codec
        override this.acn_deferred_det_access_value  (sDetName:string) =
            acn_rust.acn_deferred_det_access_value  sDetName 
        override this.acn_deferred_det_access_ptr  (sDetName:string) =
            acn_rust.acn_deferred_det_access_ptr  sDetName 
        override this.acn_deferred_det_access_bool_ptr  (sDetName:string) =
            acn_rust.acn_deferred_det_access_bool_ptr  sDetName 
        override this.acn_deferred_det_access_str_value  (sDetName:string) =
            acn_rust.acn_deferred_det_access_str_value  sDetName 
        override this.acn_deferred_det_access_str_ptr  (sDetName:string) =
            acn_rust.acn_deferred_det_access_str_ptr  sDetName 
        override this.acn_deferred_det_relative_access  (sRootId:string) (sFieldPath:string) =
            acn_rust.acn_deferred_det_relative_access  sRootId sFieldPath 
        override this.acn_deferred_det_uper_offset_sub  (sValue:string) (sOffset:string) =
            acn_rust.acn_deferred_det_uper_offset_sub  sValue sOffset 
        override this.acn_deferred_det_uper_offset_add  (sValue:string) (sOffset:string) =
            acn_rust.acn_deferred_det_uper_offset_add  sValue sOffset 
        override this.acn_deferred_det_mapped_value  (sValue:string) (sMF:string) (soMFM:string option) (sRtlType:string) (bToUInt:bool) =
            acn_rust.acn_deferred_det_mapped_value  sValue sMF soMFM sRtlType bToUInt 
        override this.acn_deferred_det_ref_to_signed  (sValue:string) =
            acn_rust.acn_deferred_det_ref_to_signed  sValue 
        override this.acn_deferred_det_mapped_guard  (sTmpType:string) (sMappedValue:string) (soMin:string option) (soMax:string option) (sErrCode:string) (sInStream:string) (sPatchCall:string) =
            acn_rust.acn_deferred_det_mapped_guard  sTmpType sMappedValue soMin soMax sErrCode sInStream sPatchCall 
        override this.acn_deferred_det_mapped_tmp  (sTmpType:string) (bToUInt:bool) =
            acn_rust.acn_deferred_det_mapped_tmp  sTmpType bToUInt 
        override this.acn_deferred_det_fallback_mapped_value  (sPatchFuncName:string) (soNBits:string option) (sDetName:string) (sTmpType:string) (sMappedValue:string) (sPatchValue:string) (soMin:string option) (soMax:string option) (sErrCode:string) (codec:Codec) =
            acn_rust.acn_deferred_det_fallback_mapped_value  sPatchFuncName soNBits sDetName sTmpType sMappedValue sPatchValue soMin soMax sErrCode codec
        override this.acn_deferred_det_bool_pattern_value  (sValue:string) (sTrueValue:string) (sFalseValue:string) =
            acn_rust.acn_deferred_det_bool_pattern_value  sValue sTrueValue sFalseValue 
        override this.acn_deferred_det_patch_loop  (sIdx:string) (sLength:string) (sBody:string) =
            acn_rust.acn_deferred_det_patch_loop  sIdx sLength sBody 
        override this.acn_deferred_det_preblock_wrap  (sPreBlock:string) (sPatchCall:string) =
            acn_rust.acn_deferred_det_preblock_wrap  sPreBlock sPatchCall 
        override this.acn_deferred_det_optional_producer_check  (sParent:string) (sAcc:string) (sProducer:string) (sConsumer:string) (sErrCode:string) =
            acn_rust.acn_deferred_det_optional_producer_check  sParent sAcc sProducer sConsumer sErrCode 
        override this.acn_deferred_det_optional_producer_wrap  (sParent:string) (sAcc:string) (sProducer:string) (sBody:string) =
            acn_rust.acn_deferred_det_optional_producer_wrap  sParent sAcc sProducer sBody 
        override this.acn_deferred_det_type_name  () =
            acn_rust.acn_deferred_det_type_name  () 
        override this.acn_deferred_det_init_expr  () =
            acn_rust.acn_deferred_det_init_expr  () 
        override this.acn_deferred_det_in_stream_value  (sDetName:string) =
            acn_rust.acn_deferred_det_in_stream_value  sDetName 
        override this.acn_deferred_det_in_stream_ptr  (sDetName:string) =
            acn_rust.acn_deferred_det_in_stream_ptr  sDetName 
        override this.acn_deferred_det_mark_in_stream  (sInStream:string) (sField:string) =
            acn_rust.acn_deferred_det_mark_in_stream  sInStream sField 
        override this.acn_deferred_det_reset  (sDetName:string) (sField:string) (sHolders:string) =
            acn_rust.acn_deferred_det_reset  sDetName sField sHolders 
        override this.AcnIntFullRange  (p:string) (sKind:string) (sWidth:string) (sSsuffix:string) (noBits:BigInteger option) =
            acn_rust.AcnIntFullRange  p sKind sWidth sSsuffix noBits 
        override this.Real_64_cannotFail  (p:string) (sEndianness:string) =
            acn_rust.Real_64_cannotFail  p sEndianness 
        override this.Real_32_cannotFail  (p:string) (sEndianness:string) =
            acn_rust.Real_32_cannotFail  p sEndianness 
        override this.Real_ScaledInt_uint_cannotFail  (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) =
            acn_rust.Real_ScaledInt_uint_cannotFail  p sTmpVar sIntBody sLow sScale 
        override this.Real_ScaledInt_sint_cannotFail  (p:string) (sTmpVar:string) (sIntBody:string) (sLow:string) (sScale:string) (sIntMin:string) =
            acn_rust.Real_ScaledInt_sint_cannotFail  p sTmpVar sIntBody sLow sScale sIntMin 
        override this.Acn_String_Ascii_FixSize_cannotFail  (p:string) =
            acn_rust.Acn_String_Ascii_FixSize_cannotFail  p 
        override this.EnumeratedEncValues_fullIndex  (p:string) (td:FE_EnumeratedTypeDefinition) (arrsItem:seq<string>) (sActualCodecFunc:string) (sFirstItemName:string) (sIntVal:string) (soCovExempt:string option) =
            acn_rust.EnumeratedEncValues_fullIndex  p td arrsItem sActualCodecFunc sFirstItemName sIntVal soCovExempt 
        override this.Choice_fullIndex  (p:string) (sAcc:string) (arrsChildren:seq<string>) (sChoiceIndexName:string) (td:FE_ChoiceTypeDefinition) (nIndexSizeInBits:BigInteger) =
            acn_rust.Choice_fullIndex  p sAcc arrsChildren sChoiceIndexName td nIndexSizeInBits 
        override this.Choice_fullIndex_init  (sErrCode:string) =
            acn_rust.Choice_fullIndex_init  sErrCode 
        override this.Acn_String_CharIndex_External_Field_Determinant_fullRange  (p:string) (sExtFld:string) (td:FE_StringTypeDefinition) (nCharSize:BigInteger) =
            acn_rust.Acn_String_CharIndex_External_Field_Determinant_fullRange  p sExtFld td nCharSize 
        override this.sequence_presence_optChild_noErrCode  (p:string) (sChName:string) (soExistVar:string option) =
            acn_rust.sequence_presence_optChild_noErrCode  p sChName soExistVar 
        override this.sparkAnnotationsAlwaysSucceeds  (sTypeDefName:string) =
            acn_rust.sparkAnnotationsAlwaysSucceeds  sTypeDefName 
        override this.BooleanPatternNoErrCode  (p:string) (bTruePattern:bool) (arrsBits:seq<string>) =
            acn_rust.BooleanPatternNoErrCode  p bTruePattern arrsBits 
        override this.sparkAnnotationsEncValidSucceeds  (sTypeDefName:string) (sValidator:string) (sVarName:string) =
            acn_rust.sparkAnnotationsEncValidSucceeds  sTypeDefName sValidator sVarName 
        override this.sparkAnnotationsEncBody  (sTypeDefName:string) (sValidator:string) (sVarName:string) (bAlwaysSucceeds:bool) =
            acn_rust.sparkAnnotationsEncBody  sTypeDefName sValidator sVarName bAlwaysSucceeds 
        override this.containing_contents_origin  (sBody:string) (codec:Codec) =
            acn_rust.containing_contents_origin  sBody codec
        override this.sparkAnnotationsSpecialisedDecode  (sVarName:string) (nMaxBits:BigInteger) (arrsPreFacts:seq<string>) (arrsRefsKept:seq<string>) (bValMutable:bool) =
            acn_rust.sparkAnnotationsSpecialisedDecode  sVarName nMaxBits arrsPreFacts arrsRefsKept bValMutable 
        override this.specialisedRefValueIn  (sRef:string) (arrsChoices:seq<string>) =
            acn_rust.specialisedRefValueIn  sRef arrsChoices 
        override this.specialisedRefValueAtMost  (sRef:string) (nMax:BigInteger) =
            acn_rust.specialisedRefValueAtMost  sRef nMax 
        override this.specialisedRefRange  (nLow:BigInteger) (nHigh:BigInteger) =
            acn_rust.specialisedRefRange  nLow nHigh 
        override this.sparkAnnotationsSpecialisedEncode  (sVarName:string) (nMaxBits:BigInteger) (arrsPreFacts:seq<string>) (arrsPostFacts:seq<string>) =
            acn_rust.sparkAnnotationsSpecialisedEncode  sVarName nMaxBits arrsPreFacts arrsPostFacts 
        override this.specialisedRefSlotUnset  (sRef:string) (nWidth:BigInteger) =
            acn_rust.specialisedRefSlotUnset  sRef nWidth 
        override this.specialisedRefSlotSameValue  (sRef:string) (nWidth:BigInteger) (nValue:BigInteger) =
            acn_rust.specialisedRefSlotSameValue  sRef nWidth nValue 
        override this.specialisedRefKept  (sRef:string) =
            acn_rust.specialisedRefKept  sRef 
        override this.specialisedRefKeptSameValue  (sRef:string) (nValue:BigInteger) =
            acn_rust.specialisedRefKeptSameValue  sRef nValue 
        override this.specialisedValidated  (sValidator:string) (sVarName:string) =
            acn_rust.specialisedValidated  sValidator sVarName 

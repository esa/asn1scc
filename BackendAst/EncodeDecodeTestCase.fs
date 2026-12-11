module EncodeDecodeTestCase
open System
open System.Numerics
open System.Globalization
open System.IO

open FsUtils
open CommonTypes
open Asn1AcnAst
open Asn1Fold
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language



let getFuncName (r:Asn1AcnAst.AstRoot)  (sEncoding:string) (typeId:ReferenceToType) (td:FE_TypeDefinition)=
    match typeId.tasInfo with
    | None -> None
    | Some _ -> Some (td.typeName + "_" + sEncoding + "enc_dec")



type StatementKind =
    //|Update_DecIn     of AcnTypes.AcnParameter
    |Encode_input
    |Decode_output
    |Validate_output
    |Compare_input_output
    |Decode_sweep
    |Write_bitstream_to_file


let OptFlatMap fun1 u =
    match u with
    | None  -> None
    | Some uu ->
       match uu with
       | None   -> None
       | Some uuu -> fun1 uuu

let rec getAmberDecode (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) =
    match t.Kind with
    | Asn1AcnAst.IA5String    _ -> ""
    | Asn1AcnAst.NumericString _ -> ""
    | Asn1AcnAst.ReferenceType z -> getAmberDecode lm z.resolvedType
    | _                          -> lm.lg.amberDecodePrefix

// ATC wrappers for transitively retained codecs also call initialization,
// equality and validation functions. Keep those with -icdPdus selection.
let private addTestFunctionCalls (t:Asn1AcnAst.Asn1Type) funcType
                                (eqFunc:EqualFunction) (isValidFunc:IsValidFunction option) us =
    match t.id.tasInfo with
    | None -> us
    | Some tasInfo ->
        let dependencies = [
            yield InitFunctionType
            match eqFunc.isEqualFuncName with
            | Some _ -> yield EqualFunctionType
            | None -> ()
            match isValidFunc with
            | Some fnc ->
                match fnc.funcName with
                | Some _ -> yield IsValidFunctionType
                | None -> ()
            | None -> ()
        ]
        dependencies |> List.fold (fun st dependency ->
            addFunctionCallToState st {Caller.typeId=tasInfo; funcType=funcType}
                {Callee.typeId=tasInfo; funcType=dependency}) us

// Decode fault sweep (coverage step 10): the sweep statement after Compare_input_output, the adapter emitted
// before the test function (C) and the helper emitted once per file (C); None when the language has no sweep
// or the type no decode function.
type private DecodeSweepParts = {
    statement   : string
    adapter     : string
    helper      : string
}

// Bit offsets of the offset round trips (Ada, 15b; C encodes from bit 1..7 since 14c1): a value is encoded again from
// bit 1 .. last of a stream with `extra` bytes more than the type needs (the _aux Pre holds: last < 8 * extra). A type
// with word / dword alignment needs the offsets up to 15 / 31 to reach every residue of its first alignment.
let private offsetRoundTrips (maxAlignment:AcnGenericTypes.AcnAlignment option) =
    match maxAlignment with
    | None
    | Some AcnGenericTypes.NextByte  -> 7I, 1I
    | Some AcnGenericTypes.NextWord  -> 15I, 2I
    | Some AcnGenericTypes.NextDWord -> 31I, 4I

// Coverage cycle 15d: the bytes of the fragmentation headers (+ the byte after each) of the value of a test function whose
// type has a fixed-size fragmented encoding (SIZE(N), N >= 64K): the decode sweep corrupts them too, as its head / tail
// positions do not reach the headers deep inside the value. Only the shapes that corpus files test: the type of the test
// function itself (a reference resolved, the value at bit 0), IA5String / NumericString / OCTET STRING / BIT STRING, uPER
// and an ACN encoding that is the uPER one (a string without ACN properties; a fixed-size OCTET / BIT STRING is encoded
// by ACN without headers). Not a SEQUENCE OF (no fixture). A position can only be wasted, not wrong: the corruption
// oracle holds for any byte.
type private SweepEncoding =
    | SweepUper
    | SweepAcn

let rec private fragmentationHeaderBytes (enc:SweepEncoding) (t:Asn1AcnAst.Asn1Type) : BigInteger list =
    // the sweep corrupts the first 2 and the last 2 bytes at any budget (asn1scc_sweep_positions / Ada
    // Decode_Corruption_Sweep: at least 2 positions per end): not again
    let fixedFragmented (minSize:BigInteger) (maxSize:BigInteger) (itemBits:BigInteger) =
        match minSize = maxSize && maxSize >= FragmentationLayout.C64K with
        | true  ->
            let encodedBytes = (FragmentationLayout.fixedSizeFragmentedBits maxSize itemBits + 7I) / 8I
            FragmentationLayout.fixedSizeFragmentationHeaderBytes maxSize itemBits |> List.filter (fun p -> p >= 2I && p < encodedBytes - 2I)
        | false -> []
    let stringHeaders (o:Asn1AcnAst.StringType) =
        fixedFragmented o.minSize.uper o.maxSize.uper (GetNumberOfBitsForNonNegativeInteger (BigInteger (o.uperCharSet.Length - 1)))
    match enc, t.acnAlignment with
    | SweepAcn, Some _  -> []
    | SweepAcn, None
    | SweepUper, _      ->
        match t.Kind, enc with
        | Asn1AcnAst.ReferenceType z, _ ->
            match z.encodingOptions with
            | Some _    -> []           // a CONTAINING: the contents are inside an octet / bit string
            | None      -> fragmentationHeaderBytes enc z.resolvedType
        | Asn1AcnAst.IA5String o, SweepUper
        | Asn1AcnAst.NumericString o, SweepUper -> stringHeaders o
        | Asn1AcnAst.IA5String o, SweepAcn
        | Asn1AcnAst.NumericString o, SweepAcn ->
            match o.acnEncodingClass with
            | Asn1AcnAst.Acn_Enc_String_uPER _                                   -> stringHeaders o
            | Asn1AcnAst.Acn_Enc_String_uPER_Ascii _
            | Asn1AcnAst.Acn_Enc_String_Ascii_Null_Terminated _
            | Asn1AcnAst.Acn_Enc_String_Ascii_External_Field_Determinant _
            | Asn1AcnAst.Acn_Enc_String_CharIndex_External_Field_Determinant _
            | Asn1AcnAst.Acn_Enc_String_Ascii_Deduced _                          -> []
        | Asn1AcnAst.OctetString o, SweepUper   -> fixedFragmented o.minSize.uper o.maxSize.uper 8I
        | Asn1AcnAst.BitString o, SweepUper     -> fixedFragmented o.minSize.uper o.maxSize.uper 1I
        | Asn1AcnAst.OctetString _, SweepAcn
        | Asn1AcnAst.BitString _, SweepAcn      -> []
        | Asn1AcnAst.Integer _, _ | Asn1AcnAst.Real _, _ | Asn1AcnAst.NullType _, _ | Asn1AcnAst.Boolean _, _
        | Asn1AcnAst.Enumerated _, _ | Asn1AcnAst.ObjectIdentifier _, _ | Asn1AcnAst.TimeType _, _
        | Asn1AcnAst.SequenceOf _, _ | Asn1AcnAst.Sequence _, _ | Asn1AcnAst.Choice _, _ -> []

// The encoder (soEncFunName) and the value (sVal) are for the truncation at a bit offset (14c1): the value is encoded
// again from bit 1..7 of the buffer. The Equal function, the init function and the offsets are for the Ada offset
// round trips (15b).
let private decodeSweepParts (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (modName:string) (funcName:string) (sTasName:string) (sEnc:string) (sAmber:string) (sVal:string) (isValidFunc: IsValidFunction option) (soEncFunName:string option) (decFunName:string option) (isLiveDeduced:bool) (soEqualFunc:string option) (maxAlignment:AcnGenericTypes.AcnAlignment option) (arrnCorruptAt:BigInteger list) =
    let soIsValid = isValidFunc |> Option.bind (fun f -> f.funcName)
    let sInitFunc = sTasName + lm.init.methodNameSuffix()
    let nLastOffset, nExtraBytes = offsetRoundTrips maxAlignment
    let parts bTruncate decName =
        {
            DecodeSweepParts.statement = lm.atc.Codec_DecodeSweep modName funcName decName soEncFunName sTasName sEnc sAmber sVal soIsValid bTruncate isLiveDeduced r.args.atcSweepBudget soEqualFunc sInitFunc nLastOffset nExtraBytes arrnCorruptAt
            adapter = lm.atc.Codec_DecodeSweep_adapter modName funcName decName soEncFunName sTasName sAmber soIsValid
            helper = lm.atc.Codec_DecodeSweep_helper r.args.atcSweepBudget
        }
    match decFunName, lm.lg.atcDecodeSweep isLiveDeduced with
    | None, _                                       -> None
    | Some _, NoDecodeSweep                         -> None
    | Some decName, CorruptionSweep                 -> Some (parts false decName)
    | Some decName, TruncationAndCorruptionSweep    -> Some (parts true decName)

let private withSweepAdapter (sweep:DecodeSweepParts option) (func:string) =
    match sweep with
    | Some s when s.adapter.Trim() <> "" -> s.adapter + "\n" + func
    | _                                  -> func

let private sweepPrelude (sweep:DecodeSweepParts option) =
    match sweep with
    | Some s when s.helper.Trim() <> "" -> Some s.helper
    | _                                 -> None

let private encDecStatements (sweep:DecodeSweepParts option) =
    match sweep with
    | None   -> [Encode_input; Decode_output; Validate_output; Compare_input_output; Write_bitstream_to_file]
    | Some _ -> [Encode_input; Decode_output; Validate_output; Compare_input_output; Decode_sweep; Write_bitstream_to_file]

let _createUperEncDecFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : UPerFunction option) (decFunc : UPerFunction option)   (us:State)  =
    let sEnc = lm.lg.atc.uperPrefix

    let funcName            = getFuncName r  sEnc t.id (lm.lg.getTypeDefinition t.FT_TypeDefinition)
    let modName = ToC t.id.AcnAbsPath.Head

    let printCodec_body         = lm.atc.PrintCodec_body
    let printCodec_body_header  = lm.atc.PrintCodec_spec
    let joinItems               = lm.atc.JoinItems
    let encode                  = lm.atc.Codec_Encode
    let decode                  = lm.atc.Codec_Decode
    let validateOutput          = lm.atc.Codec_validate_output
    let compareInputWithOutput  = lm.atc.Codec_compare_input_with_output
    let write_bitstreamToFile   = lm.atc.Codec_write_bitstreamToFile

    let p   = lm.lg.getParamTypeAtc t Encode //  t.getParamType l Encode
    let varName = p.accessPath.rootId
    let sStar = lm.lg.getStar p.accessPath //p.arg.getStar l
    let sAmberDecode = getAmberDecode lm t
    let sAmberIsValid = getAmberDecode lm t

    match funcName  with
    | None              -> None, us
    | Some funcName     ->
        let sweep = decodeSweepParts r lm modName funcName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sEnc sAmberDecode varName isValidFunc (encFunc |> Option.bind (fun f -> f.funcName)) (decFunc |> Option.bind (fun f -> f.funcName)) false eqFunc.isEqualFuncName None (fragmentationHeaderBytes SweepUper t)

        let printStatement stm sNestedContent =
            let content=
                match stm with
                |Encode_input           -> option {
                                                let! encF = encFunc
                                                let! encFunName = encF.funcName
                                                return encode modName encFunName varName
                                           }
                |Decode_output          -> option {
                                                let! decF = decFunc
                                                let! decFunName = decF.funcName
                                                return decode modName decFunName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sEnc sAmberDecode
                                           }

                |Validate_output        ->
                                           option {
                                                let! f = isValidFunc
                                                let! fname = f.funcName
                                                return validateOutput modName fname sAmberIsValid
                                           }
                |Compare_input_output   ->
                                           option {
                                                let! fname = eqFunc.isEqualFuncName
                                                return compareInputWithOutput modName fname varName sAmberIsValid
                                           }
                |Decode_sweep           -> sweep |> Option.map (fun z -> z.statement)
                |Write_bitstream_to_file -> option {
                                                return write_bitstreamToFile ()
                                            }
            joinItems (content.orElse "") sNestedContent

        match hasUperEncodeFunction encFunc with
        | true  ->
            let sNestedStatements =
                let rec printStatements statements : string option =
                    match statements with
                    |[]     -> None
                    |x::xs  ->
                        match printStatements xs with
                        | None                 -> Some (printStatement x  None)
                        | Some childrenCont    -> Some (printStatement x  (Some childrenCont))
                printStatements (encDecStatements sweep)

            let func =
                printCodec_body modName funcName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName "" (sNestedStatements.orElse "") "UPER" "uPER"
                |> withSweepAdapter sweep
            let funcDef = printCodec_body_header funcName  modName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName
            let ret =
                {
                    EncodeDecodeTestFunc.funcName   = funcName
                    func                            = func
                    funcDef                         = funcDef
                    filePrelude                     = sweepPrelude sweep
                }
            Some ret, addTestFunctionCalls t UperEncDecFunctionType eqFunc isValidFunc us
        | false -> None, us

let createUperEncDecFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : UPerFunction option) (decFunc : UPerFunction option)   (us:State)  =
    match r.args.generateAutomaticTestCases with
    | true  -> _createUperEncDecFunction r lm t typeDefinition eqFunc isValidFunc encFunc decFunc  us
    | false -> None, us


let _createAcnEncDecFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : AcnFunction option) (decFunc : AcnFunction option)   (us:State)  =
    //let sEnc = match ProgrammingLanguage.ActiveLanguages.Head with | Scala -> "ACN" | _ -> lm.lg.atc.acnPrefix
    let sEnc = lm.lg.atc.acnPrefix

    let funcName            = getFuncName r sEnc t.id (lm.lg.getTypeDefinition t.FT_TypeDefinition)
    let modName             = ToC t.id.AcnAbsPath.Head

    let printCodec_body             = lm.atc.PrintCodec_body
    let printCodec_body_header      = lm.atc.PrintCodec_spec
    let joinItems                   = lm.atc.JoinItems
    let encode                      = lm.atc.Codec_Encode
    //'size deduced' PDUs must be decoded from a bitstream attached to exactly
    //the encoded length (Docs/deduced-size-spec.md par.9/par.10)
    let decode                      = match isLiveDeduced t with
                                      | true  -> lm.atc.Codec_Decode_exact_length
                                      | false -> lm.atc.Codec_Decode
    let validateOutput              = lm.atc.Codec_validate_output
    let compareInputWithOutput      = lm.atc.Codec_compare_input_with_output
    let write_bitstreamToFile       = lm.atc.Codec_write_bitstreamToFile

    let p  = lm.lg.getParamTypeAtc t Encode
    let varName = p.accessPath.rootId
    let sStar = lm.lg.getStar p.accessPath
    let sAmberDecode = getAmberDecode lm t
    let sAmberIsValid = getAmberDecode lm t
    let bHasAcnEncodeFunction = hasAcnEncodeFunction encFunc t.acnParameters t.id.tasInfo
    match bHasAcnEncodeFunction with
    | false -> None, us
    | true  ->
        match funcName  with
        | None              -> None, us
        | Some funcName     ->
            let sweep = decodeSweepParts r lm modName funcName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sEnc sAmberDecode varName isValidFunc (encFunc |> Option.bind (fun f -> f.funcName)) (decFunc |> Option.bind (fun f -> f.funcName)) (isLiveDeduced t) eqFunc.isEqualFuncName t.maxAlignment (fragmentationHeaderBytes SweepAcn t)
            let printStatement stm sNestedContent =
                let content=
                    match stm with
                    |Encode_input           -> option {
                                                    let! encF = encFunc
                                                    let! encFunName = encF.funcName
                                                    return encode modName encFunName varName
                                               }
                    |Decode_output          -> option {
                                                    let! decF = decFunc
                                                    let! decFunName = decF.funcName
                                                    return decode modName decFunName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sEnc sAmberDecode
                                               }

                    |Validate_output        ->
                                               option {
                                                    let! f = isValidFunc
                                                    let! fname = f.funcName
                                                    return validateOutput modName fname sAmberIsValid
                                               }
                    |Compare_input_output   ->
                                               option {
                                                    let! fname = eqFunc.isEqualFuncName
                                                    return compareInputWithOutput modName fname varName sAmberIsValid
                                               }
                    |Decode_sweep           -> sweep |> Option.map (fun z -> z.statement)
                    |Write_bitstream_to_file -> option {
                                                    return write_bitstreamToFile ()
                                                }
                joinItems (content.orElse "") sNestedContent

            match bHasAcnEncodeFunction with
            | true  ->
                let sNestedStatements =
                    let rec printStatements statements : string option =
                        match statements with
                        |[]     -> None
                        |x::xs  ->
                            match printStatements xs with
                            | None                 -> Some (printStatement x  None)
                            | Some childrenCont    -> Some (printStatement x  (Some childrenCont))

                    printStatements (encDecStatements sweep)

                let func =
                    printCodec_body modName funcName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName sEnc (sNestedStatements.orElse "") "ACN" "ACN"
                    |> withSweepAdapter sweep
                let funcDef = printCodec_body_header funcName modName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName

                let ret =
                    {
                        EncodeDecodeTestFunc.funcName   = funcName
                        func                            = func
                        funcDef                         = funcDef
                        filePrelude                     = sweepPrelude sweep
                    }
                Some ret, addTestFunctionCalls t AcnEncDecFunctionType eqFunc isValidFunc us
            | false -> None, us


let createAcnEncDecFunction (r:Asn1AcnAst.AstRoot)  (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : AcnFunction option) (decFunc : AcnFunction option)   (us:State)  =
    match r.args.generateAutomaticTestCases with
    | true  -> _createAcnEncDecFunction r lm t typeDefinition eqFunc isValidFunc encFunc decFunc  us
    | false -> None, us

let _createXerEncDecFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : XerFunctionRec) (decFunc : XerFunctionRec)   (us:State)  =
    let sEnc = lm.lg.atc.xerPrefix
    let funcName            = getFuncName r sEnc t.id (lm.lg.getTypeDefinition t.FT_TypeDefinition)
    let modName = ToC t.id.AcnAbsPath.Head

    let printCodec_body                 = lm.atc.PrintCodec_body_XER
    let printCodec_body_header          = lm.atc.PrintCodec_spec
    let joinItems                       = lm.atc.JoinItems
    let write_bitstreamToFile           = lm.atc.Codec_write_CharstreamToFile
    let encodeXER                       = lm.atc.Codec_Encode_XER
    let decode                          = lm.atc.Codec_Decode_XER
    let validateOutput                  = lm.atc.Codec_validate_output
    let compareInputWithOutput          = lm.atc.Codec_compare_input_with_output

    let p   = lm.lg.getParamTypeAtc t Encode
    let varName = p.accessPath.rootId
    let sStar = lm.lg.getStar p.accessPath
    let sAmberDecode = getAmberDecode lm t
    let sAmberIsValid = getAmberDecode lm t

    match funcName  with
    | None              -> None, us
    | Some funcName     ->

        let printStatement stm sNestedContent =
            let content=
                match stm with
                |Encode_input           -> option {
                                                let encF = encFunc
                                                let! encFunName = encF.funcName
                                                let sTasName = typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName
                                                return encodeXER modName encFunName varName sTasName
                                           }
                |Decode_output          -> option {
                                                let decF = decFunc
                                                let! decFunName = decF.funcName
                                                return decode modName decFunName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sEnc sAmberDecode
                                           }

                |Validate_output        ->
                                           option {
                                                let! f = isValidFunc
                                                let! fname = f.funcName
                                                return validateOutput modName fname sAmberIsValid
                                           }
                |Compare_input_output   ->
                                           option {
                                                let! fname = eqFunc.isEqualFuncName
                                                return compareInputWithOutput modName fname varName sAmberIsValid
                                           }
                |Decode_sweep           -> None   // binary encodings only
                |Write_bitstream_to_file -> option {
                                                    return write_bitstreamToFile ()
                                                }
            joinItems (content.orElse "") sNestedContent

        let sNestedStatements =
            let rec printStatements statements : string option =
                match statements with
                |[]     -> None
                |x::xs  ->
                    match printStatements xs with
                    | None                 -> Some (printStatement x  None)
                    | Some childrenCont    -> Some (printStatement x  (Some childrenCont))
            printStatements [Encode_input; Decode_output; Validate_output; Compare_input_output; Write_bitstream_to_file]

        let func = printCodec_body modName funcName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName sEnc (sNestedStatements.orElse "")
        let funcDef = printCodec_body_header funcName  modName (typeDefinition.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName) sStar varName
        let ret =
            {
                EncodeDecodeTestFunc.funcName   = funcName
                func                            = func
                funcDef                         = funcDef
                filePrelude                     = None
            }
        // cycle i379 (stage c): the XER test function calls the type's validator and _Equal (Validate_output,
        // Compare_input_output) like the uPER / ACN ones; under -icdPdus they need these edges (`Top ::= SEQUENCE { a
        // MyInt }`, -atc -XER -icdPdus Top: MyInt_XER_enc_dec called MyInt_Equal, which Top's inline Equal never reaches)
        Some ret, addTestFunctionCalls t XerEncDecFunctionType eqFunc isValidFunc us


let createXerEncDecFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (typeDefinition:TypeDefinitionOrReference) (eqFunc:EqualFunction) (isValidFunc: IsValidFunction option) (encFunc : XerFunction) (decFunc : XerFunction)   (us:State)  =
    match r.args.generateAutomaticTestCases with
    | true  ->
        match encFunc, decFunc with
        | XerFunction encFunc, XerFunction decFunc ->
            _createXerEncDecFunction r lm t typeDefinition eqFunc isValidFunc encFunc decFunc  us
        | XerFunctionDummy, XerFunctionDummy -> None, us
        | _         -> raise (BugErrorException "createXerEncDecFunction")
    | false -> None, us

(*
Automatic Test case values

*)




let foldGenericCon  (c:GenericConstraint<'v>)  =
    foldGenericConstraint
        (fun _ e1 e2 b s      -> e1@e2, s)
        (fun _ e1 e2 s        -> e1@e2, s)
        (fun _ e s            -> [], s)
        (fun _ e1 e2 s        -> e1, s)
        (fun _ e s            -> e, s)
        (fun _ e1 e2 s        -> e1@e2, s)
        (fun _ v  s           -> [v] ,s)
        c
        0 |> fst



let foldRangeCon  getNext getPrev min max zero (c:RangeTypeConstraint<'v1,'v1>)  =
    foldRangeTypeConstraint
        (fun _ e1 e2 b s      -> e1@e2, s)    //union
        (fun _ e1 e2 s        -> e1@e2, s)    //Intersection
        (fun _ e s            -> [], s)       //AllExcept
        (fun _ e1 e2 s        -> e1, s)       //ExceptConstraint
        (fun _ e s            -> e, s)        //RootConstraint
        (fun _ e1 e2 s        -> e1@e2, s)    //RootConstraint2
        (fun _ v  s         -> [v] ,s)        // SingleValueConstraint
        (fun _ v1 v2  minIsIn maxIsIn s   ->  //RangeConstraint
            [(if minIsIn then v1 else (getNext v1));(if maxIsIn then v2 else (getPrev v2))], s)
        (fun _ v1 minIsIn s   -> [(if minIsIn then v1 else (getNext v1)); max], s) //Constraint_val_MAX
        (fun _ v2 maxIsIn s   -> [min; (if maxIsIn then v2 else (getPrev v2))], s) //Constraint_MIN_val
        c
        0 |> fst

let foldSizableConstraint  (c:SizableTypeConstraint<'v>) =
    foldSizableTypeConstraint2
        (fun _ e1 e2 b s      -> e1@e2, s)
        (fun _ e1 e2 s        -> e1@e2, s)
        (fun _ e s            -> [], s)
        (fun _ e1 e2 s        -> e1, s)
        (fun _ e s            -> e, s)
        (fun _ e1 e2 s        -> e1@e2, s)
        (fun _ v  s           -> [v] ,s)
        (fun _ intCon s       -> [], s)
        c
        0 |> fst



let IntegerAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer) =
    let orig = o.AllCons
    let allCons = DastValidate2.getIntSimplifiedConstraints r o.isUnsigned o.AllCons
    let min = r.args.IntMin o.isUnsigned
    let max = r.args.IntMax o.isUnsigned
    let getNext a = match a < max with true -> a + 1I | false -> max
    let getPrev a = match a > min with true -> a - 1I | false -> min
    match allCons with
    | []    -> [min; 0I; max] |> Seq.distinct |> Seq.toList
    | _     ->
        let ret = allCons |> List.collect (foldRangeCon  getNext getPrev min max 0I ) |> Seq.distinct |> Seq.toList
        let aaa = ret |> List.filter (isValidValueRanged allCons)
        aaa

let RealAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real) =
    let allCons = o.AllCons
    let min, max =
        match r.args.floatingPointSizeInBytes = 4I with
        | true  -> (double Single.MinValue/10.0), (double Single.MaxValue/10.0)
        | false ->
            match o.acnEncodingClass with
            | Real_uPER                           -> Double.MinValue, Double.MaxValue
            | Real_IEEE754_32_big_endian          -> (double Single.MinValue), (double Single.MaxValue)
            | Real_IEEE754_64_big_endian          -> Double.MinValue, Double.MaxValue
            | Real_IEEE754_32_little_endian       -> (double Single.MinValue), (double Single.MaxValue)
            | Real_IEEE754_64_little_endian       -> Double.MinValue, Double.MaxValue
            //scaled-integer encoding requires a closed range constraint, so the fold below
            //always narrows these defaults to the constraint bounds (which round-trip exactly)
            | Real_ScaledInt _                    -> Double.MinValue, Double.MaxValue


    match allCons with
    | []    -> [min; 0.0; max]
    | _     ->
        let ret = allCons |> List.collect (foldRangeCon id id min max 0.0 ) |> Seq.distinct |> Seq.toList
        let aaa = ret |> List.filter (isValidValueRanged allCons)
        aaa

let EnumeratedAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) =
    let allItems = o.items |> List.map(fun z -> z.Name.Value)
    match o.AllCons with
    | [] -> allItems
    | _  -> allItems |> List.filter (isValidValueGeneric o.AllCons (=))

let EnumeratedAutomaticTestCaseValues2 (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) =
    let allItems = o.items
    match o.AllCons with
    | [] -> allItems
    | _  -> allItems |> List.filter (isValidValueGeneric o.AllCons (fun a b -> a = b.Name.Value))

let BooleanAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Boolean) =
    let allItems = [true; false]
    match o.AllCons with
    | [] -> allItems
    | _  -> allItems |> List.filter (isValidValueGeneric o.AllCons (=))


let ObjectIdentifierAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) =
    let sv = o.AllCons |> List.map(fun c -> foldGenericCon  c ) |> List.collect id
    match sv with
    | []    -> [[0I; 1I]; [0I .. r.args.objectIdentifierMaxLength - 1I]]
    | _     -> sv |> List.map (fun (resLis,_) -> resLis |> List.map(fun c -> DAstUtilFunctions.emitComponent c |> fst))


let TimeTypeAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.TimeType) =
    let sv = o.AllCons |> List.map(fun c -> foldGenericCon  c ) |> List.collect id
    match sv with
    | []    ->
        let tv = {Asn1TimeValue.hours = 0I; mins=0I; secs=0I; secsFraction = None}
        let tz = {Asn1TimeZoneValue.sign = 1I; hours = 2I; mins=0I}
        let dt = {Asn1DateValue.years = 2019I; months = 12I; days = 25I}
        match o.timeClass with
        |Asn1LocalTime                      (fr) -> [Asn1LocalTimeValue (tv)]
        |Asn1UtcTime                        (fr) -> [Asn1UtcTimeValue (tv)]
        |Asn1LocalTimeWithTimeZone          (fr) -> [Asn1LocalTimeWithTimeZoneValue (tv,tz)]
        |Asn1Date                                -> [Asn1DateValue dt]
        |Asn1Date_LocalTime                 (fr) -> [Asn1Date_LocalTimeValue (dt,tv)]
        |Asn1Date_UtcTime                   (fr) -> [Asn1Date_UtcTimeValue(dt,tv)]
        |Asn1Date_LocalTimeWithTimeZone     (fr) -> [Asn1Date_LocalTimeWithTimeZoneValue(dt,tv,tz)]

    | _     -> sv |> List.filter (isValidValueGeneric o.AllCons (=))


let StringAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType) =
    let maxItems = 32767I
    match o.minSize.uper > maxItems with
    | true  -> []   // the generated string will be very large
    | false ->
        match o.uperCharSet |> Seq.filter(fun c -> not (System.Char.IsControl c)) |> Seq.toList with
        | chr::_    ->
            let s1 = System.String(chr, int o.minSize.uper)
            match o.minSize.uper = o.maxSize.uper || o.maxSize.uper > maxItems with
            | true  -> [s1]
            | false ->
                let s2 = System.String(chr, int o.maxSize.uper)
                [s1;s2]
        | []        -> []

let OctetStringAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) =
    let valsFromSingleValueConstraints = o.AllCons |> List.collect (foldSizableConstraint ) |> Seq.toList |> List.map(fun (z,_) -> z |> List.map(fun a -> a.Value)) |> Seq.distinct |> Seq.toList
    let maxItems = 70000I
    match valsFromSingleValueConstraints with
    | []    ->
        match o.minSize.uper > maxItems with
        | true  -> []   // the generated string will be very large
        | false ->
            let s1 = [1 .. int o.minSize.uper] |> List.map (fun i -> 0uy)
            match o.minSize.uper = o.maxSize.uper  || o.maxSize.uper > maxItems with
            | true  -> [s1]
            | false ->
                let s2 = [1 .. int o.maxSize.uper] |> List.map (fun i -> 0uy)
                [s1;s2]
    | _     -> valsFromSingleValueConstraints

let BitStringAutomaticTestCaseValues (r:Asn1AcnAst.AstRoot)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) =
    let valsFromSingleValueConstraints = o.AllCons |> List.collect (foldSizableConstraint ) |> Seq.toList |> List.map(fun (z,_) -> z.Value) |> Seq.distinct |> Seq.toList
    let maxItems = 70000I
    match valsFromSingleValueConstraints with
    | []    ->
        match o.minSize.uper > maxItems with
        | true  -> []   // the generated string will be very large
        | false ->
            let s1 = System.String('0', int o.minSize.uper)
            match o.minSize.uper = o.maxSize.uper  || o.maxSize.uper > maxItems with
            | true  -> [s1]
            | false ->
                let s2 = System.String('0', int o.maxSize.uper)
                [s1;s2]
    | _     -> valsFromSingleValueConstraints

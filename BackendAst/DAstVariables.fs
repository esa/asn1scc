module DAstVariables

open System
open System.Numerics
open System.IO

open FsUtils
open CommonTypes
open DAst
open DAstUtilFunctions
open Language


/// Pads a byte list to the given length with zeros (for Rust fixed-size arrays).
let private padBytes (bytes: byte list) (maxLen: int) =
    bytes @ (List.init (maxLen - bytes.Length) (fun _ -> 0uy))

/// Pads a byte array to the given length with zeros (for Rust fixed-size arrays).
let private padBytesArray (bytes: byte array) (maxLen: int) =
    Array.append bytes (Array.init (maxLen - bytes.Length) (fun _ -> 0uy))


/// bIsFixedSize: the layout of the compound literal (with or without nCount / Length)
let printOctetStringValueAsCompoundLiteralWithLayout  (lm:LanguageMacros) curProgramUnitName  (o:Asn1AcnAst.OctetString) (bIsFixedSize:bool) (bytes : byte list) =
    let printOct = lm.vars.PrintBitOrOctetStringValueAsCompoundLiteral

    let td = (lm.lg.getSizeableTypeDefinition  o.typeDef).longTypedefName2 lm.lg.hasModules curProgramUnitName lm.lg.constructCrossModuleTypeDefPrefix
    let bytes = if lm.lg.padByteArraysToMaxSize then padBytes bytes (int o.maxSize.uper) else bytes
    printOct td bIsFixedSize bytes (BigInteger bytes.Length)

/// The layout of the type (Issue 204: a fixed-size subtype that shares a variable-size typedef gets no nCount here)
let printOctetStringValueAsCompoundLiteral  (lm:LanguageMacros) curProgramUnitName  (o:Asn1AcnAst.OctetString) (bytes : byte list) =
    printOctetStringValueAsCompoundLiteralWithLayout lm curProgramUnitName o (o.minSize.uper = o.maxSize.uper) bytes

let printTimeValue (lm:LanguageMacros) (td) (v:TimeValue) =
    match v with
    |Asn1LocalTimeValue                  tv        -> lm.vars.PrintTimeValue_Asn1LocalTime td tv
    |Asn1UtcTimeValue                    tv        -> lm.vars.PrintTimeValue_Asn1UtcTime td tv
    |Asn1LocalTimeWithTimeZoneValue      (tv,tz)   -> lm.vars.PrintTimeValue_Asn1LocalTimeWithTimeZone td tv tz
    |Asn1DateValue                       dt        -> lm.vars.PrintTimeValue_Asn1Date td dt
    |Asn1Date_LocalTimeValue             (dt,tv)   -> lm.vars.PrintTimeValue_Asn1Date_LocalTime td dt tv
    |Asn1Date_UtcTimeValue               (dt,tv)   -> lm.vars.PrintTimeValue_Asn1Date_UtcTime td dt tv
    |Asn1Date_LocalTimeWithTimeZoneValue (dt,tv,tz)-> lm.vars.PrintTimeValue_Asn1Date_LocalTimeWithTimeZone td dt tv tz


/// bIsFixedSize: the layout of the compound literal (with or without nCount / Length)
let printBitStringValueAsCompoundLiteralWithLayout  (lm:LanguageMacros) curProgramUnitName  (o:Asn1AcnAst.BitString) (bIsFixedSize:bool) (v : BitStringValue) =
    let printOct =  lm.vars.PrintBitOrOctetStringValueAsCompoundLiteral
    let td = (lm.lg.getSizeableTypeDefinition o.typeDef).longTypedefName2 lm.lg.hasModules curProgramUnitName lm.lg.constructCrossModuleTypeDefPrefix
    let bytes = lm.lg.bitStringValueToByteArray v |> Seq.toList
    let bytes = if lm.lg.padByteArraysToMaxSize then padBytes bytes (int ((o.maxSize.uper + 7I) / 8I)) else bytes
    // nCount of a BIT STRING is the number of bits of the value (Issue 36)
    printOct td bIsFixedSize bytes (BigInteger v.Length)

/// The layout of the type (Issue 204, see printOctetStringValueAsCompoundLiteral)
let printBitStringValueAsCompoundLiteral  (lm:LanguageMacros) curProgramUnitName  (o:Asn1AcnAst.BitString) (v : BitStringValue) =
    printBitStringValueAsCompoundLiteralWithLayout lm curProgramUnitName o (o.minSize.uper = o.maxSize.uper) v

let convertStringValue2TargetLangStringLiteral (lm:LanguageMacros) mxSizeUper (v:StringValue) =
    let (parts,_) = v
    let vStr = CommonTypes.StringValue2String parts
    let arrNulls = [0 .. ((int mxSizeUper) - vStr.Length)]|>Seq.map(fun x -> lm.vars.PrintStringValueNull())
    let pParts =
        parts |>
        List.collect(fun s ->
            match s with
            | CStringValue  sv ->
                if lm.lg.stringValueAsCharList then
                    sv |> Seq.map(fun ch -> lm.vars.PrintStringChar (lm.lg.escapeStringLiteral (string ch))) |> Seq.toList
                else
                    [lm.vars.PrintSingleStringValue (lm.lg.escapeStringLiteral sv)]
            | SpecialCharacter  CarriageReturn -> [lm.vars.PrintCR ()]
            | SpecialCharacter  LineFeed       -> [lm.vars.PrintLF ()]
            | SpecialCharacter  HorizontalTab  -> [lm.vars.PrintHT ()]
            | SpecialCharacter  NullCharacter  -> [lm.vars.PrintStringValueNull ()]
        )
    lm.vars.PrintStringValue pParts arrNulls

/// The layout of the typedef that t uses, i.e. of the type at the end of its chain of base types (as
/// Asn1AcnAstUtilFunctions.typedefIsFixedSize / typedefMaxSize): no length field?, size of the array. A constant has this
/// layout, not the one of the SIZE at the site; except where the subtype has a constructor of its own (as in
/// DAstInitialize.bitStringInitLayout).
let rec private typedefLayout (r:DAst.AstRoot) (lm:LanguageMacros) (t:Asn1Type) : bool * BigInteger =
    let layout (minSize:BigInteger) (maxSize:BigInteger) = (minSize = maxSize), maxSize
    let ofBase (own: bool * BigInteger) =
        match t.ActualType.inheritInfo with
        | Some inf  -> typedefLayout r lm ((r.getModuleByName inf.modName.AsLoc).TypeAssignments |> List.find (fun tas -> tas.Name.Value = inf.tasName)).Type
        | None      -> own
    match t.ActualType.Kind with
    | IA5String o   -> layout o.baseInfo.minSize.uper o.baseInfo.maxSize.uper |> ofBase
    | OctetString o -> layout o.baseInfo.minSize.uper o.baseInfo.maxSize.uper |> ofBase
    | SequenceOf o  -> layout o.baseInfo.minSize.uper o.baseInfo.maxSize.uper |> ofBase
    | BitString o   ->
        let own = layout o.baseInfo.minSize.uper o.baseInfo.maxSize.uper
        match lm.lg.bitStringSubtypeHasOwnConstructor with
        | true  -> own
        | false -> ofBase own
    | _             -> raise(BugErrorException "typedefLayout: not a sizeable type")

let rec printValue (r:DAst.AstRoot)  (lm:LanguageMacros) (curProgramUnitName:string)  (t:Asn1Type) (parentValue:Asn1ValueKind option) (gv:Asn1ValueKind) =
        match gv with
        | IntegerValue      v ->
            let intClass =
                match t.ActualType.Kind with
                | Integer int -> int.baseInfo.intClass
                | _ -> raise(BugErrorException "unexpected type")
            lm.lg.intValueToString v intClass
        | RealValue         v -> lm.vars.PrintRealValue (lm.lg.doubleValueToString v)
        | BooleanValue      v -> lm.vars.PrintBooleanValue v
        | StringValue       v ->
            match t.ActualType.Kind with
            | IA5String _   ->
                let strLiteral = convertStringValue2TargetLangStringLiteral lm (int (snd (typedefLayout r lm t))) v
                lm.lg.wrapIA5StringValue t.typeDefinitionOrReference (ToC t.id.ModName) strLiteral
            | _             -> raise(BugErrorException "unexpected type")

        | BitStringValue    v ->
            let bytes = bitStringValueToByteArray (StringLoc.ByValue v)
            match t.ActualType.Kind with
            | OctetString os    ->
                let td =  lm.lg.getSizeableTypeDefinition os.baseInfo.typeDef
                let bFixedSize, maxSize = typedefLayout r lm t
                let padded = if lm.lg.padByteArraysToMaxSize then padBytesArray bytes (int maxSize) else bytes
                lm.vars.PrintOctetStringValue td bFixedSize padded (BigInteger bytes.Length)
            | BitString   bs    ->
                let td =  lm.lg.getSizeableTypeDefinition bs.baseInfo.typeDef
                let bFixedSize, maxSize = typedefLayout r lm t
                let arBits = v.ToCharArray() |> Array.map(fun x -> x.ToString())
                let bytes = if lm.lg.padByteArraysToMaxSize then padBytesArray bytes (int ((maxSize + 7I) / 8I)) else bytes
                lm.vars.PrintBitStringValue td bFixedSize arBits (BigInteger arBits.Length) bytes (BigInteger bytes.Length)
            | _         -> raise(BugErrorException "unexpected type")
        | OctetStringValue  v ->
            match t.ActualType.Kind with
            | OctetString os    ->
                let td =  lm.lg.getSizeableTypeDefinition os.baseInfo.typeDef
                let bFixedSize, maxSize = typedefLayout r lm t
                let padded = if lm.lg.padByteArraysToMaxSize then padBytes v (int maxSize) else v
                lm.vars.PrintOctetStringValue td bFixedSize padded (BigInteger v.Length)
            | BitString   bs    ->
                let td =  lm.lg.getSizeableTypeDefinition bs.baseInfo.typeDef
                let bFixedSize, _ = typedefLayout r lm t
                let bitstring = byteArrayToBitStringValue v
                let arBits = bitstring.ToCharArray() |> Array.map(fun x -> x.ToString())
                let maxLen = if (arBits.Length > int bs.baseInfo.maxSize.uper) then ((int bs.baseInfo.maxSize.uper)-1) else (arBits.Length-1)
                let arBits = arBits.[0 .. maxLen]
                lm.vars.PrintBitStringValue td bFixedSize arBits (BigInteger arBits.Length) v (BigInteger v.Length)
            | _         -> raise(BugErrorException "unexpected type")
        | EnumValue         v ->
            match t.ActualType.Kind with
            | Enumerated enm    ->
                let itm = enm.baseInfo.items |> Seq.find(fun x -> x.Name.Value = v)
                let enumTd = lm.lg.getEnumTypeDefinition enm.baseInfo.typeDef
                let itmName = lm.lg.getNamedItemBackendName2 t.ActualType.moduleName curProgramUnitName itm
                let defaultValue = lm.vars.PrintEnumValue itmName
                lm.lg.formatEnumValueInit enumTd (ToC itm.Name.Value) defaultValue
            | _         -> raise(BugErrorException "unexpected type")
        | NullValue         v -> lm.vars.PrintNullValue ()
        | ObjOrRelObjIdValue v  ->
            match t.ActualType.Kind with
            | ObjectIdentifier oi   ->
                let aa = lm.lg.typeDef oi.baseInfo.typeDef
                let oidValues = v.Values |> List.map fst
                let oidValues = 
                    if lm.lg.padByteArraysToMaxSize then
                        let maxLen = int r.args.objectIdentifierMaxLength
                        oidValues @ (List.init (maxLen - oidValues.Length) (fun _ -> 0I))
                    else oidValues
                lm.vars.PrintObjectIdentifierValue aa oidValues (BigInteger v.Values.Length)
            | _         -> raise(BugErrorException "unexpected type")
        | TimeValue v       ->
            match t.ActualType.Kind with
            | TimeType tt   ->
                let td = lm.lg.typeDef tt.baseInfo.typeDef
                printTimeValue lm td v
            | _         -> raise(BugErrorException "unexpected type")
        | SeqOfValue        v ->
            match t.ActualType.Kind with
            | SequenceOf so ->
                let td =  lm.lg.getSizeableTypeDefinition so.baseInfo.typeDef
                let bFixedSize, maxSize = typedefLayout r lm t
                let rawChildVals = v |> List.map (fun chv -> printValue r lm curProgramUnitName so.childType (Some gv) chv.kind)
                let childVals =
                    rawChildVals |> List.map (fun v ->
                        lm.lg.maybeWrapValueInConstructor so.childType.typeDefinitionOrReference so.childType.ActualType.Kind (ToC so.childType.id.ModName) v)
                let sDefValue = so.childType.initFunction.initExpressionFnc ()
                let childVals =
                    if lm.lg.padByteArraysToMaxSize then
                        let maxLen = int maxSize
                        childVals @ (List.init (maxLen - childVals.Length) (fun _ -> sDefValue))
                    else childVals
                lm.vars.PrintSequenceOfValue td bFixedSize (BigInteger v.Length) childVals sDefValue
            | _         -> raise(BugErrorException "unexpected type")
        | SeqValue          v ->
            match t.ActualType.Kind with
            | Sequence s ->
                let td = lm.lg.getSequenceTypeDefinition s.baseInfo.typeDef
                let typeDefName = lm.lg.getQualifiedTypeName t.typeDefinitionOrReference (ToC t.id.ModName)
                let optChildren =
                    s.children |>
                    List.choose(fun ch -> match ch with Asn1Child a -> Some a | AcnChild _ -> None) |>
                    List.filter(fun ch -> ch.Optionality.IsSome) |>
                    List.map(fun x ->

                        match v |> Seq.tryFind(fun chv -> chv.name = x.Name.Value) with
                        | Some _    -> lm.vars.PrintSequenceValue_child_exists (lm.lg.getAsn1ChildBackendName x) "1"
                        | None      -> lm.vars.PrintSequenceValue_child_exists (lm.lg.getAsn1ChildBackendName x) "0")
                let arrChildren =
                    s.children |>
                    List.choose(fun ch -> match ch with Asn1Child a -> Some a | AcnChild _ -> None) |>
                    List.choose(fun x ->
                        match v |> Seq.tryFind(fun chv -> chv.name = x.Name.Value) with
                        | Some v    ->
                            let childType = x.Type
                            let rawVal = printValue r lm curProgramUnitName childType (Some gv) v.Value.kind
                            let childVal =
                                lm.lg.maybeWrapValueInConstructor childType.typeDefinitionOrReference childType.ActualType.Kind (ToC childType.id.ModName) rawVal
                            Some (lm.vars.PrintSequenceValueChild (lm.lg.getAsn1ChildBackendName x) childVal)
                        | None      ->
                            let chV =
                                match x.Optionality with
                                | Some(Asn1AcnAst.Optional opt)    ->
                                    match opt.defaultValue with
                                    | Some v    ->
                                        let chV = (mapValue v).kind
                                        Some (printValue r lm curProgramUnitName x.Type None chV)
                                    | None      ->
                                        match lm.lg.nullValueForAbsentOptional with
                                        | Some nullVal -> Some nullVal
                                        | None -> if lm.lg.supportsInitExpressions then (Some (x.Type.initFunction.initExpressionFnc ())) else None
                                | _             -> if lm.lg.supportsInitExpressions then (Some (x.Type.initFunction.initExpressionFnc ())) else None
                            match chV with
                            | None -> None
                            | Some chV -> Some (lm.vars.PrintSequenceValueChild (lm.lg.getAsn1ChildBackendName x) chV ))
                lm.vars.PrintSequenceValue td typeDefName arrChildren optChildren
            | _         -> raise(BugErrorException "unexpected type")
        | ChValue           v ->
            match t.ActualType.Kind with
            | Choice s ->
                let typeDefName = lm.lg.getQualifiedTypeName t.typeDefinitionOrReference (ToC t.id.ModName)
                s.children |>
                List.filter(fun x -> x.Name.Value = v.name)  |>
                List.map(fun x ->
                    let chValue = printValue r  lm curProgramUnitName x.chType (Some gv) v.Value.kind
                    let sChildNamePresentBase = lm.lg.presentWhenName  (Some t.typeDefinitionOrReference) x
                    let sChildNamePresent = lm.lg.prefixWithModule (ToC t.id.ModName) sChildNamePresentBase
                    let chValueWrapped =
                        lm.lg.maybeWrapValueInConstructor x.chType.typeDefinitionOrReference x.chType.ActualType.Kind (ToC x.chType.id.ModName) chValue
                    lm.vars.PrintChoiceValue typeDefName (lm.lg.getAsn1ChChildBackendName x) chValueWrapped sChildNamePresent true ) |>
                List.head
            | _         -> raise(BugErrorException "unexpected type")
        | RefValue ((md,vs),v)         ->
            match t.ActualType.Kind with
            | Integer _
            | Real  _   ->
                printValue r  lm  curProgramUnitName t parentValue v.kind
            | _         ->
                match lm.lg.hasModules with
                | false ->
                    printValue r  lm  curProgramUnitName t parentValue v.kind
                | true ->
                    let vas = r.getValueAssignmentByName md vs
                    match vas.Type.Kind, t.Kind, (ToC md) = curProgramUnitName with
                    // a constant of another (compatible) type: its value, the two typedefs may differ
                    | ReferenceType a, ReferenceType b, _ when a.AsTypeAssignmentInfo <> b.AsTypeAssignmentInfo -> printValue r lm curProgramUnitName t parentValue v.kind
                    | _, _, true    -> lm.lg.getValueAssignmentName vas
                    | _, _, false   -> lm.lg.constructCrossModuleTypeDefPrefix (ToC md) + (lm.lg.getValueAssignmentName vas)

let createIntegerFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Integer)  =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | IntegerValue i    -> lm.vars.PrintIntValue i
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue

let createRealFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Real)  =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | RealValue i    -> lm.vars.PrintRealValue (lm.lg.doubleValueToString i)
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue

let createBooleanFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Boolean)  =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | BooleanValue i    -> lm.vars.PrintBooleanValue i
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue



let createEnumeratedFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (defOrRef:TypeDefinitionOrReference)  =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | EnumValue i    ->
            let itm = o.items |> Seq.find(fun x -> x.Name.Value = i)
            lm.vars.PrintEnumValue (lm.lg.getNamedItemBackendName (Some defOrRef) (o.itemsUnitIn (ToC t.id.ModName)) itm)
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createNullTypeFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.NullType)  =
    let stgMacro = lm.vars.PrintNullValue
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | NullValue _    -> stgMacro ()
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createStringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.StringType)  =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | StringValue v    ->
            convertStringValue2TargetLangStringLiteral lm (int o.maxSize.uper) v
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")

    printValue

let createOctetStringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.OctetString) (defOrRef:TypeDefinitionOrReference) =
    let PrintOctetStringValue = lm.vars.PrintOctetStringValue
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | OctetStringValue  v ->
            let td = lm.lg.getSizeableTypeDefinition o.typeDef
            let v = if lm.lg.padByteArraysToMaxSize then padBytes v (int o.maxSize.uper) else v
            PrintOctetStringValue td (o.minSize.uper = o.maxSize.uper) v (BigInteger v.Length)
        | BitStringValue    v ->
            let bytes = bitStringValueToByteArray (StringLoc.ByValue v) |> Seq.toList
            let td = lm.lg.getSizeableTypeDefinition o.typeDef
            let bytes = if lm.lg.padByteArraysToMaxSize then padBytes bytes (int ((o.maxSize.uper + 7I) / 8I)) else bytes
            PrintOctetStringValue td (o.minSize.uper = o.maxSize.uper) bytes (BigInteger bytes.Length)
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createObjectIdentifierFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ObjectIdentifier) (defOrRef:TypeDefinitionOrReference) =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        let td = lm.lg.typeDef o.typeDef
        match v with
        | ObjOrRelObjIdValue  v ->
            let oidValues = v.Values |> List.map fst
            let oidValues =
                if lm.lg.padByteArraysToMaxSize then
                    let maxLen = int r.args.objectIdentifierMaxLength
                    oidValues @ (List.init (maxLen - oidValues.Length) (fun _ -> 0I))
                else oidValues
            lm.vars.PrintObjectIdentifierValue  td oidValues (BigInteger v.Values.Length)
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createTimeTypeFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros)  (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.TimeType) (defOrRef:TypeDefinitionOrReference) =
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        let td = lm.lg.typeDef o.typeDef
        match v with
        | TimeValue  v            -> printTimeValue lm td v
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createBitStringFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.BitString) (defOrRef:TypeDefinitionOrReference) =
    let PrintBitStringValue = lm.vars.PrintBitStringValue
    let PrintOctetStringValue = lm.vars.PrintOctetStringValue
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (v:Asn1ValueKind) =
        match v with
        | BitStringValue    v ->
            let bytes = bitStringValueToByteArray (StringLoc.ByValue v)
            let td = lm.lg.getSizeableTypeDefinition o.typeDef
            let arBits = v.ToCharArray() |> Array.map(fun x -> x.ToString())
            let bytes = if lm.lg.padByteArraysToMaxSize then padBytesArray bytes (int ((o.maxSize.uper + 7I) / 8I)) else bytes
            PrintBitStringValue td (o.minSize.uper = o.maxSize.uper) arBits (BigInteger arBits.Length) bytes (BigInteger bytes.Length)
        | OctetStringValue  v ->
            let td = lm.lg.getSizeableTypeDefinition o.typeDef
            let v = if lm.lg.padByteArraysToMaxSize then padBytes v (int o.maxSize.uper) else v
            PrintOctetStringValue td (o.minSize.uper = o.maxSize.uper) v (BigInteger v.Length)
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createSequenceOfFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.SequenceOf) (defOrRef:TypeDefinitionOrReference) (childType:Asn1Type) =
    let stgMacro = lm.vars.PrintBooleanValue
    let PrintSequenceOfValue = lm.vars.PrintSequenceOfValue
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (gv:Asn1ValueKind) =
        match gv with
        | SeqOfValue chVals    ->
            let childVals = chVals |> List.map (fun chv -> childType.printValue curProgramUnitName (Some gv) chv.kind)
            let sDefValue =  childType.initFunction.initExpressionFnc ()
            let td = lm.lg.getSizeableTypeDefinition o.typeDef
            let childVals =
                if lm.lg.padByteArraysToMaxSize then
                    let maxLen = int o.maxSize.uper
                    childVals @ (List.init (maxLen - childVals.Length) (fun _ -> sDefValue))
                else childVals
            PrintSequenceOfValue td (o.minSize.uper = o.maxSize.uper) (BigInteger chVals.Length) childVals sDefValue

        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createSequenceFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Sequence) (defOrRef:TypeDefinitionOrReference) (children:SeqChildInfo list) =
    let PrintSequenceValue_child_exists = lm.vars.PrintSequenceValue_child_exists
    let PrintSequenceValueChild = lm.vars.PrintSequenceValueChild
    let PrintSequenceValue = lm.vars.PrintSequenceValue

    let optChildren =
        children |>
        List.choose(fun ch -> match ch with Asn1Child a -> Some a | AcnChild _ -> None) |>
        List.filter(fun ch -> ch.Optionality.IsSome)

    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (gv:Asn1ValueKind) =
        match gv with
        | SeqValue  v ->
                let td = lm.lg.getSequenceTypeDefinition o.typeDef
                let typeDefName = lm.lg.getLongTypedefName defOrRef
                let optChildren =
                    optChildren |>
                    List.map(fun x ->
                        match v |> Seq.tryFind(fun chv -> chv.name = x.Name.Value) with
                        | Some _    -> PrintSequenceValue_child_exists (lm.lg.getAsn1ChildBackendName x) "1"
                        | None      -> PrintSequenceValue_child_exists (lm.lg.getAsn1ChildBackendName x) "0")
                let arrChildren =
                    children |>
                    List.choose(fun ch -> match ch with Asn1Child a -> Some a | AcnChild _ -> None) |>
                    List.choose(fun x ->
                        match v |> Seq.tryFind(fun chv -> chv.name = x.Name.Value) with
                        | Some v    ->
                            let childValue = x.Type.printValue curProgramUnitName (Some gv) v.Value.kind
                            let childValue =
                                match x.Optionality with
                                | Some _ -> lm.lg.wrapOptionalValueInSome childValue
                                | None -> childValue
                            Some (lm.vars.PrintSequenceValueChild (lm.lg.getAsn1ChildBackendName x) childValue)
                        | None      ->
                            let childValue =
                                match x.Optionality with
                                | Some(Asn1AcnAst.Optional opt)    ->
                                    match opt.defaultValue with
                                    | Some zz    ->
                                        let v = (mapValue zz).kind
                                        let childVal = x.Type.printValue curProgramUnitName (Some gv) v
                                        Some (lm.lg.wrapOptionalValueInSome childVal)
                                    | None      -> 
                                        if lm.lg.absentOptionalExpression <> "" then
                                            Some(lm.lg.absentOptionalExpression)
                                        else
                                            match lm.lg.supportsInitExpressions with false -> None | true -> Some (x.Type.initFunction.initExpressionFnc ())
                                | _             -> 
                                    match x.Optionality with
                                    | Some _ ->
                                        if lm.lg.absentOptionalExpression <> "" then
                                            Some(lm.lg.absentOptionalExpression)
                                        else
                                            match lm.lg.supportsInitExpressions with false -> None | true -> Some (x.Type.initFunction.initExpressionFnc ())
                                    | None ->
                                        match lm.lg.supportsInitExpressions with false -> None | true -> Some (x.Type.initFunction.initExpressionFnc ())
                            match childValue with
                            | None  -> None
                            | Some childValue -> Some (PrintSequenceValueChild (lm.lg.getAsn1ChildBackendName x) childValue) )
                PrintSequenceValue td typeDefName arrChildren optChildren
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue


let createChoiceFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Choice) (defOrRef:TypeDefinitionOrReference) (children:ChChildInfo list) =
    let PrintChoiceValue = lm.vars.PrintChoiceValue
    let printValue (curProgramUnitName:string) (parentValue:Asn1ValueKind option) (gv:Asn1ValueKind) =
        match gv with
        | ChValue chVal    ->
            let typeDefName  = lm.lg.getLongTypedefName defOrRef
            children |>
            List.filter(fun x -> x.Name.Value = chVal.name)  |>
            List.map(fun x ->

                let childValue = (x.chType.printValue curProgramUnitName (Some gv) chVal.Value.kind)
                let sChildNamePresentBase = lm.lg.presentWhenName (Some defOrRef) x
                let sChildNamePresent = lm.lg.prefixWithModule (ToC t.id.ModName) sChildNamePresentBase
                let childValueWrapped =
                    lm.lg.maybeWrapValueInConstructor x.chType.typeDefinitionOrReference x.chType.ActualType.Kind (ToC x.chType.id.ModName) childValue
                lm.vars.PrintChoiceValue typeDefName (lm.lg.getAsn1ChChildBackendName x) childValueWrapped sChildNamePresent true
                ) |>
            List.head
        | RefValue ((md,vs),ov)   -> vs
        | _                 -> raise(BugErrorException "unexpected value")
    printValue

let createReferenceTypeFunction (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.ReferenceType) (defOrRef:TypeDefinitionOrReference) (baseType:Asn1Type)   =
    baseType.printValue


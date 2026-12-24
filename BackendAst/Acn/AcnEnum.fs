module AcnEnum

open System.Numerics

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst
open Asn1AcnAstUtilFunctions
open DAst
open DAstUtilFunctions
open Language

open AcnHelpers


let enumComment stgFileName (o:Asn1AcnAst.Enumerated) =
    let EmitItem (n:Asn1AcnAst.NamedItem) =
        let comment =  n.Comments |> Seq.StrJoin "\n"
        match comment.Trim() with
        | ""        ->    icd_uper.EmitEnumItem stgFileName n.Name.Value n.definitionValue
        | _         ->    icd_uper.EmitEnumItemWithComment stgFileName n.Name.Value n.definitionValue comment
    let itemsHtml =
        o.items |>
            List.filter(fun z ->
                let v = z.Name.Value
                Asn1Fold.isValidValueGeneric o.AllCons (=) v ) |>
            List.map EmitItem
    icd_uper.EmitEnumInternalContents stgFileName itemsHtml

/// The ACN codec of the integer that carries an ENUMERATED value (the item's
/// acnEncodeValue), applied to the CodegenScope it is called with.
/// fullIndex (coverage step 14c2a, decode only): the item values fill the field, the value is read with a _FullRange twin.
let private enumIntFuncBody (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (typeId : ReferenceToType) (o:Asn1AcnAst.Enumerated) (fullIndex: DecodeOutcome.AcnEnumFullIndex option) sAsn1Constraints (acnAlignment: AcnGenericTypes.AcnAlignment option) acnMinSizeInBits acnMaxSizeInBits unitsOfMeasure (typeDefinitionName:string) =
    let IntFullyConstraintPos               = lm.uper.IntFullyConstraintPos
    let min = o.items |> List.map(fun x -> x.acnEncodeValue) |> Seq.min
    let max = o.items |> List.map(fun x -> x.acnEncodeValue) |> Seq.max
    let intTypeClass = getIntEncodingClassByUperRange r.args (Concrete (min,max))
    let uperInt (errCode:ErrorCode) (nestingScope: NestingScope) (p:CodegenScope) (fromACN: bool) =
        let pp, resultExpr = adaptArgument lm codec p
        let castPp  = DAstUPer.castPp r lm codec pp intTypeClass
        let sSsuffix = lm.lg.getIntDecFuncSuffix intTypeClass
        let word_size_in_bits = (int r.args.integerSizeInBytes)*8
        let nbits = GetNumberOfBitsForNonNegativeInteger (max-min)
        let rangeAssert =
            match typeId.topLevelTas with
            | Some tasInfo ->
                lm.lg.generateIntFullyConstraintRangeAssert (ToC (r.args.TypePrefix + tasInfo.tasName)) p codec
            | None -> None
        let intType = Some (lm.typeDef.Declare_Integer())
        let funcBody =
            match codec, fullIndex with
            | Decode, Some (DecodeOutcome.EnumUperIndex nFullBits) -> lm.uper.IntFullyConstraintPos_fullRange pp min nFullBits sSsuffix
            | Decode, Some (DecodeOutcome.EnumAcnInt _)
            | Decode, None
            | Encode, _ ->
                // q/issues.md Issue 481 (cycle fe1): with encode-values an item number can be negative; the local that holds it is
                // then signed, and so must the RTL call be (the same bits: number - min; before, C needed -Wno-pointer-sign, Ada
                // did not compile)
                match intTypeClass.IsPositive with
                | true  -> IntFullyConstraintPos (castPp word_size_in_bits) min max nbits sSsuffix errCode.errCodeName rangeAssert intType codec
                | false -> lm.uper.IntFullyConstraint (castPp word_size_in_bits) min max nbits sSsuffix errCode.errCodeName intType codec
        Some({UPERFuncBodyResult.funcBody = funcBody; errCodes = [errCode]; localVariables= []; bValIsUnReferenced=false; bBsIsUnReferenced=false; resultExpr=resultExpr; auxiliaries=[]; encOutcome = encodeOutcomeOf codec (lm.lg.encodeTemplateOutcome EncRtlWritesOnly)})
    let fullRangeUse =
        match fullIndex with
        | Some (DecodeOutcome.EnumAcnInt _)     -> DecodeOutcome.UseFullRange   // decides again from the same range and class
        | Some (DecodeOutcome.EnumUperIndex _)
        | None                                  -> DecodeOutcome.KeepCheckedCall
    AcnPrimitives.createAcnIntegerFunctionInternal r lm codec (Concrete (min,max)) intTypeClass o.acnEncodingClass fullRangeUse uperInt sAsn1Constraints acnAlignment acnMinSizeInBits acnMaxSizeInBits unitsOfMeasure typeDefinitionName (None, None) ""

/// The values that a fixed-size ACN integer encoding can carry; None for the
/// uPER-like encoding (range-checked by the decoder) and the variable-size ones.
let private encodableRange (enc:IntEncodingClass) : (BigInteger*BigInteger) option =
    let unsigned (bits:int) = Some (0I, BigInteger.Pow(2I, bits) - 1I)
    let signed (bits:int) = Some (-BigInteger.Pow(2I, bits - 1), BigInteger.Pow(2I, bits - 1) - 1I)
    let digits (n:int) = BigInteger.Pow(10I, n) - 1I
    match enc with
    | PositiveInteger_ConstSize_8 -> unsigned 8
    | PositiveInteger_ConstSize_big_endian_16 | PositiveInteger_ConstSize_little_endian_16 -> unsigned 16
    | PositiveInteger_ConstSize_big_endian_32 | PositiveInteger_ConstSize_little_endian_32 -> unsigned 32
    | PositiveInteger_ConstSize_big_endian_64 | PositiveInteger_ConstSize_little_endian_64 -> unsigned 64
    | PositiveInteger_ConstSize bits -> unsigned (int bits)
    | TwosComplement_ConstSize_8 -> signed 8
    | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_little_endian_16 -> signed 16
    | TwosComplement_ConstSize_big_endian_32 | TwosComplement_ConstSize_little_endian_32 -> signed 32
    | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize_little_endian_64 -> signed 64
    | TwosComplement_ConstSize bits -> signed (int bits)
    | ASCII_ConstSize bits -> let d = digits (int bits / 8 - 1) in Some (-d, d)        // sign + digits
    | ASCII_UINT_ConstSize bits -> Some (0I, digits (int bits / 8))
    | BCD_ConstSize bits -> Some (0I, digits (int bits / 4))
    | Integer_uPER
    | ASCII_VarSize_NullTerminated _
    | ASCII_UINT_VarSize_NullTerminated _
    | BCD_VarSize_NullTerminated _ -> None


/// The exemption that proves the `default:` / `when others` arm of the ACN ENUMERATED
/// decoder unreachable, or None when an invalid stream can reach it (the complement of
/// createInvalidCodeStream). The item values must fill min..max, and the integer decoder
/// must return only values of min..max: the uPER-like encoding (range-checked RTL decode,
/// ASN1SCC-COV-001); a fixed-size encoding when the language's decoders check min..max
/// (Ada, ASN1SCC-COV-001); in C an unsigned fixed-size encoding whose width holds exactly
/// min..max (ASN1SCC-COV-003).
let decodeDefaultArmExemption (lm:LanguageMacros) (o:Asn1AcnAst.Enumerated) : string option =
    let values = o.items |> List.map(fun x -> x.acnEncodeValue) |> Set.ofList
    let min, max = Set.minElement values, Set.maxElement values
    let dense = BigInteger values.Count = max - min + 1I
    let id =
        match dense with
        | false -> None
        | true ->
            match o.acnEncodingClass with
            | Integer_uPER -> Some "ASN1SCC-COV-001"
            | PositiveInteger_ConstSize_8
            | PositiveInteger_ConstSize_big_endian_16 | PositiveInteger_ConstSize_little_endian_16
            | PositiveInteger_ConstSize_big_endian_32 | PositiveInteger_ConstSize_little_endian_32
            | PositiveInteger_ConstSize_big_endian_64 | PositiveInteger_ConstSize_little_endian_64
            | PositiveInteger_ConstSize _ ->
                match lm.lg.atcInvalidStreamCodeOutsideItemRange with
                | false -> Some "ASN1SCC-COV-001"
                | true when encodableRange o.acnEncodingClass = Some (min, max) -> Some "ASN1SCC-COV-003"
                | true -> None
            | TwosComplement_ConstSize_8
            | TwosComplement_ConstSize_big_endian_16 | TwosComplement_ConstSize_little_endian_16
            | TwosComplement_ConstSize_big_endian_32 | TwosComplement_ConstSize_little_endian_32
            | TwosComplement_ConstSize_big_endian_64 | TwosComplement_ConstSize_little_endian_64
            | TwosComplement_ConstSize _
            | ASCII_ConstSize _ | ASCII_UINT_ConstSize _ | BCD_ConstSize _ ->
                match lm.lg.atcInvalidStreamCodeOutsideItemRange with
                | false -> Some "ASN1SCC-COV-001"
                | true -> None
            | ASCII_VarSize_NullTerminated _ | ASCII_UINT_VarSize_NullTerminated _ | BCD_VarSize_NullTerminated _ -> None
    id |> Option.map covExemptJustification

/// An ACN stream that holds only a code of the ENUMERATED type that no item
/// uses, encoded like the type's own encoder encodes an item value, for the
/// automatic test of the ACN decoder's default arm. The code is the smallest one
/// between the smallest and the largest item value. When the items leave no gap,
/// and the language's ACN integer decoders do not check min..max
/// (atcInvalidStreamCodeOutsideItemRange, C), a fixed-size encoding still carries
/// max + 1 or min - 1 (not negative). None otherwise. Since cycle en2 also for the
/// efficient (switch-free, -eee) encoding, which rejects the same codes.
let createInvalidCodeStream (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) : AcnInvalidCodeStream option =
    let values = o.items |> List.map(fun x -> x.acnEncodeValue) |> Set.ofList
    let min, max = Set.minElement values, Set.maxElement values
    let gapCode =
        Seq.unfold (fun v -> if v > max then None else Some (v, v + 1I)) min |>
        Seq.tryFind (fun v -> not (values.Contains v))
    let outsideCode () =
        match lm.lg.atcInvalidStreamCodeOutsideItemRange, encodableRange o.acnEncodingClass with
        | true, Some (encMin, encMax) ->
            [max + 1I; min - 1I] |> List.tryFind (fun v -> v >= encMin && v <= encMax && v >= 0I)
        | true, None
        | false, _ -> None
    // cycle en2: also for the switch-free code of -eee, which rejects the same codes (acnEnumNumbering)
    (match gapCode with Some _ -> gapCode | None -> outsideCode ()) |>
        Option.bind (fun code ->
            let intTypeClass = getIntEncodingClassByUperRange r.args (Concrete (min,max))
            let codeVarName = "tc_invalidCode"
            let p = {CodegenScope.modName = t.id.ModName; accessPath = AccessPath.valueEmptyPath codeVarName}
            // The encoder of an in-range code does not fail; its error code is never set.
            let errCode = {ErrorCode.errCodeValue = 0; errCodeName = "0"; comment = None; fieldPath = ""}
            let intFuncBody = enumIntFuncBody r lm Codec.Encode t.id o None None t.acnAlignment t.acnMinSizeInBits t.acnMaxSizeInBits None ""
            intFuncBody errCode [] (NestingScope.init t.acnMaxSizeInBits t.uperMaxSizeInBits []) p |>
            Option.map (fun res ->
                {AcnInvalidCodeStream.code = code; codeVarName = codeVarName
                 codeVarType = (DAstTypeDefinition.getIntegerTypeByClass lm intTypeClass)()
                 encodeStatement = res.funcBody; localVariables = res.localVariables}))

/// Cycle en2: the function-local tables of the switch-free ACN codec of an ENUMERATED whose ACN numbers are neither its
/// enumeration indexes nor its values (acnEnumNumbering = EnumNumberFromTable), None otherwise. Encode: the number of each
/// item in the order of the values array (sorted by value), indexed by the position binarySearch finds (the table's type
/// = the codec's integer, its literals = the switch's). Decode: the numbers sorted (asn1SccSint, the argument type of
/// binarySearch; a number above its maximum, possible with an unsigned 64-bit encoding, is stored as its two's
/// complement and the read value is converted to asn1SccSint the same way) and the item of each, in the same order.
/// Item numbers `[n]` are never negative, but an item a list does not name keeps its ASN.1 value, which can be
/// negative (encoding twos-complement): the tables then hold negative literals (acn-wire/045 Sgn). The conversion stays
/// injective: an encoding that holds a negative number is signed and never holds one above the signed maximum.
/// The names come from the type id of the ENUMERATED node (Fable review F3): the access path joins its steps with `_`
/// after mapping `-` to `_` (`a.b-c` and `a-b.c` both give `pVal_a_b_c`), which is harmless for the scratch integer of
/// one type but a redefinition for two tables of different contents in one function. ASN.1 / ACN identifiers have no
/// `_` and no `--` (Antlr/asn1.g LID / UID) and start with a letter, so joining the nodes with `__` after mapping `-` to
/// `_` (a SEQUENCE OF element as `0`) is injective; one node has one item list, so equal names mean equal tables.
/// Returns (numbers table name, items table name or null, number of entries, local variables).
let private acnEnumNumberTables (r:Asn1AcnAst.AstRoot) (lm:LanguageMacros) (codec:CommonTypes.Codec) (typeId:ReferenceToType) (o:Asn1AcnAst.Enumerated) (intTypeClass:Asn1AcnAst.IntegerClass) (rtlIntType:string) =
    match acnEnumNumbering o with
    | EnumNumberIsIndex | EnumNumberIsValue -> None
    | EnumNumberFromTable ->
        // belt: the front end rejects two items with the same number (AcnCreateFromAntlr.mergeEnumerated); a table
        // with a duplicate would compile and map two items to one number
        match o.items |> List.countBy (fun i -> i.acnEncodeValue) |> List.tryFind (fun (_, k) -> k > 1) with
        | Some (number, _) -> raise (BugErrorException (sprintf "AcnEnum: two items of %s have the ACN number %A (the front end must have rejected it)" typeId.AsString number))
        | None             -> ()
        let sId =
            let (ReferenceToType nodes) = typeId
            nodes |> List.map (fun n -> match n with SQF -> "0" | _ -> n.AsString.Replace ("-", "_")) |> String.concat "__"
        let n = o.items.Length
        let table name varType (elems:string list) =
            GenericLocalVariable {GenericLocalVariable.name = name; varType = "const " + varType; arrSize = Some (string n); isStatic = true; initExp = Some ("{" + (elems |> String.concat ", ") + "}")}
        match codec with
        | Encode ->
            let name = "enumNumbers_" + sId
            let elems = o.items |> List.sortBy (fun i -> i.definitionValue) |> List.map (fun i -> lm.lg.intValueToString i.acnEncodeValue intTypeClass)
            Some (name, null, n, [table name rtlIntType elems])
        | Decode ->
            let bits = 8 * int r.args.integerSizeInBytes
            let sintMax = BigInteger.Pow(2I, bits - 1) - 1I
            let asSint (v:BigInteger) = if v > sintMax then v - BigInteger.Pow(2I, bits) else v
            let sorted = o.items |> List.sortBy (fun i -> asSint i.acnEncodeValue)
            let sintClass = Asn1AcnAst.ASN1SCC_Int (-sintMax - 1I, sintMax)
            let numbers = "enumSortedNumbers_" + sId
            let items = "enumItemsByNumber_" + sId
            let sint = lm.typeDef.Declare_Integer ()
            Some (numbers, items, n,
                  [table numbers sint (sorted |> List.map (fun i -> lm.lg.intValueToString (asSint i.acnEncodeValue) sintClass))
                   table items sint (sorted |> List.map (fun i -> lm.lg.getNamedItemBackendName None None i))])

/// fullRangeUse: UseFullRange for an ASN.1 ENUMERATED (coverage step 14c2a, DecodeOutcome.acnEnumFullIndex) and, since
/// 14c2b, for an ACN inserted field (DecodeOutcome.acnInsertedFieldPart decides the same).
/// itemExemption: the exemption of an item's encoder arm (cycle g101-a, ASN1SCC-COV-012, DastValidate2.excludedItemArmExemption);
/// given by the caller, never decided here: this function also encodes ACN-inserted fields, which no validator checks.
let createEnumCommon (r:Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (lm:LanguageMacros) (codec:CommonTypes.Codec) (typeId : ReferenceToType) (o:Asn1AcnAst.Enumerated) (fullRangeUse: DecodeOutcome.FullRangeUse) (defOrRef:TypeDefinitionOrReference ) (typeDefinitionName:string) (icdStgFileName:string) sAsn1Constraints (acnAlignment: AcnGenericTypes.AcnAlignment option) acnMinSizeInBits acnMaxSizeInBits unitsOfMeasure (itemExemption: Asn1AcnAst.NamedItem -> string option) =
    let EnumeratedEncValues                 = lm.acn.EnumeratedEncValues
    let Enumerated_item                     = lm.acn.Enumerated_item
    let Enumerated_no_switch                = lm.acn.EnumeratedEncValues_no_switch

    let min = o.items |> List.map(fun x -> x.acnEncodeValue) |> Seq.min
    let max = o.items |> List.map(fun x -> x.acnEncodeValue) |> Seq.max
    let sFirstItemName = lm.lg.getNamedItemBackendName (Some defOrRef) (o.itemsUnitIn (ToC typeId.ModName)) o.items.Head
    let uperRange = (Concrete (min,max))
    let intTypeClass = getIntEncodingClassByUperRange r.args uperRange
    let rtlIntType = (DAstTypeDefinition.getIntegerTypeByClass lm intTypeClass)()
    let nLastItemIndex      = BigInteger(Seq.length o.items) - 1I
    let fullIndex =
        match codec, fullRangeUse with
        | Decode, DecodeOutcome.UseFullRange    -> DecodeOutcome.acnEnumFullIndex r lm o
        | Decode, DecodeOutcome.KeepCheckedCall
        | Encode, _                             -> None

    let funcBody (errCode:ErrorCode) (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list) (nestingScope: NestingScope) (p:CodegenScope) =
        let td = (lm.lg.getEnumTypeDefinition o.typeDef).longTypedefName2 (lm.lg.hasModules) (ToC p.modName) lm.lg.constructCrossModuleTypeDefPrefix
        let localVar, intVal =
            let varName = lm.lg.getEnumIntLocalVarName (ToC (p.accessPath.asIdentifier lm.lg))
            let lv =
                match lm.lg.decodingKind with
                | Copy -> []
                | InPlace -> [GenericLocalVariable {GenericLocalVariable.name = varName; varType= rtlIntType; arrSize= None; isStatic = false; initExp=None}]
            lv, varName
        let pVal = {CodegenScope.modName = typeId.ModName; accessPath = AccessPath.valueEmptyPath intVal}
        let intFuncBody = enumIntFuncBody r lm codec typeId o fullIndex sAsn1Constraints acnAlignment acnMinSizeInBits acnMaxSizeInBits unitsOfMeasure typeDefinitionName
        let funcBodyContent =
            match intFuncBody errCode acnArgs nestingScope pVal with
            | None -> None
            | Some intAcnFuncBdResult ->
                let resultExpr, errCodes, auxiliaries =
                    intAcnFuncBdResult.resultExpr, intAcnFuncBdResult.errCodes, intAcnFuncBdResult.auxiliaries
                let mainContent, localVariables =
                    // coverage step 14c3: one item, uPER-like: nothing to read (DecodeOutcome.acnEnumOneItem)
                    match codec, DecodeOutcome.acnEnumOneItem r lm o with
                    | Decode, true  -> lm.uper.one_value_assign (lm.lg.getValue p.accessPath) sFirstItemName, []
                    | Decode, false
                    | Encode, _     ->
                        match acnEnumEfficient r.args o with
                        | false ->
                            let arrItems =
                                o.items |>
                                List.map(fun it ->
                                    let enumClassName = lm.lg.extractEnumClassName "" it.scala_name it.Name.Value
                                    Enumerated_item (lm.lg.getValue p.accessPath) (lm.lg.getNamedItemBackendName (Some defOrRef) (o.itemsUnitIn (ToC typeId.ModName)) it) enumClassName it.acnEncodeValue (lm.lg.intValueToString it.acnEncodeValue intTypeClass) intVal (itemExemption it) codec)
                            // coverage step 12e: the encoder of a determinant local that its update set to an item
                            let soCovExempt =
                                match codec with
                                | Decode -> decodeDefaultArmExemption lm o
                                | Encode -> nestingScope.selectorExemption (lm.lg.getValue p.accessPath) "ASN1SCC-COV-005" |> Option.map covExemptJustification
                            let mainContent =
                                match fullIndex with
                                | Some _    -> lm.acn.EnumeratedEncValues_fullIndex (lm.lg.getValue p.accessPath) td arrItems intAcnFuncBdResult.funcBody sFirstItemName intVal soCovExempt
                                | None      -> EnumeratedEncValues (lm.lg.getValue p.accessPath) td arrItems intAcnFuncBdResult.funcBody errCode.errCodeName sFirstItemName intVal soCovExempt codec
                            mainContent, localVar@intAcnFuncBdResult.localVariables
                        | true ->
                            let sEnumIndex = "nEnumIndex"
                            let enumIndexVar = (Asn1SIntLocalVariable (sEnumIndex, None))
                            // cycle en2: other numbers than the indexes / values (item numbers with encode-values):
                            // function-local tables, so that -eee writes and reads what the switch does
                            let tables = acnEnumNumberTables r lm codec typeId o intTypeClass rtlIntType
                            let sNumbers, sItemsByNumber, nTableCount, tableVars =
                                match tables with
                                | None                              -> null, null, 0I, []
                                | Some (numbers, items, n, vars)    -> numbers, items, BigInteger n, vars
                            Enumerated_no_switch (lm.lg.getValue p.accessPath) td intAcnFuncBdResult.funcBody errCode.errCodeName sFirstItemName  intVal   sEnumIndex nLastItemIndex o.encodeValues sNumbers sItemsByNumber nTableCount codec, enumIndexVar::tableVars@localVar@intAcnFuncBdResult.localVariables
                // coverage step 12b: the value -> encoded value map, then the integer encoding inside it; 14q: an exempted
                // default arm (ASN1SCC-COV-005) returns FALSE itself, so the map writes no ret (EnumeratedEncValues)
                let mapOutcome =
                    match codec, acnEnumEfficient r.args o, fullIndex, nestingScope.selectorExemption (lm.lg.getValue p.accessPath) "ASN1SCC-COV-005" with
                    | Encode, false, None, Some _ -> EncodeOutcome.noWrite
                    | _                           -> lm.lg.encodeTemplateOutcome EncEnumerated
                let encOutcome = EncodeOutcome.sequence [mapOutcome; intAcnFuncBdResult.encOutcome]
                Some (mainContent, resultExpr, errCodes, localVariables, auxiliaries, encOutcome)

        match funcBodyContent with
        | None -> None
        | Some (funcBodyContent, resultExpr, errCodes, localVariables, auxiliaries, encOutcome) ->
            let icdFnc fieldName sPresent (comments:string list) =
                let newComments = comments@[enumComment icdStgFileName o]
                [{IcdRow.fieldName = fieldName; comments = newComments; sPresent=sPresent;sType=(IcdPlainType "ENUMERATED"); sConstraint=sAsn1Constraints; minLengthInBits = o.acnMinSizeInBits ;maxLengthInBits=icdMaxSizeWithoutAlignment acnAlignment o.acnMaxSizeInBits;sUnits=unitsOfMeasure; rowType = IcdRowType.FieldRow; idxOffset = None}], []
            let icd = {IcdArgAux.canBeEmbedded = true; baseAsn1Kind = "ENUMERATED"; rowsFunc = icdFnc; commentsForTas=[]; scope="type"; name= None;}
            let bBsIsUnReferenced = codec = Decode && DecodeOutcome.acnEnumOneItem r lm o
            Some ({AcnFuncBodyResult.funcBody = funcBodyContent; errCodes = errCodes; userDefinedFunctions=[]; localVariables = localVariables; bValIsUnReferenced= false; bBsIsUnReferenced=bBsIsUnReferenced; resultExpr=resultExpr; auxiliaries=auxiliaries; icdResult=Some icd; encOutcome = encodeOutcomeOf codec encOutcome})
    funcBody



let createEnumeratedFunction (r:Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (icdStgFileName:string) (lm:LanguageMacros) (codec:CommonTypes.Codec) (t:Asn1AcnAst.Asn1Type) (o:Asn1AcnAst.Enumerated) (defOrRef:TypeDefinitionOrReference) (typeDefinition:TypeDefinitionOrReference)   (isValidFunc: IsValidFunction option) (uperFunc: UPerFunction) (us:State)  =
    let funcBody (us:State)
                 (errCode: ErrorCode)
                 (acnArgs: (AcnGenericTypes.RelativePath*AcnGenericTypes.AcnParameter) list)
                 (nestingScope: NestingScope)
                 (p: CodegenScope) =
        let inPlacePath = lm.lg.enumInPlacePath codec p.accessPath
        let p = {p with accessPath = inPlacePath |> Option.defaultValue p.accessPath}
        let typeDefinitionName = defOrRef.longTypedefName2 (Some lm.lg) lm.lg.hasModules t.moduleName //getTypeDefinitionName t.id.tasInfo typeDefinition
        let sAsn1Constraints = constraintsToIcdStr (DAstAsn1.createEnumeratedFunction r t o)
        // cycle g101-a: a component of the encoded value, checked by the encoder's entry validation (ASN1SCC-COV-012)
        let itemExemption = DastValidate2.excludedItemArmExemption lm codec t o p.accessPath nestingScope.parents us.inSpecialisedBody
        let funcBodyOrig = createEnumCommon r deps lm codec t.id o DecodeOutcome.UseFullRange defOrRef typeDefinitionName icdStgFileName sAsn1Constraints t.acnAlignment t.acnMinSizeInBits t.acnMaxSizeInBits t.unitsOfMeasure itemExemption
        let res = funcBodyOrig errCode acnArgs nestingScope p
        res |> Option.map (fun res ->
            let aux = lm.lg.generateEnumAuxiliaries r ACN t o nestingScope p.accessPath codec
            let resultExpr =
                match codec, inPlacePath with
                | Decode, Some path -> Some (path.joined lm.lg)
                | Decode, None | Encode, _ -> res.resultExpr
            {res with auxiliaries = res.auxiliaries @ aux; resultExpr = resultExpr}), us

    AcnPrimitiveFactory.createAsn1PrimitiveStateful r deps lm codec t typeDefinition isValidFunc [] us funcBody


let createAcnEnumeratedFunction (r:Asn1AcnAst.AstRoot) (deps: Asn1AcnAst.AcnInsertedFieldDependencies) (icdStgFileName:string) (lm:LanguageMacros) (codec:CommonTypes.Codec) (typeId : ReferenceToType) (t:Asn1AcnAst.AcnReferenceToEnumerated)  (defOrRef:TypeDefinitionOrReference) (us:State)  =
    let td = lm.lg.getTypeDefinition (t.getType r).FT_TypeDefinition
    let typeDefinitionName = td.typeName
    // cycle g101-a (Fable review F1): an ACN-inserted field holds what its dependency writes, no validator checks it, so
    // its item arms are reachable (no ASN1SCC-COV-012)
    let funcBody = createEnumCommon r deps lm codec typeId t.enumerated (DecodeOutcome.acnInsertedFieldFullRangeUse (Asn1AcnAst.AcnReferenceToEnumerated t)) defOrRef typeDefinitionName icdStgFileName None t.acnAlignment t.enumerated.acnMinSizeInBits t.enumerated.acnMaxSizeInBits None (fun _ -> None)
    // ACN-inserted children referencing an ENUMERATED TAS keep that name on
    // the ICD row ("ENUMERATED (DeviceMode)", roadmap A4).  ACN children
    // bypass AcnFunctionWrapper's central suffixing, so it is applied here.
    AcnPrimitiveFactory.createAcnOnlyPrimitive lm codec typeId us (fun errCode ->
        fun acnArgs nestingScope p ->
            funcBody errCode acnArgs nestingScope p
            |> Option.map (fun res -> {res with icdResult = res.icdResult |> Option.map (icdAuxAddNamedTypeSuffix (Some t.tasName.Value))}))

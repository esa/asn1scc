module FrontEndMain

open Antlr.Runtime
open Antlr.Runtime.Tree
open System.IO
open Antlr.Asn1
open Antlr.Acn
open System.Collections.Generic
open System.Linq
open CommonTypes
open FsUtils
open Antlr
open System
open System.IO

open System
open System.Numerics
open FsUtils
open ParameterizedAsn1Ast
open Antlr.Asn1
open Antlr.Runtime.Tree
open Antlr.Runtime
open FsUtils
open CommonTypes
open AcnGenericTypes
open AbstractMacros

open AntlrParse
open Language
//let CreateAstRoot (list:(ITree*string*array<IToken>) seq) (encodings:array<Asn1Encoding>) generateEqualFunctions typePrefix checkWithOss astXmlFileName icdUperHtmlFileName icdAcnHtmlFileName (mappingFunctionsModule:string) integerSizeInBytes =  





    

let constructAst_int (args:CommandLineSettings) (lms:(ProgrammingLanguage*LanguageMacros) list) (op_mode:Asn1SccOperationMode) (debugFnc : Asn1Ast.AstRoot -> AcnGenericTypes.AcnAst-> unit) : (Result<Asn1AcnAst.AstRoot*Asn1AcnAst.AcnInsertedFieldDependencies, (UserError *UserError list)>) =

    let asn1ParseTrees, asn1ParseErrors = 
        TL "FrontEndMain.antlrParse_asn1" (fun () ->
            args.asn1Files |> 
            Seq.groupBy(fun f -> f.name) |> 
            Seq.map (antlrParse asn1Lexer asn1treeParser  ) |> 
            Seq.toList |> List.unzip)

    let acnParseTrees, acnParseErrors = 
        TL "FrontEndMain.antlrParse_acn" (fun () ->
            args.acnFiles |> Seq.groupBy(fun f -> f.name) |> Seq.map (antlrParse acnLexer acnTreeParser  ) |> Seq.toList |> List.unzip)

    match asn1ParseErrors@acnParseErrors |> List.collect id with
    | []     -> 
        let acnAst = 
            TL "AcnGenericCreateFromAntlr.CreateAcnAst" (fun () ->
                AcnGenericCreateFromAntlr.CreateAcnAst args.integerSizeInBytes acnParseTrees)

        (*
            * constructs a parameterized (templatized) ASN.1 AST by antlr trees.
            * A parameterized ASN.1 AST is the one that contains generic types. E.g.
            * 	
            * FrequenciesTemplate{INTEGER:someLength, SomeType } ::= SEQUENCE (SIZE(someLength)) OF SomeType
            * 
		        * MyTestInt ::= FrequenciesTemplate{5, INTEGER(1..20)}
		        * MyTestReal ::= FrequenciesTemplate{5, REAL}
            * 
            * 
        *)

        let parameterized_ast = 
            TL "CreateAsn1AstFromAntlrTree.CreateAstRoot" (fun () ->
                CreateAsn1AstFromAntlrTree.CreateAstRoot asn1ParseTrees acnAst args)

        (*
            *  Removes parameterized types by resolving them. In the example above
            *  FrequenciesTemplate will no longer exist
            *  and MyTestInt and MyTestReal will defined as follows
            *  MyTestInt ::= SEQUENCE (SIZE(5)) OF INTEGER(1..20)
            *  MyTestReal ::= SEQUENCE (SIZE(5)) OF REAL
            *)
        let asn1Ast0 = 
            TL "MapParamAstToNonParamAst.DoWork" (fun () ->
                MapParamAstToNonParamAst.DoWork parameterized_ast)


        (*
            * Performs semantic validations which cannot be handled during ANTLR parsing.
            * For example the following definition
            * MySeq ::= {a INTEGER, a REAL}
            * is OK for ANTLR but of course not OK for ASN.1
            *)
        //todo : check for commented code with uPER.
        TL "CheckAsn1.CheckFiles" (fun () ->
            CheckAsn1.CheckFiles asn1Ast0 0)

        (*
            Ensure unique enum names
        *)

        let uniqueEnumNamesAst = 
            TL "EnsureUniqueEnumNames.DoWork" (fun () ->            
                EnsureUniqueEnumNames.DoWork asn1Ast0 lms)


        (*
            - Updates ASN.1 AST with ACN information
            - Creates the expanded tree (i.e reference types are now resolved)
        *)
        let acnAst,acn0 = 
            TL "AcnCreateFromAntlr.mergeAsn1WithAcnAst" (fun () ->
                AcnCreateFromAntlr.mergeAsn1WithAcnAst uniqueEnumNamesAst lms (acnAst, acnParseTrees))

        TL "debugFnc uniqueEnumNamesAst" (fun () ->
            debugFnc uniqueEnumNamesAst acn0)

        (*
            types that no value satisfies are user errors (q/issues.md Issue 272)
        *)
        TL "EmptyTypes.checkAst" (fun () ->
            EmptyTypes.checkAst acnAst)

        // GitHub 447: -noReal is an option of the C backend; the other languages ignore it
        match args.noReal && args.targetLanguages |> List.contains ProgrammingLanguage.C with
        | true  -> NoReal.checkAst acnAst
        | false -> ()

        (*
            check acn references
        *)
        let acnDeps =
            TL "CheckLongReferences.checkAst" (fun () ->
                CheckLongReferences.checkAst acnAst)

        TL "CheckLongReferences.checkDeducedSizePlacement" (fun () ->
            CheckLongReferences.checkDeducedSizePlacement acnAst)

        TL "CheckLongReferences.checkSavePosition" (fun () ->
            CheckLongReferences.checkSavePosition acnAst (lms |> List.map fst))

        TL "CheckLongReferences.checkSizeParameterRanges" (fun () ->
            CheckLongReferences.checkSizeParameterRanges acnDeps)

        TL "CheckLongReferences.checkPresenceArguments" (fun () ->
            CheckLongReferences.checkPresenceArguments acnAst.args acnDeps)

        if not args.acnDeferred then
            TL "CheckLongReferences.checkLegacySequenceOfArguments" (fun () ->
                CheckLongReferences.checkLegacySequenceOfArguments acnDeps)
            TL "CheckLongReferences.checkLegacySequenceOfConsumers" (fun () ->
                CheckLongReferences.checkLegacySequenceOfConsumers acnAst acnDeps)
            TL "CheckLongReferences.checkLegacyContainingSizeFields" (fun () ->
                CheckLongReferences.checkLegacyContainingSizeFields acnDeps)

        // q/issues.md Issue 292: after the checks above, so that their messages come first
        TL "CheckLongReferences.checkSizeFieldTypes" (fun () ->
            CheckLongReferences.checkSizeFieldTypes acnDeps)

        // q/issues.md Issue 114: two ACN fields / parameters of one type assignment must not get the same name in the
        // generated code; before closure conversion, which gives its parameters identities keyed by their names
        TL "AcnNameCollisions.checkAst" (fun () ->
            AcnNameCollisions.checkAst acnAst acnDeps lms args.acnDeferred)

        // When acnDeferred is enabled, transform implicit cross-scope ACN references
        // into explicit acnParameters/acnArguments (closure conversion) and rewrite
        // deps so that resolveParam stops at the new parameter level.
        let acnAst, acnDeps =
            if args.acnDeferred then
                // q/issues.md Issue 124: a field consumed inside SEQUENCE OF elements of its own encoding function
                TL "CheckLongReferences.checkSameFunctionLoopConsumers" (fun () ->
                    CheckLongReferences.checkSameFunctionLoopConsumers acnAst acnDeps true)
                let acnAst, acnDeps =
                    TL "AcnClosureConversion.closureConvertAcnReferences" (fun () ->
                        AcnClosureConversion.closureConvertAcnReferences acnAst acnDeps)
                CheckLongReferences.checkSameFunctionLoopConsumers acnAst acnDeps false
                // the same with the parameters closure conversion added (each named after the field it passes)
                TL "AcnNameCollisions.checkAst (closure parameters)" (fun () ->
                    AcnNameCollisions.checkAst acnAst acnDeps lms true)
                acnAst, acnDeps
            else
                acnAst, acnDeps

        Ok (acnAst, acnDeps)
    | xx1::xs ->  
        let mp (e:asn1Parser.AntlrError) = {UserError.filePath = e.filePath; line = e.line; charPosInline = e.charPosInline; msg = e.msg; fullMessage = e.FullMessage; severity = UserErrorSeverity.ERROR}
        let e1 = mp xx1
        let errs = xs |> List.map mp
        Error (e1,errs)
        


let constructAst (args:CommandLineSettings) (lms:(ProgrammingLanguage*LanguageMacros) list) (debugFnc : Asn1Ast.AstRoot -> AcnGenericTypes.AcnAst-> unit) : (Asn1AcnAst.AstRoot*Asn1AcnAst.AcnInsertedFieldDependencies) =

    match constructAst_int args lms Asn1SccOperationMode.Asn1Compiler debugFnc with
    | Ok res    -> res
    | Error (xx1, _)  -> raise (asn1Parser.SyntaxErrorException xx1.fullMessage)
        



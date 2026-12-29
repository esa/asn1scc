open Argu
open FsUtils
open System
open System.Numerics
open System.IO
open CommonTypes
open AbstractMacros
open System.Resources
open Antlr
open Language

type CliArguments =
    | [<Unique; AltCommandLine("-c")>]C_lang
    | [<Unique; AltCommandLine("-Ada")>]Ada_Lang
    | [<Unique; AltCommandLine("-Scala")>]Scala_Lang
    | [<Unique; AltCommandLine("-Rust")>]Rust_Lang
    | [<Unique; AltCommandLine("-python")>]Python_Lang
    | [<Unique; AltCommandLine("-uPER")>]UPER_enc
    | [<Unique; AltCommandLine("-XER")>]XER_enc
    | [<Unique; AltCommandLine("-ACN")>]ACN_enc
    | [<Unique; AltCommandLine("-atc")>]Auto_test_cases
    | [<Unique; AltCommandLine("-atcSweepBudget")>]Atc_Sweep_Budget of bytes:int64
    | [<Unique; AltCommandLine("-o")>]Out of dir:string
    | [<Unique; AltCommandLine("-equal")>]Equal_Func
    | [<Unique; AltCommandLine("-x")>] Xml_Ast of xmlFilename:string
    | [<Unique; AltCommandLine("-typePrefix")>]Type_Prefix of prefix:string
    | [<Unique; AltCommandLine("-renamePolicy")>] Rename_Policy of int
    | [<Unique; AltCommandLine("-eee")>] Enable_Efficient_Enumerations of uint option

    | [<Unique; AltCommandLine("-fp")>]  Field_Prefix of prefix:string
    | [<Unique; AltCommandLine("-gtc")>] Generate_Test_Grammar
    | [<AltCommandLine("-customStg")>] Custom_Stg  of custom_stg_colon_outfilename:string
    | [<Unique; AltCommandLine("-customStgAstVersion")>] Custom_Stg_Ast_Version  of astver:int
    | [<Unique; AltCommandLine("-icdUper")>] IcdUper  of uper_icd_output_file:string
    | [<Unique; AltCommandLine("-customIcdUper")>] CustomIcdUper  of custom_stg_colon_out_filename:string
    | [<Unique; AltCommandLine("-icdAcn")>] IcdAcn  of acn_icd_output_file:string
    | [<Unique; AltCommandLine("-customIcdAcn")>] CustomIcdAcn  of custom_stg_colon_out_filename:string
    | [<Unique; AltCommandLine("-icdRaw")>] IcdRaw  of acn_icd_raw_json_output_file:string
    | [<Unique; AltCommandLine("-icdPdus")>] IcdPdus  of asn1_type_assignments_list:string
    | [<Unique; AltCommandLine("-dpdus")>] DetectPdus
    | [<Unique; AltCommandLine("-AdaUses")>] AdaUses
    | [<Unique; AltCommandLine("-ACND")>] ACND
    | [<Unique; AltCommandLine("-wordSize")>] Word_Size  of wordSize:int
    | [<Unique; AltCommandLine("-fpWordSize")>]  Fp_Word_Size of fpWordSize:int
    | [<Unique; AltCommandLine("-slim")>] Slim
    | [<Unique; AltCommandLine("-t")>]   Target of Targets
    | [<Unique; AltCommandLine("-v")>]   Version
    | [<Unique; AltCommandLine("-asn1")>]   Debug_Asn1 of string option
    | [<Unique; AltCommandLine("-mfm")>]   Mapping_Functions_Module of string
    | [<Unique; AltCommandLine("-debug")>]   Debug
    | [<Unique; AltCommandLine("-printTemplateInfo")>]   PrintTemplateInfo
    | [<Unique; AltCommandLine("-sm")>]   Streaming_Mode
    | [<Unique; AltCommandLine("-ig")>]   Init_Globals
    | [<Unique; AltCommandLine("-es")>]   Handle_Empty_Sequences
    | [<Unique; AltCommandLine("-let")>]    Log_Execution_Time
    | [<AltCommandLine("-if")>] Include_Func of string
    | [<Unique; AltCommandLine("-invertibility")>] StainlessInvertibility
    | [<Unique; AltCommandLine("-acnDeferred")>] Acn_V2
    | [<Unique; AltCommandLine("-adaBitStringAlignment")>] Ada_BitString_Alignment
    | [<Unique; AltCommandLine("-noReal")>] No_Real
    | [<MainCommand; ExactlyOnce; Last>] Files of files:string list
with
    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | Version          -> "displays version information"
            | Debug            -> "Option used internally for debugging"
            | C_lang           -> "generate code for the C/C++ programming language"
            | Ada_Lang         -> "generate code for the Ada/SPARK programming language"
            | Scala_Lang       -> "generate code for the Scala programming language"
            | Rust_Lang        -> "(Experimental) generate code for the Rust programming language"
            | Python_Lang      -> "(Experimental) generate code for the Python programming language"
            | UPER_enc         -> "generates encoding and decoding functions for unaligned Packed Encoding Rules (uPER)"
            | XER_enc          -> "generates encoding and decoding functions for XML Encoding Rules (XER)"
            | ACN_enc          -> "generates encoding and decoding functions using the ASSERT ASN.1 encoding Control Notation"
            | Auto_test_cases  -> "create automatic test cases."
            | Atc_Sweep_Budget _ -> "(with -atc, uPER and ACN) bytes decoded per test value by each decode fault sweep of the automatic tests (truncated and corrupted copies of the encoded value must be rejected; C: truncation and corruption, Ada: corruption; C also encodes the value into buffers shorter than its encoding, which must fail, with one more budget of encoded bytes). At most 128 positions at each end of the encoding are tried, at least 2. Default 1048576 (1 MB). For C the value can also be set when compiling the tests, with -DASN1SCC_SWEEP_BUDGET=<bytes>."
            | Out (_)          -> "directory where all files are produced."
            | Files (_)        -> "List of ASN.1 and ACN files to process."
            | Type_Prefix _    -> "adds 'prefix' to all generated C or Ada/SPARK data types."
            | Equal_Func       -> "generate functions for testing type equality."
            | Init_Globals     -> "generate const globals for types initialization. Applicable only to C."
            | Xml_Ast _        -> "dump internal AST in an xml file"
            | Rename_Policy _  -> """Specify rename policy for Enumerated values. Allowed values are:
    0 perform no rename (Ada default).
    1 rename only conflicting enumerants (C default).
      E.g. In a grammar that contains
        RGB ::= ENUMERATED {red, green, blue}
        FavColors = ENUMERATED {red, yellow}
      only the red enumerant will be renamed to
      RGB_red and FavColors_red.
    2 rename all enumerants of an enumerated type
      that has least one conflicting enumerant.
    3 all enumerants of all of an enumerated types
      are renamed.
"""
            | Enable_Efficient_Enumerations _ -> """Enable efficient enumerations (C only: the other languages ignore it, with a warning, and generate their code as without it).
This mode optimizes the generated C code for ASN.1 Enumerated types with multiple enumerants (e.g., 50 or more).
Instead of generating switch statements, asn1scc generates sorted arrays containing the possible values.
Lookups (e.g., for validation or index retrieval in uPER encoding) are performed using an optimized binary search.
This results in more efficient and less verbose code.
The argument is the minimum number of enumerants in an enumerated type to enable this mode.
E.g., -eee 50 will enable this mode for enumerated types with 50 or more enumerants.
    """
            | Field_Prefix _     -> """  Apply <prefix> string to any component or alternative fields present in the grammar.
  If <prefix> is AUTO (i.e. -fp AUTO) then only the conflicting component or alternative names will be prefixed with the type name.
"""

            | Generate_Test_Grammar -> "generate a sample grammar for testing purposes. Experimental ..."
            | Custom_Stg _   -> "custom_stg_colon_outfilename is expected as stgFile.stg:outputFile where stgFile.stg is an existing custom stg file, while outputFile is the name of the generated file. Invokes the custom stg file 'stgFile.stg' and produces the output file 'outputFile'"
            | Custom_Stg_Ast_Version _ -> "1 = original AST, 4: like version of asn1scc where inner types are replaced with referenced types"
            | IcdUper  _        -> "Produces an Interface Control Document for the input ASN.1 grammar for uPER encoding"
            | CustomIcdUper  _  -> "Invokes the custom stg file 'stgFile.stg' using the icdUper backend and produces the output file 'outputFile'"
            | IcdAcn  _         -> "Produces an Interface Control Document for the input ASN.1 and ACN grammars for ACN encoding"
            | CustomIcdAcn  _   -> "Invokes the custom stg file 'stgFile.stg' using the icdAcn backend and produces the output file 'outputFile'"
            | IcdRaw  _         -> "Serializes the ACN Interface Control Document model to a machine-readable JSON file (deterministic output, intended for testing and external tooling). The output file must have a .json extension."
            | DetectPdus        -> "Automatically detects the Protocol Data Units (PDUs) in the input ASN.1 grammar and prints them to the console. PDUs are defined as top-level types, i.e., types that are not referenced by any other type."
            | IcdPdus       _   -> "A comma-separated list of top-level type assignments (PDUs). Only the functions of these types and the functions they call (initialisation, validation, encode/decode, and _Equal unless -equal is given) are generated; with -equal every type's _Equal is generated. Also limits ICD output to the listed types. Enclose in double quotes if multiple, e.g. -icdPdus \"TypeA,TypeB\"."
            | AdaUses           -> "Prints in the console all type Assignments of the input ASN.1 grammar"
            | ACND              -> "creates ACN grammars for the input ASN.1 grammars using the default encoding properties"
            | PrintTemplateInfo  -> "Add line number comments to generated code indicating the source location that generated each line"
            | Debug_Asn1  _     -> "Prints all input ASN.1 grammars in a single module/single file and with parameterized types removed. Used for debugging purposes"
            | Word_Size _       -> "Defines the size of asn1SccSint and asn1SccUint types. Valid values are 8 bytes (default) and 4 bytes. If you pass 4 then you should compile the C code -DWORD_SIZE=4. (Ada takes the size from the board, option -t: another value is ignored, with a warning.)"
            | Fp_Word_Size _    -> "Defines the size of the REAL type. Valid values are 8 bytes (default) which corresponds to double and 4 bytes which corresponds to float. If you pass 4 then you should compile the C code -DFP_WORD_SIZE=4. (Ada: ignored, with a warning, where the board, option -t, has 8. With stm32 and msp430, whose REAL is a Float, IEEE754-1985-64 then cannot be used; with msp430 the buffers of a REAL are shorter.)"
            | Slim              -> "Generate Integer and Real types based on the ASN.1 range constraints and/or on ACN encoding properties. E.g. MyInt ::=INTEGER (0..255) becomes a uint8_t instead of asn1SccUint."
            | Target _          -> """Specify Ada configuration profile (the board). It defines the sizes of INTEGER and REAL: x86 (default) 8 and 8 bytes, stm32 8 and 4, msp430 4 and 4; allboards: code for the longest ones. (Applicable only to Ada.)"""
            | Mapping_Functions_Module _    -> "The name of Ada module or name of C header file (without extension) containing the definitions of mapping functions"
            | Streaming_Mode    -> "Streaming mode support"
            | Handle_Empty_Sequences -> "Adds a dummy integer member to empty ASN.1 SEQUENCE structures for compliant C code generation."
            | Include_Func _    -> "Include a function from the RTL. The function name is expected as argument. This argument can be repeated many times. This argument is supported only for C"
            | Log_Execution_Time           -> "Enables detailed logging of execution time."
            | StainlessInvertibility -> "(Scala backend only) Generate invertibility conditions and lemmas"
            | Acn_V2 -> "(C and Ada) Enable ACN deferred patching: separate functions for reference types with ACN parameters, reserve+patch determinants instead of temporary buffers."
            | No_Real -> "(C only) Generate C code that does not mention REAL: no float, double or asn1Real, no function that works with them, no math.h or float.h. A grammar that uses REAL is rejected. The other languages ignore the option, with a warning."
            | Ada_BitString_Alignment -> "(Ada only) Represent BIT STRING values as an array of whole bytes (adaasn1rtl.OctetBuffer), MSB-first as in C, instead of a packed adaasn1rtl.BitArray. X.Data (i) then indexes bytes, not bits; use adaasn1rtl.BitString_Get_Bit/BitString_Set_Bit or the generated X_set_<bit> procedures for single bits. WARNING: this changes the generated Ada type, so it is not source-compatible with existing Ada applications."


let printVersion () =
    //let assembly = System.Reflection.Assembly.GetExecutingAssembly();
    //let fvi = System.Diagnostics.FileVersionInfo.GetVersionInfo(assembly.Location);
    //let version = fvi.FileVersion;

    let version = "4.9.282.0"
    printfn "asn1scc version %s\n" version
    ()

let getCustmStgFileNames (compositeFile:string) =
    let files = compositeFile.Split ':' |> Seq.toList
    match files  with
    | stg::out::[]  -> Some(stg,out)
    | _             ->
        let files = compositeFile.Split([|"::"|], StringSplitOptions.RemoveEmptyEntries) |> Seq.toList
        match files with
        | stg::out::[]  -> Some(stg,out)
        | _             -> None


let checkOutFileName (fileName:string) (extension:string) cmdoption =
    match fileName.ToLower().EndsWith extension with
    | true  -> ()
    | false ->
        let msg = sprintf "Invalid output filename '%s' in option %s \nGenerated file must have an .%s extension." fileName cmdoption extension
        raise (UserException msg)

let checkCompositeFile comFile cmdoption extention=
    match getCustmStgFileNames comFile with
    | Some(stgFile, outFile)  ->
        match System.IO.File.Exists stgFile with
        | true  -> ()
        | false ->
            let msg = sprintf "Custom stg file '%s' not found"  stgFile
            raise (UserException msg)
    | None ->
        let msg = sprintf "Invalid argument for '%s' option. Expected format is  stgFile.stg:outputFile.\nEg -%s custom.stg:generated.%s\nUnder windows, you may user double :: to separate the stg file with output fileE.g. %s c:\\custom.stg::c:\\generated.%s" cmdoption cmdoption extention cmdoption extention
        raise (UserException msg)

let c_macro =
        {
            LanguageMacros.equal = new IEqual_c.IEqual_c()
            init = new Init_c.Init_c()
            typeDef = new ITypeDefinition_c.ITypeDefinition_c()
            lg = new LangGeneric_c.LangGeneric_c();
            isvalid= new IsValid_c.IsValid_c()
            vars = new IVariables_c.IVariables_c()
            uper = new iuper_c.iuper_c()
            acn = new IAcn_c.IAcn_c()
            atc = new ITestCases_c.ITestCases_c()
            xer = new IXer_c.IXer_c()
            src = new ISrcBody_c.ISrcBody_c()
            encodings = []
        }
let scala_macro =
        {
            LanguageMacros.equal = new IEqual_scala.IEqual_scala()
            init = new IInit_scala.IInit_scala()
            typeDef = new ITypeDefinition_scala.ITypeDefinition_scala()
            lg = new LangGeneric_scala.LangGeneric_scala();
            isvalid= new IIsValid_scala.IIsValid_scala()
            vars = new IVariables_scala.IVariables_scala()
            uper = new IUper_scala.IUper_scala()
            acn = new IAcn_scala.IAcn_scala()
            atc = new ITestCases_scala.ITestCases_scala()
            xer = new IXer_scala.IXer_scala()
            src = new ISrcBody_scala.ISrcBody_scala()
            encodings = []
        }
        
let python_macro =
        {
            LanguageMacros.equal = new IEqual_python.IEqual_python()
            init = new IInit_python.IInit_python()
            typeDef = new ITypeDefinition_python.ITypeDefinition_python()
            lg = new LangGeneric_python.LangGeneric_python();
            isvalid= new IIsValid_python.IIsValid_python()
            vars = new IVariables_python.IVariables_python()
            uper = new IUper_python.IUper_python()
            acn = new IAcn_python.IAcn_python()
            atc = new ITestCases_python.ITestCases_python()
            xer = new IXer_python.IXer_python()
            src = new ISrcBody_python.ISrcBody_python()
            encodings = []
        }
let ada_macro =
        {
            LanguageMacros.equal = new IEqual_a.IEqual_a();
            init = new Init_a.Init_a()
            typeDef = new ITypeDefinition_a.ITypeDefinition_a();
            lg = new LangGeneric_a.LangGeneric_a();
            isvalid= new IsValid_a.IsValid_a()
            vars = new IVariables_a.IVariables_a()
            uper = new iuper_a.iuper_a()
            acn = new IAcn_a.IAcn_a()
            atc = new ITestCases_a.ITestCases_a()
            xer = new IXer_a.IXer_a()
            src = new ISrcBody_a.ISrcBody_a()
            encodings = []
        }
let rust_macro =
        {
            LanguageMacros.equal = new IEqual_rust.IEqual_rust()
            init = new IInit_rust.IInit_rust()
            typeDef = new ITypeDefinition_rust.ITypeDefinition_rust()
            lg = new LangGeneric_rust.LangGeneric_rust()
            isvalid = new IIsValid_rust.IIsValid_rust()
            vars = new IVariables_rust.IVariables_rust()
            uper = new IUper_rust.IUper_rust()
            acn = new IAcn_rust.IAcn_rust()
            atc = new ITestCases_rust.ITestCases_rust()
            xer = new IXer_rust.IXer_rust()
            src = new ISrcBody_rust.ISrcBody_rust()
            encodings = []
        }
let allMacros = [ (C, c_macro); (Scala, scala_macro); (Python, python_macro); (Ada, ada_macro); (Rust, rust_macro)]
let getLanguageMacro (l:ProgrammingLanguage) =
    allMacros |> List.filter(fun (lang,_) -> lang = l) |> List.head |> snd

// The ACN ICD (-icdAcn / -customIcdAcn / -icdRaw) cannot be generated when the
// Scala backend is among the target languages: Scala does not provide the ICD
// information for inline and parameterized types (AcnFunctionWrapper skips
// icdResult when the active language is Scala, and evaluating the Scala
// funcBody for ICD purposes is not supported), so a Scala-first run would
// silently produce an incomplete document and a C/Ada-first run crashes while
// building the Scala backend AST with ICD generation enabled. Reject the
// combination with a clear error instead (roadmap B6 of the ICD analysis).
let checkAcnIcdNotWithScala (cliArgs : CliArguments list) cmdoption =
    match cliArgs |> List.exists (fun a -> a = Scala_Lang) with
    | true  ->
        raise (UserException (sprintf "The %s option is not supported for the Scala backend: Scala does not provide the ICD information for inline or parameterized types. Generate the ICD in a separate run using the C or Ada backend (the wire format is the same), or drop %s." cmdoption cmdoption))
    | false -> ()

/// The target language a command-line argument selects (None for every other argument).
let tryGetLanguageOfArgument (arg : CliArguments) =
    match arg with
    | C_lang      -> Some ProgrammingLanguage.C
    | Ada_Lang    -> Some ProgrammingLanguage.Ada
    | Scala_Lang  -> Some ProgrammingLanguage.Scala
    | Rust_Lang   -> Some ProgrammingLanguage.Rust
    | Python_Lang -> Some ProgrammingLanguage.Python
    | _           -> None

/// The warning for an option that only the C backend has
let warnIgnoredExceptForC (cliArgs : CliArguments list) (option:string) (meaning:string) =
    cliArgs |> List.choose tryGetLanguageOfArgument |> List.distinct |>
    List.iter (fun l ->
        let name =
            match l with
            | ProgrammingLanguage.C         -> None
            | ProgrammingLanguage.Ada       -> Some "Ada"
            | ProgrammingLanguage.Scala     -> Some "Scala"
            | ProgrammingLanguage.Rust      -> Some "Rust"
            | ProgrammingLanguage.Python    -> Some "Python"
        name |> Option.iter (fun n ->
            Console.Error.WriteLine (sprintf "asn1scc: warning: %s (%s) is implemented for C only: ignored for %s (the %s code is generated as without %s)" option meaning n n option)))

let checkArgument (cliArgs : CliArguments list) arg =
    match arg with
    | Version          -> ()
    | Log_Execution_Time -> ()
    | Debug            -> ()
    | C_lang           -> ()
    | Ada_Lang         -> ()
    | Scala_Lang       -> ()
    | Rust_Lang        -> ()
    | Python_Lang       -> ()
    | UPER_enc         -> ()
    | XER_enc          -> ()
    | ACN_enc          -> ()
    | Auto_test_cases  -> ()
    | Atc_Sweep_Budget bytes ->
        match cliArgs |> List.exists (fun a -> a = Auto_test_cases) with
        | false -> raise (UserException ("The -atcSweepBudget option requires -atc."))
        | true  ->
            match bytes with
            | _ when bytes < 0L -> raise (UserException ("invalid value for argument -atcSweepBudget. The value must be a number of bytes, 0 or greater."))
            | 0L -> Console.Error.WriteLine "warning: -atcSweepBudget 0: the decode fault sweeps of the automatic tests cannot be switched off; using the minimum (2 positions at each end of each encoding)."
            | _  -> ()
    | Equal_Func       -> ()
    | Generate_Test_Grammar -> ()
    | Init_Globals          -> ()
    | Enable_Efficient_Enumerations _ ->
        // q/issues.md Issues 464 / 465 / 467 (cycle en2, George 2026-12-20): -eee is implemented by the C backend only;
        // the other backends ignore it (CommandLineSettings.forLanguage) and generate the code they generate without it
        warnIgnoredExceptForC cliArgs "-eee" "efficient enumerations"
    | Xml_Ast xmlFileName   -> checkOutFileName xmlFileName ".xml" "-x"
    | Out outDir       ->
        match System.IO.Directory.Exists outDir with
        | true  -> ()
        | false ->
            match Directory.Exists outDir with
            | true  -> ()
            | false -> Directory.CreateDirectory outDir |> ignore
    | Files files      ->
        files |> Seq.iter(fun f -> match File.Exists f with true -> () | false -> raise (UserException (sprintf "File '%s' does not exist." f)))
        files |>
        Seq.groupBy id |>
        Seq.filter(fun (n,dups) -> Seq.length dups > 1) |>
        Seq.iter(fun (file,_) ->
            let errMsg = sprintf "Duplicate Input file. File '%s' was provided twice in the command line"  file
            raise (SemanticError (emptyLocation, errMsg)))
    | Type_Prefix vl   ->
        // coverage cycle 15h: the automatic tests name their own C locals tc__... ("--" cannot occur in an ASN.1 name);
        // a type prefix is the one way a generated name could start so
        // (checked after the normalisation the identifiers get, FsUtils.ToC: tc--, tc-_, tc._ give tc__ too)
        match (ToC vl).StartsWith ("tc__", StringComparison.OrdinalIgnoreCase) with
        | true  -> raise (UserException ("invalid value for argument -typePrefix: names starting with tc__ are reserved for the generated automatic tests"))
        | false -> ()
    | Rename_Policy rp   ->
        match rp with
        | 0 | 1 | 2 | 3-> ()
        | _             -> raise (UserException ("invalid value for argument -renamePolicy. Currently only values 0,1,2,3 are supported"))
    | Field_Prefix vl ->
            match vl.ToCharArray().[0] with
            | _ when (vl.ToCharArray().[0] >= 'A' && vl.ToCharArray().[0] <= 'Z') || (vl.ToCharArray().[0] >= 'a' && vl.ToCharArray().[0] <= 'z')  ||  vl.ToCharArray().[0] = '_' -> ()
            | _ -> raise (UserException ("invalid prefix value. Prefix value must start with a letter"))
    | Custom_Stg comFile  -> checkCompositeFile comFile "-customStg" "txt"
    | Custom_Stg_Ast_Version v ->
        match v with
        | 1 -> ()
        | 4 -> ()
        | _ -> raise (UserException ("invalid value for argument -customStgAstVersion. Currently only values 1 and 4 are supported"))
    | Slim -> ()
    | IcdUper  outHtmlFile      -> checkOutFileName outHtmlFile ".html" "-icdUper"
    | CustomIcdUper  comFile    -> checkCompositeFile comFile "-customIcdUper" ".html"
    | IcdAcn  outHtmlFile       ->
        checkOutFileName outHtmlFile ".html" "-icdAcn"
        checkAcnIcdNotWithScala cliArgs "-icdAcn"
    | CustomIcdAcn  comFile     ->
        checkCompositeFile comFile "-customIcdAcn" ".html"
        checkAcnIcdNotWithScala cliArgs "-customIcdAcn"
    | IcdRaw  outJsonFile       ->
        checkOutFileName outJsonFile ".json" "-icdRaw"
        checkAcnIcdNotWithScala cliArgs "-icdRaw"
    | IcdPdus _                 -> ()
    | DetectPdus                -> ()
    | AdaUses                   -> ()
    | ACND                      -> ()
    | PrintTemplateInfo          -> ()
    | Debug_Asn1  _             -> ()
    | Word_Size  ws             ->
        match ws with
        | _ when ws = 4 -> ()
        | _ when ws = 8 -> ()
        | _  -> raise (UserException ("invalid value for argument -wordSize. Currently only values 4 and 8 are supported"))
    | Fp_Word_Size ws           ->
        match ws with
        | _ when ws = 4 -> ()
        | _ when ws = 8 -> ()
        | _  -> raise (UserException ("invalid value for argument -fpWordSize. Currently only values 4 and 8 are supported"))
    | Target _          ->()
    | Mapping_Functions_Module mfm  -> ()
    | Streaming_Mode    -> ()
    | Handle_Empty_Sequences -> ()
    | Include_Func  fnName    ->
        //check that the target language is C
        match cliArgs |> List.exists (fun a -> a = C_lang) with
        | true  ->
            // check if the function exists in the RTL
            match c_macro.lg.RtlFuncNames |> List.exists (fun name -> name = fnName ) with
            | true  -> ()
            | false ->
                let availableFunctions = c_macro.lg.RtlFuncNames |> String.concat "\n"
                raise (UserException (sprintf "Function '%s' does not exist in the C RTL.\nThe available functions to choose are:\n\n%s" fnName availableFunctions))
        | false -> raise (UserException ("The -if option is supported only for C."))
    | StainlessInvertibility -> ()
    | Ada_BitString_Alignment ->
        match cliArgs |> List.exists (fun a -> a = Ada_Lang) with
        | true  -> ()
        | false -> raise (UserException ("The -adaBitStringAlignment option is supported only for Ada."))
    | No_Real -> warnIgnoredExceptForC cliArgs "-noReal" "C code without REAL"
    | Acn_V2 ->
        // --acn-v2 needs the deferred patching of determinants (ILangGeneric.getDeferredDetFunctions), implemented by the
        // C and Ada backends only. Rust (Issue 401): its acn-v2 templates and RTL functions are not wired in, so a Rust
        // encoder kept the legacy determinant code and failed every determinant passed as an ACN argument.
        let unsupportedLanguages =
            cliArgs
            |> List.choose tryGetLanguageOfArgument
            |> List.choose (fun lang ->
                match lang with
                | ProgrammingLanguage.C      -> None
                | ProgrammingLanguage.Ada    -> None
                | ProgrammingLanguage.Scala  -> Some "-Scala"
                | ProgrammingLanguage.Python -> Some "-python"
                | ProgrammingLanguage.Rust   -> Some "-Rust")
        match unsupportedLanguages with
        | []    -> ()
        | langs -> raise (UserException (sprintf "The --acn-v2 (-acnDeferred) option is supported only for C and Ada; it cannot be combined with %s." (String.concat ", " langs)))

let createInput (fileName:string) : Input =
    {
        name = fileName
        contents = File.OpenRead(fileName)
    }

/// Octets of INTEGER and REAL: -wordSize / -fpWordSize; with -Ada the runtime takes them from the board (-t), so the
/// generated code must too (Issues 477, 608). Where REAL is Float (stm32, msp430) -fpWordSize 8 is right as well: longer
/// buffers, and IEEE754-1985-64 can be used.
let private getWordSizes args (parserResults: ParseResults<CliArguments>) =
    let ws  = BigInteger (parserResults.GetResult(<@Word_Size@>, defaultValue = 8))
    let fws = BigInteger (parserResults.GetResult(<@Fp_Word_Size@>, defaultValue = 8))
    let languages = args |> List.choose tryGetLanguageOfArgument |> List.distinct
    match languages |> List.contains ProgrammingLanguage.Ada with
    | false -> ws, fws
    | true  ->
        let boardWs, boardFws = LangGeneric_a.boardWordSizes_a (parserResults.TryGetResult <@Target@>)
        let adaWs, adaFws = boardWs, max fws boardFws
        let check isGiven option (given:BigInteger) (ada:BigInteger) =
            match given = ada, languages with
            | true, _       -> ()
            | false, [_]    ->
                match isGiven with
                | true  -> Console.Error.WriteLine (sprintf "asn1scc: warning: %s %A is ignored: the Ada board (option -t) has %A" option given ada)
                | false -> ()
            | false, _      ->
                raise (UserException (sprintf "%s %A does not fit the Ada board (option -t), which has %A: generate Ada in a separate run, or use %s %A" option given ada option ada))
        check (parserResults.Contains <@Word_Size@>) "-wordSize" ws adaWs
        check (parserResults.Contains <@Fp_Word_Size@>) "-fpWordSize" fws adaFws
        adaWs, adaFws

let constructCommandLineSettings args (parserResults: ParseResults<CliArguments>)=
    let files = parserResults.GetResult <@ Files @>
    let integerSize, realSize = getWordSizes args parserResults
    {
        CommandLineSettings.asn1Files = files |> List.filter(fun a -> (a.ToLower().EndsWith(".asn1")) || (a.ToLower().EndsWith(".asn")) ) |> List.map createInput
        acnFiles  = files |> List.filter(fun a -> (a.ToLower().EndsWith(".acn")) ) |> List.map createInput
        encodings =
            args |>
            List.choose(fun arg ->
                match arg with
                |UPER_enc -> Some CommonTypes.Asn1Encoding.UPER
                |XER_enc  -> Some CommonTypes.Asn1Encoding.XER
                |ACN_enc  -> Some CommonTypes.Asn1Encoding.ACN
                | _       -> None )
        enum_Items_To_Enable_Efficient_Enumerations =
            match parserResults.TryGetResult <@ Enable_Efficient_Enumerations @> with
            | None -> System.UInt32.MaxValue
            | Some n ->
                match n with
                    | Some n -> n
                    | None -> 0u
        equalFunctions =
            match parserResults.Contains <@ Equal_Func @>, parserResults.Contains <@ Auto_test_cases @> with
            | true, _      -> EqualFunctionsRequested
            | false, true  -> EqualFunctionsForAutomaticTests
            | false, false -> NoEqualFunctions
        generateAutomaticTestCases = parserResults.Contains <@ Auto_test_cases @>
        atcSweepBudget = BigInteger (parserResults.GetResult(<@ Atc_Sweep_Budget @>, defaultValue = 1048576L))
        TypePrefix = parserResults.GetResult(<@ Type_Prefix@>, defaultValue = "")
        CheckWithOss = false
        AstXmlAbsFileName = parserResults.GetResult(<@Xml_Ast@>, defaultValue = "")
        //IcdUperHtmlFileName = ""
        //IcdAcnHtmlFileName = ""
        generateAcnIcd =
            parserResults.Contains <@ IcdAcn @> || parserResults.Contains <@ CustomIcdAcn @> || parserResults.Contains <@ IcdRaw @>
        generateConstInitGlobals = parserResults.Contains(<@Init_Globals@>)
        custom_Stg_Ast_Version = parserResults.GetResult(<@ Custom_Stg_Ast_Version @>, defaultValue = 1)
        icdPdus = 
            match parserResults.TryGetResult(<@ IcdPdus @>) with
            | None -> None
            | Some pdus -> 
                // remove double quotes and split by comma
                let actualPdus = pdus.Replace("\"", "")
                Some ((actualPdus.Split(',')) |> Seq.map(fun (z:string) -> z.Trim()) |> Seq.filter(fun z -> not (String.IsNullOrEmpty z)) |> Seq.toList)
        detectPdus = parserResults.Contains <@ DetectPdus @>
        mappingFunctionsModule = parserResults.TryGetResult(<@ Mapping_Functions_Module @>)
        integerSizeInBytes = integerSize
        floatingPointSizeInBytes = realSize
        slim = parserResults.Contains(<@Slim@>)
        target = parserResults.TryGetResult(<@Target@>)
        streamingModeSupport = parserResults.Contains <@ Streaming_Mode @>
        renamePolicy =
            match args |> List.choose (fun a -> match a with Rename_Policy rp -> Some rp | _ -> None) with
            | []    ->
                match args |> List.filter(fun a -> a = C_lang || a = Ada_Lang || a = Scala_Lang || a = Python_Lang || a = Rust_Lang) with
                | [ C_lang ]    -> CommonTypes.EnumRenamePolicy.SelectiveEnumerants
                | [ Scala_Lang ]-> CommonTypes.EnumRenamePolicy.SelectiveEnumerants
                | [ Python_Lang ]-> CommonTypes.EnumRenamePolicy.NoRenamePolicy
                | [ Ada_Lang ]  -> CommonTypes.EnumRenamePolicy.NoRenamePolicy
                | [ Rust_Lang ] -> CommonTypes.EnumRenamePolicy.SelectiveEnumerants
                | []            -> CommonTypes.EnumRenamePolicy.SelectiveEnumerants
                | _             -> raise (UserException ("Please select only one of target languages, not both."))
            | rp::_    ->
                match rp with
                | _ when rp = 0 -> CommonTypes.EnumRenamePolicy.NoRenamePolicy
                | _ when rp = 1 -> CommonTypes.EnumRenamePolicy.SelectiveEnumerants
                | _ when rp = 2 -> CommonTypes.EnumRenamePolicy.AllEnumerants
                | _ when rp = 3 -> CommonTypes.EnumRenamePolicy.AlwaysPrefixTypeName
                | _             -> raise (UserException ("invalid value for argument -renamePolicy. Currently only values 0,1,2,3 are supported"))
        fieldPrefix =
            match args |> List.choose(fun a -> match a with Field_Prefix vl -> Some (vl) | _ -> None) with
            | []    -> None
            | vl::_  ->
                match vl with
                | _ when vl = "AUTO"          -> Some FieldPrefixAuto
                | _                 -> Some (FieldPrefixUserValue vl)
        targetLanguages =
            args |> List.choose(fun a -> match a with C_lang -> Some (CommonTypes.ProgrammingLanguage.C) | Ada_Lang -> Some (CommonTypes.ProgrammingLanguage.Ada) | Scala_Lang -> Some (CommonTypes.ProgrammingLanguage.Scala) | Python_Lang -> Some (CommonTypes.ProgrammingLanguage.Python) | Rust_Lang -> Some (CommonTypes.ProgrammingLanguage.Rust) | _ -> None)

        userRtlFunctionsToGenerate =
            args |> List.choose(fun a -> match a with Include_Func fnName -> Some fnName | _ -> None)

        objectIdentifierMaxLength = 20I
        handleEmptySequences = parserResults.Contains <@ Handle_Empty_Sequences @>

        blm = [(ProgrammingLanguage.C, new LangGeneric_c.LangBasic_c());(ProgrammingLanguage.Ada, new LangGeneric_a.LangBasic_ada());(ProgrammingLanguage.Scala, new LangGeneric_scala.LangBasic_scala());(ProgrammingLanguage.Python, new LangGeneric_python.LangBasic_python());(ProgrammingLanguage.Rust, new LangGeneric_rust.LangBasic_rust()) ]
        stainlessInvertibility = args |> List.exists (fun a -> match a with StainlessInvertibility -> true | _ -> false)
        acnDeferred = parserResults.Contains <@ Acn_V2 @>
        noReal = parserResults.Contains <@ No_Real @>
    }

let setActiveLanguages args =
    let activeLangs = args |> List.choose tryGetLanguageOfArgument
    match activeLangs with
    | [] ->     ProgrammingLanguage.ActiveLanguages <- [CommonTypes.ProgrammingLanguage.C]
    | _  ->     ProgrammingLanguage.ActiveLanguages <- activeLangs
    ST.lang <- ProgrammingLanguage.ActiveLanguages.Head

let main0 argv =

    //RemoveUnusedRtlFunction.test1 ()
    //GenerateRTL.test3 (RemoveUnusedRtlFunction.C_RTL_FUNCTIONS |> List.map fst)

    let parser = ArgumentParser.Create<CliArguments>(programName = "asn1scc.exe")
    try
        let parserResults = parser.Parse argv
        let logExecutionTime = parserResults.Contains <@ Log_Execution_Time @>
        let cliArgs = parserResults.GetAllResults()
        cliArgs |> Seq.iter(fun arg -> match arg with Debug -> RangeSets.debug () | _ -> ())
        cliArgs |> Seq.iter (checkArgument cliArgs)
        setActiveLanguages cliArgs

        let args = constructCommandLineSettings cliArgs parserResults
        GenerateRTL.checkIncludedFunctions args
        let outDir = parserResults.GetResult(<@Out@>, defaultValue = ".")

        // Propagate the type prefix to the Rust LangGeneric so it can strip
        // it from type names when constructing enum variant paths.
        (rust_macro.lg :?> LangGeneric_rust.LangGeneric_rust).TypePrefix <- args.TypePrefix

        // create front ent ast

        // Enable line number printing if requested
        ST.printTemplateInfo <- parserResults.Contains <@ PrintTemplateInfo @>
        CommonTypes.bitStringAlignment <- parserResults.Contains <@ Ada_BitString_Alignment @>

        let debugFunc (r:Asn1Ast.AstRoot) (acn:AcnGenericTypes.AcnAst) =
            match parserResults.Contains <@ Debug_Asn1 @> with
            | true  ->
                let pdu = parserResults.GetResult(<@Debug_Asn1@>, defaultValue = None)
                let tastToPrint = PrintAsn1.printInASingleFile r outDir "SingleAsn1FileDbg.asn1" pdu
                PrintAcn.printInASingleFile acn outDir "SingleAsn1FileDbg.acn" tastToPrint
            | false -> ()

        // TODO frontend typo
        let activeLangs =
            allMacros
            |> List.filter(fun (lang,_) -> ProgrammingLanguage.ActiveLanguages |> List.exists (fun l -> l = lang))
            |> List.map(fun (lang, lm) -> (lang, { lm with encodings = args.encodings }))
            
        let frontEndAst, acnDeps = TL "FrontEndMain.constructAst" (fun () -> FrontEndMain.constructAst args activeLangs debugFunc)


        // print front ent ast as xml
        match args.AstXmlAbsFileName with
        | ""    -> ()
        | _     ->
            TL "ExportToXml.exportFile" (fun () -> ExportToXml.exportFile frontEndAst acnDeps args.AstXmlAbsFileName)

        let icdStgFileName =
            match parserResults.TryGetResult (<@CustomIcdAcn@>) with
            | None -> "icdtemplate_acn.stg"
            | Some comFile ->
                    match getCustmStgFileNames comFile with
                    | Some(stgFile, _)  -> stgFile
                    | None  -> "icdtemplate_acn.stg"

        // construct backend ast
        let backends =
            cliArgs |>
            List.choose (fun a ->
                match a with
                | C_lang                ->
                    let lm = { getLanguageMacro C with encodings = args.encodings }
                    Some (TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.C lm args.encodings))
                | Scala_Lang              ->
                    let lm = { getLanguageMacro Scala with encodings = args.encodings }
                    Some (TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.Scala lm args.encodings))
                | Ada_Lang              ->
                    let lm = { getLanguageMacro Ada with encodings = args.encodings }
                    Some (TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.Ada lm args.encodings))
                | Python_Lang              ->
                    let lm = { getLanguageMacro Python with encodings = args.encodings }
                    Some (TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.Python lm args.encodings))
                | Rust_Lang              ->
                    let lm = { getLanguageMacro Rust with encodings = args.encodings }
                    Some (TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.Rust lm args.encodings))
                | _             -> None)

        let createDirectories baseDir (lm:LanguageMacros) target =
            let createDirIfNotExists outDir =
                let outDir = Path.Combine(baseDir,outDir)
                match Directory.Exists outDir with
                | true  -> ()
                | false -> Directory.CreateDirectory outDir |> ignore
            lm.lg.getTopLevelDirs target  |> Seq.iter createDirIfNotExists
            lm.lg.getBoardDirs target  |> Seq.iter createDirIfNotExists


        //generate code
        backends |>
            Seq.iter (fun r ->
                let lm = { getLanguageMacro r.lang with encodings = args.encodings }
                createDirectories outDir lm args.target
                let dirInfo = lm.lg.getDirInfo args.target outDir
                //let srcDirName = Path.Combine(outDir, OutDirectories.srcDirName r.lang)
                //let asn1rtlDirName = Path.Combine(outDir, OutDirectories.asn1rtlDirName r.lang)
                //let boardsDirName = Path.Combine(outDir, OutDirectories.boardsDirName r.lang)
                let generatedContent =  TL "GenerateFiles.generateAll" (fun () -> GenerateFiles.generateAll dirInfo r lm args.encodings)
                TL "GenerateRTL.exportRTL" (fun () -> GenerateRTL.exportRTL dirInfo r.lang args lm generatedContent)
                match args.AstXmlAbsFileName with
                | ""    -> ()
                | xmlFile ->
                    // backend_<name> next to the front-end file (prefixing the whole path
                    // made "-x <dir>/ast.xml" fail with "Could not find a part of the path")
                    let backendXmlFile = Path.Combine(Path.GetDirectoryName xmlFile, "backend_" + Path.GetFileName xmlFile)
                    DAstExportToXml.exportFile r acnDeps backendXmlFile
                )


        //custom stgs code generation

        // let AST for custom STGs
        // if there is an AST from Ada or C use it, otherwise create a new one
        let r =
            match backends with
            | []    ->
                let lm =
                        {
                            LanguageMacros.equal = new IEqual_c.IEqual_c();
                            init = new Init_c.Init_c()
                            typeDef = new ITypeDefinition_c.ITypeDefinition_c();
                            lg = new LangGeneric_c.LangGeneric_c()
                            isvalid= new IsValid_c.IsValid_c()
                            vars = new IVariables_c.IVariables_c()
                            uper = new iuper_c.iuper_c()
                            acn = new IAcn_c.IAcn_c()
                            atc = new ITestCases_c.ITestCases_c()
                            xer = new IXer_c.IXer_c()
                            src = new ISrcBody_c.ISrcBody_c()
                            encodings = args.encodings
                        }
                TL "DAstConstruction.DoWork" (fun () -> DAstConstruction.DoWork frontEndAst icdStgFileName acnDeps CommonTypes.ProgrammingLanguage.C  lm args.encodings)
            | x::_  -> x

        let generateCustomStgCode () =
            cliArgs |>
                //List.choose (fun a -> match a with | Custom_Stg compFile   -> Some compFile | _ -> None) |>
                Seq.iter(fun arg ->
                    match arg with
                    | Custom_Stg comFile ->
                        match getCustmStgFileNames comFile with
                        | Some(stgFile, outFile)  -> CustomStgExport.exportFile r acnDeps stgFile outFile
                        | None  -> ()
                    | IcdUper outFile       -> GenerateUperIcd.DoWork r "icdtemplate_uper.stg" outFile
                    | CustomIcdUper comFile ->
                        match getCustmStgFileNames comFile with
                        | Some(stgFile, outFile)  -> GenerateUperIcd.DoWork r stgFile outFile
                        | None  -> ()
                    | IcdAcn outFile       -> GenerateAcnIcd.DoWork r  acnDeps "icdtemplate_acn.stg"  (Some "icdtemplate_uper.stg") outFile
                    | IcdRaw outFile       -> GenerateAcnIcd.DoWorkIcdRawJson r outFile
                    | CustomIcdAcn comFile ->
                        match getCustmStgFileNames comFile with
                        | Some(stgFile, outFile)  ->
                            GenerateAcnIcd.DoWork r  acnDeps stgFile None outFile
                        | None  -> ()
                    | AdaUses   -> DAstUtilFunctions.AdaUses r
                    | ACND      -> GenerateFiles.EmitDefaultACNGrammar r outDir
                    | Version   -> printVersion () //Antlr.VersionInformation.printGitVersion()
                    | Debug     -> RangeSets.debug ()
                    | _ -> ())
        
        TL "GenerateCustomStgCode" generateCustomStgCode

        cliArgs |>
            List.filter (fun a -> match a with | Generate_Test_Grammar    -> true | _  -> false) |>
            Seq.iter(fun _ -> GrammarGenerator.generateGrammars outDir)
        
        if logExecutionTime then
            TL_report ()


        0
    with
        | :? Argu.ArguParseException as ex ->
            match argv.Length = 1 && (argv.[0] = "-v" || argv.[0] = "--version") with
            | true ->
                //Antlr.VersionInformation.printGitVersion ()
                printVersion ()
                0
            | false ->
                Console.Error.WriteLine(ex.Message)
                1
        | UserException msg            ->
            Console.Error.WriteLine(msg)
            2
        | :? Antlr.Asn1.asn1Parser.SyntaxErrorException as ex            ->
            Console.Error.WriteLine(ex.Message)
            2
        | SemanticError (loc,msg)            ->
            Console.Error.WriteLine(AntlrParse.formatSemanticError loc msg)
            3
        | ex            ->
            Console.Error.WriteLine(ex.Message)
            Console.Error.WriteLine( ex.StackTrace)
            4


[<EntryPoint>]
let main argv =
    main0 argv

// For more information see https://aka.ms/fsharp-console-apps

open FSharp.Collections.ParallelSeq
open Argu
open System
open System.IO
open ShellProcess

type CliArguments =
    | [<Unique; AltCommandLine("-ac")>]     Asn1scc_Location of asn1sccdll:string
    | [<Unique; AltCommandLine("-tcd")>]    Test_Cases_Dir of dir:string
    | [<Unique; AltCommandLine("-wd")>]     Work_Dir of dir:string
    | [<Unique; AltCommandLine("-t")>]      Test_Case of test_asn1_file:string
    | [<Unique; AltCommandLine("-l")>]      Language of lang_id:string
    | [<Unique; AltCommandLine("-s")>]      Slim of enable:bool
    | [<Unique; AltCommandLine("-ws")>]     Word_Size of int
    | [<Unique; AltCommandLine("-p")>]      Parallel of int 
    | [<Unique; AltCommandLine("-ig")>]     Init_Globals
    | [<Unique; AltCommandLine("-acnv2")>]  Acn_V2
    | [<Unique>]                            Shard of shard:string
    | [<Unique>]                            Spark of mode:string
    | [<Unique>]                            List
    | [<Unique>]                            Json of file:string
    | [<Unique>]                            Timings of file:string
    | [<Unique>]                            Ada_Assertions
with
    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | Asn1scc_Location _ -> "specify the location of the asn1scc.dll"
            | Test_Cases_Dir _   -> "specify the directory that contains the test case files"
            | Work_Dir       _   -> "specify the working directory"
            | Test_Case      _   -> ""
            | Language       _   -> "c, Ada, Scala or python"
            | Slim           _   -> ""
            | Word_Size      _   -> "8 or 4"
            | Parallel       _   -> ""
            | Init_Globals       -> "generate const globals for types initialization. Applicable only to C."
            | Acn_V2             -> "use ACN v2 deferred patching mode (--acn-v2 flag to asn1scc). Applicable to C and Ada."
            | Shard _            -> "k/N: run only the k-th of N shards of the selected test cases (k = 1..N, round robin over the ordered list)"
            | Spark _            -> "only | exclude: keep only / drop the Ada test cases of files marked RUN_SPARK"
            | List               -> "print the selected test cases (one id per line) without running them"
            | Json _             -> "write the result and duration of every test case to this JSON file"
            | Timings _          -> "JSON {\"l=<lang> ws=<n> slim=<b> ig=<b> acnv2=<b>[ gnata=true]\": {<id>: seconds}}: --shard balances the shards by these durations (longest first) and the cases run longest first"
            | Ada_Assertions     -> "Ada only: build the automatic tests with -gnata (Pre / Post / Assert / Assume / Loop_Invariant checked at run time), warnings as errors; no line gate, no SPARK proof. KNOWN_FAILURE mode gnata"

let checkArguement arg =
    match arg with
    | Test_Cases_Dir _   -> ()
    | Work_Dir       _   -> ()
    | Test_Case      _   -> ()
    | Language       _   -> ()
    | Slim           _   -> ()
    | Word_Size      _   -> ()
    | Parallel       _   -> ()
    | Asn1scc_Location _ -> ()
    | Init_Globals       -> ()
    | Acn_V2             -> ()
    | Shard _            -> ()
    | Spark _            -> ()
    | List               -> ()
    | Json _             -> ()
    | Timings _          -> ()
    | Ada_Assertions     -> ()

let StrJoin str listItems =
    if Seq.isEmpty listItems then 
        ""
    else
        listItems |> Seq.map(fun x -> x.ToString()) |> Seq.reduce(fun agr el -> agr + str + el.ToString())

type Test_Case =
    | SuccessLine of    (string*string)
    | ErrorLine of      (string*string*string)
    | SuccessFile of    (string*string)
    | ErrorFile of      (string*string*string)
    with    
        member this.asn1 =
            match this with
            | SuccessLine (a,_)     -> a
            | ErrorLine   (a,_,_)   -> a
            | SuccessFile (a,_)     -> a
            | ErrorFile   (a,_,_)   -> a
        member this.acn =
            match this with
            | SuccessLine (_,a)     -> a
            | ErrorLine   (_,a,_)   -> a
            | SuccessFile (_,a)     -> a
            | ErrorFile   (_,a,_)   -> a
        member this.sAsn1 =
            let p = this.asn1.Split (Path.DirectorySeparatorChar)
            p[p.Length - 2 ..] |> StrJoin (Path.DirectorySeparatorChar.ToString())

/// A test case and its id "<folder>/<file>.asn1#<n>" (n = position of the directive in its file), unique within a
/// configuration; used by --list, --json and the sharded CI runs.
type IdentifiedTestCase = {
    id : string
    tc : Test_Case
}





let collectTestAsn1Files (test_cases_dir:string) =
    let allfiles = 
        Directory.GetFiles(test_cases_dir, "*.asn1", SearchOption.AllDirectories) |>
        Seq.map(fun s -> Path.GetFullPath s) |> 
        Seq.toList |>
        // a fixed order: --shard k/N assigns the cases by their position in this list, and the CI jobs run on
        // different machines, whose directory listings come in different orders
        List.sortWith (fun a b -> String.CompareOrdinal(a, b))
    
    let parseAsn1File (asn1File:String) =
            File.ReadAllLines(asn1File) |> 
            Seq.toList |>
            List.choose(fun l -> 
                let folder = Path.GetDirectoryName asn1File
                if   l.StartsWith("--TCLS") then (Some (SuccessLine (asn1File, (l.Split "--TCLS")[1] ) ))
                elif   l.StartsWith("--TCFS") then (Some (SuccessFile (asn1File, Path.Combine(folder, ((l.Split "--TCFS")[1]).Trim() )) ))
                elif l.StartsWith("--TCLFC") then 
                    let rest = ((l.Split "--TCLFC")[1]).Trim()
                    let arr = rest.Split("$$$")
                    (Some (ErrorLine (asn1File, arr[0], arr[1].Trim()) ))
                elif l.StartsWith("--TCFFC") then 
                    let rest = ((l.Split "--TCFFC")[1]).Trim()
                    let arr = rest.Split("$$$")
                    (Some (ErrorFile (asn1File, Path.Combine(folder, arr[0].Trim()), arr[1].Trim()) ))
                else None)

    let test_cases =
        allfiles |> List.collect (fun f ->
            parseAsn1File f |> List.mapi (fun i t -> {id = sprintf "%s#%d" (t.sAsn1.Replace('\\', '/')) (i + 1); tc = t}))
    test_cases
    //allfiles |> Seq.iter (fun z -> printfn "%s" z)
    


// First-line markers restricting a test file (same rules in v4Tests/scripts/runTests.py):
// ACNV2_ONLY runs the file only with -acnv2, C_ONLY only for the C backend,
// C_ADA_ONLY only for C and Ada (not the experimental backends),
// ADA_BITSTRING_ALIGNMENT only for Ada (with -adaBitStringAlignment, see extraFlags).
let isTestSelected (t:Test_Case) (lang:string) (enableAcnV2:bool) =
    let markers = File.ReadLines t.asn1 |> Seq.tryHead |> Option.defaultValue ""
    (enableAcnV2 || not (markers.Contains "ACNV2_ONLY")) && (lang = "c" || not (markers.Contains "C_ONLY")) && (lang = "c" || lang = "Ada" || not (markers.Contains "C_ADA_ONLY")) && (lang = "Ada" || not (markers.Contains "ADA_BITSTRING_ALIGNMENT"))

// Compiler options requested by first-line markers (same rules in runTests.py):
// ADA_BITSTRING_ALIGNMENT adds -adaBitStringAlignment to the Ada runs.
let extraFlags (t:Test_Case) (lang:string) =
    let markers = File.ReadLines t.asn1 |> Seq.tryHead |> Option.defaultValue ""
    match lang = "Ada" && markers.Contains "ADA_BITSTRING_ALIGNMENT" with
    | true  -> "-adaBitStringAlignment"
    | false -> ""

// KNOWN_FAILURE(<lang>[,<mode>...]) on the first line (same rules in runTests.py): the test cases of the file are
// known to fail in the configurations it names; every mode must match (legacy, acn-v2, slim, ig, ws4, ws8, gnata). The
// cases still run: a failure is reported as a known failure (counted OK, listed in the CI summary), a pass fails the
// case, so that the marker is removed once the defect is fixed. Returns the matching marker text.
// gnata: only in a --ada-assertions run (a marker without it also matches that run).
let knownFailureMarker (t:Test_Case) (lang:string, ws:int, slim:bool, enableIG:bool, enableAcnV2:bool) (assertions:bool) =
    let markers = File.ReadLines t.asn1 |> Seq.tryHead |> Option.defaultValue ""
    let modeMatches (m:string) =
        match m with
        | "legacy" -> not enableAcnV2
        | "acn-v2" -> enableAcnV2
        | "slim"   -> slim
        | "ig"     -> enableIG
        | "ws4"    -> ws = 4
        | "ws8"    -> ws = 8
        | "gnata"  -> assertions
        | _        -> failwithf "%s: unknown mode '%s' in KNOWN_FAILURE (legacy, acn-v2, slim, ig, ws4, ws8, gnata)" t.asn1 m
    System.Text.RegularExpressions.Regex.Matches(markers, @"KNOWN_FAILURE\(([^)]*)\)")
    |> Seq.tryPick (fun m ->
        match m.Groups[1].Value.Split(',') |> Array.map (fun s -> s.Trim()) |> Array.filter (fun s -> s <> "") |> List.ofArray with
        | l :: modes when l = lang && List.forall modeMatches modes -> Some m.Value
        | _ -> None)

// ATC_SKIPS(<n>) or ATC_SKIPS(<lang>=<n>[,<lang>=<n>...]) on the first line (same rules in runTests.py and
// step09/try_pusc_group.py): the number of guarded checks the automatic tests skip (coverage cycle 15h: the executable
// prints "Guarded checks skipped (counted as passed): <n>" as its last line when it has guarded checks), 0 when the
// marker or the language is absent; a run that prints another number fails (George, Q5 = A+).
let atcSkipLine = "Guarded checks skipped (counted as passed):"
let expectedSkips (t:Test_Case) (lang:string) =
    let markers = File.ReadLines t.asn1 |> Seq.tryHead |> Option.defaultValue ""
    let m = System.Text.RegularExpressions.Regex.Match(markers, @"ATC_SKIPS\(([^)]*)\)")
    match m.Success with
    | false -> 0
    | true  ->
        let body = m.Groups[1].Value.Trim()
        match System.Int32.TryParse body with
        | true, n  -> n
        | false, _ ->
            body.Split(',') |> Array.map (fun s -> s.Trim()) |> Array.filter (fun s -> s <> "") |>
            Array.tryPick (fun tok ->
                match tok.Split('=') |> Array.map (fun s -> s.Trim()) with
                | [| l; n |] ->
                    match System.Int32.TryParse n with
                    | true, v  -> if l = lang then Some v else None
                    | false, _ -> failwithf "%s: bad ATC_SKIPS entry '%s' (<n> or <lang>=<n>, ...)" t.asn1 tok
                | _ -> failwithf "%s: bad ATC_SKIPS entry '%s' (<n> or <lang>=<n>, ...)" t.asn1 tok) |>
            Option.defaultValue 0
let printedSkips (output:string) =
    let ms = System.Text.RegularExpressions.Regex.Matches(output, System.Text.RegularExpressions.Regex.Escape atcSkipLine + @"\s*(\d+)")
    match ms.Count with
    | 0 -> 0
    | n -> int ms[n - 1].Groups[1].Value

// <name>.helpers/ next to <name>.asn1: files copied into the work directory of
// each test case of that file (e.g. user-provided mapping functions).
let copyHelpers (asn1FileName:string) workDir =
    let helpersDir = Path.Combine(Path.GetDirectoryName asn1FileName, Path.GetFileNameWithoutExtension asn1FileName + ".helpers")
    if Directory.Exists helpersDir then
        Directory.GetFiles helpersDir |> Seq.iter (fun f -> File.Copy(f, Path.Combine(workDir, Path.GetFileName f)))

let emptyFolder (workDir) =
    let di = DirectoryInfo(workDir)
    di.GetFiles() |> Seq.iter (fun f -> f.Delete())
    di.GetDirectories() |> Seq.iter (fun f -> f.Delete true)

let prepareFolderAndFiles workDir  (t:Test_Case) =
    let createFileContent = 
        sprintf """-- Auto generated file
TEST-CASE DEFINITIONS ::= BEGIN

	%s
END
""" 
    let asn1FileName, acnContent =
        match t with
        | SuccessLine (a,c)     -> a, (createFileContent c)
        | ErrorLine   (a,c,_)   -> a, (createFileContent c)
        | SuccessFile (a,c)     -> a, File.ReadAllText c
        | ErrorFile   (a,c,_)   -> a, File.ReadAllText c
      
    //printfn "%s" workDir
    emptyFolder workDir
    File.Copy(asn1FileName, Path.Combine(workDir, "sample1.asn1"))
    copyHelpers asn1FileName workDir
    File.WriteAllText(Path.Combine(workDir, "sample1.acn"), acnContent)
    
/// The SPARK check of a RUN_SPARK test case (coverage step 10c, q/issues.md Issue 45): it passes only when
/// gnatprove proves every check (the Unproved column of the Total row in gnatprove.out is ".") and prints no
/// message (high / medium / low / warning; warnings are errors, as in the -gnatwe compilation). Returns the problems.
let sparkProblems (workDir:string) (sparkLog:string list) : string list =
    let message = System.Text.RegularExpressions.Regex(@"(^|: )\s*(high|medium|low|warning): ")
    let messages = sparkLog |> List.filter (fun l -> message.IsMatch l || l.Contains "might fail, cannot prove")
    let summary = Path.Combine(workDir, "obj_x86", "gnatprove", "gnatprove.out")
    let unproved =
        match File.Exists summary with
        | false -> ["no " + summary]
        | true  ->
            match File.ReadLines summary |> Seq.tryFind (fun l -> l.StartsWith "Total") with
            | None       -> ["no Total row in " + summary]
            | Some total ->
                match System.Text.RegularExpressions.Regex.Split(total.Trim(), @"\s{2,}") |> Array.last with
                | "." -> []
                | n   -> [sprintf "unproved checks: %s (%s)" n summary]
    messages @ unproved

/// --ada-assertions (q/issues.md Issue 115): the gprbuild calls of the generated Makefile get -gnata (contracts and
/// assertions checked at run time) after their own compiler switches, which include -gnatwe -gnatwa: with assertions
/// enabled GNAT also analyses the assertion code itself, and a warning about it ("condition is always True" on a loop
/// invariant that repeats the loop condition, "check will fail at run time" in an empty loop) fails the case
/// (q/issues.md Issue 479: the templates state a range as a membership test, X in A .. B).
/// What GNAT prints for a failed Pre / Post / Assert / Assume / Loop_Invariant (the exception name, also in the
/// harness's sweep reports): a KNOWN_FAILURE(...,gnata) marker accepts only a failure that shows it.
let assertionFailureText = "ADA.ASSERTIONS.ASSERTION_ERROR"

/// The tag a failure message carries when the test executable ran and failed a run-time contract
/// (--ada-assertions); a KNOWN_FAILURE(...,gnata) marker accepts only such a failure.
let runTimeAssertionTag = "[--ada-assertions: the test executable ran and failed a run-time contract]"

/// --ada-assertions: the run of the test executable writes its output (stdout and stderr) to this file in its
/// directory, then prints it (addAdaAssertionSwitches): the file exists only when the build succeeded and the
/// executable ran, and it holds nothing of the build.
let gnataRunLog = "mainprogram-gnata.log"

/// The run-time contract failures the test executable printed (lines with "raised ADA.ASSERTIONS.ASSERTION_ERROR":
/// an exception out of a test, or a sweep report); [] when it did not run.
let runTimeAssertionLines (runLog:string) =
    match File.Exists runLog with
    | false -> []
    | true  ->
        File.ReadAllLines runLog
        |> Array.filter (fun l -> l.Contains ("raised " + assertionFailureText))
        |> Array.truncate 5 |> Array.toList

let addAdaAssertionSwitches (workDir:string) : string option =
    let makefile = Path.Combine(workDir, "Makefile")
    let switches = " -gnata"
    // the run of the tests: its own output file, so that a known failure can be told from a build failure
    let runLine = System.Text.RegularExpressions.Regex(@"^\t(cd \S+ ; \./mainprogram)\s*$")
    let rewrite (l:string) =
        match l.StartsWith "\tgprbuild" && l.Contains " -cargs ", runLine.Match l with
        | false, m when m.Success ->
            sprintf "\t%s > %s 2>&1 ; rc=$$? ; cat %s ; exit $$rc" m.Groups[1].Value gnataRunLog gnataRunLog
        | false, _ -> l
        | true, _  ->
            match l.IndexOf " -largs" with
            | -1 -> l + switches
            | i  -> l.Substring(0, i) + switches + l.Substring i
    try
        File.WriteAllLines(makefile, File.ReadAllLines makefile |> Array.map rewrite)
        None
    with ex -> Some (sprintf "--ada-assertions: cannot add the switches to %s: %s" makefile ex.Message)

let executeTestCase asn1sccdll workDir  (t:Test_Case) (lang:string, ws:int, slim:bool, enableIG:bool, enableAcnV2:bool) (assertions:bool) =
    let wsa = if ws=8 then "-fpWordSize 8 -wordSize 8" else "-fpWordSize 4 -wordSize 4"
    let slima = if slim then "-slim" else ""
    let ig = if enableIG then "-ig" else ""
    let acnV2 = if enableAcnV2 then "--acn-v2" else ""
    let extra = extraFlags t lang
    let target = 
        if lang = "Ada" && ws = 4 then 
            " -t msp430 "
        else
            ""
    
    let cmd = $"%s{asn1sccdll} -%s{lang} -x ast.xml -uPER -ACN %s{ig} %s{acnV2} %s{extra} -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -atc  %s{slima} %s{wsa} %s{target} sample1.asn1 sample1.acn"
    //let cmd = sprintf "%s -%s -x ast.xml -uPER -ACN -ig -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -atc  %s %s %s sample1.asn1 sample1.acn" asn1sccdll lang slima wsa target
    prepareFolderAndFiles workDir t
    //ShellProcess.printInfo "\nwordDir is:%s\n%s\n\n" workDir cmd
    let res = executeProcess workDir "dotnet" cmd

    let checkErrMsg expErrMsg (res:ProcessResult) =
        match res.ExitCode with
        | 0     -> 
            markError "test case %s expected to fail but passed!\n%s" t.asn1 cmd
        | _  when expErrMsg <> res.StdErr -> markError "test case %s failed.Expected error messager was\n'%s'\ngot\n'%s'\n%s" t.asn1 expErrMsg res.StdErr cmd
        | _     -> markSuccess "asn1scc failed with the expected error message!" 

    let invokeMake (t:Test_Case) : TestCaseResult=
        let asn1Lines = File.ReadAllLines t.asn1
        let bNoAtc = asn1Lines |> Seq.exists(fun l -> l.Contains "NO_AUTOMATIC_TEST_CASES")
        if res.ExitCode <> 0 then
            // a directive that must pass needs a compiler that succeeded (as runTests.py checks), checked before any
            // build / test step of any language: files written before a late failure (e.g. an export step) would
            // otherwise build and pass; with --ada-assertions they also lack the -gnata switches (i115c review)
            markError "asn1scc failed (exit code %d)\n%s\n%s" res.ExitCode res.StdErr cmd
        elif lang = "python" then
            if bNoAtc then
                markSuccess "Python code generation OK (no automatic test cases)"
            else
                let pytestRes = executeBashScript workDir "uvx --python 3.11 pytest"
                if pytestRes.ExitCode <> 0 && pytestRes.ExitCode <> 5 then
                    markError "pytest failed.\n%s\n%s\n%s" pytestRes.StdOut pytestRes.StdErr cmd
                else
                    markSuccess "pytest OK"
        else
            // NOCOVERAGE (first line, as in runTests.py) skips only the line gate on the .gcov file:
            // the coverage target still runs the automatic tests, and RUN_SPARK still proves.
            // --ada-assertions: no line gate (with -gnata the raise branch of every Pre / Post line counts as a line
            // that never ran) and no SPARK proof (both belong to the normal legs)
            let bCheckLineCoverage = not assertions && not ((asn1Lines |> Seq.tryHead |> Option.defaultValue "").Contains "NOCOVERAGE")
            // the RUN_SPARK proof runs in the legs without -slim (the Ada -slim leg compiles and runs the tests only)
            let bRunSpark = (lang = "Ada") && not slim && not assertions && asn1Lines |> Seq.exists(fun l -> l.Contains "RUN_SPARK")
            let ada_target =
                if ws = 4 then
                    "obj_msp430"
                else
                    "obj_x86"

            let coverageFile = Path.Combine(workDir, (if lang = "c" then "sample1.c.gcov" else (ada_target + "/debug/test_case.adb.gcov")))
            let covLinesToIgnore = ["}";"default:";"break;";"end";"declare"] |> Set.ofList

            // GNAT_STYLE: the tests keep the style checks of GNAT (79 columns, casing, ...), which the Makefile switches off
            let makeCommand =
                sprintf "make%s%s" (if bNoAtc then "" else " coverage") (if lang = "Ada" then " GNAT_STYLE=-gnatg" else "")
            let res =
                match (if assertions then addAdaAssertionSwitches workDir else None) with
                | Some err -> { ExitCode = -1; StdOut = ""; StdErr = err }
                | None     -> executeBashScript workDir makeCommand
            if res.ExitCode <> 0 then
                // --ada-assertions: the run-time contract failures the tests printed (a sweep reports them on stdout,
                // an exception out of a test goes to stderr); a gnata KNOWN_FAILURE marker needs one of them
                let assertionLines =
                    match assertions with
                    | false -> []
                    | true  -> runTimeAssertionLines (Path.Combine(workDir, ada_target, "debug", gnataRunLog))
                let evidence =
                    match assertionLines with
                    | [] -> ""
                    | ls -> runTimeAssertionTag + "\n" + String.concat "\n" ls + "\n"
                markError "Error code is %d\n%s%s\n%s" res.ExitCode evidence res.StdErr cmd
            elif not bNoAtc && (lang = "c" || lang = "Ada") && printedSkips res.StdOut <> expectedSkips t lang then
                markError "skipped guarded checks: %d, the file states ATC_SKIPS %d\n%s" (printedSkips res.StdOut) (expectedSkips t lang) cmd
            else
                if bNoAtc then
                    markSuccess "Make OK"
                elif lang = "Rust" then
                    // Rust coverage uses cargo build + cargo run (tarpaulin optional);
                    // no .gcov file is produced, so just verify the build/run succeeded
                    markSuccess "Cargo build and run OK"
                else
                    let restoreSrcLine (l:string) =
                        ((l.Split(':')[2..]) |> StrJoin ":").Trim()
                    let covLines =
                        match bCheckLineCoverage with
                        | false -> []
                        | true  ->
                            File.ReadAllLines coverageFile |>
                            Seq.filter(fun l -> l.Contains("###")) |>
                            Seq.filter(fun l -> not (l.Contains "COVERAGE_IGNORE")) |>
                            Seq.filter(fun l -> not (covLinesToIgnore.Contains (restoreSrcLine l))) |>
                            Seq.toList
                    let coverageText =
                        match bCheckLineCoverage, assertions with
                        | true, _      -> "Code Coverage OK"
                        | false, true  -> "tests OK with -gnata (no line gate)"
                        | false, false -> "tests OK (NOCOVERAGE: no line gate)"
                    if not (List.isEmpty covLines) then
                        markError "Code Coverage Failed. See %s\n%s\n%s" coverageFile covLines.Head cmd
                    else
                        if bRunSpark then
                            let bWindows = System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform(System.Runtime.InteropServices.OSPlatform.Windows)
                            let makeCommand = sprintf "gnatprove%s -Pasn1_x86.gpr -j0  -u test_case.adb --level=4 >sparklog.txt 2>&1" (if bWindows then ".exe" else "")
                            let res = executeBashScript workDir makeCommand
                            let sparkLogFname = Path.Combine(workDir, "sparklog.txt")
                            if res.ExitCode <> 0 then
                                markError "SPARK Failed. See %s\n%s" sparkLogFname cmd
                            else
                                match sparkProblems workDir (File.ReadLines sparkLogFname |> Seq.toList) with
                                | []       -> markSuccess "Make OK, %s and SPARK OK" coverageText
                                | problems -> markError "SPARK Failed. See %s\n%s\n%s" sparkLogFname (problems |> List.truncate 10 |> String.concat "\n") cmd
                        else
                            markSuccess "Make and %s" coverageText


        

    let ret =
        match t with
        | SuccessLine (a,c)             -> invokeMake t
        | ErrorLine   (a,c,errMsg)      -> checkErrMsg errMsg res
        | SuccessFile (a,c)             -> invokeMake t
        | ErrorFile   (a,c,errMsg)      -> checkErrMsg errMsg res
    match knownFailureMarker t (lang, ws, slim, enableIG, enableAcnV2) assertions, ret with
    | None, _                   -> ret
    // a gnata marker stands for a run-time contract failure: any other failure (generation, build) is a failure
    | Some k, Failed msg when k.Contains "gnata" && not (msg.Contains runTimeAssertionTag) ->
        markError "%s expects a run-time assertion failure (%s while the tests run), but the case failed otherwise:\n%s" k assertionFailureText msg
    | Some k, Failed msg        -> KnownFailure (sprintf "%s: %s" k msg)
    | Some k, Success _         -> markError "%s, but the test case passed: remove the marker\n%s" k cmd
    | Some _, KnownFailure _    -> ret
let dirSafeDelete dirName =
    
    let rec dirSafeDelete_aux tries dirName =
        try
            Directory.Delete (dirName,true)
        with
            | ex  ->
                if ex.Message.Contains("because it is being used by another process.") && tries > 0 then
                    System.Threading.Thread.Sleep(2000);
                    dirSafeDelete_aux (tries - 1) dirName
                else
                    raise ex;
    dirSafeDelete_aux 5 dirName

        
let executeTestCaseSync asn1sccdll workDir (assertions:bool) (i:int) (t:Test_Case) (lang:string, ws:int, slim:bool, enableIG:bool, enableAcnV2:bool) =
    let rndDir = Path.GetRandomFileName()
    let newWorkDir = Path.Combine(workDir, rndDir)
    Directory.CreateDirectory newWorkDir |> ignore
    let watch = Diagnostics.Stopwatch.StartNew()
    let ret = executeTestCase asn1sccdll newWorkDir t (lang, ws, slim, enableIG, enableAcnV2) assertions
    let seconds = watch.Elapsed.TotalSeconds
    match ret with
    | Success _      -> dirSafeDelete newWorkDir
    | KnownFailure _ -> dirSafeDelete newWorkDir
    | Failed  _      -> ()
    (i, ret, rndDir, t, lang, ws, slim, seconds)

/// Runs the test cases with at most nWorkers at a time: a worker takes the next case as soon as its case ends (the
/// earlier version ran batches of nWorkers cases and waited for the slowest case of each batch, e.g. a SPARK proof).
let executeParallel (nWorkers:int) fnc (items: 'a list) =
    let total = items.Length
    let finished = ref 0
    let results = Collections.Concurrent.ConcurrentBag<_>()
    let opts = Threading.Tasks.ParallelOptions(MaxDegreeOfParallelism = nWorkers)
    let queue = Collections.Concurrent.Partitioner.Create(items, Collections.Concurrent.EnumerablePartitionerOptions.NoBuffering)
    Threading.Tasks.Parallel.ForEach(queue, opts, fun item ->
        results.Add (fnc item)
        let n = Threading.Interlocked.Increment(&finished.contents)
        lock finished (fun () -> printInfo "Progress %d/%d\n" n total)) |> ignore
    results |> Seq.toList

/// One entry of the --json file.
type CaseResult = {
    id : string
    lang : string
    ws : int
    slim : bool
    ig : bool
    acnv2 : bool
    gnata : bool
    ok : bool
    seconds : float
    workDir : string
    message : string
}

let main0 argv =
    
    let parser = ArgumentParser.Create<CliArguments>(programName = "asn1scc.exe")
    try
        let parserResults = parser.Parse argv
        let cliArgs = parserResults.GetAllResults()
        cliArgs |> Seq.iter checkArguement 



        let workDir = 
            Path.GetFullPath(
                parserResults.GetResult(<@Work_Dir@>, defaultValue = "work_dir"))

        let asn1sccdll =
            Path.GetFullPath(
                parserResults.GetResult(<@Asn1scc_Location@>, defaultValue = "../asn1scc/bin/Debug/net10.0/asn1scc.dll"))

        let word_sizes =
            match parserResults.Contains <@ Word_Size @> with
            | false -> 8
            | true  -> parserResults.GetResult(<@ Word_Size @>)
            
        let test_cases_dir = 
            parserResults.GetResult(<@Test_Cases_Dir@>, defaultValue = (if word_sizes = 8 then "test-cases" else "test-cases-32"))

    

        let threadPoolSize = 
            match parserResults.Contains <@ Parallel @> with
            | true -> parserResults.GetResult(<@ Parallel @>)
            | false -> 1
        
        let all_tests = collectTestAsn1Files test_cases_dir

        let tc = 
            match parserResults.TryGetResult(<@Test_Case@>) with
            | None -> None
            | Some tc -> Some (Path.GetFullPath tc)


        let languages =
            match parserResults.Contains <@ Language @> with
            | false -> ["c"; "Ada"; "Scala"]
            | true  -> [parserResults.GetResult(<@ Language @>)]


        let slim_modes =
            match parserResults.Contains <@ Slim @> with
            | false -> [true; false]
            | true  -> [parserResults.GetResult(<@ Slim @>)]
        let enableIG = parserResults.Contains <@ Init_Globals @>
        let enableAcnV2 = parserResults.Contains <@ Acn_V2 @>
        let assertions = parserResults.Contains <@ Ada_Assertions @>
        if assertions && languages <> ["Ada"] then failwith "--ada-assertions needs -l Ada"
        if assertions && parserResults.TryGetResult(<@ Spark @>) = Some "only" then
            failwith "--ada-assertions runs no SPARK proof: it cannot be combined with --spark only"

        let asn1sccModes =
            seq {
                for l in languages do
                    for ws in [word_sizes] do
                        for sm in slim_modes do
                            if not sm || l = "c" || l = "Ada" then   // slim mode: C and Ada
                                yield (l,ws,sm, enableIG, enableAcnV2)
            } |> Seq.toList
        let isSparkFile (t:Test_Case) = File.ReadLines t.asn1 |> Seq.exists (fun l -> l.Contains "RUN_SPARK")
        let sparkFilter =
            match parserResults.TryGetResult(<@ Spark @>) with
            | None           -> fun _ -> true
            | Some "only"    -> fun (t, lang) -> lang = "Ada" && isSparkFile t
            | Some "exclude" -> fun (t, lang) -> not (lang = "Ada" && isSparkFile t)
            | Some m         -> failwithf "--spark expects only or exclude, got %s" m
        let shard =
            match parserResults.TryGetResult(<@ Shard @>) with
            | None   -> None
            | Some s ->
                match s.Split '/' |> Array.map Int32.TryParse with
                | [|(true, k); (true, n)|] when 1 <= k && k <= n -> Some (k, n)
                | _ -> failwithf "--shard expects k/N with 1 <= k <= N, got %s" s
        // measured duration of each case of this configuration (unknown cases: the median of the known ones)
        let legKey (lang:string, ws:int, slim:bool, ig:bool, acnV2:bool) =
            sprintf "l=%s ws=%d slim=%b ig=%b acnv2=%b%s" lang ws slim ig acnV2 (if assertions then " gnata=true" else "")
        let timings : Map<string, Map<string, float>> =
            match parserResults.TryGetResult(<@ Timings @>) with
            | None       -> Map.empty
            | Some fname ->
                Text.Json.JsonSerializer.Deserialize<Collections.Generic.Dictionary<string, Collections.Generic.Dictionary<string, float>>>(File.ReadAllText fname)
                |> Seq.map (fun kv -> kv.Key, (kv.Value |> Seq.map (fun x -> x.Key, x.Value) |> Map.ofSeq)) |> Map.ofSeq
        let weight (itc:IdentifiedTestCase, m) =
            match timings.TryFind (legKey m) with
            | None    -> 1.0
            | Some ts ->
                match ts.TryFind itc.id with
                | Some w -> w
                | None   -> ts |> Seq.map (fun kv -> kv.Value) |> Seq.sort |> Seq.toArray |> fun a -> if a.Length = 0 then 1.0 else a[a.Length / 2]
        /// Longest processing time first: each case (heaviest first) goes to the least loaded shard. With no timings
        /// every weight is 1 and this is round robin over the ordered list.
        let assignShards n (cases: (int * float) list) =
            let loads = Array.zeroCreate<float> n
            cases |> List.sortBy (fun (i, w) -> (-w, i)) |> List.map (fun (i, w) ->
                let s = loads |> Array.mapi (fun j l -> (l, j)) |> Array.min |> snd
                loads[s] <- loads[s] + w
                (i, s)) |> Map.ofList

        let asn1sccInvoications =
            seq {
                for itc in all_tests do
                    for (lang, _, _, _, acnV2) as m in asn1sccModes do
                        if isTestSelected itc.tc lang acnV2 then
                            yield (itc, m)
            } |> Seq.toList

        //asn1sccInvoications |>
        let results0 = 
            asn1sccInvoications |>
            List.filter(fun (itc,_) -> match tc with None -> true | Some s -> itc.tc.asn1.EndsWith s) |>
            List.filter(fun (itc, (lang, _, _, _, _)) -> sparkFilter (itc.tc, lang)) |>
            fun selected ->
                match shard with
                | None        -> selected
                | Some (k, n) ->
                    let shardOf = selected |> List.mapi (fun i c -> (i, weight c)) |> assignShards n
                    selected |> List.indexed |> List.filter (fun (i, _) -> shardOf[i] = k - 1) |> List.map snd
            |>
            List.mapi(fun i (itc,b) -> (i,itc, b)) 
        // with timings the longest cases start first, so that the workers finish together
        let executionOrder =
            match timings.IsEmpty with
            | true  -> results0
            | false -> results0 |> List.sortBy (fun (i, itc, m) -> (-(weight (itc, m)), i))

        match parserResults.Contains <@ List @> with
        | true ->
            results0 |> List.iter (fun (_, itc, (lang, ws, slim, ig, acnV2)) ->
                printfn "%s\tl=%s\tws=%d\tslim=%b\tig=%b\tacnv2=%b%s" itc.id lang ws slim ig acnV2 (if assertions then "\tgnata=true" else ""))
            0
        | false ->

        let ids = results0 |> List.map (fun (i, itc, _) -> (i, itc.id)) |> Map.ofList
        let results =
            match threadPoolSize > 1 with 
            | true ->
                executionOrder |>
                executeParallel threadPoolSize (fun (i,itc, m) -> executeTestCaseSync asn1sccdll workDir assertions i itc.tc m) |>
                List.sortBy (fun (i, _, _, _, _, _, _, _) -> i)
            | false  ->
                results0 |> List.map (fun (i,itc, m) -> executeTestCaseSync asn1sccdll workDir assertions i itc.tc m) |>
                List.sortBy (fun (i, _, _, _, _, _, _, _) -> i)


        let errors = 
            results |> List.filter (fun (i, ret, _, _, _, _, _, _) ->  match ret with Failed _ -> true | Success _ | KnownFailure _ -> false)
        let sucRes = results |> List.filter (fun (i, ret, _, _, _, _, _, _) ->  match ret with Failed _ -> false | Success _ | KnownFailure _ -> true)

        sucRes |>
        List.iter (fun (i, ret, rndDir, t, lang, ws, slim, _) ->
            printInfo "%s, l=%s, ws=%d, slim=%b, wd=%s, acn=%s --> " t.sAsn1 lang ws slim rndDir (t.acn.Trim())
            match ret with
            | KnownFailure msg -> printSuccess "OK (known failure: %s)\n" (msg.Split('\n')[0])
            | Success _ | Failed _ -> printSuccess "OK\n"
        )
        errors |>
        List.iter (fun (i, ret, rndDir, t, lang, ws, slim, _) ->
            printInfo "%s, l=%s, ws=%d, slim=%b, wd=%s, acn=%s --> " t.sAsn1 lang ws slim rndDir (t.acn.Trim())
            match ret with
            | Failed errMsg ->
                printError "Failed\n%s\n" errMsg
            | Success _ | KnownFailure _ -> ()
        )

        match parserResults.TryGetResult(<@ Json @>) with
        | None       -> ()
        | Some fname ->
            let entries =
                results |> List.map (fun (i, ret, rndDir, _, lang, ws, slim, seconds) ->
                    // a known failure is OK, its message starts with "KNOWN_FAILURE(" (ciPlan.py lists them apart)
                    let ok, message =
                        match ret with
                        | Success _        -> true, ""
                        | KnownFailure m   -> true, m
                        | Failed m         -> false, m
                    { id = ids[i]; lang = lang; ws = ws; slim = slim; ig = enableIG; acnv2 = enableAcnV2; gnata = assertions
                      ok = ok; seconds = Math.Round(seconds, 1); workDir = (if ok then "" else Path.Combine(workDir, rndDir))
                      message = message })
            File.WriteAllText(fname, Text.Json.JsonSerializer.Serialize(entries, Text.Json.JsonSerializerOptions(WriteIndented = true)))

        (if errors.IsEmpty then 0 else 1)
    with
        | :? Argu.ArguParseException as ex -> 
            Console.Error.WriteLine(ex.Message)
            1    
        | ex            ->
            Console.Error.WriteLine(ex.Message)
            Console.Error.WriteLine( ex.StackTrace)
            4

[<EntryPoint>]
let main argv = 
    main0 argv
    
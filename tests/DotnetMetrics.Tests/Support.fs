module DotnetMetrics.Tests.Support

open System.IO
open Fuchu
open DotnetMetrics

let fixtureSpan (lines: LineRange) endColumn =
    { SourceSpan.Start = { SourcePosition.Line = lines.FromLine; SourcePosition.Column = 1 }
      SourceSpan.End = { SourcePosition.Line = lines.ToLine; SourcePosition.Column = endColumn } }

/// Assertions on Fuchu's: Assert.Equal for equality, failtestf for the rest.
/// Arguments run actual, then expected, then what the check is about.
module Check =
    let equal (actual: 'a) (expected: 'a) message = Assert.Equal (message, expected, actual)
    let isTrue condition message = if not condition then failtestf "%s: expected true" message
    let isFalse condition message = if condition then failtestf "%s: expected false" message
    let isNone (value: 'a option) message = if value.IsSome then failtestf "%s: expected None, was %A" message value
    let isEmpty (xs: 'a seq) message = if not (Seq.isEmpty xs) then failtestf "%s: expected empty, was %A" message (List.ofSeq xs)
    let isNonEmpty (xs: 'a seq) message = if Seq.isEmpty xs then failtestf "%s: expected something" message
    let contains (xs: 'a seq) (x: 'a) message = if not (Seq.contains x xs) then failtestf "%s: %A not in %A" message x (List.ofSeq xs)
    let containsAll (xs: 'a seq) (ys: 'a seq) message = for y in ys do contains xs y message
    let allEqual (xs: 'a seq) (x: 'a) message = for actual in xs do equal actual x message
    let isLessThan (a: 'a) (b: 'a) message = if not (a < b) then failtestf "%s: expected %A < %A" message a b
    let isGreaterThan (a: 'a) (b: 'a) message = if not (a > b) then failtestf "%s: expected %A > %A" message a b
    let stringContains (s: string) (part: string) message = if not (s.Contains part) then failtestf "%s: %A does not contain %A" message s part
    let stringStarts (s: string) (prefix: string) message = if not (s.StartsWith prefix) then failtestf "%s: %A does not start with %A" message s prefix
    let throws (f: unit -> unit) message =
        let threw = try f (); false with _ -> true
        if not threw then failtestf "%s: expected an exception" message

let unitNamed name (file: FileData<_>) =
    file.Functions |> List.find (fun f -> f.SimpleName = name)

/// The rules a file's lints break, in the order found.
let ruleNames (file: FileData<_>) = file.Lints |> List.map _.Rule.Key

/// Limits with one threshold of one rule set.
let limit rule key (value: float) : ThresholdOverrides = Map [ rule, Map [ key, value ] ]

/// The files analyzed with the given test run files, path and text.
let withRuns files runs = Core.analyzeFiles files { Core.defaultOptions with TestRuns = runs }

let csharp (source: string) = Core.analyzeSource "Sample.cs" source
let fsharp (source: string) = Core.analyzeSource "Sample.fs" source

/// One test's result as `dotnet test --logger trx` writes it.
type TrxResult =
    { Class: string
      /// TestMethod/@name.
      Method: string
      /// UnitTest/@name, written only where given.
      Name: string option
      Outcome: string
      Duration: string
      Start: string }

/// A run file of results.
let runFile (results: TrxResult list) =
    let tests =
        results
        |> List.mapi (fun i r ->
            let name = r.Name |> Option.map (fun n -> $"name=\"{n}\" ") |> Option.defaultValue ""
            $"<UnitTest {name}id=\"{i}\"><TestMethod className=\"{r.Class}\" name=\"{r.Method}\" /></UnitTest>")
        |> String.concat ""
    let rows =
        results
        |> List.mapi (fun i r -> $"<UnitTestResult testId=\"{i}\" outcome=\"{r.Outcome}\" duration=\"{r.Duration}\" startTime=\"{r.Start}\" />")
        |> String.concat ""
    $"<TestRun xmlns=\"http://microsoft.com/schemas/VisualStudio/TeamTest/2010\"><TestDefinitions>{tests}</TestDefinitions><Results>{rows}</Results></TestRun>"

/// A temporary directory with the given files, removed when disposed.
/// AllowNullLiteral because Fuchu's test builder null-checks what `use` binds.
[<AllowNullLiteral>]
type TempTree (files: (string * string) list) =
    let root = Path.Combine (Path.GetTempPath (), "dotnet-metrics-" + string (System.Guid.NewGuid ()))
    do
        for rel, text in files do
            let path = Path.Combine (root, rel)
            Directory.CreateDirectory (Path.GetDirectoryName path) |> ignore
            File.WriteAllText (path, text)
    member _.Root = root
    interface System.IDisposable with
        member _.Dispose () =
            // Windows won't delete read-only files, git writes its objects read-only,
            // and a recursive delete there fails on a junction
            let rec clear (dir: DirectoryInfo) =
                for entry in dir.EnumerateFileSystemInfos () do
                    if entry.Attributes.HasFlag FileAttributes.ReparsePoint then entry.Delete ()
                    else
                        entry.Attributes <- FileAttributes.Normal
                        match entry with
                        | :? DirectoryInfo as sub -> clear sub
                        | _ -> ()
            if Directory.Exists root then
                clear (DirectoryInfo root)
                Directory.Delete (root, true)

/// A directory link at `link` to `target`. Windows makes a junction, which
/// unlike a symlink needs neither admin rights nor Developer Mode.
let linkDirectory (link: string) (target: string) =
    if System.OperatingSystem.IsWindows () then
        let target = Path.GetFullPath (target, Path.GetDirectoryName link)
        let info = System.Diagnostics.ProcessStartInfo ("cmd", $"/c mklink /J \"{link}\" \"{target}\"", RedirectStandardOutput = true)
        use p = System.Diagnostics.Process.Start info
        p.WaitForExit ()
        if p.ExitCode <> 0 then failtestf "mklink /J %s failed" link
    else
        Directory.CreateSymbolicLink (link, target) |> ignore

/// A file at `path` that can't be read until disposed: a dangling symlink, or
/// on Windows, where symlinks need privileges, a file held open exclusively.
let unreadableFile (path: string) : System.IDisposable =
    if System.OperatingSystem.IsWindows () then
        new FileStream (path, FileMode.Create, FileAccess.ReadWrite, FileShare.None)
    else
        File.CreateSymbolicLink (path, path + ".missing") |> ignore
        { new System.IDisposable with member _.Dispose () = () }

/// The test case with this id.
let caseNamed (r: AnalysisResult) (id: string) = r.Tests.Cases |> List.find (fun c -> c.Id = id)

/// The (line, column) of each finding of a rule.
let findings rule (r: AnalysisResult) = r.Lints |> List.filter (fun l -> l.Rule.Key = rule) |> List.map (fun l -> l.Line, l.Column)

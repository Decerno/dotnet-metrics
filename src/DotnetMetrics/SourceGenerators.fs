/// Runs the source generators a C# or VB project uses, as its compiler would.
/// Without the code they add, a file that relies on it has type errors.
module DotnetMetrics.SourceGenerators

open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Reflection
open System.Runtime.Loader
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.Diagnostics
open Microsoft.CodeAnalysis.Text
open Microsoft.CodeAnalysis.VisualBasic

/// Loads generators as the compiler does: what this process has, Roslyn and the
/// runtime above all, is shared with them; the rest comes from the generator's
/// directory, else from another of the analyzers given, whose dependencies can
/// be packages of their own. Each directory has its own context, as two
/// projects may use different versions of a package.
type private Loader () =
    let contexts = Dictionary<string, AssemblyLoadContext> ()
    let given = Dictionary<string, HashSet<string>> ()

    let hosted (name: AssemblyName) =
        try AssemblyLoadContext.Default.LoadFromAssemblyName name
        with :? IOException | :? System.BadImageFormatException -> null

    member private this.Context (dir: string) : AssemblyLoadContext =
        match contexts.TryGetValue dir with
        | true, context -> context
        | _ ->
            let context =
                { new AssemblyLoadContext (dir) with
                    member context.Load name =
                        match hosted name with
                        | null ->
                            let beside = Path.Combine (dir, name.Name + ".dll")
                            if File.Exists beside then context.LoadFromAssemblyPath beside
                            else
                                match this.Elsewhere name with
                                | Some path -> this.Load path
                                | None -> null
                        | shared -> shared }
            contexts[dir] <- context
            context

    /// The given analyzer of that name with the lowest version that will do.
    member private _.Elsewhere (name: AssemblyName) =
        match given.TryGetValue name.Name with
        | true, paths ->
            paths
            |> Seq.map (fun path -> AssemblyName.GetAssemblyName(path).Version, path)
            |> Seq.filter (fun (version, _) -> isNull name.Version || version >= name.Version)
            |> Seq.sort
            |> Seq.tryHead
            |> Option.map snd
        | _ -> None

    member this.Load (path: string) : Assembly = this.Context(Path.GetDirectoryName path).LoadFromAssemblyPath path

    interface IAnalyzerAssemblyLoader with
        member _.AddDependencyLocation path =
            let name = Path.GetFileNameWithoutExtension path
            if not (given.ContainsKey name) then given[name] <- HashSet<string> ()
            given[name].Add path |> ignore

        member this.LoadFromPath path = this.Load path

type private AdditionalFile (path: string) =
    inherit AdditionalText ()
    override _.Path = path
    override _.GetText _ = if File.Exists path then SourceText.From (File.ReadAllText path, System.Text.Encoding.UTF8) else null

type private Options (values: ImmutableDictionary<string, string>) =
    inherit AnalyzerConfigOptions ()
    override _.TryGetValue (key, value: byref<string>) = values.TryGetValue (key, &value)

/// The options .editorconfig files and the build give generators.
type private OptionsProvider (configs: AnalyzerConfigSet) =
    inherit AnalyzerConfigOptionsProvider ()
    let ofPath path = Options (configs.GetOptionsForSourcePath(path).AnalyzerOptions) :> AnalyzerConfigOptions
    let everywhere = Options configs.GlobalConfigOptions.AnalyzerOptions
    override _.GlobalOptions = everywhere
    override _.GetOptions (tree: SyntaxTree) = ofPath tree.FilePath
    override _.GetOptions (text: AdditionalText) = ofPath text.Path

/// The severities .editorconfig and .globalconfig files give diagnostics.
type private Severities (configs: AnalyzerConfigSet) =
    inherit SyntaxTreeOptionsProvider ()
    override _.IsGenerated (_, _) = GeneratedKind.Unknown
    override _.TryGetDiagnosticValue (tree, id, _, severity: byref<ReportDiagnostic>) =
        configs.GetOptionsForSourcePath(tree.FilePath).TreeOptions.TryGetValue (id, &severity)
    override _.TryGetGlobalDiagnosticValue (id, _, severity: byref<ReportDiagnostic>) = configs.GlobalConfigOptions.TreeOptions.TryGetValue (id, &severity)

/// The errors generators report, the first of each kind with where it is.
/// What a project's settings alone make an error is none.
let private errorsIn (diagnostics: Diagnostic seq) =
    diagnostics
    |> Seq.filter (fun d -> d.Severity = DiagnosticSeverity.Error && d.DefaultSeverity = DiagnosticSeverity.Error && not d.IsSuppressed)
    |> Seq.groupBy _.Id
    |> Seq.map (fun (id, all) ->
        let first, count = Seq.head all, Seq.length all
        let span = first.Location.GetMappedLineSpan ()
        let place = if System.String.IsNullOrEmpty span.Path then "" else $"{Path.GetFileName span.Path}({span.StartLinePosition.Line + 1}): "
        let more = if count = 1 then "" else $" (and {count - 1} more)"
        $"{place}{id}: {first.GetMessage ()}{more}")
    |> List.ofSeq

/// Adds what generators add to a compilation. One made once serves every
/// project, so a generator several use is loaded once.
type Runner () =
    let loader = Loader ()
    let references = Dictionary<string, AnalyzerFileReference> ()
    // by path, as an analyzer is loaded once for all the projects that use it
    let loadFailures = Dictionary<string, string> ()

    let reference path =
        match references.TryGetValue path with
        | true, r -> r
        | _ ->
            let r = AnalyzerFileReference (path, loader)
            r.AnalyzerLoadFailed.Add (fun e ->
                // most analyzers hold no generator
                if e.ErrorCode <> AnalyzerLoadFailureEventArgs.FailureErrorCode.NoAnalyzers then loadFailures[path] <- $"{Path.GetFileName path}: {e.Message}")
            references[path] <- r
            r

    /// compilation with the code the generators of its command line, parsed,
    /// add, why any of them couldn't be loaded or failed, which adds none, and
    /// the errors they report.
    member _.Run (parsed: CommandLineArguments) (compilation: Compilation) : Compilation * string list =
        let absolute path = Path.GetFullPath (path, parsed.BaseDirectory)
        let built, missing = parsed.AnalyzerReferences |> Seq.map (fun r -> absolute r.FilePath) |> List.ofSeq |> List.partition File.Exists
        // all are known before any is loaded, as one may need another
        let generators = built |> List.map reference |> List.collect (fun r -> List.ofSeq (r.GetGenerators compilation.Language)) |> ImmutableArray.CreateRange
        let unloaded =
            (missing |> List.map (fun path -> $"{Path.GetFileName path} isn't built"))
            @ (built |> List.choose (fun path -> match loadFailures.TryGetValue path with | true, why -> Some why | _ -> None))
        if generators.IsEmpty then compilation, unloaded
        else
            let texts = parsed.AdditionalFiles |> Seq.map (fun f -> AdditionalFile (absolute f.Path) :> AdditionalText) |> ImmutableArray.CreateRange
            let configs =
                parsed.AnalyzerConfigPaths
                |> Seq.map absolute
                |> Seq.filter File.Exists
                |> Seq.map (fun path -> AnalyzerConfig.Parse (File.ReadAllText path, path))
                |> List
                |> AnalyzerConfigSet.Create
            let options = OptionsProvider configs
            let driver: GeneratorDriver =
                match parsed.ParseOptions with
                | :? VisualBasicParseOptions as p -> VisualBasicGeneratorDriver.Create (generators, texts, p, options)
                | p -> CSharpGeneratorDriver.Create (generators, texts, (p :?> CSharpParseOptions), options)
            // the severities tell which of the generators' errors are switched off
            let judged = compilation.WithOptions (compilation.Options.WithSyntaxTreeOptionsProvider (Severities configs))
            let mutable generated = judged
            let mutable diagnostics = ImmutableArray<Diagnostic>.Empty
            let ran = driver.RunGeneratorsAndUpdateCompilation (judged, &generated, &diagnostics)
            let failed = [ for r in ran.GetRunResult().Results do if not (isNull r.Exception) then $"{r.Generator.GetGeneratorType().Name}: {r.Exception.Message}" ]
            generated.WithOptions compilation.Options, unloaded @ failed @ errorsIn diagnostics

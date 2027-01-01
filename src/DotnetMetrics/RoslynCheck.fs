/// C# and VB projects compiled with Roslyn, for what their adapters guess from
/// syntax.
module DotnetMetrics.RoslynCheck

open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.Operations
open Microsoft.CodeAnalysis.VisualBasic
open Microsoft.CodeAnalysis.VisualBasic.Syntax
open DotnetMetrics.Projects

/// Whether each argument of a call or construction the model resolves is
/// passed ByRef. Arrays and properties take nothing ByRef, and an argument in
/// parentheses of its own is passed a copy; a late-bound or unresolved call is
/// left to syntax.
let private byRefIn (model: SemanticModel) =
    let settled = Dictionary<int * int, bool> ()
    for n in model.SyntaxTree.GetRoot().DescendantNodes () do
        let list, arguments =
            match n with
            | :? InvocationExpressionSyntax as i -> i.ArgumentList, Some n
            | :? ObjectCreationExpressionSyntax as o -> o.ArgumentList, Some n
            | _ -> null, None
        match arguments with
        | Some call when not (isNull list) ->
            let passed =
                match model.GetOperation call with
                | :? IInvocationOperation as i -> Some (List.ofSeq i.Arguments)
                | :? IObjectCreationOperation as o -> Some (List.ofSeq o.Arguments)
                | :? IArrayElementReferenceOperation
                | :? IPropertyReferenceOperation -> Some []
                | _ -> None
            match passed with
            | Some passed ->
                for a in list.Arguments do
                    let byRef =
                        passed
                        |> List.exists (fun p -> obj.ReferenceEquals (p.Syntax, a) && not (isNull p.Parameter) && p.Parameter.RefKind <> RefKind.None)
                    settled[(Roslyn.startLine a, Roslyn.startColumn a)] <- byRef && not (VisualBasic.passedACopy a)
            | None -> ()
        | _ -> ()
    fun at ->
        match settled.TryGetValue at with
        | true, b -> Some b
        | _ -> None

type private Language =
    { Name: string
      Parse: string list -> string -> CommandLineArguments
      ParseTree: string -> ParseOptions -> string -> SyntaxTree
      Create: string -> SyntaxTree list -> MetadataReference list -> CompilationOptions -> Compilation
      Facts: SemanticModel -> SyntaxTree -> FileFacts }

let private csharp =
    { Name = LanguageNames.CSharp
      Parse = fun arguments dir -> CSharpCommandLineParser.Default.Parse (arguments, dir, null)
      ParseTree = fun text options path -> CSharpSyntaxTree.ParseText (text, options :?> CSharpParseOptions, path)
      Create = fun name trees references options -> CSharpCompilation.Create (name, trees, references, options :?> CSharpCompilationOptions)
      Facts =
        fun model tree ->
            { Path = tree.FilePath
              Places =
                CSharp.dataGuesses model (tree.GetRoot ())
                |> List.choose (fun (name, at, guess) ->
                    CSharp.readsData model name
                    |> Option.map (fun declaredIn ->
                        let answer =
                            match declaredIn with
                            | Some owner -> Resolution.DataRead (owner, Set.empty)
                            | None -> Resolution.NotData
                        at, { Answer = answer; Guess = guess }))
                |> Map.ofList } }

/// MSBuild takes the backslashes of a VB project's /define: for a path's and
/// turns them on Linux and macOS, as in _MyType=/"Empty/".
let private quoted (argument: string) =
    if argument.StartsWith ("/define:", System.StringComparison.OrdinalIgnoreCase) then argument.Replace ("/\"", "\\\"") else argument

let private visualBasic =
    { Name = LanguageNames.VisualBasic
      Parse = fun arguments dir -> VisualBasicCommandLineParser.Default.Parse (List.map quoted arguments, dir, null)
      ParseTree = fun text options path -> VisualBasicSyntaxTree.ParseText (text, options :?> VisualBasicParseOptions, path)
      Create = fun name trees references options -> VisualBasicCompilation.Create (name, trees, references, options :?> VisualBasicCompilationOptions)
      Facts = fun model tree -> { Path = tree.FilePath; Places = VisualBasic.byRefGuesses (tree.GetRoot ()) |> settledPlaces Resolution.ByRef (byRefIn model) } }

let private compilerOf (p: Evaluated) =
    match p.Language with
    | SourceLanguage.CSharp -> csharp
    | SourceLanguage.VisualBasic -> visualBasic
    | SourceLanguage.FSharp -> invalidOp $"{Path.GetFileName p.File} is an F# project, which Roslyn doesn't compile"

/// What a compilation declares, as the assembly another language's compiler
/// reads; None when its declarations have errors. Its public key goes when the
/// key to sign with isn't there.
let private metadataOf (compilation: Compilation) =
    let emit (c: Compilation) =
        use image = new MemoryStream ()
        if (c.Emit (image, options = Emit.EmitOptions (metadataOnly = true))).Success then Some (image.ToArray ()) else None
    let unsigned () = compilation.WithOptions (compilation.Options.WithCryptoKeyFile(null).WithCryptoKeyContainer(null).WithDelaySign (System.Nullable ()))
    emit compilation |> Option.orElseWith (unsigned >> emit)

/// The projects' compilations, made as they are asked for. find tells the
/// project a reference is to.
type Compilations (find: Reference -> Evaluated option) =
    let made = Dictionary<struct (string * string option), Compilation * SyntaxTree list> ()
    let images = Dictionary<struct (string * string option), byte array option> ()
    // shared by the projects that read them, which else each hold a copy
    let files = Dictionary<string, PortableExecutableReference> ()
    let generators = SourceGenerators.Runner ()
    let generatorFailures = ResizeArray<ProjectFailure> ()

    let file path (properties: MetadataReferenceProperties) =
        match files.TryGetValue path with
        | true, r -> r.WithProperties properties
        | _ ->
            let r = MetadataReference.CreateFromFile path
            files[path] <- r
            r.WithProperties properties

    /// A project's compilation, named as its compiler's /out: names the
    /// assembly, and the trees of its own files. A project it references that
    /// is loaded too is read as it now is, so it need not be built, but for an
    /// F# one; any other reference is read from its file, if there is one.
    member this.Of (p: Evaluated) : Compilation * SyntaxTree list =
        let key = p.Key
        match made.TryGetValue key with
        | true, c -> c
        | _ ->
            let language = compilerOf p
            let dir = Path.GetDirectoryName p.File
            let parsed = language.Parse p.Arguments dir
            for e in parsed.Errors do
                if e.Severity = DiagnosticSeverity.Error then raise (CannotLoad (TypeCheck, $"{Path.GetFileName p.File}: {e.GetMessage ()}"))
            let fromProjects =
                p.References |> List.choose (fun r -> find r |> Option.filter (isFSharp >> not) |> Option.map (fun q -> Path.GetFullPath r.Path, q)) |> Map.ofList
            let references =
                [ for r in parsed.MetadataReferences do
                      let path = Path.GetFullPath (r.Reference, dir)
                      match fromProjects.TryFind path with
                      | Some q when (compilerOf q).Name = language.Name -> (fst (this.Of q)).ToMetadataReference (r.Properties.Aliases, r.Properties.EmbedInteropTypes) :> MetadataReference
                      | Some q -> MetadataReference.CreateFromImage (ImmutableArray.Create<byte> (this.Declared q), r.Properties)
                      | None when File.Exists path -> file path r.Properties
                      | None -> () ]
            let trees =
                parsed.SourceFiles
                |> Seq.map (fun f -> Path.GetFullPath f.Path)
                |> Seq.filter File.Exists
                |> Seq.map (fun path -> language.ParseTree (File.ReadAllText path) parsed.ParseOptions path)
                |> List.ofSeq
            let name = parsed.CompilationName |> Option.ofObj |> Option.defaultWith (fun () -> Path.GetFileNameWithoutExtension p.File)
            let options = parsed.CompilationOptions.WithStrongNameProvider (DesktopStrongNameProvider parsed.KeyFileSearchPaths)
            let compilation, failures = language.Create name trees references options |> generators.Run parsed
            generatorFailures.AddRange (failures |> List.map (fun why -> { Project = p.File; Stage = SourceGeneration; Reason = why }))
            let c = compilation, trees
            made[key] <- c
            c

    /// Why source generators failed in the projects compiled so far.
    member _.GeneratorFailures = generatorFailures |> Seq.distinct |> List.ofSeq

    /// What a project declares, for a compiler of another language.
    member this.Declared (p: Evaluated) : byte array =
        let key = p.Key
        let image =
            match images.TryGetValue key with
            | true, image -> image
            | _ ->
                let image = metadataOf (fst (this.Of p))
                images[key] <- image
                image
        image |> Option.defaultWith (fun () -> raise (CannotLoad (ReferenceResolution, $"{Path.GetFileName p.File} has errors in its declarations")))

/// What compiling the C# and VB projects among projects settles.
let check (compilations: Compilations) (projects: Evaluated list) : Checked =
    projects
    |> List.filter (isFSharp >> not)
    |> Checked.each (fun p ->
        let compilation, trees = compilations.Of p
        [ for tree in trees do
              let model = compilation.GetSemanticModel tree
              let errors = model.GetDiagnostics () |> Seq.exists (fun d -> d.Severity = DiagnosticSeverity.Error && not d.IsWarningAsError)
              if errors then Checked.ofTypeErrors tree.FilePath else Checked.ofFile ((compilerOf p).Facts model tree) ])

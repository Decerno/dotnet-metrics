/// VB projects compiled with Roslyn, for what the adapter guesses from syntax.
module DotnetMetrics.VisualBasicCheck

open System.Collections.Generic
open System.IO
open Microsoft.CodeAnalysis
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

/// Each project's compilation, named as its compiler's /out: names the
/// assembly, and its trees. A project referenced among projects is referenced
/// through its compilation, so it need not be built; any other reference is
/// read from its file, if there is one.
let private compilationsOf (projects: Evaluated list) =
    let byFile = projects |> List.map (fun p -> p.File, p) |> Map.ofList
    let made = Dictionary<string, VisualBasicCompilation * SyntaxTree list> ()
    let rec compile (p: Evaluated) =
        match made.TryGetValue p.File with
        | true, c -> c
        | _ ->
            let dir = Path.GetDirectoryName p.File
            let parsed = VisualBasicCommandLineParser.Default.Parse (p.Arguments, dir, null)
            let fromProjects = p.References |> List.choose (fun r -> r.Project |> Option.bind byFile.TryFind |> Option.map (fun q -> Path.GetFullPath r.Path, q))
            let built = fromProjects |> List.map fst |> Set.ofList
            let references =
                [ for r in parsed.MetadataReferences do
                      let path = Path.GetFullPath (r.Reference, dir)
                      if not (built.Contains path) && File.Exists path then
                          MetadataReference.CreateFromFile (path, r.Properties) :> MetadataReference
                  for _, q in fromProjects do
                      (fst (compile q)).ToMetadataReference () :> MetadataReference ]
            let trees =
                parsed.SourceFiles
                |> Seq.filter (fun f -> File.Exists f.Path)
                |> Seq.map (fun f -> VisualBasicSyntaxTree.ParseText (File.ReadAllText f.Path, parsed.ParseOptions, f.Path))
                |> List.ofSeq
            let assemblyName = parsed.CompilationName |> Option.ofObj |> Option.defaultWith (fun () -> Path.GetFileNameWithoutExtension p.File)
            let c = VisualBasicCompilation.Create (assemblyName, trees, references, parsed.CompilationOptions), trees
            made[p.File] <- c
            c
    compile

let check (projects: Evaluated list) : Checked =
    let compile = compilationsOf projects
    let project (soFar: Checked) (p: Evaluated) =
        let compilation, trees = compile p
        trees
        |> List.filter (fun t -> not (soFar.Facts.ContainsKey t.FilePath))
        |> List.fold
            (fun acc tree ->
                let model = compilation.GetSemanticModel tree
                let errors = model.GetDiagnostics () |> Seq.exists (fun d -> d.Severity = DiagnosticSeverity.Error && not d.IsWarningAsError)
                Checked.merge
                    acc
                    (if errors then Checked.ofTypeErrors tree.FilePath
                     else Checked.ofFile tree.FilePath ByRefArgument (VisualBasic.byRefGuesses (tree.GetRoot ())) (byRefIn model)))
            soFar
    projects
    |> List.fold
        (fun soFar p ->
            try Timing.timed ("semantic-check:" + Path.GetFileName p.File) (fun () -> project soFar p)
            with e -> { soFar with Failures = soFar.Failures @ [ { Project = p.File; Stage = TypeCheck; Reason = e.Message } ] })
        Checked.empty

let checker: Checker = { ProjectExtension = "vbproj"; CommandLineItem = "VbcCommandLineArgs"; Check = check }

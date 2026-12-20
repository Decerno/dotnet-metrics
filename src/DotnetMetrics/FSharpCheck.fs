/// F# projects type-checked with FSharp.Compiler.Service, for what the
/// adapter guesses from syntax.
module DotnetMetrics.FSharpCheck

open System.Collections.Generic
open System.IO
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Symbols
open DotnetMetrics.Projects

/// Does a symbol named left of `=` in an argument label what is called, or is
/// it a value compared? None for a symbol that can be neither.
let private labels (s: FSharpSymbol) =
    match s with
    | :? FSharpParameter
    | :? FSharpField -> Some true
    | :? FSharpMemberOrFunctionOrValue as m -> Some (m.IsProperty || m.IsPropertySetterMethod)
    | _ -> None

let private settledIn (check: FSharpCheckFileResults) =
    let uses = Dictionary<int * int, bool list> ()
    for u in check.GetAllUsesOfAllSymbolsInFile () do
        match labels u.Symbol with
        | Some label ->
            let at = u.Range.StartLine, u.Range.StartColumn + 1
            uses[at] <- label :: (match uses.TryGetValue at with | true, ls -> ls | _ -> [])
        | None -> ()
    fun at ->
        match uses.TryGetValue at with
        | true, ls -> Some (List.contains true ls)
        | _ -> None

let private checkedWithoutErrors (parsed: FSharpParseFileResults) (check: FSharpCheckFileResults) =
    check.HasFullTypeCheckInfo
    && Array.append parsed.Diagnostics check.Diagnostics |> Array.forall (fun d -> d.Severity <> FSharpDiagnosticSeverity.Error)

let private optionsOf (checker: FSharpChecker) (projects: Evaluated list) =
    let byFile = projects |> List.map (fun p -> p.File, p) |> Map.ofList
    let made = Dictionary<string, FSharpProjectOptions> ()
    let rec options (p: Evaluated) =
        match made.TryGetValue p.File with
        | true, o -> o
        | _ ->
            let dir = Path.GetDirectoryName p.File
            let sources, flags = p.Arguments |> List.partition (fun a -> not (a.StartsWith "-"))
            // a warning made an error is still no type error
            let flags = flags |> List.filter (fun f -> not (f.TrimStart('-').StartsWith "warnaserror"))
            let referenced =
                p.References
                |> List.choose (fun r -> r.Project |> Option.bind byFile.TryFind |> Option.map (fun q -> FSharpReferencedProject.FSharpReference (r.Path, options q)))
            let o =
                { checker.GetProjectOptionsFromCommandLineArgs (p.File, Array.ofList (flags @ (p.References |> List.map (fun r -> "-r:" + r.Path)))) with
                    SourceFiles = sources |> List.map (fun s -> Path.GetFullPath (s, dir)) |> List.filter File.Exists |> Array.ofList
                    ReferencedProjects = Array.ofList referenced }
            made[p.File] <- o
            o
    options

let check (projects: Evaluated list) : Checked =
    let checker = FSharpChecker.Create ()
    let options = optionsOf checker projects
    let project (soFar: Checked) (p: Evaluated) =
        let o = options p
        o.SourceFiles
        |> Array.filter (fun f -> not (soFar.Facts.ContainsKey f) && not (f.EndsWith ".fsi"))
        |> Array.fold
            (fun acc file ->
                let parsed, check = LargeStack.run (fun () -> checker.GetBackgroundCheckResultsForFileInProject (file, o) |> Async.RunSynchronously)
                Checked.merge
                    acc
                    (if checkedWithoutErrors parsed check then Checked.ofFile file NamedArgument (FSharpLang.namedArgumentGuesses parsed.ParseTree) (settledIn check)
                     else Checked.ofTypeErrors file))
            soFar
    projects
    |> List.fold
        (fun soFar p ->
            try Timing.timed ("semantic-check:" + Path.GetFileName p.File) (fun () -> project soFar p)
            with e -> { soFar with Failures = soFar.Failures @ [ { Project = p.File; Stage = TypeCheck; Reason = e.Message } ] })
        Checked.empty

let checker: Checker = { ProjectExtension = "fsproj"; CommandLineItem = "FscCommandLineArgs"; Check = check }

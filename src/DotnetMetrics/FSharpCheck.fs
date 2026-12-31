/// F# projects type-checked with FSharp.Compiler.Service, for what the
/// adapter guesses from syntax.
module DotnetMetrics.FSharpCheck

open System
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

let private optionsOf (checker: FSharpChecker) (find: Reference -> Evaluated option) (declared: Evaluated -> byte array) =
    let made = Dictionary<struct (string * string), FSharpProjectOptions> ()
    let rec options (p: Evaluated) =
        let key = struct (p.File, p.Framework)
        match made.TryGetValue key with
        | true, o -> o
        | _ ->
            let dir = Path.GetDirectoryName p.File
            let sources, flags = p.Arguments |> List.partition (fun a -> not (a.StartsWith "-"))
            // a warning made an error is still no type error
            let flags = flags |> List.filter (fun f -> not (f.TrimStart('-').StartsWith "warnaserror"))
            let referenced =
                p.References
                |> List.choose (fun r ->
                    find r
                    |> Option.map (fun q ->
                        if isFSharp q then FSharpReferencedProject.FSharpReference (r.Path, options q)
                        else
                            let image = declared q
                            let reader = DelayedILModuleReader (r.Path, fun _ -> Some (new MemoryStream (image)))
                            FSharpReferencedProject.PEReference ((fun () -> DateTime.UnixEpoch), reader)))
            let o =
                { checker.GetProjectOptionsFromCommandLineArgs (p.File, Array.ofList (flags @ (p.References |> List.map (fun r -> "-r:" + r.Path)))) with
                    SourceFiles = sources |> List.map (fun s -> Path.GetFullPath (s, dir)) |> List.filter File.Exists |> Array.ofList
                    ReferencedProjects = Array.ofList referenced }
            made[key] <- o
            o
    options

/// What checking the F# projects among projects settles. find tells the one a
/// reference is to, and declared what a C# or VB one declares.
let check (find: Reference -> Evaluated option) (declared: Evaluated -> byte array) (projects: Evaluated list) : Checked =
    let checker = FSharpChecker.Create ()
    let options = optionsOf checker find declared
    projects
    |> List.filter isFSharp
    |> Checked.each (fun p ->
        let o = options p
        [ for file in o.SourceFiles do
              if not (file.EndsWith ".fsi") then
                  LargeStack.run (fun () ->
                      let parsed, check = checker.GetBackgroundCheckResultsForFileInProject (file, o) |> Async.RunSynchronously
                      if checkedWithoutErrors parsed check then
                          Checked.ofFile { Path = file; Fact = NamedArgument; Places = FSharpLang.namedArgumentGuesses parsed.ParseTree |> settledPlaces (settledIn check) }
                      else Checked.ofTypeErrors file) ])

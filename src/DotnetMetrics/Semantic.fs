/// `--semantic`: type-check the projects with their languages' compilers, so
/// each adapter can read what it would otherwise guess. A project that fails
/// to restore, evaluate or check leaves its files to syntax.
module DotnetMetrics.Semantic

open System.IO
open System.Threading.Tasks
open DotnetMetrics.Projects

/// The item an evaluated project leaves its compiler's command line in, by the
/// extension of its project file.
let private commandLineItems = Map [ ".csproj", "CscCommandLineArgs"; ".vbproj", "VbcCommandLineArgs"; ".fsproj", "FscCommandLineArgs" ]

let private commandLineItem (file: string) = commandLineItems.TryFind (Path.GetExtension(file).ToLowerInvariant ())

/// projects, evaluated, and those they reference for a framework other than
/// the first, evaluated for it, with the failures to.
let private withFrameworks (projects: Evaluated list) =
    let key (p: Evaluated) = p.File, p.Framework
    let rec go (known: Evaluated list) tried failures =
        let known = matchReferences known
        let files = known |> List.map _.File |> Set.ofList
        let needed =
            [ for p in known do
                  for r in p.References do
                      match r.Project with
                      | Some file when r.Framework <> "" && files.Contains file && not (Set.contains (file, r.Framework) tried) -> file, r.Framework
                      | _ -> () ]
            |> List.distinct
        if needed.IsEmpty then known, failures
        else
            let results = needed |> List.map (fun (file, framework) -> evaluate (commandLineItem file).Value file framework)
            let more = results |> List.choose (function Ok p -> Some { p with OnlyReferenced = true } | Error _ -> None)
            go (known @ more) (tried + Set.ofList needed) (failures @ (results |> List.choose (function Error f -> Some f | Ok _ -> None)))
    go projects (projects |> List.map key |> Set.ofList) []

/// What the checks settled among the project files in files, those under the
/// analyzed directory that are neither ignored nor excluded, and how many
/// project files they read.
let load (files: string list) : Checked * int =
    let projects = files |> List.choose (fun f -> commandLineItem f |> Option.map (fun item -> Path.GetFullPath f, item)) |> List.sort
    // restoring one project restores those it references, so two at once could write the same obj/
    let restored = Timing.timed "semantic-restore" (fun () -> projects |> List.map (fun (p, item) -> p, item, restore p) |> Array.ofList)
    let evaluated, failed =
        Timing.timed "semantic-evaluate" (fun () ->
            let results = Array.zeroCreate restored.Length
            let cores = ParallelOptions (MaxDegreeOfParallelism = System.Environment.ProcessorCount)
            Parallel.For (0, restored.Length, cores, fun i ->
                let p, item, framework = restored[i]
                results[i] <- framework |> Result.bind (evaluate item p))
            |> ignore
            let failed = results |> Seq.choose (function Error f -> Some f | Ok _ -> None) |> List.ofSeq
            let ok, more = results |> Seq.choose (function Ok e -> Some e | Error _ -> None) |> List.ofSeq |> withFrameworks
            ok, failed @ more)
    let ok, unreferenced = checkable evaluated
    let found =
        Timing.timed "semantic-check" (fun () ->
            let find = referenced ok
            let compilations = RoslynCheck.Compilations find
            let compiled = RoslynCheck.check compilations ok
            let checkedFSharp = FSharpCheck.check find compilations.Declared ok
            // F# projects have more compiled, for the frameworks they need
            Checked.concat [ compiled; checkedFSharp; { Checked.empty with Failures = compilations.GeneratorFailures } ])
    { found with Failures = failed @ unreferenced @ found.Failures }, projects.Length

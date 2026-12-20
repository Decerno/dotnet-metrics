/// `--semantic`: type-check the projects of each language with a checker, so
/// its adapter can read what it would otherwise guess. A project that fails to
/// restore, evaluate or check leaves its files to syntax.
module DotnetMetrics.Semantic

open System.IO
open DotnetMetrics.Projects

let private extensionOf (path: string) = Path.GetExtension(path).TrimStart('.').ToLowerInvariant ()

/// What the checks settled among the project files in files, those under the
/// analyzed directory that are neither ignored nor excluded, and how many
/// project files they read.
let load (files: string list) : Checked * int =
    let found =
        Language.checkers
        |> List.map (fun c -> c, files |> List.filter (fun f -> extensionOf f = c.ProjectExtension) |> List.map Path.GetFullPath |> List.sort)
    let projects = found |> List.sumBy (snd >> List.length)
    // restoring one project restores those it references, so two at once could write the same obj/
    let restored =
        Timing.timed "semantic-restore" (fun () ->
            found |> List.map (fun (c, ps) -> c, ps |> List.map (fun p -> p, restore p)))
    let evaluated =
        Timing.timed "semantic-evaluate" (fun () ->
            restored
            |> List.map (fun (c, ps) ->
                let ps = Array.ofList ps
                let results = Array.zeroCreate ps.Length
                let cores = System.Threading.Tasks.ParallelOptions (MaxDegreeOfParallelism = System.Environment.ProcessorCount)
                System.Threading.Tasks.Parallel.For (0, ps.Length, cores, fun i ->
                    let p, framework = ps[i]
                    results[i] <- framework |> Result.bind (evaluate c.CommandLineItem p))
                |> ignore
                c, List.ofArray results))
    let checkedAll =
        Timing.timed "semantic-check" (fun () ->
            evaluated
            |> List.map (fun (c, results) ->
                let ok, unreferenced = results |> List.choose (function Ok e -> Some e | Error _ -> None) |> checkable
                let failed = (results |> List.choose (function Error f -> Some f | Ok _ -> None)) @ unreferenced
                let found = if ok.IsEmpty then Checked.empty else c.Check ok
                { found with Failures = failed @ found.Failures })
            |> List.fold Checked.merge Checked.empty)
    checkedAll, projects

/// Runs of statements that copy members one by one from one receiver to the
/// same-named members of another: what a mapping method or a copy
/// constructor would do in one call.
module DotnetMetrics.PropertyRuns

open System

/// The blocks worth reading: those with at least two copies.
let worthReading (block: CopyStatement array) = (block |> Array.sumBy _.Copies.Length) >= 2

/// The runs in one block. A statement that copies nothing, copies between
/// other receivers or copies a member the run already has ends the run.
let private inBlock (comparer: StringComparer) (block: CopyStatement array) =
    let runs = ResizeArray<PropertyRun> ()
    let members = ResizeArray<string> ()
    let mutable source, target, first, last = "", "", 0, 0
    let close () =
        if members.Count >= 2 then
            runs.Add { Source = source; Target = target; Members = List.ofSeq members; FromLine = first; ToLine = last }
        members.Clear ()
    for s in block do
        match s.Copies with
        | [ c ] ->
            if not (comparer.Equals (c.Source, source) && comparer.Equals (c.Target, target)) || members.Exists (fun m -> comparer.Equals (m, c.Member)) then
                close ()
            if members.Count = 0 then
                source <- c.Source
                target <- c.Target
                first <- s.Line
            members.Add c.Member
            last <- s.EndLine
        | _ -> close ()
    close ()
    List.ofSeq runs

/// The runs in a definition's blocks, in order. VB names ignore case.
let find ignoreCase (blocks: CopyStatement array list) =
    let comparer = if ignoreCase then StringComparer.OrdinalIgnoreCase else StringComparer.Ordinal
    blocks |> List.collect (inBlock comparer)

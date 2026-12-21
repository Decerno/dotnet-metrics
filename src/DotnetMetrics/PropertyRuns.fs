/// Runs of statements that copy members one by one from one receiver to the
/// same-named members of another: what a mapping method or a copy
/// constructor would do in one call.
module DotnetMetrics.PropertyRuns

open System

/// The blocks worth reading: those with at least two copies.
let worthReading (block: CopyStatement array) = (block |> Array.sumBy _.Copies.Length) >= 2

/// The fewest members a run copies.
let minMembers = 2

let private sameReceiver (comparer: StringComparer) a b =
    match a, b with
    | Self, Self -> true
    | Named x, Named y -> comparer.Equals (x, y)
    | _ -> a = b

/// The runs in one block. A statement that copies nothing, copies between
/// other receivers or copies a member the run already has ends the run. The
/// copies of one statement, as an initializer's, follow one another.
let private inBlock minMembers (comparer: StringComparer) (block: CopyStatement array) =
    let runs = ResizeArray<PropertyRun> ()
    let members = ResizeArray<string> ()
    let mutable source, target, first, last = Self, Self, 0, 0
    let close () =
        if members.Count >= minMembers then
            runs.Add { Source = source; Target = target; Members = List.ofSeq members; FromLine = first; ToLine = last }
        members.Clear ()
    for s in block do
        if s.Copies.IsEmpty then close ()
        for c in s.Copies do
            if not (sameReceiver comparer c.Source source && sameReceiver comparer c.Target target) || members.Exists (fun m -> comparer.Equals (m, c.Member)) then
                close ()
            if members.Count = 0 then
                source <- c.Source
                target <- c.Target
                first <- s.Line
            members.Add c.Member
            last <- s.EndLine
    close ()
    List.ofSeq runs

/// The runs of at least minMembers members in a definition's blocks, in
/// order. VB names ignore case.
let find minMembers ignoreCase (blocks: CopyStatement array list) =
    let comparer = if ignoreCase then StringComparer.OrdinalIgnoreCase else StringComparer.Ordinal
    blocks |> List.collect (inBlock minMembers comparer)

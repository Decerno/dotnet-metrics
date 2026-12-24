/// Runs of statements in a row that copy members one by one from one receiver
/// to the same-named members of another: what a mapping method or a copy
/// constructor would do in one call.
module DotnetMetrics.PropertyRuns

open System

/// The fewest members a run copies.
let minMembers = 2

let private sameReceiver (comparer: StringComparer) a b =
    match a, b with
    | Named x, Named y -> comparer.Equals (x, y)
    | _ -> a = b

/// A run still taking members.
type private Open =
    { Source: Receiver
      Target: Receiver
      Members: ResizeArray<string>
      FromLine: int
      mutable ToLine: int
      /// The statement its last member is copied in.
      mutable At: int }

/// The runs in one block. A run ends at a member it has already, where either
/// receiver may change, and at a statement that copies nothing between them:
/// syntax can't tell what another statement reads or changes, so one call
/// could not take the place of the copies on both sides of it. One statement
/// can feed several runs, as an initializer that copies from two sources does.
let private inBlock minMembers (comparer: StringComparer) (block: CopyStatement array) =
    let same = sameReceiver comparer
    let runs = ResizeArray<PropertyRun> ()
    let live = ResizeArray<Open> ()
    let close (r: Open) =
        live.Remove r |> ignore
        if r.Members.Count >= minMembers then
            runs.Add { Source = r.Source; Target = r.Target; Members = List.ofSeq r.Members; FromLine = r.FromLine; ToLine = r.ToLine }
    let closeWhere ends = for r in List.ofSeq live do if ends r then close r
    block |> Array.iteri (fun at s ->
        for step in s.Steps do
            match step with
            | Changes changed -> closeWhere (fun r -> changed |> List.exists (fun c -> same c r.Source || same c r.Target))
            | Copies c ->
                closeWhere (fun r -> same r.Source c.Source && same r.Target c.Target && r.Members.Exists (fun m -> comparer.Equals (m, c.Member)))
                match live |> Seq.tryFind (fun r -> same r.Source c.Source && same r.Target c.Target) with
                | Some r ->
                    r.Members.Add c.Member
                    r.ToLine <- s.EndLine
                    r.At <- at
                | None -> live.Add { Source = c.Source; Target = c.Target; Members = ResizeArray [ c.Member ]; FromLine = s.Line; ToLine = s.EndLine; At = at }
        closeWhere (fun r -> r.At < at))
    closeWhere (fun _ -> true)
    List.ofSeq runs

/// The runs of at least minMembers members in a definition's blocks, in
/// order. VB names ignore case.
let find minMembers ignoreCase (blocks: CopyStatement array list) =
    let comparer = if ignoreCase then StringComparer.OrdinalIgnoreCase else StringComparer.Ordinal
    blocks |> List.collect (inBlock minMembers comparer)

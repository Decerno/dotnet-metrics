/// Runs of statements that copy members one by one from one receiver to the
/// same-named members of another: what a mapping method or a copy
/// constructor would do in one call.
module DotnetMetrics.PropertyRuns

open System

/// The fewest members a run copies.
let minMembers = 2

let private sameReceiver (comparer: StringComparer) a b =
    match a, b with
    | Self, Self -> true
    | Named x, Named y -> comparer.Equals (x, y)
    | _ -> a = b

/// The most statements between two members of a run.
let maxGap = 1

/// A run still taking members.
type private Open =
    { Source: Receiver
      Target: Receiver
      Members: ResizeArray<string>
      FromLine: int
      mutable ToLine: int
      /// The statement its last member is copied in.
      mutable At: int
      mutable Gaps: int }

/// The runs in one block, one for each pair of receivers at a time, so
/// interleaved pairs do not end each other. A run ends at a member it has
/// already, where the object that is copied from or to may change between two
/// copies, and before a statement that jumps, that may change either
/// receiver, or that would leave more than maxGap statements since its
/// last member. Linear in the statements, times the runs open at once.
let private inBlock minMembers maxGap (comparer: StringComparer) (block: CopyStatement array) =
    let same = sameReceiver comparer
    let runs = ResizeArray<PropertyRun> ()
    let live = ResizeArray<Open> ()
    let close (r: Open) =
        live.Remove r |> ignore
        if r.Members.Count >= minMembers then
            runs.Add { Source = r.Source; Target = r.Target; Members = List.ofSeq r.Members; Gaps = r.Gaps; FromLine = r.FromLine; ToLine = r.ToLine }
    let touches receivers (r: Open) = receivers |> List.exists (fun w -> same w r.Source || same w r.Target)
    let start (c: MemberCopy) at (s: CopyStatement) =
        let r = { Source = c.Source; Target = c.Target; Members = ResizeArray [ c.Member ]; FromLine = s.Line; ToLine = s.EndLine; At = at; Gaps = 0 }
        live.Add r
        r
    block |> Array.iteri (fun at s ->
        let fed = ResizeArray<Open> ()
        for step in s.Steps do
          match step with
          | Changes changed ->
              for r in List.ofSeq live do
                  if touches changed r then close r
          | Copies c ->
            let r =
                match live |> Seq.tryFind (fun r -> same r.Source c.Source && same r.Target c.Target) with
                | Some r when r.Members.Exists (fun m -> comparer.Equals (m, c.Member)) ->
                    close r
                    start c at s
                | Some r ->
                    r.Gaps <- r.Gaps + max 0 (at - r.At - 1)
                    r.Members.Add c.Member
                    r.ToLine <- s.EndLine
                    r.At <- at
                    r
                | None -> start c at s
            fed.Add r
        for r in List.ofSeq live do
            if not (fed.Contains r)
               && (s.Jumps || at - r.At > maxGap || touches s.Writes r) then
                close r)
    for r in List.ofSeq live do close r
    List.ofSeq runs

/// The runs of at least minMembers members in a definition's blocks, in
/// order. VB names ignore case.
let find minMembers maxGap ignoreCase (blocks: CopyStatement array list) =
    let comparer = if ignoreCase then StringComparer.OrdinalIgnoreCase else StringComparer.Ordinal
    blocks |> List.collect (inBlock minMembers maxGap comparer)

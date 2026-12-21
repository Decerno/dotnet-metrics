/// The runs of statements copy candidates share, added to the graph as classes
/// of their own, so that they are anti-unified like any other code.
module DotnetMetrics.StatementRuns

open System.Collections.Generic
open DotnetMetrics.TermGraph

/// The lines shared by two definitions, or their full spans for whole-body matches.
type Seed = { A: Place; ALines: LineRange list; B: Place; BLines: LineRange list }

/// How much of a statement lies in the lines its clone shares.
type private Cover =
    | None = 0
    | Part = 1
    | Whole = 2

/// A statement that can be pulled out, if enough of those around it go along.
type private Statement =
    { Node: int
      Class: int
      /// Its rigid key: only statements with the same one can anti-unify.
      Key: int64
      Cover: Cover
      /// How many statements after it a run needs, to hold every use of the
      /// locals it declares.
      After: int
      /// How many statements before it a run needs, to declare the locals it
      /// writes to or calls: Int32.MaxValue if none does.
      Before: int
      /// The most statements before it a run can hold: one further back names a
      /// local this one shadows. Int32.MaxValue if any number can.
      MostBefore: int
      /// The locals it reads, and those it declares, assigns or calls, its own
      /// lambdas' and loops' aside.
      Reads: HashSet<int>
      Writes: HashSet<int> }

/// How a statement a run steps over stands to the run's statements before
/// it, were it moved ahead of the run: one that shares no local with them
/// can go; one that reads a local they declare or write would read it too
/// early; one that writes a local they use would change what they read.
type Gap =
    | Independent
    | ReadsRun
    | WritesRun

/// What a search for gapped runs allows: at most MaxGap statements skipped
/// in a row on either side, and, for a run that skips any, at least
/// MinMatched statements matched and a matched share of MinDensity of the
/// span on each side.
type Gaps = { MaxGap: int; MinMatched: int; MinDensity: float }

// --- a definition's runs --------------------------------------------------

/// A sequence's statements, read through the sequences its last one nests,
/// as F# nests a; b; c; each of those goes in chained.
let private statementsOf (t: Term) (ends: int array) (chained: HashSet<int>) sequence =
    let out = List<int> ()
    let mutable node = sequence
    let mutable going = true
    while going do
        let kids = List<int> ()
        let mutable k = node + 1
        for _ in 1 .. t.Children[node] do
            kids.Add k
            k <- ends[k]
        if t.Statements = Chained && kids.Count = 2 && has TermFlags.Sequence t.Flags[kids[1]] then
            out.Add kids[0]
            node <- kids[1]
            chained.Add node |> ignore
        else
            out.AddRange kids
            going <- false
    out.ToArray ()

/// Each statement's After, Before and MostBefore, and the locals it reads and writes.
let private needs (t: Term) (ends: int array) (nodes: int array) =
    let after = Array.zeroCreate nodes.Length
    let before = Array.zeroCreate nodes.Length
    let mostBefore = Array.create nodes.Length System.Int32.MaxValue
    let reads = Array.init nodes.Length (fun _ -> HashSet<int> ())
    let writes = Array.init nodes.Length (fun _ -> HashSet<int> ())
    // the last statement to declare, name and bind each local
    let declaredAt, namedAt, boundAt = Dictionary<int, int> (), Dictionary<int, int> (), Dictionary<int, int> ()
    // in the statement being read: where each open scope ends, and the
    // locals bound for part of it alone, such as a lambda's parameters, each
    // with where its scope ends and how many of each name are bound
    let scopes = Stack<int> ()
    let inner = Stack<struct (int * int)> ()
    let shadowed = Dictionary<int, int> ()
    nodes |> Array.iteri (fun j node ->
        // what a nested block's statements leave behind ends with the block
        let declares = has TermFlags.Declares t.Flags[node]
        scopes.Clear ()
        inner.Clear ()
        shadowed.Clear ()
        for i in node .. ends[node] - 1 do
            while scopes.Count > 0 && scopes.Peek () <= i do scopes.Pop () |> ignore
            while inner.Count > 0 && (let struct (scopeEnd, _) = inner.Peek () in scopeEnd <= i) do
                let struct (_, local) = inner.Pop ()
                shadowed[local] <- shadowed[local] - 1
            let local, flags = t.Labels[i], t.Flags[i]
            if has TermFlags.Scope flags then scopes.Push ends[i]
            if declares && has TermFlags.Outlives flags then
                match namedAt.TryGetValue local with
                | true, k when k < j -> mostBefore[j] <- min mostBefore[j] (j - k - 1)
                | _ -> ()
                declaredAt[local] <- j
            if has TermFlags.Binder flags then
                if declares && has TermFlags.Outlives flags then
                    boundAt[local] <- j
                    writes[j].Add local |> ignore
                else
                    inner.Push (struct ((if scopes.Count > 0 then scopes.Peek () else ends[node]), local))
                    shadowed[local] <- shadowed.GetValueOrDefault local + 1
            elif has TermFlags.Local flags && not (has TermFlags.Hole flags) && shadowed.GetValueOrDefault local = 0 then
                before[j] <- max before[j] (match boundAt.TryGetValue local with | true, k -> j - k | _ -> System.Int32.MaxValue)
                writes[j].Add local |> ignore
            elif has TermFlags.Local flags && shadowed.GetValueOrDefault local = 0 then
                reads[j].Add local |> ignore
            if has TermFlags.Local flags then
                match declaredAt.TryGetValue local with
                | true, k -> after[k] <- j - k
                | _ -> ()
                namedAt[local] <- j)
    after, before, mostBefore, reads, writes

let private coverOf (lines: LineRange list) first last =
    if lines |> List.exists (fun r -> r.FromLine <= first && last <= r.ToLine) then Cover.Whole
    elif lines |> List.exists (fun r -> r.FromLine <= last && first <= r.ToLine) then Cover.Part
    else Cover.None

/// The runs of at least two consecutive statements that can be pulled out and
/// hold some of lines. A run goes on past lines: they stop short of a
/// statement that differs near its end, though it fits the same pattern.
let private runsAround (t: Term) (classes: int array) (rigid: int64 array) (lineOf: int -> int) lines =
    let ends = Terms.ends t
    let chained = HashSet<int> ()
    let movable node = has (TermFlags.Root ||| TermFlags.Declares) t.Flags[node]
    let cover node =
        if movable node then coverOf lines (lineOf t.Starts[node]) (lineOf (t.Starts[node] + max 0 (t.Lengths[node] - 1)))
        else Cover.None
    [ for i in 0 .. t.Labels.Length - 1 do
          if t.Children[i] >= 2 && has TermFlags.Sequence t.Flags[i] && not (chained.Contains i) then
              let nodes = statementsOf t ends chained i
              let covers = Array.map cover nodes
              if covers |> Array.exists (fun c -> c <> Cover.None) then
                  let after, before, mostBefore, reads, writes = needs t ends nodes
                  let statement j =
                      { Node = nodes[j]
                        Class = classes[nodes[j]]
                        Key = rigid[classes[nodes[j]]]
                        Cover = covers[j]
                        After = after[j]
                        Before = before[j]
                        MostBefore = mostBefore[j]
                        Reads = reads[j]
                        Writes = writes[j] }
                  let mutable from = 0
                  for j in 0 .. nodes.Length do
                      if j = nodes.Length || not (movable nodes[j]) then
                          let run = Array.init (j - from) (fun k -> statement (from + k))
                          if run.Length >= 2 && run |> Array.exists (fun s -> s.Cover <> Cover.None) then run
                          from <- j + 1 ]

// --- what two runs share --------------------------------------------------

/// What a statement needs of a run, as one value.
let private needsOf (s: Statement) =
    uint64 (Fnv.step (Fnv.step (Fnv.step (Fnv.step Fnv.offset (int64 s.Cover)) (int64 s.After)) (int64 s.Before)) (int64 s.MostBefore))

/// Where a run has, from each statement on, the first one its clone covers.
let private nextCovered (run: Statement array) =
    let next = Array.create (run.Length + 1) run.Length
    for k in run.Length - 1 .. -1 .. 0 do
        next[k] <- if run[k].Cover <> Cover.None then k else next[k + 1]
    next

/// The stretches two runs hold alike, around a statement both clones cover,
/// each where it starts in a and in b and its length. Repeated keys align at
/// many offsets: each side keeps the longest stretch from each statement,
/// unless a longer one holds it and pairs it with statements that need the
/// same, which would make the same runs. A declaration used past the stretch
/// in one place can keep a run from moving that another offset allows.
let private stretches (a: Statement array) (b: Statement array) =
    let keysA, keysB = PrefixHash.stretches (a |> Array.map (fun s -> uint64 s.Key)), PrefixHash.stretches (b |> Array.map (fun s -> uint64 s.Key))
    let needsA, needsB = PrefixHash.stretches (Array.map needsOf a), PrefixHash.stretches (Array.map needsOf b)
    let coveredA, coveredB = nextCovered a, nextCovered b
    // how many statements from a[i] and b[j] on are alike
    let alikeFrom i j =
        let mutable shortest, longest = 0, min (a.Length - i) (b.Length - j)
        while shortest < longest do
            let n = (shortest + longest + 1) / 2
            if keysA i n = keysB j n then shortest <- n else longest <- n - 1
        shortest
    let covered i j n =
        let mutable k = 0
        let mutable found = false
        while not found && k < n do
            let ka, kb = coveredA[i + k] - i, coveredB[j + k] - j
            if ka = kb then found <- ka < n
            k <- max ka kb
        found
    // where each two statements alike in a row start in b, by the key before
    // them: a stretch starts where the statements before differ
    let firstPair = b.Length >= 2
    let pairs = Dictionary<struct (int64 * int64), Dictionary<int64, List<int>>> ()
    for j in 1 .. b.Length - 2 do
        let pair = struct (b[j].Key, b[j + 1].Key)
        let byPrevious =
            match pairs.TryGetValue pair with
            | true, d -> d
            | _ ->
                let d = Dictionary<int64, List<int>> ()
                pairs[pair] <- d
                d
        match byPrevious.TryGetValue b[j - 1].Key with
        | true, js -> js.Add j
        | _ -> byPrevious[b[j - 1].Key] <- List [ j ]
    let left = Array.create a.Length (struct (0, 0))
    let right = Array.create b.Length (struct (0, 0))
    let consider i j =
        let n = alikeFrom i j
        if n >= 2 && covered i j n then
            let struct (x, at) = left[i]
            if n > x || n = x && j < at then left[i] <- struct (n, j)
            let struct (y, _) = right[j]
            if n > y then right[j] <- struct (n, i)
    for i in 0 .. a.Length - 2 do
        if firstPair && b[0].Key = a[i].Key && b[1].Key = a[i + 1].Key then consider i 0
        match pairs.TryGetValue (struct (a[i].Key, a[i + 1].Key)) with
        | true, byPrevious ->
            for KeyValue (previous, js) in byPrevious do
                if i = 0 || previous <> a[i - 1].Key then
                    for j in js do consider i j
        | _ -> ()
    let intervals (matches: struct (int * int) array) (otherNeeds: int -> int -> uint64) flip =
        // the kept interval reaching furthest: its end, and its start on each side
        let mutable past, from, at = 0, 0, 0
        [ for i in 0 .. matches.Length - 1 do
              let struct (n, j) = matches[i]
              let kept =
                  if n = 0 then false
                  elif i + n > past then
                      past <- i + n
                      from <- i
                      at <- j
                      true
                  else otherNeeds j n <> otherNeeds (at + i - from) n
              if kept then if flip then struct (j, i, n) else struct (i, j, n) ]
    intervals left needsB false @ intervals right needsA true |> List.distinct

/// Statements two runs share: where each is in either run, in order. Where
/// one side's positions skip, the run steps over statements of that side.
type private Shared = { A: int array; B: int array }

let private gapOf (reads: HashSet<int>) (writes: HashSet<int>) (s: Statement) =
    if s.Writes.Overlaps reads || s.Writes.Overlaps writes then WritesRun
    elif s.Reads.Overlaps writes then ReadsRun
    else Independent

/// The locals one side's matched statements read and write so far.
type private Seen =
    { Reads: HashSet<int>
      Writes: HashSet<int> }

    static member Of (s: Statement) = { Reads = HashSet s.Reads; Writes = HashSet s.Writes }

    member x.Add (s: Statement) =
        x.Reads.UnionWith s.Reads
        x.Writes.UnionWith s.Writes

    /// Can the statements from up to past be moved ahead of the run? Only
    /// independent ones: one that reads or writes what the run does would
    /// need the run cut there, or a callback for its place in it.
    member x.Bridges (run: Statement array) from past =
        let mutable ok = true
        let mutable k = from
        while ok && k < past do
            ok <- gapOf x.Reads x.Writes run[k] = Independent
            k <- k + 1
        ok

/// Where a run's statements touch each local: any, and those that write it.
type private Touches =
    { Any: Dictionary<int, List<int>>
      Written: Dictionary<int, List<int>> }

let private touchesOf (run: Statement array) =
    let any, written = Dictionary<int, List<int>> (), Dictionary<int, List<int>> ()
    let add (d: Dictionary<int, List<int>>) local k =
        match d.TryGetValue local with
        | true, ks -> if ks[ks.Count - 1] <> k then ks.Add k
        | _ -> d[local] <- List [ k ]
    run |> Array.iteri (fun k s ->
        for v in s.Reads do add any v k
        for v in s.Writes do
            add any v k
            add written v k)
    { Any = any; Written = written }

/// One side of a match being made: where it starts, and how many of the
/// statements it steps over touch each local, and write it.
type private Side =
    { Run: Statement array
      Touches: Touches
      From: int
      SkippedTouch: Dictionary<int, int>
      SkippedWrite: Dictionary<int, int> }

    /// Does a matched statement from From up to past touch local, as within
    /// finds it? Every statement stepped over so far lies there too.
    member x.MatchedTouch (within: Dictionary<int, List<int>>) (skipped: Dictionary<int, int>) local past =
        match within.TryGetValue local with
        | true, ks ->
            let at p = let i = ks.BinarySearch p in if i < 0 then ~~~i else i
            at past - at x.From > skipped.GetValueOrDefault local
        | _ -> false

    member x.Gap past k =
        let s = x.Run[k]
        if s.Writes |> Seq.exists (fun v -> x.MatchedTouch x.Touches.Any x.SkippedTouch v past) then WritesRun
        elif s.Reads |> Seq.exists (fun v -> x.MatchedTouch x.Touches.Written x.SkippedWrite v past) then ReadsRun
        else Independent

    /// Can the run step over the statements from past up to next?
    member x.Bridges past next = Seq.forall (fun k -> x.Gap past k = Independent) (seq { past .. next - 1 })

    member x.Skip past next =
        let count (d: Dictionary<int, int>) v = d[v] <- d.GetValueOrDefault v + 1
        for k in past .. next - 1 do
            let s = x.Run[k]
            for v in s.Reads do count x.SkippedTouch v
            for v in s.Writes do
                if not (s.Reads.Contains v) then count x.SkippedTouch v
                count x.SkippedWrite v

/// For each statement of other, the last of run alike to one of other's
/// from there on: as far into run as a match starting there can end.
let private reach (run: Statement array) (other: Statement array) =
    let lastAt = Dictionary<int64, int> ()
    other |> Array.iteri (fun j s -> lastAt[s.Key] <- j)
    let furthest = Array.create (other.Length + 1) -1
    run |> Array.iteri (fun i s ->
        match lastAt.TryGetValue s.Key with
        | true, j -> furthest[j] <- max furthest[j] i
        | _ -> ())
    for j in other.Length - 1 .. -1 .. 0 do
        furthest[j] <- max furthest[j] furthest[j + 1]
    furthest

/// The furthest any match found so far ends, of those starting at or
/// before a position.
type private Furthest (size: int) =
    let tree = Array.create (size + 1) -1

    member _.Add start last =
        let mutable p = start + 1
        while p <= size do
            tree[p] <- max tree[p] last
            p <- p + (p &&& -p)

    member _.UpTo start =
        let mutable p, best = start + 1, -1
        while p > 0 do
            best <- max best tree[p]
            p <- p - (p &&& -p)
        best

/// A match as stretches of statements alike in a row: where each starts in
/// either run, and how many it holds.
type private Segments = List<struct (int * int * int)>

/// From each pair of alike statements that starts a stretch of them, where
/// no earlier match stepped to, the match that goes on to the nearest alike
/// pair next, skipping at most maxGap statements on either side and only
/// statements the run can do without. Only matches that skip some are kept:
/// stretches finds those in a row. As there, a start is looked up by its key
/// and the key before it, and a stretch's length found by comparing hashes;
/// a step that skips tries O(maxGap²) pairs. A start goes unwalked where
/// matches found before it, starting no later on each side, end as far as
/// one from there could: longest would drop its match, and every start it
/// would step to goes unwalked too.
let private matches maxGap (a: Statement array) (b: Statement array) =
    let alike i j = i < a.Length && j < b.Length && a[i].Key = b[j].Key
    let keysA, keysB = PrefixHash.stretches (a |> Array.map (fun s -> uint64 s.Key)), PrefixHash.stretches (b |> Array.map (fun s -> uint64 s.Key))
    // how many statements from a[i] and b[j] on are alike
    let alikeFrom i j =
        let mutable shortest, longest = 0, min (a.Length - i) (b.Length - j)
        while shortest < longest do
            let n = (shortest + longest + 1) / 2
            if keysA i n = keysB j n then shortest <- n else longest <- n - 1
        shortest
    // where each statement starts in b, by its key and the key before it,
    // the first statement's apart
    let inB = Dictionary<int64, Dictionary<int64, List<int>>> ()
    let firsts = Dictionary<int64, int> ()
    b |> Array.iteri (fun j s ->
        if j = 0 then firsts[s.Key] <- 0
        else
            let byPrevious =
                match inB.TryGetValue s.Key with
                | true, d -> d
                | _ ->
                    let d = Dictionary<int64, List<int>> ()
                    inB[s.Key] <- d
                    d
            match byPrevious.TryGetValue b[j - 1].Key with
            | true, js -> js.Add j
            | _ -> byPrevious[b[j - 1].Key] <- List [ j ])
    // the skips of a step, fewest first, and as even between the sides as can be
    let steps =
        [| for cost in 1 .. 2 * maxGap do
               for di in [ max 0 (cost - maxGap) .. min cost maxGap ] |> List.sortBy (fun di -> abs (2 * di - cost)) do
                   struct (di, cost - di) |]
    let touchesA, touchesB = lazy (touchesOf a), lazy (touchesOf b)
    let reached = HashSet<struct (int * int)> ()
    let found = List<Segments> ()
    let reachA, reachB = reach a b, reach b a
    let mutable furthestA = -1
    let furthestB = Furthest b.Length
    // The furthest ends only grow, and with j reachA falls and
    // furthestB.UpTo rises: once a start is dropped, so is every later one
    // with the same i and a greater j.
    let dropped i j = reachA[j] <= furthestA && reachB[i] <= furthestB.UpTo j
    let walk i j =
        let segments = Segments ()
        let side run (touches: Lazy<Touches>) from = { Run = run; Touches = touches.Value; From = from; SkippedTouch = Dictionary (); SkippedWrite = Dictionary () }
        let sa, sb = side a touchesA i, side b touchesB j
        let mutable x, y = i, j
        let mutable going = true
        while going do
            let n = alikeFrom x y
            segments.Add (struct (x, y, n))
            let last, lastB = x + n - 1, y + n - 1
            let next =
                steps |> Array.tryPick (fun (struct (di, dj)) ->
                    let i', j' = last + 1 + di, lastB + 1 + dj
                    if alike i' j' && sa.Bridges (last + 1) i' && sb.Bridges (lastB + 1) j' then Some (struct (i', j')) else None)
            match next with
            | Some (struct (i', j')) ->
                sa.Skip (last + 1) i'
                sb.Skip (lastB + 1) j'
                reached.Add (struct (i', j')) |> ignore
                x <- i'
                y <- j'
            | None ->
                going <- false
                if segments.Count > 1 then
                    found.Add segments
                    furthestA <- max furthestA last
                    furthestB.Add j lastB
    let start i j = if not (reached.Contains (struct (i, j))) then walk i j
    if maxGap > 0 then
        for i in 0 .. a.Length - 1 do
            match firsts.TryGetValue a[i].Key with
            | true, j -> if not (dropped i j) then start i j
            | _ -> ()
            match inB.TryGetValue a[i].Key with
            | true, byPrevious ->
                for KeyValue (previous, js) in byPrevious do
                    if i = 0 || previous <> a[i - 1].Key then
                        let mutable k = 0
                        while k < js.Count && not (dropped i js[k]) do
                            start i js[k]
                            k <- k + 1
            | _ -> ()
    found

/// The positions a match holds on either side.
let private sharedOf (segments: Segments) =
    { A = [| for struct (i, _, n) in segments do yield! [ i .. i + n - 1 ] |]
      B = [| for struct (_, j, n) in segments do yield! [ j .. j + n - 1 ] |] }

/// On each side keep the longest match at each start, omitting those
/// contained in a longer one: alike statements can match at many offsets.
let private longest (found: List<Segments>) =
    let first (segments: Segments) = let struct (i, j, _) = segments[0] in struct (i, j)
    let last (segments: Segments) = let struct (i, j, n) = segments[segments.Count - 1] in struct (i + n - 1, j + n - 1)
    let onSide side =
        let mutable past = -1
        [ for m in found |> Seq.sortBy (fun m -> side (first m), -(side (last m))) do
              if side (last m) > past then
                  past <- side (last m)
                  m ]
    onSide (fun (struct (i, _)) -> i) @ onSide (fun (struct (_, j)) -> j) |> List.distinct

/// The statements two runs share: the stretches they hold alike in a row,
/// and the matches that step over statements between alike ones.
let private sharedStretches maxGap (a: Statement array) (b: Statement array) =
    let covered (m: Shared) = Array.exists2 (fun i j -> a[i].Cover <> Cover.None && b[j].Cover <> Cover.None) m.A m.B
    let gapless = [ for struct (i, j, n) in stretches a b -> { A = Array.init n (fun k -> i + k); B = Array.init n (fun k -> j + k) } ]
    let gapped =
        matches maxGap a b
        |> longest
        |> List.map sharedOf
        |> List.filter (fun m -> m.A.Length >= 2 && covered m)
    gapless @ gapped |> List.distinct

/// A statement of one run bound by what its match in the other needs too.
let private both (a: Statement) (b: Statement) =
    { a with
        Cover = min a.Cover b.Cover
        After = max a.After b.After
        Before = max a.Before b.Before
        MostBefore = min a.MostBefore b.MostBefore }

/// A run's statement k of a match, its needs counted in matched statements
/// rather than in the run's: a need that a skipped statement or one past the
/// match would meet can never be met.
let private inMatch (run: Statement array) (at: int array) k =
    let s = run[at[k]]
    let n = at.Length
    let index p = System.Array.BinarySearch (at, p)
    let firstFrom p = let i = index p in if i >= 0 then i else ~~~i
    { s with
        After = if s.After = 0 then 0 else (let i = index (at[k] + s.After) in if i >= 0 then i - k else n)
        Before = if s.Before = 0 then 0 else (let i = index (at[k] - s.Before) in if i >= 0 then k - i else k + 1)
        MostBefore = k - firstFrom (at[k] - s.MostBefore) }

/// The parts of a stretch worth trying, each from a statement up to another:
/// what both clones cover, with and without the statements at its edges, whose
/// lines can be copied only in part, and with all that comes before or after
/// it. One statement more can take more parameters than a pattern may have.
let private ranges (stretch: Statement array) =
    match [ for k in 0 .. stretch.Length - 1 do if stretch[k].Cover = Cover.Whole then k ] with
    | [] -> [ struct (0, stretch.Length) ]
    | whole ->
        let first, past = List.head whole, List.last whole + 1
        [ for low in [ first + 1; first; 0 ] do
              for high in [ past - 1; past; stretch.Length ] do
                  if high - low >= 2 then struct (low, high) ]
        |> List.distinct

/// The parts of a stretch, from low up to high, that can be pulled out whole:
/// in each part between statements no run there can hold, the longest, then
/// those on either side of it, the left side's first. Each is where it starts
/// and its length.
let private movable (stretch: Statement array) low high : struct (int * int) list =
    let found = List<struct (int * int)> ()
    let left = Stack<struct (int * int)> ()
    // A statement that writes to a local from before low, or declares one
    // used from high on, parts the stretch once: searching each run's sides
    // again past it would make many short runs quadratic.
    let holdable e = stretch[e].Before <= e - low && e + stretch[e].After < high
    let parts = List<struct (int * int)> ()
    let mutable from = low
    for e in low .. high do
        if e = high || not (holdable e) then
            if e - from >= 2 then parts.Add (struct (from, e))
            from <- e + 1
    for k in parts.Count - 1 .. -1 .. 0 do left.Push parts[k]
    while left.Count > 0 do
        let struct (low, high) = left.Pop ()
        let mutable start, length = 0, 1
        // Once the remainder cannot beat the best range, stop. A whole
        // movable stretch (the common case) then costs just one pass.
        let mutable s = low
        while s + length < high do
            let mutable needed = s
            let mutable fits = true
            let mutable e = s
            while fits && needed < high && e < high do
                let x = stretch[e]
                needed <- max needed (e + x.After)
                fits <- x.Before <= e - s && e - s <= x.MostBefore
                if fits && needed <= e && e - s + 1 > length then
                    start <- s
                    length <- e - s + 1
                e <- e + 1
            s <- s + 1
        if length >= 2 then
            found.Add (struct (start, length))
            left.Push (struct (start + length, high))
            left.Push (struct (low, start))
    List.ofSeq found

/// How many statements a stretch steps over on one side.
let private skipped (at: int array) start n = at[start + n - 1] - at[start] + 1 - n

/// The runs two copy candidates share, as each has them. A run that steps
/// over statements needs gaps' MinMatched and MinDensity; one that falls
/// short gives way to the gapless runs inside it.
let private sharedAt (gaps: Gaps) a b =
    let dense (m: Shared) start n =
        let fits (at: int array) = float n >= gaps.MinDensity * float (n + skipped at start n)
        n >= gaps.MinMatched && fits m.A && fits m.B
    let slice (m: Shared) start n = { A = Array.sub m.A start n; B = Array.sub m.B start n }
    [ for m in sharedStretches gaps.MaxGap a b do
          let stretch = Array.init m.A.Length (fun k -> both (inMatch a m.A k) (inMatch b m.B k))
          let gapless k = m.A[k + 1] = m.A[k] + 1 && m.B[k + 1] = m.B[k] + 1
          for struct (low, high) in ranges stretch do
              for struct (start, n) in movable stretch low high do
                  if skipped m.A start n + skipped m.B start n = 0 || dense m start n then slice m start n
                  else
                      let mutable from = start
                      for k in start .. start + n - 1 do
                          if k = start + n - 1 || not (gapless k) then
                              for struct (s, length) in movable stretch from (k + 1) do
                                  slice m s length
                              from <- k + 1 ]
    |> List.distinct

// --- in the graph ---------------------------------------------------------

/// Each seed with its definitions as units, those the search holds both of.
let internal located (units: (Place * Term) array) (seeds: Seed list) =
    let at = Dictionary<Place, int> ()
    units |> Array.iteri (fun u (p, _) -> at.TryAdd (p, u) |> ignore)
    [ for s in seeds do
          match at.TryGetValue s.A, at.TryGetValue s.B with
          | (true, a), (true, b) when a < b -> struct (a, s.ALines, b, s.BLines)
          | (true, a), (true, b) when b < a -> struct (b, s.BLines, a, s.ALines)
          | _ -> () ]
    // Clone partners can be listed in both directions. Keep a narrower
    // window match as well as a whole-body match when their spans differ.
    |> List.distinct

let internal unitsIn seeds =
    HashSet<int> (seeds |> Seq.collect (fun (struct (a, _: LineRange list, b, _: LineRange list)) -> [ a; b ]))

/// Each line's first offset in a text.
let private lineStarts (text: string) =
    [| yield 0
       for i in 0 .. text.Length - 1 do
           if text[i] = '\n' then yield i + 1 |]

/// The line, from 1, of an offset.
let private lineAt (starts: int array) offset =
    let i = System.Array.BinarySearch (starts, offset)
    (if i >= 0 then i else ~~~i - 1) + 1

let private remembered (f: 'a -> 'b) =
    let seen = Dictionary<'a, 'b> (HashIdentity.Structural)
    fun x ->
        match seen.TryGetValue x with
        | true, y -> y
        | _ ->
            let y = f x
            seen[x] <- y
            y

/// A run as a class: its statements' classes, and where it occurs.
type private RunClass =
    { Id: int
      Kids: int array
      Slots: TermFlags array
      /// The unit and nodes it first occurs at.
      Unit: int
      Nodes: int array
      Occurrences: HashSet<struct (int * int)>
      Units: List<int>
      /// The statements its occurrences step over, together.
      mutable Gaps: int }

let private extended (g: Graph) (runs: RunClass array) =
    let add (own: 'a array) (f: RunClass -> 'a) = Array.append own (Array.map f runs)
    let flagsOf r =
        let local = if r.Kids |> Array.exists (hasLocal g) then ClassFlags.HasLocal else ClassFlags.None
        ClassFlags.Root ||| local
    let statements = Dictionary<int, int array> ()
    for r in runs do statements[r.Id] <- r.Nodes
    { Label = add g.Label (fun _ -> Terms.runLabel)
      Kids = add g.Kids _.Kids
      Slots = add g.Slots _.Slots
      Flags = add g.Flags flagsOf
      Weight = add g.Weight (fun _ -> 0)
      Size = add g.Size (fun r -> r.Kids |> Array.sumBy (fun k -> g.Size[k]))
      Occurrences = add g.Occurrences _.Occurrences.Count
      Roots = add g.Roots _.Occurrences.Count
      First = add g.First (fun r -> struct (r.Unit, r.Nodes[0]))
      Units = add g.Units _.Units
      Own = g.Own
      Statements = statements }

/// The graph with a class for each run copy candidates share, the pairs of
/// them to anti-unify, and how many statements each run class's
/// occurrences step over on average.
let internal add (g: Graph) (rigid: int64 array) (nodeClasses: Dictionary<int, int array>) minSize (gaps: Gaps) (units: (Place * Term) array) (read: string -> string) seeds =
    let ids = Dictionary<struct (int * int array * TermFlags array), RunClass> (KidsComparer ())
    let classes = List<RunClass> ()
    let classOf u (run: Statement array) (at: int array) =
        let matched = at |> Array.map (fun k -> run[k])
        let nodes = matched |> Array.map _.Node
        let kids = matched |> Array.map _.Class
        let slots = nodes |> Array.map (fun n -> slotOf (snd units[u]).Flags[n])
        let key = struct (Terms.runLabel, kids, slots)
        let r =
            match ids.TryGetValue key with
            | true, r -> r
            | _ ->
                let r = { Id = g.Own + classes.Count; Kids = kids; Slots = slots; Unit = u; Nodes = nodes; Occurrences = HashSet (); Units = List (); Gaps = 0 }
                ids[key] <- r
                classes.Add r
                r
        if r.Occurrences.Add (struct (u, nodes[0])) then
            r.Units.Add u
            r.Gaps <- r.Gaps + skipped at 0 at.Length
        r.Id
    let starts = remembered (read >> lineStarts)
    let runs =
        remembered (fun (struct (u, lines)) ->
            let place, term = units[u]
            // a file changed since it was measured has no runs to offer
            try runsAround term nodeClasses[u] rigid (fun offset -> lineAt (starts place.Path) offset) lines with _ -> [])
    // What two runs share depends on their statements' rigid keys and needs,
    // not on where they are: runs alike in that are compared once.
    // the pairs of keys a run holds at most MaxGap statements apart
    let nearby (keys: int64 array) =
        HashSet [ for k in 0 .. keys.Length - 1 do
                      for d in 1 .. gaps.MaxGap + 1 do
                          if k + d < keys.Length then struct (keys[k], keys[k + d]) ]
    let alike =
        remembered (fun (struct (u, lines)) ->
            let flags = (snd units[u]).Flags
            runs (struct (u, lines))
            |> List.groupBy (Array.map (fun s -> struct (s.Key, s.Cover, s.After, s.Before, s.MostBefore, slotOf flags[s.Node])))
            |> List.map (fun (keys, same) -> nearby (keys |> Array.map (fun (struct (k, _, _, _, _, _)) -> k)), same)
            |> Array.ofList)
    // runs alike in keys and needs can differ in what they skip reads or
    // writes: each steps over statements only where its own allow
    let bridges (run: Statement array) (at: int array) =
        let seen = Seen.Of run[at[0]]
        let mutable ok = true
        for k in 1 .. at.Length - 1 do
            if ok then
                ok <- seen.Bridges run (at[k - 1] + 1) at[k]
                seen.Add run[at[k]]
        ok
    let classesOf u (same: Statement array list) (at: int array) =
        same |> List.filter (fun run -> bridges run at) |> List.map (fun run -> classOf u run at) |> List.distinct |> Array.ofList
    // Each class meets its twin, if the other side has one, and a few others
    // to generalize with, as candidate pairs do: all of them against all
    // would be quadratic in a long run of alike blocks.
    let partners (ca: int array) (cb: int array) =
        let inB = HashSet<int> cb
        [| for c in ca do if inB.Contains c then struct (c, c)
           for x in 0 .. max ca.Length cb.Length - 1 do
               for k in 0 .. min AntiUnification.window cb.Length - 1 do
                   struct (ca[x % ca.Length], cb[(x + k) % cb.Length]) |]
    let pairs =
        [| for struct (ua, linesA, ub, linesB) in seeds do
               for keysA, sameA in alike (struct (ua, linesA)) do
                   for keysB, sameB in alike (struct (ub, linesB)) do
                       // a shared stretch holds two alike statements at most MaxGap apart
                       if keysA.Overlaps keysB then
                           let a, b = sameA.Head, sameB.Head
                           for m in sharedAt gaps a b do
                               if m.A |> Array.sumBy (fun k -> g.Size[a[k].Class]) >= minSize then
                                   let ca, cb = classesOf ua sameA m.A, classesOf ub sameB m.B
                                   if ca.Length > 0 && cb.Length > 0 then yield! partners ca cb |]
    let gapsPerUse = Dictionary<int, float> ()
    for r in classes do
        if r.Gaps > 0 then gapsPerUse[r.Id] <- float r.Gaps / float r.Occurrences.Count
    extended g (classes.ToArray ()), Array.distinct pairs, gapsPerUse

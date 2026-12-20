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
      MostBefore: int }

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

/// Each statement's After, Before and MostBefore.
let private needs (t: Term) (ends: int array) (nodes: int array) =
    let after = Array.zeroCreate nodes.Length
    let before = Array.zeroCreate nodes.Length
    let mostBefore = Array.create nodes.Length System.Int32.MaxValue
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
                if declares && has TermFlags.Outlives flags then boundAt[local] <- j
                else
                    inner.Push (struct ((if scopes.Count > 0 then scopes.Peek () else ends[node]), local))
                    shadowed[local] <- shadowed.GetValueOrDefault local + 1
            elif has TermFlags.Local flags && not (has TermFlags.Hole flags) && shadowed.GetValueOrDefault local = 0 then
                before[j] <- max before[j] (match boundAt.TryGetValue local with | true, k -> j - k | _ -> System.Int32.MaxValue)
            if has TermFlags.Local flags then
                match declaredAt.TryGetValue local with
                | true, k -> after[k] <- j - k
                | _ -> ()
                namedAt[local] <- j)
    after, before, mostBefore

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
                  let after, before, mostBefore = needs t ends nodes
                  let statement j =
                      { Node = nodes[j]
                        Class = classes[nodes[j]]
                        Key = rigid[classes[nodes[j]]]
                        Cover = covers[j]
                        After = after[j]
                        Before = before[j]
                        MostBefore = mostBefore[j] }
                  let mutable from = 0
                  for j in 0 .. nodes.Length do
                      if j = nodes.Length || not (movable nodes[j]) then
                          let run = Array.init (j - from) (fun k -> statement (from + k))
                          if run.Length >= 2 && run |> Array.exists (fun s -> s.Cover <> Cover.None) then run
                          from <- j + 1 ]

// --- what two runs share --------------------------------------------------

/// A prime modulus for hashing sequences: 2^61 - 1.
let private prime = (1UL <<< 61) - 1UL

let private radix = 0x9E3779B97F4A7C1UL % prime

let private times (x: uint64) (y: uint64) =
    let mutable low = 0UL
    let high = System.Math.BigMul (x, y, &low)
    // 2^64 is 8 modulo 2^61 - 1
    let r = (low &&& prime) + (low >>> 61) + (high <<< 3)
    let r = (r &&& prime) + (r >>> 61)
    if r >= prime then r - prime else r

let private minus (x: uint64) (y: uint64) = if x >= y then x - y else x + prime - y

/// The hash of each stretch of values, by where it starts and its length:
/// equal stretches, of this sequence or another, hash alike.
let private hashes (values: uint64 array) =
    let prefix = Array.zeroCreate (values.Length + 1)
    let power = Array.zeroCreate (values.Length + 1)
    power[0] <- 1UL
    for k in 0 .. values.Length - 1 do
        prefix[k + 1] <- (times prefix[k] radix + values[k] % prime) % prime
        power[k + 1] <- times power[k] radix
    fun start length -> minus prefix[start + length] (times prefix[start] power[length])

/// What a statement needs of a run, as one value.
let private needsOf (s: Statement) = uint64 (uint32 (System.HashCode.Combine (s.Cover, s.After, s.Before, s.MostBefore)))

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
    let keysA, keysB = hashes (a |> Array.map (fun s -> uint64 s.Key)), hashes (b |> Array.map (fun s -> uint64 s.Key))
    let needsA, needsB = hashes (Array.map needsOf a), hashes (Array.map needsOf b)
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

/// A statement of one run bound by what its match in the other needs too.
let private both (a: Statement) (b: Statement) =
    { a with
        Cover = min a.Cover b.Cover
        After = max a.After b.After
        Before = max a.Before b.Before
        MostBefore = min a.MostBefore b.MostBefore }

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

/// The runs two copy candidates share, as each has them.
let private sharedAt a b =
    [ for struct (i, j, length) in stretches a b do
          let stretch = Array.init length (fun k -> both a[i + k] b[j + k])
          for struct (low, high) in ranges stretch do
              for struct (start, n) in movable stretch low high do
                  struct (i + start, j + start, n) ]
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
      Units: List<int> }

let private extended (g: Graph) (runs: RunClass array) =
    let add (own: 'a array) (f: RunClass -> 'a) = Array.append own (Array.map f runs)
    let flagsOf r =
        let local = if r.Kids |> Array.exists (hasLocal g) then ClassFlags.HasLocal else ClassFlags.None
        ClassFlags.Root ||| ClassFlags.Wrapper ||| local
    let statements = Dictionary<int, int array> ()
    for r in runs do statements[r.Id] <- r.Nodes
    { Label = add g.Label (fun _ -> Terms.runLabel)
      Kids = add g.Kids _.Kids
      Slots = add g.Slots _.Slots
      Flags = add g.Flags flagsOf
      Size = add g.Size (fun r -> r.Kids |> Array.sumBy (fun k -> g.Size[k]))
      Occurrences = add g.Occurrences _.Occurrences.Count
      Roots = add g.Roots _.Occurrences.Count
      First = add g.First (fun r -> struct (r.Unit, r.Nodes[0]))
      Units = add g.Units _.Units
      Own = g.Own
      Statements = statements }

/// The graph with a class for each run copy candidates share, and the pairs of
/// them to anti-unify.
let internal add (g: Graph) (rigid: int64 array) (nodeClasses: Dictionary<int, int array>) minSize (units: (Place * Term) array) (read: string -> string) seeds =
    let ids = Dictionary<struct (int * int array * TermFlags array), RunClass> (KidsComparer ())
    let classes = List<RunClass> ()
    let classOf u (run: Statement array) =
        let nodes = run |> Array.map _.Node
        let kids = run |> Array.map _.Class
        let slots = nodes |> Array.map (fun n -> slotOf (snd units[u]).Flags[n])
        let key = struct (Terms.runLabel, kids, slots)
        let r =
            match ids.TryGetValue key with
            | true, r -> r
            | _ ->
                let r = { Id = g.Own + classes.Count; Kids = kids; Slots = slots; Unit = u; Nodes = nodes; Occurrences = HashSet (); Units = List () }
                ids[key] <- r
                classes.Add r
                r
        if r.Occurrences.Add (struct (u, nodes[0])) then r.Units.Add u
        r.Id
    let starts = remembered (read >> lineStarts)
    let runs =
        remembered (fun (struct (u, lines)) ->
            let place, term = units[u]
            // a file changed since it was measured has no runs to offer
            try runsAround term nodeClasses[u] rigid (fun offset -> lineAt (starts place.Path) offset) lines with _ -> [])
    // What two runs share depends on their statements' rigid keys and needs,
    // not on where they are: runs alike in that are compared once.
    let alike =
        remembered (fun (struct (u, lines)) ->
            let flags = (snd units[u]).Flags
            runs (struct (u, lines))
            |> List.groupBy (Array.map (fun s -> struct (s.Key, s.Cover, s.After, s.Before, s.MostBefore, slotOf flags[s.Node])))
            |> List.map (fun (keys, same) -> HashSet (keys |> Array.map (fun (struct (k, _, _, _, _, _)) -> k) |> Array.pairwise), same)
            |> Array.ofList)
    let classesOf u (same: Statement array list) i n =
        same |> List.map (fun run -> classOf u (Array.sub run i n)) |> List.distinct |> Array.ofList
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
                       // a shared stretch holds two statements in a row alike
                       if keysA.Overlaps keysB then
                           let a, b = sameA.Head, sameB.Head
                           for struct (i, j, n) in sharedAt a b do
                               if Array.sumBy (fun s -> g.Size[s.Class]) (Array.sub a i n) >= minSize then
                                   yield! partners (classesOf ua sameA i n) (classesOf ub sameB j n) |]
    extended g (classes.ToArray ()), Array.distinct pairs

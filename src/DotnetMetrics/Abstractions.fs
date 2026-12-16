/// Abstraction opportunities: code shapes that recur across definitions with
/// different arguments, often enough that one method could replace them.
/// Ported from jolt-metrics' metrics.abstraction, itself after babble (Cao,
/// Kunkel, Nandi, Willsey, Tatlock and Polikarpova, POPL 2023) and Stitch
/// (Bowers, Olausson, Wong, Grand, Tenenbaum, Ellis and Solar-Lezama, POPL
/// 2023), without the e-graph: no rewrites are needed once the front end has
/// seen through parentheses and this., so every body goes into one
/// hash-consed tree and equal subtrees are one class.
///
/// Pairs of classes are anti-unified (Plotkin, A Note on Inductive
/// Generalisation, 1970): the most specific pattern both fit, the same pair of
/// differing subtrees always the same variable. A variable may stand only
/// where a parameter could; a local is never kept concrete, and a local the
/// pattern declares stays a local of the new method. Pairs are only made
/// inside a bucket of classes that agree wherever no variable may stand, the
/// only ones that can anti-unify, sorted by a sketch of their shape, each
/// with its next few neighbours (Hernández and Stolfo's sorted neighbourhood,
/// SIGMOD 1995). Patterns are matched back over the
/// classes, scored as Stitch does, and taken greedily, each spending the code
/// it covers.
///
/// What a pattern saves is measured in bits, after Allamanis and Sutton's
/// idiom mining (FSE 2014) and Allamanis, Barr, Bird, Devanbu, Marron and
/// Sutton's loop idioms (TSE 2018): a node counts by how unlikely the code's
/// own grammar finds it where it stands, so syntax the grammar dictates, and
/// shapes any C# code is full of, are worth little.
///
/// Full references: docs/references.md, entries 39 to 44.
module DotnetMetrics.Abstractions

open System
open System.Collections.Generic
open System.Text.RegularExpressions

/// The fewest syntax nodes a pattern can have.
let minSize = 8

/// The most parameters a pattern can take.
let maxArity = 4

/// How many sorted neighbours each class is paired with.
let window = 8

/// How deep anti-unification goes.
let depth = 16

/// How many opportunities the result keeps.
let maxResults = 50

/// The fewest uses that make a pattern worth a method.
let minUses = 2

/// What a search looks for: the project's abstractions thresholds.
type Search = { MinSize: int; MaxArity: int; MinUses: int; MaxResults: int }

/// The nodes a method's definition costs beyond its body and a node per
/// parameter, as Stitch counts them.
let definitionNodes = 3

/// How deep a class's shape is sketched for sorting.
let sketchDepth = 3

/// How many pairs one task anti-unifies.
let pairsPerTask = 512

/// The command-line flag that skips the search.
[<Literal>]
let SkipFlag = "--no-abstractions"

/// What a pattern shows when every file it is used in changed after it was read.
let sourceChanged = "(its source changed after it was read)"

/// What extracting a pattern of so many bits and parameters, used uses times,
/// saves in bits: each use is then the choice of the new method among the
/// nodes of its kind, its arguments staying; the definition costs the pattern
/// and, as in Stitch, a node per parameter and definitionNodes more, at perNode bits a node.
let saving (bits: float) (nodesOfKind: int64) (perNode: float) arity uses =
    let choice = Math.Log2 (float nodesOfKind / float uses)
    float uses * (bits - choice) - (bits + float (arity + definitionNodes) * perNode)

// --- the graph ------------------------------------------------------------

/// What a class is, as its occurrences' TermFlags say and its children add.
[<Flags>]
type private ClassFlags =
    | None = 0uy
    | Local = 1uy
    /// It can be pulled out somewhere.
    | Root = 2uy
    | Wrapper = 4uy
    /// A local stands somewhere inside it.
    | HasLocal = 8uy

/// A class's key: its label, children, and which of them stand in a hole or
/// declare a local. Equal children in different slots, a hole in one and
/// written to in another, are different classes.
type private KidsComparer () =
    interface IEqualityComparer<struct (int * int array * TermFlags array)> with
        member _.Equals (struct (l1, k1, s1), struct (l2, k2, s2)) =
            l1 = l2 && ReadOnlySpan(k1).SequenceEqual (ReadOnlySpan k2) && ReadOnlySpan(s1).SequenceEqual (ReadOnlySpan s2)
        member _.GetHashCode (struct (l, k, s)) =
            let mutable h = HashCode ()
            h.Add l
            for x in k do h.Add x
            for x in s do h.Add x
            h.ToHashCode ()

/// Every body's subtrees, equal ones one class.
type private Graph =
    { Label: int array
      Kids: int array array
      /// Per child: whether a variable may stand there, and whether it declares a local.
      Slots: TermFlags array array
      Flags: ClassFlags array
      Size: int array
      Occurrences: int array
      /// How many of those could be pulled out: an expression written to, say, can't.
      Roots: int array
      /// The unit and node each class can first be pulled out at, else first occurs at.
      First: struct (int * int) array
      /// The units each class of at least minSize can be pulled out in, once per occurrence.
      Units: List<int> array }

let private flagged (f: ClassFlags) (x: ClassFlags) = x &&& f <> ClassFlags.None

let private has (f: TermFlags) (x: TermFlags) = x &&& f <> TermFlags.None

/// The graph, and for each unit in recorded the class of each of its nodes.
let private graphOf minSize (terms: Term array) (recorded: HashSet<int>) =
    let nodeClasses = Dictionary<int, int array> ()
    let ids = Dictionary<struct (int * int array * TermFlags array), int> (KidsComparer ())
    let label, kids, slots, flags, size, occurrences, roots, first = List<int> (), List<int array> (), List<TermFlags array> (), List<ClassFlags> (), List<int> (), List<int> (), List<int> (), List<struct (int * int)> ()
    let units = List<List<int>> ()
    let stack = Stack<struct (int * int)> ()
    for u in 0 .. terms.Length - 1 do
        let t = terms[u]
        let classes = if recorded.Contains u then Array.zeroCreate t.Labels.Length else null
        if not (isNull classes) then nodeClasses[u] <- classes
        for i in t.Labels.Length - 1 .. -1 .. 0 do
            let n = t.Children[i]
            let ks = Array.zeroCreate n
            let ss = Array.zeroCreate n
            for j in 0 .. n - 1 do
                let struct (c, node) = stack.Pop ()
                ks[j] <- c
                ss[j] <- t.Flags[node] &&& (TermFlags.Hole ||| TermFlags.Binder)
            let own = t.Flags[i]
            let key = struct (t.Labels[i], ks, ss)
            let id =
                match ids.TryGetValue key with
                | true, id -> id
                | _ ->
                    let id = label.Count
                    ids[key] <- id
                    label.Add t.Labels[i]
                    kids.Add ks
                    slots.Add ss
                    let local = has TermFlags.Local own || ks |> Array.exists (fun k -> flagged ClassFlags.HasLocal flags[k])
                    flags.Add (
                        (if has TermFlags.Local own then ClassFlags.Local else ClassFlags.None)
                        ||| (if has TermFlags.Wrapper own then ClassFlags.Wrapper else ClassFlags.None)
                        ||| (if local then ClassFlags.HasLocal else ClassFlags.None)
                    )
                    size.Add ((if has TermFlags.Wrapper own then 0 else 1) + (ks |> Array.sumBy (fun k -> size[k])))
                    occurrences.Add 0
                    roots.Add 0
                    first.Add (struct (u, i))
                    units.Add null
                    id
            occurrences[id] <- occurrences[id] + 1
            if has TermFlags.Root own then
                if roots[id] = 0 then first[id] <- struct (u, i)
                roots[id] <- roots[id] + 1
                flags[id] <- flags[id] ||| ClassFlags.Root
                if size[id] >= minSize then
                    if isNull units[id] then units[id] <- List<int> ()
                    units[id].Add u
            if not (isNull classes) then classes[i] <- id
            stack.Push (struct (id, i))
        stack.Clear ()
    { Label = label.ToArray ()
      Kids = kids.ToArray ()
      Slots = slots.ToArray ()
      Flags = flags.ToArray ()
      Size = size.ToArray ()
      Occurrences = occurrences.ToArray ()
      Roots = roots.ToArray ()
      First = first.ToArray ()
      Units = units.ToArray () },
    nodeClasses

let private isLocal (g: Graph) c = flagged ClassFlags.Local g.Flags[c]
let private hasLocal (g: Graph) c = flagged ClassFlags.HasLocal g.Flags[c]

// --- anti-unification -----------------------------------------------------

/// A pattern as anti-unification builds it: a class kept whole, the variable
/// for a pair of classes, or a node over child patterns.
type private Pat =
    | Whole of int
    | Var of int64
    | Node of label: int * wrapper: bool * kids: Pat array

/// What a pattern needs: its variables, those it declares, and those standing
/// where a parameter cannot.
type private Needs =
    { Vars: Set<int64>
      Binders: Set<int64>
      Bad: Set<int64> }

let private noNeeds = { Vars = Set.empty; Binders = Set.empty; Bad = Set.empty }

let private arityOf (n: Needs) = (n.Vars - n.Binders).Count

let private combine a b =
    { Vars = a.Vars + b.Vars; Binders = a.Binders + b.Binders; Bad = a.Bad + b.Bad }

/// A pair of classes as one key, a in the high half and b in the low.
let private pairKey (a: int) (b: int) = (int64 a <<< 32) ||| int64 (uint32 b)

let private pairOf (k: int64) = int (k >>> 32), int (uint32 k)

/// Anti-unifies pairs of classes, remembering the pairs it has seen.
type private Unifier (g: Graph, maxArity: int) =
    let memo = Dictionary<struct (int * int * int * TermFlags), struct (Pat * Needs) voption> ()

    let var a b (slot: TermFlags) =
        let k = pairKey a b
        let needs =
            { Vars = Set.singleton k
              Binders = (if has TermFlags.Binder slot then Set.singleton k else Set.empty)
              Bad = (if has TermFlags.Hole slot || has TermFlags.Binder slot then Set.empty else Set.singleton k) }
        ValueSome (struct (Var k, needs))

    let sameShape a b = g.Label[a] = g.Label[b] && g.Kids[a].Length = g.Kids[b].Length

    let rec au d a b (slot: TermFlags) =
        if a = b && not (hasLocal g a) then ValueSome (struct (Whole a, noNeeds))
        elif isLocal g a && isLocal g b then var a b slot
        else
            let key = struct (a, b, d, slot)
            match memo.TryGetValue key with
            | true, r -> r
            | _ ->
                let fallback () = if has TermFlags.Hole slot then var a b slot else ValueNone
                let r =
                    if d = 0 || isLocal g a || isLocal g b || not (sameShape a b) then fallback ()
                    else
                        match node d a b with
                        | ValueSome r -> ValueSome r
                        | ValueNone -> fallback ()
                memo[key] <- r
                r

    /// The node over a and b's children's patterns, if each child has one and
    /// it takes few enough parameters.
    and node d a b =
        let ka, kb, slots = g.Kids[a], g.Kids[b], g.Slots[a]
        let kids = Array.zeroCreate ka.Length
        let mutable needs = noNeeds
        let mutable ok = true
        let mutable i = 0
        while ok && i < ka.Length do
            match au (d - 1) ka[i] kb[i] slots[i] with
            | ValueSome (struct (p, n)) ->
                kids[i] <- p
                needs <- combine needs n
                ok <- arityOf needs <= maxArity
            | ValueNone -> ok <- false
            i <- i + 1
        if ok then ValueSome (struct (Node (g.Label[a], flagged ClassFlags.Wrapper g.Flags[a], kids), needs)) else ValueNone

    /// The most specific pattern a and b share, rooted in a node.
    member _.Root (a, b) = if sameShape a b then node depth a b else ValueNone

// --- patterns -------------------------------------------------------------

/// A pattern with its variables numbered by first appearance.
type Pattern =
    | PWhole of int
    | PVar of int
    | PNode of int * Pattern array

type private Shaped =
    { Pattern: Pattern
      Size: int
      Arity: int
      /// The variables that are locals the pattern declares.
      Binders: int array }

let rec private sizeOf (g: Graph) =
    function
    | Whole c -> g.Size[c]
    | Var _ -> 0
    | Node (_, wrapper, kids) -> (if wrapper then 0 else 1) + Array.sumBy (sizeOf g) kids

/// The pattern, its variables numbered, and the number each variable got.
let private numbered (p: Pat) =
    let seen = Dictionary<int64, int> ()
    let rec walk =
        function
        | Whole c -> PWhole c
        | Var k ->
            match seen.TryGetValue k with
            | true, i -> PVar i
            | _ ->
                seen[k] <- seen.Count
                PVar (seen.Count - 1)
        | Node (l, _, kids) -> PNode (l, Array.map walk kids)
    let pattern = walk p
    pattern, seen

/// The labels of the locals c uses.
let private localsIn (g: Graph) c =
    let found = HashSet<int> ()
    let seen = HashSet<int> ()
    let todo = Stack<int> [ c ]
    while todo.Count > 0 do
        let c = todo.Pop ()
        if seen.Add c then
            if isLocal g c then found.Add g.Label[c] |> ignore
            elif hasLocal g c then for k in g.Kids[c] do todo.Push k
    found

/// Does a parameter of the pattern use a local the pattern declares? Then it
/// can't be passed in: the local exists only inside the new method.
let private escapes (g: Graph) (needs: Needs) =
    if needs.Binders.IsEmpty then false
    else
        let declaredA = needs.Binders |> Seq.map (fun k -> g.Label[fst (pairOf k)]) |> HashSet
        let declaredB = needs.Binders |> Seq.map (fun k -> g.Label[snd (pairOf k)]) |> HashSet
        (needs.Vars - needs.Binders)
        |> Seq.exists (fun k ->
            let a, b = pairOf k
            (hasLocal g a && (localsIn g a).Overlaps declaredA) || (hasLocal g b && (localsIn g b).Overlaps declaredB))

/// The pattern if it is worth a method: big enough, with few enough
/// parameters, each standing where a parameter can and none using what the
/// pattern declares.
let private shaped (g: Graph) minSize (struct (p: Pat, needs: Needs)) =
    let size = sizeOf g p
    if size < minSize || not (needs.Bad - needs.Binders).IsEmpty || escapes g needs then None
    else
        let pattern, number = numbered p
        Some
            { Pattern = pattern
              Size = size
              Arity = arityOf needs
              Binders = needs.Binders |> Seq.map (fun k -> number[k]) |> Array.ofSeq }

// --- candidates -----------------------------------------------------------

/// Labels by a hash of their text: their ids depend on the order files were
/// read in, and what is built from them must not.
let private labelHashes () =
    let stable = Dictionary<int, int64> ()
    fun l ->
        match stable.TryGetValue l with
        | true, h -> h
        | _ ->
            let h = Fnv.text Fnv.offset (Terms.labelText l)
            stable[l] <- h
            h

/// A class's shape to depth d, locals blanked and what lies deeper cut off,
/// for sorting copies together.
let rec private sketch (g: Graph) (labelHash: int -> int64) (out: Text.StringBuilder) c d =
    if isLocal g c then out.Append '_' |> ignore
    elif d = 0 then out.Append '.' |> ignore
    else
        out.Append(labelHash g.Label[c]).Append '(' |> ignore
        for k in g.Kids[c] do sketch g labelHash out k (d - 1)
        out.Append ')' |> ignore

/// What stands in a rigid key for a child a variable may take, and for a local.
type private Unfixed =
    | Hole = 1L
    | Local = 2L

/// Each class's rigid key: what two classes must share for anti-unification
/// to pair them. Where no variable may stand, as at what a call calls, a
/// member's name or a type, it fails unless both are locals or the same
/// node over children that match again. So the key is the label, the number
/// of children, and down every child not a hole the same, any local alike.
/// Classes come after their children, so one pass makes every key.
let private rigidKeys (g: Graph) labelHash =
    let keys = Array.zeroCreate g.Label.Length
    for c in 0 .. g.Label.Length - 1 do
        let mutable h = Fnv.step (labelHash g.Label[c]) (int64 g.Kids[c].Length)
        g.Kids[c] |> Array.iteri (fun i k ->
            let part =
                if has TermFlags.Hole (g.Slots[c][i]) then int64 Unfixed.Hole
                elif isLocal g k then int64 Unfixed.Local
                else keys[k]
            h <- Fnv.step h part)
        keys[c] <- h
    keys

let private candidatePairs (g: Graph) labelHash (rigid: int64 array) (ids: int array) window minUses =
    let buckets = Dictionary<int64, List<int>> ()
    for c in ids do
        let k = rigid[c]
        match buckets.TryGetValue k with
        | true, l -> l.Add c
        | _ -> buckets[k] <- List<int> [ c ]
    let pairs = List<struct (int * int)> ()
    for c in ids do
        if g.Roots[c] >= minUses then pairs.Add (struct (c, c))
    let out = Text.StringBuilder ()
    for bucket in buckets.Values do
        if bucket.Count > 1 then
            let sorted =
                bucket.ToArray ()
                |> Array.map (fun c ->
                    out.Clear () |> ignore
                    sketch g labelHash out c sketchDepth
                    struct (out.ToString (), c))
                |> Array.sortWith (fun (struct (s1, c1)) (struct (s2, c2)) -> match String.CompareOrdinal (s1, s2) with 0 -> compare c1 c2 | n -> n)
            for i in 0 .. sorted.Length - 1 do
                let struct (_, a) = sorted[i]
                for j in i + 1 .. min (sorted.Length - 1) (i + window) do
                    let struct (_, b) = sorted[j]
                    pairs.Add (struct (a, b))
    pairs.ToArray ()

/// Each node's index past its subtree.
let private ends (t: Term) =
    let e = Array.zeroCreate t.Labels.Length
    let stack = Stack<int> ()
    for i in t.Labels.Length - 1 .. -1 .. 0 do
        let mutable last = i + 1
        for _ in 1 .. t.Children[i] do last <- stack.Pop ()
        e[i] <- last
        stack.Push e[i]
    e

// --- statement runs --------------------------------------------------------

/// The lines a clone shares with one partner, in each of the two definitions.
type Seed = { A: Place; ALines: LineRange list; B: Place; BLines: LineRange list }

let private runLabel = Terms.label (string Terms.MadeUp.Run)

/// A sequence's statements, read through the sequences its last one nests,
/// as F# nests a; b; c; each of those goes in chained.
let private elements (t: Term) (ends: int array) (chained: HashSet<int>) i =
    let out = List<int> ()
    let mutable node = i
    let mutable going = true
    while going do
        let kids = List<int> ()
        let mutable k = node + 1
        for _ in 1 .. t.Children[node] do
            kids.Add k
            k <- ends[k]
        if kids.Count = 2 && has TermFlags.Sequence t.Flags[kids[1]] then
            out.Add kids[0]
            node <- kids[1]
            chained.Add node |> ignore
        else
            out.AddRange kids
            going <- false
    out.ToArray ()

/// How much of an element lies in the lines its clone shares.
type private Cover =
    | None = 0
    | Part = 1
    | Whole = 2

/// Consecutive elements of a sequence that can be pulled out, if those that
/// declare locals go with the code using them.
type private Run =
    { Nodes: int array
      Covers: Cover array
      /// Per element, the last element, from the run's first, using a local it
      /// declares: itself if none does, and past the run's end if code after it does.
      LastUse: int array
      /// Per element, the last element before it naming a local it declares,
      /// another one it shadows: negative if none in the run does.
      Shadowed: int array
      /// Per element, the last element the run can start at and still declare the
      /// locals this one writes to or calls: negative if it can't.
      From: int array }

/// What Run says of each element, over the whole sequence.
let private reach (t: Term) (ends: int array) (es: int array) =
    let last = Array.init es.Length id
    let shadowed = Array.create es.Length -1
    let declaredAt = Dictionary<int, int> ()
    let namedAt = Dictionary<int, int> ()
    let boundAt = Dictionary<int, int> ()
    let from = Array.init es.Length id
    for j in 0 .. es.Length - 1 do
        // what a nested block's statements leave behind ends with the block
        let declares = has TermFlags.Declares t.Flags[es[j]]
        for i in es[j] .. ends[es[j]] - 1 do
            if declares && has TermFlags.Outlives t.Flags[i] then
                match namedAt.TryGetValue t.Labels[i] with
                | true, k when k < j -> shadowed[j] <- max shadowed[j] k
                | _ -> ()
                declaredAt[t.Labels[i]] <- j
            if has TermFlags.Binder t.Flags[i] then boundAt[t.Labels[i]] <- j
            elif has TermFlags.Local t.Flags[i] && not (has TermFlags.Hole t.Flags[i]) then
                from[j] <- min from[j] (boundAt.GetValueOrDefault (t.Labels[i], -1))
            if has TermFlags.Local t.Flags[i] then
                match declaredAt.TryGetValue t.Labels[i] with
                | true, k -> last[k] <- j
                | _ -> ()
                namedAt[t.Labels[i]] <- j
    last, shadowed, from

/// The runs of at least two consecutive elements that can be pulled out and
/// hold some of lines. A run goes on past lines: they stop short of a
/// statement that differs near its end, though it fits the same pattern.
let private runsAround (t: Term) (lineOf: int -> int) (lines: LineRange list) =
    let ends = ends t
    let movable e = has (TermFlags.Root ||| TermFlags.Declares) t.Flags[e]
    let cover e =
        let first, last = lineOf t.Starts[e], lineOf (t.Starts[e] + max 0 (t.Lengths[e] - 1))
        if lines |> List.exists (fun r -> r.FromLine <= first && last <= r.ToLine) then Cover.Whole
        elif lines |> List.exists (fun r -> r.FromLine <= last && first <= r.ToLine) then Cover.Part
        else Cover.None
    let chained = HashSet<int> ()
    [ for i in 0 .. t.Labels.Length - 1 do
          if t.Children[i] >= 2 && has TermFlags.Sequence t.Flags[i] && not (chained.Contains i) then
              let es = elements t ends chained i
              let covers = es |> Array.map (fun e -> if movable e then cover e else Cover.None)
              if covers |> Array.exists (fun c -> c <> Cover.None) then
                  let last, shadowed, writable = reach t ends es
                  let mutable from = 0
                  for j in 0 .. es.Length do
                      if j = es.Length || not (movable es[j]) then
                          if j - from >= 2 && Array.exists (fun c -> c <> Cover.None) covers[from .. j - 1] then
                              let start = from
                              { Nodes = es[start .. j - 1]
                                Covers = covers[start .. j - 1]
                                LastUse = last[start .. j - 1] |> Array.map (fun k -> k - start)
                                Shadowed = shadowed[start .. j - 1] |> Array.map (fun k -> k - start)
                                From = writable[start .. j - 1] |> Array.map (fun k -> k - start) }
                          from <- j + 1 ]

/// The longest stretch two runs hold alike, by their elements' rigid keys,
/// around an element both clones cover: where it starts in each, and its length.
let private longestAlike (a: Run) (keysA: int64 array) (b: Run) (keysB: int64 array) =
    let mutable best = struct (0, 0, 0)
    let previous = Array.zeroCreate (keysB.Length + 1)
    let current = Array.zeroCreate (keysB.Length + 1)
    let covered = Array.zeroCreate (keysB.Length + 1)
    let coveredNow = Array.zeroCreate (keysB.Length + 1)
    for i in 1 .. keysA.Length do
        for j in 1 .. keysB.Length do
            let alike = keysA[i - 1] = keysB[j - 1]
            current[j] <- if alike then previous[j - 1] + 1 else 0
            coveredNow[j] <- alike && (covered[j - 1] || (a.Covers[i - 1] <> Cover.None && b.Covers[j - 1] <> Cover.None))
            let struct (_, _, n) = best
            if coveredNow[j] && current[j] > n then best <- struct (i - current[j], j - current[j], current[j])
        Array.blit current 0 previous 0 current.Length
        Array.blit coveredNow 0 covered 0 covered.Length
    best

/// The parts of n elements alike, a's from i and b's from j, worth trying: what
/// both clones cover, with and without the statements at its edges, whose lines
/// can be copied only in part, and with what comes before or after it, up to
/// all n. One statement more can take more parameters than a pattern may have.
let private reaches (a: Run) i (b: Run) j n =
    let both least = [ for k in 0 .. n - 1 do if a.Covers[i + k] >= least && b.Covers[j + k] >= least then k ]
    match both Cover.Whole with
    | [] -> [ struct (0, n) ]
    | whole ->
        let first, past = List.head whole, List.last whole + 1
        [ for low in [ first + 1; first; 0 ] do
              for high in [ past - 1; past; n ] do
                  if high - low >= 2 then struct (low, high) ]
        |> List.distinct

/// The parts of n elements alike, a's from i and b's from j, that can be pulled
/// out whole, the longest first taken, then those on either side of it: where
/// each starts among them, and its length.
let rec private settled (a: Run) i (b: Run) j low high : struct (int * int) list =
    let mutable best = struct (0, 1)
    for s in low .. high - 1 do
        let mutable last = s
        let mutable shadowed = -1
        let mutable from = s
        for e in s .. high - 1 do
            last <- max last (max (a.LastUse[i + e] - i) (b.LastUse[j + e] - j))
            shadowed <- max shadowed (max (a.Shadowed[i + e] - i) (b.Shadowed[j + e] - j))
            from <- min from (min (a.From[i + e] - i) (b.From[j + e] - j))
            let struct (_, longest) = best
            if last <= e && shadowed < s && from >= s && e - s + 1 > longest then best <- struct (s, e - s + 1)
    let struct (s, n) = best
    if n < 2 then [] else struct (s, n) :: settled a i b j low s @ settled a i b j (s + n) high

/// The graph with a class for each run clone partners share, the pairs of
/// them to anti-unify, and the unit and nodes each run class first occurs at.
let private withRuns (g: Graph) (rigid: int64 array) minSize (nodeClasses: Dictionary<int, int array>) (terms: Term array) (seeds: struct (int * LineRange list * int * LineRange list) list) (lineOf: int -> int -> int) =
    let ids = Dictionary<struct (int * int array * TermFlags array), int> (KidsComparer ())
    let added = List<struct (int array * TermFlags array)> ()
    let occurrences = List<HashSet<struct (int * int)>> ()
    let firsts = List<struct (int * int array)> ()
    let unitsOf = List<List<int>> ()
    let pairs = List<struct (int * int)> ()
    let runClass u (nodes: int array) =
        let t = terms[u]
        let kids = nodes |> Array.map (fun e -> nodeClasses[u][e])
        let slots = nodes |> Array.map (fun e -> t.Flags[e] &&& (TermFlags.Hole ||| TermFlags.Binder))
        let key = struct (runLabel, kids, slots)
        let id =
            match ids.TryGetValue key with
            | true, id -> id
            | _ ->
                let id = g.Label.Length + added.Count
                ids[key] <- id
                added.Add (struct (kids, slots))
                occurrences.Add (HashSet ())
                firsts.Add (struct (u, nodes))
                unitsOf.Add (List ())
                id
        let local = id - g.Label.Length
        if occurrences[local].Add (struct (u, nodes[0])) then unitsOf[local].Add u
        id
    let runsOf = Dictionary<struct (int * LineRange list), Run list> (HashIdentity.Structural)
    let runs u lines =
        let key = struct (u, lines)
        match runsOf.TryGetValue key with
        | true, r -> r
        | _ ->
            // a file changed since it was measured has no runs to offer
            let r = try runsAround terms[u] (lineOf u) lines with _ -> []
            runsOf[key] <- r
            r
    for struct (ua, linesA, ub, linesB) in seeds do
        for ra in runs ua linesA do
            for rb in runs ub linesB do
                let keyed u (r: Run) = r.Nodes |> Array.map (fun e -> rigid[nodeClasses[u][e]])
                let struct (i, j, n) = longestAlike ra (keyed ua ra) rb (keyed ub rb)
                let parts = [ for struct (low, high) in reaches ra i rb j n do yield! settled ra i rb j low high ]
                for struct (s, n) in List.distinct parts do
                    let nodesA, nodesB = Array.sub ra.Nodes (i + s) n, Array.sub rb.Nodes (j + s) n
                    if nodesA |> Array.sumBy (fun e -> g.Size[nodeClasses[ua][e]]) >= minSize then
                        pairs.Add (struct (runClass ua nodesA, runClass ub nodesB))
    let count = added.Count
    let kidsOf i = let struct (k, _) = added[i] in k
    let size = Array.init count (fun i -> kidsOf i |> Array.sumBy (fun k -> g.Size[k]))
    let flags =
        Array.init count (fun i ->
            ClassFlags.Root ||| ClassFlags.Wrapper
            ||| (if kidsOf i |> Array.exists (fun k -> flagged ClassFlags.HasLocal g.Flags[k]) then ClassFlags.HasLocal else ClassFlags.None))
    let graph =
        { Label = Array.append g.Label (Array.create count runLabel)
          Kids = Array.append g.Kids (Array.init count kidsOf)
          Slots = Array.append g.Slots (Array.init count (fun i -> let struct (_, s) = added[i] in s))
          Flags = Array.append g.Flags flags
          Size = Array.append g.Size size
          Occurrences = Array.append g.Occurrences (Array.init count (fun i -> occurrences[i].Count))
          Roots = Array.append g.Roots (Array.init count (fun i -> occurrences[i].Count))
          First = Array.append g.First (Array.init count (fun i -> let struct (u, nodes) = firsts[i] in struct (u, nodes[0])))
          Units = Array.append g.Units (unitsOf.ToArray ()) }
    let at = Dictionary<int, struct (int * int array)> ()
    for i in 0 .. count - 1 do at[g.Label.Length + i] <- firsts[i]
    graph, pairs.ToArray (), at

let private patternsOf (g: Graph) minSize maxArity (pairs: struct (int * int) array) =
    Array.Parallel.init ((pairs.Length + pairsPerTask - 1) / pairsPerTask) (fun i ->
        let unifier = Unifier (g, maxArity)
        [| for j in i * pairsPerTask .. min pairs.Length ((i + 1) * pairsPerTask) - 1 do
               let struct (a, b) = pairs[j]
               match unifier.Root (a, b) with
               | ValueSome r ->
                   match shaped g minSize r with
                   | Some s -> s
                   | None -> ()
               | ValueNone -> () |])
    |> Array.concat
    |> Array.distinctBy _.Pattern

// --- matching -------------------------------------------------------------

/// Which classes hold each class, and at which child.
let private parentsOf (g: Graph) =
    let parents = Array.init g.Label.Length (fun _ -> null: List<struct (int * int)>)
    for p in 0 .. g.Label.Length - 1 do
        g.Kids[p] |> Array.iteri (fun i k ->
            if isNull parents[k] then parents[k] <- List<struct (int * int)> ()
            parents[k].Add (struct (p, i)))
    parents

/// What a variable is bound to before a match binds it.
let private unbound = -1

/// Does p match class c, binding its variables in bound? A variable binds only
/// a child a parameter could stand in, or one declaring a local; a local the
/// pattern declares, binder says, may stand anywhere, as when it was made.
let rec private matches (g: Graph) (binder: bool array) (bound: int array) p c =
    match p with
    | PWhole k -> k = c
    | PVar i ->
        if bound[i] = unbound then
            bound[i] <- c
            true
        else bound[i] = c
    | PNode (l, kids) ->
        g.Label[c] = l && g.Kids[c].Length = kids.Length
        && (let ks = g.Kids[c]
            let mutable ok = true
            let mutable i = 0
            while ok && i < kids.Length do
                let fits =
                    match kids[i] with
                    | PVar v -> binder[v] || has (TermFlags.Hole ||| TermFlags.Binder) (g.Slots[c][i])
                    | _ -> true
                ok <- fits && matches g binder bound kids[i] ks[i]
                i <- i + 1
            ok)

/// The path from the pattern's root to its rarest whole class: the child index at each step.
let private anchor (parents: List<struct (int * int)> array) (p: Pattern) =
    let rec walk path p =
        match p with
        | PWhole k -> [ (match parents[k] with null -> 0 | l -> l.Count), k, List.rev path ]
        | PVar _ -> []
        | PNode (_, kids) -> kids |> Array.toList |> List.mapi (fun i kid -> walk ((i, kid) :: path) kid) |> List.concat
    walk [] p |> List.sortBy (fun (n, _, _) -> n) |> List.tryHead

/// The classes p can match: up from its rarest whole class through the
/// parents its path allows.
let private candidates (g: Graph) (parents: List<struct (int * int)> array) (byLabel: Dictionary<int, int array>) (p: Pattern) =
    match anchor parents p with
    | None ->
        match p with
        | PNode (l, kids) ->
            match byLabel.TryGetValue l with
            | true, cs -> cs |> Array.filter (fun c -> g.Kids[c].Length = kids.Length)
            | _ -> [||]
        | _ -> [||]
    | Some (_, k, path) ->
        // path is root-first, the child index at each step; labels pairs each with its node's label
        let labels =
            let rec labelsOf p path =
                match path, p with
                | [], _ -> []
                | (i, _) :: rest, PNode (l, kids) -> (l, i) :: labelsOf kids[i] rest
                | _ -> []
            labelsOf p path
        let mutable set = HashSet<int> [ k ]
        for l, i in List.rev labels do
            let next = HashSet<int> ()
            for c in set do
                match parents[c] with
                | null -> ()
                | ps ->
                    for struct (parent, slot) in ps do
                        if slot = i && g.Label[parent] = l then next.Add parent |> ignore
            set <- next
        Seq.toArray set |> Array.sort

let rec private varCount =
    function
    | PWhole _ -> 0
    | PVar i -> i + 1
    | PNode (_, kids) -> kids |> Array.fold (fun m k -> max m (varCount k)) 0

/// The classes a pattern matches, extractable ones only: none whose
/// parameters use a local the pattern declares there.
let private matched (g: Graph) parents byLabel (s: Shaped) =
    let vars = varCount s.Pattern
    let binder = Array.zeroCreate vars
    for i in s.Binders do binder[i] <- true
    let passable (bound: int array) =
        if s.Binders.Length = 0 then true
        else
            let declared = s.Binders |> Seq.map (fun i -> g.Label[bound[i]]) |> HashSet
            bound |> Array.indexed |> Array.forall (fun (i, c) -> binder[i] || not (hasLocal g c) || not ((localsIn g c).Overlaps declared))
    candidates g parents byLabel s.Pattern
    |> Array.filter (fun c ->
        flagged ClassFlags.Root g.Flags[c]
        && (let bound = Array.create vars unbound
            matches g binder bound s.Pattern c && passable bound))

// --- information ----------------------------------------------------------

/// The code's own grammar, as Allamanis et al.'s idiom mining starts from: how
/// likely each label is where it stands, given its parent's kind and which
/// child it is. A node the grammar all but dictates, such as the argument list
/// of a call, carries next to no information.
type private Grammar =
    { Kind: Dictionary<int, int>
      /// Bits of label l as child i of a node of kind k.
      Child: Dictionary<struct (int * int * int), float>
      /// Bits of a label, given only its kind.
      Own: Dictionary<int, float>
      /// Bits of each class's nodes below its root.
      Inner: float array
      /// How many nodes of each kind the code holds.
      Nodes: Dictionary<int, int64>
      /// Bits a node carries on average.
      PerNode: float }

/// The grammar of the first n classes: the code's own, not the runs made from it.
let private grammarOf (g: Graph) n =
    let kinds = Dictionary<int, int> ()
    let kind l =
        match kinds.TryGetValue l with
        | true, k -> k
        | _ ->
            let k = Terms.label (Terms.kindOf (Terms.labelText l))
            kinds[l] <- k
            k
    let add (d: Dictionary<'k, int64>) key (n: int64) =
        d[key] <- d.GetValueOrDefault (key, 0L) + n
    let places = Dictionary<struct (int * int), int64> ()
    let filled = Dictionary<struct (int * int * int), int64> ()
    let nodes = Dictionary<int, int64> ()
    let labels = Dictionary<int, int64> ()
    for c in 0 .. n - 1 do
        let n = int64 g.Occurrences[c]
        let k = kind g.Label[c]
        add nodes k n
        add labels g.Label[c] n
        g.Kids[c] |> Array.iteri (fun i kid ->
            add places (struct (k, i)) n
            add filled (struct (k, i, g.Label[kid])) n)
    let child = Dictionary<struct (int * int * int), float> ()
    let mutable total, count = 0.0, 0L
    for KeyValue (struct (k, i, _) as key, n) in filled do
        let bits = Math.Log2 (float places[struct (k, i)] / float n)
        child[key] <- bits
        total <- total + bits * float n
        count <- count + n
    let own = Dictionary<int, float> ()
    for KeyValue (l, n) in labels do own[l] <- Math.Log2 (float nodes[kind l] / float n)
    let inner = Array.zeroCreate g.Label.Length
    for c in 0 .. n - 1 do
        let k = kind g.Label[c]
        inner[c] <- g.Kids[c] |> Array.mapi (fun i kid -> child[struct (k, i, g.Label[kid])] + inner[kid]) |> Array.sum
    { Kind = kinds; Child = child; Own = own; Inner = inner; Nodes = nodes; PerNode = (if count = 0L then 0.0 else total / float count) }

/// The bits of a pattern's concrete nodes: its root by its own kind, the rest
/// where they stand; a run's elements each as a root.
let rec private bitsOf (g: Graph) (gr: Grammar) (p: Pattern) =
    let at k i l = gr.Child.GetValueOrDefault (struct (k, i, l), 0.0)
    let rec under k i p =
        match p with
        | PWhole c -> at k i g.Label[c] + gr.Inner[c]
        | PVar _ -> 0.0
        | PNode (l, kids) -> at k i l + below l kids
    and below l kids = kids |> Array.mapi (under gr.Kind[l]) |> Array.sum
    match p with
    | PNode (l, kids) when l = runLabel -> kids |> Array.sumBy (bitsOf g gr)
    | PNode (l, kids) -> gr.Own[l] + below l kids
    | PWhole c -> gr.Own[g.Label[c]] + gr.Inner[c]
    | PVar _ -> 0.0

/// The kind of node a use of the pattern is replaced in: a run's, its first
/// element's.
let rec private rootKind (g: Graph) (gr: Grammar) (p: Pattern) =
    match p with
    | PNode (l, kids) when l = runLabel -> kids |> Array.tryPick (rootKind g gr >> Option.ofValueOption) |> Option.toValueOption
    | PNode (l, _) -> ValueSome gr.Kind[l]
    | PWhole c -> ValueSome gr.Kind[g.Label[c]]
    | PVar _ -> ValueNone

// --- choosing -------------------------------------------------------------

type private Scored =
    { Shaped: Shaped
      Matched: int array
      /// Per matched class, the classes a use there takes up, once per
      /// occurrence: those the pattern's nodes match and every class in its
      /// whole subtrees, not those its variables bind.
      Consumed: int array array }

let private consumed (g: Graph) (p: Pattern) c =
    let out = List<int> ()
    let whole c =
        let todo = Stack<int> [ c ]
        while todo.Count > 0 do
            let c = todo.Pop ()
            out.Add c
            for k in g.Kids[c] do todo.Push k
    let rec walk p c =
        match p with
        | PWhole _ -> whole c
        | PVar _ -> ()
        | PNode (_, kids) ->
            out.Add c
            Array.iteri (fun i k -> walk k (g.Kids[c][i])) kids
    walk p c
    out.ToArray ()

let private uses (g: Graph) (spent: Dictionary<int, int>) c =
    max 0 (g.Occurrences[c] - spent.GetValueOrDefault (c, 0))

/// The uses of a matched class left to pull out.
let private rootUses (g: Graph) spent c = min g.Roots[c] (uses g spent c)

/// Up to top opportunities, greedily: the one saving most is taken, the code
/// its uses take up is spent, and the rest are scored again on what is left.
/// This stands in for Stitch's rewriting of the code after each abstraction:
/// a use is left only where none of the code it takes up was taken already,
/// so a pattern that holds, or sits inside, a chosen one drops out.
let private choose (g: Graph) (value: int -> Shaped -> float) (pool: Scored array) minUses top =
    let spent = Dictionary<int, int> ()
    // per class, the units of its root occurrences no chosen pattern has taken yet
    let remaining = Dictionary<int, List<int>> ()
    let unitsLeft c =
        match remaining.TryGetValue c with
        | true, l -> l
        | _ ->
            let l = List<int> (match g.Units[c] with null -> Seq.empty | us -> us :> int seq)
            remaining[c] <- l
            l
    // the uses left at each match, largest first: a use takes up code a
    // smaller match of the same pattern, inside it, would need
    let mutable mine = Dictionary<int, int> ()
    // cleared, not made anew, for each pattern; past this many entries it
    // takes longer to clear than to make anew
    let clearable = 4096
    let lefts (s: Scored) =
        if mine.Count > clearable then mine <- Dictionary<int, int> ()
        elif mine.Count > 0 then mine.Clear ()
        let mine = mine
        let usesNow k = uses g spent k - mine.GetValueOrDefault (k, 0)
        s.Matched |> Array.mapi (fun i m ->
            let n = max 0 (s.Consumed[i] |> Array.fold (fun n k -> min n (usesNow k)) (min g.Roots[m] (usesNow m)))
            if n > 0 then for k in s.Consumed[i] do mine[k] <- mine.GetValueOrDefault (k, 0) + n
            n)
    let score (s: Scored) =
        let lefts = lefts s
        let n = Array.sum lefts
        let save = value n s.Shaped
        if n >= minUses && save > 0.0 then Some (s, lefts, n, save) else None
    let rec go chosen (pool: Scored list) =
        if List.length chosen >= top then List.rev chosen
        else
            match pool |> List.choose score |> List.sortBy (fun (_, _, _, save) -> -save) with
            | [] -> List.rev chosen
            | (best, lefts, n, save) :: _ ->
                let sites = List<int> ()
                lefts |> Array.iteri (fun i taken ->
                    for k in best.Consumed[i] do
                        spent[k] <- spent.GetValueOrDefault (k, 0) + taken
                    if taken > 0 then
                        let theirs = unitsLeft best.Matched[i]
                        let took = theirs |> Seq.truncate taken |> Array.ofSeq
                        theirs.RemoveRange (0, took.Length)
                        sites.AddRange took
                        // the code inside these uses is gone from their units too; the first is the match itself
                        for k in Seq.skip 1 best.Consumed[i] do
                            if not (isNull g.Units[k]) then
                                let inside = unitsLeft k
                                for u in took do inside.Remove u |> ignore)
                let live = best.Matched |> Array.indexed |> Array.filter (fun (i, _) -> lefts[i] > 0) |> Array.map snd
                go ((best, live, n, save, sites |> Seq.distinct |> Seq.sort |> List.ofSeq) :: chosen) (pool |> List.filter (fun s -> not (obj.ReferenceEquals (s, best))))
    go [] (List.ofArray pool)

// --- rendering ------------------------------------------------------------

let private letters = int 'z' - int 'a' + 1

let private varName i = if i < letters then "?" + string (char (int 'a' + i)) else $"?v{i}"

/// Literals, kept as written, then comments and preprocessor lines: raw and
/// triple-quoted strings, verbatim strings, strings and characters.
let private commentary =
    Regex (
        @"(?<lit>(?<q>""{3,})[\s\S]*?\k<q>|(?:@\$*|\$+@)""(?:[^""]|"""")*""|""(?:\\.|[^""\\\n])*""|'(?:\\(?:u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8}|x[0-9A-Fa-f]{1,4}|[0-9]{3}|[^\n])|[^'\\\n])')"
        + @"|//[^\n]*|/\*.*?\*/|^[ \t]*#[^\n]*",
        RegexOptions.Compiled ||| RegexOptions.Singleline ||| RegexOptions.Multiline
    )

/// Spaces a dropped comment can leave: before a closer, or more than one.
let private loose = Regex (@"(?<before>[ \t]+(?=[,)\];]))|(?<run>[ \t]{2,})", RegexOptions.Compiled)

/// Marks a literal's place while the code around it is joined: a character
/// no source text holds.
let private literalMark = '\u0001'

let private literalPlace = Regex ($"{literalMark}([0-9]+){literalMark}", RegexOptions.Compiled)

/// Code on one line, its comments and preprocessor lines dropped: a line break
/// and its indentation go where code continues across it, as before .Append,
/// ?. or after (, else become one space. Literals keep their text, a line
/// break inside one written \n.
let private oneLine (text: string) =
    let literals = List<string> ()
    let bare =
        commentary.Replace (text, fun m ->
            if m.Groups["lit"].Success then
                literals.Add (Regex.Replace (m.Value, @"\r?\n", @"\n"))
                $"{literalMark}{literals.Count - 1}{literalMark}"
            else "")
    let marked = Regex.Replace (bare, @"[ \t]*\r?\n\s*", "\n")
    let joined = Regex.Replace(marked, @"(?<=[(\[])\n|\n(?=[.,)\]]|\?\.)", "").Replace('\n', ' ').Trim ()
    let tight = loose.Replace (joined, fun m -> if m.Groups["before"].Success then "" else " ")
    literalPlace.Replace (tight, fun m -> literals[int m.Groups[1].Value])

/// The pattern as the code of one of its uses reads, its variables ?a, ?b
/// and so on: each root pattern at its node, a run's elements one after another.
let private render (term: Term) (source: string) (roots: struct (Pattern * int) array) =
    let ends = ends term
    let holes = List<struct (int * int * int)> ()
    let rec walk p i =
        match p with
        | PWhole _ -> ()
        | PVar v -> holes.Add (struct (term.Starts[i], term.Lengths[i], v))
        | PNode (_, kids) ->
            let mutable child = i + 1
            for k in kids do
                walk k child
                child <- ends[child]
    for struct (p, at) in roots do walk p at
    let struct (_, first) = roots[0]
    let struct (_, last) = roots[roots.Length - 1]
    // a node's range can leave out parts of it, as F#'s static optimizations
    // (when 'T : float = ...) do: the text spans its holes too
    let start = holes |> Seq.fold (fun m (struct (s, _, _)) -> min m s) term.Starts[first]
    let stop = holes |> Seq.fold (fun m (struct (s, l, _)) -> max m (s + l)) (term.Starts[last] + term.Lengths[last])
    let text = Text.StringBuilder ()
    let mutable from = start
    // variables are lettered as they first appear in the text, which a pipe
    // seen through can order differently from the tree
    let names = Dictionary<int, string> ()
    for struct (s, l, v) in holes |> Seq.sortBy (fun (struct (s, _, _)) -> s) do
        if s >= from then
            if not (names.ContainsKey v) then names[v] <- varName names.Count
            text.Append(source, from, s - from).Append names[v] |> ignore
            from <- s + l
    text.Append (source, from, stop - from) |> ignore
    oneLine (string text)

// --- the search -----------------------------------------------------------

/// Each line's first offset in a text.
let private lineStarts (text: string) =
    [| yield 0
       for i in 0 .. text.Length - 1 do
           if text[i] = '\n' then yield i + 1 |]

/// The line, from 1, of an offset.
let private lineAt (starts: int array) offset =
    let i = Array.BinarySearch (starts, offset)
    (if i >= 0 then i else ~~~i - 1) + 1

/// What a search found, each list most saving first and chosen on its own, so
/// the same code can be in both.
type Found =
    { /// Shapes that recur across definitions.
      Recurring: Abstraction list
      /// Runs of statements clone partners share.
      Runs: Abstraction list }

/// The abstractions worth extracting from definitions: seeds says which lines
/// clone partners share. read gives a path's source, to show each pattern as
/// written.
let opportunities (search: Search) (seeds: Seed list) (units: (Place * Term) array) (read: string -> string) : Found =
    let { MinSize = minSize; MaxArity = maxArity; MinUses = minUses } = search
    let unitOf =
        let d = Dictionary<struct (string * int * string), int> ()
        units |> Array.iteri (fun u (p, _) -> d.TryAdd (struct (p.Path, p.Line, p.Name), u) |> ignore)
        fun (p: Place) ->
            match d.TryGetValue (struct (p.Path, p.Line, p.Name)) with
            | true, u -> ValueSome u
            | _ -> ValueNone
    let seeded =
        [ for s in seeds do
              match unitOf s.A, unitOf s.B with
              | ValueSome a, ValueSome b -> struct (a, s.ALines, b, s.BLines)
              | _ -> () ]
    let terms = Array.map snd units
    let own, nodeClasses = graphOf minSize terms (HashSet (seeded |> Seq.collect (fun (struct (a, _, b, _)) -> [ a; b ])))
    let ids =
        [| for c in 0 .. own.Label.Length - 1 do
               if own.Size[c] >= minSize && flagged ClassFlags.Root own.Flags[c] then c |]
    let labelHash = labelHashes ()
    let rigid = rigidKeys own labelHash
    let lineOf =
        let starts = Dictionary<string, int array> ()
        fun u ->
            let path = (fst units[u]).Path
            let s =
                match starts.TryGetValue path with
                | true, s -> s
                | _ ->
                    let s = lineStarts (read path)
                    starts[path] <- s
                    s
            lineAt s
    let g, runPairs, runAt = withRuns own rigid minSize nodeClasses terms seeded lineOf
    let runIds = [| own.Label.Length .. g.Label.Length - 1 |]
    let shapes = patternsOf g minSize maxArity (Array.append (candidatePairs g labelHash rigid ids window minUses) runPairs)
    let value: int -> Shaped -> float =
        let gr = grammarOf g own.Label.Length
        let measured = Dictionary<Pattern, struct (float * int voption)> (HashIdentity.Structural)
        for s in shapes do
            measured[s.Pattern] <- struct (bitsOf g gr s.Pattern, rootKind g gr s.Pattern)
        fun n s ->
            match measured[s.Pattern] with
            | struct (bits, ValueSome root) -> saving bits gr.Nodes[root] gr.PerNode s.Arity n
            | _ -> 0.0
    let parents = parentsOf g
    let byLabel =
        let d = Dictionary<int, List<int>> ()
        for c in Array.append ids runIds do
            match d.TryGetValue g.Label[c] with
            | true, l -> l.Add c
            | _ -> d[g.Label[c]] <- List<int> [ c ]
        let out = Dictionary<int, int array> ()
        for KeyValue (l, cs) in d do out[l] <- cs.ToArray ()
        out
    let pool =
        shapes
        |> Array.Parallel.choose (fun s ->
            let m = matched g parents byLabel s
            let n = m |> Array.sumBy (fun c -> g.Roots[c])
            if n >= minUses && value n s > 0.0 then
                let m = m |> Array.sortBy (fun c -> -g.Size[c], c)
                Some { Shaped = s; Matched = m; Consumed = m |> Array.map (consumed g s.Pattern) }
            else None)
    let isRun (s: Scored) =
        match s.Shaped.Pattern with
        | PNode (l, _) -> l = runLabel
        | PWhole c -> g.Label[c] = runLabel
        | PVar _ -> false
    let runs, recurring = Array.partition isRun pool
    let best pool =
        choose g value pool minUses search.MaxResults
        |> List.map (fun (s, live, n, save, sites) ->
            // a file can change on disk after it was measured: then another use shows the pattern
            let shown =
                live
                |> Seq.tryPick (fun c ->
                    let u, roots =
                        match runAt.TryGetValue c, s.Shaped.Pattern with
                        | (true, struct (u, nodes)), PNode (_, kids) -> u, Array.map2 (fun k n -> struct (k, n)) kids nodes
                        | _ ->
                            let struct (u, at) = g.First[c]
                            u, [| struct (s.Shaped.Pattern, at) |]
                    let place, term = units[u]
                    try Some (render term (read place.Path) roots) with _ -> None)
                |> Option.defaultValue sourceChanged
            { Pattern = shown
              Size = s.Shaped.Size
              Arity = s.Shaped.Arity
              Uses = n
              Saving = int (Math.Round save)
              Sites = sites |> List.map (fun u -> fst units[u]) })
    { Recurring = best recurring; Runs = best runs }

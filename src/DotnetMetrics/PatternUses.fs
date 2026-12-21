/// Where patterns are used, and which of them to take when they compete for
/// the same code.
module internal DotnetMetrics.PatternUses

open System
open System.Collections.Generic
open DotnetMetrics.TermGraph
open DotnetMetrics.AntiUnification

/// Which classes hold each class, and at which child.
let private parentsOf (g: Graph) =
    let parents = Array.init g.Label.Length (fun _ -> null: List<struct (int * int)>)
    for p in 0 .. g.Label.Length - 1 do
        g.Kids[p] |> Array.iteri (fun i k ->
            if isNull parents[k] then parents[k] <- List<struct (int * int)> ()
            parents[k].Add (struct (p, i)))
    parents

/// Where to look for a pattern's matches.
type Index =
    { Parents: List<struct (int * int)> array
      /// The classes that can be a match, by their label.
      ByLabel: Dictionary<int, int array> }

let indexOf (g: Graph) (ids: int array) =
    let byLabel = Dictionary<int, int array> ()
    for l, cs in ids |> Array.groupBy (fun c -> g.Label[c]) do byLabel[l] <- cs
    { Parents = parentsOf g; ByLabel = byLabel }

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
let private candidates (g: Graph) (index: Index) (p: Pattern) =
    match anchor index.Parents p with
    | None ->
        match p with
        | PNode (l, kids) ->
            match index.ByLabel.TryGetValue l with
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
                match index.Parents[c] with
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
let matched (g: Graph) (index: Index) (s: Shaped) =
    let vars = varCount s.Pattern
    let binder = Array.zeroCreate vars
    for i in s.Binders do binder[i] <- true
    let passable (bound: int array) =
        if s.Binders.Length = 0 then true
        else
            let declared = s.Binders |> Seq.map (fun i -> g.Label[bound[i]]) |> HashSet
            bound |> Array.indexed |> Array.forall (fun (i, c) -> binder[i] || not (hasLocal g c) || not ((localsIn g c).Overlaps declared))
    candidates g index s.Pattern
    |> Array.filter (fun c ->
        flagged ClassFlags.Root g.Flags[c]
        && (let bound = Array.create vars unbound
            matches g binder bound s.Pattern c && passable bound))

// --- choosing -------------------------------------------------------------

type Scored =
    { Shaped: Shaped
      Matched: int array
      /// Per matched class, the classes a use there takes up, once per
      /// occurrence: those the pattern's nodes match and every class in its
      /// whole subtrees, not those its variables bind.
      Consumed: int array array }

let consumed (g: Graph) (p: Pattern) c =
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

/// Up to top opportunities, greedily: the one saving most, less what each
/// use of a matched class costs besides, is taken, the code
/// its uses take up is spent, and the rest are scored again on what is left.
/// This stands in for Stitch's rewriting of the code after each abstraction:
/// a use is left only where none of the code it takes up was taken already,
/// so a pattern that holds, or sits inside, a chosen one drops out.
let choose (g: Graph) (value: int -> Shaped -> float) (cost: int -> float) (pool: Scored array) minUses top =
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
        let save = value n s.Shaped - Array.fold2 (fun total m left -> total + float left * cost m) 0.0 s.Matched lefts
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
                let taken = Array.zip best.Matched lefts
                go ((best, live, taken, n, save, sites |> Seq.distinct |> Seq.sort |> List.ofSeq) :: chosen) (pool |> List.filter (fun s -> not (obj.ReferenceEquals (s, best))))
    go [] (List.ofArray pool)

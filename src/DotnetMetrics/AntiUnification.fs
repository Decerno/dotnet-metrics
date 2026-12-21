/// The patterns pairs of classes share, and which pairs are worth trying.
module internal DotnetMetrics.AntiUnification

open System
open System.Collections.Generic
open DotnetMetrics.TermGraph

/// How deep anti-unification goes.
let depth = 16

/// How many sorted neighbours each class is paired with.
let window = 8

/// How deep a class's shape is sketched for sorting.
let sketchDepth = 3

/// How many pairs one task anti-unifies.
let pairsPerTask = 512

/// A pattern as anti-unification builds it: a class kept whole, the variable
/// for a pair of classes, or a node over child patterns, weighing what the
/// lighter of its pair's nodes weighs.
type private Pat =
    | Whole of int
    | Var of int64
    | Node of label: int * weight: int * kids: Pat array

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
        if ok then ValueSome (struct (Node (g.Label[a], min g.Weight[a] g.Weight[b], kids), needs)) else ValueNone

    /// The most specific pattern a and b share, rooted in a node.
    member _.Root (a, b) = if sameShape a b then node depth a b else ValueNone

// --- patterns -------------------------------------------------------------

/// A pattern with its variables numbered by first appearance.
type Pattern =
    | PWhole of int
    | PVar of int
    | PNode of int * Pattern array

type Shaped =
    { Pattern: Pattern
      Size: int
      Arity: int
      /// The variables that are locals the pattern declares.
      Binders: int array }

let rec private sizeOf (g: Graph) =
    function
    | Whole c -> g.Size[c]
    | Var _ -> 0
    | Node (_, weight, kids) -> weight + Array.sumBy (sizeOf g) kids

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

/// A class's shape to depth d, locals blanked and what lies deeper cut off,
/// for sorting copies together.
let rec private sketch (g: Graph) (labelHash: int -> int64) (out: Text.StringBuilder) c d =
    if isLocal g c then out.Append '_' |> ignore
    elif d = 0 then out.Append '.' |> ignore
    else
        out.Append(labelHash g.Label[c]).Append '(' |> ignore
        for k in g.Kids[c] do sketch g labelHash out k (d - 1)
        out.Append ')' |> ignore

let candidatePairs (g: Graph) labelHash (rigid: int64 array) (ids: int array) minUses =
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

let patternsOf (g: Graph) minSize maxArity (pairs: struct (int * int) array) =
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

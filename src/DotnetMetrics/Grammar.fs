/// How much information a pattern's code carries.
module internal DotnetMetrics.Grammar

open System
open System.Collections.Generic
open DotnetMetrics.TermGraph
open DotnetMetrics.AntiUnification

/// The code's own grammar, as Allamanis et al.'s idiom mining starts from: how
/// likely each label is where it stands, given its parent's kind and which
/// child it is. A node the grammar all but dictates, such as the argument list
/// of a call, carries next to no information.
type Grammar =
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

/// The grammar of the code's own classes, not of the runs made from them.
let grammarOf (g: Graph) =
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
    for c in 0 .. g.Own - 1 do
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
    for c in 0 .. g.Own - 1 do
        let k = kind g.Label[c]
        inner[c] <- g.Kids[c] |> Array.mapi (fun i kid -> child[struct (k, i, g.Label[kid])] + inner[kid]) |> Array.sum
    { Kind = kinds; Child = child; Own = own; Inner = inner; Nodes = nodes; PerNode = (if count = 0L then 0.0 else total / float count) }

/// The bits of a pattern's concrete nodes: its root by its own kind, the rest
/// where they stand; a run's elements each as a root.
let rec bitsOf (g: Graph) (gr: Grammar) (p: Pattern) =
    let at k i l = gr.Child.GetValueOrDefault (struct (k, i, l), 0.0)
    let rec under k i p =
        match p with
        | PWhole c -> at k i g.Label[c] + gr.Inner[c]
        | PVar _ -> 0.0
        | PNode (l, kids) -> at k i l + below l kids
    and below l kids = kids |> Array.mapi (under gr.Kind[l]) |> Array.sum
    match p with
    | PNode (l, kids) when l = Terms.runLabel -> kids |> Array.sumBy (bitsOf g gr)
    | PNode (l, kids) -> gr.Own[l] + below l kids
    | PWhole c -> gr.Own[g.Label[c]] + gr.Inner[c]
    | PVar _ -> 0.0

/// The kind of node a use of the pattern is replaced in: a run's, its first
/// element's.
let rec rootKind (g: Graph) (gr: Grammar) (p: Pattern) =
    match p with
    | PNode (l, kids) when l = Terms.runLabel -> kids |> Array.tryPick (rootKind g gr >> Option.ofValueOption) |> Option.toValueOption
    | PNode (l, _) -> ValueSome gr.Kind[l]
    | PWhole c -> ValueSome gr.Kind[g.Label[c]]
    | PVar _ -> ValueNone

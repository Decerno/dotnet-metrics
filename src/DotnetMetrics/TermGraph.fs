/// Every definition's syntax as one hash-consed graph: equal subtrees are one
/// class.
module internal DotnetMetrics.TermGraph

open System
open System.Collections.Generic

/// What a class is, as its occurrences' TermFlags say and its children add.
[<Flags>]
type ClassFlags =
    | None = 0uy
    | Local = 1uy
    /// It can be pulled out somewhere.
    | Root = 2uy
    /// A local stands somewhere inside it.
    | HasLocal = 8uy

/// A class's key: its label, children, and which of them stand in a hole or
/// declare a local. Equal children in different slots, a hole in one and
/// written to in another, are different classes.
type KidsComparer () =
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
type Graph =
    { Label: int array
      Kids: int array array
      /// Per child: whether a variable may stand there, and whether it declares a local.
      Slots: TermFlags array array
      Flags: ClassFlags array
      /// The nodes of the code as written each class's own node stands for,
      /// the fewest of any occurrence: none for a wrapper, else one and any
      /// a rewrite folded into it.
      Weight: int array
      /// The nodes of the code as written under each class, its own included.
      Size: int array
      Occurrences: int array
      /// How many of those could be pulled out: an expression written to, say, can't.
      Roots: int array
      /// The unit and node each class can first be pulled out at, else first occurs at.
      First: struct (int * int) array
      /// The units each class of at least minSize can be pulled out in, once per occurrence.
      Units: List<int> array
      /// How many classes are the code's own: those after them are statement runs.
      Own: int
      /// The statements of each run, where it first occurs.
      Statements: Dictionary<int, int array> }

let flagged (f: ClassFlags) (x: ClassFlags) = x &&& f <> ClassFlags.None

/// What a class's key says of a child: whether a variable may stand there, and
/// whether it declares a local.
let slotOf (f: TermFlags) = f &&& (TermFlags.Hole ||| TermFlags.Binder)

/// May a pattern's variable stand in a slot? Where a parameter could, or where a local is declared.
let takesVariable (slot: TermFlags) = Terms.has (TermFlags.Hole ||| TermFlags.Binder) slot

/// The graph, and for each unit in recorded the class of each of its nodes.
let graphOf minSize (terms: Term array) (recorded: HashSet<int>) =
    let nodeClasses = Dictionary<int, int array> ()
    let ids = Dictionary<struct (int * int array * TermFlags array), int> (KidsComparer ())
    let label, kids, slots, flags, weight, size, occurrences, roots, first = List<int> (), List<int array> (), List<TermFlags array> (), List<ClassFlags> (), List<int> (), List<int> (), List<int> (), List<int> (), List<struct (int * int)> ()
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
                ss[j] <- slotOf t.Flags[node]
            let own = t.Flags[i]
            let ownWeight = Terms.weight own t.Folded[i]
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
                    let local = Terms.has TermFlags.Local own || ks |> Array.exists (fun k -> flagged ClassFlags.HasLocal flags[k])
                    flags.Add (
                        (if Terms.has TermFlags.Local own then ClassFlags.Local else ClassFlags.None)
                        ||| (if local then ClassFlags.HasLocal else ClassFlags.None)
                    )
                    weight.Add ownWeight
                    size.Add (ownWeight + (ks |> Array.sumBy (fun k -> size[k])))
                    occurrences.Add 0
                    roots.Add 0
                    first.Add (struct (u, i))
                    units.Add null
                    id
            occurrences[id] <- occurrences[id] + 1
            weight[id] <- min weight[id] ownWeight
            if Terms.has TermFlags.Root own then
                if roots[id] = 0 then first[id] <- struct (u, i)
                roots[id] <- roots[id] + 1
                flags[id] <- flags[id] ||| ClassFlags.Root
                if size[id] >= minSize then
                    if isNull units[id] then units[id] <- List<int> ()
                    units[id].Add u
            if not (isNull classes) then classes[i] <- id
            stack.Push (struct (id, i))
        stack.Clear ()
    // an occurrence spelled with fewer nodes can make a class smaller after
    // its first: children come before their parents, so one pass sizes all
    for c in 0 .. label.Count - 1 do
        size[c] <- weight[c] + (kids[c] |> Array.sumBy (fun k -> size[k]))
        if size[c] < minSize then units[c] <- null
    { Label = label.ToArray ()
      Kids = kids.ToArray ()
      Slots = slots.ToArray ()
      Flags = flags.ToArray ()
      Weight = weight.ToArray ()
      Size = size.ToArray ()
      Occurrences = occurrences.ToArray ()
      Roots = roots.ToArray ()
      First = first.ToArray ()
      Units = units.ToArray ()
      Own = label.Count
      Statements = Dictionary<int, int array> () },
    nodeClasses

let isLocal (g: Graph) c = flagged ClassFlags.Local g.Flags[c]
let hasLocal (g: Graph) c = flagged ClassFlags.HasLocal g.Flags[c]

let isRun (g: Graph) c = c >= g.Own

/// The labels of the locals c uses.
let localsIn (g: Graph) c =
    let found = HashSet<int> ()
    let seen = HashSet<int> ()
    let todo = Stack<int> [ c ]
    while todo.Count > 0 do
        let c = todo.Pop ()
        if seen.Add c then
            if isLocal g c then found.Add g.Label[c] |> ignore
            elif hasLocal g c then for k in g.Kids[c] do todo.Push k
    found

/// Does c use a local of one of these labels?
let usesAny (g: Graph) (declared: HashSet<int>) c = hasLocal g c && (localsIn g c).Overlaps declared

/// Labels by a hash of their text: their ids depend on the order files were
/// read in, and what is built from them must not.
let labelHashes () =
    let stable = Dictionary<int, int64> ()
    fun l ->
        match stable.TryGetValue l with
        | true, h -> h
        | _ ->
            let h = Fnv.text Fnv.offset (Terms.labelText l)
            stable[l] <- h
            h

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
let rigidKeys (g: Graph) labelHash =
    let keys = Array.zeroCreate g.Label.Length
    for c in 0 .. g.Label.Length - 1 do
        let mutable h = Fnv.step (labelHash g.Label[c]) (int64 g.Kids[c].Length)
        g.Kids[c] |> Array.iteri (fun i k ->
            let part =
                if Terms.has TermFlags.Hole (g.Slots[c][i]) then int64 Unfixed.Hole
                elif isLocal g k then int64 Unfixed.Local
                else keys[k]
            h <- Fnv.step h part)
        keys[c] <- h
    keys

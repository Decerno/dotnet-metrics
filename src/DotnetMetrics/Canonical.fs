/// Spellings that mean the same, rewritten as a term is built so that both
/// make one term: b > a as a < b, !(a == b) as a != b, every null test as
/// x == null or x != null, x = x + e as x += e where x runs no code and
/// isn't an initializer's member, and if (!c) A else B and if (a != b) A else B
/// as if (c) B else A and if (a == b) B else A.
/// && and || keep their operands' order.
/// One pass, bottom up, each node rewritten at most once. Only terms change:
/// token streams keep the source's order, and each node keeps its own span.
module DotnetMetrics.Canonical

open System.Collections.Concurrent
open System.Collections.Generic

/// What the node in a shape's slot stands for.
type Role =
    | Operand = 0
    | Condition = 1
    | Then = 2
    | Else = 3

/// A node of a label with these children, or any node in a slot.
type Shape =
    | Node of label: int * kids: Shape list
    | Slot of Role

/// A null test as a comparison, x first, and its other spellings, each with
/// its Operand the x and its last fixed leaf what becomes the null.
type NullTest = { Comparison: int; Spellings: Shape list }

/// An assignment, and each operator with its compound assignment, as + with +=.
type Compound =
    { Assign: int
      Operators: (int * int) list
      /// Nodes whose assignments set a member of the object being made, as
      /// new Order { Total = Total + e } sets the new Total from another.
      Initializers: int list
      /// The kinds of node a target may hold, none that runs code:
      /// a[i++] = a[i++] + 1 runs i++ twice, a[i++] += 1 once.
      Plain: string list }

/// How a language spells what the rewrites read and write, as term labels.
type Spelling =
    { /// Each comparison and what it is with its operands swapped, as > and <.
      Flipped: (int * int) list
      /// Comparisons that negate each other, as == and !=.
      Negations: (int * int) list
      /// How a negation is written, its Operand what it negates.
      Not: Shape list
      Null: int
      IsNull: NullTest
      IsNotNull: NullTest
      /// None where the language has no compound assignment.
      Compound: Compound option
      /// An if with an else, by Condition, Then and Else.
      Ifs: Shape list
      /// Comparisons an if with an else reads as the other with its branches
      /// swapped, as != for ==: those that are the other's negation for any operands.
      Complements: (int * int) list }

type private Rule =
    | Flip of int
    | Negate of Shape * Dictionary<int, int>
    | NullLast
    | NullSpelling of Shape * comparison: int
    | Compound of Dictionary<int, int> * initializers: HashSet<int> * plain: HashSet<string>
    | SwapBranches of Shape * nots: Shape list * complements: Dictionary<int, int>

/// A language's rewrites, by the label of the node each applies at.
type Rewrites = private { Rules: Dictionary<int, Rule list>; Null: int }

let private rootLabel shape =
    match shape with
    | Node (label, _) -> label
    | Slot _ -> invalidArg (nameof shape) "a rule's shape starts at a node"

let rewrites (s: Spelling) =
    let rules = Dictionary<int, Rule list> ()
    let add label rule =
        rules[label] <- (match rules.TryGetValue label with | true, rs -> rs @ [ rule ] | _ -> [ rule ])
    let negations = Dictionary<int, int> ()
    for a, b in s.Negations do
        negations[a] <- b
        negations[b] <- a
    for from, into in s.Flipped do add from (Flip into)
    for shape in s.Not do add (rootLabel shape) (Negate (shape, negations))
    for test in [ s.IsNull; s.IsNotNull ] do
        add test.Comparison NullLast
        for shape in test.Spellings do add (rootLabel shape) (NullSpelling (shape, test.Comparison))
    for c in Option.toList s.Compound do
        add c.Assign (Compound (Dictionary (dict c.Operators), HashSet c.Initializers, HashSet c.Plain))
    let complements = Dictionary (dict s.Complements)
    for shape in s.Ifs do add (rootLabel shape) (SwapBranches (shape, s.Not, complements))
    { Rules = rules; Null = s.Null }

let private labelHashes = ConcurrentDictionary<int, int64> ()

/// A label's hash by its text: ids depend on the order files were read in.
let private labelHash label =
    match labelHashes.TryGetValue label with
    | true, h -> h
    | _ -> labelHashes.GetOrAdd (label, Fnv.text Fnv.offset (Terms.labelText label))

/// What stands in a subtree's hash for any local, so that renamed copies hash alike.
let private anyLocal = 1L

let private kinds = ConcurrentDictionary<int, string> ()

let private kindOf label =
    match kinds.TryGetValue label with
    | true, k -> k
    | _ -> kinds.GetOrAdd (label, Terms.kindOf (Terms.labelText label))

let private has (f: TermFlags) (x: TermFlags) = x &&& f <> TermFlags.None

/// The term with its spellings rewritten.
let apply (r: Rewrites) (t: Term) =
    let n = t.Labels.Length
    if r.Rules.Count = 0 || not (t.Labels |> Array.exists r.Rules.ContainsKey) then t
    else
    let ends = Terms.ends t
    let labels = Array.copy t.Labels
    let flags = Array.copy t.Flags
    let folded = Array.copy t.Folded
    let exits = Array.copy t.Exits
    let echoes = List<Echo> ()
    let rewritten = Dictionary<int, int array> ()
    let hashes = Array.zeroCreate<int64> n
    let binds = Array.zeroCreate<bool> n
    let kidsOf i =
        match rewritten.TryGetValue i with
        | true, ks -> ks
        | _ ->
            let ks = Array.zeroCreate t.Children[i]
            let mutable k = i + 1
            for j in 0 .. ks.Length - 1 do
                ks[j] <- k
                k <- ends[k]
            ks
    /// The nodes of the code as written that node j stands for, its subtree aside.
    let weight j = (if has TermFlags.Wrapper flags[j] then 0 else 1) + folded[j]
    /// Folds the nodes a rewrite at i leaves out into i, so that sizes still count them.
    let fold i (dropped: int seq) =
        for j in dropped do folded[i] <- folded[i] + weight j
    /// The nodes of a subtree as it now stands.
    let subtree j =
        let found = List<int> ()
        let todo = Stack<int> [ j ]
        while todo.Count > 0 do
            let k = todo.Pop ()
            found.Add k
            for c in kidsOf k do todo.Push c
        found
    let rehash i =
        let ks = kidsOf i
        let mutable h = if has TermFlags.Local flags[i] then anyLocal else labelHash labels[i]
        h <- Fnv.step h (int64 ks.Length)
        for k in ks do h <- Fnv.step h hashes[k]
        hashes[i] <- h
    /// The nodes in each slot, and the shape's own nodes in preorder, if node i has the shape.
    let matches shape i =
        let slots = Dictionary<Role, int> ()
        let own = List<int> ()
        let rec go shape i =
            match shape with
            | Slot s ->
                slots[s] <- i
                true
            | Node (label, kids) ->
                own.Add i
                let ks = kidsOf i
                labels[i] = label && ks.Length = kids.Length && List.forall2 go kids (List.ofArray ks)
        if go shape i then Some (slots, own) else None
    /// The labels of the locals a subtree binds, and of those it uses.
    let localsIn i =
        let bound, used = HashSet<int> (), HashSet<int> ()
        for j in i .. ends[i] - 1 do
            if has TermFlags.Binder t.Flags[j] then bound.Add t.Labels[j] |> ignore
            elif has TermFlags.Local t.Flags[j] then used.Add t.Labels[j] |> ignore
        bound, used
    /// Would putting b before a move a use of a local before what binds it?
    let crosses a b =
        (binds[a] || binds[b])
        && (let boundA, usedA = localsIn a
            let boundB, usedB = localsIn b
            boundA.Overlaps usedB || boundB.Overlaps usedA)
    let same a b =
        let todo = Stack<struct (int * int)> ()
        todo.Push (struct (a, b))
        let mutable alike = true
        while alike && todo.Count > 0 do
            let struct (x, y) = todo.Pop ()
            let kx, ky = kidsOf x, kidsOf y
            alike <- hashes[x] = hashes[y] && labels[x] = labels[y] && kx.Length = ky.Length
            if alike then Array.iter2 (fun x y -> todo.Push (struct (x, y))) kx ky
        alike
    /// The nodes of two subtrees the same does, paired.
    let pairs a b =
        let found = List<struct (int * int)> ()
        let todo = Stack<struct (int * int)> [ struct (a, b) ]
        while todo.Count > 0 do
            let struct (x, y) = todo.Pop ()
            found.Add (struct (x, y))
            Array.iter2 (fun x y -> todo.Push (struct (x, y))) (kidsOf x) (kidsOf y)
        found
    let binary i =
        match kidsOf i with
        | [| a; b |] -> ValueSome (struct (a, b))
        | _ -> ValueNone
    /// Each node's parent in the term as written, the root its own.
    let parents =
        lazy
            let p = Array.zeroCreate n
            for i in 0 .. n - 1 do
                let mutable k = i + 1
                for _ in 1 .. t.Children[i] do
                    p[k] <- i
                    k <- ends[k]
            p
    let isNull i = labels[i] = r.Null && t.Children[i] = 0 && not (rewritten.ContainsKey i)
    /// What a negation at i negates, and the negation's own nodes.
    let negated (nots: Shape list) i =
        nots |> List.tryPick (fun shape -> matches shape i |> Option.map (fun (slots, own) -> slots[Role.Operand], own))
    let tryRule i rule =
        match rule with
        | Flip into ->
            match binary i with
            | ValueSome (struct (a, b)) when not (crosses a b) ->
                labels[i] <- into
                rewritten[i] <- [| b; a |]
                true
            | _ -> false
        | Negate (shape, negations) ->
            match matches shape i with
            | Some (slots, own) ->
                let o = slots[Role.Operand]
                match negations.TryGetValue labels[o] with
                | true, opposite when (kidsOf o).Length = 2 ->
                    fold i (Seq.append (Seq.filter ((<>) i) own) [ o ])
                    labels[i] <- opposite
                    rewritten[i] <- kidsOf o
                    true
                | _ -> false
            | None -> false
        | NullLast ->
            match binary i with
            | ValueSome (struct (a, b)) when isNull a && not (isNull b) ->
                rewritten[i] <- [| b; a |]
                true
            | _ -> false
        | NullSpelling (shape, comparison) ->
            match matches shape i with
            | Some (slots, own) ->
                let x = slots[Role.Operand]
                let nul = own |> Seq.filter (fun j -> t.Children[j] = 0) |> Seq.last
                fold i (own |> Seq.filter (fun j -> j <> i && j <> nul))
                labels[nul] <- r.Null
                flags[nul] <- TermFlags.Respelled ||| (if has TermFlags.Hole flags[x] then TermFlags.Hole ||| TermFlags.Root else TermFlags.None)
                rehash nul
                labels[i] <- comparison
                rewritten[i] <- [| x; nul |]
                true
            | None -> false
        | Compound (compounds, initializers, plain) ->
            match binary i with
            | ValueSome (struct (target, value)) when not (initializers.Contains labels[parents.Value[i]]) ->
                let readOnce j = has TermFlags.Local flags[j] || plain.Contains (kindOf labels[j])
                match compounds.TryGetValue labels[value], binary value with
                | (true, compound), ValueSome (struct (again, e)) when same target again && Seq.forall readOnce (subtree target) ->
                    fold i (Seq.append [ value ] (subtree again))
                    for struct (x, y) in pairs target again do
                        echoes.Add { Start = t.Starts[x]; Length = t.Lengths[x]; CopyStart = t.Starts[y]; CopyLength = t.Lengths[y] }
                    labels[i] <- compound
                    rewritten[i] <- [| target; e |]
                    true
                | _ -> false
            | _ -> false
        | SwapBranches (shape, nots, complements) ->
            match matches shape i with
            | Some (slots, own) ->
                let a, b = slots[Role.Then], slots[Role.Else]
                let condition = slots[Role.Condition]
                // the bottom-up pass has made !(a == b) an a != b by now
                let complement () =
                    match complements.TryGetValue labels[condition] with
                    | true, into when (kidsOf condition).Length = 2 ->
                        labels[condition] <- into
                        // a variable in its place would read a != b as a == b
                        flags[condition] <- flags[condition] ||| TermFlags.Respelled
                        rehash condition
                        Some condition
                    | _ -> None
                let swapped =
                    if crosses a b then None
                    else
                        match negated nots condition with
                        | Some (c, negation) ->
                            fold i negation
                            Some c
                        | None -> complement ()
                match swapped with
                | Some c ->
                    let into = Dictionary<int, int> ()
                    into[condition] <- c
                    into[a] <- b
                    into[b] <- a
                    let skeleton = own.ToArray ()
                    let kids = skeleton |> Array.map (fun j -> kidsOf j |> Array.map (fun k -> match into.TryGetValue k with | true, x -> x | _ -> k))
                    Array.iter2 (fun j ks -> rewritten[j] <- ks) skeleton kids
                    for j in Array.rev skeleton do
                        rehash j
                        exits[j] <- kidsOf j |> Array.fold (fun e k -> e ||| exits[k]) Exits.None
                    true
                | None -> false
            | None -> false
    let mutable changed = false
    for i in n - 1 .. -1 .. 0 do
        let mutable b = has TermFlags.Binder t.Flags[i]
        let mutable k = i + 1
        for _ in 1 .. t.Children[i] do
            b <- b || binds[k]
            k <- ends[k]
        binds[i] <- b
        rehash i
        match r.Rules.TryGetValue labels[i] with
        | true, rules when rules |> List.exists (tryRule i) ->
            changed <- true
            rehash i
        | _ -> ()
    if not changed then t
    else
    let order = List<int> (n)
    let counts = List<int> (n)
    let todo = Stack<int> ()
    todo.Push 0
    while todo.Count > 0 do
        let i = todo.Pop ()
        let ks = kidsOf i
        order.Add i
        counts.Add ks.Length
        for j in ks.Length - 1 .. -1 .. 0 do todo.Push ks[j]
    let pick (xs: 'x array) = order |> Seq.map (fun i -> xs[i]) |> Array.ofSeq
    let renumbered = Array.create n -1
    order |> Seq.iteri (fun k i -> renumbered[i] <- k)
    // what a dropped node's code does, its nearest kept ancestor's does
    let rec kept i = if renumbered[i] >= 0 then renumbered[i] else kept parents.Value[i]
    { t with
        Labels = pick labels
        Children = counts.ToArray ()
        Flags = pick flags
        Starts = pick t.Starts
        Lengths = pick t.Lengths
        Folded = pick folded
        Echoes = Array.append t.Echoes (echoes.ToArray ())
        Touches = t.Touches |> Array.map (fun f -> { f with Node = kept f.Node }) |> Array.sortBy _.Node
        Unseen = t.Unseen |> Array.map kept |> Array.distinct |> Array.sort
        Exits = pick exits }

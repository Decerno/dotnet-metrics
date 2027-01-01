/// Terms, the trees abstraction search compares: labels shared by every file,
/// and a builder that lays a tree out in preorder.
module DotnetMetrics.Terms

open System.Collections.Concurrent
open System.Collections.Generic

let private ids = ConcurrentDictionary<string, int> ()
let private names = ResizeArray<string> ()

/// The id of a label, the same for every file and thread.
let label (text: string) =
    match ids.TryGetValue text with
    | true, id -> id
    | _ ->
        lock names (fun () ->
            match ids.TryGetValue text with
            | true, id -> id
            | _ ->
                let id = names.Count
                names.Add text
                ids[text] <- id
                id)

let labelText id = lock names (fun () -> names[id])

/// A label's text: its kind, then the words it holds.
let labelOf (kind: string) (words: string) = kind + " " + words

/// A label's kind: its text up to the words.
let kindOf (text: string) =
    match text.IndexOf ' ' with
    | -1 -> text
    | i -> text.Substring (0, i)

/// Kinds of node a front end makes up, beside its language's own syntax.
type MadeUp =
    /// A local or parameter, by its name.
    | Local = 0
    /// The node over a definition's bodies.
    | Body = 1
    /// F#: an assignment to a local, x <- v.
    | LocalSet = 2
    /// F#: an assignment to a local's member, x.Name <- v.
    | DotSet = 3
    /// F#: a local's member, x.Name.
    | DotGet = 4
    /// F#: an operator over its operands, as C# has it.
    | Infix = 5
    /// Consecutive statements of a block, as clone partners share them.
    | Run = 6
    /// VB: the statements of a block, which its syntax keeps beside the block's opening line.
    | Block = 7
    /// F#: where a local function, measured as a definition of its own, was
    /// left out; no run crosses it, and nothing that holds it is a pattern.
    | Helper = 8

/// The label of a made-up node holding words.
let madeUp (kind: MadeUp) words = labelOf (string kind) words

/// The label of a local or parameter, by its name.
let localText name = madeUp MadeUp.Local name

/// The label of the node over a definition's bodies.
let bodyText = string MadeUp.Body

/// The label of a run of statements.
let runLabel = label (string MadeUp.Run)

/// The nodes of the code as written that a node of these flags stands for, its
/// subtree aside: itself, unless it only wraps, and those folded into it.
let weight (flags: TermFlags) folded = (if hasAny TermFlags.Wrapper flags then 0 else 1) + folded

/// Each node's index past its subtree, from each node's count of children in preorder.
let private endsOf (children: int array) =
    let e = Array.zeroCreate children.Length
    let stack = Stack<int> ()
    for i in children.Length - 1 .. -1 .. 0 do
        let mutable last = i + 1
        for _ in 1 .. children[i] do last <- stack.Pop ()
        e[i] <- last
        stack.Push e[i]
    e

/// Each node's index past its subtree.
let ends (t: Term) = endsOf t.Children

/// A place as a front end names it, before its locals are resolved to binders.
[<Struct>]
type Target =
    /// The local whose leaf starts at an offset.
    | LocalAt of start: int
    | Instance
    /// A name that is no local, by its label.
    | Outside of name: int
    /// The local of a label in sight at the node told of, as one a local function captures.
    | LocalNamed of label: int

/// How a node's code stands to the code around it.
[<System.Flags>]
type private Placement =
    | Inline = 0uy
    /// Its parent's code doesn't reach it: a loop's body is not what its
    /// enumeration is handed.
    | OutOfReach = 1uy
    /// It runs whenever code it is handed to calls it, as a lambda's or a
    /// local function's.
    | RunsLater = 2uy
    /// The locals it declares, as a Scope, stay in sight to its parent's end,
    /// as a switch section's do.
    | SharesScope = 4uy
    /// The locals it declares, as a Scope, come in sight at its last child, as
    /// F#'s let has them: in let x = x + 1 the second x is an earlier one.
    | SeenLast = 8uy

/// Each local leaf's place: the binder in sight where it stands, else its
/// label's Free. A binder is in sight from itself to the end of the innermost
/// Scope above it; the innermost binder of a name wins. So is each label asked
/// of at a node, as LocalNamed. A Scope that SharesScope lasts to its parent's end,
/// and one that is SeenLast shows its binders from its last child on.
let private resolve (labels: int array) (children: int array) (flags: TermFlags array) (starts: int array) (placements: Placement array) (asked: Dictionary<int, List<int>>) =
    let ends = endsOf children
    let n = labels.Length
    // where each binder goes out of sight
    let scopeEnd = Array.zeroCreate n
    // where each comes in sight
    let seenFrom = Array.init n id
    let lastChild node =
        let mutable c = node + 1
        for _ in 2 .. children[node] do c <- ends[c]
        c
    let scopes = Stack<struct (int * int)> ()
    let endOf (struct (stop, _)) = stop
    let above = Stack<int> ()
    for i in 0 .. n - 1 do
        while above.Count > 0 && above.Peek () <= i do above.Pop () |> ignore
        while scopes.Count > 0 && endOf (scopes.Peek ()) <= i do scopes.Pop () |> ignore
        if hasAny TermFlags.Binder flags[i] then
            if scopes.Count > 0 then
                let struct (stop, from) = scopes.Peek ()
                scopeEnd[i] <- stop
                seenFrom[i] <- max i from
            else scopeEnd[i] <- n
        if hasAny TermFlags.Scope flags[i] then
            let stop = if hasAny Placement.SharesScope placements[i] && above.Count > 0 then above.Peek () else ends[i]
            scopes.Push (struct (stop, (if hasAny Placement.SeenLast placements[i] then lastChild i else i)))
        above.Push ends[i]
    let refs = Array.zeroCreate<Ref voption> n
    let answers = Dictionary<struct (int * int), Ref> ()
    let inSight = Dictionary<int, Stack<int>> ()
    let placeOf i label =
        match inSight.TryGetValue label with
        | true, stack ->
            while stack.Count > 0 && scopeEnd[stack.Peek ()] <= i do stack.Pop () |> ignore
            if stack.Count > 0 then Bound starts[stack.Peek ()] else Free label
        | _ -> Free label
    let show binder =
        match inSight.TryGetValue labels[binder] with
        | true, stack -> stack.Push binder
        | _ -> inSight[labels[binder]] <- Stack [ binder ]
    let waiting = Dictionary<int, List<int>> ()
    for i in 0 .. n - 1 do
        match waiting.TryGetValue i with
        | true, binders -> for binder in binders do show binder
        | _ -> ()
        if hasAny TermFlags.Binder flags[i] then
            if seenFrom[i] = i then show i
            else
                match waiting.TryGetValue seenFrom[i] with
                | true, binders -> binders.Add i
                | _ -> waiting[seenFrom[i]] <- List [ i ]
        if hasAny TermFlags.Local flags[i] then
            refs[i] <- ValueSome (if hasAny TermFlags.Binder flags[i] then Bound starts[i] else placeOf i labels[i])
        match asked.TryGetValue i with
        | true, ls -> for l in ls do answers[struct (i, l)] <- placeOf i l
        | _ -> ()
    refs, answers

/// Each node's innermost Unseen node whose code reaches it, itself or above
/// it, else -1: none does past a Naming node, nor past a node OutOfReach.
let private reachers (children: int array) (conducts: Conduct array) (placements: Placement array) =
    let n = children.Length
    let reacher = Array.create n -1
    // what each node's children inherit, and what one OutOfReach of it does
    let given, around = Array.create n -1, Array.create n -1
    let ends = endsOf children
    let parents = Stack<int> ()
    for i in 0 .. n - 1 do
        while parents.Count > 0 && ends[parents.Peek ()] <= i do parents.Pop () |> ignore
        let inherited =
            if parents.Count = 0 then -1
            else
                let p = parents.Peek ()
                if hasAny Placement.OutOfReach placements[i] then around[p] else given[p]
        reacher[i] <-
            match conducts[i] with
            | Unseen -> i
            | Naming -> -1
            | _ -> inherited
        given[i] <- reacher[i]
        around[i] <- inherited
        parents.Push i
    reacher

/// A term built node by node: a node is added before its children, and told
/// how many it has and what it is once they are in. What a node's code does
/// is told while it is the latest node added and not yet finished.
type Builder () =
    let labels = List<int> ()
    let children = List<int> ()
    let flags = List<TermFlags> ()
    let starts = List<int> ()
    let lengths = List<int> ()
    let exits = List<Exits> ()
    let conducts = List<Conduct> ()
    let placements = List<Placement> ()
    // what the leaves that read as locals but name members stand for
    let members = Dictionary<int, Target> ()
    // the leaves that name a local declared out of the body unless a binder is in sight
    let outward = Dictionary<int, int> ()
    // the nodes added and not yet finished, innermost on top
    let unfinished = Stack<int> ()
    let told = List<struct (int * Access * Target)> ()
    // the names that nodes declare anew, by label
    let hiding = List<struct (int * int)> ()
    // each local's node, a leaf, in order, and each name's
    let locals = List<int> ()
    let named = Dictionary<int, List<int>> ()
    /// How many of nodes, in order, come before node.
    let before (nodes: List<int>) (node: int) =
        let i = nodes.BinarySearch node
        if i >= 0 then i else ~~~i
    let place node p = placements[node] <- placements[node] ||| p

    /// Synthetic nodes have no source. Only the compact arrays encode them as zeroes.
    member _.Add (span: OffsetSpan voption) =
        let struct (start, length) =
            match span with
            | ValueSome s -> struct (s.Offset, s.Length)
            | ValueNone -> struct (0, 0)
        labels.Add 0
        children.Add 0
        flags.Add TermFlags.None
        starts.Add start
        lengths.Add length
        exits.Add Exits.None
        conducts.Add Plain
        placements.Add Placement.Inline
        unfinished.Push (labels.Count - 1)
        labels.Count - 1

    member _.Finish (node: int, label: int, count: int, f: TermFlags) =
        if unfinished.Pop () <> node then invalidOp "nodes are finished in the order they were added, innermost first"
        labels[node] <- label
        children[node] <- count
        flags[node] <- f
        if unfinished.Count > 0 then
            let parent = unfinished.Peek ()
            exits[parent] <- exits[parent] ||| exits[node]
        if hasAny TermFlags.Local f then
            locals.Add node
            match named.TryGetValue label with
            | true, nodes -> nodes.Add node
            | _ -> named[label] <- List [ node ]

    member _.Count = labels.Count

    /// The latest node added.
    member _.Latest = labels.Count - 1

    member _.StartOf (node: int) = starts[node]

    /// The latest unfinished node's code does this to a place.
    member _.Tell (access: Access, target: Target) = told.Add (struct (unfinished.Peek (), access, target))

    /// The latest unfinished node declares a local of this label: an earlier one
    /// of its name is out of sight from there on, so code that uses that stays before it.
    member _.Hides (label: int) = hiding.Add (struct (unfinished.Peek (), label))

    /// The latest unfinished node's code may leave so.
    member _.Exit (e: Exits) =
        let node = unfinished.Peek ()
        exits[node] <- exits[node] ||| e

    /// What the latest unfinished node's own code does. Unseen code may
    /// throw, and may change every place read under it, unless Naming or
    /// OutOfReach keeps it out; a node not told is Plain.
    member b.Conduct (c: Conduct) =
        let node = unfinished.Peek ()
        conducts[node] <- c
        if c = Unseen then b.Exit Exits.MayThrow

    /// The code of a node's parent doesn't reach the node's subtree: as a
    /// loop's body is not what its enumeration is handed.
    member _.OutOfReach (node: int) = place node Placement.OutOfReach

    /// The latest unfinished node's code runs later, whenever code it is
    /// handed to calls it, as a lambda's or a local function's: what it does
    /// to places declared outside it, any Unseen code of the term may do.
    member _.RunsLater () = place (unfinished.Peek ()) Placement.RunsLater

    /// The locals the latest unfinished node declares, a Scope, stay in sight
    /// to the end of its parent, as a switch section's do.
    member _.SharesScope () = place (unfinished.Peek ()) Placement.SharesScope

    /// The locals the latest unfinished node declares, a Scope, come in sight at
    /// its last child, as those of F#'s let do.
    member _.SeenLast () = place (unfinished.Peek ()) Placement.SeenLast

    /// A leaf reads as a local but names this, or something outside the body.
    member _.NamesMember (leaf: int, target: Target) = members[leaf] <- target

    /// A leaf reads as a local of the body. If no binder of it is in sight, it
    /// is one a local function captures, which name's Outer stands for: other
    /// code reaches it as it does a field, so it is part of this.
    member _.MayCapture (leaf: int, name: int) = outward[leaf] <- name

    /// How the latest unfinished node's code, so far, may leave.
    member _.Exiting = exits[unfinished.Peek ()]

    /// The latest unfinished node's code keeps these exits from the code around it,
    /// as a catch does a bare throw, or a lambda every exit.
    member _.Contain (e: Exits) =
        let node = unfinished.Peek ()
        exits[node] <- exits[node] &&& ~~~e

    /// Marks a finished node as f too.
    member _.Mark (node: int, f: TermFlags) = flags[node] <- flags[node] ||| f

    member _.Span (node: int, span: OffsetSpan) =
        starts[node] <- span.Offset
        lengths[node] <- span.Length

    /// The locals from a node on: each one's node, label, start, and whether it is declared there.
    member _.Locals (from: int) =
        [ for i in from .. labels.Count - 1 do
              if hasAny TermFlags.Local flags[i] then
                  struct (i, labels[i], starts[i], hasAny TermFlags.Binder flags[i]) ]

    /// The locals from a node on that start before an offset, as Locals has them.
    member _.LocalsBefore (from: int, offset: int) =
        [ let mutable k = before locals from
          while k < locals.Count && starts[locals[k]] < offset do
              let i = locals[k]
              yield struct (i, labels[i], starts[i], hasAny TermFlags.Binder flags[i])
              k <- k + 1 ]

    /// How many locals of a label there are from a node on.
    member _.Uses (label: int, from: int) =
        match named.TryGetValue label with
        | true, nodes -> nodes.Count - before nodes from
        | _ -> 0

    /// The term, each local resolved: a leaf reads its place, or declares it.
    /// Unseen code mutates each place read in its reach.
    member _.Term =
        let labels, children, flags, starts = labels.ToArray (), children.ToArray (), flags.ToArray (), starts.ToArray ()
        let asked = Dictionary<int, List<int>> ()
        let ask node label =
            match asked.TryGetValue node with
            | true, ls -> ls.Add label
            | _ -> asked[node] <- List [ label ]
        for struct (node, _, target) in told do
            match target with
            | LocalNamed label -> ask node label
            | _ -> ()
        for struct (node, label) in hiding do ask node label
        let placements = placements.ToArray ()
        let refs, answers = resolve labels children flags starts placements asked
        let leafAt = Dictionary<int, int> ()
        for i in locals do leafAt.TryAdd (starts[i], i) |> ignore
        let touches = List<Touch> ()
        let touch node access place = touches.Add { Node = node; Access = access; Ref = place }
        // a leaf that names a member touches that too: the front end can't
        // always tell, and the local it reads as is then the one meant
        let touchAt leaf node access =
            touch node access refs[leaf].Value
            match members.TryGetValue leaf with
            | true, target ->
                let access = if access = Access.Rebinds then Access.Mutates else access
                match target with
                | Outside name -> touch node access (Outer name)
                | _ -> touch node access This
                if access = Access.Mutates then touch node access This
            | _ -> ()
            match outward.TryGetValue leaf, refs[leaf] with
            | (true, name), ValueSome (Free _) ->
                let access = if access = Access.Rebinds then Access.Mutates else access
                touch node access (Outer name)
                touch node access This
            | _ -> ()
        for i in locals do
            let access = if hasAny TermFlags.Binder flags[i] then Access.Declares else Access.Reads
            touchAt i i access
        for struct (node, access, target) in told do
            match target with
            | LocalAt start ->
                match leafAt.TryGetValue start with
                | true, leaf -> touchAt leaf node access
                | _ -> invalidOp $"no local starts at {start}"
            | Instance -> touch node access This
            | Outside name -> touch node access (Outer name)
            | LocalNamed label -> touch node access answers[struct (node, label)]
        let used = HashSet (touches |> Seq.map _.Ref)
        for struct (node, label) in hiding do
            let earlier = answers[struct (node, label)]
            if used.Contains earlier then touch node Access.Declares earlier
        let conducts = conducts.ToArray ()
        let reacher = reachers children conducts placements
        let ends = endsOf children
        // each node's innermost node that RunsLater, itself or above it
        let laterAbove = Array.create labels.Length -1
        let open' = Stack<int> ()
        for i in 0 .. labels.Length - 1 do
            while open'.Count > 0 && ends[open'.Peek ()] <= i do open'.Pop () |> ignore
            if hasAny Placement.RunsLater placements[i] then open'.Push i
            if open'.Count > 0 then laterAbove[i] <- open'.Peek ()
        let escaping = HashSet<struct (Access * Ref)> ()
        let within (outer: int) (r: Ref) =
            match r with
            | Bound start -> starts[outer] <= start && start < starts[outer] + lengths[outer]
            | _ -> false
        for touch in List.ofSeq touches do
            if touch.Access = Access.Reads && reacher[touch.Node] >= 0 then
                touches.Add { Node = reacher[touch.Node]; Access = Access.Mutates; Ref = touch.Ref }
        for touch in touches do
            if touch.Access <> Access.Declares && laterAbove[touch.Node] >= 0 && not (within laterAbove[touch.Node] touch.Ref) then
                escaping.Add (struct (touch.Access, touch.Ref)) |> ignore
                // it may hand on what it reads, as () => o does, to be changed there
                if touch.Access = Access.Reads then escaping.Add (struct (Access.Mutates, touch.Ref)) |> ignore
        { Statements = Listed
          Labels = labels
          Children = children
          Flags = flags
          Starts = starts
          Lengths = lengths.ToArray ()
          Folded = Array.zeroCreate labels.Length
          Echoes = [||]
          Touches = touches.ToArray () |> Array.sortBy _.Node
          Unseen = [| for i in 0 .. conducts.Length - 1 do if conducts[i] = Unseen then i |]
          LaterTouches = Array.ofSeq escaping
          Exits = exits.ToArray () }

/// What the code of a node's subtree does.
let effects (t: Term) (ends: int array) (node: int) =
    /// The first position in xs, in order of node, whose node isn't before n.
    let first (nodeOf: 'x -> int) (xs: 'x array) n =
        let mutable lo, hi = 0, xs.Length
        while lo < hi do
            let mid = (lo + hi) / 2
            if nodeOf xs[mid] < n then lo <- mid + 1 else hi <- mid
        lo
    let reads, declares, rebinds, mutates = HashSet<Ref> (), HashSet<Ref> (), HashSet<Ref> (), HashSet<Ref> ()
    let add access place =
        match access with
        | Access.Reads -> reads.Add place
        | Access.Declares -> declares.Add place
        | Access.Rebinds -> rebinds.Add place
        | _ -> mutates.Add place
        |> ignore
    for k in first _.Node t.Touches node .. first _.Node t.Touches ends[node] - 1 do
        add t.Touches[k].Access t.Touches[k].Ref
    if first id t.Unseen node < first id t.Unseen ends[node] then
        for struct (access, place) in t.LaterTouches do add access place
    { Reads = Array.ofSeq reads
      Declares = Array.ofSeq declares
      Rebinds = Array.ofSeq rebinds
      Mutates = Array.ofSeq mutates
      Exits = t.Exits[node] }

/// Two bodies' terms as one, its root over both roots' children, as a C#
/// property's accessors are.
let merge (a: Term) (b: Term) =
    let join (root: 'x) (xs: 'x array) (ys: 'x array) = Array.concat [ [| root |]; xs[1..]; ys[1..] ]
    let moved node = if node = 0 then 0 else node + a.Labels.Length - 1
    { Statements = a.Statements
      Labels = join a.Labels[0] a.Labels b.Labels
      Children = join (a.Children[0] + b.Children[0]) a.Children b.Children
      Flags = join a.Flags[0] a.Flags b.Flags
      Starts = join a.Starts[0] a.Starts b.Starts
      Lengths = join a.Lengths[0] a.Lengths b.Lengths
      Folded = join a.Folded[0] a.Folded b.Folded
      Echoes = Array.append a.Echoes b.Echoes
      Touches =
        Array.append a.Touches (b.Touches |> Array.map (fun f -> { f with Node = moved f.Node }))
        |> Array.sortBy _.Node
      Unseen = Array.append a.Unseen (b.Unseen |> Array.map moved) |> Array.sort
      LaterTouches = Array.append a.LaterTouches b.LaterTouches |> Array.distinct
      Exits = join (a.Exits[0] ||| b.Exits[0]) a.Exits b.Exits }

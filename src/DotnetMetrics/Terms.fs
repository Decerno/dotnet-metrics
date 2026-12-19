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

/// A term built node by node: a node is added before its children, and told
/// how many it has and what it is once they are in.
type Builder () =
    let labels = List<int> ()
    let children = List<int> ()
    let flags = List<TermFlags> ()
    let starts = List<int> ()
    let lengths = List<int> ()

    member _.Add (start: int, length: int) =
        labels.Add 0
        children.Add 0
        flags.Add TermFlags.None
        starts.Add start
        lengths.Add length
        labels.Count - 1

    member _.Finish (node: int, label: int, count: int, f: TermFlags) =
        labels[node] <- label
        children[node] <- count
        flags[node] <- f

    member _.Count = labels.Count

    /// Marks a finished node as f too.
    member _.Mark (node: int, f: TermFlags) = flags[node] <- flags[node] ||| f

    member _.Span (node: int, start: int, length: int) =
        starts[node] <- start
        lengths[node] <- length

    /// The locals from a node on: each one's node, label, start, and whether it is declared there.
    member _.Locals (from: int) =
        [ for i in from .. labels.Count - 1 do
              if flags[i] &&& TermFlags.Local <> TermFlags.None then
                  struct (i, labels[i], starts[i], flags[i] &&& TermFlags.Binder <> TermFlags.None) ]

    member _.Term =
        { ChainedSequences = false
          Labels = labels.ToArray ()
          Children = children.ToArray ()
          Flags = flags.ToArray ()
          Starts = starts.ToArray ()
          Lengths = lengths.ToArray () }

/// Two bodies' terms as one, its root over both roots' children, as a C#
/// property's accessors are.
let merge (a: Term) (b: Term) =
    let join (root: 'x) (xs: 'x array) (ys: 'x array) = Array.concat [ [| root |]; xs[1..]; ys[1..] ]
    { ChainedSequences = a.ChainedSequences
      Labels = join a.Labels[0] a.Labels b.Labels
      Children = join (a.Children[0] + b.Children[0]) a.Children b.Children
      Flags = join a.Flags[0] a.Flags b.Flags
      Starts = join a.Starts[0] a.Starts b.Starts
      Lengths = join a.Lengths[0] a.Lengths b.Lengths }

/// Each node's index past its subtree.
let ends (t: Term) =
    let e = Array.zeroCreate t.Labels.Length
    let stack = Stack<int> ()
    for i in t.Labels.Length - 1 .. -1 .. 0 do
        let mutable last = i + 1
        for _ in 1 .. t.Children[i] do last <- stack.Pop ()
        e[i] <- last
        stack.Push e[i]
    e

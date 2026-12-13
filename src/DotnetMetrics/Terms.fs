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

    member _.Term =
        { Labels = labels.ToArray ()
          Children = children.ToArray ()
          Flags = flags.ToArray ()
          Starts = starts.ToArray ()
          Lengths = lengths.ToArray () }

/// Two bodies' terms as one, its root over both roots' children, as a C#
/// property's accessors are.
let merge (a: Term) (b: Term) =
    let join (root: 'x) (xs: 'x array) (ys: 'x array) = Array.concat [ [| root |]; xs[1..]; ys[1..] ]
    { Labels = join a.Labels[0] a.Labels b.Labels
      Children = join (a.Children[0] + b.Children[0]) a.Children b.Children
      Flags = join a.Flags[0] a.Flags b.Flags
      Starts = join a.Starts[0] a.Starts b.Starts
      Lengths = join a.Lengths[0] a.Lengths b.Lengths }

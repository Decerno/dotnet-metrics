/// How a function sits in the call graph. An edge (caller, callee) says caller
/// refers to callee. Fan-in is how many distinct functions refer to one,
/// fan-out how many it refers to; recursion counts for neither. Reach, the
/// functions that refer to it at any distance, is what a change to it can break.
module DotnetMetrics.Calls

/// The reach past which a function counts as depended on by everything.
let reachCap = 100

let private others edges =
    edges |> Seq.filter (fun (a, b) -> a <> b) |> Seq.distinct

let fanIn edges = others edges |> Seq.countBy snd |> Map.ofSeq
let fanOut edges = others edges |> Seq.countBy fst |> Map.ofSeq

/// 1 with nothing depending on it, rising on a log scale to 2 at reachCap.
let reachFactor reach =
    1.0 + log (1.0 + float (min reach reachCap)) / log (1.0 + float reachCap)

/// Everything reachable from starts through next, starts included.
let closure (next: 'a -> 'a list) (starts: 'a seq) =
    let seen = System.Collections.Generic.HashSet<'a> HashIdentity.Structural
    let pending = System.Collections.Generic.Stack<'a> ()
    for x in starts do
        if seen.Add x then pending.Push x
    while pending.Count > 0 do
        for y in next (pending.Pop ()) do
            if seen.Add y then pending.Push y
    Set.ofSeq seen

/// Strongly connected components of a graph over 0 .. n - 1, by Tarjan's
/// algorithm with a stack of its own: each node's component, and how many.
let private components (next: int array array) =
    let n = next.Length
    let index = Array.create n -1
    let low = Array.zeroCreate n
    let onStack = Array.zeroCreate n
    let comp = Array.create n -1
    let stack = System.Collections.Generic.Stack<int> ()
    let calls = System.Collections.Generic.Stack<struct (int * int)> ()
    let mutable counter = 0
    let mutable count = 0
    let visit v =
        index[v] <- counter
        low[v] <- counter
        counter <- counter + 1
        stack.Push v
        onStack[v] <- true
        calls.Push (struct (v, 0))
    for root in 0 .. n - 1 do
        if index[root] < 0 then
            visit root
            while calls.Count > 0 do
                let struct (v, k) = calls.Pop ()
                if k < next[v].Length then
                    calls.Push (struct (v, k + 1))
                    let w = next[v][k]
                    if index[w] < 0 then visit w
                    elif onStack[w] then low[v] <- min low[v] index[w]
                else
                    if low[v] = index[v] then
                        let mutable w = -1
                        while w <> v do
                            w <- stack.Pop ()
                            onStack[w] <- false
                            comp[w] <- count
                        count <- count + 1
                    if calls.Count > 0 then
                        let struct (u, _) = calls.Peek ()
                        low[u] <- min low[u] low[v]
    comp, count

/// For each node, how many others reach it through the edges. Nodes of one
/// cycle reach each other and have the same callers, so the walk goes over
/// the graph of cycles, once for each.
let reach (edges: ('a * 'a) seq) : Map<'a, int> =
    let ids = System.Collections.Generic.Dictionary<'a, int> HashIdentity.Structural
    let nodes = ResizeArray<'a> ()
    let id x =
        match ids.TryGetValue x with
        | true, i -> i
        | _ ->
            ids.Add (x, nodes.Count)
            nodes.Add x
            nodes.Count - 1
    let pairs = others edges |> Seq.map (fun (a, b) -> id a, id b) |> Array.ofSeq
    let n = nodes.Count
    let callers = Array.init n (fun _ -> ResizeArray<int> ())
    for a, b in pairs do callers[b].Add a
    let comp, count = components (callers |> Array.map (fun c -> c.ToArray ()))
    let size = Array.zeroCreate count
    for c in comp do size[c] <- size[c] + 1
    let above = Array.init count (fun _ -> System.Collections.Generic.HashSet<int> ())
    for a, b in pairs do
        if comp[a] <> comp[b] then above[comp[b]].Add comp[a] |> ignore
    let above = above |> Array.map Array.ofSeq
    let seen = Array.create count -1
    let queue = ResizeArray<int> ()
    let reached c =
        queue.Clear ()
        queue.Add c
        seen[c] <- c
        let mutable total = 0
        let mutable i = 0
        while i < queue.Count do
            let x = queue[i]
            total <- total + size[x]
            for y in above[x] do
                if seen[y] <> c then
                    seen[y] <- c
                    queue.Add y
            i <- i + 1
        total
    let total = Array.init count reached
    seq { for i in 0 .. n - 1 do if callers[i].Count > 0 then nodes[i], total[comp[i]] - 1 } |> Map.ofSeq

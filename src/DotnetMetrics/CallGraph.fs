/// The call graph between a project's functions, by name.
///
/// There is no semantic model here, only syntax, so a reference resolves to a
/// function of that name: one in the same type or module first, then one in
/// the same file, then the only one in the project. A name several functions
/// elsewhere share stays unresolved rather than guessed at. Test code is left
/// out of the graph, so a function only tests call has no callers.
///
/// Tests get links of their own, after the static test-to-code traceability
/// of Gergely et al. (2018): the production functions a test refers to,
/// itself or through other test code such as helpers and base classes.
module DotnetMetrics.CallGraph

type private Node = { File: int; Index: int }

/// How far resolving a reference goes past what its name settles.
type private Reach =
    /// A name several candidates share resolves to none of them.
    | Settled
    /// A name several candidates share resolves to every one of them.
    | Shared
    /// As Shared, and a call through an instance, such as b.Execute() or a
    /// property WorkerUnderTest, or with no qualifier at all, resolves to
    /// every function of that name, whatever is nearby.
    | Any

/// A function resolving a caller's reference to the nodes it names among candidates.
let private resolver (fs: FileMetrics array) (candidates: (Node * FunctionMetrics) list) reach =
    // VB resolves a name whatever its case; C# and F# only as written
    let byName = candidates |> List.groupBy (fun (_, fn) -> fn.SimpleName) |> Map.ofList
    let byLowerName = candidates |> List.groupBy (fun (_, fn) -> Syntax.nameKey SourceLanguage.VisualBasic fn.SimpleName) |> Map.ofList
    // a qualifier names a container when it is the container or a dotted suffix of it
    let suffixes (comparer: System.StringComparer) =
        let set = System.Collections.Generic.HashSet<string> (comparer)
        for _, (fn: FunctionMetrics) in candidates do
            let c = fn.Container
            set.Add c |> ignore
            for i in 0 .. c.Length - 1 do
                if c[i] = '.' then set.Add (c.Substring (i + 1)) |> ignore
        set
    let containerSuffixes = suffixes System.StringComparer.Ordinal
    let containerSuffixesAnyCase = suffixes System.StringComparer.OrdinalIgnoreCase
    let instance (q: string) = q = "this" || q = "base" || q = "x" || q.StartsWith "_" || System.Char.IsLower q[0]
    fun (caller: Node) (callerFn: FunctionMetrics) (reference: string) ->
        let language = fs[caller.File].Language
        let name = Syntax.referenceName reference
        let qualifier = if name = reference then None else Some (reference.Substring (0, reference.Length - name.Length - 1))
        let named = if Syntax.caseInsensitive language then Map.tryFind (Syntax.nameKey language name) byLowerName else Map.tryFind name byName
        let inContainer q (fn: FunctionMetrics) = Syntax.endsWithName language fn.Container q
        match named, qualifier with
        | None, _ -> []
        | Some named, Some q when (if Syntax.caseInsensitive language then containerSuffixesAnyCase else containerSuffixes).Contains q ->
            named |> List.filter (fun (n, fn) -> n <> caller && inContainer q fn) |> List.map fst
        | Some _, Some q when not (instance q) && reach <> Any -> []
        // its own type's function of that name may be an overload of a base class's, which may be anywhere
        | Some named, _ when reach = Any -> named |> List.filter (fun (n, _) -> n <> caller) |> List.map fst
        | Some named, _ ->
            let named = named |> List.filter (fun (n, _) -> n <> caller)
            let sameContainer = named |> List.filter (fun (n, fn) -> n.File = caller.File && fn.Container = callerFn.Container)
            let sameFile = named |> List.filter (fun (n, _) -> n.File = caller.File)
            match sameContainer, sameFile, named with
            | (_ :: _ as xs), _, _ -> xs
            | [], (_ :: _ as xs), _ -> xs
            | [], [], [ x ] -> [ x ]
            | [], [], xs when reach <> Settled -> xs
            | _ -> []
            |> List.map fst

let private nodesOf (fs: FileMetrics array) =
    [ for i, f in Array.indexed fs do
          for j, fn in List.indexed f.Functions -> { File = i; Index = j }, fn ]

let private isProduction (fs: FileMetrics array) (n: Node, fn: FunctionMetrics) = not fs[n.File].Context.Test && fn.Kind <> DefinitionKind.Test

/// The files with :FanIn, :FanOut and :Reach set on every function that isn't a test.
let annotate (files: FileMetrics list) =
    let fs = Array.ofList files
    let nodes = nodesOf fs |> List.filter (isProduction fs)
    let resolve = resolver fs nodes Settled
    let edges =
        [ for node, fn in nodes do
              for name in List.distinct fn.References do
                  for target in resolve node fn name do
                      yield node, target ]
    let fanIn = Calls.fanIn edges
    let fanOut = Calls.fanOut edges
    let reach = Calls.reach edges
    let inGraph = nodes |> List.map fst |> Set.ofList
    fs
    |> Array.mapi (fun i f ->
        { f with
            Functions =
                f.Functions
                |> List.mapi (fun j fn ->
                    let n = { File = i; Index = j }
                    if inGraph.Contains n then
                        let count m = Map.tryFind n m |> Option.defaultValue 0 |> Some
                        { fn with FanIn = count fanIn; FanOut = count fanOut; Reach = count reach }
                    else fn) })
    |> List.ofArray

type TestLinks =
    { /// For each test, by path, line and column, the production functions it
      /// refers to, itself or through other test code.
      Refers: Map<string * int * int, Place list>
      /// Production functions no test, setup or teardown reaches at any
      /// distance; empty when there are no tests. Operators, finalizers,
      /// indexers, constructors not named after their type and pinned
      /// members, which code calls without naming them, are never listed, and
      /// in a type reached code names or reaches into, they reach what they call.
      Unreached: Place list }

/// Calls code makes without naming the function: operators, finalizers,
/// indexers, constructors such as VB's New that no reference spells, and
/// overrides, interface members and entry points.
let private calledUnnamed (fn: FunctionMetrics) =
    fn.Pinned
    || List.contains fn.Kind [ DefinitionKind.Operator; DefinitionKind.Finalizer; DefinitionKind.Indexer ]
    || fn.Kind = DefinitionKind.Constructor && fn.SimpleName <> Syntax.referenceName fn.Container

/// The links from tests, those a test attribute marks, to production code.
/// Setup and teardown, constructors and Dispose included, run without a call
/// naming them: a test refers to what those of its own type do, and what any
/// of them reaches counts as reached. A test's own links follow a name several production functions share to
/// each of them. What tests reach also follows calls through qualifiers it
/// can't tell from types, so a function counts as unreached only when nothing
/// could reach it by that name.
let testLinks (files: FileMetrics list) =
    let fs = Array.ofList files
    let functions = fs |> Array.map (fun f -> Array.ofList f.Functions)
    let fnAt (n: Node) = functions[n.File][n.Index]
    let production, testCode = nodesOf fs |> List.partition (isProduction fs)
    // each node's references resolve once per resolver, however many walks pass it
    let refs (resolve: Node -> FunctionMetrics -> string -> Node list) =
        let resolved = System.Collections.Generic.Dictionary<Node, Node list> HashIdentity.Structural
        fun (n: Node) ->
            match resolved.TryGetValue n with
            | true, xs -> xs
            | _ ->
                let fn = fnAt n
                let xs = fn.References |> List.distinct |> List.collect (resolve n fn)
                resolved[n] <- xs
                xs
    let testSettled, testShared = refs (resolver fs testCode Settled), refs (resolver fs testCode Shared)
    let productionShared, productionAny = refs (resolver fs production Shared), refs (resolver fs production Any)
    let throughTestCode testRefs productionRefs (starts: Node list) =
        Calls.closure testRefs starts |> Seq.collect productionRefs |> Set.ofSeq
    // one Place per function, shared by every test that refers to it
    let places =
        functions |> Array.mapi (fun i fns -> fns |> Array.map (Place.ofFunction fs[i].Path))
    let place (n: Node) = Array.get places[n.File] n.Index
    let tests = testCode |> List.filter (fun (_, fn) -> fn.TestFacts.IsSome) |> List.map fst
    let fixtures = testCode |> List.filter (fun (_, fn) -> fn.Fixture)
    let starts = tests @ (fixtures |> List.map fst)
    let fixturesByType = fixtures |> List.groupBy (fun (n, fn) -> n.File, fn.Container) |> Map.ofList |> Map.map (fun _ xs -> List.map fst xs)
    let fixturesOf (t: Node) = Map.tryFind (t.File, (fnAt t).Container) fixturesByType |> Option.defaultValue []
    let unnamed = production |> List.filter (snd >> calledUnnamed)
    let typeName (container: string) = Syntax.nameKey SourceLanguage.VisualBasic (Syntax.referenceName container)
    let namesIn (nodes: Node seq) =
        nodes |> Seq.collect (fun n -> (fnAt n).References) |> Seq.collect (fun r -> r.Split '.') |> Seq.map (Syntax.nameKey SourceLanguage.VisualBasic) |> Set.ofSeq
    // what code calls without naming it runs once code has a value of its type;
    // each round walks on only from what the last one added
    let rec reachFrom names (reached: Set<Node>) (starts: Node seq) =
        let added = Calls.closure (productionAny >> List.filter (reached.Contains >> not)) (starts |> Seq.filter (reached.Contains >> not))
        let reached = Set.union reached added
        let names = Set.unionMany [ names; namesIn added; added |> Set.map (fnAt >> _.Container >> typeName) ]
        match unnamed |> List.filter (fun (n, fn) -> not (reached.Contains n) && names.Contains (typeName fn.Container)) with
        | [] -> reached
        | live -> reachFrom names reached (List.map fst live)
    let reached = reachFrom (namesIn (Calls.closure testShared starts)) Set.empty (throughTestCode testShared productionAny starts)
    // a test's links by path and line, then by file and index, as a stable
    // sort of production nodes in file and index order puts them; ranked once
    let byRank =
        production
        |> List.map fst
        |> List.sortWith (fun a b ->
            let a, b = place a, place b
            match System.String.CompareOrdinal (a.Path, b.Path) with 0 -> compare a.Line b.Line | c -> c)
        |> Array.ofList
    let rank = functions |> Array.map (fun fns -> Array.create fns.Length -1)
    byRank |> Array.iteri (fun r n -> rank[n.File][n.Index] <- r)
    let linked (starts: Node list) =
        let seen = System.Collections.Generic.HashSet<int> ()
        for n in Calls.closure testSettled starts do
            for p in productionShared n do
                seen.Add (rank[p.File][p.Index]) |> ignore
        let ranks = Array.ofSeq seen
        Array.sortInPlace ranks
        ranks |> List.ofArray |> List.map (fun r -> place byRank[r])
    { Refers =
        tests
        |> List.map (fun t ->
            let fn = fnAt t
            (fs[t.File].Path, fn.Line, fn.Column), linked (t :: fixturesOf t))
        |> Map.ofList
      Unreached =
        if tests.IsEmpty then []
        else
            production
            |> List.filter (fun (n, fn) -> not (reached.Contains n || calledUnnamed fn))
            |> List.map (fst >> place)
            |> List.sortBy (fun p -> p.Path, p.Line) }

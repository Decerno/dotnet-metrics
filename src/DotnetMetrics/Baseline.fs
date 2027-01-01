/// The queue against one from an earlier run, to check what a refactor did.
/// Entries match by kind, path and name; two definitions of one name pair up
/// at the same line first, then in line order.
module DotnetMetrics.Baseline

let private keyed (others: QueueEntry list) (entries: QueueEntry list) =
    let lines = others |> List.map (fun e -> (e.Kind, e.Path, e.Name), e.Line) |> Set.ofList
    entries
    |> List.indexed
    |> List.groupBy (fun (_, e) -> e.Kind, e.Path, e.Name)
    |> List.collect (fun (k, es) ->
        es |> List.sortBy (fun (_, e) -> not (lines.Contains (k, e.Line)), e.Line) |> List.mapi (fun n (i, e) -> i, ((k, n), e)))
    |> List.sortBy fst
    |> List.map snd

/// Numbers as a JSON report carries them, so a baseline read back compares equal.
let private rounded (x: float) = System.Math.Round (x, 3)

let private changedMetrics (before: QueueEntry) (after: QueueEntry) : MetricChange list =
    let old = Map.ofList before.Metrics
    after.Metrics
    |> List.choose (fun (k, v) ->
        match Map.tryFind k old with
        | Some o when rounded o <> rounded v -> Some { Metric = k; Before = o; After = v }
        | _ -> None)

let private score (e: QueueEntry) = rounded e.Score

let compareQueues (before: QueueEntry list) (after: QueueEntry list) (analyzed: Set<string> option) =
    let old = keyed after before
    let now = keyed before after
    let oldBy = Map.ofList old
    let nowBy = Map.ofList now
    let both = now |> List.choose (fun (k, e) -> Map.tryFind k oldBy |> Option.map (fun b -> b, e))
    let gone = old |> List.filter (fun (k, _) -> not (nowBy.ContainsKey k)) |> List.map snd
    let read (e: QueueEntry) = analyzed |> Option.forall (fun a -> a.Contains e.Path)
    let moved pred =
        both
        |> List.filter (fun (b, e) -> pred (score e) (score b))
        |> List.sortBy (fun (b, e) -> -(abs (e.Score - b.Score)))
        |> List.map (fun (b, e) -> { Entry = e; BeforeScore = b.Score; Changed = changedMetrics b e })
    { Fixed = gone |> List.filter read
      Improved = moved (<)
      Worse = moved (>)
      New = now |> List.filter (fun (k, _) -> not (oldBy.ContainsKey k)) |> List.map snd
      Unchanged = both |> List.filter (fun (b, e) -> score b = score e) |> List.length
      NotAnalyzed = gone |> List.filter (read >> not) }

let withBaseline (result: AnalysisResult) before =
    match before with
    | None -> result
    | Some b ->
        let analyzed = result.Files |> List.map _.Path |> Set.ofList
        { result with SinceBaseline = Some (compareQueues b result.Queue (Some analyzed)) }

/// Leave out what ignore markers cover. A marker, a comment holding
/// `dotnet-metrics:ignore`, optionally followed by rule names, covers the
/// lines of the definition or statement after it: lint findings, the queue
/// rules a definition broke, and cleanup candidates. A marker that leaves
/// nothing out is itself a redundant-ignore finding.
module DotnetMetrics.Ignore

let private covers (m: IgnoreMarker) line rule =
    m.From <= line && line <= m.To && (match m.Rules with None -> true | Some rs -> Set.contains rule rs)

let private markerId path (m: IgnoreMarker) = path, m.Line, m.Column

let private sift (items: 'T list) (ignores: Map<string, IgnoreMarker list>) (place: 'T -> string * int) (rule: 'T -> string) =
    items
    |> List.fold
        (fun (kept, used) item ->
            let path, line = place item
            let markers = Map.tryFind path ignores |> Option.defaultValue [] |> List.filter (fun m -> covers m line (rule item))
            if markers.IsEmpty then item :: kept, used
            else kept, markers |> List.fold (fun u m -> Set.add (markerId path m) u) used)
        ([], Set.empty)
    |> fun (kept, used) -> List.rev kept, used

let private siftQueue (entries: QueueEntry list) (ignores: Map<string, IgnoreMarker list>) =
    entries
    |> List.fold
        (fun (kept, used) e ->
            let rules = e.Violations |> List.map _.Rule |> Set.ofList
            let hits = Map.tryFind e.Path ignores |> Option.defaultValue [] |> List.filter (fun m -> rules |> Set.exists (covers m e.Line))
            let covered = if hits |> List.exists (fun m -> m.Rules.IsNone) then rules else hits |> List.choose _.Rules |> Set.unionMany |> Set.intersect rules
            let left = if covered.IsEmpty then Some e else Queue.withoutRules e covered
            (match left with Some l -> l :: kept | None -> kept), hits |> List.fold (fun u m -> Set.add (markerId e.Path m) u) used)
        ([], Set.empty)
    |> fun (kept, used) -> List.rev kept, used

/// The findings less what the files' markers cover, with a redundant-ignore
/// lint for each marker that left nothing out.
let reviewed (queue: QueueEntry list) (cleanup: CleanupCandidates) (files: FileMetrics list) linters =
    let ignores = files |> List.map (fun f -> f.Path, f.Ignores) |> Map.ofList
    let lints = files |> List.collect (fun f -> Lint.withLevels linters f.Lints)
    let lints, usedLints = sift lints ignores (fun l -> l.Path, l.Line) _.Rule
    let queue, usedQueue = siftQueue queue ignores
    let priv, usedPrivate = sift cleanup.UnusedPrivate ignores (fun c -> c.Path, c.Line) (fun _ -> "unused-private")
    let pub, usedPublic = sift cleanup.UnusedPublic ignores (fun c -> c.Path, c.Line) (fun _ -> "unreferenced-public")
    let used = Set.unionMany [ usedLints; usedQueue; usedPrivate; usedPublic ]
    let redundant =
        [ for KeyValue (path, markers) in ignores do
              for m in markers do
                  if not (used.Contains (markerId path m)) then yield Lint.finding path m.Line m.Column "redundant-ignore" ]
        |> Lint.withLevels linters
    queue, { UnusedPrivate = priv; UnusedPublic = pub }, (lints @ redundant |> List.sortBy (fun l -> l.Path, l.Line, l.Column))

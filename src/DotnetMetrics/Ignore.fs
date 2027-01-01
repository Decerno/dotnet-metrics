/// Leave out what ignore markers cover. A marker, a comment holding
/// `dotnet-metrics:ignore`, optionally followed by rule names, covers the
/// lines of the definition or statement after it: lint findings, the queue
/// rules a definition broke, and cleanup candidates. A marker that leaves
/// nothing out is itself a redundant-ignore finding.
module DotnetMetrics.Ignore

let private covers (m: IgnoreMarker) line rule =
    m.Lines.FromLine <= line && line <= m.Lines.ToLine && Option.forall (Set.contains rule) m.Rules

let private markerId path (m: IgnoreMarker) = path, m.Position

/// What is left of the items, in their order, and the markers that covered any.
let private sifted items = List.choose fst items, items |> List.collect snd |> Set.ofList

let private sift (items: 'T list) (ignores: Map<string, IgnoreMarker list>) (place: 'T -> string * int) (rule: 'T -> string) =
    items
    |> List.map (fun item ->
        let path, line = place item
        let markers = Map.tryFind path ignores |> Option.defaultValue [] |> List.filter (fun m -> covers m line (rule item))
        (if markers.IsEmpty then Some item else None), List.map (markerId path) markers)
    |> sifted

let private siftQueue (entries: QueueEntry list) (ignores: Map<string, IgnoreMarker list>) =
    entries
    |> List.map (fun e ->
        let rules = e.Violations |> List.map _.Rule |> Set.ofList
        let hits =
            Map.tryFind e.Path ignores |> Option.defaultValue []
            |> List.filter (fun m -> rules |> Set.exists (fun rule -> covers m e.Line rule.Key))
        let covered = rules |> Set.filter (fun rule -> hits |> List.exists (fun m -> covers m e.Line rule.Key))
        (if covered.IsEmpty then Some e else Queue.withoutRules e covered), List.map (markerId e.Path) hits)
    |> sifted

/// The findings less what the files' markers cover, with a redundant-ignore
/// lint for each marker that left nothing out.
let reviewed (queue: QueueEntry list) (cleanup: CleanupCandidates) (files: FileMetrics list) linters =
    let ignores = files |> List.map (fun f -> f.Path, f.Ignores) |> Map.ofList
    let lints = files |> List.collect (fun f -> Lint.withLevels linters f.Lints)
    let lints, usedLints = sift lints ignores (fun l -> l.Path, l.Line) _.Rule.Key
    let queue, usedQueue = siftQueue queue ignores
    let priv, usedPrivate = sift cleanup.UnusedPrivate ignores (fun c -> c.Path, c.Line) (fun _ -> "unused-private")
    let pub, usedPublic = sift cleanup.UnusedPublic ignores (fun c -> c.Path, c.Line) (fun _ -> "unreferenced-public")
    let used = Set.unionMany [ usedLints; usedQueue; usedPrivate; usedPublic ]
    let redundant =
        [ for KeyValue (path, markers) in ignores do
              for m in markers do
                  if not (used.Contains (markerId path m)) then yield Lint.finding path m.Position LintRule.RedundantIgnore ]
        |> Lint.withLevels linters
    queue, { UnusedPrivate = priv; UnusedPublic = pub }, (lints @ redundant |> List.sortBy (fun l -> l.Path, l.Line, l.Column))

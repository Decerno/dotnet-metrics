/// The refactoring queue: the definitions and files over a threshold, worst
/// first, each with the rules it broke and what to do about it.
module DotnetMetrics.Queue

let private actions =
    Map [ "hotspot", "It is complex and keeps changing, so refactor it first, with tests in place."
          "cognitive", "Flatten the control flow: extract inner branches or use guard clauses so it reads top to bottom."
          "cyclomatic", "Split the branches into named methods, a lookup table or pattern matching."
          "nesting", "Extract the innermost blocks into named methods, or return early."
          "lines", "Break it into smaller methods with one job each."
          "params", "Group related parameters into a record or parameter object."
          "maintainability", "Shrink it: extract helpers and reduce the vocabulary it juggles."
          "file-lines", "Split the file along its responsibilities."
          "efferent", "Too many dependencies: split it, or put a narrower interface in front of them." ]

let private actionOrder =
    [ "hotspot"; "cognitive"; "cyclomatic"; "nesting"; "lines"; "params"; "maintainability"; "file-lines"; "efferent" ]

let private bandWeight =
    function
    | Warning -> 1
    | Critical -> 3
    | Fine -> 0

let private violation rule value band limits =
    if Rules.flagged band then
        let key = if band = Critical then "critical" else "warning"
        Some { Rule = rule; Value = value; Limit = Map.find key limits; Band = band }
    else None

let private limitViolation (t: Limits) rule value =
    let limits = Map.find rule t
    value |> Option.bind (fun v -> violation rule v (Rules.band limits["warning"] limits["critical"] v) limits)

let private miViolation (t: Limits) mi =
    let limits = Map.find "maintainability" t
    mi |> Option.bind (fun v -> violation "maintainability" v (Rules.lowBand limits["warning"] limits["critical"] v) limits)

let private hotspotViolation (t: Limits) risk =
    let limits = Map.find "hotspot" t
    risk |> Option.bind (fun v -> violation "hotspot" v (Rules.fromBand limits["warning"] limits["critical"] v) limits)

let functionMetrics (f: FunctionMetrics) =
    [ "cyclomatic", Some (float f.Cyclomatic)
      "cognitive", Some (float f.Cognitive)
      "nesting", Some (float f.Nesting)
      "params", Some (float f.Params)
      "lines", Some (float f.Locs.Sloc)
      "maintainability", f.Maintainability |> Option.map _.WithoutComments
      "fan-in", f.FanIn |> Option.map float
      "fan-out", f.FanOut |> Option.map float
      "reach", f.Reach |> Option.map float ]
    |> List.choose (fun (k, v) -> v |> Option.map (fun v -> k, v))

let private functionRules = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params" ]

let private functionViolations t (metrics: (string * float) list) =
    let m = Map.ofList metrics
    (functionRules |> List.map (fun r -> limitViolation t r (Map.tryFind r m)))
    @ [ miViolation t (Map.tryFind "maintainability" m) ]
    |> List.choose id

let private fileViolations t (file: FileMetrics) risk =
    [ hotspotViolation t risk
      limitViolation t "file-lines" (Some (float file.Loc.Sloc))
      limitViolation t "efferent" (Some (float file.EfferentCoupling)) ]
    |> List.choose id

let private weight violations = violations |> List.sumBy (fun v -> bandWeight v.Band)

let private judged (entry: QueueEntry) violations =
    let broken = violations |> List.map _.Rule |> Set.ofList
    { entry with
        Violations = violations
        Severity = if violations |> List.exists (fun v -> v.Band = Critical) then Critical else Warning
        Actions = actionOrder |> List.filter broken.Contains |> List.map (fun r -> actions[r]) |> List.truncate 2 }

let private entry baseEntry violations risk =
    { judged baseEntry violations with Score = float (weight violations) * (1.0 + Option.defaultValue 0.0 risk) }

/// An entry without its violations of rules, its score scaled to the weight of
/// those left; None when none are.
let withoutRules (e: QueueEntry) (rules: Set<string>) =
    match e.Violations |> List.filter (fun v -> not (rules.Contains v.Rule)) with
    | [] -> None
    | left -> Some { judged e left with Score = e.Score * float (weight left) / float (weight e.Violations) }

let private blank kind name path line endLine changes =
    { Kind = kind
      Name = name
      Path = path
      Line = line
      EndLine = endLine
      Metrics = []
      Changes = changes
      Violations = []
      Severity = Warning
      Actions = []
      Score = 0.0 }

let private functionEntries t (file: FileMetrics) risk =
    [ for f in file.Functions do
          if f.Kind <> "test" then
              let metrics = functionMetrics f
              match functionViolations t metrics with
              | [] -> ()
              | violations ->
                  let e = entry { blank f.Kind f.Name file.Path f.Line f.EndLine file.Changes with Metrics = metrics } violations risk
                  // what depends on it breaks with it, so the more that does, the sooner
                  yield { e with Score = e.Score * Calls.reachFactor (Option.defaultValue 0 f.Reach) } ]

let private fileEntry t (file: FileMetrics) risk =
    match fileViolations t file risk with
    | violations when not violations.IsEmpty && not file.Test ->
        [ entry (blank "file" file.Path file.Path 1 file.Loc.Loc file.Changes) violations risk ]
    | _ -> []

let hotspots (t: Limits) (files: FileMetrics list) riskOf : HotspotEntry list =
    files
    |> List.choose (fun f ->
        match riskOf f with
        | Some r when r >= Thresholds.get t "hotspot" "warning" ->
            Some { Path = f.Path; Changes = defaultArg f.Changes 0; Complexity = f.Cyclomatic; Risk = r }
        | _ -> None)
    |> List.sortBy (fun h -> -h.Risk, h.Path)

let metric name (e: QueueEntry) = e.Metrics |> List.tryFind (fst >> (=) name) |> Option.map snd

let build (t: Limits) (files: FileMetrics list) riskOf =
    files
    |> List.collect (fun f ->
        let r = riskOf f
        functionEntries t f r @ fileEntry t f r)
    |> List.sortBy (fun e -> -e.Score, -(metric "cognitive" e |> Option.defaultValue 0.0), e.Path, e.Line)

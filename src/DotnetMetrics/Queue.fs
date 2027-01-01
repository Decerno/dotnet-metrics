/// The refactoring queue: the definitions and files over a threshold, worst
/// first, each with the rules it broke and what to do about it.
module DotnetMetrics.Queue

let private action =
    function
    | QueueRule.Hotspot -> "It is complex and keeps changing, so refactor it first, with tests in place."
    | QueueRule.Function FunctionRule.Cognitive -> "Flatten the control flow: extract inner branches or use guard clauses so it reads top to bottom."
    | QueueRule.Function FunctionRule.Cyclomatic -> "Split the branches into named methods, a lookup table or pattern matching."
    | QueueRule.Function FunctionRule.Nesting -> "Extract the innermost blocks into named methods, or return early."
    | QueueRule.Function FunctionRule.Lines -> "Break it into smaller methods with one job each."
    | QueueRule.Function FunctionRule.Params -> "Group related parameters into a record or parameter object."
    | QueueRule.Function FunctionRule.Maintainability -> "Shrink it: extract helpers and reduce the vocabulary it juggles."
    | QueueRule.FileLines -> "Split the file along its responsibilities."
    | QueueRule.Efferent -> "Too many dependencies: split it, or put a narrower interface in front of them."

let private actionOrder =
    [ QueueRule.Hotspot
      QueueRule.Function FunctionRule.Cognitive
      QueueRule.Function FunctionRule.Cyclomatic
      QueueRule.Function FunctionRule.Nesting
      QueueRule.Function FunctionRule.Lines
      QueueRule.Function FunctionRule.Params
      QueueRule.Function FunctionRule.Maintainability
      QueueRule.FileLines
      QueueRule.Efferent ]

let private bandWeight =
    function
    | Warning -> 1
    | Critical -> 3
    | Fine -> 0

let private violation rule value band (limits: RuleLimits) =
    if Rules.flagged band then
        let limit = if band = Critical then limits.Critical else limits.Warning
        Some { Rule = rule; Value = value; Limit = limit; Band = band }
    else None

/// A value's violation of a rule, banded by band between its warning and critical limits.
let private bandedViolation band (t: Limits) (rule: QueueRule) value =
    let limits = t.Rules[rule]
    value |> Option.bind (fun v -> violation rule v (band limits.Warning limits.Critical v) limits)

let private check t rule value =
    let band =
        match rule with
        | QueueRule.Hotspot -> Rules.fromBand
        | QueueRule.Function FunctionRule.Maintainability -> Rules.lowBand
        | QueueRule.Function (FunctionRule.Cyclomatic | FunctionRule.Cognitive | FunctionRule.Nesting | FunctionRule.Lines | FunctionRule.Params)
        | QueueRule.FileLines
        | QueueRule.Efferent -> Rules.band
    bandedViolation band t rule value

let functionMetrics (f: FunctionMetrics) =
    [ QueueMetric.Checked FunctionRule.Cyclomatic, Some (float f.Cyclomatic)
      QueueMetric.Checked FunctionRule.Cognitive, Some (float f.Cognitive)
      QueueMetric.Checked FunctionRule.Nesting, Some (float f.Nesting)
      QueueMetric.Checked FunctionRule.Params, Some (float f.Params)
      QueueMetric.Checked FunctionRule.Lines, Some (float f.Locs.Sloc)
      QueueMetric.Checked FunctionRule.Maintainability, f.Maintainability |> Option.map _.WithoutComments
      QueueMetric.FanIn, f.CallCounts |> Option.map (_.FanIn >> float)
      QueueMetric.FanOut, f.CallCounts |> Option.map (_.FanOut >> float)
      QueueMetric.Reach, f.CallCounts |> Option.map (_.Reach >> float) ]
    |> List.choose (fun (k, v) -> v |> Option.map (fun v -> k, v))

let private functionViolations t metrics =
    let values = Map.ofList metrics
    FunctionRule.All
    |> List.choose (fun rule -> check t (QueueRule.Function rule) (Map.tryFind (QueueMetric.Checked rule) values))

let private fileViolations t (file: FileMetrics) risk =
    [ check t QueueRule.Hotspot risk
      check t QueueRule.FileLines (Some (float file.Loc.Sloc))
      check t QueueRule.Efferent (Some (float file.Context.Coupling.Efferent)) ]
    |> List.choose id

let private weight violations = violations |> List.sumBy (fun v -> bandWeight v.Band)

let private judged (entry: QueueEntry) violations =
    let broken = violations |> List.map _.Rule |> Set.ofList
    { entry with
        Violations = violations
        Severity = if violations |> List.exists (fun v -> v.Band = Critical) then Critical else Warning
        Actions = actionOrder |> List.filter broken.Contains |> List.map action |> List.truncate 2 }

let private entry baseEntry violations risk =
    { judged baseEntry violations with Score = float (weight violations) * (1.0 + Option.defaultValue 0.0 risk) }

/// An entry without its violations of rules, its score scaled to the weight of
/// those left; None when none are.
let withoutRules (e: QueueEntry) (rules: Set<QueueRule>) =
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
          if f.Kind <> DefinitionKind.Test then
              let metrics = functionMetrics f
              match functionViolations t metrics with
              | [] -> ()
              | violations ->
                  let e = entry { blank (QueueKind.Definition f.Kind) f.Name file.Path f.Line f.EndLine file.Context.Changes with Metrics = metrics } violations risk
                  // what depends on it breaks with it, so the more that does, the sooner
                  yield { e with Score = e.Score * Calls.reachFactor (f.CallCounts |> Option.map _.Reach |> Option.defaultValue 0) } ]

let private fileEntry t (file: FileMetrics) risk =
    match fileViolations t file risk with
    | violations when not violations.IsEmpty && not file.Context.Test ->
        [ entry (blank QueueKind.File file.Path file.Path 1 file.Loc.Loc file.Context.Changes) violations risk ]
    | _ -> []

let hotspots (t: Limits) (files: FileMetrics list) riskOf : HotspotEntry list =
    files
    |> List.choose (fun f ->
        match riskOf f with
        | Some r when r >= t.Rules[QueueRule.Hotspot].Warning ->
            Some { Path = f.Path; Changes = defaultArg f.Context.Changes 0; Complexity = f.Cyclomatic; Risk = r }
        | _ -> None)
    |> List.sortBy (fun h -> -h.Risk, h.Path)

let metric name (e: QueueEntry) = e.Metrics |> List.tryFind (fst >> (=) name) |> Option.map snd

let build (t: Limits) (files: FileMetrics list) riskOf =
    files
    |> List.collect (fun f ->
        let r = riskOf f
        functionEntries t f r @ fileEntry t f r)
    |> List.sortBy (fun e -> -e.Score, -(metric (QueueMetric.Checked FunctionRule.Cognitive) e |> Option.defaultValue 0.0), e.Path, e.Line)

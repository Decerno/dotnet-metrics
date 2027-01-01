/// The band a metric value falls in, given its warning and critical limits.
module DotnetMetrics.Rules

/// The comparison is shared by evaluation and the threshold table.
type Boundary =
    | Above
    | AtLeast
    | Below
    | AtMost

    member b.Symbol =
        match b with
        | Above -> ">"
        | AtLeast -> ">="
        | Below -> "<"
        | AtMost -> "<="

    member b.Met (value: 'a) (limit: 'a) =
        match b with
        | Above -> value > limit
        | AtLeast -> value >= limit
        | Below -> value < limit
        | AtMost -> value <= limit

type Scale =
    | Count
    | Maintainability
    | Risk

    member scale.Boundaries =
        match scale with
        | Count -> Above, Above
        | Maintainability -> AtMost, Below
        | Risk -> AtLeast, AtLeast

    member scale.Band warning critical value =
        let warn, fail = scale.Boundaries
        if fail.Met value critical then Critical
        elif warn.Met value warning then Warning
        else Fine

let band warning critical value = Count.Band warning critical value
let lowBand warning critical value = Maintainability.Band warning critical value
let fromBand warning critical value = Risk.Band warning critical value

/// Queue rules in report order, with their scale and initial limits.
let all = List.map QueueRule.Function FunctionRule.All @ [ QueueRule.FileLines; QueueRule.Efferent; QueueRule.Hotspot ]

let private definition rule =
    let count warning critical = Count, { Warning = warning; Critical = critical }
    match rule with
    | QueueRule.Function FunctionRule.Cyclomatic -> count 10.0 20.0
    | QueueRule.Function FunctionRule.Cognitive -> count 15.0 25.0
    | QueueRule.Function FunctionRule.Nesting -> count 3.0 5.0
    | QueueRule.Function FunctionRule.Lines -> count 20.0 50.0
    | QueueRule.Function FunctionRule.Params -> count 4.0 7.0
    | QueueRule.Function FunctionRule.Maintainability -> Maintainability, { Warning = 38.0; Critical = 10.0 }
    | QueueRule.FileLines -> count 500.0 1000.0
    | QueueRule.Efferent -> count 19.0 39.0
    | QueueRule.Hotspot -> Risk, { Warning = 0.5; Critical = 0.8 }

let private definitions = all |> List.map (fun rule -> rule, definition rule) |> Map.ofList
let scaleOf rule = fst definitions[rule]
let defaults = definitions |> Map.map (fun _ -> snd)

let flagged b = b <> Fine

let bandName =
    function
    | Fine -> "ok"
    | Warning -> "warning"
    | Critical -> "critical"

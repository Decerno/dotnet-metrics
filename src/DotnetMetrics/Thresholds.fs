/// The limits the report judges code by, and a project's own from its config.
/// A project names only what it changes; the rest keep their defaults.
module DotnetMetrics.Thresholds

open FSharpPlus

let defaults: ThresholdOverrides =
    Map [ "cyclomatic", Map [ "warning", 10.0; "critical", 20.0 ]
          "cognitive", Map [ "warning", 15.0; "critical", 25.0 ]
          "nesting", Map [ "warning", 3.0; "critical", 5.0 ]
          "lines", Map [ "warning", 20.0; "critical", 50.0 ]
          "params", Map [ "warning", 4.0; "critical", 7.0 ]
          "maintainability", Map [ "warning", 38.0; "critical", 10.0 ]
          "file-lines", Map [ "warning", 500.0; "critical", 1000.0 ]
          "efferent", Map [ "warning", 19.0; "critical", 39.0 ]
          "hotspot",
          Map [ "warning", 0.5; "critical", 0.8; "min-changes", 3.0; "changes-floor", 20.0; "complexity-floor", 100.0 ]
          "unusual", Map [ "z", Entropy.zLimit ]
          "duplicates",
          Map [ "max-distance", Compression.maxDistance
                "min-token-overlap", 0.0
                "min-ordered-overlap", 0.0
                "min-tokens", float Compression.minTokens
                "min-tokens-fsharp", float Compression.minTokensFSharp ]
          "abstractions",
          Map [ "min-size", float Abstractions.minSize
                "max-arity", float Abstractions.maxArity
                "min-uses", float Abstractions.minUses
                "max-results", float Abstractions.maxResults ]
          "clones",
          Map [ "window-tokens", float Clones.window
                "min-density", Clones.minDensity
                "min-shared-windows", float Clones.minSharedWindows
                "min-shared-windows-vb", float Clones.minSharedWindowsVB
                "min-shared-windows-fsharp", float Clones.minSharedWindowsFSharp
                "min-entropy", Clones.minEntropy ]
          "repeated-bodies", Map [ "min-tokens", float RepeatedBodies.minTokens ]
          "parameterized-bodies", Map [ "min-tokens", float RepeatedBodies.parameterizedMinTokens ]
          "similar-tests", Map [ "min-similarity", TestSimilarity.minSimilarity; "max-neighbours", float TestSimilarity.maxNeighbours ] ]

/// The rules over counts, where higher is worse and limits are whole numbers.
let countRules = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params"; "file-lines"; "efferent" ]

let private lookup (t: ThresholdOverrides) rule key = t |> Map.find rule |> Map.find key

let private whole x = x >= 0.0 && x = floor x
let private share x = 0.0 <= x && x <= 1.0
let private positive x = x > 0.0
let private positiveShare x = 0.0 < x && x <= 1.0
let private positiveWhole x = whole x && x > 0.0
let private anyNumber (_: float) = true

let private checks: Map<string, Map<string, (float -> bool) * string>> =
    let counts = Map [ "warning", (whole, "a whole number"); "critical", (whole, "a whole number") ]
    [ for r in countRules -> r, counts ]
    @ [ "maintainability", Map [ "warning", (anyNumber, "a number"); "critical", (anyNumber, "a number") ]
        "hotspot",
        Map [ "warning", (share, "between 0 and 1")
              "critical", (share, "between 0 and 1")
              "min-changes", (whole, "a whole number")
              "changes-floor", (whole, "a whole number")
              "complexity-floor", (whole, "a whole number") ]
        "unusual", Map [ "z", (positive, "a positive number") ]
        "duplicates",
        Map [ "max-distance", (share, "between 0 and 1")
              "min-token-overlap", (share, "between 0 and 1")
              "min-ordered-overlap", (share, "between 0 and 1")
              "min-tokens", (whole, "a whole number")
              "min-tokens-fsharp", (whole, "a whole number") ]
        "abstractions",
        Map [ "min-size", (whole, "a whole number")
              "max-arity", (whole, "a whole number")
              "min-uses", ((fun x -> whole x && x >= 2.0), "a whole number of at least 2")
              "max-results", (positiveWhole, "a whole number above 0") ]
        "clones",
        Map [ "window-tokens", ((fun x -> whole x && x >= 2.0), "a whole number of at least 2")
              "min-density", (share, "between 0 and 1"); "min-shared-windows", (positiveWhole, "a whole number above 0")
              "min-shared-windows-vb", (positiveWhole, "a whole number above 0")
              "min-shared-windows-fsharp", (positiveWhole, "a whole number above 0")
              "min-entropy", ((fun x -> x >= 0.0), "a number of at least 0") ]
        "repeated-bodies", Map [ "min-tokens", (whole, "a whole number") ]
        "parameterized-bodies", Map [ "min-tokens", (positiveWhole, "a whole number above 0") ]
        "similar-tests", Map [ "min-similarity", (positiveShare, "above 0 and at most 1"); "max-neighbours", (whole, "a whole number") ] ]
    |> Map.ofList

/// A project that sets a rule's key but not a language's own keeps the
/// language's value in the defaults' proportion to it, at least lowest.
let private following lowest rule key languageKey (own: ThresholdOverrides) : ThresholdOverrides =
    match Map.tryFind rule own with
    | Some d when d.ContainsKey key && not (d.ContainsKey languageKey) ->
        let scaled = max lowest (round (d[key] * lookup defaults rule languageKey / lookup defaults rule key))
        Map.add rule (Map.add languageKey scaled d) own
    | _ -> own

/// The defaults with a project's own limits over them; rules the defaults don't name are left out.
let private mergedLimits (own: ThresholdOverrides) : ThresholdOverrides =
    let own =
        own
        |> following 0.0 "duplicates" "min-tokens" "min-tokens-fsharp"
        |> following 1.0 "clones" "min-shared-windows" "min-shared-windows-vb"
        |> following 1.0 "clones" "min-shared-windows" "min-shared-windows-fsharp"
    Map.unionWith (fun given own -> Map.union own given) defaults (own |> Map.filter (fun rule _ -> defaults.ContainsKey rule))

let private keyProblems rule (limits: Map<string, float>) =
    match Map.tryFind rule checks with
    | None -> [ $"unknown threshold {rule}" ]
    | Some allowed ->
        [ for KeyValue (key, x) in limits do
              match Map.tryFind key allowed with
              | None -> yield $"unknown threshold {rule}.{key}"
              | Some (ok, what) when not (ok x) -> yield $"{rule}.{key} should be {what}"
              | Some _ -> () ]

let private orderProblems merged =
    [ if lookup merged "duplicates" "min-ordered-overlap" > 0.0 && lookup merged "duplicates" "min-token-overlap" = 0.0 then
          yield "duplicates.min-ordered-overlap requires a positive duplicates.min-token-overlap"
      for k in countRules @ [ "hotspot" ] do
          if lookup merged k "warning" > lookup merged k "critical" then
              yield $"{k}.warning should be at most its critical"
      if lookup merged "maintainability" "warning" < lookup merged "maintainability" "critical" then
          yield "maintainability.warning should be at least its critical, since lower is worse" ]

/// Everything wrong with a project's thresholds.
let problems (own: ThresholdOverrides) =
    match own |> Seq.collect (fun (KeyValue (k, v)) -> keyProblems k v) |> List.ofSeq with
    | [] -> orderProblems (mergedLimits own)
    | ps -> ps

let withDefaults own : Limits =
    let values = mergedLimits own
    let rules =
        List.map QueueRule.Function FunctionRule.All @ [ QueueRule.Hotspot; QueueRule.FileLines; QueueRule.Efferent ]
        |> List.map (fun rule ->
            let limits = values[rule.Key]
            rule, { Warning = limits["warning"]; Critical = limits["critical"] })
        |> Map.ofList
    { Rules = rules
      MinChanges = lookup values "hotspot" "min-changes"
      ChangesFloor = lookup values "hotspot" "changes-floor"
      ComplexityFloor = lookup values "hotspot" "complexity-floor"
      UnusualZ = lookup values "unusual" "z"
      MaxDistance = lookup values "duplicates" "max-distance"
      MinTokenOverlap = lookup values "duplicates" "min-token-overlap"
      MinOrderedOverlap = lookup values "duplicates" "min-ordered-overlap"
      DuplicateTokens = lookup values "duplicates" "min-tokens"
      FSharpDuplicateTokens = lookup values "duplicates" "min-tokens-fsharp"
      WindowTokens = lookup values "clones" "window-tokens"
      MinDensity = lookup values "clones" "min-density"
      MinSharedWindows = lookup values "clones" "min-shared-windows"
      MinSharedWindowsVB = lookup values "clones" "min-shared-windows-vb"
      MinSharedWindowsFSharp = lookup values "clones" "min-shared-windows-fsharp"
      MinEntropy = lookup values "clones" "min-entropy"
      MinSize = lookup values "abstractions" "min-size"
      MaxArity = lookup values "abstractions" "max-arity"
      MinUses = lookup values "abstractions" "min-uses"
      MaxResults = lookup values "abstractions" "max-results"
      RepeatedTokens = lookup values "repeated-bodies" "min-tokens"
      ParameterizedTokens = lookup values "parameterized-bodies" "min-tokens"
      MinSimilarity = lookup values "similar-tests" "min-similarity"
      MaxNeighbours = lookup values "similar-tests" "max-neighbours" }

/// Reconstruct the public threshold keys for JSON and baseline comparisons.
let entries (limits: Limits) : ThresholdOverrides =
    let rules =
        limits.Rules
        |> Map.toList
        |> List.map (fun (rule, bands) -> rule.Key, Map [ "warning", bands.Warning; "critical", bands.Critical ])
        |> Map.ofList
    let settings =
        Map [
            "hotspot", Map [ "min-changes", limits.MinChanges
                             "changes-floor", limits.ChangesFloor
                             "complexity-floor", limits.ComplexityFloor ]
            "unusual", Map [ "z", limits.UnusualZ ]
            "duplicates", Map [ "max-distance", limits.MaxDistance
                                "min-token-overlap", limits.MinTokenOverlap
                                "min-ordered-overlap", limits.MinOrderedOverlap
                                "min-tokens", limits.DuplicateTokens
                                "min-tokens-fsharp", limits.FSharpDuplicateTokens ]
            "clones", Map [ "window-tokens", limits.WindowTokens
                            "min-density", limits.MinDensity
                            "min-shared-windows", limits.MinSharedWindows
                            "min-shared-windows-vb", limits.MinSharedWindowsVB
                            "min-shared-windows-fsharp", limits.MinSharedWindowsFSharp
                            "min-entropy", limits.MinEntropy ]
            "abstractions", Map [ "min-size", limits.MinSize
                                  "max-arity", limits.MaxArity
                                  "min-uses", limits.MinUses
                                  "max-results", limits.MaxResults ]
            "repeated-bodies", Map [ "min-tokens", limits.RepeatedTokens ]
            "parameterized-bodies", Map [ "min-tokens", limits.ParameterizedTokens ]
            "similar-tests", Map [ "min-similarity", limits.MinSimilarity
                                   "max-neighbours", limits.MaxNeighbours ]
        ]
    Map.unionWith Map.union rules settings

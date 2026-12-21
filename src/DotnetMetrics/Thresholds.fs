/// The limits the report judges code by, and a project's own from its config.
/// A project names only what it changes; the rest keep their defaults.
module DotnetMetrics.Thresholds

open FSharpPlus

let defaults: Limits =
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
          "shared-runs",
          Map [ "max-gap", float Abstractions.maxGap
                "min-matched", float Abstractions.minMatched
                "min-match-density", Abstractions.minMatchDensity ]
          "clones",
          Map [ "window-tokens", float Clones.window
                "min-density", Clones.minDensity
                "min-shared-windows", float Clones.minSharedWindows
                "min-shared-windows-vb", float Clones.minSharedWindowsVB
                "min-shared-windows-fsharp", float Clones.minSharedWindowsFSharp
                "min-entropy", Clones.minEntropy ]
          "repeated-bodies", Map [ "min-tokens", float RepeatedBodies.minTokens ]
          "parameterized-bodies", Map [ "min-tokens", float RepeatedBodies.parameterizedMinTokens ]
          "property-runs", Map [ "min-members", float PropertyRuns.minMembers; "max-gap", float PropertyRuns.maxGap ]
          "similar-tests", Map [ "min-similarity", TestSimilarity.minSimilarity; "max-neighbours", float TestSimilarity.maxNeighbours ] ]

/// The rules over counts, where higher is worse and limits are whole numbers.
let countRules = [ "cyclomatic"; "cognitive"; "nesting"; "lines"; "params"; "file-lines"; "efferent" ]

let get (t: Limits) rule key = t |> Map.find rule |> Map.find key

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
        "shared-runs",
        Map [ "max-gap", (whole, "a whole number")
              "min-matched", ((fun x -> whole x && x >= 2.0), "a whole number of at least 2")
              "min-match-density", (positiveShare, "above 0 and at most 1") ]
        "clones",
        Map [ "window-tokens", ((fun x -> whole x && x >= 2.0), "a whole number of at least 2")
              "min-density", (share, "between 0 and 1"); "min-shared-windows", (positiveWhole, "a whole number above 0")
              "min-shared-windows-vb", (positiveWhole, "a whole number above 0")
              "min-shared-windows-fsharp", (positiveWhole, "a whole number above 0")
              "min-entropy", ((fun x -> x >= 0.0), "a number of at least 0") ]
        "repeated-bodies", Map [ "min-tokens", (whole, "a whole number") ]
        "parameterized-bodies", Map [ "min-tokens", (positiveWhole, "a whole number above 0") ]
        "property-runs",
        Map [ "min-members", ((fun x -> whole x && x >= 2.0), "a whole number of at least 2")
              "max-gap", (whole, "a whole number") ]
        "similar-tests", Map [ "min-similarity", (positiveShare, "above 0 and at most 1"); "max-neighbours", (whole, "a whole number") ] ]
    |> Map.ofList

/// A project that sets a rule's key but not a language's own keeps the
/// language's value in the defaults' proportion to it, at least lowest.
let private following lowest rule key languageKey (own: Limits) : Limits =
    match Map.tryFind rule own with
    | Some d when d.ContainsKey key && not (d.ContainsKey languageKey) ->
        let scaled = max lowest (round (d[key] * get defaults rule languageKey / get defaults rule key))
        Map.add rule (Map.add languageKey scaled d) own
    | _ -> own

/// The defaults with a project's own limits over them; rules the defaults don't name are left out.
let withDefaults (own: Limits) : Limits =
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
    [ if get merged "duplicates" "min-ordered-overlap" > 0.0 && get merged "duplicates" "min-token-overlap" = 0.0 then
          yield "duplicates.min-ordered-overlap requires a positive duplicates.min-token-overlap"
      for k in countRules @ [ "hotspot" ] do
          if get merged k "warning" > get merged k "critical" then
              yield $"{k}.warning should be at most its critical"
      if get merged "maintainability" "warning" < get merged "maintainability" "critical" then
          yield "maintainability.warning should be at least its critical, since lower is worse" ]

/// Everything wrong with a project's thresholds.
let problems (own: Limits) =
    match own |> Seq.collect (fun (KeyValue (k, v)) -> keyProblems k v) |> List.ofSeq with
    | [] -> orderProblems (withDefaults own)
    | ps -> ps

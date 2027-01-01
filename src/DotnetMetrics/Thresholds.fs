/// The limits the report judges code by, and a project's own from its config.
/// A project names only what it changes; the rest keep their defaults.
module DotnetMetrics.Thresholds

let private initial: Limits =
    { Rules = Rules.defaults
      MinChanges = 3.0
      ChangesFloor = 20.0
      ComplexityFloor = 100.0
      UnusualZ = Entropy.zLimit
      MaxDistance = Compression.maxDistance
      MinTokenOverlap = 0.0
      MinOrderedOverlap = 0.0
      DuplicateTokens = float Compression.minTokens
      FSharpDuplicateTokens = float Compression.minTokensFSharp
      WindowTokens = float Clones.window
      MinDensity = Clones.minDensity
      MinSharedWindows = float Clones.minSharedWindows
      MinSharedWindowsVB = float Clones.minSharedWindowsVB
      MinSharedWindowsFSharp = float Clones.minSharedWindowsFSharp
      MinEntropy = Clones.minEntropy
      MinSize = float Abstractions.minSize
      MaxArity = float Abstractions.maxArity
      MinUses = float Abstractions.minUses
      MaxResults = float Abstractions.maxResults
      RepeatedTokens = float RepeatedBodies.minTokens
      ParameterizedTokens = float RepeatedBodies.parameterizedMinTokens
      MinSimilarity = TestSimilarity.minSimilarity
      MaxNeighbours = float TestSimilarity.maxNeighbours }

let private isWhole x = x >= 0.0 && x = floor x
let private whole = isWhole, "a whole number"
let private share = (fun x -> 0.0 <= x && x <= 1.0), "between 0 and 1"
let private positive = (fun x -> x > 0.0), "a positive number"
let private positiveShare = (fun x -> 0.0 < x && x <= 1.0), "above 0 and at most 1"
let private positiveWhole = (fun x -> isWhole x && x > 0.0), "a whole number above 0"
let private atLeastTwo = (fun x -> isWhole x && x >= 2.0), "a whole number of at least 2"
let private nonNegative = (fun x -> x >= 0.0), "a number of at least 0"

/// Each external key describes how to validate, read and override one typed limit.
type private Setting =
    { Check: (float -> bool) * string
      Read: Limits -> float
      Set: float -> Limits -> Limits
      Follows: (string * float) option }

let private field check read set : Setting =
    { Check = check; Read = read; Set = set; Follows = None }

let private following key lowest (setting: Setting) = { setting with Follows = Some (key, lowest) }

let private bands (rule: QueueRule) =
    let check =
        match Rules.scaleOf rule with
        | Rules.Count -> whole
        | Rules.Maintainability -> (fun _ -> true), "a number"
        | Rules.Risk -> share
    let change update value (limits: Limits) =
        { limits with Rules = limits.Rules.Add (rule, update limits.Rules[rule] value) }
    [ rule.Key, "warning", field check (fun t -> t.Rules[rule].Warning) (change (fun b x -> { b with Warning = x }))
      rule.Key, "critical", field check (fun t -> t.Rules[rule].Critical) (change (fun b x -> { b with Critical = x })) ]

let private settings =
    [ yield! List.collect bands Rules.all
      yield QueueRule.Hotspot.Key, "min-changes", field whole (fun t -> t.MinChanges) (fun x t -> { t with MinChanges = x })
      yield QueueRule.Hotspot.Key, "changes-floor", field whole (fun t -> t.ChangesFloor) (fun x t -> { t with ChangesFloor = x })
      yield QueueRule.Hotspot.Key, "complexity-floor", field whole (fun t -> t.ComplexityFloor) (fun x t -> { t with ComplexityFloor = x })
      yield "unusual", "z", field positive (fun t -> t.UnusualZ) (fun x t -> { t with UnusualZ = x })
      yield "duplicates", "max-distance", field share (fun t -> t.MaxDistance) (fun x t -> { t with MaxDistance = x })
      yield "duplicates", "min-token-overlap", field share (fun t -> t.MinTokenOverlap) (fun x t -> { t with MinTokenOverlap = x })
      yield "duplicates", "min-ordered-overlap", field share (fun t -> t.MinOrderedOverlap) (fun x t -> { t with MinOrderedOverlap = x })
      yield "duplicates", "min-tokens", field whole (fun t -> t.DuplicateTokens) (fun x t -> { t with DuplicateTokens = x })
      yield "duplicates", "min-tokens-fsharp", (field whole (fun t -> t.FSharpDuplicateTokens) (fun x t -> { t with FSharpDuplicateTokens = x }) |> following "min-tokens" 0.0)
      yield "clones", "window-tokens", field atLeastTwo (fun t -> t.WindowTokens) (fun x t -> { t with WindowTokens = x })
      yield "clones", "min-density", field share (fun t -> t.MinDensity) (fun x t -> { t with MinDensity = x })
      yield "clones", "min-shared-windows", field positiveWhole (fun t -> t.MinSharedWindows) (fun x t -> { t with MinSharedWindows = x })
      yield "clones", "min-shared-windows-vb", (field positiveWhole (fun t -> t.MinSharedWindowsVB) (fun x t -> { t with MinSharedWindowsVB = x }) |> following "min-shared-windows" 1.0)
      yield "clones", "min-shared-windows-fsharp", (field positiveWhole (fun t -> t.MinSharedWindowsFSharp) (fun x t -> { t with MinSharedWindowsFSharp = x }) |> following "min-shared-windows" 1.0)
      yield "clones", "min-entropy", field nonNegative (fun t -> t.MinEntropy) (fun x t -> { t with MinEntropy = x })
      yield "abstractions", "min-size", field whole (fun t -> t.MinSize) (fun x t -> { t with MinSize = x })
      yield "abstractions", "max-arity", field whole (fun t -> t.MaxArity) (fun x t -> { t with MaxArity = x })
      yield "abstractions", "min-uses", field atLeastTwo (fun t -> t.MinUses) (fun x t -> { t with MinUses = x })
      yield "abstractions", "max-results", field positiveWhole (fun t -> t.MaxResults) (fun x t -> { t with MaxResults = x })
      yield "repeated-bodies", "min-tokens", field whole (fun t -> t.RepeatedTokens) (fun x t -> { t with RepeatedTokens = x })
      yield "parameterized-bodies", "min-tokens", field positiveWhole (fun t -> t.ParameterizedTokens) (fun x t -> { t with ParameterizedTokens = x })
      yield "similar-tests", "min-similarity", field positiveShare (fun t -> t.MinSimilarity) (fun x t -> { t with MinSimilarity = x })
      yield "similar-tests", "max-neighbours", field whole (fun t -> t.MaxNeighbours) (fun x t -> { t with MaxNeighbours = x }) ]
    |> List.groupBy (fun (group, _, _) -> group)
    |> List.map (fun (group, fields) -> group, fields |> List.map (fun (_, key, setting) -> key, setting) |> Map.ofList)
    |> Map.ofList

let entries limits : ThresholdOverrides =
    settings |> Map.map (fun _ fields -> fields |> Map.map (fun _ setting -> setting.Read limits))

let defaults = entries initial

/// Scale a language override from the project's base key only if the language
/// key is absent. Always use the original defaults for the ratio.
let withDefaults (own: ThresholdOverrides) =
    let apply group (values: Map<string, float>) limits key setting =
        let scaled () =
            setting.Follows
            |> Option.bind (fun (baseKey, lowest) ->
                values.TryFind baseKey
                |> Option.map (fun value -> max lowest (round (value * setting.Read initial / defaults[group][baseKey]))))
        match values.TryFind key |> Option.orElseWith scaled with
        | Some value -> setting.Set value limits
        | None -> limits
    own |> Map.fold (fun limits group values ->
        match settings.TryFind group with
        | Some fields -> Map.fold (apply group values) limits fields
        | None -> limits) initial

let private keyProblems rule (limits: Map<string, float>) =
    match Map.tryFind rule settings with
    | None -> [ $"unknown threshold {rule}" ]
    | Some allowed ->
        [ for KeyValue (key, x) in limits do
              match Map.tryFind key allowed with
              | None -> yield $"unknown threshold {rule}.{key}"
              | Some { Check = ok, what } when not (ok x) -> yield $"{rule}.{key} should be {what}"
              | Some _ -> () ]

let private orderProblems (limits: Limits) =
    // Preserve the order of diagnostics, with lower-is-worse rules last.
    let ordered = Rules.all |> List.sortBy (fun rule -> Rules.scaleOf rule = Rules.Maintainability)
    [ if limits.MinOrderedOverlap > 0.0 && limits.MinTokenOverlap = 0.0 then
          yield "duplicates.min-ordered-overlap requires a positive duplicates.min-token-overlap"
      for rule in ordered do
          let bands = limits.Rules[rule]
          match Rules.scaleOf rule with
          | Rules.Count | Rules.Risk ->
              if bands.Warning > bands.Critical then
                  yield $"{rule.Key}.warning should be at most its critical"
          | Rules.Maintainability ->
              if bands.Warning < bands.Critical then
                  yield $"{rule.Key}.warning should be at least its critical, since lower is worse" ]

/// Everything wrong with a project's thresholds.
let problems (own: ThresholdOverrides) =
    match own |> Seq.collect (fun (KeyValue (k, v)) -> keyProblems k v) |> List.ofSeq with
    | [] -> orderProblems (withDefaults own)
    | ps -> ps

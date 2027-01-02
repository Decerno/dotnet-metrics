/// The lint rules the language adapters check, their default levels, and the
/// levels a project's config sets.
module DotnetMetrics.Lint

open FSharpPlus

type Rule = { Id: LintRule; Level: LintLevel; Message: string }

let rules =
    [ { Id = LintRule.EmptyCatch; Level = LintLevel.Warning; Message = "Empty catch block swallows the exception" }
      { Id = LintRule.RethrowCaught; Level = LintLevel.Warning; Message = "throw ex; resets the stack trace: use throw;" }
      { Id = LintRule.ThrowWithoutInner; Level = LintLevel.Warning; Message = "New exception thrown in a catch without the caught one: pass it as the inner exception" }
      { Id = LintRule.AsyncVoid; Level = LintLevel.Warning; Message = "async void outside an event handler: return Task" }
      { Id = LintRule.GcCollect; Level = LintLevel.Warning; Message = "GC.Collect is almost never needed" }
      { Id = LintRule.BlockingWait; Level = LintLevel.Info; Message = "Blocking on a task: await it instead" }
      { Id = LintRule.InterchangeableParameters; Level = LintLevel.Info; Message = "Consecutive parameters of the same primitive type are easy to swap. Consider named fields or distinct types" }
      { Id = LintRule.OverlappingLiteralSets; Level = LintLevel.Info; Message = "Another function uses an almost identical set of literals. Check whether the difference is intentional" }
      { Id = LintRule.RepeatedDiscriminator; Level = LintLevel.Info; Message = "Another function branches on the same cases. Check whether these decisions should change together" }
      { Id = LintRule.InconsistentBoundary; Level = LintLevel.Warning; Message = "Another function treats equality at this boundary differently. Check whether the limit is inclusive" }
      { Id = LintRule.DuplicatePredicate; Level = LintLevel.Info; Message = "The same condition appears in multiple functions. Consider naming it in a shared predicate" }
      { Id = LintRule.PositionalBoolean; Level = LintLevel.Info; Message = "Positional Boolean literal. Name the argument or use a value that describes the choice" }
      { Id = LintRule.RedundantResolution; Level = LintLevel.Off; Message = "This function also reads the corresponding classification on the same object. Check whether the call can reuse that value" }
      { Id = LintRule.DependentOptionals; Level = LintLevel.Off; Message = "Multiple functions check or initialize these optional members together. Consider grouping them in a single optional value" }
      { Id = LintRule.CorrelatedBooleans; Level = LintLevel.Off; Message = "Multiple functions test these flags together. Check whether one state type could describe the valid combinations" }
      { Id = LintRule.SentinelValue; Level = LintLevel.Off; Message = "Multiple functions use this fallback for missing data. Consider preserving absence explicitly" }
      { Id = LintRule.BoolLiteralComparison; Level = LintLevel.Off; Message = "Comparing to a bool literal: use the value or its negation" }
      { Id = LintRule.CountForAny; Level = LintLevel.Info; Message = "Count() compared to 0 walks the whole sequence: use Any()" }
      { Id = LintRule.StringConcatInLoop; Level = LintLevel.Info; Message = "String grown in a loop copies it every step: use a StringBuilder or String.Join" }
      { Id = LintRule.ListAppendSingle; Level = LintLevel.Info; Message = "xs @ [x] copies the whole list: build it in reverse, or use a ResizeArray" }
      { Id = LintRule.LengthForEmpty; Level = LintLevel.Info; Message = "Comparing a length to 0 walks the collection: use isEmpty" }
      { Id = LintRule.TestWithoutAssertion; Level = LintLevel.Info; Message = "Test without an assertion: it passes whenever it doesn't throw" }
      { Id = LintRule.VacuousAssertion; Level = LintLevel.Warning; Message = "Assertion on a constant checks nothing" }
      { Id = LintRule.EmptyTest; Level = LintLevel.Warning; Message = "Empty test: it checks nothing" }
      { Id = LintRule.SkippedWithoutReason; Level = LintLevel.Info; Message = "Skipped test without a reason: say why, or delete it" }
      { Id = LintRule.SleepInTest; Level = LintLevel.Info; Message = "Sleeping in a test makes it slow and flaky: wait for the condition instead" }
      { Id = LintRule.ComplexCondition; Level = LintLevel.Info; Message = "Condition with 4 or more logical operators: split it or name its parts" }
      { Id = LintRule.CommentedOutCode; Level = LintLevel.Info; Message = "Commented-out code: delete it, version control keeps it" }
      { Id = LintRule.MissingDocstring; Level = LintLevel.Off; Message = "Public member without an XML doc comment" }
      { Id = LintRule.RedundantIgnore; Level = LintLevel.Info; Message = "Redundant ignore" } ]

let private byId = rules |> List.map (fun r -> r.Id, r) |> Map.ofList

let levels = [ LintLevel.Off; LintLevel.Info; LintLevel.Warning; LintLevel.Error ]

let private levelList = levels |> List.map _.Key |> intercalate ", "
let private ruleKeys = rules |> List.map (fun r -> r.Id.Key, r.Id) |> Map.ofList
let private levelKeys = levels |> List.map (fun l -> l.Key, l) |> Map.ofList

let finding path position ruleId =
    let r = byId[ruleId]
    { Path = path; Position = position; Rule = ruleId; Message = r.Message; Level = r.Level }

/// Keep token boundaries and literal spellings. Bound the work per expression
/// even for deeply nested conditions and skip oversized keys in generated code.
let predicate position (tokens: string seq) =
    let key = System.Text.StringBuilder ()
    use it = tokens.GetEnumerator ()
    while key.Length <= 4096 && it.MoveNext () do
        let text = it.Current
        key.Append(text.Length).Append(':').Append(text) |> ignore
    if key.Length = 0 || key.Length > 4096 then None
    else Some (position, LintEvidence.Predicate (key.ToString ()))

/// Use the adapter's field bindings for bare and self-qualified names. For
/// other dotted paths, keep the full receiver spelling as a conservative key.
let flagMember (units: ParsedUnit list) =
    let fields = System.Collections.Generic.Dictionary<SourcePosition, string> ()
    for unit in units do
        for position in unit.FieldReads do fields[position] <- unit.FieldOwner
    fun position name receiver ->
        match fields.TryGetValue position, receiver with
        | (true, owner), _ -> Some (FlagReceiver.EnclosingType owner, name)
        | _, Some (_ :: _ as path) -> Some (FlagReceiver.Named path, name)
        | _ -> None

let private memberPair fact position flag left right =
    match flag left, flag right with
    | Some (a, x), Some (b, y) when a = b && x <> y ->
        Some (position, fact (a, min x y, max x y))
    | _ -> None

let booleanPair position = memberPair LintEvidence.BooleanPair position

let presencePair position =
    memberPair (fun (receiver, x, y) -> LintEvidence.OptionalPair (OptionalSite.Presence receiver, x, y)) position

/// Bound the quadratic expansion even for generated records.
let initializedPairs position typeName fields =
    let names = fields |> Seq.truncate 33 |> Seq.toList
    [ if names.Length <= 32 then
          let sorted = names |> List.distinct |> List.sort |> List.toArray
          for i = 0 to sorted.Length - 2 do
              for j = i + 1 to sorted.Length - 1 do
                  yield position, LintEvidence.OptionalPair (OptionalSite.Initialization typeName, sorted[i], sorted[j]) ]

/// Keep instance keywords distinct from escaped identifiers such as @this
/// and [Me]. A keyword also cannot be a capitalized limit name.
let instanceRoot keyword = "<" + keyword + ">"

/// Match a classifier's suffix with the member read on the same dotted path.
/// Keep only classification names to avoid indexing every member access.
let private classificationsByName =
    set [ "kind"; "role"; "type"; "status"; "state"; "category"; "classification" ]

let private classifiers =
    [ for name in classificationsByName do
          for verb in [ "resolve"; "classify"; "parse" ] do
              yield verb + name, name ]
    |> Map.ofList

let storedClassification (memberName: string) receiver =
    let name = memberName.ToLowerInvariant ()
    if classificationsByName.Contains name then
        receiver () |> Option.map (fun path -> LintEvidence.Resolution (path, name, StoredClassification))
    else None

let classifierCall (name: string) (argument: unit -> string list option) =
    match classifiers.TryFind (name.ToLowerInvariant ()) with
    | Some classification ->
        match argument () |> Option.map List.rev with
        | Some (raw :: (_ :: _ as receiver)) when raw.ToLowerInvariant () <> classification ->
            Some (LintEvidence.Resolution (List.rev receiver, classification, ClassifierCall))
        | _ -> None
    | None -> None

let sentinel position subject fallback =
    match subject, fallback with
    | Some names, Some ((LiteralValue.Integer (-1 | 0) | LiteralValue.Text "") as value) ->
        Some (position, LintEvidence.Sentinel (names, value))
    | _ -> None

/// Order the operands from smaller to larger, so age > 18 and 18 < age
/// have one key. VB may show a capitalized limit only at another site.
let boundary language operand strictness lower upper =
    let namedLimit = function
        | (root: string) :: _ -> root.Length > 1 && System.Char.IsUpper root[0]
        | [] -> false
    let normalize = function
        | BoundaryOperand.Path names when language = SourceLanguage.VisualBasic ->
            BoundaryOperand.Path (names |> List.map _.ToUpperInvariant())
        | (BoundaryOperand.Path _ | BoundaryOperand.Number _) as other -> other
    match operand lower, operand upper with
    | Some a, Some b ->
        let low, high = normalize a, normalize b
        let candidate showsLimit =
            if low = high then None
            else Some (LintEvidence.Boundary (low, high, strictness, showsLimit))
        match a, b with
        | BoundaryOperand.Path _, BoundaryOperand.Number n
        | BoundaryOperand.Number n, BoundaryOperand.Path _ -> if n > 1 then candidate true else None
        | BoundaryOperand.Path x, BoundaryOperand.Path y ->
            let showsLimit = namedLimit x || namedLimit y
            if showsLimit || language = SourceLanguage.VisualBasic then candidate showsLimit
            else None
        | BoundaryOperand.Number _, BoundaryOperand.Number _ -> None
    | _ -> None

/// Adapters omit catch-alls. An unknown label disqualifies the whole
/// decision so that unrelated matches cannot agree on a partial set.
let discriminator position labels =
    let cases = Set.ofSeq labels
    if cases.Count >= 3 && not (cases.Contains None) then
        Some (position, LintEvidence.Discriminator (Set.map Option.get cases))
    else None

/// A single identifier compared with alternatives, or with exclusions.
type Membership = Include | Exclude

type Classification<'expr> =
    | Chain of Membership * 'expr * 'expr
    | Comparison of Membership * string * LiteralValue
    | Other

let comparison membership name literal left right =
    match name left, literal right, name right, literal left with
    | Some id, Some value, _, _
    | _, _, Some id, Some value -> Comparison (membership, id, value)
    | _ -> Other

/// Bound the number of deletion keys per site, including generated tables.
let private literalSet position values =
    let distinct = Set.ofSeq values
    if distinct.Count >= 3 && distinct.Count <= 32 then
        Some (position, LintEvidence.LiteralSet distinct)
    else None

let collection position literals =
    let values = literals |> Seq.truncate 33 |> Seq.toList
    if values.Length <= 32 && List.forall Option.isSome values then
        literalSet position (List.choose id values)
    else None

/// Adapters visit parents first. Consume each maximal chain once, keeping
/// comparisons of different identifiers separate and skipping other tests.
let classifications classify position =
    let nested = System.Collections.Generic.HashSet<_> (HashIdentity.Reference)
    fun expr ->
        match classify expr with
        | Chain (kind, left, right) when not (nested.Remove expr) ->
            let pending = System.Collections.Generic.Stack<_> [ right; left ]
            let matches = ResizeArray<_> ()
            while pending.Count > 0 do
                let child = pending.Pop ()
                match classify child with
                | Chain (k, l, r) when k = kind ->
                    nested.Add child |> ignore
                    pending.Push r
                    pending.Push l
                | Comparison (k, name, value) when k = kind ->
                    matches.Add (name, position child, value)
                | Other | Comparison _ | Chain _ -> ()
            [ for _, group in Seq.groupBy (fun (name, _, _) -> name) matches do
                  let _, first, _ = Seq.head group
                  yield! literalSet first (group |> Seq.map (fun (_, _, v) -> v)) |> Option.toList ]
        | Other | Comparison _ | Chain _ -> []

/// Walk nested definitions in source order once. Each observation belongs to
/// its innermost function, even for overloads or helpers on the same line.
let private owned (file: MeasuredFile) =
    let owners = System.Collections.Generic.Stack<SourceSpan> ()
    let mutable remaining = file.Functions |> List.map _.Span |> List.sortBy _.Start
    [ for position, fact in List.sortBy fst file.Context do
          while not remaining.IsEmpty && remaining.Head.Start <= position do
              owners.Push remaining.Head
              remaining <- remaining.Tail
          while owners.Count > 0 && owners.Peek().End <= position do
              owners.Pop () |> ignore
          if owners.Count > 0 then
              yield (file.Language, fact), (file.Path, owners.Peek().Start), position ]

/// Two distinct sets sharing at least three values can differ by one
/// addition, deletion or substitution. Index each possible common core.
let private signatures (values: Set<LiteralValue>) =
    [ yield values, None
      if values.Count > 3 then
          for value in values do
              yield values.Remove value, Some value ]

/// Count sites outside both the current owner and the current variant,
/// without comparing every pair. A variant is the value removed from a set
/// to obtain the common core, or the strictness of a comparison.
let private conflicts sites =
    let counts key = sites |> List.countBy key |> dict
    let owners = counts (fun (_, owner, _) -> owner)
    let variants = counts (fun (variant, _, _) -> variant)
    let both = counts (fun (variant, owner, _) -> variant, owner)
    let total = sites.Length
    sites |> List.filter (fun (variant, owner, _) ->
        total - owners[owner] > variants[variant] - both[(variant, owner)])

let private boundaryConflicts sites =
    if sites |> List.exists (fun ((_, showsLimit), _, _) -> showsLimit) then
        sites |> List.map (fun ((kind, _), owner, pos) -> kind, owner, pos) |> conflicts
    else []

let private repeated sites =
    match sites with
    | (_, first, _) :: rest when rest |> List.exists (fun (_, owner, _) -> owner <> first) -> sites
    | _ -> []

let private linked rule select entries =
    [ for _, group in Seq.groupBy fst entries do
          let sites = Seq.map snd group |> List.ofSeq
          if sites.Length > 1 then
              for _, (path, _), position in select sites do
                  yield finding path position rule ]

type private OptionalUse = CheckPresence | InitializeMembers

let crossFunction files =
    let stored = System.Collections.Generic.HashSet<_> ()
    let calls = ResizeArray<_> ()
    let discriminators = ResizeArray<_> ()
    let pairs = ResizeArray<_> ()
    let optionals = ResizeArray<_> ()
    let mixed = ResizeArray<_> ()
    let sentinels = ResizeArray<_> ()
    let predicates = ResizeArray<_> ()
    let sets = ResizeArray<_> ()
    let boundaries = ResizeArray<_> ()
    for file: MeasuredFile in files do
        if not file.Context.IsEmpty then
            for (language, fact), owner, position in owned file do
                let entry key variant = (language, key), (variant, owner, position)
                match fact with
                | LintEvidence.Resolution (receiver, name, usage) ->
                    let key = owner, receiver, name
                    match usage with
                    | StoredClassification -> stored.Add key |> ignore
                    | ClassifierCall -> calls.Add (key, position)
                | LintEvidence.Discriminator cases -> discriminators.Add (entry cases ())
                | LintEvidence.OptionalPair (site, x, y) ->
                    optionals.Add (entry (site, x, y) ())
                    // A check names a receiver and an initializer names a type.
                    // Across the two forms only the field names are comparable.
                    let kind =
                        match site with
                        | OptionalSite.Presence _ -> CheckPresence
                        | OptionalSite.Initialization _ -> InitializeMembers
                    mixed.Add (entry (x, y) kind)
                | LintEvidence.BooleanPair (receiver, x, y) -> pairs.Add (entry (receiver, x, y) ())
                | LintEvidence.Sentinel (names, value) -> sentinels.Add (entry (names, value) ())
                | LintEvidence.Predicate tokens -> predicates.Add (entry tokens ())
                | LintEvidence.LiteralSet values ->
                    for core, removed in signatures values do
                        sets.Add (entry core removed)
                | LintEvidence.Boundary (lower, upper, strictness, showsLimit) ->
                    boundaries.Add (entry (lower, upper) (strictness, showsLimit))
    [ for (((path, _), _, _) as key), position in calls do
          if stored.Contains key then yield finding path position LintRule.RedundantResolution
      yield! linked LintRule.RepeatedDiscriminator repeated discriminators
      yield! linked LintRule.DependentOptionals repeated optionals
      yield! linked LintRule.DependentOptionals conflicts mixed
      yield! linked LintRule.CorrelatedBooleans repeated pairs
      yield! linked LintRule.SentinelValue repeated sentinels
      yield! linked LintRule.DuplicatePredicate repeated predicates
      yield! linked LintRule.OverlappingLiteralSets conflicts sets
      yield! linked LintRule.InconsistentBoundary boundaryConflicts boundaries ]
    |> List.distinct
    |> List.groupBy _.Path
    |> Map.ofList

/// Report the start when a run reaches three. An unknown type breaks the run.
let interchangeable path primitive position parameters =
    seq {
        let mutable run = None
        for parameter in parameters do
            match primitive parameter, run with
            | None, _ -> run <- None
            | Some kind, Some (previous, first, count) when previous = kind ->
                if count = 2 then yield finding path (position first) LintRule.InterchangeableParameters
                run <- Some (kind, first, count + 1)
            | Some kind, _ -> run <- Some (kind, parameter, 1)
    }

/// Decode external names once, reporting every invalid entry.
let parseLevels (linters: Map<string, string>) : Result<Map<LintRule, LintLevel>, string list> =
    Map.toList linters
    |> gather (fun (rule, level) ->
        match ruleKeys.TryFind rule, levelKeys.TryFind level with
        | None, _ -> Error [ $"unknown linter {rule}" ]
        | Some _, None -> Error [ $"linter {rule} level should be one of {levelList}" ]
        | Some id, Some severity -> Ok (id, severity))
    |>> Map.ofList

/// Findings at the levels linters gives them, those turned off left out.
let withLevels (linters: Map<LintRule, LintLevel>) (findings: LintFinding seq) =
    findings
    |> Seq.map (fun f -> { f with Level = Map.tryFind f.Rule linters |> Option.defaultValue f.Level })
    |> Seq.filter (fun f -> f.Level <> LintLevel.Off)
    |> List.ofSeq

/// The logical operators that make a condition complex.
let conditionLimit = 4

/// A complex-condition finding that names its count.
let complexCondition path position count =
    { finding path position LintRule.ComplexCondition with Message = $"Condition with {count} logical operators: split it or name its parts" }

let private stringLiteral = System.Text.RegularExpressions.Regex "\"(?:[^\"\\\\]|\\\\.)*\""

/// Does a comment's text read as prose: does it end as a sentence does, or
/// hold three plain words in a row outside strings? A plain word is in lower
/// case and none of the language's keywords.
let readsAsProse (keywords: Set<string>) (text: string) =
    let text = stringLiteral.Replace (text.Trim (), "\"\"")
    let plain (w: string) =
        let w = w.TrimEnd (';', ',')
        (w.Length > 1 || w = "a") && Seq.forall System.Char.IsAsciiLetterLower w && not (keywords.Contains w)
    let longestRun =
        text.Split ([| ' '; '\t' |], System.StringSplitOptions.RemoveEmptyEntries)
        |> Array.fold (fun (run, best) w -> if plain w then run + 1, max best (run + 1) else 0, best) (0, 0)
        |> snd
    text.EndsWith '.' || text.EndsWith '?' || text.EndsWith '!' || text.EndsWith ':' || longestRun >= 3

/// Does a comment line read as code: does it match codeLine, and not read
/// as prose given the language's keywords?
let looksLikeCode (codeLine: System.Text.RegularExpressions.Regex) keywords (text: string) =
    let t = text.Trim ()
    codeLine.IsMatch t && not (readsAsProse keywords t)

/// The first line of each run of comments on consecutive lines (position,
/// text without its delimiter) where at least half the lines that aren't blank
/// look like code. An ignore marker ends a run.
let commentedOutCode path (looksLikeCode: string -> bool) (comments: (SourcePosition * string) seq) =
    let isMarker (text: string) = text.TrimStart().StartsWith "dotnet-metrics:ignore"
    let runs =
        comments
        |> Seq.sortBy (fun (p, _) -> p.Line)
        |> Seq.fold
            (fun runs ((p, text) as c) ->
                match runs with
                | _ when isMarker text -> [] :: runs
                | (((last: SourcePosition), _) :: _ as run) :: rest when last.Line = p.Line - 1 -> (c :: run) :: rest
                | _ -> [ c ] :: runs)
            []
        |> List.map List.rev
    [ for run in List.rev runs do
          let lines = run |> List.map snd |> List.filter (System.String.IsNullOrWhiteSpace >> not)
          let code = lines |> List.filter looksLikeCode |> List.length
          match run with
          | (position, _) :: _ when code > 0 && code * 2 >= lines.Length -> yield finding path position LintRule.CommentedOutCode
          | _ -> () ]


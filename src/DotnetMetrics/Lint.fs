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

/// Decode external names once, reporting every invalid entry.
let parseLevels (linters: Map<string, string>) =
    let parsed =
        [ for KeyValue (rule, level) in linters do
              match ruleKeys.TryFind rule, levelKeys.TryFind level with
              | None, _ -> Error $"unknown linter {rule}"
              | Some _, None -> Error $"linter {rule} level should be one of {levelList}"
              | Some id, Some severity -> Ok (id, severity) ]
    let pairs, problems = List.partitionMap (function Ok x -> Choice1Of2 x | Error e -> Choice2Of2 e) parsed
    if problems.IsEmpty then Ok (Map.ofList pairs) else Error problems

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

/// The first line of each run of comments on consecutive lines (line, column,
/// text without its delimiter) where at least half the lines that aren't blank
/// look like code. An ignore marker ends a run.
let commentedOutCode path (looksLikeCode: string -> bool) (comments: (int * int * string) seq) =
    let isMarker (text: string) = text.TrimStart().StartsWith "dotnet-metrics:ignore"
    let runs =
        comments
        |> Seq.sortBy (fun (line, _, _) -> line)
        |> Seq.fold
            (fun runs ((line, _, text) as c) ->
                match runs with
                | _ when isMarker text -> [] :: runs
                | ((last, _, _) :: _ as run) :: rest when last = line - 1 -> (c :: run) :: rest
                | _ -> [ c ] :: runs)
            []
        |> List.map List.rev
    [ for run in List.rev runs do
          let lines = run |> List.map (fun (_, _, text) -> text) |> List.filter (System.String.IsNullOrWhiteSpace >> not)
          let code = lines |> List.filter looksLikeCode |> List.length
          match run with
          | (line, column, _) :: _ when code > 0 && code * 2 >= lines.Length -> yield finding path { SourcePosition.Line = line; SourcePosition.Column = column } LintRule.CommentedOutCode
          | _ -> () ]


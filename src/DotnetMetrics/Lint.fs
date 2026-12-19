/// The lint rules the language adapters check, their default levels, and the
/// levels a project's config sets.
module DotnetMetrics.Lint

open FSharpPlus

type Rule = { Id: string; Level: string; Message: string }

let rules =
    [ { Id = "empty-catch"; Level = "warning"; Message = "Empty catch block swallows the exception" }
      { Id = "rethrow-caught"; Level = "warning"; Message = "throw ex; resets the stack trace: use throw;" }
      { Id = "throw-without-inner"; Level = "warning"; Message = "New exception thrown in a catch without the caught one: pass it as the inner exception" }
      { Id = "async-void"; Level = "warning"; Message = "async void outside an event handler: return Task" }
      { Id = "gc-collect"; Level = "warning"; Message = "GC.Collect is almost never needed" }
      { Id = "blocking-wait"; Level = "info"; Message = "Blocking on a task: await it instead" }
      { Id = "bool-literal-comparison"; Level = "off"; Message = "Comparing to a bool literal: use the value or its negation" }
      { Id = "count-for-any"; Level = "info"; Message = "Count() compared to 0 walks the whole sequence: use Any()" }
      { Id = "string-concat-in-loop"; Level = "info"; Message = "String grown in a loop copies it every step: use a StringBuilder or String.Join" }
      { Id = "list-append-single"; Level = "info"; Message = "xs @ [x] copies the whole list: build it in reverse, or use a ResizeArray" }
      { Id = "length-for-empty"; Level = "info"; Message = "Comparing a length to 0 walks the collection: use isEmpty" }
      { Id = "test-without-assertion"; Level = "info"; Message = "Test without an assertion: it passes whenever it doesn't throw" }
      { Id = "assert-argument-order"; Level = "warning"; Message = "Expected and actual swapped: the literal belongs in the expected slot, or failures read backwards" }
      { Id = "vacuous-assertion"; Level = "warning"; Message = "Assertion on a constant checks nothing" }
      { Id = "empty-test"; Level = "warning"; Message = "Empty test: it checks nothing" }
      { Id = "skipped-without-reason"; Level = "info"; Message = "Skipped test without a reason: say why, or delete it" }
      { Id = "sleep-in-test"; Level = "info"; Message = "Sleeping in a test makes it slow and flaky: wait for the condition instead" }
      { Id = "complex-condition"; Level = "info"; Message = "Condition with 4 or more logical operators: split it or name its parts" }
      { Id = "commented-out-code"; Level = "info"; Message = "Commented-out code: delete it, version control keeps it" }
      { Id = "missing-docstring"; Level = "off"; Message = "Public member without an XML doc comment" }
      { Id = "redundant-ignore"; Level = "info"; Message = "Redundant ignore" } ]

let private byId = rules |> List.map (fun r -> r.Id, r) |> Map.ofList

let levels = [ "off"; "info"; "warning"; "error" ]

let private levelList = intercalate ", " levels

let finding path line column ruleId =
    let r = byId[ruleId]
    { Path = path; Line = line; Column = column; Rule = ruleId; Message = r.Message; Level = r.Level }

/// What is wrong with a project's linters map, rule to level.
let configProblems (linters: Map<string, string>) =
    [ for KeyValue (rule, level) in linters do
          if not (byId.ContainsKey rule) then yield $"unknown linter {rule}"
          elif not (List.contains level levels) then yield $"linter {rule} level should be one of {levelList}" ]

/// Findings at the levels linters gives them, those turned off left out.
let withLevels (linters: Map<string, string>) (findings: LintFinding seq) =
    findings
    |> Seq.map (fun f -> { f with Level = Map.tryFind f.Rule linters |> Option.defaultValue f.Level })
    |> Seq.filter (fun f -> f.Level <> "off")
    |> List.ofSeq

/// The logical operators that make a condition complex.
let conditionLimit = 4

/// A complex-condition finding that names its count.
let complexCondition path line column count =
    { finding path line column "complex-condition" with Message = $"Condition with {count} logical operators: split it or name its parts" }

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
          | (line, column, _) :: _ when code > 0 && code * 2 >= lines.Length -> yield finding path line column "commented-out-code"
          | _ -> () ]


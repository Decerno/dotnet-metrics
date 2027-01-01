/// Test run history from Visual Studio test result files (.trx), which
/// `dotnet test --logger trx` writes. Each file counts as one run.
module DotnetMetrics.Trx

open System
open System.Globalization
open System.Xml.Linq
open FSharpPlus

type Result =
    { /// Class name and method name as the run file writes them: NUnit's with
      /// data row arguments, xUnit's and MSTest's without.
      Name: string
      Failed: bool
      DurationMs: float
      Start: DateTimeOffset }

let private failedOutcomes = set [ "Failed"; "Error"; "Timeout"; "Aborted" ]

/// Outcomes of a test that came to no verdict, such as a skipped one.
let private notRunOutcomes = set [ "NotExecuted"; "NotRunnable"; "Inconclusive"; "Pending"; "InProgress"; "Disconnected" ]

/// The name without the data row arguments NUnit appends: the last
/// parenthesized group when it ends the name, read past quoted strings and
/// characters, which may hold parentheses. A name's own parentheses before
/// that group stay.
let private withoutArguments (name: string) =
    let rec scan i depth start =
        if i = name.Length then
            if depth = 0 && start > 0 && name.EndsWith ')' then name.Substring (0, start) else name
        else
            match name[i] with
            | '(' -> scan (i + 1) (depth + 1) (if depth = 0 then i else start)
            | ')' when depth > 0 -> scan (i + 1) (depth - 1) start
            | '"' when depth > 0 -> quoted (i + 1) depth start
            | '\'' when depth > 0 && i + 2 < name.Length && name[i + 2] = '\'' -> scan (i + 3) depth start
            | '\'' when depth > 0 && i + 3 < name.Length && name[i + 1] = '\\' && name[i + 3] = '\'' -> scan (i + 4) depth start
            | _ -> scan (i + 1) depth start
    and quoted i depth start =
        if i >= name.Length then name
        else
            match name[i] with
            | '\\' -> quoted (i + 2) depth start
            | '"' -> scan (i + 1) depth start
            | _ -> quoted (i + 1) depth start
    scan 0 0 0

/// One result per data row that ran in a run file.
let read (xml: string) : Result list =
    let doc = XDocument.Parse xml
    let named name = doc.Descendants () |> Seq.filter (fun e -> e.Name.LocalName = name)
    let attr name (e: XElement) = match e.Attribute (XName.Get name) with null -> "" | a -> a.Value
    let names =
        named "UnitTest"
        |> Seq.choose (fun test ->
            test.Elements ()
            |> Seq.tryFind (fun e -> e.Name.LocalName = "TestMethod")
            |> Option.map (fun m -> attr "id" test, attr "className" m + "." + attr "name" m))
        |> Map.ofSeq
    named "UnitTestResult"
    |> Seq.filter (fun r -> not (notRunOutcomes.Contains (attr "outcome" r)))
    |> Seq.choose (fun r ->
        names.TryFind (attr "testId" r)
        |> Option.map (fun name ->
            { Name = name
              Failed = failedOutcomes.Contains (attr "outcome" r)
              DurationMs =
                match TimeSpan.TryParse (attr "duration" r, CultureInfo.InvariantCulture) with
                | true, d -> d.TotalMilliseconds
                | _ -> 0.0
              Start = DateTimeOffset.Parse (attr "startTime" r, CultureInfo.InvariantCulture) }))
    |> List.ofSeq

let private median (xs: float list) =
    let sorted = List.sort xs |> Array.ofList
    let n = sorted.Length
    if n % 2 = 1 then sorted[n / 2] else (sorted[n / 2 - 1] + sorted[n / 2]) / 2.0

/// One history per key of the results' names, from the results of every run:
/// a run's results under one key fold into one, failed if any failed.
let histories (key: string -> string) (runs: Result list list) : Map<string, TestHistory> =
    runs
    |> List.collect (fun run ->
        run
        |> List.groupBy (_.Name >> key)
        |> List.map (fun (id, rows) ->
            { Name = id
              Failed = rows |> List.exists _.Failed
              DurationMs = rows |> List.sumBy _.DurationMs
              Start = rows |> List.map _.Start |> List.min }))
    |> List.groupBy _.Name
    |> List.map (fun (id, results) ->
        let failures = results |> List.filter _.Failed
        id,
        { Runs = results.Length
          Failures = failures.Length
          LastFailure = failures |> List.map (fun r -> r.Start.UtcDateTime.ToString ("yyyy-MM-dd", CultureInfo.InvariantCulture)) |> List.sortDescending |> List.tryHead
          MedianDurationMs = median (results |> List.map _.DurationMs) })
    |> Map.ofList

/// The history of a test by its runner name: the one recorded under that
/// name, else, when byEnd, the only one whose name ends with it, as a VB
/// project's root namespace leaves it.
let lookup byEnd (histories: Map<string, TestHistory>) (id: string) =
    match histories.TryFind id with
    | Some h -> Some h
    | None when byEnd ->
        match histories |> Map.filter (fun k _ -> k.EndsWith ("." + id)) |> Map.toList with
        | [ _, h ] -> Some h
        | _ -> None
    | None -> None

/// The history of a test by its language and runner name, from every run:
/// under its whole name, which keeps an F# name's own parentheses, else under
/// the name without the data row arguments NUnit adds, so a whole name wins a
/// tie. A result named as one of the tests is that test's alone, not another
/// one's data row. Only a VB test's name may lack the start of the recorded
/// one.
let history (tests: Set<string>) (runs: Result list list) =
    let rows = runs |> List.map (List.filter (fun r -> not (tests.Contains r.Name)))
    let byName, byMethod = histories id runs, histories withoutArguments rows
    fun language name ->
        let byEnd = language = SourceLanguage.VisualBasic
        lookup byEnd byName name <|> lookup byEnd byMethod name

/// The test inventory: one entry per definition a test attribute marks, with
/// the name its runner gives it, its framework, traits and assertions, a hash
/// of its text, and the production functions it refers to.
module DotnetMetrics.Inventory

open System.Text.RegularExpressions
open FSharpPlus

/// The calls that count as assertions. `*` matches any text; a pattern matches
/// the invoked expression, as written or as Expect.equal for Expecto's, or its
/// last name.
let defaultAssertionPatterns = [ "*Assert.*"; "*.Should*"; "should*"; "Verify*"; "Received*"; "Expect.*"; "test" ]

let patternRegex ignoreCase (pattern: string) =
    Regex ("^" + Regex.Escape(pattern).Replace (@"\*", ".*") + "$", if ignoreCase then RegexOptions.IgnoreCase else RegexOptions.None)

/// The assertions among a test's calls, each the whole call chain around a
/// matching call, in source order; one inside another is left out.
let assertions (patterns: Regex list) (calls: Invocation list) =
    let matched =
        calls
        |> List.filter (fun c -> patterns |> List.exists (fun p -> p.IsMatch c.Callee || p.IsMatch c.Means || p.IsMatch c.Name))
        |> List.distinctBy (fun c -> c.Start, c.End)
    let inside (a: Invocation) (b: Invocation) = (a.Start, a.End) <> (b.Start, b.End) && b.Start <= a.Start && a.End <= b.End
    matched
    |> List.filter (fun a -> not (matched |> List.exists (inside a)))
    |> List.sortBy _.Start
    |> List.map _.Chain

let private byAttribute =
    [ "Fact", "xunit"
      "Theory", "xunit"
      "Test", "nunit"
      "TestCase", "nunit"
      "TestCaseSource", "nunit"
      "TestMethod", "mstest"
      "DataTestMethod", "mstest" ]

let private byImport =
    [ "Xunit", "xunit"
      "FsCheck.Xunit", "xunit"
      "NUnit.Framework", "nunit"
      "FsCheck.NUnit", "nunit"
      "Microsoft.VisualStudio.TestTools.UnitTesting", "mstest"
      "Expecto", "expecto"
      "Fuchu", "fuchu" ]

/// The framework a test's attributes name, else the one its file imports.
let framework language (imports: string list) (attributes: string list) =
    let lookup table key = table |> List.tryPick (fun (k, v) -> if Syntax.sameName language k key then Some v else None)
    attributes |> List.tryPick (lookup byAttribute) <|> (imports |> List.tryPick (lookup byImport))

let private calls language (c: Invocation) (qualifiers: string list) (names: string list) =
    List.allPairs qualifiers names |> List.exists (fun (q, n) -> Syntax.endsWithName language c.Means (q + "." + n))

/// Does a call assert a constant, as Assert.True(true) does?
let vacuous language (c: Invocation) =
    let holds value (a: Argument option) = a |> Option.exists (fun a -> a.Literal && Syntax.sameName language a.Text value)
    let first = List.tryHead c.Arguments
    let actual = if c.Flipped then List.tryItem 1 c.Arguments else first
    holds "true" first && calls language c [ "Assert" ] [ "True"; "IsTrue" ] || holds "true" actual && calls language c [ "Expect" ] [ "isTrue" ]
    || holds "false" first && calls language c [ "Assert" ] [ "False"; "IsFalse" ] || holds "false" actual && calls language c [ "Expect" ] [ "isFalse" ]

/// Does an equality assertion hold a literal in its actual slot and something
/// else in its expected one? xUnit, NUnit and MSTest take expected first,
/// Expecto actual first, and Expecto.Flip a message, expected, then actual.
let swapped language (c: Invocation) =
    let expecto = calls language c [ "Expect" ] [ "equal"; "notEqual" ]
    match c.Arguments with
    | _ :: rest when expecto && c.Flipped ->
        match rest with
        | [ expected; actual ] -> actual.Literal && not expected.Literal
        | _ -> false
    | first :: second :: _ ->
        let expectedFirst = [ "Equal"; "NotEqual"; "Same"; "NotSame"; "StrictEqual"; "AreEqual"; "AreNotEqual"; "AreSame"; "AreNotSame" ]
        calls language c [ "Assert"; "ClassicAssert" ] expectedFirst && not first.Literal && second.Literal
        || expecto && first.Literal && not second.Literal
    | _ -> false

let private blocked =
    Regex (@"^(await|do!|let!|use!|return!)\s|\.(Wait|GetAwaiter)\s*\(|\bAsync\.(AwaitTask|RunSynchronously)\b", RegexOptions.IgnoreCase)

/// Does a call sleep: Thread.Sleep, Async.Sleep, or Task.Delay awaited or
/// waited on?
let sleeps language (c: Invocation) =
    calls language c [ "Thread"; "Async" ] [ "Sleep" ] || calls language c [ "Task" ] [ "Delay" ] && blocked.IsMatch c.Chain

/// The tests in files, ordered by id; refers gives each one's production
/// links by path, line and column, history its runs by its language and
/// runner name, and assemblyOf the assembly a file builds into, for a runner
/// that may put it before a test's id.
/// A vacuous assertion doesn't count as one.
let cases (patterns: string list) (refers: Map<string * int * int, Place list>) (history: string -> string -> TestHistory option) (assemblyOf: string -> string option) (files: FileMetrics list) : TestCase list =
    let sensitive, insensitive = patterns |> List.map (patternRegex false), patterns |> List.map (patternRegex true)
    [ for f in files do
          for fn in f.Functions do
              match fn.TestFacts with
              | None -> ()
              | Some t ->
                  yield
                      { Id = t.Id
                        Place = Place.ofFunction f.Path fn
                        Column = fn.Column
                        Language = f.Language
                        Framework = framework f.Language f.Imports t.Attributes
                        Traits = t.Traits
                        Parameterized = t.Parameterized
                        Assertions =
                          t.Invocations
                          |> List.filter (vacuous f.Language >> not)
                          |> assertions (if Syntax.caseInsensitive f.Language then insensitive else sensitive)
                        Skip = t.Skip
                        TimeoutMs = t.TimeoutMs
                        SourceHash = Syntax.sourceHash t.Source
                        Source = t.Source
                        Refers = Map.tryFind (f.Path, fn.Line, fn.Column) refers |> Option.defaultValue []
                        History =
                          history f.Language t.Id
                          <|> (if t.AssemblyPrefixed then assemblyOf f.Path >>= fun a -> history f.Language (a + "." + t.Id) else None) } ]
    |> List.sortBy (fun c -> c.Id, c.Place.Path, c.Place.Line)

/// A test's lint findings: empty, or else without an assertion; skipped
/// without a reason; and calls that assert a constant, swap expected and
/// actual, or sleep.
let private testLints language path (fn: FunctionMetrics) (t: TestFacts) asserts =
    let at (line, column) rule = Lint.finding path line column rule
    [ if t.Empty then at (fn.Line, fn.Column) "empty-test"
      elif not asserts && not t.ChecksResult then at (fn.Line, fn.Column) "test-without-assertion"
      if t.Skip = Some { Reason = None } then at (fn.Line, fn.Column) "skipped-without-reason"
      for c in t.Invocations do
          if swapped language c then at c.Start "assert-argument-order"
          if vacuous language c then at c.Start "vacuous-assertion"
          if sleeps language c then at c.Start "sleep-in-test" ]
    |> List.distinct

/// The files with each test's lint findings added.
let withTestLints (cases: TestCase list) (files: FileMetrics list) =
    let asserting = cases |> List.filter (_.Assertions >> List.isEmpty >> not) |> List.map (fun c -> c.Place.Path, c.Place.Line, c.Column) |> Set.ofList
    files
    |> List.map (fun f ->
        let found =
            f.Functions
            |> List.collect (fun fn ->
                match fn.TestFacts with
                | Some t -> testLints f.Language f.Path fn t (asserting.Contains (f.Path, fn.Line, fn.Column))
                | None -> [])
        if found.IsEmpty then f else { f with Lints = f.Lints @ found })

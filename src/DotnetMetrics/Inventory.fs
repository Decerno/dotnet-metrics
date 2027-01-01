/// The test inventory: one entry per definition a test attribute marks, with
/// the name its runner gives it, its framework, traits and assertions, a hash
/// of its text, and the production functions it refers to.
module DotnetMetrics.Inventory

open System.Text.RegularExpressions
open FSharpPlus

/// The calls that count as assertions. `*` matches any text; a pattern matches
/// the invoked expression or its last name.
let defaultAssertionPatterns = [ "*Assert.*"; "*.Should*"; "should*"; "Verify*"; "Received*"; "Expect.*"; "test" ]

let patternRegex ignoreCase (pattern: string) =
    Regex ("^" + Regex.Escape(pattern).Replace (@"\*", ".*") + "$", if ignoreCase then RegexOptions.IgnoreCase else RegexOptions.None)

/// Does a call in a language match one of the assertion patterns?
let isAssertion (patterns: string list) =
    let sensitive, insensitive = patterns |> List.map (patternRegex false), patterns |> List.map (patternRegex true)
    fun language (c: Invocation) ->
        (if Syntax.caseInsensitive language then insensitive else sensitive)
        |> List.exists (fun p -> p.IsMatch c.Callee || p.IsMatch c.Name)

/// The assertions among a test's calls, each the whole call chain around a
/// matching call, in source order; one inside another is left out.
let assertions isAssertion (calls: Invocation list) =
    let matched =
        calls
        |> List.filter isAssertion
        |> List.distinctBy _.Span
    let inside (a: Invocation) (b: Invocation) = b.Span.StrictlyContains a.Span
    matched
    |> List.filter (fun a -> not (matched |> List.exists (inside a)))
    |> List.sortBy _.Span.Start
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
    List.allPairs qualifiers names |> List.exists (fun (q, n) -> Syntax.endsWithName language c.Callee (q + "." + n))

/// Does an assertion hold of a constant, as Assert.True(true) does? The value is
/// the first argument or, for a library that takes the message first, a later
/// one, which only counts if every argument is a literal.
let private vacuous language (assertion: Invocation) =
    let isOneOf = List.exists (Syntax.sameName language assertion.Name)
    let candidates = if assertion.Arguments |> List.forall _.Literal then assertion.Arguments else List.truncate 1 assertion.Arguments
    let takes value = candidates |> List.exists (fun a -> a.Literal && Syntax.sameName language a.Text value)
    isOneOf [ "True"; "IsTrue"; "isTrue" ] && takes "true" || isOneOf [ "False"; "IsFalse"; "isFalse" ] && takes "false"

let private blocked =
    Regex (@"^(await|do!|let!|use!|return!)\s|\.(Wait|GetAwaiter)\s*\(|\bAsync\.(AwaitTask|RunSynchronously)\b", RegexOptions.IgnoreCase)

/// Does a call sleep: Thread.Sleep, Async.Sleep, or Task.Delay awaited or
/// waited on?
let sleeps language (c: Invocation) =
    calls language c [ "Thread"; "Async" ] [ "Sleep" ] || calls language c [ "Task" ] [ "Delay" ] && blocked.IsMatch c.Chain

/// Prefer the declared id when both spellings occur in a test run.
let runnerNames assemblyOf path (t: TestFacts) =
    [ yield t.Id
      match t.Naming with
      | DeclaredId -> ()
      | MayPrefixAssembly ->
          match assemblyOf path with
          | Some name -> yield name + "." + t.Id
          | None -> () ]

/// The tests in files, ordered by id; refers gives each one's production
/// links by path, line and column, history its runs by its language and
/// runner name, and assemblyOf the assembly a file builds into, for a runner
/// that may put it before a test's id.
/// A vacuous assertion doesn't count as one.
let cases (patterns: string list) (refers: Map<string * SourcePosition, Place list>) (history: SourceLanguage -> string -> TestHistory option) (assemblyOf: string -> string option) (files: FileMetrics list) : TestCase list =
    let isAssertion = isAssertion patterns
    [ for f in files do
          for fn in f.Functions do
              match fn.TestFacts with
              | None -> ()
              | Some t ->
                  yield
                      { Id = t.Id
                        Place = Place.ofFunction f.Path fn
                        Language = f.Language
                        Framework = framework f.Language f.Imports t.Attributes
                        Traits = t.Traits
                        Kind = t.Kind
                        Assertions =
                          t.Invocations
                          |> List.filter (vacuous f.Language >> not)
                          |> assertions (isAssertion f.Language)
                        Status = t.Status
                        TimeoutMs = t.TimeoutMs
                        SourceHash = Syntax.sourceHash t.Source
                        Source = t.Source
                        Refers = Map.tryFind (f.Path, fn.Span.Start) refers |> Option.defaultValue []
                        History = runnerNames assemblyOf f.Path t |> List.tryPick (history f.Language) } ]
    |> List.sortBy (fun c -> c.Id, c.Place.Path, c.Place.Line)

/// A test's lint findings: empty, or else without an assertion; skipped
/// without a reason; and calls that assert a constant or sleep.
let private testLints isAssertion language path (fn: FunctionMetrics) (t: TestFacts) asserts =
    let at = Lint.finding path
    [ if t.Empty then at fn.Span.Start LintRule.EmptyTest
      elif not asserts then
          match t.Kind with
          | TestKind.Property -> ()
          | TestKind.Example | TestKind.Parameterized -> at fn.Span.Start LintRule.TestWithoutAssertion
      if t.Status = TestStatus.Pending { Reason = None } then at fn.Span.Start LintRule.SkippedWithoutReason
      for c in t.Invocations do
          if isAssertion c && vacuous language c then at c.Span.Start LintRule.VacuousAssertion
          if sleeps language c then at c.Span.Start LintRule.SleepInTest ]
    |> List.distinct

/// The files with each test's lint findings added.
let withTestLints (patterns: string list) (cases: TestCase list) (files: FileMetrics list) =
    let asserting = cases |> List.filter (_.Assertions >> List.isEmpty >> not) |> List.map (fun c -> c.Place.Path, c.Place.Span.Start) |> Set.ofList
    let isAssertion = isAssertion patterns
    files
    |> List.map (fun f ->
        let found =
            f.Functions
            |> List.collect (fun fn ->
                match fn.TestFacts with
                | Some t -> testLints (isAssertion f.Language) f.Language f.Path fn t (asserting.Contains (f.Path, fn.Span.Start))
                | None -> [])
        if found.IsEmpty then f else { f with Lints = f.Lints @ found })

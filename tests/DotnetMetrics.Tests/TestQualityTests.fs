module DotnetMetrics.Tests.TestQualityTests

open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private analyze files = Core.analyzeFiles files Core.defaultOptions

let private flagged rule path source = findings rule (analyze [ path, source ])

let private only path source =
    match (analyze [ path, source ]).Tests.Cases with
    | [ c ] -> c
    | cs -> failwithf "expected one test, got %A" (cs |> List.map _.Id)

let private calls path source =
    (analyze [ path, source ]).Files |> List.collect _.Functions |> List.choose _.TestFacts |> List.collect _.Invocations

let private arguments path source name =
    calls path source |> List.filter (fun c -> c.Name = name) |> List.map (fun c -> c.Arguments |> List.map (fun a -> a.Text, a.Literal))

[<Tests>]
let tests =
    testList "test quality" [
        test "C# and VB calls carry their arguments, each marked literal or not" {
            Check.equal (arguments "tests/T.cs" "class C { [Fact] void M() { Assert.Equal(-1, Calc(\"a\")); Assert.Same(default, x: null); Run(); } }" "Equal")
                [ [ "-1", true; "Calc(\"a\")", false ] ] "a negative number is a literal"
            Check.equal (arguments "tests/T.cs" "class C { [Fact] void M() { Assert.Same(default(int), x: null); } }" "Same")
                [ [ "default(int)", true; "x: null", false ] ] "a named argument is never a literal one"
            Check.equal (arguments "tests/T.vb" "Class C\n<Fact>\nSub M()\nAssert.Equal(Nothing, \"s\"c)\nRun\nEnd Sub\nEnd Class\n" "Equal")
                [ [ "Nothing", true; "\"s\"c", true ] ] ""
        }
        test "F# calls carry their tupled or curried arguments" {
            let source = "module T\n[<Fact>]\nlet m () =\n    Assert.Equal((1, 2), f x)\n    Expect.equal (f x) 'c' \"msg\"\n    Assert.True true\n"
            Check.equal (arguments "tests/T.fs" source "Equal") [ [ "(1, 2)", false; "f x", false ] ] "a tuple in a tuple stays one argument"
            Check.equal (arguments "tests/T.fs" source "equal") [ [ "f x", false; "'c'", true; "\"msg\"", true ] ] "parentheses dropped"
            Check.equal (arguments "tests/T.fs" source "True") [ [ "true", true ] ] ""
        }
        test "an F# function applied through a pipe takes what it pipes last" {
            let source = "module T\n[<Fact>]\nlet m () =\n    (1, f x) |> Assert.Equal\n    x |> should equal 1\n    (a, b) ||> Expect.equal\n    Expect.isTrue <|| (c, \"msg\")\n    Assert.True <| check ()\n"
            Check.equal (arguments "tests/T.fs" source "Equal") [ [ "1", true; "f x", false ] ] "a piped tuple is a method's arguments"
            Check.equal (arguments "tests/T.fs" source "should") [ [ "equal", false; "1", true; "x", false ] ] ""
            Check.equal (arguments "tests/T.fs" source "equal") [ [ "a", false; "b", false ] ] "a tuple pipe spreads its tuple"
            Check.equal (arguments "tests/T.fs" source "isTrue") [ [ "c", false; "\"msg\"", true ] ] ""
            Check.equal (arguments "tests/T.fs" source "True") [ [ "check ()", false ] ] ""
            let fs = "module T\n[<Fact>]\nlet a () =\n    check () |> Assert.True\n[<Fact>]\nlet b () =\n    Assert.True <| check ()\n[<Fact>]\nlet c () =\n    x |> Assert.NotNull |> ignore\n"
            let r = analyze [ "tests/T.fs", fs ]
            Check.isEmpty (findings "test-without-assertion" r) ""
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ [ "check () |> Assert.True" ]; [ "Assert.True <| check ()" ]; [ "x |> Assert.NotNull" ] ] ""
            let fs = "module T\n[<Fact>]\nlet m () =\n    (actual, 5) |> Assert.Equal\n    (5, actual) |> Assert.Equal\n    \"m\" |> Expect.equal 5 actual\n    true |> Assert.True\n"
            let r = analyze [ "tests/T.fs", fs ]
            Check.equal (findings "assert-argument-order" r) [ 4, 5; 6, 5 ] ""
            Check.equal (findings "vacuous-assertion" r) [ 7, 5 ] ""
        }
        test "an equality assertion with a literal in its actual slot is flagged" {
            let cs = "class C { [Fact] void M() {\n Assert.Equal(result, 5);\n Assert.Equal(5, result);\n Assert.Equal(a, b);\n Assert.Equal(actual: 5, expected: result);\n Assert.AreNotSame(x, null);\n ClassicAssert.AreEqual(x, \"s\");\n Assert.True(x, \"m\"); } }"
            Check.equal (flagged "assert-argument-order" "tests/T.cs" cs) [ 2, 2; 6, 2; 7, 2 ] "expected first in xUnit, NUnit and MSTest; named arguments say what they are"
            let vb = "Class C\n<TestMethod>\nSub M()\nassert.areEqual(result, -1)\nAssert.AreEqual(-1, result)\nEnd Sub\nEnd Class\n"
            Check.equal (flagged "assert-argument-order" "tests/T.vb" vb) [ 4, 1 ] "whatever the case"
            let fs = "module T\n[<Test>]\nlet m () =\n    Expect.equal 5 actual \"swapped\"\n    Expect.equal actual 5 \"fine\"\n    Assert.AreEqual(actual, 5)\n"
            Check.equal (flagged "assert-argument-order" "tests/T.fs" fs) [ 4, 5; 6, 5 ] "Expecto takes actual first"
        }
        test "Expecto.Flip takes a message, expected, then actual" {
            let body =
                "[<Test>]\nlet m () =\n    actual |> Expect.equal \"right\" expected\n    actual |> Expect.equal \"right\" 5\n    5 |> Expect.equal \"swapped\" actual\n"
                + "    Expect.notEqual \"swapped\" actual 5\n    actual |> Expect.isTrue \"fine\"\n    true |> Expect.isTrue \"constant\"\n    Expect.isFalse \"constant\" false\n"
            let found opens rule = flagged rule "tests/T.fs" ("module T\n" + opens + "\n" + body)
            for opens in [ "open Expecto; open Expecto.Flip"; "open Expecto; open Flip"; "open Expecto.Flip" ] do
                Check.equal (found opens "assert-argument-order") [ 7, 5; 8, 5 ] opens
                Check.equal (found opens "vacuous-assertion") [ 10, 5; 11, 5 ] opens
            let opens = "open Expecto.Flip; open Expecto"
            Check.equal (found opens "assert-argument-order") [ 5, 5; 7, 5; 8, 5 ] "the Expect opened last"
            Check.isEmpty (found opens "vacuous-assertion") "the Expect opened last"
        }
        test "an open reaches only the calls after it in its module" {
            let call name = $"    [<Test>]\n    let {name} () = Expect.equal actual expected \"plain\"\n"
            let flipped name = $"    [<Test>]\n    let {name} () = Expect.equal \"flipped\" expected actual\n"
            let flip, plain = "    open Expecto.Flip\n", "    open Expecto\n"
            for source in
                [ "module T\nmodule A =\n" + plain + call "a" + "module B =\n" + flip + flipped "b"
                  "module T\nopen Expecto\nmodule B =\n" + flip + flipped "b" + "module C =\n" + call "c"
                  "module T\nopen Expecto\nmodule B =\n" + flip + flipped "b" + "module C =\n" + flip + plain + call "c"
                  "module T\nmodule A =\n" + plain + call "a" + flip + flipped "b"
                  "namespace N\nmodule A =\n" + plain + call "a" + "namespace N.B\nopen Expecto.Flip\nmodule B =\n" + flipped "b" ] do
                Check.isEmpty (flagged "assert-argument-order" "tests/T.fs" source) source
        }
        test "a qualified Expect is Expecto's or Flip's whatever is opened" {
            let source opens = $"module T\n{opens}\n[<Test>]\nlet m () =\n    actual |> Expecto.Flip.Expect.equal \"right\" expected\n    Expecto.Expect.equal 5 actual \"swapped\"\n    Expecto.Expect.equal actual 5 \"right\"\n"
            for opens in [ "open Expecto"; "open Expecto.Flip"; "open global.Expecto.Flip" ] do
                Check.equal (flagged "assert-argument-order" "tests/T.fs" (source opens)) [ 6, 5 ] opens
            let rooted = "module T\nopen Expecto\n[<Test>]\nlet m () =\n    actual |> global.Expecto.Flip.Expect.equal \"right\" expected\n"
            Check.isEmpty (flagged "assert-argument-order" "tests/T.fs" rooted) "from the root"
            let rooted = "module T\nopen global.Expecto.Flip\n[<Test>]\nlet m () =\n    actual |> Expect.equal \"right\" expected\n"
            Check.isEmpty (flagged "assert-argument-order" "tests/T.fs" rooted) "opened from the root"
        }
        test "a module abbreviation of an Expect is what it stands for where it is made" {
            let found (opens: string) body =
                let r = analyze [ "tests/T.fs", "module T\n" + opens.Replace ("; ", "\n") + $"\n[<Test>]\nlet m () =\n    {body}\n" ]
                findings "assert-argument-order" r, findings "vacuous-assertion" r, findings "test-without-assertion" r
            let fine = [], [], []
            // where two lines stand before the test
            let swapped, vacuous = ([ 6, 5 ], [], []), ([], [ 6, 5 ], [ 4, 1 ])
            for opens, body, expected in
                [ "open Expecto.Flip; module Expect = Expecto.Expect", "Expect.isTrue true \"constant\"", vacuous
                  "open Expecto.Flip; module Expect = Expecto.Expect", "Expect.equal 5 actual \"swapped\"", swapped
                  "module Expect = Expecto.Expect; open Expecto.Flip", "actual |> Expect.equal \"right\" expected", fine
                  "module Expect = Expecto.Expect; open Expecto.Flip", "5 |> Expect.equal \"swapped\" actual", swapped
                  "module E = Expecto.Expect; open Expecto.Flip", "E.equal actual 5 \"right\"", fine
                  "open Expecto.Flip; module E = Expect; open Expecto", "5 |> E.equal \"swapped\" actual", ([ 7, 5 ], [], [])
                  "open Expecto; module E = Expecto.Flip.Expect", "5 |> E.equal \"swapped\" actual", swapped
                  "open Expecto; module E = global.Expecto.Expect", "E.isTrue true \"constant\"", vacuous
                  "open Expecto; module E = Expect; module F = E", "F.equal actual 5 \"right\"", fine
                  "open Expecto; module ``my E`` = Expecto.Expect", "``my E``.equal 5 actual \"swapped\"", swapped
                  "open Expecto; module E = Checks", "E.equal 5 actual", ([], [], [ 4, 1 ]) ] do
                Check.equal (found opens body) expected $"{opens}: {body}"
        }
        test "what a module abbreviation of another module lacks is still Expecto's or a type's" {
            let found opens body rule = flagged rule "tests/T.fs" $"module T\nopen Expecto\n{opens}\n[<Test>]\nlet m () =\n    {body}\n"
            for opens, body, rule in
                [ "module Expect = Checks", "Expect.equal 5 actual \"swapped\"", "assert-argument-order"
                  "module Expect = Checks", "Expect.isTrue true \"constant\"", "vacuous-assertion"
                  "module Assert = Checks", "Assert.True true", "vacuous-assertion"
                  "module Async = Checks", "Async.Sleep 1", "sleep-in-test" ] do
                Check.equal (found opens body rule) [ 6, 5 ] $"{opens}: {body}"
        }
        test "a member called Expect is no assertion" {
            Check.isEmpty (only "tests/T.cs" "class C { [Fact] void M() { request.Headers.Expect.Add(v); } }").Assertions "C#"
            Check.isEmpty (only "tests/T.fs" "module T\n[<Test>]\nlet m () = x.Expect.y 1\n").Assertions "F#"
        }
        test "a fully qualified Expect is an assertion" {
            for call in [ "Expecto.Expect.equal actual 5 \"right\""; "actual |> Expecto.Flip.Expect.equal \"right\" 5"; "actual |> Flip.Expect.equal \"right\" 5"; "global.Expecto.Expect.isTrue ok \"right\"" ] do
                Check.equal (only "tests/T.fs" $"module T\nopen Expecto\n[<Test>]\nlet m () =\n    {call}\n").Assertions [ call ] ""
        }
        test "a vacuous assertion is flagged and doesn't count as one" {
            let cs = "class C { [Fact] void M() {\n Assert.True(true);\n Assert.False(false); }\n [Fact] void N() { Assert.True(ok); Assert.False(true); } }"
            let r = analyze [ "tests/T.cs", cs ]
            Check.equal (findings "vacuous-assertion" r) [ 2, 2; 3, 2 ] "Assert.False(true) fails, so it checks something"
            Check.equal (findings "test-without-assertion" r) [ 1, 11 ] "M asserts nothing"
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ []; [ "Assert.True(ok)"; "Assert.False(true)" ] ] ""
            let vb = "Class C\n<TestMethod>\nSub M()\nAssert.IsTrue(True)\nAssert.IsFalse(False)\nEnd Sub\nEnd Class\n"
            Check.equal (flagged "vacuous-assertion" "tests/T.vb" vb) [ 4, 1; 5, 1 ] ""
            let fs = "module T\n[<Fact>]\nlet m () =\n    Assert.True true\n    Expect.isTrue (check ()) \"real\"\n"
            Check.equal (flagged "vacuous-assertion" "tests/T.fs" fs) [ 4, 5 ] ""
            Check.equal (only "tests/T.fs" fs).Assertions [ "Expect.isTrue (check ()) \"real\"" ] ""
        }
        test "skip attributes are read with their reason" {
            let skip path source = (only path source).Skip
            Check.equal (skip "tests/T.cs" "class C { [Fact(Skip = \"flaky\")] void M() { } }") (Some { Reason = Some "flaky" }) "xUnit"
            Check.equal (skip "tests/T.cs" "class C { [Theory(Skip = Reasons.Slow)] void M(int a) { } }") (Some { Reason = Some "Reasons.Slow" }) "a reason that isn't a literal"
            Check.equal (skip "tests/T.cs" "class C { [Test, Ignore(\"later\")] void M() { } }") (Some { Reason = Some "later" }) "NUnit"
            Check.equal (skip "tests/T.cs" "class C { [Test, Explicit] void M() { } }") (Some { Reason = None }) "NUnit Explicit"
            Check.equal (skip "tests/T.cs" "[Ignore] class C { [TestMethod] void M() { } }") (Some { Reason = None }) "MSTest Ignore on the class"
            Check.isNone (skip "tests/T.cs" "class C { [Fact(DisplayName = \"d\")] void M() { } }") "no skip"
            Check.isNone (skip "tests/T.cs" "class C { [Fact(Skip = \"\")] void M() { } }") "xUnit runs a test with an empty Skip"
            Check.isNone (skip "tests/T.cs" "class C { [Fact(Skip = null)] void M() { } }") "xUnit runs a test whose Skip is null"
            Check.equal (skip "tests/T.cs" "class C { [Fact(Skip = \"null\")] void M() { } }") (Some { Reason = Some "null" }) "the text null is a reason"
            Check.isNone (skip "tests/T.vb" "Class C\n<Fact(Skip:=Nothing)>\nSub M()\nEnd Sub\nEnd Class\n") "VB Nothing"
            Check.equal (skip "tests/T.vb" "Class C\n<Fact(Skip:=\"Nothing\")>\nSub M()\nEnd Sub\nEnd Class\n") (Some { Reason = Some "Nothing" }) "VB text Nothing"
            Check.isNone (skip "tests/T.fs" "module T\n[<Fact(Skip = null)>]\nlet m () = ()\n") "F# null"
            Check.equal (skip "tests/T.fs" "module T\n[<Fact(Skip = \"null\")>]\nlet m () = ()\n") (Some { Reason = Some "null" }) "F# text null"
            Check.isNone (skip "tests/T.cs" "[Explicit] class C { [Test] void M() { } }") "only Ignore carries over from the class"
            Check.equal (skip "tests/T.vb" "Class C\n<Fact(Skip:=\"flaky\")>\nSub M()\nEnd Sub\nEnd Class\n") (Some { Reason = Some "flaky" }) "VB"
            Check.equal (skip "tests/T.vb" "<Ignore>\nClass C\n<TestMethod>\nSub M()\nEnd Sub\nEnd Class\n") (Some { Reason = None }) "VB class"
            Check.equal (skip "tests/T.fs" "module T\n[<Fact(Skip = \"slow\")>]\nlet m () = ()\n") (Some { Reason = Some "slow" }) "F#"
            Check.equal (skip "tests/T.fs" "namespace N\n[<Ignore(\"broken\")>]\ntype T () =\n    [<Test>]\n    member _.M () = ()\n") (Some { Reason = Some "broken" }) "F# type"
            Check.isNone (skip "tests/T.fs" "module T\n[<Fact>]\nlet m () = ()\n") "F# without"
        }
        test "a skip without a reason is a lint finding, and counted in the reports" {
            let source = "tests/T.cs", "class C {\n [TestMethod, Ignore] void A() { Run(); }\n [Test, Ignore(\"later\")] void B() { Run(); }\n [Fact] void D() { Run(); } }"
            let r = analyze [ source ]
            Check.equal (findings "skipped-without-reason" r) [ 2, 2 ] ""
            Check.stringContains (Report.render r 25) "3 tests (mstest 1, nunit 1, xunit 1), 0 parameterized, 2 skipped, 3 without an assertion." ""
            use doc = JsonDocument.Parse (Json.render r)
            let skipped =
                doc.RootElement.GetProperty("tests").GetProperty("cases").EnumerateArray ()
                |> Seq.map (fun c ->
                    match c.GetProperty "skipped" with
                    | s when s.ValueKind = JsonValueKind.Null -> "not skipped"
                    | s -> match s.GetProperty "reason" with r when r.ValueKind = JsonValueKind.Null -> "no reason" | r -> r.GetString ())
                |> List.ofSeq
            Check.equal skipped [ "no reason"; "later"; "not skipped" ] ""
            let fs = "tests/T.fs", "module T\n[<Test>]\n[<Explicit>]\nlet m () = run ()\n"
            Check.equal (findings "skipped-without-reason" (analyze [ fs ])) [ 2, 1 ] "F#"
        }
        test "timeouts given as literals are recorded" {
            let timeout path source = (only path source).TimeoutMs
            Check.equal (timeout "tests/T.cs" "class C { [Fact(Timeout = 1000)] void M() { } }") (Some 1000) "xUnit"
            Check.equal (timeout "tests/T.cs" "class C { [Test, Timeout(500)] void M() { } }") (Some 500) "NUnit or MSTest"
            Check.equal (timeout "tests/T.cs" "class C { [Test, MaxTime(200)] void M() { } }") (Some 200) "NUnit MaxTime"
            Check.isNone (timeout "tests/T.cs" "class C { [TestMethod, Timeout(TestTimeout.Infinite)] void M() { } }") "not a literal"
            Check.isNone (timeout "tests/T.cs" "class C { [Fact] void M() { } }") "none given"
            Check.equal (timeout "tests/T.vb" "Class C\n<TestMethod, Timeout(250)>\nSub M()\nEnd Sub\nEnd Class\n") (Some 250) "VB"
            Check.equal (timeout "tests/T.fs" "module T\n[<Fact(Timeout = 30)>]\nlet m () = ()\n") (Some 30) "F#"
            use doc = JsonDocument.Parse (Json.render (analyze [ "tests/T.cs", "class C { [Fact(Timeout = 1000)] void M() { } [Fact] void N() { } }" ]))
            let ms = doc.RootElement.GetProperty("tests").GetProperty("cases").EnumerateArray () |> Seq.map (fun c -> c.GetProperty("timeout_ms").GetRawText ()) |> List.ofSeq
            Check.equal ms [ "1000"; "null" ] ""
        }
        test "an empty test is flagged instead of having no assertion" {
            let rules path source = (analyze [ path, source ]).Lints |> List.filter (fun l -> l.Rule = "empty-test" || l.Rule = "test-without-assertion") |> List.map (fun l -> l.Rule, l.Line)
            Check.equal (rules "tests/T.cs" "class C {\n [Fact] void A() { }\n [Fact] void B() { Run(); }\n [Fact] void D() => Run(); }")
                [ "empty-test", 2; "test-without-assertion", 3; "test-without-assertion", 4 ] "an expression body isn't empty"
            Check.equal (rules "tests/T.vb" "Class C\n<Fact>\nSub A()\nEnd Sub\n<Fact>\nSub B()\nRun()\nEnd Sub\nEnd Class\n") [ "empty-test", 2; "test-without-assertion", 5 ] "VB"
            Check.equal (rules "tests/T.fs" "module T\n[<Fact>]\nlet a () = ()\n[<Fact>]\nlet b () = run ()\n") [ "empty-test", 2; "test-without-assertion", 4 ] "F#"
        }
        test "sleeping in a test is flagged" {
            let cs = "class C { [Fact] async Task M() {\n Thread.Sleep(10);\n await Task.Delay(10);\n Task.Delay(10).Wait();\n var t = Task.Delay(10);\n Assert.True(t != null); } }"
            Check.equal (flagged "sleep-in-test" "tests/T.cs" cs) [ 2, 2; 3, 2; 4, 2 ] "a delay nobody waits for doesn't sleep"
            let vb = "Class C\n<Fact>\nAsync Function M() As Task\nSystem.Threading.Thread.Sleep(10)\nAwait Task.Delay(10)\nEnd Function\nEnd Class\n"
            Check.equal (flagged "sleep-in-test" "tests/T.vb" vb) [ 4, 1; 5, 1 ] ""
            let fs = "module T\n[<Fact>]\nlet m () =\n    Thread.Sleep 10\n    async { do! Async.Sleep 10 } |> Async.RunSynchronously\n    Assert.True ok\n"
            Check.equal (flagged "sleep-in-test" "tests/T.fs" fs) [ 4, 5; 5, 13 ] "at the do! that awaits it"
            Check.isEmpty (flagged "sleep-in-test" "tests/T.cs" "class C { [Fact] void M() { Assert.True(Wait(10)); } }") ""
        }
        test "calls in a local function count only when the test calls it" {
            let cs = "class C {\n [Fact] void M() { void Never() { Assert.True(false); Thread.Sleep(1); } }\n [Fact] void N() { void Check(int x) { Assert.Equal(x, 1); } Check(2); }\n [Fact] void P() { Assert.All(xs, x => Assert.True(x)); } }"
            let r = analyze [ "tests/T.cs", cs ]
            Check.equal (findings "test-without-assertion" r) [ 2, 2 ] "Never never runs"
            Check.isEmpty (findings "sleep-in-test" r) ""
            Check.equal (findings "assert-argument-order" r) [ 3, 40 ] "Check runs"
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ []; [ "Assert.Equal(x, 1)" ]; [ "Assert.All(xs, x => Assert.True(x))" ] ] "a lambda's calls count"
            let fs = "module T\n[<Fact>]\nlet m () =\n    let never x = Assert.True x\n    run ()\n[<Fact>]\nlet n () =\n    let check x = Assert.Equal(x, 1)\n    [ 1; 2 ] |> List.iter check\n"
            let r = analyze [ "tests/T.fs", fs ]
            Check.equal (findings "test-without-assertion" r) [ 2, 1 ] "F# helpers too"
            Check.equal (findings "assert-argument-order" r) [ 8, 19 ] ""
        }
        test "a local function called by its escaped name runs" {
            let r = analyze [ "tests/T.cs", "class C {\n [Fact] void M() { void @Check() { Assert.True(\"Check\" == s); } @Check(); }\n [Fact] void N() { void Check() { Assert.True(x); } Run(\"Check\"); } }" ]
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ [ "Assert.True(\"Check\" == s)" ]; [] ] "a string naming it doesn't call it"
            Check.equal (findings "test-without-assertion" r) [ 3, 2 ] ""
        }
        test "an F# delay is flagged only when waited on" {
            let fs = "module T\n[<Fact>]\nlet m () =\n    Task.Delay 1000 |> ignore\n    let t = Task.Delay 10\n    task { do! Task.Delay 10 } |> ignore\n    async { let! _ = Task.Delay 10 |> Async.AwaitTask in () } |> Async.RunSynchronously\n    Task.Delay(10).Wait()\n    Task.Delay 10 |> Async.AwaitTask |> Async.RunSynchronously\n    Assert.True ok\n"
            Check.equal (flagged "sleep-in-test" "tests/T.fs" fs) [ 6, 12; 7, 13; 8, 5; 9, 5 ] ""
        }
        test "the new findings take configured levels and ignore markers, and SARIF lists their rules" {
            let source = "tests/T.cs", "class C {\n // dotnet-metrics:ignore empty-test\n [Fact] void A() { }\n [Fact] void B() { Assert.Equal(x, 1); Thread.Sleep(1); } }"
            let r = analyze [ source ]
            Check.isEmpty (findings "empty-test" r) "the marker covers it"
            Check.equal (r.Lints |> List.filter (fun l -> l.Rule = "assert-argument-order") |> List.map _.Level) [ "warning" ] ""
            let quiet = Core.analyzeFiles [ source ] { Core.defaultOptions with Linters = Map [ "assert-argument-order", "off"; "sleep-in-test", "error" ] }
            Check.isEmpty (findings "assert-argument-order" quiet) "turned off"
            Check.equal (quiet.Lints |> List.filter (fun l -> l.Rule = "sleep-in-test") |> List.map _.Level) [ "error" ] "raised"
            let sarif = Sarif.render r
            for rule in [ "assert-argument-order"; "vacuous-assertion"; "empty-test"; "skipped-without-reason"; "sleep-in-test" ] do
                Check.stringContains sarif $"\"id\": \"{rule}\"" rule
        }
    ]

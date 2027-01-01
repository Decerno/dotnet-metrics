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
            let fs = "module T\n[<Fact>]\nlet m () =\n    true |> Assert.True\n"
            let r = analyze [ "tests/T.fs", fs ]
            Check.equal (findings "vacuous-assertion" r) [ 4, 5 ] ""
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
        test "a constant after what is checked doesn't make an assertion vacuous" {
            let source call = $"class C {{ [Fact] void M() {{\n {call} }} }}"
            for call in [ "Assert.IsTrue(ok, \"x {0}\", true);"; "ConfigAssert.IsTrue(settings, \"Feature\", true);"; "TextAssert.IsTrue(ok, ignoreCase: true);" ] do
                Check.isEmpty (flagged "vacuous-assertion" "tests/T.cs" (source call)) call
                Check.equal (only "tests/T.cs" (source call)).Assertions [ call.TrimEnd ';' ] call
            Check.equal (flagged "vacuous-assertion" "tests/T.cs" (source "Assert.IsTrue(true, message);")) [ 2, 2 ] "first"
        }
        test "a constant makes an assertion vacuous whether the message comes first or last" {
            let source call = $"module T\n[<Fact>]\nlet m () =\n    {call}\n"
            for call in [ "Expect.isTrue true \"m\""; "Expect.isTrue \"m\" true"; "true |> Expect.isTrue \"m\""; "Expect.isFalse \"m\" false"; "MyAssert.IsTrue true" ] do
                Check.equal (flagged "vacuous-assertion" "tests/T.fs" (source call)) [ 4, 5 ] call
                Check.isEmpty (only "tests/T.fs" (source call)).Assertions call
            for call in [ "Expect.isTrue ok \"true\""; "Expect.isTrue false \"m\""; "Expect.equal ok true \"m\""; "options.IsTrue true" ] do
                Check.isEmpty (flagged "vacuous-assertion" "tests/T.fs" (source call)) call
        }
        test "vacuous assertions are those the configured patterns match" {
            let source = "tests/T.fs", "module T\n[<Fact>]\nlet m () =\n    Check.isTrue true\n    Assert.True true\n"
            let found patterns = findings "vacuous-assertion" (Core.analyzeFiles [ source ] { Core.defaultOptions with AssertionPatterns = patterns })
            Check.equal (found None) [ 5, 5 ] "default"
            Check.equal (found (Some [ "Check.*" ])) [ 4, 5 ] "configured"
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
            let rules path source = (analyze [ path, source ]).Lints |> List.filter (fun l -> l.Rule.Key = "empty-test" || l.Rule.Key = "test-without-assertion") |> List.map (fun l -> l.Rule.Key, l.Line)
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
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ []; [ "Assert.Equal(x, 1)" ]; [ "Assert.All(xs, x => Assert.True(x))" ] ] "a lambda's calls count"
            let fs = "module T\n[<Fact>]\nlet m () =\n    let never x = Assert.True x\n    run ()\n[<Fact>]\nlet n () =\n    let check x = Assert.Equal(x, 1)\n    [ 1; 2 ] |> List.iter check\n"
            let r = analyze [ "tests/T.fs", fs ]
            Check.equal (findings "test-without-assertion" r) [ 2, 1 ] "F# helpers too"
            Check.equal (r.Tests.Cases |> List.map _.Assertions) [ []; [ "Assert.Equal(x, 1)" ] ] "List.iter calls check"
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
            let source = "tests/T.cs", "class C {\n // dotnet-metrics:ignore empty-test\n [Fact] void A() { }\n [Fact] void B() { Assert.True(true); Thread.Sleep(1); } }"
            let r = analyze [ source ]
            Check.isEmpty (findings "empty-test" r) "the marker covers it"
            Check.equal (r.Lints |> List.filter (fun l -> l.Rule.Key = "vacuous-assertion") |> List.map _.Level.Key) [ "warning" ] ""
            let quiet = Core.analyzeFiles [ source ] { Core.defaultOptions with Linters = Map [ LintRule.VacuousAssertion, LintLevel.Off; LintRule.SleepInTest, LintLevel.Error ] }
            Check.isEmpty (findings "vacuous-assertion" quiet) "turned off"
            Check.equal (quiet.Lints |> List.filter (fun l -> l.Rule.Key = "sleep-in-test") |> List.map _.Level.Key) [ "error" ] "raised"
            let sarif = Sarif.render r
            for rule in [ "vacuous-assertion"; "empty-test"; "skipped-without-reason"; "sleep-in-test" ] do
                Check.stringContains sarif $"\"id\": \"{rule}\"" rule
        }
    ]

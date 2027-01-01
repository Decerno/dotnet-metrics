module DotnetMetrics.Tests.InventoryTests

open System.Text.Json
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private analyze files = Core.analyzeFiles files Core.defaultOptions

let private production =
    "src/Order.cs",
    """namespace Shop;
public class Order
{
    public string Status { get; private set; } = "new";
    public void Cancel() { Status = Mark("cancelled"); }
    private string Mark(string s) => s.ToUpper();
    public decimal Total(decimal net) => net * 1.25m;
    public void Archive() { }
}
"""

let private csharpTests =
    "tests/OrderTests.cs",
    """using Xunit;
namespace Shop.Tests;
[Trait("Area", "Orders")]
public class OrderTests
{
    [Fact]
    public void Cancel_SetsStatus()
    {
        var order = Make();
        order.Cancel();
        Assert.Equal("CANCELLED", order.Status);
    }

    [Theory, InlineData(10), Trait("Speed", "Fast")]
    public void Total_AddsTax(decimal net) => new Order().Total(net).Should().Be(Calc(net));

    [Fact]
    public void Smoke() { Make(); }

    public class Nested<T> { [Fact] public void Inner() { Assert.True(Assert.Equals(1, 1)); } }

    private static Order Make() => new Order();
    private static decimal Calc(decimal n) => n;
}
"""

let private parsed (text: string) = (analyze [ "tests/Facts.cs", text ]).Tests.Cases

let private only text =
    match parsed text with
    | [ c ] -> c
    | cs -> failwithf "expected one test, got %A" (cs |> List.map _.Id)

let private trx (results: (string * string * string * string) list) =
    // (class, method with any data row arguments, outcome, start time)
    results
    |> List.mapi (fun i (cls, name, outcome, start) ->
        { Class = cls; Method = name; Name = None; Outcome = outcome; Duration = $"00:00:00.0{i + 1}00"; Start = start })
    |> runFile

[<Tests>]
let tests =
    testList "inventory" [
        // cases ported from the testsim plugin's tests
        test "ids follow block and file-scoped namespaces, nested types and generic arity" {
            Check.equal (parsed "namespace A { namespace B { class Outer { class Inner<T> { [Fact] void Nested() {} } [Fact] void Plain() {} } } }" |> List.map _.Id)
                [ "A.B.Outer+Inner`1.Nested"; "A.B.Outer.Plain" ] ""
            Check.equal (parsed "namespace A.B;\nclass C { [Xunit.FactAttribute] void M() {} }" |> List.map _.Id) [ "A.B.C.M" ] "a qualified attribute with its suffix"
            Check.equal (parsed "class C { [Test] void M() {} void Helper() {} }" |> List.map _.Id) [ "C.M" ] "a helper isn't a test"
        }
        test "escaped identifiers name a test by their value, as runners do" {
            Check.equal (parsed "namespace @event.@class { class @class { [Fact] void @event() {} } }" |> List.map _.Id) [ "event.class.class.event" ] "C#"
            let vb = "Namespace [Sub].N\nClass [Class]\n<Fact>\nSub [Sub]()\nEnd Sub\nEnd Class\nEnd Namespace\n"
            Check.equal ((analyze [ "tests/T.vb", vb ]).Tests.Cases |> List.map _.Id) [ "Sub.N.Class.Sub" ] "VB"
        }
        test "each test attribute names its framework" {
            let frameworkOf attribute = (only $"class C {{ [{attribute}] void M() {{}} }}").Framework
            Check.equal ([ "Fact"; "Theory"; "Test"; "TestCase(1)"; "TestCaseSource(\"s\")"; "TestMethod"; "DataTestMethod" ] |> List.map frameworkOf)
                ([ "xunit"; "xunit"; "nunit"; "nunit"; "nunit"; "mstest"; "mstest" ] |> List.map Some) ""
        }
        test "the source starts at the attributes and its hash ignores line endings" {
            let lf = only "class C\n{\n    // note\n    [Theory]\n    [InlineData(1)]\n    void M(int a) { }\n}"
            let crlf = only "class C\r\n{\r\n    // note\r\n    [Theory]\r\n    [InlineData(1)]\r\n    void M(int a) { }\r\n}"
            Check.equal (lf.Source, lf.Place.Line, lf.Parameterized) ("[Theory]\n    [InlineData(1)]\n    void M(int a) { }", 4, true) ""
            Check.equal crlf.SourceHash lf.SourceHash "CRLF and LF hash alike"
            Check.isFalse (only "class C { [Fact] void M() {} }").Parameterized ""
        }
        test "traits come from the method and its containing types, once each" {
            let c = only "[Trait(\"Area\", \"Orders\")] [Category(\"Slow\")] class C { [TestCategory(\"Db\")] [Trait(\"Area\", \"Orders\")] [Fact] void M() {} }"
            Check.equal c.Traits [ "Area=Orders"; "Category=Db"; "Category=Slow" ] ""
        }
        test "each assertion is its whole call chain, without nested ones" {
            let c =
                only
                    """class C { [Fact] async Task M() {
                         var x = Calc(1);
                         Assert.Equal(2,
                             Calc(1));
                         x.Should().Be(2).And.BePositive();
                         sub.Received(1).Send(m);
                         mock.Verify(r => r.Save(), Times.Once);
                         Assert.All(xs, v => Assert.True(v));
                         await Assert.ThrowsAsync<E>(() => Run());
                         x.ShouldBe(2);
                         Helper.Should; } }"""
            Check.equal c.Assertions
                [ "Assert.Equal(2, Calc(1))"
                  "x.Should().Be(2).And.BePositive()"
                  "sub.Received(1).Send(m)"
                  "mock.Verify(r => r.Save(), Times.Once)"
                  "Assert.All(xs, v => Assert.True(v))"
                  "await Assert.ThrowsAsync<E>(() => Run())"
                  "x.ShouldBe(2)" ] ""
        }
        test "assertions in expression bodies count, attributes hold none" {
            Check.equal (only "class C { [Fact] [Assert.Skip(\"x\")] void M() => Assert.True(Ok()); }").Assertions [ "Assert.True(Ok())" ] ""
            Check.isEmpty (only "class C { [Fact] void M() { Run(); } }").Assertions ""
        }
        test "configured assertion patterns replace the defaults" {
            let r = Core.analyzeFiles [ "tests/Facts.cs", "class C { [Fact] void M() { CheckThat(x); Assert.True(x); } }" ] { Core.defaultOptions with AssertionPatterns = Some [ "Check*" ] }
            Check.equal (r.Tests.Cases |> List.collect _.Assertions) [ "CheckThat(x)" ] ""
        }
        test "C# tests carry their runner name, traits, framework and assertions" {
            let r = analyze [ production; csharpTests ]
            Check.equal (r.Tests.Cases |> List.map _.Id)
                [ "Shop.Tests.OrderTests+Nested`1.Inner"; "Shop.Tests.OrderTests.Cancel_SetsStatus"; "Shop.Tests.OrderTests.Smoke"; "Shop.Tests.OrderTests.Total_AddsTax" ]
                "nested types join with +, generic ones carry their arity, helpers aren't tests"
            let total = caseNamed r "Shop.Tests.OrderTests.Total_AddsTax"
            Check.equal (total.Framework, total.Traits, total.Parameterized) (Some "xunit", [ "Area=Orders"; "Speed=Fast" ], true) "traits from the method and its class"
            Check.equal total.Assertions [ "new Order().Total(net).Should().Be(Calc(net))" ] "the whole chain around a Should call"
            Check.equal (caseNamed r "Shop.Tests.OrderTests+Nested`1.Inner").Assertions [ "Assert.True(Assert.Equals(1, 1))" ] "an assertion inside another is part of it"
        }
        test "a source hash changes with the test's text and only then" {
            let hash files = (caseNamed (analyze files) "Shop.Tests.OrderTests.Smoke").SourceHash
            let path, text = csharpTests
            Check.equal (hash [ csharpTests ]) (hash [ path, text.Replace ("Total_AddsTax", "Total_IsTaxed") ]) "another test changed"
            Check.isTrue (hash [ csharpTests ] <> hash [ path, text.Replace ("{ Make(); }", "{ Make(); Make(); }") ]) "this one changed"
        }
        test "a test without assertions is a lint finding an ignore marker can leave out" {
            let rules (r: AnalysisResult) = r.Lints |> List.filter (fun l -> l.Rule.Key = "test-without-assertion") |> List.map (fun l -> l.Path, l.Line)
            Check.equal (rules (analyze [ csharpTests ])) [ "tests/OrderTests.cs", 17 ] "Smoke"
            let path, text = csharpTests
            let ignored = text.Replace ("    [Fact]\n    public void Smoke", "    // dotnet-metrics:ignore test-without-assertion\n    [Fact]\n    public void Smoke")
            Check.isEmpty (rules (analyze [ path, ignored ])) "the marker covers it"
            let off = Core.analyzeFiles [ csharpTests ] { Core.defaultOptions with Linters = Map [ LintRule.TestWithoutAssertion, LintLevel.Off ] }
            Check.isEmpty (rules off) "turned off"
        }
        test "the assertion patterns come from the config when it sets them" {
            let source = "tests/T.cs", "public class T { [Fact] public void A() { Check.Same(1, 1); } }"
            Check.equal (caseNamed (analyze [ source ]) "T.A").Assertions [] "Check isn't a default"
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with AssertionPatterns = Some [ "Check.*" ] }
            Check.equal (caseNamed r "T.A").Assertions [ "Check.Same(1, 1)" ] "named in the config"
            use doc = JsonDocument.Parse """{ "assertionPatterns": "Check.*" }"""
            Check.isTrue (Config.validate doc.RootElement |> Result.isError) "a pattern list, not a string"
        }
        test "F# tests are named as runners name them, modules and types joined by +" {
            let source =
                "tests/Fs.fs",
                """namespace Shop.Tests
open Xunit
module Orders =
    type Group () =
        [<Fact>]
        [<Trait("Kind", "Fast")>]
        member _.``total is taxed`` () =
            Order().Total 10m |> should equal 12.5m
    [<Property>]
    let ``cancel works`` (n: int) =
        test <@ n = n @>
"""
            let r = analyze [ source ]
            Check.equal (r.Tests.Cases |> List.map _.Id) [ "Shop.Tests.Orders+Group.total is taxed"; "Shop.Tests.Orders.cancel works" ] ""
            let taxed = caseNamed r "Shop.Tests.Orders+Group.total is taxed"
            Check.equal (taxed.Traits, taxed.Assertions) ([ "Kind=Fast" ], [ "Order().Total 10m |> should equal 12.5m" ]) "a pipeline into should is one assertion"
            let cancel = caseNamed r "Shop.Tests.Orders.cancel works"
            Check.equal (cancel.Framework, cancel.Parameterized, cancel.Assertions) (Some "xunit", true, [ "test <@ n = n @>" ]) "Property takes its framework from the imports"
        }
        test "F# top-level modules split into namespace and type" {
            let r = analyze [ "tests/M.fs", "module Shop.Tests.M\n\n[<Test>]\nlet ``it works`` () = Assert.Pass ()\n" ]
            Check.equal (r.Tests.Cases |> List.map (fun c -> c.Id, c.Framework)) [ "Shop.Tests.M.it works", Some "nunit" ] ""
        }
        test "VB tests read their namespace, category and assertions whatever the case" {
            let source =
                "tests/VbTests.vb",
                """Namespace Shop.Tests
    <Category("Slow")>
    Public Class VbTests
        <TestMethod>
        Public Sub Cancels()
            assert.areEqual(1, 1)
        End Sub
    End Class
End Namespace
"""
            let c = caseNamed (analyze [ source ]) "Shop.Tests.VbTests.Cancels"
            Check.equal (c.Framework, c.Traits, c.Assertions) (Some "mstest", [ "Category=Slow" ], [ "assert.areEqual(1, 1)" ]) ""
        }
        test "a test refers to the production code it calls, itself or through helpers in its file" {
            let r = analyze [ production; csharpTests ]
            let refers id = (caseNamed r id).Refers |> List.map _.Name
            Check.equal (refers "Shop.Tests.OrderTests.Cancel_SetsStatus") [ "Order.Cancel" ] "through Make, which names no production function"
            Check.equal (refers "Shop.Tests.OrderTests.Total_AddsTax") [ "Order.Total" ] "Calc is a test helper"
            Check.equal (r.Tests.Unreached |> List.map _.Name) [ "Order.Archive" ] "Mark is reached through Cancel"
        }
        test "two tests on one line keep their own links and lint findings" {
            let r = analyze [ production; "tests/OneLine.cs", "public class OneLine { [Fact] public void A() { new Order().Cancel(); Assert.True(done); } [Fact] public void B() { new Order().Total(1m); } }" ]
            Check.equal ((caseNamed r "OneLine.A").Refers |> List.map _.Name, (caseNamed r "OneLine.B").Refers |> List.map _.Name) ([ "Order.Cancel" ], [ "Order.Total" ]) ""
            Check.equal (r.Lints |> List.filter (fun l -> l.Rule.Key = "test-without-assertion") |> List.map (fun l -> l.Line, l.Column)) [ 1, 92 ] "B only"
        }
        test "a test reaches code through helpers in other test files" {
            let builder = "src/Builder.cs", "public class Builder { public Builder Build() { return this; } public void Ship() { } }"
            let testBase = "tests/TestBase.cs", "public abstract class TestBase { protected Builder Make() => new Builder().Build(); }"
            let t = "tests/T.cs", "public class T : TestBase { [Fact] public void A() { Make().Ship(); Assert.True(true); } }"
            let r = analyze [ builder; testBase; t ]
            Check.equal ((caseNamed r "T.A").Refers |> List.map _.Name) [ "Builder.Build"; "Builder.Ship" ] "through the base class"
            Check.isEmpty r.Tests.Unreached "Build is reached through Make"
        }
        test "what code calls without naming it is never unreached" {
            let money =
                "src/Money.cs",
                "public class Money { public static Money operator +(Money a, Money b) => a; public override string ToString() => \"m\"; ~Money() { } public void Unused() { } }"
            let t = "tests/T.cs", "public class T { [Fact] public void A() { Assert.True(true); } }"
            Check.equal ((analyze [ money; t ]).Tests.Unreached |> List.map _.Name) [ "Money.Unused" ] ""
        }
        test "what code calls without naming it reaches what it calls" {
            let money =
                "src/Money.cs",
                "public class Money { public static Money operator +(Money a, Money b) => Add(a, b); private static Money Add(Money a, Money b) => a; }"
            let ledger = "src/Ledger.cs", "public class Ledger { ~Ledger() { Flush(); } private void Flush() { } }"
            let t = "tests/T.cs", "public class T { [Fact] public void A() { var m = new Money(); Assert.NotNull(m + m); } }"
            Check.equal ((analyze [ money; ledger; t ]).Tests.Unreached |> List.map _.Name) [ "Ledger.Flush" ] "no test names Ledger"
        }
        test "setup and teardown reach what they call, and a test refers to what its own type's do" {
            let service =
                "src/Service.cs",
                "public class Service { public void Initialize() { } public void Close() { } public void Reset() { } public void Load() { } public void Seed() { } public void Run() { } public void Unused() { } }"
            let xunit =
                "tests/X.cs",
                "public class X : IDisposable { private readonly Service s = new Service(); public X() { s.Initialize(); } public void Dispose() { s.Close(); } [Fact] public void A() { s.Run(); Assert.True(true); } }"
            let nunitBase = "tests/Base.cs", "public abstract class Base { [SetUp] public void Before() { new Service().Reset(); } }"
            let mstest =
                "tests/M.vb",
                "<TestClass>\nPublic Class M\n    <TestInitialize>\n    Public Sub Before()\n        Dim s = New Service()\n        s.Load()\n    End Sub\n    <TestMethod>\n    Public Sub A()\n        Assert.IsTrue(True)\n    End Sub\nEnd Class\n"
            let fsharp = "tests/F.fs", "module F\ntype F() =\n    [<OneTimeSetUp>]\n    member _.Before () = Service().Seed()\n    [<Test>]\n    member _.A () = Assert.Pass ()\n"
            let r = analyze [ service; xunit; nunitBase; mstest; fsharp ]
            Check.equal (r.Tests.Unreached |> List.map _.Name) [ "Service.Unused" ] ""
            Check.equal ((caseNamed r "X.A").Refers |> List.map _.Name) [ "Service.Initialize"; "Service.Close"; "Service.Run" ] "its constructor and Dispose run around it"
            Check.equal ((caseNamed r "M.A").Refers |> List.map _.Name) [ "Service.Load" ] ""
        }
        test "constructors and indexers no reference spells reach what they call once their type is named" {
            let repo = "src/Repo.vb", "Public Class Repo\n    Public Sub New()\n        Open()\n    End Sub\n    Private Sub Open()\n    End Sub\n    Default Public ReadOnly Property Item(i As Integer) As Integer\n        Get\n            Return Peek(i)\n        End Get\n    End Property\n    Private Function Peek(i As Integer) As Integer\n        Return i\n    End Function\n    Public Sub Unused()\n    End Sub\nEnd Class\n"
            let grid = "src/Grid.cs", "public class Grid { public int this[int i] => Cell(i); private int Cell(int i) => i; public void Unused() { } }"
            let pool =
                "src/Pool.fs",
                "namespace P\ntype Pool(n: int) =\n    new () = Pool(Pool.Default ())\n    static member Default () = 1\n    member _.Item with get (i: int) = Pool.Cell i\n    static member Cell (i: int) = i\n    member _.Unused () = n\n"
            let t = "tests/T.cs", "public class T { [Fact] public void A() { var r = new Repo(); Assert.Equal(0, new Grid()[0] + new Pool()[0]); } }"
            Check.equal ((analyze [ repo; grid; pool; t ]).Tests.Unreached |> List.map _.Name) [ "Grid.Unused"; "Pool.Unused"; "Repo.Unused" ] ""
            let none = "tests/T.cs", "public class T { [Fact] public void A() { Assert.True(true); } }"
            Check.equal ((analyze [ repo; grid; pool; none ]).Tests.Unreached |> List.map _.Name) [ "Grid.Cell"; "Grid.Unused"; "Pool.Default"; "Pool.Cell"; "Pool.Unused"; "Repo.Open"; "Repo.Peek"; "Repo.Unused" ] "no test names their types"
        }
        test "a test's own name refers to nothing" {
            let worker = "src/Worker.cs", "public class Worker { public void Cancel() { } }"
            let r = analyze [ worker; "tests/T.cs", "public class T { [Test] public void Cancel() { Assert.Pass(); } }" ]
            Check.isEmpty (caseNamed r "T.Cancel").Refers "named alike, calls nothing"
            Check.equal (r.Tests.Unreached |> List.map _.Name) [ "Worker.Cancel" ] ""
        }
        test "calls through a capitalized property reach the code they could call" {
            let worker = "src/Worker.cs", "public class Worker { public void Execute() { } }"
            let t = "tests/T.cs", "public class T { private Worker WorkerUnderTest { get; } = new Worker(); [Test] public void Runs() { WorkerUnderTest.Execute(); Assert.Pass(); } }"
            Check.isEmpty (analyze [ worker; t ]).Tests.Unreached ""
        }
        test "F# test ids carry the arity of generic types" {
            let source = "tests/G.fs", "namespace Checks\nopen NUnit.Framework\ntype Verify<'T>() =\n    [<Test>]\n    member _.Generic () = Assert.Pass ()\n"
            Check.equal ((analyze [ source ]).Tests.Cases |> List.map _.Id) [ "Checks.Verify`1.Generic" ] ""
        }
        test "an F# assertion piped into ignore leaves the pipe out" {
            let c = (analyze [ "tests/F.fs", "module F\n[<Fact>]\nlet ``chain`` () =\n    (1).Should().Be(1) |> ignore\n" ]).Tests.Cases.Head
            Check.equal c.Assertions [ "(1).Should().Be(1)" ] ""
        }
        test "tests that read alike are paired however many share their words" {
            let group (g: string) =
                let spins = String.replicate 20 ("w." + g + "Spin(); ")
                [ for i in 0 .. 100 -> $"    [Fact] public void {g}_{i}() {{ var w = new {g}Widget(); {spins}Assert.{g}Equal(w.{g}State); }}\n" ] |> String.concat ""
            let r = analyze [ "tests/Many.cs", "public class Many\n{\n" + group "Alpha" + group "Beta" + "}\n" ]
            let within (g: string) = r.Tests.Similar |> List.exists (fun s -> s.A.Id.StartsWith ("Many." + g) && s.B.Id.StartsWith ("Many." + g))
            Check.isTrue (within "Alpha" && within "Beta") "101 tests in each group share all their words but the number"
        }
        test "extra test attributes mark tests" {
            let source = "tests/S.cs", "public class S { [SkippableFact] public void A() { Assert.True(true); } }"
            Check.isEmpty (analyze [ source ]).Tests.Cases "not a test by default"
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with ExtraTestAttributes = [ "SkippableFactAttribute" ] }
            Check.equal (r.Tests.Cases |> List.map _.Id) [ "S.A" ] "named in the config, with or without its suffix"
            use doc = JsonDocument.Parse """{ "extraTestAttributes": ["SkippableFact"], "trxFolder": "TestResults" }"""
            Check.isTrue (Config.validate doc.RootElement |> Result.isOk) ""
            use bad = JsonDocument.Parse """{ "trxFolder": ["TestResults"] }"""
            Check.isTrue (Config.validate bad.RootElement |> Result.isError) "a folder, not a list"
        }
        test "test runs give each test its runs, failures and median duration" {
            let source = "tests/T.cs", "namespace N; public class T { [Theory] public void Rows(int a) { Assert.True(true); } [Fact] public void Plain() { Assert.True(true); } }"
            let run1 = trx [ "N.T", "Rows(a: 1)", "Passed", "2026-04-01T10:00:00Z"; "N.T", "Rows(a: 2)", "Failed", "2026-04-01T10:00:01Z"; "N.T", "Plain", "Passed", "2026-04-01T10:00:02Z" ]
            let run2 = trx [ "N.T", "Rows(a: 1)", "Passed", "2026-04-02T10:00:00Z"; "Gone.Old", "Removed", "Failed", "2026-04-02T10:00:00Z" ]
            let r = withRuns [ source ] [ "a.trx", run1; "b.trx", run2; "bad.trx", "<not xml" ]
            let rows = (caseNamed r "N.T.Rows").History.Value
            Check.equal (rows.Runs, rows.Failures, rows.LastFailure) (2, 1, Some "2026-04-01") "data rows fold into one result a run"
            Check.equal (caseNamed r "N.T.Plain").History.Value.Runs 1 ""
            Check.equal r.Tests.Runs 2 "two files read"
            Check.equal (r.Errors |> List.map _.Path) [ "bad.trx" ] "an unreadable file is reported, not fatal"
            Check.stringContains (Report.render r 25) "Of 2 test runs read, 2 of the tests ran and 1 failed at least once." ""
        }
        test "test history counts failed runs and keeps the latest UTC day" {
            Check.isNone (TestHistory.OfRuns []) "no runs"
            let latest = System.DateOnly (2026, 4, 2)
            let runs =
                [ { DurationMs = 4.0; FailedOn = Some latest }
                  { DurationMs = 1.0; FailedOn = None }
                  { DurationMs = 3.0; FailedOn = Some (latest.AddDays -1) }
                  { DurationMs = 2.0; FailedOn = None } ]
            let h = TestHistory.OfRuns runs |> Option.get
            Check.equal (h.Runs, h.Failures, h.LastFailure, h.MedianDurationMs) (4, 2, Some "2026-04-02", 2.5) ""
        }
        test "C# and VB keep parameterization independent of pending status" {
            let r =
                analyze
                    [ "tests/T.cs", "class C { [Theory(Skip = \"later\")] void M(int n) { } }"
                      "tests/T.vb", "Class V\n<Theory(Skip:=\"later\")>\nSub M(n As Integer)\nEnd Sub\nEnd Class" ]
            let kinds = r.Tests.Cases |> List.map (fun c -> c.Language, c.Kind, c.Status)
            let pending = TestStatus.Pending { Reason = Some "later" }
            Check.equal kinds [ SourceLanguage.CSharp, TestKind.Parameterized, pending; SourceLanguage.VisualBasic, TestKind.Parameterized, pending ] ""
        }
        test "a VB test's history is found without the root namespace" {
            let runs = List.replicate 3 { DurationMs = 1.0; FailedOn = None }
            let histories = Map [ "Root.Shop.T.A", TestHistory.OfRuns runs |> Option.get ]
            Check.equal (Trx.lookup SourceLanguage.VisualBasic histories "Shop.T.A" |> Option.map _.Runs) (Some 3) ""
            Check.isNone (Trx.lookup SourceLanguage.VisualBasic histories "T.B") ""
            Check.isNone (Trx.lookup SourceLanguage.CSharp histories "Shop.T.A") "only for VB"
        }
        test "a name several functions share reaches every one of them" {
            let other = "src/Invoice.cs", "namespace Shop;\npublic class Invoice { public void Cancel() { } }\n"
            let r = analyze [ production; other; csharpTests ]
            Check.isFalse (r.Tests.Unreached |> List.exists (fun p -> p.Name = "Invoice.Cancel")) "order.Cancel() could be either"
        }
        test "a call through an instance reaches every function of that name, whatever is nearby" {
            let a = "src/A.cs", "public class A { private B b = new B(); public void Run() { b.Execute(); this.b.Execute(); Worker.Execute(); } public B Worker => b; public void Execute() { } }"
            let b = "src/B.cs", "public class B { public void Execute() { } }"
            let t = "tests/T.cs", "public class T { [Fact] public void A() { new A().Run(); new D().Go(); Assert.True(true); } }"
            Check.isEmpty (analyze [ a; b; t ]).Tests.Unreached "B.Execute runs through b"
            let d = "src/D.cs", "public class Other { public void Save() { } } public class D : Base { public void Go() { Save(); } }"
            let bs = "src/Base.cs", "public class Base { public void Save() { } }"
            Check.isEmpty (analyze [ d; bs; t ]).Tests.Unreached "Save() in D may be its base class's, wherever that is"
        }
        test "an unqualified call reaches a base class's overload of a name its own type declares" {
            let b = "src/B.cs", "public class B { public void Save() { } }"
            let d = "src/D.cs", "public class D : B { public void Save(int n) { } public void Run() { Save(); } }"
            let t = "tests/T.cs", "public class T { [Fact] public void A() { new D().Run(); Assert.True(true); } }"
            Check.isEmpty (analyze [ b; d; t ]).Tests.Unreached "Save() may be B's, and an overload can't be told apart by name"
        }
        test "the queue says when no test reaches a function" {
            let deep = "src/Deep.cs", "namespace Shop;\npublic class Deep\n{\n    public int F(int a, int b, int c, int d, int e, int f, int g, int h) => a;\n}\n"
            let entry (r: AnalysisResult) = r.Queue |> List.find (fun e -> e.Name = "Deep.F")
            Check.contains (entry (analyze [ deep; csharpTests ])).Actions "No test reaches it: cover it before refactoring." "with tests to judge by"
            Check.isFalse ((entry (analyze [ deep ])).Actions |> List.exists (fun a -> a.StartsWith "No test")) "without tests every function would say so"
            Check.isEmpty (analyze [ deep ]).Tests.Unreached "nothing is unreached when there are no tests"
        }
        test "tests that read alike are paired, and only those" {
            let test name body = $"    [Fact] public void {name}() {{ {body} }}\n"
            let source =
                "tests/Similar.cs",
                "public class Similar\n{\n"
                + test "Cancel_SetsStatusToCancelled" "var order = new Order(); order.Cancel(); Assert.Equal(\"CANCELLED\", order.Status);"
                + test "Cancel_SetsStatus_WhenCancelled" "var order = new Order(); order.Cancel(); Assert.Equal(\"CANCELLED\", order.Status);"
                + test "Invoice_SumsLines" "var invoice = new Invoice(); invoice.Add(3); Assert.Equal(3, invoice.Sum);"
                + test "Parser_RejectsEmptyInput" "Assert.Throws<FormatException>(() => Parser.Read(\"\"));"
                + test "Clock_TicksForward" "var clock = new Clock(); clock.Tick(); Assert.True(clock.Now > 0);"
                + "}\n"
            let r = analyze [ source ]
            Check.equal (r.Tests.Similar |> List.map (fun s -> s.A.Id, s.B.Id))
                [ "Similar.Cancel_SetsStatusToCancelled", "Similar.Cancel_SetsStatus_WhenCancelled" ] ""
            Check.isGreaterThan r.Tests.Similar.Head.Similarity 0.6 "over the threshold"
            Check.equal r.Summary.SimilarTests 1 "counted in the summary"
            let strict = Core.analyzeFiles [ source ] { Core.defaultOptions with Thresholds = limit "similar-tests" "max-neighbours" 0.0 }
            Check.isEmpty strict.Tests.Similar "no neighbours kept"
        }
        testProperty "similarity lies between the threshold and 1, the first test first" <| fun (names: FsCheck.NonEmptyString list) ->
            let methods =
                names
                |> List.truncate 8
                |> List.mapi (fun i n ->
                    let words = n.Get |> String.filter System.Char.IsAsciiLetterOrDigit
                    $"    [Fact] public void T{i}() {{ Assert.Equal(\"{words}\", Run()); }}\n")
                |> String.concat ""
            let r = analyze [ "tests/P.cs", "public class P\n{\n" + methods + "}\n" ]
            r.Tests.Similar |> List.forall (fun s -> s.Similarity >= 0.6 && s.Similarity <= 1.0 + 1e-9 && s.A.Id < s.B.Id)
        test "similar-tests thresholds are checked" {
            Check.equal (Thresholds.problems (Map [ "similar-tests", Map [ "min-similarity", 1.5; "max-neighbours", 2.5 ] ]))
                [ "similar-tests.max-neighbours should be a whole number"; "similar-tests.min-similarity should be above 0 and at most 1" ] ""
        }
        test "similar-tests min-similarity of 0 is refused" {
            Check.equal (Thresholds.problems (limit "similar-tests" "min-similarity" 0.0))
                [ "similar-tests.min-similarity should be above 0 and at most 1" ] ""
            Check.equal (Thresholds.problems (limit "similar-tests" "min-similarity" 1.0)) [] "1 is allowed"
        }
        test "the JSON report lists the inventory" {
            use doc = JsonDocument.Parse (Json.render (analyze [ production; csharpTests ]))
            let root = doc.RootElement
            Check.equal (root.GetProperty("schema_version").GetInt32 ()) 3 "the shape changed"
            let cases = root.GetProperty("tests").GetProperty "cases"
            let first = cases[0]
            Check.equal (first.GetProperty("id").GetString ()) "Shop.Tests.OrderTests+Nested`1.Inner" ""
            Check.equal (first.GetProperty("source_hash").GetString().Length) 64 "SHA-256 in hex"
            let unreached = root.GetProperty("tests").GetProperty("unreached")[0]
            Check.equal (unreached.GetProperty("name").GetString ()) "Order.Archive" ""
            Check.equal (root.GetProperty("summary").GetProperty("tests").GetInt32 ()) 4 ""
        }
        test "the Markdown report has a tests section" {
            let md = Report.render (analyze [ production; csharpTests ]) 25
            Check.stringContains md "## Tests\n\n4 tests (xunit 4), 1 parameterized, 0 skipped, 1 without an assertion." ""
            Check.stringContains md "- `Order.Archive` (src/Order.cs:8-8)" ""
            Check.stringContains (Report.render (analyze [ production ]) 25) "_no tests found" ""
        }
        test "the HTML report has a tests section" {
            let html = Html.render (analyze [ production; csharpTests ]) 25
            Check.stringContains html "<section id=\"tests\"><h2>Tests</h2><p>4 tests (xunit 4)" ""
            Check.stringContains html "<h3>Not reached by tests</h3>" ""
            Check.stringContains (Html.render (analyze [ production ]) 25) "no tests found" ""
        }
    ]

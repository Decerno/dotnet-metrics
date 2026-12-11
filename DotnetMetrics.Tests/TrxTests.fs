module DotnetMetrics.Tests.TrxTests

open System.IO
open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

/// A run file as `dotnet test --logger trx` writes it: a data row's arguments
/// in UnitTest/@name, and in TestMethod/@name only as NUnit writes them.
let private trx (results: (string * string * string * string) list) =
    // (class, TestMethod name, outcome, UnitTest name)
    let tests = results |> List.mapi (fun i (cls, method, _, name) -> $"<UnitTest name=\"{name}\" id=\"{i}\"><TestMethod className=\"{cls}\" name=\"{method}\" /></UnitTest>") |> String.concat ""
    let rows = results |> List.mapi (fun i (_, _, outcome, _) -> $"<UnitTestResult testId=\"{i}\" outcome=\"{outcome}\" duration=\"00:00:00.0100000\" startTime=\"2026-04-01T10:00:00Z\" />") |> String.concat ""
    $"<TestRun xmlns=\"http://microsoft.com/schemas/VisualStudio/TeamTest/2010\"><TestDefinitions>{tests}</TestDefinitions><Results>{rows}</Results></TestRun>"

let private runsOf (r: AnalysisResult) id =
    r.Tests.Cases |> List.find (fun c -> c.Id = id) |> _.History |> Option.map _.Runs

[<Tests>]
let tests =
    testList "trx" [
        test "a run file that can't be read is listed as not analyzed" {
            use tree = new TempTree ([ "tests/T.cs", "public class T { [Fact] public void A() { Assert.True(true); } }" ])
            let results = Path.Combine (tree.Root, "TestResults")
            Directory.CreateDirectory results |> ignore
            File.CreateSymbolicLink (Path.Combine (results, "broken.trx"), Path.Combine (tree.Root, "missing.trx")) |> ignore
            let o = Program.run [ tree.Root; "--no-git"; "--trx"; results ]
            Check.equal o.Exit 0 ""
            Check.stringContains o.Out.Value "## Files not analyzed" ""
            Check.stringContains o.Out.Value "broken.trx" ""
        }
        test "a test name's own parentheses are kept and data rows still fold" {
            let source =
                "tests/T.fs",
                "module Demo.Tests\n\n[<Fact>]\nlet ``works (unit)`` () = Assert.True true\n\n[<Theory>]\nlet ``rows (data)`` (a: int) = Assert.True (a > 0)\n\n[<TestCase(1)>]\nlet ordered (a: int) = Assert.True (a > 0)\n"
            let run =
                trx [ "Demo.Tests", "works (unit)", "Passed", "Demo.Tests.works (unit)"
                      // xUnit and MSTest keep the data row out of TestMethod/@name
                      "Demo.Tests", "rows (data)", "Passed", "Demo.Tests.rows (data)(a: 1)"
                      "Demo.Tests", "rows (data)", "Failed", "Demo.Tests.rows (data)(a: 2)"
                      // NUnit doesn't
                      "Demo.Tests", "ordered(1)", "Passed", "ordered(1)"
                      "Demo.Tests", "ordered(&quot;x(y)&quot;)", "Passed", "ordered(&quot;x(y)&quot;)" ]
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with TestRuns = [ "a.trx", run; "b.trx", run ] }
            Check.equal (runsOf r "Demo.Tests.works (unit)") (Some 2) "found by its whole name"
            Check.equal (runsOf r "Demo.Tests.rows (data)") (Some 2) "rows fold into one result a run"
            Check.equal (runsOf r "Demo.Tests.ordered") (Some 2) "NUnit's arguments are left out"
        }
        test "NUnit's arguments are cut from the end, past a name's own parentheses" {
            let source =
                "tests/T.fs",
                "module Demo.Tests\n\n[<TestCase(1)>]\nlet ``rows (data)`` (a: int) = Assert.True (a > 0)\n\n[<TestCase(1)>]\nlet ``f(x)`` (a: int) = Assert.True (a > 0)\n\n[<Test>]\nlet ``works (unit)`` () = Assert.True true\n\n[<TestCase(\"unit\")>]\nlet works (a: string) = Assert.True true\n"
            let run =
                trx [ "Demo.Tests", "rows (data)(1)", "Passed", "rows (data)(1)"
                      "Demo.Tests", "rows (data)(&quot;a)&quot;)", "Failed", "rows (data)(&quot;a)&quot;)"
                      "Demo.Tests", "rows (data)('(')", "Passed", "rows (data)('(')"
                      "Demo.Tests", "f(x)(1)", "Passed", "f(x)(1)"
                      "Demo.Tests", "works (unit)", "Passed", "works (unit)" ]
            let later = trx [ "Demo.Tests", "works(&quot;unit&quot;)", "Failed", "works(&quot;unit&quot;)" ]
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with TestRuns = [ "a.trx", run; "b.trx", run; "c.trx", later ] }
            Check.equal (runsOf r "Demo.Tests.rows (data)") (Some 2) "rows fold under the name with its own parentheses"
            Check.equal (runsOf r "Demo.Tests.f(x)") (Some 2) "only the last group is the arguments"
            Check.equal (runsOf r "Demo.Tests.works (unit)") (Some 2) "a whole name wins over a shorter name's arguments"
            Check.equal (runsOf r "Demo.Tests.works") (Some 1) "the shorter name keeps its own runs"
        }
        test "only a VB test takes the history of a name that ends with its own" {
            let csharp = "tests/T.cs", "namespace Tests; public class T { [Fact] public void A() { Assert.True(true); } }"
            let vb = "tests/V.vb", "Namespace Tests\nPublic Class V\n<Fact>\nPublic Sub B()\nAssert.True(True)\nEnd Sub\nEnd Class\nEnd Namespace\n"
            let run = trx [ "Other.Tests.T", "A", "Failed", "Other.Tests.T.A"; "Root.Tests.V", "B", "Passed", "Root.Tests.V.B" ]
            let r = Core.analyzeFiles [ csharp; vb ] { Core.defaultOptions with TestRuns = [ "a.trx", run ] }
            Check.isNone (runsOf r "Tests.T.A") "another project's test"
            Check.equal (runsOf r "Tests.V.B") (Some 1) "under the root namespace"
        }
        test "a test's whole name isn't another test's data row" {
            let source =
                "tests/T.fs",
                "module Demo.Tests\n\n[<Test>]\nlet ``f(x)`` () = Assert.True true\n\n[<TestCase(1)>]\nlet f (a: int) = Assert.True (a > 0)\n"
            let run = trx [ "Demo.Tests", "f(x)", "Failed", "f(x)" ]
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with TestRuns = [ "a.trx", run ] }
            Check.equal (runsOf r "Demo.Tests.f(x)") (Some 1) "its own run"
            Check.isNone (runsOf r "Demo.Tests.f") "never ran"
        }
        test "a test that didn't execute has no run" {
            let source = "tests/T.cs", "namespace N; public class T { [Fact(Skip = \"later\")] public void Skipped() { Assert.True(true); } [Fact] public void Plain() { Assert.True(true); } }"
            let run = trx [ "N.T", "Skipped", "NotExecuted", "N.T.Skipped"; "N.T", "Plain", "Passed", "N.T.Plain" ]
            let later = trx [ "N.T", "Skipped", "Passed", "N.T.Skipped"; "N.T", "Plain", "Pending", "N.T.Plain" ]
            let r = Core.analyzeFiles [ source ] { Core.defaultOptions with TestRuns = [ "a.trx", run; "b.trx", later ] }
            Check.equal (runsOf r "N.T.Skipped") (Some 1) "skipped in one run of two"
            Check.equal (runsOf r "N.T.Plain") (Some 1) "pending in one run of two"
            Check.isNone (runsOf (Core.analyzeFiles [ source ] { Core.defaultOptions with TestRuns = [ "a.trx", run ] }) "N.T.Skipped") "never ran"
        }
    ]

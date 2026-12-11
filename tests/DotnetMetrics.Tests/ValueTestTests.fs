module DotnetMetrics.Tests.ValueTestTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private analyze files = Core.analyzeFiles files Core.defaultOptions

let private caseNamed (r: AnalysisResult) (id: string) = r.Tests.Cases |> List.find (fun c -> c.Id = id)

let private ids (r: AnalysisResult) = r.Tests.Cases |> List.map _.Id

let private lintsAt (r: AnalysisResult) rule = r.Lints |> List.filter (fun l -> l.Rule = rule) |> List.map (fun l -> l.Line, l.Column)

/// Expecto's forms, recognized or not; line numbers matter.
let private expectoSource =
    """module Shop.Tests.OrderTests

open Expecto
open Calc

let other = 1

[<Tests>]
let tests =
    testList "orders" [
        test "adds two" { Expect.equal (add 1 2) 3 "sum" }
        testCase "case form" <| fun () -> Expect.isTrue (add 1 1 = 2) "two"
        testCaseAsync "async form" <| async { Expect.equal (add 2 2) 4 "four" }
        testTask "task form" { Expect.equal (add 3 3) 6 "six" }
        ptest "pending one" { Expect.equal 1 2 "never runs" }
        testProperty "add commutes" <| fun (a: int) (b: int) -> add a b = add b a
        testList "nested" [
            test "inner" { Expect.equal (add 0 0) 0 "zero" }
            test "has.dots in.name" { Expect.equal 1 1 "dots" }
            test "fails" { Expect.equal (add 1 1) 3 "wrong" }
        ]
        testSequenced <| testList "sequenced" [ test "seq one" { () } ]
        testList "theory" [ testTheory "doubles" [ 1; 2 ] <| fun x -> Expect.equal (add x x) (2 * x) "double" ]
        testList "param" [ yield! testParam 5 [ "p one", (fun n () -> Expect.equal n 5 "five") ] ]
        testList "fixture" [ yield! testFixture (fun f () -> f 3) [ "fx one", (fun n -> Expect.equal n 3 "three") ] ]
        testList "computed" [ for i in 1 .. 2 -> test (sprintf "row %d" i) { Expect.equal i i "same" } ]
    ]

[<Tests>]
let second = test "top level single" { Expect.equal 1 1 "one" }

module Inner =
    [<Tests>]
    let third = testList "inner module" [ test "x" { () } ]
"""

let private calc = "src/Calc.fs", "module Calc\n\nlet add a b = a + b\n\nlet unused x = x\n"

let private expectoIds =
    [ "inner module.x"; "orders.add commutes"; "orders.adds two"; "orders.async form"; "orders.case form"; "orders.nested.fails"
      "orders.nested.has.dots in.name"; "orders.nested.inner"; "orders.pending one"; "orders.sequenced.seq one"; "orders.task form"
      "top level single" ]

let private trx (results: (string * string * string) list) =
    // (class, name, outcome) as YoloDev.Expecto.TestSdk writes them: the id split at its last dot
    let tests = results |> List.mapi (fun i (cls, name, _) -> $"<UnitTest id=\"{i}\"><TestMethod className=\"{cls}\" name=\"{name}\" /></UnitTest>") |> String.concat ""
    let rows = results |> List.mapi (fun i (_, _, outcome) -> $"<UnitTestResult testId=\"{i}\" outcome=\"{outcome}\" duration=\"00:00:00.0100000\" startTime=\"2026-12-07T10:00:0{i}Z\" />") |> String.concat ""
    $"<TestRun xmlns=\"http://microsoft.com/schemas/VisualStudio/TeamTest/2010\"><TestDefinitions>{tests}</TestDefinitions><Results>{rows}</Results></TestRun>"

/// A test with a body long enough to make clone windows.
let private copied file =
    $"""module {file}

open Expecto

[<Tests>]
let tests =
    testList "{file}" [
        test "totals add up" {{
            let order = Order.create "alice" [ 1; 2; 3 ]
            let total = Order.total order + Order.shipping order
            Expect.equal total (Order.expected order) "total"
            Expect.isTrue (Order.valid order && total > Order.minimum) "valid"
            let lines = Order.lines order |> List.map Line.price
            Expect.equal (List.sum lines) (Order.net order) "lines"
        }}
        test "other" {{ Expect.equal 1 1 "one" }}
    ]
"""

[<Tests>]
let tests =
    testList "value tests" [
        test "Expecto tests in [<Tests>] values are found and named as the runner names them" {
            let r = analyze [ calc; "tests/OrderTests.fs", expectoSource ]
            Check.equal (ids r) expectoIds "only literal labels in the recognized forms"
            Check.allEqual (r.Tests.Cases |> List.map _.Framework) (Some "expecto") ""
            Check.allEqual (r.Tests.Cases |> List.map _.Language) "fsharp" ""
        }
        test "Fuchu joins labels with a slash" {
            let source = expectoSource.Replace("open Expecto", "open Fuchu")
            let r = analyze [ calc; "tests/OrderTests.fs", source ]
            Check.equal (ids r) [ "inner module/x"; "orders/add commutes"; "orders/adds two"; "orders/case form"; "orders/nested/fails"
                                  "orders/nested/has.dots in.name"; "orders/nested/inner"; "top level single" ]
                "Fuchu has no async, task, pending or sequenced forms"
            Check.allEqual (r.Tests.Cases |> List.map _.Framework) (Some "fuchu") ""
        }
        test "a value test sits where its form's function is named and spans its body" {
            let r = analyze [ calc; "tests/OrderTests.fs", expectoSource ]
            let c = caseNamed r "orders.adds two"
            Check.equal (c.Place.Line, c.Column, c.Place.EndLine, c.Place.Name) (11, 9, 11, "Shop.Tests.OrderTests.tests.adds two") ""
            Check.equal (c.Source) "test \"adds two\" { Expect.equal (add 1 2) 3 \"sum\" }" "from the function's name to the body's end"
            let seq = caseNamed r "orders.sequenced.seq one"
            Check.equal (seq.Place.Line, seq.Column) (22, 49) "through testSequenced"
            let inner = caseNamed r "inner module.x"
            Check.equal (inner.Place.Line, inner.Column, inner.Place.Name) (34, 43, "Shop.Tests.OrderTests.Inner.third.x") "in a nested module"
        }
        test "properties are parameterized and need no assertion; pending tests are skipped without a reason" {
            let r = analyze [ calc; "tests/OrderTests.fs", expectoSource ]
            let property = caseNamed r "orders.add commutes"
            Check.equal (property.Parameterized, property.Assertions, property.Skip) (true, [], None) ""
            Check.equal ((caseNamed r "orders.pending one").Skip) (Some { Reason = None }) ""
            Check.equal (lintsAt r "skipped-without-reason") [ 15, 9 ] "the pending one"
            Check.equal (lintsAt r "test-without-assertion") [] "the property is exempt; empty tests are empty instead"
            Check.equal (lintsAt r "empty-test") [ 22, 49; 34, 43 ] ""
            Check.equal (r.Tests.Cases |> List.filter _.Parameterized |> List.map _.Id) [ "orders.add commutes" ] ""
            let pending = analyze [ "tests/P.fs", "module P\nopen Expecto\n[<Tests>]\nlet t = ptestList \"p\" [ test \"a\" { Expect.isTrue true \"x\" }; testList \"n\" [ testCase \"b\" (fun () -> Expect.equal 1 1 \"y\") ] ]\n" ]
            Check.allEqual (pending.Tests.Cases |> List.map _.Skip) (Some { Reason = None }) "everything under a ptestList"
        }
        test "a value test's assertions are its body's, and it refers to the production code it calls" {
            let r = analyze [ calc; "tests/OrderTests.fs", expectoSource ]
            let c = caseNamed r "orders.adds two"
            Check.equal c.Assertions [ "Expect.equal (add 1 2) 3 \"sum\"" ] "the form's own call is none"
            Check.equal (c.Refers |> List.map _.Name) [ "Calc.add" ] ""
            Check.equal (r.Tests.Unreached |> List.map _.Name) [ "Calc.unused" ] "add is reached by value tests only"
        }
        test "test forms outside a [<Tests>] value's lists are not tests" {
            let nested = "tests/N.fs", "module N\nopen Expecto\n[<Tests>]\nlet t = testList \"l\" [ test \"outer\" { let inner = test \"inner\" { () } in Expect.isTrue true \"x\" } ]\n"
            Check.equal (ids (analyze [ nested ])) [ "l.outer" ] "a form inside a test's body"
            let unmarked = "tests/U.fs", "module U\nopen Expecto\nlet more = testList \"more\" [ test \"m\" { () } ]\n"
            Check.isEmpty (ids (analyze [ unmarked ])) "a value without [<Tests>]"
            let noOpen = "tests/O.fs", "module O\nlet test name = name\n[<Tests>]\nlet t = test \"nope\"\n"
            Check.isEmpty (ids (analyze [ noOpen ])) "a file that opens neither Expecto nor Fuchu, with a function called test"
            let local = "tests/L.fs", "module L\nopen Expecto\nlet test name body = name\nlet check () = test \"no\" 1\n"
            Check.isEmpty (ids (analyze [ local ])) "a call in a function"
        }
        test "lets between a list's tests bind helpers of the value, and the tests after them still count" {
            let source =
                "module H\nopen Expecto\n[<Tests>]\nlet tests =\n    testList \"h\" [\n        let twice x = x * 2\n        let limit = 4\n        test \"a\" { Expect.equal (twice 1) 2 \"two\" }\n        test \"b\" { Expect.isTrue (twice 2 = limit) \"four\" }\n    ]\n"
            let f = fsharp source
            Check.equal (ids (analyze [ "tests/H.fs", source ])) [ "h.a"; "h.b" ] ""
            Check.equal ((unitNamed "twice" f).Container) "H.tests" "the helper belongs to the value"
        }
        test "a test that calls a helper bound between its list's tests gets the helper's assertions" {
            let source =
                "module C\nopen Expecto\n[<Tests>]\nlet tests =\n    testList \"c\" [\n        let check x = Expect.equal x 1 \"one\"\n        testList \"inner\" [\n            testCase \"a\" (fun () -> check 1)\n        ]\n        testCase \"b\" (fun () -> ignore 1)\n    ]\n"
            let r = analyze [ "tests/C.fs", source ]
            Check.equal ((caseNamed r "c.inner.a").Assertions |> List.length) 1 "check's Expect.equal"
            Check.isEmpty (caseNamed r "c.b").Assertions "b doesn't call check"
            Check.equal (lintsAt r "test-without-assertion") [ 10, 9 ] "only b"
        }
        test "each value test is a unit of kind test, and the value no longer holds its code" {
            let source =
                "module M\nopen Expecto\n[<Tests>]\nlet tests =\n    testList \"m\" [\n        test \"branches\" {\n            let pick x = if x > 0 then 1 else 2\n            if pick 1 = 1 then Expect.isTrue true \"t\" else Expect.isFalse false \"f\"\n        }\n        testCase \"plain\" <| fun () -> Expect.equal 1 1 \"one\"\n    ]\n"
            let f = fsharp source
            let branches = unitNamed "branches" f
            Check.equal (branches.Kind, branches.Container, branches.Line, branches.EndLine) ("test", "M.tests", 6, 9) ""
            Check.equal branches.Cyclomatic 2 "its own if"
            Check.equal ((unitNamed "pick" f).Container) "M.tests.branches" "a helper in its body is its own"
            Check.equal ((unitNamed "plain" f).Kind) "test" ""
            Check.equal f.Functions.Length 3 ""
            Check.equal f.Cyclomatic (2 + 2 + 1) "one per test and its decisions, none left at the top"
            Check.equal branches.Locs.Sloc 3 "the test's lines, its helper's aside"
        }
        test "copied value tests in different files are clones with DuplicatesInTests" {
            let files = [ "tests/A.fs", copied "A"; "tests/B.fs", copied "B" ]
            let r = Core.analyzeFiles files { Core.defaultOptions with DuplicatesInTests = true }
            Check.equal (r.Clones |> List.map (fun c -> c.Place.Path, c.Place.Name) |> List.sort)
                [ "tests/A.fs", "A.tests.totals add up"; "tests/B.fs", "B.tests.totals add up" ] "the tests, not the values"
            Check.isEmpty (Core.analyzeFiles files Core.defaultOptions).Clones "off by default"
        }
        test "a value test's history is under its whole id, a single top-level one's also after the assembly name" {
            let run =
                trx [ "orders.nested", "fails", "Failed"; "orders", "adds two", "Passed"; "Probe", "top level single", "Passed"
                      "orders", "pending one", "NotExecuted"; "orders.nested", "inner", "Passed" ]
            use tree = new TempTree ([ "probe/Probe.fsproj", "<Project><PropertyGroup><AssemblyName>Probe</AssemblyName></PropertyGroup></Project>" ])
            let path = System.IO.Path.Combine (tree.Root, "probe", "Tests.fs")
            let r = Core.analyzeFiles [ path, expectoSource ] { Core.defaultOptions with TestRuns = [ "probe.trx", run ] }
            let history id = (caseNamed r id).History |> Option.map (fun h -> h.Runs, h.Failures, h.LastFailure)
            Check.equal (history "orders.nested.fails") (Some (1, 1, Some "2026-12-07")) ""
            Check.equal (history "orders.adds two") (Some (1, 0, None)) ""
            Check.equal (history "top level single") (Some (1, 0, None)) "the assembly name before it"
            Check.isNone (history "orders.pending one") "not run"
            let single = "tests/S.fs", "module S\nopen Expecto\n[<Tests>]\nlet t = test \"inner\" { Expect.isTrue true \"x\" }\n"
            let alone = Core.analyzeFiles [ single ] { Core.defaultOptions with TestRuns = [ "probe.trx", run ] }
            Check.isNone (caseNamed alone "inner").History "not by the end of another's name"
        }
        test "a prefixed result with its own parentheses is not another single test's history" {
            let run = trx [ "Probe", "foo(bar)", "Failed" ]
            use tree = new TempTree ([ "probe/Probe.fsproj", "<Project><PropertyGroup><AssemblyName>Probe</AssemblyName></PropertyGroup></Project>" ])
            let at name = System.IO.Path.Combine (tree.Root, "probe", name)
            let source m label = $"module {m}\nopen Expecto\n[<Tests>]\nlet t = test \"{label}\" {{ Expect.isTrue true \"x\" }}\n"
            let r = Core.analyzeFiles [ at "A.fs", source "A" "foo"; at "B.fs", source "B" "foo(bar)" ] { Core.defaultOptions with TestRuns = [ "probe.trx", run ] }
            Check.isTrue (caseNamed r "foo(bar)").History.IsSome "its own"
            Check.isNone (caseNamed r "foo").History "not a data row of foo"
        }
        test "testPropertyWithConfigs takes its label after two configs" {
            let source =
                "module P\nopen Expecto\n[<Tests>]\nlet tests =\n    testList \"p\" [\n        testPropertyWithConfigs normal stress \"both\" <| fun (x: int) -> x = x\n        ptestPropertyWithConfigs normal stress \"later\" <| fun (x: int) -> x = x\n        testPropertyWithConfig normal \"one\" <| fun (x: int) -> x = x\n    ]\n"
            let r = analyze [ "tests/P.fs", source ]
            Check.equal (ids r |> List.sort) [ "p.both"; "p.later"; "p.one" ] ""
            Check.isTrue (caseNamed r "p.later").Skip.IsSome "pending"
        }
        test "a relative path's project is looked for up to the current directory" {
            Check.equal (TestProjects.directoriesAbove "Tests.fs") [ "." ] "a bare file name"
            Check.equal (TestProjects.directoriesAbove "sub/Tests.fs") [ "sub"; "." ] ""
            let native (p: string) = p.Replace ('/', System.IO.Path.DirectorySeparatorChar)
            Check.equal (TestProjects.directoriesAbove "/r/sub/Tests.fs") (List.map native [ "/r/sub"; "/r"; "/" ]) "an absolute path up to the root"
        }
        test "the assembly name is the project's AssemblyName, else its file name" {
            Check.equal (TestProjects.assemblyName "a/Probe.fsproj" "<Project><PropertyGroup><AssemblyName>Other</AssemblyName></PropertyGroup></Project>") "Other" ""
            Check.equal (TestProjects.assemblyName "a/Probe.fsproj" "<Project />") "Probe" ""
        }
    ]

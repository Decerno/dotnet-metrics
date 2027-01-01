module DotnetMetrics.Tests.ProjectTests

open Fuchu
open DotnetMetrics
open DotnetMetrics.Tests.Support

let private files =
    [ "src/Billing/Invoice.cs",
      """namespace Shop.Billing;
public class Invoice
{
    public decimal Total(decimal net) => Tax.Apply(net);
    private void Orphan() { }
}
"""
      "src/Billing/Tax.cs",
      """namespace Shop.Billing;
public static class Tax
{
    public static decimal Apply(decimal net) => net * 1.25m;
}
"""
      "src/Orders/Order.cs",
      """namespace Shop.Orders;
using Shop.Billing;
public class Order
{
    public decimal Charge(Invoice invoice) => invoice.Total(10m);
}
"""
      "tests/Shop.Tests/OrderTests.cs",
      """namespace Shop.Tests;
public class OrderTests
{
    [Fact] public void Charges() { new Order().Charge(new Invoice()); }
}
""" ]

let private analyze opts = Core.analyzeFiles files { Core.defaultOptions with Root = "." } |> fun r -> if opts then r else r

[<Tests>]
let tests =
    testList "project" [
        test "coupling follows the types a file names" {
            let r = analyze true
            Check.containsAll r.Edges [ "src/Billing/Invoice.cs", "src/Billing/Tax.cs"; "src/Orders/Order.cs", "src/Billing/Invoice.cs" ] ""
            let order = r.Files |> List.find (fun f -> f.Path = "src/Orders/Order.cs")
            Check.equal (order.Context.Coupling.Efferent, order.Context.Coupling.Band.Label) (1, "unstable") ""
        }
        test "the call graph resolves by name and container" {
            let r = analyze true
            let apply = r.Files |> List.find (fun f -> f.Path = "src/Billing/Tax.cs") |> unitNamed "Apply"
            Check.equal (apply.CallCounts |> Option.map (fun c -> c.FanIn, c.Reach)) (Some (1, 2)) "Total calls it, and Charge calls Total"
        }
        test "tests are measured but never queued or unused" {
            let r = analyze true
            let tests = r.Files |> List.find (fun f -> f.Path.StartsWith "tests/")
            Check.isTrue tests.Context.Test ""
            Check.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "Invoice.Orphan" ] ""
            Check.isEmpty r.Cleanup.UnusedPublic "Charge is called from the tests"
        }
        test "a private method used from another part of a partial class is used" {
            let r =
                Core.analyzeFiles
                    [ "A1.cs", "partial class A\n{\n    private void Helper() { }\n    private void Dead() { }\n}\n"
                      "A2.cs", "partial class A\n{\n    public void Run() { Helper(); }\n}\n" ]
                    Core.defaultOptions
            Check.equal (r.Cleanup.UnusedPrivate |> List.map _.Name) [ "A.Dead" ] ""
        }
        test "a baseline recognizes every definition kind and preserves unfamiliar labels" {
            let definitions =
                Microsoft.FSharp.Reflection.FSharpType.GetUnionCases typeof<DefinitionKind>
                |> Array.map (fun case ->
                    Microsoft.FSharp.Reflection.FSharpValue.MakeUnion (case, [||]) :?> DefinitionKind
                    |> QueueKind.Definition)
                |> Array.toList
            for kind in QueueKind.File :: QueueKind.UnknownBaselineKind "future-kind" :: definitions do
                let json =
                    sprintf """{"findings":[{"kind":"%s","name":"M","path":"a.cs","line":1,"end_line":2,"severity":"warning","score":1}]}"""
                        kind.Label
                let actual = Json.readQueue json |> Result.map (List.map _.Kind)
                Check.equal actual (Ok [ kind ]) kind.Label
        }
        test "baseline scores print with a decimal point in any culture" {
            let e = { Kind = QueueKind.Definition DefinitionKind.Method; Name = "M"; Path = "a.cs"; Lines = { FromLine = 1; ToLine = 2 }; Metrics = []; Changes = None
                      Violations = []; Severity = Warning; Actions = []; Score = 1.2 }
            let since = { Fixed = []; Improved = [ { Entry = e; BeforeScore = 2.5; Changed = [] } ]; Worse = []; New = []; Unchanged = 0; NotAnalyzed = [] }
            let saved = System.Globalization.CultureInfo.CurrentCulture
            try
                System.Globalization.CultureInfo.CurrentCulture <- System.Globalization.CultureInfo "sv-SE"
                Check.stringContains (Report.renderSinceBaseline (Some since) 10) "score 2.5 → 1.2" ""
            finally
                System.Globalization.CultureInfo.CurrentCulture <- saved
        }
        test "names with backticks keep their code spans" {
            let e = { Kind = QueueKind.Definition DefinitionKind.Method; Name = "A`1.M"; Path = "a.cs"; Lines = { FromLine = 1; ToLine = 2 }; Metrics = []; Changes = None
                      Violations = []; Severity = Warning; Actions = []; Score = 1.0 }
            Check.stringContains (Report.renderQueue [ e ] 10) "``A`1.M``" "queue"
            let since = { Fixed = [ e ]; Improved = [ { Entry = e; BeforeScore = 2.0; Changed = [] } ]; Worse = []; New = []; Unchanged = 0; NotAnalyzed = [] }
            let text = Report.renderSinceBaseline (Some since) 10
            Check.stringContains text "- ``A`1.M`` (a.cs:1-2)\n" "fixed"
            Check.stringContains text "- ``A`1.M`` (a.cs:1-2): score" "improved"
            let cleanup = { UnusedPrivate = [ { Path = "a.cs"; Name = "A`1.M"; Line = 1 } ]; UnusedPublic = [] }
            Check.stringContains (Report.renderCleanup cleanup) "``A`1.M``" "cleanup"
        }
        test "the queue and its ignore markers" {
            let source = "class A\n{\n    // dotnet-metrics:ignore params\n    void M(int a, int b, int c, int d, int e) { }\n    void N(int a, int b, int c, int d, int e) { }\n}\n"
            let r = Core.analyzeFiles [ "A.cs", source ] Core.defaultOptions
            Check.equal (r.Queue |> List.map _.Name) [ "A.N" ] "M's params violation is ignored"
            let r = Core.analyzeFiles [ "A.cs", source.Replace ("ignore params", "ignore lines") ] Core.defaultOptions
            Check.contains (r.Lints |> List.map _.Rule.Key) "redundant-ignore" "a marker that covers nothing"
        }
        test "hotspot scoring evaluates each file once and retains risk below the warning" {
            let measured = Core.analyzeSource "A.cs" "class A { void M() {} }"
            let _, files = Core.linkFiles Core.defaultOptions [ measured ]
            let limits = Thresholds.withDefaults (limit "file-lines" "warning" 0.0)
            let score risk =
                let mutable calls = 0
                let assess (f: FileMetrics) =
                    calls <- calls + 1
                    Some { Path = f.Path; Changes = 5; Complexity = f.Cyclomatic; Risk = risk }
                let entries, hotspots = Queue.build limits files assess
                Check.equal calls 1 ""
                entries.Head.Score, hotspots |> List.map _.Risk
            Check.equal (score 0.25) (1.25, []) "the file-lines warning is weighted by risk"
            Check.equal (score 0.5) (3.0, [ 0.5 ]) "both warnings apply at the hotspot boundary"
        }
        test "thresholds come from the options" {
            let r = Core.analyzeFiles files { Core.defaultOptions with Thresholds = limit "params" "warning" 0.0 }
            Check.isNonEmpty r.Queue ""
            Check.equal (r.Thresholds.Rules[QueueRule.Function FunctionRule.Params].Warning) 0.0 ""
        }
        test "an unreadable file is listed, not fatal" {
            let r = Core.analyzeFiles [ "Bad.fs", "module M\nlet x = ("; "Good.cs", "class G { }" ] Core.defaultOptions
            Check.equal (r.Errors |> List.map _.Path) [ "Bad.fs" ] ""
            Check.equal r.Summary.Files 1 ""
        }
    ]
